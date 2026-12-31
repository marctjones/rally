#lang racket/base
;; Extensions that nobody vouches for (layer 8; docs/DESIGN.md section 9, rally #503; public as rally/extensions): each a program of its own in
;; the system's sandbox, which shows views as data and asks for what the application offers.
;;
;;   (start-extension file #:name #:operations #:may #:views #:kinds ...) -> an extension
;;       operations   what it may ask for, as at a door (door-operations.rkt's door-operation). may: 'read, 'ask or 'act, as far as the person allowed it
;;       views        the names of the views that the application has a place for
;;       kinds        the application's things that it may add commands for: (shared-kind name of? to-data),
;;                    or a kind (tree/kind.rkt), of which the extension gets the key
;;   (extension-view e [name])     an element: what it shows
;;   (extension-commands e)        a signal: its commands on linked things, for an element's #:commands
;;   (extension-state e)           a signal: 'starting, 'running, 'slow (it has not come back from what it was told for #:patience seconds) or 'ended
;;   (extension-ending e)          a signal: why it ended, in words, or #f while it runs and when it was stopped
;;   (extension-stop! e #:gently?)
;;   (extension-problem)           why no extension can be started here, or #f
;;   (extension-digest folder)     a hash of all its files: what an answer of the person's is kept by, since a name proves nothing
;;
;; Nothing here waits for the extension. Four threads belong to each: one reads what it says, one writes what it is told, one hears its
;; error port, and one looks whether it answers and when it ends. What it says is believed only as far as it is checked here:
;; extension-wire.rkt has the size of a message and what can be in one, view-kinds.rkt what a view can be, and extension-views.rkt what an extension's may not.
(require racket/contract/base racket/list racket/path racket/string compiler/find-exe file/sha1 json
         "../base/words.rkt" "../base/worker-lib.rkt" "../base/own-program.rkt" (only-in "../base/interface-thread.rkt" interface-thread) "../description/extension-wire.rkt"
         "../tree/view-values.rkt" "../tree/signal.rkt" "../tree/owner.rkt" "../tree/keys.rkt" "../tree/element-author.rkt"
         "../elements/signal-view.rkt" "../paint-kit/base.rkt" (only-in "../drawing/icon.rkt" icon-name?)
         "../description/view-kinds.rkt" "../description/extension-views.rkt" "../description/view-queue.rkt" "../description/description-view.rkt"
         "../controls/commands.rkt" (only-in "../tree/kind.rkt" kind? kind-keyed? kind-name kind-test kind-key) "door-operations.rkt" (only-in "../base/door-own.rkt" door-tool-kind door-tool-name))
;; so that `raco make` of a program compiles the other one too (#506)
(module compiled-too racket/base (require (for-label (only-in "../description/extension-start.rkt"))))
(provide
 extension-view extension-title?
 (contract-out
  [start-extension (->* (path-string? #:name extension-title?)
                        (#:operations (listof door-operation?) #:may (or/c 'read 'ask 'act) #:views (non-empty-listof symbol?) #:kinds (listof (or/c shared-kind? (and/c kind? kind-keyed?)))
                         #:read (listof path-string?) #:arguments (listof string?) #:memory-limit exact-positive-integer? #:patience (>/c 0))
                        extension?)]
  [extension? (-> any/c boolean?)]
  [extension-name (-> extension? string?)]
  [extension-state (-> extension? signal?)]
  [extension-ending (-> extension? signal?)]
  [extension-commands (-> extension? signal?)]
  [extension-stop! (->* (extension?) (#:gently? boolean?) void?)]
  [extension-problem (-> (or/c #f string?))]
  [extension-digest (-> path-string? string?)]
  [shared-kind (-> symbol? (procedure-arity-includes/c 1) (-> any/c plain-data?) shared-kind?)]
  [shared-kind? (-> any/c boolean?)]))

(struct shared-kind (name of? to-data))
;; A kind of the program's (tree/kind.rkt) is shared by its keys
(define (as-shared k) (if (kind? k) (shared-kind (kind-name k) (kind-test k) (lambda (v) (kind-key k v))) k))

(define seconds-to-start 30)
(define most-requests 8)
(define most-unread 1000)
(define most-unread-bytes (* 32 1024 1024))
(define most-commands 50)
(define most-tags 100)
(define prompted-for 60000)            ; ms: how long a question may follow what the person did
(define first-pause 60000) (define longest-pause 3600000)
(define most-complaints 20)

;; surfaces: name -> surface. writer: the thread that writes, by its mailbox; unread: how many messages it has. out: what the extension has
;; been told and has not come back from, number -> when. gone: a semaphore, posted once it has ended. unread-bytes: of the messages counted in
;; unread. tags: its own symbols for those of what it drags. prompted: when the person last did what a question may follow, or #f; free-at and
;; pause: when it may ask without that, and how long after that not again. posted, drawn: how many views and lists of commands have been handed
;; to the interface thread, and how many of them that has done; turned: a semaphore, posted with each
(struct extension (name state ending commands surfaces kinds patience custodian gone lock tags turned turn
                        [worker #:mutable] [writer #:mutable] [unread #:mutable] [out #:mutable] [number #:mutable] [over? #:mutable] [ready? #:mutable] [complaints #:mutable] [looked #:mutable]
                        [unread-bytes #:auto #:mutable] [prompted #:auto #:mutable] [free-at #:auto #:mutable] [pause #:auto #:mutable] [posted #:auto #:mutable] [drawn #:auto #:mutable])
  #:auto-value 0)
;; described: a signal of the last checked view. arrived: a box of those that the interface has not taken yet. came: a signal that is posted for each
(struct surface (described arrived came))

(define here (let ([source (variable-reference->module-source (#%variable-reference))]) (and (path? source) (path-only source))))
(define (near . parts) (simplify-path (apply build-path here parts)))
(define start-file (and here (near 'up "description" "extension-start.rkt")))
;; -> what starts an extension: the program, its arguments before the extension's module, and what it has to read; or three times #f.
;; It is a Racket in any case: from source the one that runs this, in a packaged program the one that its bundle has for extensions, with the
;; program's own modules (base/own-program.rkt, #668). Of the program's files it may read the collections and Rally.
(define (extension-starter)
  (define-values (own own-folder) (own-program))
  (define bundled (and own (extension-racket own-folder)))
  (define racket (and (not own) start-file (file-exists? start-file) (find-exe)))
  (define-values (rally text) (if here (values (near 'up 'up) (near 'up 'up 'up "rally-text")) (values #f #f)))
  (define arguments (if here (list* "-U" "-u" (map path->string (list start-file rally text))) '()))
  (cond
    [(and bundled here (file-exists? bundled))
     (define collections (car (current-library-collection-paths)))     ; as rally-bundle/start-files.rkt set it
     ;; -G: its settings too are where its modules are, and there are none. Otherwise it looks where the Racket that made the bundle had them, which
     ;; may exist on this machine and is not to be read
     (values bundled (list* "-X" (path->string collections) "-G" (path->string collections) arguments)
             (list (extension-racket-folder own-folder) collections rally text))]
    [racket (values racket arguments (list* rally text (racket-folders racket)))]
    [else (values #f #f #f)]))
(define (extension-problem)
  (define-values (command _arguments _read) (extension-starter))
  (if command
      (sandbox-problem)
      "a packaged program has no Racket to start an extension with: make it with raco rally-bundle"))

(define (start-extension file #:name name #:operations [operations '()] #:may [may 'act] #:views [views '(main)] #:kinds [kinds '()] #:read [read '()]
                         #:arguments [arguments '()] #:memory-limit [mb 500] #:patience [patience 10])
  (check-program 'start-extension)
  (define problem (extension-problem))
  (when problem (raise (exn:fail (string-append "start-extension: " problem) (current-continuation-marks))))
  (define module (simplify-path (path->complete-path file)))
  (unless (file-exists? module) (raise-arguments-error 'start-extension "there is no such file" "file" module))
  (define gone (make-semaphore 0))
  (define served (make-served (lambda () '()) #f))      ; before the custodian below: what an operation has open outlives the extension by a moment
  (define table (operations-with operations #f))
  (define asking       ; the requests that put a question to the person, of those it may make
    (if (eq? may 'read) '() (for*/list ([o (in-list operations)] [t (in-value (door-operation-tool o))] #:when (eq? (door-tool-kind t) 'ask)) (door-tool-name t))))
  (define visitor (visit served void #:may may #:gone (semaphore-peek-evt gone) #:name name #:kind (quote extension)))
  (define e
    (extension name (signal 'starting) (signal #f) (signal '())
               (for/hasheq ([v (in-list views)]) (values v (make-surface)))
               (for/hasheq ([k (in-list (map as-shared kinds))]) (values (shared-kind-name k) k))
               patience (make-custodian) gone (make-semaphore 1) (make-hasheq) (make-semaphore 0) (signal 0) #f #f 0 (hasheqv) 0 #f #f 0 #f))
  (signal-observe! (extension-turn e) (lambda (n) (set-extension-drawn! e n) (semaphore-post (extension-turned e))))
  (define-values (command before its-files) (extension-starter))
  (parameterize ([current-custodian (extension-custodian e)] [current-subprocess-custodian-mode 'kill])
    (define w
      (launch-sandboxed-worker command (append before (list (path->string module)) arguments)
                               #:read (cons (path-only module) (append its-files read)) #:memory-limit mb))
    (set-extension-worker! e w)
    (set-extension-writer! e (thread (lambda () (write-all e (worker-stdin w)))))
    (void (thread (lambda () (hear-errors e (worker-stderr w))))
          (thread (lambda () (watch! e w)))
          (thread (lambda () (read-all e (worker-stdout w) table visitor asking)))))
  (tell! e (list 'welcome views (allowed-operations visitor table)))
  e)
(define (make-surface)
  (define s (surface (signal (description 'column #f (hasheq) '())) (box empty-queue) (signal #f)))
  (signal-observe! (surface-came s) (lambda (_) (show-arrived! s)))
  s)

;; ---- its end ----------------------------------------------------------------------------------------------

;; why: what a person reads, or #f. The first who says so ends it. Any thread
(define (end! e why)
  (define first? (call-with-semaphore (extension-lock e) (lambda () (begin0 (not (extension-over? e)) (set-extension-over?! e #t)))))
  (when first?
    (semaphore-post (extension-gone e))
    (signal-post! (extension-ending e) why)
    (signal-post! (extension-commands e) '())
    (signal-post! (extension-state e) 'ended)
    (worker-kill! (extension-worker e))
    ;; on a thread that is not the extension's, or it would end itself before the end
    (parameterize ([current-custodian outside]) (void (thread (lambda () (custodian-shutdown-all (extension-custodian e))))))))
(define outside (current-custodian))

(define (extension-stop! e #:gently? [gently? #f])
  (cond [gently?
         (tell! e '(end))
         (void (parameterize ([current-custodian outside])
                 (thread (lambda () (sync/timeout 0.5 (semaphore-peek-evt (extension-gone e))) (end! e #f)))))]
        [else (end! e #f)]))

;; When it is over, and meanwhile whether it comes back from what it was told.
(define (watch! e w)
  (define began (current-inexact-milliseconds))
  (let loop ()
    (define ended? (sync/timeout (min 1 (/ (extension-patience e) 4)) (worker-subprocess w)))
    (define now (current-inexact-milliseconds))
    (cond
      [ended?
       (sync/timeout 0.2 never-evt)                  ; so that the reader hears what it said last
       (end! e (word (cond [(eq? (worker-memory-limited? w) #t) 'extension-memory] [(extension-ready? e) 'extension-ended] [else 'extension-start])))]
      [(and (not (extension-ready? e)) (> (- now began) (* 1000 seconds-to-start))) (end! e (word 'extension-start))]
      [else
       (when (extension-ready? e)
         (define late? (for/or ([t (in-hash-values (extension-out e))]) (> (- now t) (* 1000 (extension-patience e)))))
         (say-state! e (if late? 'slow 'running)))
       (loop)])))
;; The thread that watches says it, and no thread but the interface's reads a signal (rally #780): what was said last is kept here, under e's lock.
(define said (make-weak-hasheq))
(define (say-state! e state)
  (call-with-semaphore (extension-lock e)
    (lambda ()
      (unless (or (extension-over? e) (eq? (hash-ref said e 'starting) state))
        (hash-set! said e state)
        (signal-post! (extension-state e) state)))))

;; ---- what it is told ----------------------------------------------------------------------------------------

;; Any thread; never waits. #f for what the wire can't carry
(define (tell! e v)
  (define m (with-handlers ([exn:fail? (lambda (x) (complain! e (exn-message x)) #f)]) (value->message v)))
  (when m
    (define full?
      (call-with-semaphore (extension-lock e)
        (lambda ()
          (set-extension-unread! e (add1 (extension-unread e)))
          (set-extension-unread-bytes! e (+ (extension-unread-bytes e) (bytes-length m)))
          (or (> (extension-unread e) most-unread) (> (extension-unread-bytes e) most-unread-bytes)))))
    (if full? (end! e (word 'extension-deaf)) (thread-send (extension-writer e) m void)))
  (and m #t))
(define (write-all e out)
  (with-handlers ([exn:fail? void])                 ; it has gone, and watch! hears of that
    (let loop ()
      (define m (thread-receive))
      (write-bytes m out)
      (flush-output out)
      (call-with-semaphore (extension-lock e) (lambda ()
          (set-extension-unread! e (sub1 (extension-unread e)))
          (set-extension-unread-bytes! e (- (extension-unread-bytes e) (bytes-length m)))))
      (loop))))
;; Something that it is to come back from: (tag number a b)
(define (tell-event! e tag a b)
  (define n (call-with-semaphore (extension-lock e)
              (lambda ()
                (set-extension-number! e (add1 (extension-number e)))
                (set-extension-out! e (hash-set (extension-out e) (extension-number e) (current-inexact-milliseconds)))
                (extension-number e))))
  (unless (tell! e (list tag n a b)) (done! e n)))
(define (done! e n)
  (call-with-semaphore (extension-lock e) (lambda () (set-extension-out! e (hash-remove (extension-out e) n)))))

;; ---- what it says -------------------------------------------------------------------------------------------

;; After each message the reader rests for three times as long as that took: Racket's threads share one core, and the windows need it. What a
;; view costs is mostly the interface thread's, which lays it out and draws it later. So the next one waits until that has taken the last, and
;; until the interface thread has been free for three quarters of the time since then. That counts what the application did meanwhile too.
(define (read-all e in table visitor asking)
  (define places (make-semaphore most-requests))
  (with-handlers ([exn:fail? (lambda (x) (complain! e (exn-message x)) (end! e (word 'extension-nonsense)))])
    (let loop ()
      (define b (read-message in))
      (unless (eof-object? b)
        (define began (current-inexact-milliseconds))
        (hear! e (message-value b) table visitor asking places)
        (sleep (min 2 (* 0.003 (max 0 (- (current-inexact-milliseconds) began)))))
        (loop)))))

(define (wait-for-interface! e)
  (define waiting (alarm-evt (+ (current-inexact-milliseconds) 2000)))       ; a menu of the system's may hold it for as long as the person likes
  (let loop () (when (and (< (extension-drawn e) (extension-posted e)) (not (eq? waiting (sync (extension-turned e) waiting)))) (loop)))
  (define ui (interface-thread))
  (when ui
    (define-values (used now) (values (current-process-milliseconds ui) (current-inexact-milliseconds)))
    (define-values (used-before before) (let ([l (extension-looked e)]) (if l (values (car l) (cdr l)) (values used now))))
    (sleep (/ (max 0 (min 2000 (- (* 4 (- used used-before)) (- now before)))) 1000))
    (set-extension-looked! e (cons (current-process-milliseconds ui) (current-inexact-milliseconds)))))
;; Something for the interface thread is posted, and after it a signal that says that it has been taken
(define (hand-over! e post!)
  (post!)
  (set-extension-posted! e (add1 (extension-posted e)))
  (signal-post! (extension-turn e) (extension-posted e)))

(define (nonsense v) (raise (exn:fail (format "it said ~.100s" v) (current-continuation-marks))))
(define (hear! e m table visitor asking places)
  (define tag (and (list? m) (pair? m) (car m)))
  (define n (if tag (length m) 0))
  (cond
    [(and (eq? tag 'hello) (= n 2) (equal? (cadr m) wire-version)) (set-extension-ready?! e #t) (say-state! e 'running)]
    [(not (extension-ready? e)) (nonsense m)]
    [(and (eq? tag 'view) (= n 3)) (wait-for-interface! e) (take-view! e (cadr m) (caddr m))]
    [(and (eq? tag 'commands) (= n 2) (list? (cadr m))) (wait-for-interface! e) (take-commands! e (cadr m))]
    [(and (eq? tag 'done) (= n 2)) (done! e (cadr m))]
    [(and (eq? tag 'request) (= n 4)) (take-request! e (cadr m) (caddr m) (cadddr m) table visitor asking places)]
    [else (nonsense m)]))

(define (take-view! e name d)
  (define s (and (symbol? name) (hash-ref (extension-surfaces e) name #f)))
  (cond
    [(not s) (complain! e (format "the application has no place for a view called ~e" name))]
    [else
     (define c (with-handlers ([exn:fail? (lambda (x) (complain! e (exn-message x)) #f)])
                 (define c (weigh-view d))
                 (define why (view-problem d))
                 (when why (raise-arguments-error 'description why))
                 (checked (sealed-view d (lambda (tag) (own-tag e tag))) (checked-weight c))))
     (when c
       (hand-over! e (lambda ()
                       (change! (surface-arrived s) (lambda (q) (queue-add q c)))
                       (signal-post! (surface-came s) c))))]))
;; An extension's symbol for a tag: the same each time, and no other code's
(define (own-tag e tag)
  (define tags (extension-tags e))
  (or (hash-ref tags tag #f)
      (let ([own (string->uninterned-symbol (symbol->string tag))])
        (when (>= (hash-count tags) most-tags) (raise-arguments-error 'description (format "an extension has at most ~a tags for what it drags" most-tags)))
        (hash-set! tags tag own)
        own)))
;; On the interface thread: a view that is shown takes each, and not only the last (description-view.rkt)
(define (show-arrived! s)
  (for ([c (in-list (queue-list (change! (surface-arrived s) (lambda (_) empty-queue))))]) (signal-set! (surface-described s) c)))

(define (take-commands! e all)
  (define (good? c)
    (and (list? c) (= (length c) 4) (symbol? (first c)) (string? (second c)) (extension-title? (second c))
         (symbol? (third c)) (or (not (fourth c)) (icon-name? (fourth c)))))
  (unless (and (<= (length all) most-commands) (andmap good? all) (not (check-duplicates (map first all)))) (nonsense (list 'commands all)))
  (define commands
    (for*/list ([c (in-list all)]
                [k (in-value (hash-ref (extension-kinds e) (third c) (lambda () (complain! e (format "the application shares no kind called ~a" (third c))) #f)))]
                #:when k)
      (define title (word 'extension-command (second c) (extension-name e)))      ; whose it is stands beside what it is called
      (command (string->symbol (format "~a/~a" (extension-name e) (first c))) title
               #:icon (fourth c) #:takes (list (need (shared-kind-of? k) title))
               #:run (lambda (thing) (prompted! e) (tell-event! e 'command (first c) ((shared-kind-to-data k) thing))))))
  (hand-over! e (lambda () (signal-post! (extension-commands e) commands))))

(define (take-request! e id name input table visitor asking places)
  (unless (and (exact-integer? id) (string? name) (hash? input)) (nonsense (list 'request id name input)))
  (define (answer! a) (unless (tell! e (list 'answer id a)) (tell! e (list 'answer id (failure id "failed" "the answer is too long")))))
  (define (ask) (if (jsexpr? input) (answer visitor (hasheq 'id id 'op name 'input input) table) (failure id "bad-request" "the input is not what JSON can say")))
  (define o (hash-ref table name #f))
  (cond
    [(and (member name asking) (not (may-question? e)))
     (answer! (failure id "too-soon" "a question to the person has to follow what they did in the extension's view, or wait"))]
    ;; what runs at a turn of the interface thread is short: the reader waits for it, and rests as long as for all else
    [(or (not o) (eq? (operation-thread o) 'interface)) (answer! (ask))]
    [(semaphore-try-wait? places) (void (thread (lambda () (answer! (ask)) (semaphore-post places))))]
    [else (answer! (failure id "busy" "too many requests are open"))]))

;; An extension that asks again after each refusal would keep an alert in front of the switch that turns it off. So a question follows what the
;; person did with the extension, one for each time. Without that it may ask once, and then after a pause that doubles.
(define (prompted! e) (set-extension-prompted! e (current-inexact-milliseconds)))
(define (may-question? e)
  (define now (current-inexact-milliseconds))
  (call-with-semaphore (extension-lock e)
    (lambda ()
      (cond
        [(< (- now (extension-prompted e)) prompted-for) (set-extension-prompted! e 0) #t]
        [(>= now (extension-free-at e))
         (define pause (max first-pause (extension-pause e)))
         (set-extension-free-at! e (+ now pause))
         (set-extension-pause! e (min longest-pause (* 2 pause)))
         #t]
        [else #f]))))

(define (change! b f)
  (define old (unbox b))
  (if (box-cas! b old (f old)) old (change! b f)))

;; For the log, which an extension must not fill
(define (complain! e what)
  (define n (extension-complaints e))
  (set-extension-complaints! e (add1 n))
  (when (< n most-complaints) (log-warning "rally: the extension ~a: ~a" (extension-name e) what)))
;; A line comes in parts, one for each piece that the program's printer wrote, so the rest of it is waited for (rally #692)
(define (hear-errors e in)
  (define line (make-bytes 4000))
  (define (with-its-end n)
    (cond [(or (>= n 1000) (eqv? (bytes-ref line (sub1 n)) (char->integer #\newline)) (not (sync/timeout 1 in))) n]
          [else (define more (read-bytes-avail! line in n))
                (if (eof-object? more) n (with-its-end (+ n more)))]))
  (let loop ()
    (define l (read-bytes-avail! line in))
    (unless (eof-object? l)
      (complain! e (string-trim (bytes->string/utf-8 (subbytes line 0 (min (with-its-end l) 1000)) #\?)))
      (sleep 0.01)                                  ; one that writes without a pause waits for this, and not the application
      (loop))))

;; ---- a view ---------------------------------------------------------------------------------------------------

;; #:kept-keys as in description-view: the keys that the view never gets.
(define-control extension-view signal-view-type
  (properties [kept-keys '() #:contract (listof key-spec/c)] [view 'main #:contract symbol?])
  (lambda (opts pass e)
    (unless (extension? e) (raise-argument-error 'extension-view "extension?" e))
    (define name (hash-ref opts '#:view))
    (define s (hash-ref (extension-surfaces e) name (lambda () (raise-arguments-error 'extension-view "the extension was started without a view of this name" "view" name))))
    (define (heard v)
      (when (hash-ref (question-ids (let ([d (signal-peek (surface-described s))]) (if (checked? d) (checked-view d) d))) (view-event-id v) #f) (prompted! e))
      (tell-event! e 'event name v))
    ;; the program's recognizers don't look into its texts, unless the program gives them to this view
    (pass description-view #:recognizers '() #:enabled? (signal-map (lambda (s) (not (eq? s 'ended))) (extension-state e)) #:kept-keys (hash-ref opts '#:kept-keys) #:on-event heard (surface-described s))))

;; ---- what it is ------------------------------------------------------------------------------------------------

(define (extension-digest folder)
  (define files (sort (for/list ([f (in-directory folder)] #:when (file-exists? f)) (path->string (find-relative-path (simple-form-path folder) (simple-form-path f)))) string<?))
  (define all (open-output-bytes))
  (for ([f (in-list files)])
    (write (cons f (call-with-input-file (build-path folder f) (lambda (in) (bytes->hex-string (sha256-bytes in))))) all))
  (bytes->hex-string (sha256-bytes (get-output-bytes all))))
