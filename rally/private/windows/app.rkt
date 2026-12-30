#lang racket/base
;; A whole application from its parts (layer 8, #734): what it is about (tree/work.rkt), where that is kept, what a person can do to it, and
;; how it is shown. `app` joins them: undo, the File and Edit menus, saving, recovery, and a menu bar for each window, since Undo and Save are about its own work.
;;
;;   (define matters
;;     (app "Matters" #:id "org.example.matters"
;;          #:start (lambda () (hash))
;;          #:keep (in-files #:read read-matters #:write write-matters)
;;          #:commands (list (change-command 'close "Close Matter" close #:takes (list (need matter "Which matter?"))))
;;          #:view (lambda (o) (matters-view (opened-value o)))))
;;   (module+ main (app-run matters (vector->list (current-command-line-arguments))))
;;
;; It is a function and no class: each part is one that a program can use by itself, and `opened` has them all, for what `app` does not do.
;; A program that outgrows it writes the lines of app-open itself.
(require "../base/contract.rkt" racket/list racket/file racket/path
         "window.rkt" "application.rkt" "documents.rkt" "../tree/work.rkt" "../tree/command-run.rkt" "../tree/signal.rkt" "../tree/action.rkt" "../tree/settings.rkt" "../tree/request.rkt"
         "../base/words.rkt" "../mechanisms/menu-bar.rkt" "../mechanisms/edit-menu.rkt" "../controls/commands.rkt"
         (only-in "../tree/element-author.rkt" element? property set-property!) (only-in "../runtime/root.rkt" root? element-root-of)
         (only-in "../base/platform-lib.rkt" app-name? app-paths app-dirs-data) "../base/earlier-copies-lib.rkt")
(provide
 change-command
 change-command? opened-on-trial opened-log
 (contract-out
  [app (->* (app-name? #:id app-name? #:view (-> opened? element?))
            (#:start (or/c #f (-> any/c)) #:keep (or/c #f store?) #:commands (or/c (listof command?) (-> opened? (listof command?)))
             #:menus (or/c #f (-> opened? (or/c #f (listof bar-menu*?) menu-bar*?))) #:width (and/c real? positive?) #:height (and/c real? positive?))
            app?)]
  [app? (-> any/c boolean?)]
  [app-open (->* (app?) ((or/c #f path-string?)) opened?)]
  [app-run (->* (app?) ((listof path-string?) #:settings (or/c #f action?) #:about (or/c #f action?)) boolean?)]
  [app-opened (-> app? (listof opened?))]
  [in-files (->* (#:read (-> path? any) #:write procedure?)
                 (#:steps? any/c #:filters (listof (list/c string? (listof string?))) #:file-name (or/c #f string?) #:value->data (or/c #f (-> any/c any/c)) #:data->value (or/c #f (-> any/c any/c)))
                 store?)]
  [in-own-file (->* (string? #:read (-> path? any) #:write procedure?)
                    (#:folder (or/c #f path-string?) #:steps? any/c #:earlier-copies? any/c #:value->data (or/c #f (-> any/c any/c)) #:data->value (or/c #f (-> any/c any/c)))
                    store?)]
  [store? (-> any/c boolean?)]
  [change-command-result (->* (command? any/c) () #:rest (listof any/c) any/c)]
  [opened? (-> any/c boolean?)]
  [opened-window (-> opened? (or/c #f window?))]
  [opened-work (-> opened? signal?)]
  [opened-value (-> opened? signal?)]
  [opened-document (-> opened? (or/c #f document?))]
  [opened-commands (-> opened? (listof command?))]
  [opened-change! (->* (opened? string? (-> any/c any/c)) (#:group any/c #:author any/c) void?)]
  [opened-at (-> any/c (or/c #f opened?))]
  [find-in-work (-> (-> any/c any/c any/c) (-> any/c any/c any/c))]))

;; What `app` was given, and the windows that are open, the one in front first
;; more: a procedure of the opened that gives other options for its window, as (cons keyword value). begun: one that is called once there is a window.
;; loaded: one that is called when the window shows another file or a new one, in the same transaction.
;; Only the language gives them.
(struct app* (name id start keep commands menus view width height more begun loaded [opened #:mutable])
  #:property prop:custom-write (lambda (a out _mode) (fprintf out "#<app ~s>" (app*-name a))))
(define app? app*?)
(define (app-opened a) (app*-opened a))
;; One window: everything that was made for it. The window comes last, so view and commands get the rest before there is one.
;; log: the runs of its commands (command-run.rkt)
(struct opened (app work value document [commands #:mutable] [window #:mutable] log)
  #:property prop:custom-write (lambda (o out _mode) (fprintf out "#<opened ~s>" (app*-name (opened-app o)))))

(define (app name #:id id #:view view #:start [start #f] #:keep [keep #f] #:commands [commands '()] #:menus [menus #f] #:width [width 640] #:height [height 440])
  (when (and keep (not start))
    (raise-arguments-error 'app "what is kept needs a #:start, which gives the value of a new one" "app" name))
  (app* name id start keep commands menus view width height (lambda (o) '()) void void '()))
;; For the language (private/language/kept.rkt), whose windows have all of open-window's options
(module* language #f
  (provide app-with)
  (define (app-with a #:more more #:begun begun #:loaded loaded) (struct-copy app* a [more more] [begun begun] [loaded loaded])))

;; ---- where the value is kept --------------------------------------------------------------------------

;; file: the name of the one file, or #f for files that the person names, and then name is what a new one is called, or #f. read and write are the program's; with steps?, read gives the steps as
;; a second value and write gets them as a third argument, as work->steps-data has them.
(struct store (file name folder read write filters steps? copies? value->data data->value))
(define (in-files #:read read #:write write #:steps? [steps? #f] #:filters [filters '()] #:file-name [name #f] #:value->data [value->data #f] #:data->value [data->value #f])
  (check-write 'in-files write steps?)
  (store #f name #f read write filters steps? #f value->data data->value))
(define (in-own-file file #:read read #:write write #:folder [folder #f] #:steps? [steps? #f] #:earlier-copies? [copies? #f]
                     #:value->data [value->data #f] #:data->value [data->value #f])
  (check-write 'in-own-file write steps?)
  (unless (let-values ([(base _name dir?) (split-path file)]) (and (eq? base 'relative) (not dir?)))
    (raise-argument-error 'in-own-file "a file's name without a folder" file))
  (store file #f folder read write '() steps? copies? value->data data->value))
(define (check-write who write steps?)
  (define n (if steps? 3 2))
  (unless (procedure-arity-includes? write n)
    (raise-arguments-error who (if steps? "with #:steps? #t, #:write takes the value, the path and the steps" "#:write takes the value and the path") "write" write)))
;; What a file says, as (cons value steps), and a work written to one
(define ((read-with s) p)
  (if (store-steps? s)
      (let-values ([(v steps) ((store-read s) p)]) (cons v steps))
      (cons ((store-read s) p) #f)))
(define ((write-with s) w p)
  (if (store-steps? s)
      ((store-write s) (work-value w) p (work->steps-data w #:value->data (store-value->data s)))
      ((store-write s) (work-value w) p)))

;; ---- changes ------------------------------------------------------------------------------------------

;; A command that makes a new value of the old one and the things it takes: one step, named by the command, in the work of the window it is run in.
;; Its function can be asked what would come of it, so it is kept beside the command.
(define functions (make-weak-hasheq))
(define change-command
  (make-keyword-procedure
   (lambda (keywords arguments id title f)
     (define takes (for/first ([k (in-list keywords)] [a (in-list arguments)] #:when (eq? k '#:takes)) a))
     (define n (length (or takes '())))
     (when (memq '#:run keywords) (raise-arguments-error 'change-command "it runs the function that it is given, and takes no #:run" "command" id))
     (unless (and (procedure? f) (procedure-arity-includes? f (add1 n)))
       (raise-arguments-error 'change-command "the function has to take the value and as many things as the command does" "command" id "things" n "function" f))
     (define label (regexp-replace* #rx"\u2026" (menu-label-text title) ""))
     ;; one that gives something makes it too: its function gives the new value and what it made
     (define makes? (for/or ([k (in-list keywords)] [a (in-list arguments)]) (and (eq? k '#:gives) a)))
     (define (run . things)
       (define o (or (opened-at (current-place)) (raise-arguments-error 'change-command "it was run where no app has a window" "command" id "place" (current-place))))
       (define made (void))
       (opened-change! o label (lambda (v) (if makes? (let-values ([(new it) (apply f v things)]) (set! made it) new) (apply f v things))))
       made)
     (define-values (ks as)
       (let ([all (sort (cons (cons '#:run (procedure-reduce-arity run n)) (map cons keywords arguments)) keyword<? #:key car)])
         (values (map car all) (map cdr all))))
     (define c (keyword-apply command ks as (list id title)))
     (hash-set! functions c (if makes? (lambda args (let-values ([(new _it) (apply f args)]) new)) f))
     c)))
(define (change-command? c) (hash-has-key? functions c))
;; o with another signal of its work and no window: commands and kinds that find what they work on by the place work on that
(define (opened-on-trial o)
  (define state (signal (signal-peek (opened-work o)) #:equal? eq?))
  (opened (opened-app o) state (signal-map work-value state) (opened-document o) (opened-commands o) #f (opened-log o)))
(define (change-command-result c v . things)
  (define f (hash-ref functions c (lambda () (raise-argument-error 'change-command-result "a command that change-command made" c))))
  (apply f v things))

(define (opened-change! o label f #:group [group #f] #:author [author (current-author)])
  (unless (opened-work o) (raise-arguments-error 'opened-change! "the app has no #:start, so there is no value to change" "app" (app*-name (opened-app o))))
  (signal-update! (opened-work o) (lambda (w) (work-change w label f #:group group #:author author)))
  (void))

;; Whose window a place is in: the element, root or window a command runs at, or the opened itself, which a script or a door's client gives.
(define by-root (make-weak-hasheq))
(define (opened-at place)
  (cond [(opened? place) place]
        [else (define r (cond [(window? place) (and (not (window-closed? place)) (window-root place))] [(root? place) place] [(element? place) (element-root-of place)] [else #f]))
              (and r (hash-ref by-root r #f))]))
;; For a kind's #:find: (find value key), in the value of the window it is asked in
(define ((find-in-work find) key place)
  (define o (opened-at place))
  (and o (opened-work o) (find (work-value (signal-peek (opened-work o))) key)))

;; ---- opening ------------------------------------------------------------------------------------------

(define (app-open a [path #f])
  (define keep (app*-keep a))
  (when (and path (not (and keep (not (store-file keep)))))
    (raise-arguments-error 'app-open "the app does not keep its value in files that a person names" "app" (app*-name a) "path" path))
  (define already
    (cond [(and keep (store-file keep) (pair? (app*-opened a))) (car (app*-opened a))]      ; one file, so one window
          [path (for/first ([o (in-list (app*-opened a))] #:when (equal? (signal-peek (document-path (opened-document o))) (simple-form-path path))) o)]
          [else #f]))
  (cond [already (window-to-front! (opened-window already)) already]
        [else (open-new a (lambda (d) (when path (document-open! d path))))]))

;; begin!: what is done with the document once there is a window for its questions
(define (open-new a begin!)
  (define keep (app*-keep a))
  (define state
    (and (app*-start a)
         (let ([v ((app*-start a))]) (signal (if (work? v) v (work v)) #:equal? eq?))))
  (define o* (box #f))
  (define log (command-log #:here? (lambda (place) (let ([o (opened-at place)]) (and o (eq? o (unbox o*)))))))
  (define d (and keep (document-for a keep state (lambda () (command-log-clear! log) (when (unbox o*) ((app*-loaded a) (unbox o*)))))))
  (define o (opened a state (and state (signal-map work-value state)) d '() #f log))
  (define commands (let ([cs (app*-commands a)]) (if (procedure? cs) (cs o) cs)))
  (set-opened-commands! o commands)
  (define bar (menus-of a o))
  (define (front! on?)
    (when on? (set-app*-opened! a (cons o (remq o (app*-opened a))))))
  (define (closed!) (set-app*-opened! a (remq o (app*-opened a))))
  ;; the view fills the window, as an element that open-window is given does
  (define body ((app*-view a) o))
  (set-property! body 'commands (append (property body 'commands) commands))
  (define more ((app*-more a) o))
  (define (both k ours) (define theirs (assq k more)) (if theirs (lambda args (apply ours args) (apply (cdr theirs) args)) ours))
  (define (window! open . arguments)
    (define options
      (hash-set* (make-immutable-hasheq (list* (cons '#:width (app*-width a)) (cons '#:height (app*-height a)) more))
                 '#:on-activate (both '#:on-activate front!) '#:on-close (both '#:on-close closed!) '#:menu-bar bar))
    (define named (if (and d (not (store-file keep))) options (hash-set options '#:title (app*-name a))))
    (define all (sort (hash->list (if (and d (store-file keep)) (hash-set* named '#:edited? #f '#:file #f) named)) keyword<? #:key car))
    (keyword-apply open (map car all) (map cdr all) arguments))
  (define w (if d (window! open-document-window d body) (window! open-window body)))
  (set-opened-window! o w)
  (hash-set! by-root (window-root w) o)
  (front! #t)
  (set-box! o* o)
  ((app*-begun a) o)
  (if (and d (store-file keep)) (begin-own-file! a keep o) (when d (begin! d)))
  o)

(define (document-for a keep state loaded!)
  (define (show! r)
    (with-transaction
      (signal-update! state (lambda (w) (if (work? r) r (work-restart w (car r) #:steps (cdr r) #:data->value (store-data->value keep)))))
      (loaded!)))
  (define (new) (let ([v ((app*-start a))]) (if (work? v) v (cons v #f))))
  (define (same? x y) (or (eq? x y) (equal? (work-value x) (work-value y))))
  (define file (store-file keep))
  (if file
      (document state #:read (read-with keep) #:write (write-with keep) #:show! show! #:same? same? #:file-name file #:autosave? #t #:autosave-after 500 #:recent? #f
                #:on-saved (lambda (p) (when (store-copies? keep) (keep-earlier-copy! (copies-of p) p))))
      (document state #:read (read-with keep) #:write (write-with keep) #:show! show! #:same? same? #:new new #:filters (store-filters keep) #:file-name (or (store-name keep) (word 'untitled)) #:recovery (app*-name a)
                #:on-saved (lambda (_) (signal-update! state work-pause)))))     ; what is typed after that is another step))
(define (copies-of p) (beside p " earlier"))
(define (beside p more) (bytes->path (bytes-append (path->bytes p) (string->bytes/utf-8 more))))

;; The one file: made when it is not there. One that can't be read stays beside the new one under another name, so nothing is written over it, and
;; the person chooses between an earlier copy, where there is one, and a new start.
(define (begin-own-file! a keep o)
  (define d (opened-document o))
  (define w (opened-window o))
  (define folder (or (store-folder keep) (app-dirs-data (app-paths (app*-name a)))))
  (define p (build-path folder (store-file keep)))
  (define write! (write-with keep))
  (define (say what e) (ask-choice w (word what (store-file keep)) (list (word 'ok)) void #:detail (exn-message e)))
  (define (readable? p) (with-handlers ([exn:fail? (lambda (_) #f)]) ((read-with keep) p) #t))
  ;; without the file the window shows a new value, which its close asks to save somewhere
  (with-handlers ([exn:fail? (lambda (e) (say 'not-saved e))])
    (make-directory* folder)
    (define wrong
      (and (file-exists? p) (with-handlers ([exn:fail? values]) ((read-with keep) p) #f)))
    (define aside (and wrong (unused-name p)))
    (when aside (rename-file-or-directory p aside))
    (unless (file-exists? p) (write! (signal-peek (opened-work o)) p))
    (document-open! d p)
    (when wrong
      (define copy (for/first ([c (in-list (earlier-copies (copies-of p)))] #:when (readable? (earlier-copy-file c))) c))
      (define (go-back)
        (define r ((read-with keep) (earlier-copy-file copy)))
        (signal-update! (opened-work o) (lambda (w) (work-restart w (car r) #:steps (cdr r) #:data->value (store-data->value keep)))))
      (ask-choice w (word 'own-file-unreadable (store-file keep))
                  (if copy (map word '(use-earlier-copy start-anew)) (list (word 'ok)))
                  (lambda (answer) (when (and copy (eqv? answer 0)) (go-back)))
                  #:default 0 #:detail (word 'own-file-aside (path->string (file-name-from-path aside)) (exn-message wrong)))))
  (void))
(define (unused-name p)
  (for/or ([n (in-naturals 1)])
    (define q (beside p (format " unreadable ~a" n)))
    (and (not (file-exists? q)) q)))

(define (menus-of a o)
  (define-values (d state keep commands) (values (opened-document o) (opened-work o) (app*-keep a) (opened-commands o)))
  (define theirs (and (app*-menus a) ((app*-menus a) o)))
  (if (menu-bar*? theirs) theirs (apply menu-bar (append
   (if (and d (not (store-file keep)))
       (list (bar-menu (word 'file-menu)
                       (append (document-menu d)
                               (if (store-steps? keep) (list menu-separator (action 'save-without-steps (word 'save-without-steps) #:run (lambda () (document-save-copy! d #:content work-forget-steps)))) '()))))
       '())
   (list (bar-menu (word 'edit-menu)
                   (append (if state (list (work-undo-action state) (work-redo-action state) menu-separator) '())
                           (edit-menu #:commands '(cut copy paste select-all)))))
   (cond [theirs theirs]
         [(null? commands) '()]
         [else (list (bar-menu (word 'commands-menu) commands))])))))

;; ---- running ------------------------------------------------------------------------------------------

(define (app-run a [files '()] #:settings [settings #f] #:about [about #f])
  (define keep (app*-keep a))
  (define names-files? (and keep (not (store-file keep))))
  (define started? #f)
  (keep-settings! (app*-name a))
  (define (open files)
    (if (and names-files? (pair? files)) (for ([f (in-list files)]) (app-open a f)) (app-open a))
    (unless started?
      (set! started? #t)
      (when names-files? (offer-recovery! (app*-name a) (lambda (r) (open-new a (lambda (d) (document-recover! d r))))))))
  (run-application open #:id (app*-id a) #:name (app*-name a) #:files files #:settings settings #:about about))
