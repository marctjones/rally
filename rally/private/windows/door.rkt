#lang racket/base
;; The door (layer 8; docs/DESIGN.md §13.6, rally #366): one documented way for a program outside the process, a script
;; or a model, to read what a window means and to do what a person could do in it. It serves the tree assistive
;; technology is given (accessibility-bridge.rkt's window-node) and runs the actions that tree offers, so a client can
;; see and do what a screen reader's user can, and nothing else.
;;
;;   (open-door windows #:name #:directory #:ask #:operations #:window-access) -> a door
;;       windows: the windows it shows, a list, or a thunk that gives the list now (it runs on the interface thread).
;;       #:name: what the program is called in the door's file.
;;       #:directory: where the door's file goes, (door-directory) unless given
;;       #:ask: (name answer), called on the interface thread when a client comes that shows no pass of this door, to
;;       ask the person. name: what the client calls itself, cleaned for showing. (answer 'act), (answer 'ask), (answer 'read) or (answer 'refuse)
;;       lets it in or not, once, from any thread; the client waits for it. The answer holds for that client: the reply to its hello has a
;;       pass, with which it comes again without a question until the door closes. A no is kept by the name. After
;;       `most-refusals` refusals the door asks no more, and refuses; so it does when `most-left` clients in a row went before the person had answered.
;;       Between two questions there are `pause-ms`, so that a press meant for one does not answer the next. With #f any client with the token comes in.
;;       One that takes three arguments is also given a signal, #f until the client has gone with no answer: then the question is to be taken away (rally #650)
;;       #:operations: requests of the program's own (door-operations.rkt's door-operation, rally #649). A door has these
;;       and no others, unless the program says more (rally #736):
;;       #:window-access: what clients may do with the windows themselves. #f, nothing; 'read, read them and all their text; 'act, also run any
;;       action in them. One with neither would give nothing, and is an error
;;   (door-clients d)   a signal: the names of the clients that are in now, each once, sorted
;;   (open-door/table table windows ...)   for door-development.rkt: a door with other operations
;;   (door-close! d)   (door? v)   (door-file d)   (door-port d)   door-version
;;
;; There is no door until a program opens one: requiring this module listens to nothing, and nothing in the
;; environment opens one.
;;
;; Who can come in. The door listens on the loopback address only, so nothing reaches it from another machine. Its
;; first line must carry the door's token, 256 random bits kept in a file only the person who runs the program can
;; read (base/door-wire.rkt). So a client is a program of the same person on the same machine. A connection that
;; has not said the token within `hello-seconds` is closed. Until it has, it takes no client's place: there are `most-connections`
;; places for clients, and of the others the one that has waited longest goes when there are more than `most-waiting`. A client
;; with the token and no place is told `refused` and closed, and runs no action (rally #545).
;;
;; What a client gets, where the program lets it have the windows. For each window: its title and size, and the tree of its nodes with role, name, value, states,
;; bounds, the names of the actions and the plain extras. On request a node's text and its selection. It can run an
;; action a node offers, with a string, a number, a boolean, nothing, or two positions as the argument.
;; What it never gets: the value, text, selection or length of a node whose states have 'protected (a password's
;; field: elements/text-field.rkt with #:obscured?), though it may set one; what a node presents (semantics' #:presents,
;; the application's own value); the clipboard; pixels; anything of a window the program did not name.
;;
;; The format (door-version 1). Lines of JSON, a request and then its reply; "id" is given back as it came.
;;   {"op":"hello","version":1,"token":T[,"client":S][,"pass":P]}
;;                                               -> {"ok":true,"version":1,"application":NAME,"can":["read","ask","act"],"operations":[S][,"pass":P]}
;;   {"op":"windows"}                            -> {"ok":true,"windows":[{"window":N,"title":S,"active":B,"width":W,"height":H}]}
;;   {"op":"tree","window":N[,"node":ID]}        -> {"ok":true,"version":1,"window":N,"focus":ID or null,"root":NODE}
;;       NODE: {"id":ID,"role":S,"control":S or null,"name":S or null,"value":S, a number or null,"states":[S],"actions":[S],
;;              "bounds":[x,y,w,h],"extras":{...},"children":[NODE]}
;;   {"op":"text","window":N,"node":ID}          -> {"ok":true,"text":S or null,"protected":B[,"selection":[a,c],"length":L]}
;;   {"op":"act","window":N,"node":ID,"action":S[,"arg":V]}   -> {"ok":true}
;;   {"op":"watch","window":N[,"on":false]}      -> {"ok":true}, and from then on, between replies, the events
;;       {"event":"changed","window":N}          the window's tree says something else than it did. Not how, and not how often
;;       {"event":"closed","window":N}
;;   a failure: {"ok":false,"error":{"code":S,"message":S}}, code one of refused, version, bad-request, unknown-op,
;;       no-such-window, no-such-node, no-such-action, not-allowed, busy, failed
;;   {"op":NAME[,"input":{...}]}                 -> {"ok":true,"result":V}, for a request of the program's own
;;   "pass", from a door that asks the person: what lets the same client in again as it was, under the name it had then.
;;   "client" is what the client calls itself: what a person is asked about. It proves nothing; any program can say any name.
;; A node's id stays the same for as long as the node is there. An event has no "id" and no "ok"; a client that asked for none
;; gets none, so one written before there were any reads what it always did.
;;
;; This module has the connections; what each request does is in door-operations.rkt, a table. Each connection has two threads, and a third
;; while a request runs, which hears when the client ends its connection (while-listening, rally #650).
;; One reads a request, has it answered and waits until the reply is out before it reads the next, so there is never more than
;; one reply in the making. The other alone writes: replies, and events, of which at most one of a kind waits for each window. So
;; nothing here grows with a client that does not read, and the interface thread, where events arise, writes nothing. A client that
;; takes nothing of its reply for `stalled-seconds` is let go.
(require racket/contract/base racket/list racket/string racket/tcp json (only-in racket/os getpid) (only-in racket/port peek-bytes-avail!-evt)
         "../base/door-wire.rkt" (only-in "../base/door-own.rkt" window-access/c) "door-operations.rkt"
         (only-in "window.rkt" window?)
         (only-in "../tree/element.rkt" element?) (only-in "../tree/signal.rkt" signal signal? signal-post!)
         (only-in "../tree/invoker.rkt" invoke-callback) (only-in "window.rkt" call-soon)
         (only-in "../tree/owner.rkt" check-program))
(define windows/c (or/c (listof window?) (-> (listof window?))))
(define ask/c (or/c #f (procedure-arity-includes/c 2) (procedure-arity-includes/c 3)))
(define answer/c (-> (or/c 'act 'ask 'read 'refuse) any))
(provide
 door-version stalled-seconds
 (contract-out
  [open-door (->* (windows/c) (#:name string? #:directory path-string? #:ask ask/c
                             #:operations (listof door-operation?) #:window-access window-access/c) door?)]
  [open-door/table (->* (hash? windows/c) (#:name string? #:directory path-string? #:ask ask/c) door?)]
  [door-clients (-> door? signal?)]
  [door? (-> any/c boolean?)]
  [door-close! (-> door? void?)]
  [door-file (-> door? path?)]
  [door-port (-> door? exact-positive-integer?)]))

(define hello-seconds 5)
(define most-connections 16)
(define most-waiting 64)
(define most-hello-bytes 65536)
(define most-refusals 3)
(define most-left 10)
(define pause-ms 500)
(define stalled-seconds (make-parameter 30))    ; as it is when a connection comes in; for tests

;; visitors: the clients that are in -> (cons name ended), ended a semaphore that is posted once it has gone. The token is never printed.
;; clients: the signal of their names. asker: #f, or who asks the person.
;; question: for a door that asks nobody who comes in, and so cannot tell one client from another
(struct door (name file port token served table custodian visitors clients asker question [flush #:mutable] [closed? #:mutable])
  #:property prop:custom-write
  (lambda (d out mode)
    (fprintf out "#<door: ~a on port ~a~a>" (door-name d) (door-port d) (if (door-closed? d) ", closed" ""))))

(struct exn:door exn:fail (code))
(define (refuse code message . vs)
  (raise (exn:door (apply format message vs) (current-continuation-marks) code)))
(define (failure id code message)
  (hasheq 'id id 'ok #f 'error (hasheq 'code code 'message message)))

;; ---- opening and closing --------------------------------------------------------------------------

(define doors-opened 0)


(define (open-door windows #:name [name "rally"] #:directory [directory (door-directory)] #:ask [ask #f]
                   #:operations [own '()] #:window-access [access #f])
  (when (and (null? own) (not access))
    (raise-arguments-error 'open-door "this door would give nothing: name the program's own requests with #:operations, or let clients read the windows with #:window-access 'read, or also use them with 'act"
                           "name" name))
  (open-door/table (operations-with own access) windows #:name name #:directory directory #:ask ask))
(define (open-door/table table windows #:name [name "rally"] #:directory [directory (door-directory)] #:ask [ask #f])
  (check-program 'open-door)
  (define cust (make-custodian))
  (define listener (parameterize ([current-custodian cust]) (tcp-listen 0 32 #f "127.0.0.1")))
  (define port (let-values ([(_here port _there _port) (tcp-addresses listener #t)]) port))
  (define token (fresh-token))
  (set! doors-opened (add1 doors-opened))
  (define file
    (path->complete-path
     (build-path directory (format "~a-~a-~a.json" (file-name-of name) (getpid) doors-opened))))
  (define d (door name file port token (make-served (if (procedure? windows) windows (lambda () windows)) (hash-has-key? table "act")) table cust
                  (make-hasheq) (signal '()) (and ask (asker ask (make-hash) (make-hash) (make-semaphore 1) (box 0) (box 0) (box -inf.0) (box void))) (make-semaphore 1) #f #f))
  (with-handlers ([exn:fail? (lambda (e) (custodian-shutdown-all cust) (raise e))])
    (write-door-file! file (hasheq 'rally-door door-version 'name name 'pid (getpid) 'port port 'token token)))
  ;; the file goes when the program exits, however it was left
  (set-door-flush! d (plumber-add-flush! (current-plumber) (lambda (_) (remove-file! d))))
  (parameterize ([current-custodian cust])
    (thread (lambda () (accept-loop d listener))))
  d)

(define (file-name-of name)
  (define safe (regexp-replace* #rx"[^A-Za-z0-9._-]" name "_"))
  (if (regexp-match? #rx"[A-Za-z0-9]" safe) safe "rally"))

(define (remove-file! d)
  (with-handlers ([exn:fail:filesystem? void])
    (when (file-exists? (door-file d)) (delete-file (door-file d)))))

(define (door-close! d)
  (unless (door-closed? d)
    (set-door-closed?! d #t)
    (remove-file! d)
    (plumber-flush-handle-remove! (door-flush d))
    (custodian-shutdown-all (door-custodian d))
    (when (door-asker d) ((unbox (asker-withdraw! (door-asker d)))))
    ;; its threads ended with the custodian, so they do not say it
    (for ([(v in) (in-hash (hash-copy (door-visitors d)))])
      (semaphore-post (cdr in))      ; a question that the client put to the person hears of it
      (visitor-leave! v))
    (hash-clear! (door-visitors d))
    (tell-clients! d))
  (void))

(define (tell-clients! d)
  (signal-post! (door-clients d) (sort (remove-duplicates (map car (hash-values (door-visitors d)))) string<?)))

;; ---- asking the person ----------------------------------------------------------------------------

;; passes: what a client that was let in was given -> its admission. no: the names that were refused. turn: one question at a time.
;; refused: how many times it was no. left: how many clients went without an answer since the last one. over: when the last question went
;; away, in ms. withdraw!: a box with what takes the question that is open now away.
(struct asker (proc passes no turn refused left over withdraw!))
;; may: 'act, 'ask, 'read or 'refuse. name: what the person was asked about. pass: what it may come again with, or #f. question: held while
;; the client, by whichever of its connections, has a question open
(struct admission (may name pass question))
(define (refused name) (admission 'refuse name #f #f))

;; -> an admission. pass: what the client says it was given, or #f. gone: ready once the client has gone. On the client's thread, which waits. One
;; that goes meanwhile is let in to nothing.
(define (may-come-in a name pass gone)
  (define went (refused name))
  (define (known)
    (or (and (string? pass) (hash-ref (asker-passes a) pass #f))
        (and (hash-ref (asker-no a) name #f) (refused name))))
  (define (in-turn proc)
    (if (eq? (sync (asker-turn a) gone) gone)
        went
        (dynamic-wind void proc (lambda () (semaphore-post (asker-turn a))))))
  (or (known)
      (in-turn
        (lambda ()
          (cond
            [(known)]
            [(or (>= (unbox (asker-refused a)) most-refusals) (>= (unbox (asker-left a)) most-left)) (refused name)]
            [(eq? (sync/timeout (max 0 (/ (- (+ (unbox (asker-over a)) pause-ms) (current-inexact-monotonic-milliseconds)) 1000)) gone) gone) went]
            [else
             (define said (make-channel))
             ;; the first answer counts; one that nobody waits for any more is let go with the door
             (define answered (make-semaphore 1))
             (define (answer v) (when (semaphore-try-wait? answered) (thread (lambda () (channel-put said v)))) (void))
             ;; a program that is not told that the client went leaves its question there, and the next one waits until it is answered
             (define told? (procedure-arity-includes? (asker-proc a) 3))
             (define gone? (signal #f))
             (define checked-answer (contract answer/c answer 'door 'ask))
             (when told? (set-box! (asker-withdraw! a) (lambda () (signal-post! gone? #t))))
             (call-soon (lambda ()
                          (invoke-callback #:name 'ask #:default #f
                                           (lambda ()
                                             (with-handlers ([void (lambda (e) (answer 'refuse) (raise e))])
                                               (if told? ((asker-proc a) name checked-answer gone?) ((asker-proc a) name checked-answer)))))))
             (define v (if told? (sync said gone) (channel-get said)))
             (define withdraw! (unbox (asker-withdraw! a)))
             (set-box! (asker-withdraw! a) void)
             (set-box! (asker-over a) (current-inexact-monotonic-milliseconds))
             (set-box! (asker-left a) (if (eq? v gone) (add1 (unbox (asker-left a))) 0))
             (cond
               [(eq? v gone) (withdraw!) went]
               [(eq? v 'refuse)
                (hash-set! (asker-no a) name #t)
                (set-box! (asker-refused a) (add1 (unbox (asker-refused a))))
                (refused name)]
               [else
                (define in (admission v name (fresh-token) (make-semaphore 1)))
                (hash-set! (asker-passes a) (admission-pass in) in)
                in])])))))

;; What a client says it is called, for a question to the person: on one line, short, and nothing that turns the writing round, cannot be seen, or
;; ends the quotation marks that a question puts it in
(define (client-name v)
  (define s (if (string? v) v ""))
  (define plain (list->string (for/list ([c (in-string s 0 (min 400 (string-length s)))]
                                         #:unless (or (unseen? c) (and (not (char-whitespace? c)) (memq (char-general-category c) '(cc cf cs co cn)))))
                                (cond [(char-whitespace? c) #\space] [(quotation-mark? c) #\'] [else c]))))
  (define trimmed (string-normalize-spaces plain))
  (cond [(string=? trimmed "") "a program that gives no name"]
        [(> (string-length trimmed) 60) (string-append (substring trimmed 0 59) "\u2026")]
        [else trimmed]))

;; Letters and marks that show nothing (Unicode's Default_Ignorable_Code_Point, those that are no controls), and the empty Braille cell
(define (unseen? c)
  (define n (char->integer c))
  (or (memv n '(#x34F #x115F #x1160 #x17B4 #x17B5 #x2800 #x3164 #xFFA0))
      (<= #x180B n #x180F) (<= #xFE00 n #xFE0F) (<= #xE0000 n #xE0FFF)))
(define (quotation-mark? c)
  (or (memq (char-general-category c) '(pi pf)) (memv c (string->list "\"\u201A\u201E\u2033\u275D\u275E\u300C\u300D\u300E\u300F\u301D\u301E\u301F\uFF02"))))

;; ---- connections ----------------------------------------------------------------------------------

;; The connections that have not shown the token yet, by their custodians, the newest first
(struct entrance (lock [waiting #:mutable]))
(define (make-entrance) (entrance (make-semaphore 1) '()))
(define (wait-at! e cust)
  (define longest
    (call-with-semaphore (entrance-lock e)
      (lambda ()
        (define all (cons cust (entrance-waiting e)))
        (define-values (stay go) (split-at all (min most-waiting (length all))))
        (set-entrance-waiting! e stay)
        go)))
  (for-each custodian-shutdown-all longest))
;; -> whether it was still waiting: one that was let go is not
(define (leave-entrance! e cust)
  (call-with-semaphore (entrance-lock e)
    (lambda ()
      (define all (entrance-waiting e))
      (set-entrance-waiting! e (remq cust all))
      (and (memq cust all) #t))))

;; Each connection's ports are in a custodian of their own, so closing them is one call; its thread is in the door's,
;; so it ends by itself when a read fails and gives its place back.
(define (accept-loop d listener)
  (define places (make-semaphore most-connections))
  (define e (make-entrance))
  (let loop ()
    (define cust (make-custodian (door-custodian d)))
    (define-values (in out)
      (with-handlers ([exn:fail:network? (lambda (_) (sleep 0.1) (values #f #f))])
        (parameterize ([current-custodian cust]) (tcp-accept listener))))
    (cond
      [in
       (wait-at! e cust)
       (define placed? #f)
       (define (take-place!)
         (set! placed? (and (leave-entrance! e cust) (semaphore-try-wait? places)))
         placed?)
       (define serving
         (thread (lambda ()
                   (dynamic-wind void
                                 (lambda () (serve d in out cust take-place!))
                                 (lambda ()
                                   (leave-entrance! e cust)
                                   (when placed? (semaphore-post places))
                                   (custodian-shutdown-all cust))))))
       (thread (lambda ()
                 (sync/timeout hello-seconds serving)
                 (when (leave-entrance! e cust) (custodian-shutdown-all cust))))]
      [else (custodian-shutdown-all cust)])
    (loop)))

;; take-place!: called once the client has shown the token; -> whether there was a place for it
;; What thunk gives. Meanwhile gone, a semaphore, is posted when the other side ends what it sends: the client's thread is in the thunk and reads
;; nothing then. What came before the end is left there to be read. One that sends more than that ahead is let go, since its end could not be seen.
(define most-ahead most-line-bytes)
(define (while-listening in gone let-go! thunk)
  (define done (make-semaphore 0))
  (define listener
    (thread
     (lambda ()
       (define buffer (make-bytes 4096))
       (with-handlers ([exn:fail? (lambda (_) (semaphore-post gone))])
         (let loop ([skip 0])
           (define n (sync (wrap-evt (semaphore-peek-evt done) (lambda (_) #f)) (peek-bytes-avail!-evt buffer skip #f in)))
           (cond [(eof-object? n) (semaphore-post gone)]
                 [(not n) (void)]
                 [(> (+ skip n) most-ahead) (semaphore-post gone) (let-go!)]
                 [else (loop (+ skip n))]))))))
  ;; it has let go of the port before the next read
  (dynamic-wind void thunk (lambda () (semaphore-post done) (thread-wait listener))))

(define (serve d in out cust take-place!)
  (define ended (make-semaphore 0))
  (define gone (semaphore-peek-evt ended))
  (define in? #f)
  (define mouth (make-mouth out))
  (define (let-go!) (custodian-shutdown-all cust))
  (define (say h) (unless (mouth-say mouth h) (let-go!)))
  (define v #f)
  (define (leave!)
    (when (and v (hash-ref (door-visitors d) v #f))
      (hash-remove! (door-visitors d) v)
      (tell-clients! d)
      (visitor-leave! v)))
  ;; the other side went, or was closed for saying nothing: the connection ends. A line that cannot be read is
  ;; answered, where there is still someone to answer, and ends it too
  (define (converse)
   (with-handlers ([exn:fail? (lambda (e)
                               (with-handlers ([exn:fail? void])
                                 (when in?
                                   (say (failure (json-null) "bad-request" (exn-message e))))))])
    (define hello (read-message in most-hello-bytes))
    (unless (eof-object? hello)
      (define-values (reply let-in)
        (greet d hello (lambda () (set! in? (take-place!)) in?)
               (lambda (ask) (while-listening in ended let-go! (lambda () (ask gone))))))      ; the person may take longer than hello-seconds
      (when let-in
        (set! v (visit (door-served d) (lambda (key event) (mouth-note mouth key event)) 
                        #:may (admission-may let-in) #:gone gone #:name (admission-name let-in) #:question (admission-question let-in)))
        (hash-set! (door-visitors d) v (cons (admission-name let-in) ended))
        (tell-clients! d))
      (say reply)
      (when (hash-ref reply 'ok)
        (let loop ()
          (define m (read-message in))
          (unless (eof-object? m)
            (say (while-listening in ended let-go! (lambda () (answer v m (door-table d)))))
            (loop)))))))
  ;; however it ends
  (dynamic-wind void converse leave!))

;; -> the reply, and the admission of a client that is let in, or #f. take-place!: called once it has shown the token. listening: calls what
;; it is given with an event that is ready once the client has gone
(define (greet d m take-place! listening)
  (define id (hash-ref m 'id (json-null)))
  (define token (hash-ref m 'token #f))
  (cond
    [(not (and (equal? (hash-ref m 'op #f) "hello") (string? token) (same-token? token (door-token d))))
     (values (failure id "refused" "the first line is a hello with this door's token") #f)]
    [(not (eqv? (hash-ref m 'version #f) door-version))
     (values (hash-set (failure id "version" (format "this door speaks version ~a" door-version)) 'versions (list door-version)) #f)]
    [(not (take-place!)) (values (failure id "refused" (format "this door takes ~a connections, and has them already" most-connections)) #f)]
    [else
     (define name (client-name (hash-ref m 'client #f)))
     (define in (if (door-asker d) (listening (lambda (gone) (may-come-in (door-asker d) name (hash-ref m 'pass #f) gone))) (admission 'act name #f (door-question d))))
     (cond
       [(eq? (admission-may in) 'refuse) (values (failure id "refused" "the person at the program did not let this client in") #f)]
       [else
        (define can (allowed-operations (visit (door-served d) void #:may (admission-may in)) (door-table d)))
        (define said
          (hasheq 'id id 'ok #t 'version door-version 'application (door-name d)
                  'can (kinds (door-table d) can) 'operations can))
        (values (if (admission-pass in) (hash-set said 'pass (admission-pass in)) said) in)])]))

;; What a client that may ask for these can do: "read", and "ask" and "act" where there is a request for it
(define (kinds table names)
  (define all (for/list ([n (in-list names)]) (operation-capability (hash-ref table n))))
  (cons "read" (for/list ([k '(ask act)] #:when (memq k all)) (symbol->string k))))

;; ---- what is written to a client ------------------------------------------------------------------

;; The thread that alone writes to out. pending: the keys of the events that it has not come to yet. progress: goes up with
;; every piece that the client took.
(struct mouth (writer pending progress))
(define piece 65536)
(define (make-mouth out)
  (define pending (make-hash))
  (define progress (box 0))
  (define (write! h)
    (define line (within-limit h (message->bytes h)))
    (for ([from (in-range 0 (bytes-length line) piece)])
      (write-bytes line out from (min (bytes-length line) (+ from piece)))
      (flush-output out)
      (set-box! progress (add1 (unbox progress)))))
  (define (loop)
    (define next (thread-receive))
    ;; the key goes first: what changes while the event is written is told by another
    (when (car next) (hash-remove! pending (car next)))
    (write! (cadr next))
    (when (caddr next) (semaphore-post (caddr next)))
    (loop))
  ;; once a write fails the client is gone, and the reader hears it too
  (mouth (thread (lambda () (with-handlers ([exn:fail? void]) (loop)))) pending progress))

;; The line of h, or of a failure in its place when the client would not read one so long (rally #562).
(define (within-limit h line)
  (if (<= (bytes-length line) most-line-bytes)
      line
      (message->bytes (failure (hash-ref h 'id (json-null)) "too-large"
                               (format "the reply is ~a bytes long, and a line holds ~a; ask for a part of it, such as one node"
                                       (bytes-length line) most-line-bytes)))))

;; Has h written and waits until it is: -> whether it was. Not when the client is gone or took nothing for too long
(define (mouth-say m h)
  (define done (make-semaphore 0))
  (thread-send (mouth-writer m) (list #f h done) void)
  (let wait ([before (unbox (mouth-progress m))])
    (define heard (sync/timeout (stalled-seconds) done (thread-dead-evt (mouth-writer m))))
    (define now (unbox (mouth-progress m)))
    (cond [(eq? heard done) #t]
          [heard (semaphore-try-wait? done)]
          [(= now before) #f]
          [else (wait now)])))

(define (mouth-note m key event)
  (unless (hash-ref (mouth-pending m) key #f)
    (hash-set! (mouth-pending m) key #t)
    (thread-send (mouth-writer m) (list key event #f) void)))
