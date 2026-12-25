#lang racket/base
;; The door (layer 8; docs/DESIGN.md §13.6, rally #366): one documented way for a program outside the process, a script
;; or a model, to read what a window means and to do what a person could do in it. It serves the tree assistive
;; technology is given (accessibility-bridge.rkt's window-node) and runs the actions that tree offers, so a client can
;; see and do what a screen reader's user can, and nothing else.
;;
;;   (open-door windows #:name #:act? #:directory) -> a door
;;       windows: the windows it shows, a list, or a thunk that gives the list now (it runs on the interface thread).
;;       #:name: what the program is called in the door's file. #:act? #f: a client reads and can do nothing.
;;       #:directory: where the door's file goes, (door-directory) unless given
;;   (door-close! d)   (door? v)   (door-file d)   (door-port d)   door-version
;;
;; There is no door until a program opens one: requiring this module listens to nothing, and nothing in the
;; environment opens one.
;;
;; Who can come in. The door listens on the loopback address only, so nothing reaches it from another machine. Its
;; first line must carry the door's token, 256 random bits kept in a file only the person who runs the program can
;; read (base/door-wire.rkt). So a client is a program of the same person on the same machine. A connection that
;; has not said the token within `hello-seconds` is closed.
;;
;; What a client gets. For each window: its title and size, and the tree of its nodes with role, name, value, states,
;; bounds, the names of the actions and the plain extras. On request a node's text and its selection. It can run an
;; action a node offers, with a string, a number, a boolean, nothing, or two positions as the argument.
;; What it never gets: the value, text, selection or length of a node whose states have 'protected (a password's
;; field: elements/text-field.rkt with #:obscured?), though it may set one; what a node presents (semantics' #:presents,
;; the application's own value); the clipboard; pixels; anything of a window the program did not name.
;;
;; The format (door-version 1). Lines of JSON, a request and then its reply; "id" is given back as it came.
;;   {"op":"hello","version":1,"token":T}        -> {"ok":true,"version":1,"application":NAME,"can":["read","act"],"operations":[S]}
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
;;       no-such-window, no-such-node, no-such-action, not-allowed, failed
;; A node's id stays the same for as long as the node is there. An event has no "id" and no "ok"; a client that asked for none
;; gets none, so one written before there were any reads what it always did.
;;
;; This module has the connections; what each request does is in door-operations.rkt, a table. Each connection has two threads.
;; One reads a request, has it answered and waits until the reply is out before it reads the next, so there is never more than
;; one reply in the making. The other alone writes: replies, and events, of which at most one of a kind waits for each window. So
;; nothing here grows with a client that does not read, and the interface thread, where events arise, writes nothing. A client that
;; takes nothing of its reply for `stalled-seconds` is let go.
(require racket/contract/base racket/tcp json (only-in racket/os getpid)
         "../base/door-wire.rkt" "door-operations.rkt"
         (only-in "window.rkt" window?)
         (only-in "../tree/owner.rkt" check-program))
(define windows/c (or/c (listof window?) (-> (listof window?))))
(provide
 door-version stalled-seconds
 (contract-out
  [open-door (->* (windows/c) (#:name string? #:act? boolean? #:directory path-string?) door?)]
  [door? (-> any/c boolean?)]
  [door-close! (-> door? void?)]
  [door-file (-> door? path?)]
  [door-port (-> door? exact-positive-integer?)]))

(define hello-seconds 5)
(define most-connections 16)
(define stalled-seconds (make-parameter 30))    ; as it is when a connection comes in; for tests

;; visitors: the clients that are in, as keys. The token is never printed.
(struct door (name file port token served custodian visitors [flush #:mutable] [closed? #:mutable])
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

(define (open-door windows #:name [name "rally"] #:act? [act? #t] #:directory [directory (door-directory)])
  (check-program 'open-door)
  (define cust (make-custodian))
  (define listener (parameterize ([current-custodian cust]) (tcp-listen 0 8 #f "127.0.0.1")))
  (define port (let-values ([(_here port _there _port) (tcp-addresses listener #t)]) port))
  (define token (fresh-token))
  (set! doors-opened (add1 doors-opened))
  (define file
    (path->complete-path
     (build-path directory (format "~a-~a-~a.json" (file-name-of name) (getpid) doors-opened))))
  (define d (door name file port token (make-served (if (procedure? windows) windows (lambda () windows)) act?) cust
                  (make-hasheq) #f #f))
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
    ;; its threads ended with the custodian, so they do not say it
    (for ([v (in-list (hash-keys (door-visitors d)))]) (visitor-leave! v))
    (hash-clear! (door-visitors d)))
  (void))

;; ---- connections ----------------------------------------------------------------------------------

;; Each connection's ports are in a custodian of their own, so closing them is one call; its thread is in the door's,
;; so it ends by itself when a read fails and gives its place back.
(define (accept-loop d listener)
  (define places (make-semaphore most-connections))
  (let loop ()
    (define cust (make-custodian (door-custodian d)))
    (define-values (in out)
      (with-handlers ([exn:fail:network? (lambda (_) (sleep 0.1) (values #f #f))])
        (parameterize ([current-custodian cust]) (tcp-accept listener))))
    (cond
      [(and in (semaphore-try-wait? places))
       (thread (lambda ()
                 (dynamic-wind void
                               (lambda () (serve d in out cust))
                               (lambda () (semaphore-post places) (custodian-shutdown-all cust)))))]
      [else (custodian-shutdown-all cust)])
    (loop)))

(define (serve d in out cust)
  (define greeted? (box #f))
  (thread (lambda () (sleep hello-seconds) (unless (unbox greeted?) (custodian-shutdown-all cust))))
  (define mouth (make-mouth out))
  (define (say h) (unless (mouth-say mouth h) (custodian-shutdown-all cust)))
  (define v (visit (door-served d) (lambda (key event) (mouth-note mouth key event))))
  ;; the other side went, or was closed for saying nothing: the connection ends. A line that cannot be read is
  ;; answered, where there is still someone to answer, and ends it too
  (with-handlers ([exn:fail? (lambda (e)
                               (with-handlers ([exn:fail? void])
                                 (when (unbox greeted?)
                                   (say (failure (json-null) "bad-request" (exn-message e))))))])
    (define hello (read-message in))
    (unless (eof-object? hello)
      (define reply (greet d hello))
      (when (hash-ref reply 'ok)
        (set-box! greeted? #t)
        (hash-set! (door-visitors d) v #t))
      (say reply)
      (when (hash-ref reply 'ok)
        (let loop ()
          (define m (read-message in))
          (unless (eof-object? m)
            (say (answer v m))
            (loop))))))
  (when (hash-ref (door-visitors d) v #f)
    (hash-remove! (door-visitors d) v)
    (visitor-leave! v)))

(define (greet d m)
  (define id (hash-ref m 'id (json-null)))
  (define token (hash-ref m 'token #f))
  (define can (allowed-operations (door-served d)))
  (cond
    [(not (and (equal? (hash-ref m 'op #f) "hello") (string? token) (same-token? token (door-token d))))
     (failure id "refused" "the first line is a hello with this door's token")]
    [(not (eqv? (hash-ref m 'version #f) door-version))
     (hash-set (failure id "version" (format "this door speaks version ~a" door-version)) 'versions (list door-version))]
    [else (hasheq 'id id 'ok #t 'version door-version 'application (door-name d)
                  'can (if (member "act" can) '("read" "act") '("read")) 'operations can)]))

;; ---- what is written to a client ------------------------------------------------------------------

;; The thread that alone writes to out. pending: the keys of the events that it has not come to yet. progress: goes up with
;; every piece that the client took.
(struct mouth (writer pending progress))
(define piece 65536)
(define (make-mouth out)
  (define pending (make-hash))
  (define progress (box 0))
  (define (write! h)
    (define line (message->bytes h))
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
