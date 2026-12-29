#lang racket/base
;; A client of the door (layer 0; docs/DESIGN.md §13.6, rally #366): a script, in a process of its own, that reads the
;; windows of a program that opened a door (windows/door.rkt) and acts in them. It speaks the format of
;; base/door-wire.rkt and loads nothing else of Rally, so it starts as fast as Racket does. A client in another
;; language needs only the format.
;;
;;   (door-directory)                   the folder of the files of this person's doors
;;   (door-addresses #:directory dir)   the doors this person's programs have open, by their files: door-address-name,
;;                                      -pid, -port and -file. A program that was killed may have left its file
;;   (door-connect [to] #:directory dir #:as name)   to: an address, the name a program gave its door, or #f for the only one
;;                                      there is. #:as: what this client calls itself, for a program that asks the person whether to
;;                                      let it in; the call then waits for the answer. Raises exn:fail:door (code no-door, or what the door answered).
;;                                      A door that asks gives a pass to whom the person let in. This process keeps it, for that door and that name, and
;;                                      shows it when it connects again, so that all its connections are one client. Nothing else gets it
;;   (door-disconnect! c)
;;   (door-windows c)                   a hash for each window: 'window (its number) 'title 'active 'width 'height
;;   (door-tree c window)               the window's root node, a hash: 'id 'role 'name 'value 'states 'actions 'bounds
;;                                      'extras 'children. Strings, as JSON has them: 'role is "button"
;;   (door-find c window #:role #:name #:value #:states)   the one node that matches; none, or several, is an error
;;   (door-find-all c window ...)       every one, in tree order
;;   (door-text c window node)          its text now, or #f for a password's
;;   (door-act! c window node action [arg])   runs an action the node offers; arg: a string, a number, a boolean, or a pair
;;                                      of positions
;;   (door-watch! c window [on?])       asks to be told when the window changes or closes; on? #f: no longer
;;   (door-wait c #:timeout seconds)    the next such event, a hash: 'event ("changed" or "closed") and 'window; #f when none came in
;;                                      that time. Between two calls several changes are one event
;;   (door-request c op fields)         one request as the format has it, for what has no function here
;;   A window is its number or its hash; a node is its id or its hash.
(require racket/contract/base racket/list racket/tcp json "door-wire.rkt")
(define window/c (or/c exact-positive-integer? hash?))
(define node/c (or/c exact-positive-integer? hash?))
(define name/c (or/c #f string? regexp?))
;; events: those that came while a reply was waited for, the oldest first
(struct door-connection (in out [next-id #:mutable] [events #:mutable]))
(define finder/c   ; it needs door-connection? at once
  (->* (door-connection? window/c) (#:role (or/c #f symbol? string?) #:name name/c #:value (or/c #f string? real? regexp?)
                                    #:states (listof (or/c symbol? string?)))
       any))
(provide
 (contract-out
  [struct (exn:fail:door exn:fail) ([message string?] [continuation-marks continuation-mark-set?] [code string?])]
  [door-address? (-> any/c boolean?)]
  [door-address-name (-> door-address? string?)]
  [door-address-pid (-> door-address? exact-nonnegative-integer?)]
  [door-address-port (-> door-address? exact-positive-integer?)]
  [door-address-file (-> door-address? path?)]
  [door-directory (-> path?)]
  [door-addresses (->* () (#:directory path-string?) (listof door-address?))]
  [door-connect (->* () ((or/c #f string? door-address?) #:directory path-string? #:as (or/c #f string?)) door-connection?)]
  [current-passes (parameter/c box?)]      ; for tests, in which another client is another table
  [door-connection? (-> any/c boolean?)]
  [door-disconnect! (-> door-connection? void?)]
  [door-request (->* (door-connection? string?) ((and/c hash? immutable?)) hash?)]
  [door-windows (-> door-connection? (listof hash?))]
  [door-tree (-> door-connection? window/c hash?)]
  [door-find finder/c]
  [door-find-all finder/c]
  [door-text (-> door-connection? window/c node/c (or/c #f string?))]
  [door-watch! (->* (door-connection? window/c) (boolean?) void?)]
  [door-wait (->* (door-connection?) (#:timeout (or/c #f (>=/c 0))) (or/c #f hash?))]
  [door-act! (->* (door-connection? window/c node/c (or/c symbol? string?))
                  ((or/c #f string? real? boolean? (cons/c exact-integer? exact-integer?)))
                  void?)]))

(struct exn:fail:door exn:fail (code))
(define (fail code message . vs)
  (raise (exn:fail:door (apply format message vs) (current-continuation-marks) code)))

;; The token is not shown when an address is printed.
(struct door-address (name pid port file token)
  #:property prop:custom-write
  (lambda (a out mode) (fprintf out "#<door-address: ~a, process ~a>" (door-address-name a) (door-address-pid a))))

(define (door-addresses #:directory [directory (door-directory)])
  (if (directory-exists? directory)
      (for*/list ([f (in-list (sort (directory-list directory #:build? #t) path<?))]
                  #:when (regexp-match? #rx"[.]json$" (path->string f))
                  [v (in-value (read-door-file f))]
                  #:when v)
        (define pid (hash-ref v 'pid 0))
        (door-address (let ([n (hash-ref v 'name #f)]) (if (string? n) n ""))
                      (if (exact-nonnegative-integer? pid) pid 0)
                      (hash-ref v 'port) f (hash-ref v 'token)))
      '()))

;; Whether something listens there: a program that crashed leaves its door's file.
(define (answers? a)
  (with-handlers ([exn:fail:network? (lambda (_) #f)])
    (define-values (in out) (tcp-connect "127.0.0.1" (door-address-port a)))
    (close-input-port in) (close-output-port out)
    #t))

;; What the doors gave this process: (list token port name) -> its place. A token is one door's alone. The port is in it because a door's file
;; can be written anew by others, and what listens at another port is not the door that gave the pass.
;; One connection says hello at a time, so that those made at once lead to one question. holder: a box of the turn that is under way, or
;; #f. A turn also ends when its thread does, as one that is killed while a person has not answered: nobody waits for that.
(struct place (holder [pass #:mutable]))
(struct turn (thread over))
(define current-passes (make-parameter (box (hash))))
(define (place-of address name)
  (define passes (current-passes))
  (define key (list (door-address-token address) (door-address-port address) name))
  (let again ()
    (define now (unbox passes))
    (or (hash-ref now key #f)
        (let ([new (place (box #f) #f)])
          (if (box-cas! passes now (hash-set now key new)) new (again))))))
(define (call-in-turn p thunk)
  (define mine (turn (current-thread) (make-semaphore 0)))
  (define (take!)
    (define now (unbox (place-holder p)))
    (cond [(and now (not (thread-dead? (turn-thread now))))
           (sync/enable-break (thread-dead-evt (turn-thread now)) (semaphore-peek-evt (turn-over now)))
           (when (sync/timeout 0 (semaphore-peek-evt (turn-over now))) (box-cas! (place-holder p) now #f))
           (take!)]
          [(box-cas! (place-holder p) now mine) (void)]
          [else (take!)]))
  (dynamic-wind void
                (lambda () (take!) (thunk))
                (lambda () (box-cas! (place-holder p) mine #f) (semaphore-post (turn-over mine)))))

(define (door-connect [to #f] #:directory [directory (door-directory)] #:as [name #f])
  (define address
    (cond
      [(door-address? to) to]
      [else
       (define found (for/list ([a (in-list (door-addresses #:directory directory))]
                                #:when (or (not to) (string=? to (door-address-name a))))
                       a))
       (cond [(null? found) (fail "no-door" "no program has a door open~a" (if to (format " under the name ~a" to) ""))]
             [(null? (cdr found)) (car found)]
             [else
              (define live (filter answers? found))
              (cond [(null? live) (fail "no-door" "no program has a door open; the files of ~a that ended without closing theirs are still there" (length found))]
                    [(null? (cdr live)) (car live)]
                    [else (fail "no-door" "several programs have a door open: ~a; name one, or give its address"
                                (map door-address-name live))])])]))
  (define mine (place-of address name))
  ;; the turn comes before the connection: a door closes one that says nothing for some seconds, and a person may take longer to answer
  (call-in-turn mine (lambda () (say-hello address name mine))))

(define (say-hello address name mine)
  (define-values (in out)
    (with-handlers ([exn:fail:network?
                     (lambda (e) (fail "no-door" "the program of ~a is gone; its file is still there: ~a"
                                       address (door-address-file address)))])
      (tcp-connect "127.0.0.1" (door-address-port address))))
  (define c (door-connection in out 1 '()))
  (with-handlers ([exn:fail? (lambda (e) (door-disconnect! c) (raise e))])
    (define hello (hasheq 'version door-version 'token (door-address-token address)))
    (define named (if name (hash-set hello 'client name) hello))
    (define pass (place-pass mine))
    (define given (hash-ref (door-request c "hello" (if pass (hash-set named 'pass pass) named)) 'pass #f))
    (when (string? given) (set-place-pass! mine given)))
  c)

(define (door-disconnect! c)
  (close-input-port (door-connection-in c))
  (close-output-port (door-connection-out c))
  (void))

(define (door-request c op [fields (hasheq)])
  (define id (door-connection-next-id c))
  (set-door-connection-next-id! c (add1 id))
  (closed-if-lost (lambda () (write-message (door-connection-out c) (hash-set* fields 'id id 'op op))))
  (define reply
    (let next ()
      (define m (hear c))
      (cond [(event? m) (set-door-connection-events! c (append (door-connection-events c) (list m))) (next)]
            [else m])))
  (cond
    [(eq? (hash-ref reply 'ok #f) #t) reply]
    [else
     (define e (hash-ref reply 'error (hasheq)))
     (fail (hash-ref e 'code "failed") "~a" (hash-ref e 'message "the door refused"))]))

;; A connection that is lost is a closed one, also when the system says so by an error and not by the end of what there is to read: it
;; does when the door closes, or its program ends, with something of the client's unread.
(define (closed-if-lost thunk)
  (with-handlers ([exn:fail:network? (lambda (e) (fail "closed" "the connection to the door is lost: ~a" (exn-message e)))])
    (thunk)))
(define (event? m) (hash-has-key? m 'event))
(define (hear c)
  (define m (closed-if-lost (lambda () (read-message (door-connection-in c)))))
  (when (eof-object? m) (fail "closed" "the door closed the connection"))
  m)

(define (door-watch! c window [on? #t])
  (door-request c "watch" (hash-set (window-fields window) 'on on?))
  (void))
;; Nothing but events comes when no request is out.
(define (door-wait c #:timeout [seconds #f])
  (define waiting (door-connection-events c))
  (cond
    [(pair? waiting) (set-door-connection-events! c (cdr waiting)) (car waiting)]
    [(sync/timeout seconds (door-connection-in c)) (hear c)]
    [else #f]))

(define (number-of v key) (if (hash? v) (hash-ref v key) v))
(define (window-fields window) (hasheq 'window (number-of window 'window)))
(define (node-fields window node) (hash-set (window-fields window) 'node (number-of node 'id)))

(define (door-windows c) (hash-ref (door-request c "windows") 'windows))
(define (door-tree c window) (hash-ref (door-request c "tree" (window-fields window)) 'root))

(define (door-text c window node)
  (define text (hash-ref (door-request c "text" (node-fields window node)) 'text))
  (and (string? text) text))

(define (door-act! c window node action [arg #f])
  (door-request c "act"
                (hash-set* (node-fields window node)
                           'action (if (symbol? action) (symbol->string action) action)
                           'arg (cond [(pair? arg) (list (car arg) (cdr arg))]
                                      [(not arg) (json-null)]
                                      [(and (real? arg) (not (rational? arg))) (json-null)]
                                      [(and (real? arg) (not (exact-integer? arg))) (exact->inexact arg)]
                                      [else arg])))
  (void))

;; ---- finding, as rally/test's find does, in what the door sent ---------------------------------------

(define (word v) (if (symbol? v) (symbol->string v) v))
(define (door-find-all c window #:role [role #f] #:name [name #f] #:value [value #f] #:states [states '()])
  (define (same? wanted v)
    (cond [(not wanted) #t]
          [(regexp? wanted) (and (string? v) (regexp-match? wanted v))]
          [else (equal? wanted v)]))
  (let loop ([n (door-tree c window)])
    (define here?
      (and (same? (word role) (hash-ref n 'role))
           (same? name (hash-ref n 'name))
           (same? value (hash-ref n 'value))
           (for/and ([s (in-list states)]) (and (member (word s) (hash-ref n 'states)) #t))))
    (append (if here? (list n) '()) (append-map loop (hash-ref n 'children)))))

(define (door-find c window #:role [role #f] #:name [name #f] #:value [value #f] #:states [states '()])
  (define found (door-find-all c window #:role role #:name name #:value value #:states states))
  (define (said n) (format "~a ~s" (hash-ref n 'role) (hash-ref n 'name)))
  (define wanted (format "role ~a, name ~s, value ~s, states ~a" role name value states))
  (cond [(null? found) (fail "not-found" "nothing in the window is: ~a" wanted)]
        [(pair? (cdr found)) (fail "not-found" "~a things in the window are: ~a: ~a" (length found) wanted (map said found))]
        [else (car found)]))
