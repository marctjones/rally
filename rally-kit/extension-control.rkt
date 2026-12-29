#lang racket/base
;; The person's side of extensions (rally #503): for an application that runs code that nobody vouches for (rally/extensions), but only what the
;; person turned on, with what the person allowed.
;;
;;   (define counter (extension-offer (extension-digest folder) "Counter" (lambda (may) (start-extension file #:name "Counter" #:operations ops #:may may))
;;                                    #:operations ops))
;;   (define control (make-extension-control "Notes" (lambda () (list w)) (list counter) #:allowed kept #:on-allowed keep!))
;;   (extension-switches control)          for the settings: a switch for each. Turning one on asks first, and says what it may do
;;   (extension-frame control counter)     where it shows: its view, with whose it is and a button that stops it above; nothing while it is off
;;   (extension-running control counter)   a signal: the extension, or #f. For its commands and its other views
;;   (extension-control-stop! control)     stops them all, as when the application quits
;;
;; What the person allowed is a table from an offer's key to 'read, 'ask or 'act; #:on-allowed is given the new one, for the application to keep. The
;; key is to be the digest of the extension's files, so that one that was changed is asked about again. Those that are in #:allowed start at once.
;;
;; The alerts are the system's, and the switches and the frame's button are the person's alone: a door's client can't use them.
(require racket/contract/base racket/string "../rally/main.rkt" "../rally/element.rkt" "../rally/door.rkt" "../rally/door-tools.rkt" "../rally/extensions.rkt"
         "words.rkt" "private/parts.rkt" "private/asked-switch.rkt")
(define allowed/c (and/c hash? immutable? (hash/c string? (or/c 'read 'ask 'act))))
(provide
 (contract-out
  [extension-offer (->* (string? string? (-> (or/c 'read 'ask 'act) extension?)) (#:operations (listof door-operation?)) extension-offer?)]
  [extension-offer? (-> any/c boolean?)]
  [make-extension-control (->* (string? (-> (listof window?)) (listof extension-offer?)) (#:allowed allowed/c #:on-allowed (-> allowed/c any)) extension-control?)]
  [extension-control? (-> any/c boolean?)]
  [extension-switches (-> extension-control? element?)]
  [extension-frame (->* (extension-control? extension-offer?) (#:view symbol? #:kept-keys (listof any/c)) element?)]
  [extension-running (-> extension-control? extension-offer? signal?)]
  [extension-control-stop! (-> extension-control? void?)]))

(struct offer (key name start operations))
(define extension-offer? offer?)
(define (extension-offer key name start #:operations [operations '()]) (offer key name start operations))

;; running: offer -> a signal of its extension, or #f. problem: offer -> a signal of why it could not be started, or #f
(struct control (name windows offers [allowed #:mutable] on-allowed started problems))
(define extension-control? control?)
(define (make-extension-control name windows offers #:allowed [allowed (hash)] #:on-allowed [on-allowed void])
  (define (each) (for/hasheq ([o (in-list offers)]) (values o (signal #f))))
  (define c (control name windows offers allowed on-allowed (each) (each)))
  (for ([o (in-list offers)] #:when (hash-has-key? allowed (offer-key o))) (start! c o (hash-ref allowed (offer-key o))))
  c)

(define (started-of c o)
  (hash-ref (control-started c) o (lambda () (raise-arguments-error 'extension-control "the control was made without this offer" "offer" (offer-name o)))))
(define (extension-running c o)
  (define started (started-of c o))
  (computed (lambda () (define e (signal-ref started)) (and e (not (eq? (signal-ref (extension-state e)) 'ended)) e))))

(define (start! c o may)
  (define problem (hash-ref (control-problems c) o))
  (signal-set! problem #f)
  (with-handlers ([exn:fail? (lambda (x) (signal-set! problem (exn-message x)))]) (signal-set! (started-of c o) ((offer-start o) may))))
(define (stop! c o)
  (define e (signal-peek (started-of c o)))
  (when e (extension-stop! e))
  (signal-set! (started-of c o) #f))
(define (extension-control-stop! c) (for ([o (in-list (control-offers c))]) (stop! c o)))
(define (keep! c allowed)
  (set-control-allowed! c allowed)
  ((control-on-allowed c) allowed))

;; ---- the question ------------------------------------------------------------------------------------------

;; What it may ask for, by the title of each request, in the three levels
(define (powers o)
  (define (of kind word)
    (define titles (for*/list ([op (in-list (offer-operations o))] [t (in-value (door-operation-tool op))] #:when (eq? (door-tool-kind t) kind)) (door-tool-title t)))
    (if (null? titles) '() (list (kit-word word (string-join titles ", ")))))
  (string-join (append (of 'read 'extension-reads) (of 'ask 'extension-asks) (of 'act 'extension-acts)) " "))
(define (ask-for c o answered)
  (define acts? (ormap (lambda (op) (eq? (door-tool-kind (door-operation-tool op)) 'act)) (offer-operations o)))
  (define choices
    (append (list (cons (kit-word (if acts? 'allow 'turn-on)) 'act))
            (if acts? (list (cons (kit-word 'read-and-ask) 'ask)) '())
            (list (cons (kit-word 'cancel) #f))))
  (ask ((control-windows c)) (kit-word 'extension-ask (offer-name o))
       (string-join (filter (lambda (s) (not (string=? s ""))) (list (kit-word 'extension-detail (control-name c)) (powers o) (if acts? (kit-word 'extension-less) ""))) " ")
       (map car choices) (sub1 (length choices))
       (lambda (n) (answered (and n (cdr (list-ref choices n)))))))

(define (extension-switches c)
  (door-read-only
   (apply column #:gap 12
          (for/list ([o (in-list (control-offers c))])
            (define asking? #f)
            (define on? (computed (lambda () (and (signal-ref (extension-running c o)) #t))))
            (define (turn! wanted?)
              (cond
                [(not wanted?) (stop! c o) (keep! c (hash-remove (control-allowed c) (offer-key o)))]
                [(hash-ref (control-allowed c) (offer-key o) #f) => (lambda (may) (start! c o may))]     ; it ended by itself: no new question
                [(not asking?)
                 (set! asking? #t)
                 (ask-for c o (lambda (may)
                                (set! asking? #f)
                                (when may
                                  (start! c o may)
                                  (keep! c (hash-set (control-allowed c) (offer-key o) may)))))]))
            (column #:gap 2 #:align 'start
                    (switch (offer-name o) #:checked? on? #:on-change turn!)
                    (text (said-of c o) #:wrap? #t #:live 'polite #:style-class 'secondary #:visible? (signal-map (lambda (s) (not (string=? s ""))) (said-of c o))))))))
;; Why it is off although it was turned on, or that it does not answer
(define (said-of c o)
  (computed (lambda ()
              (define e (signal-ref (started-of c o)))
              (or (signal-ref (hash-ref (control-problems c) o))
                  (and e (or (signal-ref (extension-ending e)) (and (eq? (signal-ref (extension-state e)) 'slow) (kit-word 'extension-slow))))
                  ""))))

;; ---- where it shows -----------------------------------------------------------------------------------------

(define (extension-frame c o #:view [view 'main] #:kept-keys [kept-keys '()])
  (signal-view (extension-running c o)
               (lambda (e)
                 (if e
                     (column #:gap 8 #:align 'stretch
                             (door-read-only
                              (row #:gap 8 #:padding 6 #:align 'center #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 6)
                                   (text (kit-word 'extension-from (offer-name o)) #:style-class 'secondary)
                                   (text (said-of c o) #:grow 1 #:wrap? #t #:live 'polite #:foreground 'caution)
                                   (button (kit-word 'stop) #:key 'stop #:action (lambda () (stop! c o)))))
                             (extension-view e #:view view #:kept-keys kept-keys))
                     (column)))))
