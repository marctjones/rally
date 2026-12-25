#lang racket/base
;; Global shortcuts (layer 1; rally #361): keys that call the program while another one has the keyboard.
;;
;;   (set-global-key! '(meta shift #\n) capture-note)    -> #t, or #f when the host cannot have it
;;   (remove-global-key! '(meta shift #\n))
;;   (host-offers? 'global-keys)
;;
;; The keys are written as any shortcut (keys.rkt) and run an action (action.rkt), as an event of the program's. Given again,
;; a key gets the new action.
;;
;; A host service (tree/service.rkt): a global-keys, made of
;;   (add! chord title pressed) -> whether the system has it, or has been asked for it; pressed is a thunk for the
;;                             interface thread, to be queued as a host-call
;;   (remove! chord)         gives back one that add! took
;;   (offered?)              whether this desktop has any, as a Linux one may not
;; A chord is keys.rkt's: a key, or modifiers and a key. GNOME and KDE ask the person, who may choose other keys or none, so
;; there #t says only that they are asked.
(require racket/contract/base "action.rkt" "keys.rkt" "service.rkt"
         (only-in "owner.rkt" check-program))

;; A key that types would be taken from every program there is.
(define (types-text? spec)
  (define chord (key-chord spec))
  (if (pair? chord)
      (and (equal? (car chord) 'shift) (char? (cadr chord)))
      (char? chord)))
(define global-key/c
  (and/c key-spec/c (flat-named-contract "a key that types no text: a function key, or one with a modifier besides Shift"
                                         (lambda (spec) (not (types-text? spec))))))
(provide
 (contract-out
  [set-global-key! (-> global-key/c action? boolean?)]
  [remove-global-key! (-> global-key/c void?)]
  [make-global-keys (->* ((-> any/c string? (-> any) boolean?) (-> any/c any)) ((-> boolean?)) global-keys?)]
  [memory-global-keys (-> global-keys?)]
  [global-keys? (-> any/c boolean?)]
  [headless-global-key! (-> global-key/c boolean?)]))

;; held: chord -> what runs when it is pressed, an event of the program's
(struct global-keys (add! remove! offered? held)
  #:property prop:host-service (lambda (g) (and ((global-keys-offered? g)) 'global-keys)))
(define (make-global-keys add! remove! [offered? (lambda () #t)]) (global-keys add! remove! offered? (make-hash)))

;; The headless stand-in, in which every key is free.
(define (memory-global-keys) (make-global-keys (lambda (chord title pressed) #t) void))

(define (press! g chord)
  (define run (hash-ref (global-keys-held g) chord #f))
  (when run (run))
  (and run #t))

(define (set-global-key! spec act)
  (check-program 'set-global-key!)
  (define g (host-service global-keys? #:start? #t))
  (define chord (key-chord spec))
  (cond
    [(not g) #f]
    [(or (hash-has-key? (global-keys-held g) chord)
         ((global-keys-add! g) chord (action-title act) (lambda () (press! g chord))))
     (hash-set! (global-keys-held g) chord (host-callback act))
     #t]
    [else #f]))

(define (remove-global-key! spec)
  (define g (host-service global-keys?))
  (define chord (key-chord spec))
  (when (and g (hash-has-key? (global-keys-held g) chord))
    (hash-remove! (global-keys-held g) chord)
    ((global-keys-remove! g) chord))
  (void))

;; The headless host: the person presses it in another program. -> whether it is one of this program's
(define (headless-global-key! spec)
  (define g (host-service global-keys?))
  (and g (press! g (key-chord spec))))
