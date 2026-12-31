#lang racket/base
;; An element's own properties set, cleared, bound to a signal and watched, and what a callback property holds called.
(require racket/contract/base "../property.rkt" "../fault.rkt" "../signal.rkt" "../invoker.rkt" "../action.rkt" "../change-hooks.rkt"
         "type.rkt" "node.rkt" "slots.rkt" "reading.rkt" "marks.rkt" "attached.rkt")
(provide set-local! bind-property! check-bound-values? element-binding set-uncontrolled! changed! watch-properties! set-property!
         clear-property! run-callback!)

;; Whether el clips decides where all in it shows, past el's edge too, so that is painted again: both what shows before the
;; change and what shows after it.
;; Until the reads go by the numbers (rally #799), what an element was given is kept twice: in `locals` by name, and by number (slots.rkt).
(define (set-local! el name v)
  (change-locals! el name (hash-set (element-locals el) name v)
                  (lambda (i) (slot-set! el i v))))
(define (clear-local! el name)
  (change-locals! el name (hash-remove (element-locals el) name)
                  (lambda (i) (slot-clear! el i))))
;; by-number!: the same change, made to the slots, given the property's number
(define (change-locals! el name locals by-number!)
  (define host (and (eq? name 'clip-children?) (element-host (element-root el))))
  (when host ((tree-host-subtree host) el '(paint)))
  (set-element-locals! el locals)
  (let ([i (slot-index el name)]) (when i (by-number! i)))
  (when host ((tree-host-subtree host) el '(paint))))

;; A property that follows a signal: its local value is the signal's, now and after
;; each change. Binding is one way, as in gui-easy: data flows down, and a control reports a change
;; through its callback without writing into the signal; the caller decides whether to store it.
;; The element observes the signal while it is in a root (link!, below). One in no root hears nothing,
;; costs nothing when the signal changes, and leaves nothing behind on it; it takes the signal's value
;; as it joins a root. The observer holds the element weakly all the same, for a root that is dropped
;; without being closed.
(define (bind-property! el name o)
  (define p (the-property el name))
  (set-local! el name (signal-peek o))
  (hash-set! (hash-ref! (element-data el) 'bindings make-hasheq) name o)
  (define wb (make-weak-box el))
  (define (follow! v)
    (define e (weak-box-value wb))
    (cond [e (check-bound-value e p o v) (set-checked-property! e p v)]
          [else signal-drop]))
  (link! el name
         (lambda ()
           (begin0 (signal-observe-weakly! o follow!)
                   (invoke-callback #:element el #:name name (lambda ()
                                      (define v (signal-peek o))
                                      (unless (equal? v (hash-ref (element-locals el) name none)) (follow! v))))))))
;; A bound property's later values meet its contract too, or the element keeps the value it has and
;; the error, which names the signal, goes to the invoker: the code that set the signal is at fault,
;; not the painter that would have met the value. check-bound-values? turns the check off.
(define check-bound-values? (make-parameter #t))
(define (check-bound-value el p o v)
  (when (and (check-bound-values?) (not (property-accepts? p v)))
    (raise-refused (element-made-site el)
     (element-type-name (type-of el))
     (format "the signal bound to #:~a took a value the property does not accept" (property-spec-name p))
     "expected" (unquoted-printing-string (format "~a" (contract-name (property-spec-contract p))))
     "given" v "signal" o)))
(define (element-binding el name) (hash-ref (element-datum el 'bindings (hasheq)) name #f))
;; A control's own change to a property (a checkbox's checked?, a field's text): it takes effect when
;; the property is not bound to a signal (an uncontrolled control). A bound one shows what the
;; signal says, so the change shows once the caller's callback stores it.
(define (set-uncontrolled! el name v)
  (unless (element-binding el name)
    ;; the person's, for carry-state!: with what the element was given before
    (hash-ref! (hash-ref! (element-data el) 'touched make-hasheq) name (lambda () (hash-ref (element-locals el) name none)))
    (set-property! el name v)))

(define (changed! el p)
  (note-element! el (property-spec-name p))
  ;; inherited values, and enabled? and visible?, which hold for a whole subtree, reach the descendants
  (cond
    [(context-name? (property-spec-name p))
     (context-changed!)
     (invalidate-subtree! el (property-spec-affects p))]
    [else (invalidate! el (property-spec-affects p))])
  ;; the texts that go by it look again (elements/text/inlines.rkt)
  (when (eq? (property-spec-name p) 'recognizers)
    (for ([e (in-list (cons el (element-descendants el)))]) ((element-datum e 'recognizers-changed void))))
  (define watchers (element-datum el 'watchers #f))
  (when watchers
    (for ([w (in-list watchers)] #:when (memq (property-spec-name p) (car w))) ((cdr w)))))
;; Runs proc after each change of a property of el's own that names has, however it came (a set, a signal, a
;; rebuild): for a control made of several elements, one of which shows what another's properties say.
(define (watch-properties! el names proc)
  (for ([n (in-list names)]) (the-property el n))
  (hash-update! (element-data el) 'watchers (lambda (ws) (append ws (list (cons names proc)))) '()))
(define (set-property! el name v)
  (unbroken
    (define p (the-property el name))
    (unless (or (equal? (hash-ref (element-locals el) name none) v) (property-accepts? p v)) (refuse-value el p v))
    (set-checked-property! el p v)))
;; The same for a value that was looked at already, as a signal's is, or that nobody wants looked at (check-bound-values?).
(define (set-checked-property! el p v)
  (unbroken
    (define name (property-spec-name p))
    (unless (equal? (hash-ref (element-locals el) name none) v)
      (check-thread! 'set-property! el)
      (set-local! el name v)
      (changed! el p))))
;; A value that a property's contract refuses would be met by the layout or the painter, and stop the whole window there (#507).
(define (refuse-value el p v)
  (raise-arguments-error 'set-property! "the property does not accept this value"
                         "element" (unquoted-printing-string (format "~a" (element-type-name (type-of el))))
                         "property" (unquoted-printing-string (format "#:~a" (property-spec-name p)))
                         "expected" (unquoted-printing-string (format "~a" (contract-name (property-spec-contract p))))
                         "given" v))
(define (clear-property! el name)
  (unbroken
    (define p (the-property el name))
    (when (hash-has-key? (element-locals el) name)
      (check-thread! 'clear-property! el)
      (clear-local! el name)
      (changed! el p))))

;; What a callback property (or a key binding) holds, called through the invoker, exactly once: an
;; action, a thunk or a value callback. Nothing happens when it is #f.
(define (run-callback! el name . args)
  (define f (property el name))
  (when f (apply perform #:element el #:name name f args))
  (void))
