#lang racket/base
;; What the language (syntax.rkt; docs/LANGUAGE.md, rally #597) does when a program runs. All of it is plain procedures, so that another
;; notation can use it too.
;;
;;   (follow thunk)            a constructor's argument: the thunk's value when it read no signal, and else a signal of it. So an argument
;;                             that nothing can change costs one call, whatever functions it goes through
;;   (follow-child thunk)      the same for what stands in a container: an element that depends on state becomes a place that is made
;;                             again when the state changes. #f and nothing at all (when, void) are no child, and several stand in a row or
;;                             a column as the container has them
;;   (choose-child which makers)   one of several, by the number that which gives, or none: what is there stays while the number does
;;   (live-ref v)              the value now of what a state's, a derived value's or a parameter's name stands for: a signal or a constant
;;   (live-set! who v new)     sets it, or says that it can't be set
;;   (keep-with! s set)        what a signal of something kept is set with (kept.rkt)
;;   (call-as-step label group thunk)     what thunk changes of what is kept is one step
;;   (add-commands el cs)      el with these commands
;;   (each-child items key make options)   one element for each item, kept while its key is there; make gets a signal of its item
;;   (note-reads thunk)        -> whether live names were read outside every argument and derived value while it ran
(require racket/list "../base/site.rkt" "../tree/signal.rkt" (submod "../tree/signal.rkt" language) "../tree/element.rkt" "../base/geom.rkt" "../mechanisms/layout.rkt" "../runtime/root.rkt" (only-in "../runtime/reload.rkt" stand-for!)
         "../elements/signal-view.rkt")
(provide add-commands keep-with! call-as-step (rename-out [now-step current-step]) step-label step-group step-author
         follow follow-name derived-of follow-child choose-child live-ref live-set! writer each-child without-reading value-now start-noting! stop-noting!)

;; ---- names ------------------------------------------------------------------------------------------

;; While a definition of a module, a window or a part is evaluated: the name of the first state read, or #t for one without a name
(define noting? #f)
(define noted #f)
(define (start-noting!) (set! noting? #t) (set! noted #f))
(define (stop-noting! who where)
  (define read noted)
  (set! noting? #f)
  (set! noted #f)
  (when read
    (raise-arguments-error who (string-append "this definition read state once, and would not follow it\n"
                                              "  for a value that follows it, write (derived name value) in place of (define name value)\n"
                                              "  to keep the value of now, write (define name (snapshot value))")
                           "state read" (unquoted-printing-string (format "~a" read)) "at" (unquoted-printing-string where))))
;; What thunk gives now, on purpose
(define (value-now thunk)
  (define was noting?)
  (set! noting? #f)
  (begin0 (without-reading thunk) (set! noting? was)))
(define (live-ref v)
  (cond [(signal? v)
         (when (and noting? (not noted) (not (being-read?))) (set! noted (or (object-name v) "a state")))
         (kept (signal-ref v))]
        [else v]))
(define (live-set! who v new)
  (when (being-read?)
    (raise-arguments-error who "it is set by something that is being shown or derived, which would never end; set it where something happens, as in an #:action" "new value" new))
  (define kept-by (and (signal? v) (hash-ref keepers v #f)))
  (unless (or kept-by (writable-signal? v))
    (raise-arguments-error who "it can't be set: what was given for it is not a state" "value" (live-ref v)))
  (if kept-by (kept-by (kept new) #f) (signal-set! v (kept new)))
  (void))
;; What is kept with undo (kept.rkt): the signal of its value -> what sets it, a procedure of the new value and whether a control wrote it,
;; as a field does with each letter
(define keepers (make-ephemeron-hasheq))
(define (keep-with! s set) (hash-set! keepers s (lambda (new typed?) (set new typed?))))
;; What is kept and changes while thunk runs is one step with this name; group: joins it with the last one of the same group
(struct step ([label #:mutable] group [author #:mutable] [open? #:mutable]))    ; open?: a command's, whose title gives way to the first name that is said in it
(define current-step #f)
(define (now-step) current-step)
(define (call-as-step label group thunk #:author [author #f] #:open? [open? #f])
  (define was current-step)
  (when (and was (step-open? was) (not open?)) (set-step-label! was label) (set-step-author! was author) (set-step-open?! was #f))
  (dynamic-wind (lambda () (set! current-step (or was (step label (or group (gensym)) author open?))))
                (lambda () (call-with-transaction thunk))
                (lambda () (set! current-step was))))
;; A text that is kept doesn't change by itself: Rhombus's String is only such a one
(define (kept v) (if (string? v) (string->immutable-string v) v))
;; For a control that writes to what it shows: a procedure, or #f when that can't be written to
(define (writer v)
  (define kept-by (and (signal? v) (hash-ref keepers v #f)))
  (cond [kept-by (lambda (new) (kept-by (kept new) #t) (void))]
        [(writable-signal? v) (lambda (new) (signal-set! v (kept new)) (void))]
        [else #f]))

;; ---- arguments --------------------------------------------------------------------------------------

;; What stands in a branch, as (text problem) in (when problem (text problem)), must not hear of the change that ends the branch: it has no
;; right value then, and its element is about to go. So each signal made in a branch asks first whether the branch still stands, and keeps its
;; last value if not. standing?: such a question of what is being made now, or #f outside every branch
(define standing? #f)
(define (in-branch still? thunk)
  (define was standing?)
  (dynamic-wind (lambda () (set! standing? still?)) thunk (lambda () (set! standing? was))))
(define (branch-in outer still?) (if outer (lambda () (and (outer) (still?))) still?))
(define (while-standing thunk)
  (define still? standing?)
  (cond [still? (define last #f)
                (define ran? #f)        ; it is made only where the branch stands
                (lambda () (when (or (not ran?) (still?)) (set! last (thunk)) (set! ran? #t)) last)]
        [else thunk]))
(define (derived-of thunk name) (computed (while-standing thunk) #:name name))
;; A name as an argument
(define (follow-name v) (if (and standing? (signal? v)) (computed (while-standing (lambda () (signal-ref v)))) v))

(define (deref v) (if (signal? v) (signal-ref v) v))
;; -> the value of now, and a signal of it, or #f when it can't change
(define (value-and-signal thunk)
  (define s (computed (while-standing (lambda () (deref (thunk))))))
  (define v (signal-peek s))
  (values v (if (reads-nothing? s) #f s)))
(define (follow thunk)
  (define-values (v s) (value-and-signal thunk))
  (or s v))
(define (child? v) (or (not v) (void? v) (element? v) (inputs? v) (and (pair? v) (andmap child? v))))
(define (follow-child thunk [several column])
  ;; each run makes other elements, so what stands in those of the run before is over
  (define outer standing?)
  (define run 0)
  (define s
    (computed (while-standing
               (lambda ()
                 (set! run (add1 run))
                 (define mine run)
                 (in-branch (branch-in outer (lambda () (or constant? (begin (signal-ref s) (eqv? run mine)))))
                            (lambda () (deref (thunk))))))))
  (define constant? #f)
  (define v (signal-peek s))
  (set! constant? (reads-nothing? s))
  (cond [constant? (if (void? v) #f v)]
        [(child? v) (changing-place s values several)]
        [else s]))
(define (choose-child which makers [several column])
  (define outer standing?)
  (define-values (n s) (value-and-signal which))
  (define (made n)
    (cond [n (in-branch (if s (branch-in outer (lambda () (eqv? (signal-ref s) n))) outer) (vector-ref makers n))]
          [else #f]))
  (define first-made (without-reading (lambda () (made n))))
  (cond [(and s (child? first-made)) (changing-place s made several first-made)]
        [s (computed (while-standing (lambda () (deref (made (signal-ref s))))))]      ; no element after all, but what one shows
        [(void? first-made) #f]
        [else first-made]))

;; For what a window's body declares: el with these commands beside its own. It gets no element around it, which would not fill the window as it does
(define (add-commands el cs)
  (set-property! el 'commands (append (property el 'commands) cs))
  el)

;; ---- a place whose element changes ------------------------------------------------------------------

;; It takes the size, and the wishes to its container, of the element in it; without one it takes no room.
(define-element changing
  #:intrinsic (lambda (el) (define k (content el)) (if k (intrinsic-size k) (size 0.0 0.0)))
  #:min-content (lambda (el) (define k (content el)) (if k (min-content-width k) 0.0))
  #:layout (lambda (el c)
             (define k (content el))
             (cond [k (define s (layout-child! k c)) (place-child! k 0 0) s]
                   [else (size 0.0 0.0)])))
(define (content el) (define ks (element-children el)) (and (pair? ks) (car ks)))

;; several: what makes one element of several, which stand as they would in the container itself
(define (changing-place s make several [first-made #f])
  (define el (changing))
  (hash-set! (element-data el) 'chooses-its-child #t)      ; so it takes over nothing for later when it is empty (tree/element/carrying.rkt)
  (define shown (void))
  (define (one v) (if (and (pair? v) (pair? (cdr v))) (several v) v))
  (define (show! v)
    (unless (eq? v shown)
      (set! shown v)
      (put! el (without-reading (lambda () (one (make v)))))))
  (cond [first-made (set! shown (signal-peek s)) (put! el (without-reading (lambda () (one first-made))))]
        [else (show! (signal-peek s))])
  ;; the signal must not hold el, as in runtime/view.rkt
  (define wb (make-weak-box el))
  (hash-set! (element-data el) 'show show!)
  (define (follow! v)
    (define e (weak-box-value wb))
    (if e ((hash-ref (element-data e) 'show) v) signal-drop))
  (link! el 'children (lambda () (begin0 (signal-observe-weakly! s follow!) (follow! (signal-peek s)))))
  el)

;; What the person did to the element before, and the focus, go over to the one that takes its place
(define (put! el v)
  (define old (content el))
  (define new
    (cond [(or (not v) (void? v)) #f]
          [(element? v) v]
          [(inputs? v) (if old (update-element! old v) (inputs->element v))]
          [else (car v)]))
  (unless (eq? old new)
    (define r (element-root-of el))
    (define focused (and r (root-focused r)))
    (when (and old new)
      (carry-state! old new (lambda (from to) (when (and focused (eq? from focused)) (root-focus! r to)))))
    (set-children! el (if new (list new) '())))
  (cond [new (stand-for! el new)]
        [else (set-property! el 'visible? #f)]))

;; ---- one element for each item ----------------------------------------------------------------------

(define (each-child items key make kws vals)
  (define all (if (signal? items) items (signal items)))
  ;; key -> item. One table, kept up with the list: where only items changed, only they are put in again
  (define table (make-hash))
  (define was #f)       ; the list it holds, or #f while it holds none in whole
  (define by-key
    (computed (lambda ()
                (define now (signal-ref all))
                (define before was)
                (set! was #f)
                (let loop ([a before] [b now])
                  (cond [(eq? a b) (void)]
                        [(and (pair? a) (pair? b) (eq? (car a) (car b))) (loop (cdr a) (cdr b))]
                        [(and (pair? a) (pair? b) (equal? (key (car a)) (key (car b)))) (hash-set! table (key (car b)) (car b)) (loop (cdr a) (cdr b))]
                        [else (hash-clear! table) (for ([x (in-list now)]) (hash-set! table (key x) x))]))
                (set! was now)
                table)
              #:equal? (lambda (a b) #f)))
  (define outer standing?)
  ;; what is shown follows its item by itself, so the view is given the keys alone: an element stays while its key does
  (define keys (computed (lambda () (let ([now (signal-ref all)]) (if (list? now) (map key now) now)))))
  (define options (sort (cons (cons '#:key values) (map cons kws vals)) keyword<? #:key car))
  (keyword-apply keyed-view (map car options) (map cdr options)
                 (list keys
                       (lambda (k)
                         (define last (hash-ref (signal-peek by-key) k))     ; what an item that is gone was, for whoever still asks
                         (define item (pick (lambda (items) (set! last (hash-ref items k last)) last) by-key))
                         (in-branch outer (lambda () (without-reading (lambda () (make item)))))))))
