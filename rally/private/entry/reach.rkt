#lang racket/base
;; What an owner's code may reach (rally #411; docs/DESIGN.md section 5, "Views from other code"): the functions of rally/element,
;; rally/test and rally that lead out of an element to the rest of its window, as the public modules give them. The program's code
;; gets what Rally's own modules get. Code that runs under an owner (tree/owner.rkt) gets as far as its own view:
;;
;;   element-parent, element-ancestors, element-root      stop at the edge of the view
;;   root-focused, root-hit, root-hovered, root-caret-rect, root-overlays    say what is the owner's, and #f or nothing of the rest
;;   root-focus!, root-open-overlay!, root-close-overlay!, root-dismiss-overlay!    refuse what is not the owner's
;;   fire!                                                reaches the element and what of the owner's it is in
;;   everything else that takes a root                    is refused, unless the whole root is the owner's: a tree it made for itself
;;
;;   set-theme-source!                                    is refused: it changes the look of every window
;;
;; The program's other settings refuse an owner's code where they are defined (check-program), as focus! does. Rally's own modules never require this one: a control that an owner uses opens its menu as it does for the program.
(require "../base/contract.rkt" racket/contract/combinator (for-syntax racket/base racket/syntax)
         "../tree/owner.rkt" (prefix-in raw: (submod "../tree/element-author.rkt" checked)) (only-in "../tree/element.rkt" element-within-reach? element?)
         (prefix-in raw: (submod "../runtime/root.rkt" checked)) (only-in "../runtime/root/state.rkt" fire-within!) (only-in "../mechanisms/input.rkt" event?)
         (prefix-in raw: (only-in (submod "../drawing/theme.rkt" checked) set-theme-source!)))

;; The contract that Rally's own module gives the function, so that it is written once.
(define (contract-of f)
  (or (value-contract f) (error 'reach "~a has no contract" f)))

(define (own-root? r) (or (not (current-owner)) (element-within-reach? (raw:root-element r))))
(define (refuse who what v)
  (raise-arguments-error who (format "an owner's code cannot ~a" what) "owner" (owner-name (current-owner)) "given" v))
(define (check-own who el) (unless (element-within-reach? el) (refuse who "use an element that is not its own" el)))
(define (own el) (and el (element-within-reach? el) el))

;; (define-whole-root name ...)   each as the module root.rkt has it, for a root that is the caller's own; the root comes first
(define-syntax (define-whole-root stx)
  (syntax-case stx ()
    [(_ name ...)
     (with-syntax ([(raw ...) (for/list ([n (in-list (syntax->list #'(name ...)))]) (format-id n "raw:~a" n))]
                   [(checked ...) (generate-temporaries #'(name ...))])
       #'(begin
           (define checked
             (let ([f raw])
               (procedure-rename
                (make-keyword-procedure
                 (lambda (kws vals r . args)
                   (unless (own-root? r) (refuse 'name "do this to a window that is not its own" r))
                   (keyword-apply f kws vals r args))
                 (lambda (r . args)
                   (unless (own-root? r) (refuse 'name "do this to a window that is not its own" r))
                   (apply f r args)))
                'name)))
           ...
           (provide (contract-out [rename checked name (contract-of raw)] ...))))]))
(define-whole-root
  focus-order root-add-frame-hook! root-add-key-hook! root-close! root-cursor root-dismiss-overlays! root-drag-ended! root-drag-leave!
  root-drag-over! root-drag-preview root-dragged root-drop! root-edits root-element root-frame! root-gesture! root-key! root-modal
  root-natural-size root-needs-frame? root-next-deadline root-paint! root-paint-element! root-paint-popup! root-perform! root-pointer!
  root-popup-damage root-remove-frame-hook! root-remove-key-hook! root-resize! root-set-popup-host! root-set-theme! root-text-input!
  root-theme-changed! root-tick! root-tooltip)

(define-syntax (provide-within stx)
  (syntax-case stx ()
    [(_ name ...)
     (with-syntax ([(raw ...) (for/list ([n (in-list (syntax->list #'(name ...)))]) (format-id n "raw:~a" n))])
       #'(provide (contract-out [name (contract-of raw)] ...)))]))
(provide-within
  element-parent element-ancestors element-root root-focused root-hit root-hovered root-caret-rect root-overlays root-focus!
  root-open-overlay! root-close-overlay! root-dismiss-overlay! fire! set-theme-source!)

(define (element-parent el) (own (raw:element-parent el)))
(define (element-ancestors el)
  (let loop ([up (raw:element-ancestors el)])
    (if (and (pair? up) (own (car up))) (cons (car up) (loop (cdr up))) '())))
(define (element-root el)
  (cond [(current-owner) (let up ([e el]) (define p (element-parent e)) (if p (up p) e))]
        [else (raw:element-root el)]))

(define (root-focused r) (own (raw:root-focused r)))
(define (root-hit r x y) (own (raw:root-hit r x y)))
(define (root-hovered r) (own (raw:root-hovered r)))
(define (root-caret-rect r) (and (or (own-root? r) (root-focused r)) (raw:root-caret-rect r)))
(define (root-overlays r) (filter own (raw:root-overlays r)))

(define (root-focus! r el)
  (cond [el (check-own 'root-focus! el)]
        ;; the focus is only the owner's to give up when it has it
        [(not (or (own-root? r) (root-focused r))) (refuse 'root-focus! "take the focus from what is not its own" r)])
  (raw:root-focus! r el))
(define root-open-overlay!
  (procedure-rename
   (make-keyword-procedure
    (lambda (kws vals r el)
      (unless (own-root? r)
        (check-own 'root-open-overlay! el)
        (for ([k (in-list kws)] [v (in-list vals)])
          (case k
            [(#:kind) (when (eq? v 'modal) (refuse 'root-open-overlay! "shut the window behind an overlay" v))]
            [(#:focus #:from #:pass-through) (when v (check-own 'root-open-overlay! v))])))
      (keyword-apply raw:root-open-overlay! kws vals (list r el))))
   'root-open-overlay!))
(define (root-close-overlay! r el) (check-own 'root-close-overlay! el) (raw:root-close-overlay! r el))
(define (root-dismiss-overlay! r el) (check-own 'root-dismiss-overlay! el) (raw:root-dismiss-overlay! r el))
(define (fire! el e)
  (cond [(current-owner) (check-own 'fire! el) (fire-within! el e)]
        [else (raw:fire! el e)]))
(define (set-theme-source! thunk)
  (check-program 'set-theme-source!)
  (raw:set-theme-source! thunk))
