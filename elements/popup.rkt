#lang racket/base
;; popup (layer 4; primitive): content shown above the window, beside the element it is in, while
;; open? holds. It owns placement (below or beside its anchor, flipped and shifted to stay inside the
;; window: geom.rkt's popup-position), dismissal (a press outside or Escape), and returning the focus
;; to where it was. It takes no room among its parent's children.
;;
;;   (button #:action (lambda () (:= open? #t)) (text "Theme")
;;              (popup #:open? open? #:on-dismiss (lambda () (:= open? #f))
;;                     (list-view ...)))
;;
;; open? is a boolean or a signal of one: one way, like every property. Given a signal,
;; the popup shows and hides as it changes, and a dismissal calls on-dismiss for the caller to store
;; #f; given a plain #t, the popup closes itself when dismissed. The anchor is the popup's parent,
;; or #:anchor, a rectangle in the parent's coordinates (a menu bar's title); #:placement is 'below
;; or 'right; #:match-width? gives the content at least the anchor's width.
;; A modal popup (the default: menus, lists) takes the pointer while open, and the focus goes to its
;; content, or to the first element in it that can take it.
(require racket/contract/base racket/list "../geom.rkt" "../private/element.rkt" "../root.rkt"
         (only-in "../look.rkt" focus-margin) "../controls/base.rkt")
(provide popup popup-type
         (contract-out [popup? (-> any/c boolean?)]
                       [popup-shown? (-> popup? boolean?)]
                       [popup-content (-> popup? (or/c #f element?))]))

(define (popup-content el) (let ([ks (element-children el)]) (and (pair? ks) (car ks))))
(define (root-of el) (let ([o (element-owner (element-root el))]) (and o (o 'root))))

;; Whether its content is open in the window now.
(define (popup-shown? el) (and (hash-ref (element-data el) 'shown #f) #t))

;; The content is kept while closed, so it keeps its state (a selection, a scroll) between openings.
(define (sync! el)
  (define r (root-of el))
  (define content (hash-ref! (element-data el) 'content (lambda () (popup-content el))))
  ;; the content is never among the popup's children: closed, it is in no tree (so not in the
  ;; accessibility tree either); open, it is an overlay
  (when (and content (memq content (element-children el))) (remove-child! el content))
  (define want? (and (property el 'open?) (element-enabled? el) content r #t))
  (define shown (hash-ref (element-data el) 'shown #f))
  ;; when el leaves the tree, what it shows goes too
  (unless (hash-ref (element-data el) 'watched? #f)
    (hash-set! (element-data el) 'watched? #t)
    (while-attached! el (lambda () (lambda () (hide! el)))))
  ;; the content is outside the popup's part of the tree, so it is given the popup's theme, unless it has
  ;; one of its own, and again whenever that changes, which lays the popup out (#69)
  (when want?
    (define given (hash-ref (element-data el) 'theme #f))
    (define own (property content 'theme))
    (when (or (not own) (eq? own given))
      (define t (element-theme el))
      (hash-set! (element-data el) 'theme t)
      (set-property! content 'theme t)))
  (cond
    [(and want? (not shown))
     (define anchor
       (let ([p (element-parent el)] [a (property el 'anchor)])
         (cond [(and p a) (let ([pb (element-absolute-bounds p)])
                            (rect (+ (rect-x pb) (rect-x a)) (+ (rect-y pb) (rect-y a)) (rect-w a) (rect-h a)))]
               [p (element-absolute-bounds p)]
               [else (rect 0 0 0 0)])))
     (define inset (if (property el 'match-width?) focus-margin 0))
     (when (property el 'match-width?) (set-property! content 'min-width (max 0 (- (rect-w anchor) (* 2 inset)))))
     (hash-set! (element-data el) 'shown r)
     (root-open-overlay! r content #f #f
                         #:anchor (rect (+ (rect-x anchor) inset) (rect-y anchor) (- (rect-w anchor) (* 2 inset))
                                        (- (rect-h anchor) inset))
                         #:placement (property el 'placement)
                         #:modal? (property el 'modal?) #:from el
                         #:focus (and (property el 'modal?)
                                      (findf element-focusable? (cons content (element-descendants content))))
                         #:on-dismiss (lambda () (dismissed! el)))]
    [(and shown (not want?)) (hide! el)]))
(define (hide! el)
  (define shown (hash-ref (element-data el) 'shown #f))
  (when shown
    (hash-remove! (element-data el) 'shown)
    (root-close-overlay! shown (hash-ref (element-data el) 'content))))

(define (dismissed! el)
  (hash-remove! (element-data el) 'shown)
  (set-uncontrolled! el 'open? #f)
  (run-callback! el 'on-dismiss))

(define-element popup
  #:properties (properties [open? #f measure #:contract boolean?]
                 [on-dismiss #f #:contract (or/c #f (takes/c (-> any)))]
                 [placement 'below measure #:contract (or/c 'below 'right 'pointer)]
                 [anchor #f measure #:contract (or/c #f rect?)]
                 [modal? #t measure #:contract boolean?]
                 [match-width? #f measure #:contract boolean?])
  #:intrinsic (lambda (el) (size 0 0))
  ;; a frame that lays it out (its open? changed, or it was just placed) opens or closes it
  #:layout (lambda (el c) (sync! el) (size 0 0))
  #:hit (lambda (el x y) #f)
  #:role 'generic-container
  #:out-of-flow? #t)
