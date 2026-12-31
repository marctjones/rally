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
;; #:kind says what it does with the focus and the pointer (root/state.rkt has the table). 'menu, the default, is for menus,
;; lists and small forms: the focus goes to its content, or to the first element in it that can take it, and a press
;; outside only closes it. 'suggestions leaves the focus where it is, as a list under the field that is typed in does
;; (controls/combo-box.rkt). 'tooltip leaves the pointer alone too. 'modal is for a dialog's layer over all of the window
;; (dialog.rkt), which may say where the focus goes, a procedure under 'first-focus in its element-data.
;; An element under 'pass-through in a popup's own element-data hears the pointer's moves over it while the popup is open
;; (menu-strip.rkt; element-services.rkt's root-open-overlay!).
(require "../base/contract.rkt" racket/list "../base/geom.rkt" "../tree/element.rkt" "../runtime/element-services.rkt"
         "../paint-kit/base.rkt")
(provide popup popup-type
         (contract-out [popup? (-> any/c boolean?)]
                       [popup-shown? (-> popup? boolean?)]
                       [popup-content (-> popup? (or/c #f element?))]))

(define (popup-content el) (let ([ks (element-children el)]) (and (pair? ks) (car ks))))

;; Whether its content is open in the window now.
(define (popup-shown? el) (and (hash-ref (element-data el) 'shown #f) #t))

;; The content is kept while closed, so it keeps its state (a selection, a scroll) between openings.
(define (sync! el)
  (define r (element-root-of el))
  (define content (hash-ref! (element-data el) 'content (lambda () (popup-content el))))
  ;; the content is never among the popup's children: closed, it is in no tree (so not in the
  ;; accessibility tree either); open, it is an overlay
  (when (and content (memq content (element-children el))) (remove-child! el content))
  (define want? (and (property el 'open?) (element-enabled? el) content r #t))
  (define shown (hash-ref (element-data el) 'shown #f))
  ;; when el leaves the tree, what it shows goes too
  (unless (hash-ref (element-data el) 'watched? #f)
    (hash-set! (element-data el) 'watched? #t)
    (while-attached! el #:each-root? #t (lambda () (lambda () (hide! el)))))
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
     (hash-set! (element-data el) 'shown r)
     (root-open-overlay! r content
                         ;; asked in each frame, after the window's layout, since what it is beside may move or grow
                         #:anchor (lambda ()
                                    (define a (anchor-of el))
                                    (when (property el 'match-width?) (set-property! content 'min-width (rect-w a)))
                                    a)
                         #:placement (property el 'placement)
                         #:kind (property el 'kind) #:from el #:pass-through (element-datum el 'pass-through #f)
                         #:focus (and (memq (property el 'kind) '(menu modal))
                                      ((element-datum content 'first-focus
                                                      (lambda () (findf element-focusable? (cons content (element-descendants content)))))))
                         #:on-dismiss (lambda () (dismissed! el)))]
    [(and shown (not want?)) (hide! el)]))
;; What it is beside, in the window's coordinates, wherever that is by now.
(define (anchor-of el)
  (define p (element-parent el))
  (define b (if p (element-shown-bounds p) (rect 0 0 0 0)))
  (define own (property el 'anchor))
  (if own (rect-translate own (rect-x b) (rect-y b)) b))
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
                 [kind 'menu measure #:contract overlay-kind/c]
                 [match-width? #f measure #:contract boolean?])
  #:intrinsic (lambda (el) (size 0 0))
  ;; a frame that lays it out (its open? changed, or it was just placed) opens or closes it
  #:layout (lambda (el c) (sync! el) (size 0 0))
  #:hit (lambda (el x y) #f)
  #:role 'generic-container
  #:out-of-flow? #t)
