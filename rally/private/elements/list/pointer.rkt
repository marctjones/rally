#lang racket/base
;; What the pointer does, and the list's other events.
(require racket/set "../../tree/element.rkt" "../../mechanisms/layout.rkt" "../../runtime/moving.rkt" "../../mechanisms/input.rkt"
         "../../paint-kit/scroll-bar.rkt" "state.rkt" "kind.rkt" "rows.rkt" "geometry.rkt" "scroll.rkt" "selection.rkt" "headings.rkt" "keys.rkt"
         "row-views.rkt" "drag.rkt")
(provide on-event)

(define (on-event el e)
  ;; a row's element that was kept for a press (place-row-views!) is asked for again once the press is over
  (when (and (list-state-row-views-held (state el)) (memq (event-type e) '(pointer-up click pointer-move pointer-leave)))
    (set-list-state-row-views-held! (state el) #f)
    (invalidate! el '(measure)))
  (and (not (and (memq (event-type e) '(pointer-down click)) (on-row-control? el e)))
       (on-own-event el e)))

;; The row under the pointer is now i.
(define (light! el i)
  (unless (eqv? i (list-state-hover (state el)))
    (set-list-state-hover! (state el) i)
    (invalidate! el '(paint))))

(define (on-own-event el e)
  (when (memq (event-type e) '(pointer-down blur)) (set-heading! el #f))
  ;; a press that became a drag had no click to end it: what it kept (see pointer-down) is kept no longer
  (when (eq? (event-type e) 'pointer-down) (set-list-state-kept-press! (state el) #f))
  (case (event-type e)
    [(key-down) (on-key el e)]
    [(select-all) (and (many? el) (begin (choose-all! el) #t))]     ; the Edit menu's, by way of #:edits
    [(copy) (copy! el)]
    [(wheel)
     (define by (* wheel-step (wheel-event-dy e)))
     (if (and (not (wheel-event-phase e)) (not (measured? el)) (motion-takes-time? el 'scroll))
         (glide! el by)
         (move! el (cons 'by by)))
     (when (list-state-hover (state el)) (hover-at! el (event-x e) (event-y e)))      ; other rows came under it
     #t]
    [(pointer-down)
     (define i (row-at el (event-x e) (event-y e)))
     (define bar? (and (eq? (pointer-event-button e) 'left) (on-bar? el (event-x e) (event-y e))))
     (when bar? (scroll-bar-press! el (bar-of el) (- (event-y e) (header-h el))))
     (when (and i (not bar?) (not (menu? el)))
       (cond
         [(on-chevron? el i (event-x e)) (toggle! el i)]
         [(many? el)
          (define mods (pointer-event-mods e))
          (select-index! el i #:choose (cond [(memq 'shift mods) 'to]
                                             [(memq (shortcut-mod) mods) 'toggle]
                                             ;; a press on one of several chosen rows may be about to drag them all:
                                             ;; they stay chosen until the click
                                             [(set-member? (property el 'selected-keys) (key-at el i))
                                              (set-list-state-kept-press! (state el) (list (key-at el i)))
                                              'keep]
                                             [else 'only]))]
         [else (select-index! el i)]))
     #t]
    [(click)
     (define i (row-at el (event-x e) (event-y e)))
     ;; the click that ends a plain press on one of several chosen rows chooses that row alone
     (let ([kept (list-state-kept-press (state el))])
       (set-list-state-kept-press! (state el) #f)
       (when (and kept i (many? el) (equal? (car kept) (key-at el i))) (choose-only! el i)))
     (cond
       [(not i) (let ([column (heading-at el (event-x e) (event-y e))]) (when column (sort-by! el column)))]
       [(memq (list-view-role el) '(menu list-box)) (activate! el i)]
       ;; #:activate-on 'click: one click activates (a sidebar of files, where a click opens one)
       [(eq? (property el 'activate-on) 'click)
        (when (and (= (pointer-event-clicks e) 1) (not (on-chevron? el i (event-x e)))) (activate! el i))]
       [(and (= (pointer-event-clicks e) 2) (not (on-chevron? el i (event-x e))))
        (when (eq? (list-view-role el) 'tree) (toggle! el i))
        (activate! el i)])
     #t]
    [(pointer-move)
     (define i (row-at el (event-x e) (event-y e)))
     (cond
       ;; a menu may hold its selection while the pointer is on its way to an open submenu: controls/menu.rkt
       ;; leaves a procedure (list-view-hold-selection!), asked at each move with the row (or #f)
       ;; and the place; a true answer leaves the selection where it is. Not a property: it is no event of a
       ;; list, and a description (description-view.rkt) has nothing to say about it.
       [(menu? el) (unless (let ([hold (list-state-select-hold (state el))]) (and hold (hold i (event-x e) (event-y e))))
                     (when (enabled-row? el i) (select-index! el i)))]
       [(and (not (measured? el)) (scroll-bar-move! el (bar-of el) (- (event-y e) (header-h el)))) (void)]
       [else (hover-at! el (event-x e) (event-y e))])
     #f]
    [(pointer-up) (when (scroll-bar-release! el) (invalidate! el '(paint))) #f]
    [(pointer-leave) (light! el #f) #f]
    [else #f]))
;; The row under the pointer, and where that is: a layout that places rows of other heights finds the row there again.
(define (hover-at! el x y)
  (set-list-state-pointer! (state el) (cons x y))
  (light! el (row-under el x y)))
