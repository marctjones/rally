#lang racket/base
;; What the pointer does, and the grid's other events.
(require "../../tree/element.rkt" "../../tree/action.rkt" "../../mechanisms/input.rkt" "../text-drag.rkt" "../../mechanisms/grid-source.rkt"
         "../../paint-kit/scroll-bar.rkt" "../row-viewport.rkt" "../sorting.rkt" "state.rkt" "table.rkt" "heights.rkt" "geometry.rkt" "scroll.rkt" "selection.rkt" "editing.rkt" "editor.rkt"
         "keys.rkt" "sizes.rkt" "drag.rkt" "heading-menu.rkt" "headings.rkt")
(provide on-event cursor-at)

(define (on-pointer-down el e)
  (define x (view-x-of el e)) (define y (event-y e))
  (define cells-held?
    (and (eq? (pointer-event-button e) 'left) (= (pointer-event-clicks e) 1) (not (mod? e 'shift)) (hold-cells! el e x y)))
  (define held? (and (eq? (pointer-event-button e) 'left) (= (pointer-event-clicks e) 1) (not (mod? e 'shift)) (on-draft-selection? el x y)))
  (release-selection! el)
  (set-heading! el #f)
  (unless (or held? cells-held?) (claim-press! el))
  (cond [cells-held? #t]
        [held? (hold-selection! el) #t]
        [(on-bar? el x y) (when (eq? (pointer-event-button e) 'left) (bar-press! el x y)) #t]
        [else (on-cell-pointer-down el e x y)]))
(define (on-cell-pointer-down el e x y)
  (define shift? (mod? e 'shift))
  (define-values (what r c) (hit el x y))
  (define edge (and (< y (heading-h el)) (edge-at el x)))
  (define row-edge (row-edge-at el x y))
  (define in-editor? (and (eq? (pointer-event-button e) 'left) (on-editor? el x y)))
  ;; text with something wrong keeps the editor open, and the press only says so
  (define kept? (and (grid-view-editing? el) (not edge) (not row-edge) (not in-editor?) (not (grid-view-commit! el))))
  (define s (current el))
  (define last-r (last-row el)) (define last-c (sub1 (ncols el)))
  (cond
    [kept? (void)]
    [edge (set-grid-state-drag! (state el) (vector 'resize edge x (col-w el edge)))]
    [row-edge (when (eq? (pointer-event-button e) 'left)
                (set-grid-state-drag! (state el) (vector 'resize-row row-edge y ((height-of el) row-edge))))]
    [in-editor? (press-editor! el x (pointer-event-clicks e) shift?)]
    [(not s) (void)]
    [(eq? what 'cell)
     (select! el (if shift? (grid-selection (grid-selection-row s) (grid-selection-column s) r c) (cell-selection r c)))
     (set-grid-state-drag! (state el) (vector 'cells))]
    ;; the menu is for all the columns that are selected
    [(and (eq? what 'column-heading) (eq? (pointer-event-button e) 'right) (whole-columns? el c)) (void)]
    [(and (eq? what 'column-heading) (eq? (pointer-event-button e) 'left) (not shift?) (property el 'on-sort))
     (set-grid-state-drag! (state el) (vector 'sort c))]
    [(eq? what 'column-heading)
     (select! el (if shift?
                     (grid-selection 0 (grid-selection-column s) last-r c)
                     (grid-selection 0 c last-r c))
              #:scroll-to 'active)
     (set-grid-state-drag! (state el) (vector 'columns))]
    [(eq? what 'row-heading)
     (select! el (if shift?
                     (grid-selection (grid-selection-row s) 0 r last-c)
                     (grid-selection r 0 r last-c))
              #:scroll-to 'active)
     (set-grid-state-drag! (state el) (vector 'rows))]
    [(eq? what 'corner) (select! el (grid-selection 0 0 last-r last-c) #:scroll-to 'active)])
  #t)

(define (on-pointer-move el e)
  (define d (grid-state-drag (state el)))
  (cond
    [(and (has-state? el 'pressed)
          (or (scroll-bar-move! el (down-bar el) (- (event-y e) (body-top el)))
              (scroll-bar-move! el (across-bar el) (- (view-x-of el e) (body-left el)))))
     #t]
    [(and d (has-state? el 'pressed))
     (define x (view-x-of el e)) (define y (event-y e))
     (case (vector-ref d 0)
       [(text) (drag-editor! el x (vector-ref d 1))]
       [(resize) (set-column-width! el (vector-ref d 1) (+ (vector-ref d 3) (- x (vector-ref d 2))))]
       [(resize-row) (set-row-height! el (vector-ref d 1) (+ (vector-ref d 3) (- y (vector-ref d 2))))]
       [(sort) (void)]
       [else
        (define s (current el))
        (define-values (what r c) (hit el (max (gutter-w el) x) (max (body-top el) y) #:clamp? #t))
        (when (and s r c)
          (define sel
            (case (vector-ref d 0)
              [(cells) (grid-selection (grid-selection-row s) (grid-selection-column s) r c)]
              [(columns) (grid-selection 0 (grid-selection-column s) (last-row el) c)]
              [(rows) (grid-selection (grid-selection-row s) 0 r (sub1 (ncols el)))]))
          (select! el sel))])
     #t]
    [else #f]))

(define (on-click el e)
  (define x (view-x-of el e)) (define y (event-y e))
  (cond
    [(not (= (pointer-event-clicks e) 2)) #t]
    [(on-bar? el x y) #t]                         ; two quick presses on a bar are two pages, not an edit
    [(and (< y (heading-h el)) (edge-at el x)) => (lambda (c) (set-column-width! el c (fit-width el c)) #t)]
    [(row-edge-at el x y) => (lambda (r) (set-row-height! el r (content-height el r)) #t)]
    [else
     (define-values (what r c) (hit el x y))
     (when (eq? what 'cell) (grid-view-begin-edit! el))
     #t]))

(define (on-event el e)
  (case (event-type e)
    [(key-down)
     (and (element-enabled? el)
          (or (if (grid-view-editing? el) (on-edit-key el e) (on-grid-key el e))
              ;; a key the grid does not use: the application's (its keymap, its menus' shortcuts)
              (let ([f (property el 'on-key)]) (and f (perform #:default #f #:element el #:name 'on-key f e) #t))))]
    [(key-sequence) (and (element-enabled? el) (grid-view-editing? el) (on-edit-key el e))]
    [(compose commit) (and (element-enabled? el) (on-text el e))]
    [(copy cut paste select-all undo redo) (and (element-enabled? el) (on-edit-command el e))]
    [(pointer-down) (on-pointer-down el e)]
    [(pointer-move) (on-pointer-move el e)]
    [(pointer-up) (let ([held (let-cells-go! el)])
                    ;; it moved nothing: the press it was
                    (when held (on-cell-pointer-down el (car held) (view-x-of el (car held)) (event-y (car held)))))
                  (when (release-selection! el) (press-editor! el (view-x-of el e) 1 #f))
                  (let ([d (grid-state-drag (state el))])       ; let go over the heading that it was pressed on
                    (when (and d (eq? (vector-ref d 0) 'sort))
                      (define-values (what _r c) (hit el (view-x-of el e) (event-y e)))
                      (when (and (eq? what 'column-heading) (eqv? c (vector-ref d 1))) (sort-by! el c))))
                  (set-grid-state-drag! (state el) #f) (when (scroll-bar-release! el) (invalidate! el '(paint))) #t]
    [(pointer-cancel) (let-cells-go! el) (release-selection! el) (set-grid-state-drag! (state el) #f) (when (scroll-bar-release! el) (invalidate! el '(paint))) #t]
    [(click) (on-click el e)]
    [(context-menu) (heading-menu! el e)]
    [(wheel)
     (define across (wheel-event-dx e))
     (unless (and (not (zero? across)) (editor-area el (- (wheel-event-x e) (view-x el)) (wheel-event-y e)) (scroll-editor! el across))
       (viewport-wheel! (viewport-of el) e)
       (scroll-to-x! el (+ (scroll-x el) (* wheel-step across))))
     #t]
    ;; a draft whose text is on its way elsewhere waits for the end of that: line-of
    [(blur) (set-heading! el #f)
            (unless (dragged-out? el) (grid-view-commit! el)) (invalidate! el '(paint)) #f]
    [(focus) (invalidate! el '(paint)) #f]
    [else #f]))

(define (cursor-at el x y)
  (define d (and (has-state? el 'pressed) (grid-state-drag (state el))))
  (cond [d (case (vector-ref d 0) [(resize) 'col-resize] [(resize-row) 'row-resize] [(text) 'text] [else 'default])]
        [(selection-held? el) 'default]
        [(row-edge-at el (- x (view-x el)) y) 'row-resize]
        [(held-at el (- x (view-x el)) y) 'grab]
        [(and (not (on-bar? el x y)) (on-editor? el (- x (view-x el)) y))
         (if (on-draft-selection? el (- x (view-x el)) y) 'default 'text)]
        [(and (< y (heading-h el)) (not (on-bar? el x y)) (edge-at el x)) 'col-resize]
        [else 'default]))
