#lang racket/base
;; The cell editor in the view: where it is, how it is drawn, the pointer in it, and dragging its text.
(require racket/math "../../base/geom.rkt" "../../drawing/gfx.rkt" "../../tree/element.rkt" "../text-drag.rkt" "../../mechanisms/line-editing.rkt"
         (only-in "../../drawing/look.rkt" text-size box-pad-x) "../../paint-kit/base.rkt"
         (only-in "../line-input.rkt" draw-text-input! text-input-scroll text-input-hit text-input-on-selection? text-input-press text-input-drag)
         (only-in "../../mechanisms/text-editing.rkt" text-view-state-preedit)
         (only-in "../../mechanisms/input.rkt" wheel-step) "state.rkt" "table.rkt" "styled.rkt" "heights.rkt" "geometry.rkt" "editing.rkt")
(provide editor-area scroll-editor! editor-font active? editor-rect on-editor? on-draft-selection? line-of press-editor! drag-editor! paint-editor! grid-composition)

(define (grid-composition el)
  (define v (grid-state-view (state el)))
  (and v (text-view-state-preedit v)))

;; the font the cell editor draws in: the 'editor part's, or the grid's
(define (editor-font el) (or (look-ref (element-look el 'editor) 'font) (look-ref (element-look el) 'font)))

;; Whether typing goes to the grid.
(define (active? el) (and (has-state? el 'focused) (element-enabled? el)))

;; The box of the cell being edited, no taller than the part of the view it is in, so that its line can be seen; or #f.
(define (editor-rect el e)
  (define r (draft-row e))
  (define cr (cell-rect el r (draft-column e)))
  (define room (if (< r (frozen el)) (- (body-top el) (heading-h el)) (- (view-h el) (body-top el))))
  (and cr (struct-copy rect cr [h (min (rect-h cr) (max (row-h el) room))])))
;; The pointer in the editor. Its place, its text and how far that is scrolled are those that paint-editor! drew.
(define (on-editor? el x y)
  (define e (edit el))
  (define cr (and e (editor-rect el e)))
  (and cr (rect-contains? (struct-copy rect cr [w (editor-width el (display-text (field-text (draft-field e))) (editor-font el) cr)]) x y)
       (>= x (if (< (draft-column e) (frozen-columns el)) (gutter-w el) (body-left el))) (>= y (if (< (draft-row e) (frozen el)) (heading-h el) (body-top el)))))
;; proc: a procedure of text-input-press's arguments from the text as it is drawn to x
(define (in-editor el x proc)
  (define e (edit el))
  (define cr (editor-rect el e))
  (define s (display-text (field-text (draft-field e)))) (define font (editor-font el))
  (when cr
    (proc (draft-field e) s font (grid-state-edit-scroll (state el))
          (max 0 (- (editor-width el s font cr) (* 2 box-pad-x))) (- x (rect-x cr) box-pad-x))))
;; Whether (x, y) is on the draft's selection as it was last drawn.
(define (on-draft-selection? el x y)
  (and (element-enabled? el) (not (on-bar? el x y)) (on-editor? el x y) (grid-state-selection-drawn? (state el))
       (in-editor el x text-input-on-selection?)))
;; The draft, for dragging its text and dropping text on it: elements/text-drag.rkt.
(define (line-of el)
  (text-line (lambda () (let ([e (edit el)]) (and e (draft-field e))))
             (lambda (x) (in-editor el (- x (view-x el)) (lambda (st s font scroll w x) (text-input-hit s font scroll w x))))
             (lambda (st) (update-draft! el st 'before))
             (lambda () (grid-composition el))
             'keep
             (lambda () (grid-view-commit! el))))
(define (press-editor! el x clicks extend?)
  (in-editor el x
    (lambda (st s font scroll w x)
      (cond
        [extend? (define press (list 1 0 0 #f (property el 'words)))
                 (drag-in! el st press s font scroll w x)
                 (set-grid-state-drag! (state el) (vector 'text press))]
        [else (define-values (new press side) (text-input-press st s font scroll w x clicks #:words (property el 'words)))
              (set-grid-state-drag! (state el) (vector 'text press))
              (update-draft! el new side)]))))
(define (drag-editor! el x press)
  (when (grid-view-editing? el) (in-editor el x (lambda (st s font scroll w x) (drag-in! el st press s font scroll w x)))))
(define (drag-in! el st press s font scroll w x)
  (define-values (new side) (text-input-drag st press s font scroll w x))
  (update-draft! el new side))

;; As wide as its text needs, up to the view's edge, or in a frozen column to where those end.
(define (editor-width el s font cr)
  (define-values (tw th) (text-size s font))
  (define e (edit el))
  (max 0 (min (max (rect-w cr) (+ (exact-ceiling tw) (* 2 box-pad-x) 2)) (- (if (and e (< (draft-column e) (frozen-columns el))) (min (view-w el) (body-left el)) (view-w el)) (rect-x cr)))))
;; The box of the editor with (x, y) on it, or #f.
(define (editor-area el x y)
  (define cr (and (on-editor? el x y) (editor-rect el (edit el))))
  (and cr (struct-copy rect cr [w (editor-width el (display-text (field-text (draft-field (edit el)))) (editor-font el) cr)])))
;; Sideways steps of a wheel on the editor, which a drag held at its edge takes too (#548). -> whether its text is longer than it is
(define (scroll-editor! el steps)
  (define scroll (grid-state-edit-scroll (state el)))      ; #f where all of it shows
  (define cr (editor-rect el (edit el)))
  (and scroll cr
       (let* ([s (display-text (field-text (draft-field (edit el))))] [font (editor-font el)])
         (define-values (tw _th) (text-size s font))
         (define hidden (- tw (- (editor-width el s font cr) (* 2 box-pad-x))))
         (set-grid-state-edit-scroll! (state el) (max 0 (min hidden (+ scroll (* steps wheel-step)))))
         (invalidate! el '(paint))
         #t)))
;; The editor: a text box over the cell, in the editor part's look over the grid's, its box as tall as the cell.
(define (paint-editor! el g cr e editor-part)
  (define editor (for/fold ([m (element-look el)]) ([(k v) (in-hash editor-part)] #:when v) (hash-set m k v)))
  (define box (hash-set editor 'control-height (rect-h cr)))
  (define st (draft-field e))
  (define font (look-ref editor 'font))
  (define comp (grid-composition el))
  (define-values (from to) (field-range st))
  (define text (field-text st))
  (define-values (shown caret a b marked)
    (if comp
        (let-values ([(s caret marked) (field-composed st comp)]) (values s caret caret caret marked))
        (values text (field-caret st) from to #f)))
  (define shown* (display-text shown))
  (define ew (editor-width el shown* font cr))
  (define affinity (if comp 'before (grid-state-affinity (state el))))
  ;; to where the caret shows, whenever it is another; what a wheel or a drag at the edge scrolled stays till then
  (define scrolled (list shown* caret affinity ew))
  (define scroll (if (equal? scrolled (grid-state-edit-scrolled (state el)))
                     (grid-state-edit-scroll (state el))
                     (text-input-scroll shown* font (grid-state-edit-scroll (state el)) caret (max 0 (- ew (* 2 box-pad-x))) affinity)))
  (set-grid-state-edit-scrolled! (state el) scrolled)
  (set-grid-state-edit-scroll! (state el) scroll)
  (define caret-rect
    (call-with-translation g (rect-x cr) (rect-y cr)
      (lambda ()
        (draw-text-input! g ew (rect-h cr) shown* scroll a b caret
                          box (element-look el 'editor-selection) box
                          #:ring (ring-look el box) #:focused? (active? el) #:marked marked #:affinity affinity
                          #:drop-at (and (not comp) (drop-mark el))))))
  (set-grid-state-selection-drawn?! (state el) (and (active? el) (not comp) (< from to)))
  (hash-set! (element-data el) 'caret-rect
             (rect (+ (view-x el) (rect-x cr) (rect-x caret-rect)) (+ (rect-y cr) (rect-y caret-rect))
                   (rect-w caret-rect) (rect-h caret-rect))))
