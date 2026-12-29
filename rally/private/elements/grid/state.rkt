#lang racket/base
;; What a grid keeps (rally #459): what is the person's, which goes along when an element is made in its place, and the rest.
(require "../../tree/element.rkt")
(provide (struct-out kept) kept-of keep-rows! keep-columns! keep-edit! (struct-out draft) (struct-out range-out) (struct-out grid-state) state)

;; What is the person's, which goes with them to an element made in place of this one (#:keeps): where the grid is scrolled to, and the
;; edit. top and left are the first row and column in view, down and across how much of each is out of it, in pixels and parts of one
;; (a trackpad moves by less than a pixel at a time). The place is kept by row and column, so that one resized before them leaves the
;; view where it is. It is read through place and scroll-x (geometry.rkt), which keep to what there is to scroll now.
(struct kept (top left down across edit))
(define nothing-kept (kept 0 0 0 0 #f))
(define (kept-of el) (element-datum el 'kept nothing-kept))
(define (keep! el k) (hash-set! (element-data el) 'kept k))
(define (keep-rows! el top down) (keep! el (struct-copy kept (kept-of el) [top top] [down down])))
(define (keep-columns! el left across) (keep! el (struct-copy kept (kept-of el) [left left] [across across])))
(define (keep-edit! el e) (keep! el (struct-copy kept (kept-of el) [edit e])))
;; A cell being edited: its row and column, the text and its caret as a field-state, whether it is a new row that is typed,
;; and what was wrong with it when it was last handed in, or #f.
(struct draft (row column field new? problem))
;; A range of the grid's own that is dragged: its data, where in it the press was, and how large it is.
(struct range-out (data down across rows columns))

;; Everything else, which is the element's own. Each is #f while there is nothing to say.
(struct grid-state
  (heading          ; the column whose heading the keyboard is on, or #f
   ;; the source, and what was reckoned from it: kept until something that it was reckoned from is another
   followed         ; the source that is followed
   seen-revision    ; and its revision, as last read
   measures         ; (cons key heights): the rows measured by their content, a hasheqv from row to height
   laid             ; styled cells' text laid out, by what it is made of
   beside           ; (cons key rows): beside which cells a row has empty ones, as overflow.rkt found it
   bars             ; (cons key (cons down? across?)): which scroll bars are there
   grown            ; (cons key range): the selection grown so that it cuts no merged cell
   painted-rows     ; (cons what holds for all rows, rows): the rows as they were painted last, a hasheqv (paint.rkt)
   reported         ; the range that #:on-scroll was last told
   lane             ; (row . column) that the move into a merged cell was to
   ;; the editor
   view             ; the cell editor's text-view-state, whose preedit is the composition, or #f
   edit-scroll      ; how far its text is scrolled
   edit-scrolled    ; what it was scrolled for, to show the caret: what is drawn, the caret and the width
   affinity         ; 'before or 'after: the side of a line's turn that the caret is on
   selection-drawn? ; whether its selection was drawn, which a press can then drag
   ;; the pointer
   drag             ; (vector kind ...) while it is down: 'cells, 'columns, 'rows, 'text, 'resize, 'resize-row, or 'sort for a heading that sorts
   cells-held       ; (cons event drag), from a press that may drag the selection until it moves or is let go
   cells-out        ; a range-out: the range on its way
   cells-drop)      ; the place marked for a drop
  #:mutable #:authentic)
(define (new-grid-state) (grid-state #f #f #f #f (make-hash) #f #f #f #f #f #f #f #f #f 'after #f #f #f #f #f))
(define (state el)
  (define data (element-data el))
  (or (hash-ref data 'grid #f)
      (let ([st (new-grid-state)]) (hash-set! data 'grid st) st)))
