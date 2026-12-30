#lang racket/base
;; What a list keeps (rally #459): what is the person's, which goes along when an element is made in its place, and the rest.
(require "../../tree/element.rkt")
(provide (struct-out kept) kept-of keep-place! keep-anchor! (struct-out list-state) state list-view-hold-selection!)

;; What is the person's, which goes with them to an element made in place of this one (#:keeps): the first row in view and how much of it
;; is above the view, in pixels and parts of one; and the key of the row that a range is chosen from, or #f.
(struct kept (top shift anchor))
(define nothing-kept (kept 0 0 #f))
(define (kept-of el) (element-datum el 'kept nothing-kept))
(define (keep-place! el top shift) (hash-set! (element-data el) 'kept (kept top shift (kept-anchor (kept-of el)))))
(define (keep-anchor! el key) (hash-set! (element-data el) 'kept (struct-copy kept (kept-of el) [anchor key])))

;; Everything else, which is the element's own. Each is #f, or '(), while there is nothing to say.
(struct list-state
  (;; made from the rows, and made again when they change
   rows             ; (list source expanded rows), the rows as they were last read
   follows          ; the signals that tell of a change of them
   usual-height     ; (vector look theme menu? height), how high a usual row is and what that was worked out from
   extents          ; a menu's, a tab strip's and a list box's: (cons what it was worked out from, a vector of (start . extent))
   ordinals         ; a vector: how many of the rows up to each are no separators
   selected-at      ; (cons key index), the selected row where it was last found; index is #f where no row has the key
   chosen-range     ; a row-selection's range: what the last set of chosen keys was made of
   ;; the scrolling, of which row-viewport.rkt keeps the rest
   across           ; with #:tile-size: how many tiles are beside each other, as the last layout found
   placed           ; with rows as high as their content: the rows that the last layout placed
   ;; the pointer and the keyboard
   pointer          ; (cons x y), where the pointer last was
   hover            ; the row that it is on
   kept-press       ; (list key), a press on one of several chosen rows, which stay chosen until the click
   heading          ; the column whose heading the keyboard is on
   select-hold      ; a menu's (controls/menu.rkt): asked with the row and the place at each move, #t leaves the selection
   ;; what was painted last
   in-view          ; (cons first-keys selected): the keys of the first rows, and (cons key offset) or #f
   marked           ; (cons key row), the row that the selection's mark went to
   ;; a drag over the list
   drop-at          ; (list row-or-#f place mark-row), where a drop would go
   drop-rest        ; the key of the closed branch that the drag rests on
   ;; the rows' own elements (#:row)
   row-views        ; key -> (vector item selected? element)
   row-views-by     ; the function that made them
   row-views-stale  ; the rows to ask for again: indices, or #t for all
   row-views-held   ; whether one was kept for a press that is down in it
   row-watch?)      ; whether a selection the application sets is heard
  #:mutable #:authentic)
(define (new-list-state) (list-state #f '() #f #f #f #f #f 1 '() #f #f #f #f #f #f #f #f #f #f #f '() #f #f))
(define (state el)
  (define data (element-data el))
  (or (hash-ref data 'list #f)
      (let ([st (new-list-state)]) (hash-set! data 'list st) st)))
(define (list-view-hold-selection! el held?) (set-list-state-select-hold! (state el) held?))
