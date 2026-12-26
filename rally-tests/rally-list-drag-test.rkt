#lang racket/base
;; Dragging a row of a list or a tree, and dropping before, on or after one (rally #247).
(require rackunit "pixels.rkt" racket/list
         "../rally/private/tree/drag.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/base/geom.rkt" "../rally/private/drawing/gfx.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/mechanisms/items.rkt" "../rally/private/mechanisms/item-source.rkt"
         "../rally/private/elements/list-view.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/button.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt"
         racket/class)

(define (show el [h 200]) (define hl (make-headless (column el) #:width 300 #:height h #:theme light-theme)) (headless-frame! hl) hl)
;; A press at (x, y) that moves far enough to drag, to (tx, ty), and is released there unless hold? is given.
(define (drag! hl x y tx ty #:hold? [hold? #f])
  (headless-down! hl x y) (headless-move! hl (+ x 9) y) (headless-move! hl tx ty)
  (unless hold? (headless-up! hl tx ty)))
(define (mid-row i) (+ 4 (* i 20) 10))

(test-case "a list is reordered by dragging: the drop is told the row and whether it goes before or after"
  (define data (mutable-items '(a b c d)))
  (define heard '())
  (define el
    (list-view #:row-height 20 #:grow 1 #:source (list-source data)
               #:drag-row (lambda (item) (drag (drag-data #:value item) #:actions '(move)))
               #:drop-row (row-drop #:over (lambda (e item place) (and (not (eq? place 'on)) 'move))
                                    #:on-drop (lambda (e action item place)
                                                (set! heard (cons (list action item place) heard))
                                                (define moved (drag-data-value (drop-event-data e)))
                                                (define (where x) (index-of (items->list data) x))
                                                (items-remove! data (where moved))
                                                (items-insert! data (+ (where item) (if (eq? place 'after) 1 0)) moved)))))
  (define hl (show el))
  (drag! hl 40 (mid-row 0) 40 (+ 4 (* 2 20) 17))        ; a, to the lower part of c's row
  (check-equal? heard '((move c after)))
  (check-equal? (items->list data) '(b c a d))
  (drag! hl 40 (mid-row 3) 40 (+ 4 2))                  ; d, to the top of the first row
  (check-equal? (car heard) '(move b before))
  (check-equal? (items->list data) '(d b c a))
  (drag! hl 40 (mid-row 0) 40 (mid-row 2))              ; the middle of a row: 'on is refused, so the nearer edge
  (check-true (and (memq (third (car heard)) '(before after)) #t))
  (drag! hl 40 (mid-row 1) 40 150)                      ; below the last row
  (check-equal? (cddr (car heard)) '(after))
  (check-false (root-dragged (headless-root hl))))

(test-case "while a drag is over the list it shows where the drop would go, and no more once it leaves"
  (define el
    (list-view #:row-height 20 #:grow 1 #:source (list-source '(a b c))
               #:drag-row (lambda (item) (drag (drag-data #:value item)))
               #:drop-row (row-drop #:over (lambda (e item place) (and (eq? item 'c) 'move)) #:on-drop void)))
  (define hl (show el))
  (drag! hl 40 (mid-row 0) 40 (mid-row 2) #:hold? #t)
  (check-true (has-state? el 'drop-target))
  (check-equal? (root-cursor (headless-root hl)) 'grabbing)
  (headless-move! hl 40 (mid-row 1))
  (check-false (has-state? el 'drop-target) "a row the application refuses is no target")
  (check-equal? (root-cursor (headless-root hl)) 'not-allowed)
  (void (headless-up! hl 40 (mid-row 1))))

;; rally #277
(test-case "the mark of where a drop would go is above a row's own element, however opaque that is"
  (define el
    (list-view #:row-height 20 #:grow 1 #:source (list-source '(a b c))
               #:row (lambda (item selected?) (column #:width 300 #:height 20 #:backdrop (lambda (el g w h) (fill-rect! g "white" 0 0 w h))))
               #:drag-row (lambda (item) (drag (drag-data #:value item)))
               #:drop-row (row-drop #:over (lambda (e item place) (and (not (eq? place 'on)) 'move)) #:on-drop void)))
  (define hl (show el))
  (define (at y) (define px (make-bytes 4)) (get-argb-pixels (headless-picture hl) 200 y 1 1 px) (cdr (bytes->list px)))
  (define white '(255 255 255))
  (check-equal? (map at '(43 44 45)) (list white white white))
  (drag! hl 40 (mid-row 0) 40 46 #:hold? #t)            ; to the top of c's row: between b and c
  (check-false (equal? (at 43) white))
  (check-equal? (at 43) (at 44) "a line 2 px high")
  (check-equal? (at 46) white)
  (headless-move! hl 40 26)                             ; and between a and b
  (check-equal? (map at '(43 44)) (list white white) "it moved")
  (check-false (equal? (at 24) white))
  (void (headless-up! hl 40 26)))

(test-case "a tree takes a drop on a folder, and a closed folder a drag rests on opens"
  (define kids (hasheq 'docs '(a.txt) 'src '(main.rkt)))
  (define dropped '())
  (define el
    (list-view #:row-height 20 #:grow 1
               #:source (tree-source '(docs src loose.txt) (lambda (it) (hash-ref kids it '())) #:leaf? (lambda (it) (not (hash-has-key? kids it))))
               #:drag-row (lambda (item) (and (not (hash-has-key? kids item)) (drag (drag-data #:value item))))
               #:drop-row (row-drop #:over (lambda (e item place) (and (eq? place 'on) (hash-has-key? kids item) 'move))
                                    #:on-drop (lambda (e action item place) (set! dropped (cons (list item place) dropped))))))
  (define hl (show el))
  (headless-down! hl 60 (mid-row 0)) (headless-move! hl 75 (mid-row 0))
  (check-false (root-dragged (headless-root hl)) "a folder here drags nothing")
  (headless-up! hl 75 (mid-row 0))
  (drag! hl 60 (mid-row 2) 60 (+ 4 20 3) #:hold? #t)     ; loose.txt to the top edge of src: 'before is refused, 'on taken
  (check-true (has-state? el 'drop-target))
  (check-equal? (rows-count (list-view-rows el)) 3)
  (headless-tick! hl 300)
  (check-equal? (rows-count (list-view-rows el)) 3 "not yet")
  (headless-tick! hl 700)
  (check-equal? (rows-count (list-view-rows el)) 4 "the folder opened under the drag")
  (headless-up! hl 60 (+ 4 20 3))
  (check-equal? dropped '((src on))))

(test-case "a press on a tree's chevron, or on a control in a row, drags nothing; a row that gives no drag neither"
  (define asked '())
  (define tree
    (list-view #:row-height 20 #:grow 1 #:source (tree-source '(a) (lambda (it) (if (eq? it 'a) '(b) '())))
               #:drag-row (lambda (item) (set! asked (cons item asked)) (drag (drag-data #:value item)))))
  (define hl (show tree))
  (headless-down! hl 14 (mid-row 0)) (headless-move! hl 24 (mid-row 0)) (headless-up! hl 24 (mid-row 0))
  (check-equal? asked '())
  (define with-buttons
    (list-view #:row-height 30 #:grow 1 #:source (list-source '(a b))
               #:row (lambda (item selected?) (row (text (symbol->string item) #:grow 1) (button "Go")))
               #:drag-row (lambda (item) (set! asked (cons item asked)) (drag (drag-data #:value item)))))
  (define hl2 (show with-buttons))
  (define go (element-absolute-bounds (second (element-children (first (element-children with-buttons))))))
  (headless-down! hl2 (+ (rect-x go) 5) (+ (rect-y go) 5)) (headless-move! hl2 (+ (rect-x go) 15) (+ (rect-y go) 5))
  (check-equal? asked '())
  (headless-up! hl2 (+ (rect-x go) 15) (+ (rect-y go) 5))
  (headless-down! hl2 20 15) (headless-move! hl2 30 15)
  (check-equal? asked '(a) "the row's text drags the row")
  (void (headless-up! hl2 30 15)))

(test-case "an empty list takes a drop on itself; list-view-row-at tells the row at a point"
  (define heard '())
  (define empty-list
    (list-view #:row-height 20 #:grow 1 #:source (list-source '())
               #:drop-row (row-drop #:over (lambda (e item place) 'copy)
                                    #:on-drop (lambda (e action item place) (set! heard (list action item place))))))
  (define from (list-view #:row-height 20 #:height 60 #:source (list-source '(x y)) #:drag-row (lambda (item) (drag (drag-data #:value item)))))
  (define hl (make-headless (column from empty-list) #:width 300 #:height 300 #:theme light-theme))
  (headless-frame! hl)
  (drag! hl 40 30 40 150)
  (check-equal? heard '(copy #f on))
  (check-equal? (list-view-row-at from 40 30) 1)
  (check-false (list-view-row-at from 40 55)))

(define (tree-with heard #:rows [row-height 20] #:height [height #f])
  (define kids (hasheq 'a '(a1 a2) 'b '(b1) 'b1 '(deep)))
  (define el
    (list-view #:row-height row-height #:grow 1 #:expanded (hash 'a #t 'b #t 'b1 #t)
               #:source (tree-source '(a b) (lambda (it) (hash-ref kids it '())))
               #:drag-row (lambda (item) (drag (drag-data #:value item)))
               #:drop-row (row-drop #:over (lambda (e item place) (and (not (eq? place 'on)) 'move))
                                    #:on-drop (lambda (e action item place) (heard (list item place))))))
  el)

(test-case "in a tree a place is among siblings: after an open branch is before its first child, and how far left says which branch a drop at the end of one is after"
  (define heard '())
  (define el (tree-with (lambda (v) (set! heard (cons v heard)))))
  (define hl (show el))
  ;; rows: a, a1, a2, b, b1, deep
  (check-equal? (rows-count (list-view-rows el)) 6)
  (drag! hl 80 (mid-row 5) 80 (+ 4 0 18))               ; the lower edge of a, which is open
  (check-equal? (car heard) '(a1 before))
  (drag! hl 80 (mid-row 5) 80 (+ 4 20 18))              ; the lower edge of a1: among a's children
  (check-equal? (car heard) '(a1 after))
  (drag! hl 80 (mid-row 5) 80 (+ 4 40 18))              ; the lower edge of a2, the last of a, well to the right
  (check-equal? (car heard) '(a2 after))
  (drag! hl 80 (mid-row 5) 10 (+ 4 40 18))              ; and at the left: b is below, a top-level row, so after a
  (check-equal? (car heard) '(a after))
  (drag! hl 80 (mid-row 0) 80 (+ 4 100 18))             ; the lower edge of deep, the last row of all, to the right
  (check-equal? (car heard) '(deep after))
  (drag! hl 80 (mid-row 0) 30 (+ 4 100 18))             ; a step to the left: after b1
  (check-equal? (car heard) '(b1 after))
  (drag! hl 80 (mid-row 0) 10 150)                      ; below every row, at the left: after b, the open last branch
  (check-equal? (car heard) '(b after)))

(define (pixel hl x y)
  (define px (make-bytes 4))
  (get-argb-pixels (headless-picture hl) x y 1 1 px)
  (bytes->list px))

(test-case "the list draws where the drop would go, and takes it away when the drag ends"
  (define el
    (list-view #:row-height 20 #:grow 1 #:source (list-source '(a b c d))
               #:drag-row (lambda (item) (drag (drag-data #:value item) #:within-window? #t))
               #:drop-row (row-drop #:over (lambda (e item place) 'move) #:on-drop void)))
  (define hl (show el))
  (define before-line (pixel hl 150 44)) (define before-frame (pixel hl 150 65))
  (drag! hl 40 (mid-row 0) 40 (+ 4 20 18) #:hold? #t)   ; the lower edge of b: a line between b and c
  (check-not-equal? (pixel hl 150 44) before-line)
  (headless-move! hl 40 (mid-row 3))                     ; the middle of d: a frame round it
  (check-equal? (pixel hl 150 44) before-line "the line is gone")
  (check-not-equal? (pixel hl 150 65) before-frame)
  (headless-up! hl 40 (mid-row 3))
  (headless-frame! hl)
  (check-equal? (pixel hl 150 65) before-frame))

(test-case "a list that is scrolled tells the row under the pointer, and a drag held at its edge scrolls it"
  (define heard #f)
  (define el
    (list-view #:row-height 20 #:grow 1 #:source (list-source (build-list 100 values))
               #:drag-row (lambda (item) (drag (drag-data #:value item)))
               #:drop-row (row-drop #:over (lambda (e item place) (and (not (eq? place 'on)) 'move))
                                    #:on-drop (lambda (e action item place) (set! heard (list item place))))))
  (define hl (show el))
  (list-view-scroll-to! el 49)
  (headless-frame! hl)
  (define top (list-view-top el))
  (check-true (> top 20))
  (drag! hl 40 (mid-row 1) 40 (+ (rect-y (list-view-row-rect el (+ top 3))) 2))
  (check-equal? heard (list (+ top 3) 'before))
  (drag! hl 40 (mid-row 1) 40 195 #:hold? #t)            ; held at the lower edge
  (headless-tick! hl 100) (headless-tick! hl 200) (headless-tick! hl 300)
  (check-true (> (list-view-top el) top) "the drag scrolled the list")
  ;; the list scrolls by pixels (#266), so the row at the pointer is the one whose rectangle holds it, the ninth or
  ;; the tenth below the first row in view
  (define there (list-view-row-at el 40 195))
  (define there-rect (list-view-row-rect el there))
  (check-true (<= (rect-y there-rect) 195 (+ (rect-y there-rect) (rect-h there-rect) -1)) "the row's rectangle holds the pointer")
  (check-true (<= 9 (- there (list-view-top el)) 10))
  (headless-up! hl 40 195)
  (check-equal? (car heard) there "the row there now"))

(test-case "a plain row element that was kept for the press is asked for again when the press becomes a drag"
  (define selected (box #f))
  (define el
    (list-view #:row-height 20 #:grow 1 #:source (list-source '(a b))
               #:on-select (lambda (k) (set-box! selected k))
               #:row (lambda (item selected?) (text (format "~a~a" item (if selected? "!" ""))))
               #:drag-row (lambda (item) (drag (drag-data #:value item)))))
  (define hl (show el))
  (headless-down! hl 40 (mid-row 1))
  (headless-move! hl 52 (mid-row 1))
  (check-true (and (root-dragged (headless-root hl)) #t))
  (check-equal? (property (second (element-children el)) 'text) "b!" "the selected row's element is the new one")
  (void (headless-up! hl 52 (mid-row 1))))

(test-case "a drop on the heading goes before the first row, or on it (#497)"
  (define (dropped wanted)
    (define heard #f)
    (define el
      (list-view #:row-height 20 #:grow 1 #:source (list-source '(a b c)) #:columns '(("Name" #f) ("Size" 60))
                 #:drop-row (row-drop #:over (lambda (e item place) (and (eq? place wanted) 'copy))
                                      #:on-drop (lambda (e action item place) (set! heard (list action item place))))))
    (define hl (show el))
    (check-false (list-view-row-at el 40 5) "the heading is no row")
    (root-drop! (headless-root hl) 40 5 (drag-data #:text "t") #:actions '(copy))
    heard)
  (check-equal? (dropped 'before) '(copy a before))
  (check-equal? (dropped 'on) '(copy a on))
  (check-false (dropped 'after)))
