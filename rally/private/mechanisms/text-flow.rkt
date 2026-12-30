#lang racket/base
;; A long text laid out in rows, as much of it as is asked for (layer 2; docs/DESIGN.md section 11, C2, #123 and
;; #148). Pure: a text-flow is an immutable value made of a text, its decorations and how to show them, and every
;; question about places on the screen is a function of it. A text view asks; nothing here knows an element.
;;
;;   (make-text-flow text #:theme #:font #:ink #:width #:sources #:spacing #:cache)
;;                                   #:view-size says how large an element shown in the text is: (inline-view -> w h)
;;                                   #:after the flow before and the change set from its text to this one: what is as it was is taken over from it
;;   (flow-row-at f pos affinity)    the row that shows a position
;;   (flow-row-after f row)  (flow-row-before f row)      its neighbours, or #f
;;   (flow-caret-x f row pos affinity)  (flow-hit f row x)  (flow-spans f row from to)
;;   (flow-row-height row)           all a row takes, from its top to the next one's. The first row of a line has the line's space
;;                                   above in it, (flow-row-space-before row), and the last the space below: what is between is
;;                                   (flow-row-line-height row), where the letters, the caret and a selection are
;;   (flow-move f pos affinity dir)  a step 'left or 'right as drawn; (flow-step f pos dir) 'back or 'forward as read
;;
;;
;; Rows and lines. Rows stand one below another: scrolling and the scroll bar go by them. A line of letters is where the
;; caret, a click, a selection and what is drawn are. In a text without tables a row is a line (flow-line?), and what
;; takes a row above takes a line. A table's row (#363) holds the lines of its cells, each at a place of its own:
;;   (flow-place-at f pos affinity)  the line that shows a position, the row it is in, and x and y from that row's left and top
;;   (flow-row-places f row)         all the lines that show in a row
;;   (flow-place-in f row x y)       the one nearest a point of the row; (flow-place-beside f place x 'up) the one above it at x
;;   (flow-x-at f pos affinity)     where the caret at a position is across, from its row's left
;;   (flow-row-cells row)            a table's row's cells, each with its part of the row
;;   (flow-stop f pos dir)           pos, or from a place where no caret can stand the next one that way: the empty lines that
;;                                   end a row and a table, and the cells that a merged one covers
;;
;; A line of the text is laid out in pieces of about piece-size characters. Each piece starts where a row starts, so
;; wrapping comes out as it would for the whole line, and typing in a long paragraph lays out one piece again, not the
;; paragraph. A line longer than cut-size is cut there, as if it ended, so nothing walks a line of megabytes.
;;
;; What a row shows is not always what the text holds: a fold hides some, an inlay hint adds some. A piece keeps
;; segments that say which characters shown stand for which in the text:
;;   'text      shown as they are, one for one
;;   'hidden    in the text, not shown
;;   'replaced  shown as something else, and passed by the caret in one step
;;   'virtual   shown, not in the text
;;
;; This module is what the rest of Rally requires. The work is in text-flow/, a module for each part of it, the lowest first, and the
;; drawing in paint-kit/text-flow.rkt:
;;   flow.rkt     the flow, its cache and styles, blocks and rows    tables.rkt   the sources' decorations, and where tables are
;;   shown.rkt    the string that is shown, and back to the text     pieces.rkt   a piece of a line laid out
;;   rows.rkt     from row to row, and the caret in one              cells.rkt    a table's cells, and lines in rows
;;   beside.rkt   what stands beside the text, and the room it takes
;;   carried.rkt  the pieces that an edit left as they were
;;   caret.rkt    the caret's steps                                  blocks.rkt   what can be measured by itself
(require "../base/contract.rkt" "../base/geom.rkt" "../base/text-lib.rkt" "../base/rich-text.rkt" "../drawing/font.rkt" "../drawing/color.rkt"
         "../drawing/text-layout.rkt" "../drawing/text-style.rkt" "../drawing/theme.rkt" "../tree/text-decoration.rkt" "text-geometry.rkt"
         "text-flow/flow.rkt" "text-flow/rows.rkt" "text-flow/cells.rkt" "text-flow/caret.rkt" "text-flow/blocks.rkt" "text-flow/beside.rkt" "text-flow/carried.rkt" "../tree/floating.rkt")
(define position/c exact-nonnegative-integer?)
(provide
 (contract-out
  [make-text-flow (->* (rope? #:theme theme? #:font font? #:ink color/c)
                       (#:width (or/c #f (>=/c 0) (vectorof (cons/c position/c (>=/c 0)))) #:sources (listof decoration-source/c) #:spacing (>=/c 1) #:cache flow-cache?
                        #:view-size (-> inline-view? (values (>=/c 0) (>=/c 0))) #:properties property-set? #:zoom (>/c 0) #:floats (or/c #f floats?) #:larger-space? boolean? #:line-after-table? boolean?
                        #:after (or/c #f (cons/c text-flow? changes?)))
                       text-flow?)]
  [text-flow? (-> any/c boolean?)]
  [text-flow-text (-> text-flow? rope?)]
  [make-flow-cache (-> flow-cache?)]
  [flow-cache? (-> any/c boolean?)]
  [flow-row? (-> any/c boolean?)]
  [flow-line? (-> any/c boolean?)]
  [flow-row-index (-> flow-row? position/c)]
  [flow-row-start (-> flow-row? position/c)]
  [flow-row-end (-> flow-row? position/c)]
  [flow-row-height (-> flow-row? (>=/c 0))]
  [flow-row-space-before (-> flow-line? (>=/c 0))]
  [flow-row-space-after (-> flow-line? (>=/c 0))]
  [flow-row-line-height (-> flow-line? (>=/c 0))]
  [flow-row-room-above (-> flow-line? (>=/c 0))]
  [flow-row-box-below (-> flow-line? (>=/c 0))]
  [flow-row-clear-top (-> flow-line? (>=/c 0))]
  [flow-row-beside? (-> flow-line? boolean?)]
  [flow-row-prefix (-> flow-line? (or/c #f string?))]
  [flow-row-prefix-bounds (-> text-flow? flow-line? rect?)]
  [flow-row-first? (-> flow-line? boolean?)]
  [flow-row-last? (-> flow-line? boolean?)]
  [flow-row-baseline (-> flow-line? real?)]
  [flow-row-rtl? (-> flow-line? boolean?)]
  [flow-row-look (-> flow-line? row-look?)]
  [flow-row-shown (-> flow-line? (listof flow-shown?))]
  [struct flow-shown ([content (or/c string? inline-image? inline-view?)] [from position/c] [to position/c] [bounds rect?])]
  [struct row-look ([style text-style?] [gutter (listof gutter-mark?)])]
  [flow-row-at (->* (text-flow? position/c) (affinity/c) flow-row?)]
  [flow-top-row (-> text-flow? exact-nonnegative-integer? flow-row?)]
  [flow-row-after (-> text-flow? flow-row? (or/c #f flow-row?))]
  [flow-row-before (-> text-flow? flow-row? (or/c #f flow-row?))]
  [flow-row-width (-> flow-line? (>=/c 0))]
  [flow-row-left (-> flow-line? real?)]
  [flow-caret-x (->* (text-flow? flow-line? position/c) (affinity/c) real?)]
  [flow-hit (-> text-flow? flow-line? real? (values position/c affinity/c))]
  [flow-spans (-> text-flow? flow-line? position/c position/c (listof (cons/c real? (>=/c 0))))]
  [flow-move (-> text-flow? position/c affinity/c (or/c 'left 'right) (values position/c affinity/c))]
  [flow-step (-> text-flow? position/c (or/c 'back 'forward) position/c)]
  [flow-hidden-range (-> text-flow? position/c position/c (or/c #f (cons/c position/c position/c)))]
  ;; lines in rows, and tables
  [flow-place? (-> any/c boolean?)]
  [flow-place-row (-> flow-place? flow-row?)]
  [flow-place-line (-> flow-place? flow-line?)]
  [flow-place-x (-> flow-place? real?)]
  [flow-place-y (-> flow-place? real?)]
  [flow-place-cell (-> flow-place? (or/c #f text-table-cell?))]
  [flow-row-places (-> text-flow? flow-row? (listof flow-place?))]
  [flow-place-at (->* (text-flow? position/c) (affinity/c) flow-place?)]
  [flow-place-in (-> text-flow? flow-row? real? real? flow-place?)]
  [flow-x-at (->* (text-flow? position/c) (affinity/c) real?)]
  [flow-place-beside (-> text-flow? flow-place? real? (or/c 'up 'down) (or/c #f flow-place?))]
  [flow-table-at (-> text-flow? position/c (or/c #f text-table?))]
  [flow-row-table (-> flow-row? (or/c #f text-table?))]
  [flow-row-right (-> flow-row? real?)]
  [struct flow-cell ([cell text-table-cell?] [bounds rect?])]
  [flow-row-cells (-> flow-row? (listof flow-cell?))]
  [flow-cell-range (-> text-flow? position/c (or/c #f (cons/c position/c position/c)))]
  [flow-stop (-> text-flow? position/c (or/c 'back 'forward) position/c)]
  [flow-style-font (-> text-flow? (or/c #f symbol? text-style?) font?)]
  [flow-style-ink (-> text-flow? (or/c #f symbol? text-style?) color/c)]
  [flow-color (-> text-flow? (or/c symbol? color/c) color/c)]
  [flow-row-boxed? (-> flow-line? boolean?)]
;; blocks, for what keeps their heights (flow-heights.rkt)
  [struct flow-block ([start position/c] [end position/c] [rows exact-positive-integer?] [height (>=/c 0)] [joined? boolean?]
                      [shape (or/c #f flow-shape?)] [sized (listof (cons/c inline-view? size?))] [boxed? boolean?] [reached list?])]
  [flow-block-at (-> text-flow? position/c flow-block?)]
  [flow-block-after (-> text-flow? flow-block? (or/c #f flow-block?))]
  [flow-row-in-block (-> text-flow? flow-row? (values position/c (>=/c 0)))]
  [flow-block-row (-> text-flow? position/c (>=/c 0) (values flow-row? (>=/c 0)))]
  [struct flow-table-row ([start position/c] [end position/c] [shape flow-shape?])]
  [struct flow-shape ([columns (vectorof real?)] [last? boolean?] [above? boolean?] [below? boolean?])]
  [flow-table-row-at (-> text-flow? position/c (or/c #f flow-table-row?))]
  [flow-afresh (-> text-flow? text-flow?)]
  [flow-measures-as? (-> text-flow? text-flow? boolean?)]
  [flow-widths-otherwise (-> text-flow? text-flow? changes? (listof (cons/c position/c position/c)))]
  [flow-reached (-> text-flow? position/c list?)]
  [flow-floats-otherwise (-> text-flow? text-flow? changes? (listof (cons/c position/c position/c)))]
  ;; what stands beside the text (rally #537)
  [struct float ([at position/c] [from position/c] [name any/c] [what floating?] [x rational?] [y rational?] [w (>/c 0)] [h (>/c 0)])]
  [make-floats (->* ((listof float?)) (#:most (or/c #f (>/c 0)) #:starts-page? (or/c #f (-> position/c any/c)) #:key any/c) floats?)]
  [text-flow-floats (-> text-flow? (or/c #f floats?))]
  [floats-all (-> floats? (listof float?))]
  [flow-width-at (-> text-flow? position/c (or/c #f (>=/c 0)))]
  [flow-view-size (-> text-flow? inline-view? size?)]
  [flow-guess (-> text-flow? position/c position/c (>=/c 0))]
  [text-flow-theme (-> text-flow? theme?)]
  [text-flow-sources (-> text-flow? (listof decoration-source/c))]
  [text-flow-properties (-> text-flow? property-set?)]))

;; What the editing commands ask of a flow.
(define flow-geometry
  (geometry-methods
   (lambda (f) (text-flow-text f))
   (lambda (f pos affinity) (flow-row-rtl? (flow-place-line (flow-place-at f pos affinity))))
   (lambda (f pos affinity) (flow-x-at f pos affinity))
   (lambda (f pos affinity dir) (flow-move f pos affinity dir))
   (lambda (f pos dir) (flow-step f pos dir))
   (lambda (f pos affinity x n) (rows-on f pos affinity x n))
   (lambda (f pos affinity) (let ([line (flow-place-line (flow-place-at f pos affinity))]) (values (flow-row-start line) (flow-row-end line))))
   (lambda (f pos) (flow-stop f pos 'forward))
   (lambda (f from to) (flow-hidden-range f from to))
   (lambda (f pos) (flow-table-at f pos))
   (lambda (f pos) (flow-cell-range f pos))))

(define (make-text-flow text #:theme theme #:font font #:ink ink #:width [width #f] #:sources [sources '()]
                        #:spacing [spacing 1.25] #:cache [cache (make-flow-cache)]
                        #:view-size [view-size (lambda (v) (values 16 16))] #:properties [properties empty-property-set]
                        #:zoom [zoom 1] #:floats [floats #f] #:larger-space? [larger-space? #f] #:line-after-table? [line-after-table? #t]
                        #:after [after #f])
  (define plain (car (text-layout-lines (cache-ref! cache (list 'plain font)
                                                    (lambda () (lay-out-text (list (styled-run "Xg" font "black"))))))))
  (text-flow text theme font ink width sources spacing cache view-size (make-hasheqv) (make-hasheqv) (make-hash) (box #f) plain
             properties (box '()) #f zoom 'ltr larger-space? line-after-table? (if width floats (floats-wide floats)) flow-geometry
             (and after (carry-after (car after) (cdr after)))))
