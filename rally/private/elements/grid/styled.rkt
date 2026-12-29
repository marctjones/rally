#lang racket/base
;; Styled cells (rally #105). A cell without a style is drawn as a label. One with a style may have lines under and through its text,
;; a ground behind it, and be wrapped: its text is laid out by paragraph and drawn line by line.
(require "../../drawing/gfx.rkt" "../../runtime/element-services.rkt" "../../mechanisms/grid-source.rkt"
         (only-in "../../drawing/theme.rkt" theme-color) "../../drawing/text-style.rkt" "../../drawing/text-layout.rkt"
         (only-in "../../drawing/look.rkt" fit-text) "../../paint-kit/base.rkt" (only-in "../line-input.rkt" line-break-symbols) "state.rkt"
         "table.rkt")
(provide styles? style-at cell-color cell-font styled-height draw-styled! display-text (struct-out run) (struct-out bordered))

;; What overflow.rkt finds and borders.rkt draws, which are loaded when a grid first needs them.
;; The text of a cell of the row that goes over the cell's edge: it is drawn as the text of a cell at x that is w wide.
(struct run (column x w align) #:authentic)
;; A cell with a border, in the part of the grid it is drawn in. xs and ys: the columns and the rows of it that are in view, each a pair of
;; where it begins and how large it is; more than one of a merged cell. first-row? and first-column?: whether it is at the table's edge.
(struct bordered (border part x y w h xs ys first-row? first-column?) #:authentic)

(define (styles? el) (grid-source-styles? (src el)))
(define (style-at el r c) (and (not (new-row? el r)) (grid-source-cell-style (src el) r c)))
(define (cell-color el v) (if (symbol? v) (theme-color (element-theme el) v) v))
(define (kind-look el kind) (case kind [(header row-header section) (element-look el kind)] [else #f]))
(define (cell-font el r c st)
  (define font (look-ref (element-look el) 'font))
  (define kl (kind-look el (kind-at el r c)))
  (text-style-font (if kl (look-ref kl 'font font) font) (cell-style-text st)))
;; The paragraphs of t, each laid out: in width w where the style wraps, else on one line. Kept by what they are made of.
(define (cell-layouts el t font w st)
  (define wrap? (cell-style-wrap? st))
  (define kept (grid-state-laid (state el)))
  (when (> (hash-count kept) 1024) (hash-clear! kept))
  (hash-ref! kept (list t font (and wrap? w))
             (lambda ()
               (for/list ([p (in-list (if wrap? (regexp-split #rx"\r\n|[\n\r\u2028\u2029]" t) (list (display-text t))))])
                 (lay-out-text (list (styled-run p font "black")) #:width (and wrap? (max 1 w)))))))
(define (styled-height el t font w st) (for/sum ([l (in-list (cell-layouts el t font w st))]) (text-layout-height l)))
;; t in the box of a cell, in ink.
(define (draw-styled! el g t x y cw rh font ink align st)
  (define room (max 0 (- cw (* 2 pad))))
  (define layouts (cell-layouts el (if (cell-style-wrap? st) t (fit-text (display-text t) room font)) font room st))
  (define high (for/sum ([l (in-list layouts)]) (text-layout-height l)))
  (define text (cell-style-text st))
  (define ground (text-style-background text))
  (define (draw)
    (for/fold ([top (+ y (max 0 (floor (case (cell-style-vertical-align st)
                                         [(top) pad-y] [(bottom) (- rh high pad-y)] [else (/ (- rh high) 2)]))))])
              ([l (in-list layouts)])
      (for ([ln (in-list (text-layout-lines l))] [i (in-naturals)])
        (define w (layout-line-width ln))
        (define left (floor (+ x pad (case align [(end) (- room w)] [(center) (/ (- room w) 2)] [else 0]))))
        (define line-y (+ top (layout-line-top ln)))
        (define base (+ line-y (- (layout-line-baseline ln) (layout-line-top ln))))
        (when ground (fill-rect! g (cell-color el ground) left line-y w (layout-line-height ln)))
        (draw-text-layout-line! g (text-layout-in-ink l ink) i (- left (layout-line-x ln)) line-y)
        (define line-ink (let ([own (text-style-underline-color text)]) (if own (cell-color el own) ink)))
        (case (text-style-underline text)
          [(line) (fill-rect! g line-ink left (+ (floor base) 2) w 1)]
          [(wavy) (draw-wave! g line-ink left (+ (floor base) 2) w)]
          [else (void)])
        (when (eq? (text-style-strike text) 'line) (fill-rect! g ink left (floor (- base (* 0.25 (layout-line-height ln)))) w 1)))
      (+ top (text-layout-height l)))
    (void))
  (unless (string=? t "")
    (if (> high rh) (call-with-clip g x y cw rh draw) (draw))))

(define display-text line-break-symbols)
