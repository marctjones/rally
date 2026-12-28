#lang racket/base
;; Where things are in a text laid out, as far as editing asks (layer 2; rally #469): the commands of text-editing.rkt go by this and by nothing else, so
;; they are the same for a text of rows, of columns of cells or of one line. Positions are characters of the text.
;;
;;   (geometry-text g)                  the text laid out, a rope
;;   (geometry-rtl? g pos affinity)     whether the line that shows pos reads from the right
;;   (geometry-x g pos affinity)        where the caret at pos is across
;;   (geometry-move g pos affinity dir) -> pos, affinity: one step 'left or 'right as drawn
;;   (geometry-step g pos dir)          one step 'back or 'forward as read
;;   (geometry-rows g pos affinity x n) -> how many rows it went, pos, affinity: n rows down (up below 0), as far as there are rows, at x
;;   (geometry-row g pos affinity)      -> from, to: the row that shows pos
;;   (geometry-stop g pos)              pos, or the next place after it where a caret can stand
;;   (geometry-hidden g from to)        what is there in the text and not shown, as (cons from to), or #f
;;   (geometry-table g pos)             the table at pos, or #f; (geometry-cell g pos), the part of the text that its cell there is, as (cons from to)
;;
;; A text-flow is one (text-flow.rkt). (line-geometry t laid) is a text in one line, which is t whole: laid is a procedure that gives its text-layout,
;; character for character, or #f, which leaves only the order it is read in. It is asked when a command wants to know what is drawn.
(require racket/promise "../base/text-lib.rkt" "../base/geom.rkt" "../drawing/text-layout.rkt")
(provide prop:text-geometry (struct-out geometry-methods) text-geometry? line-geometry
         geometry-text geometry-rtl? geometry-x geometry-move geometry-step geometry-rows geometry-row geometry-stop geometry-hidden geometry-table geometry-cell)

;; The property's value: the procedures above, each of which takes the geometry first; or a procedure from the geometry to such a value.
(struct geometry-methods (text rtl? x move step rows row stop hidden table cell))
(define-values (prop:text-geometry text-geometry? property-of) (make-struct-type-property 'text-geometry))
(define (methods g) (let ([m (property-of g)]) (if (procedure? m) (m g) m)))

(define (geometry-text g) ((geometry-methods-text (methods g)) g))
(define (geometry-rtl? g pos affinity) ((geometry-methods-rtl? (methods g)) g pos affinity))
(define (geometry-x g pos affinity) ((geometry-methods-x (methods g)) g pos affinity))
(define (geometry-move g pos affinity dir) ((geometry-methods-move (methods g)) g pos affinity dir))
(define (geometry-step g pos dir) ((geometry-methods-step (methods g)) g pos dir))
(define (geometry-rows g pos affinity x n) ((geometry-methods-rows (methods g)) g pos affinity x n))
(define (geometry-row g pos affinity) ((geometry-methods-row (methods g)) g pos affinity))
(define (geometry-stop g pos) ((geometry-methods-stop (methods g)) g pos))
(define (geometry-hidden g from to) ((geometry-methods-hidden (methods g)) g from to))
(define (geometry-table g pos) ((geometry-methods-table (methods g)) g pos))
(define (geometry-cell g pos) ((geometry-methods-cell (methods g)) g pos))

;; ---- one line -------------------------------------------------------------------------------------

(struct line (text string laid)
  #:property prop:text-geometry
  (geometry-methods
   (lambda (g) (line-text g))
   (lambda (g pos affinity) (let ([l (layout-of g)]) (and l (text-layout-rtl? l))))
   (lambda (g pos affinity) (let ([l (layout-of g)]) (if l (rect-x (text-layout-caret l pos affinity)) pos)))
   (lambda (g pos affinity dir)
     (define l (layout-of g))
     (define s (force (line-string g)))
     (if l
         ;; what is drawn may have more stops than the text: a password's dots do, for an emoji of several characters
         (text-layout-step l pos affinity dir (lambda (p side) (= p (grapheme-floor s p))))
         (values (one-step s pos (if (eq? dir 'left) 'back 'forward)) 'after)))
   (lambda (g pos dir) (one-step (force (line-string g)) pos dir))
   (lambda (g pos affinity x n) (values 0 pos affinity))
   (lambda (g pos affinity) (values 0 (rope-length (line-text g))))
   (lambda (g pos) pos)
   (lambda (g from to) #f)
   (lambda (g pos) #f)
   (lambda (g pos) #f)))
(define (line-geometry t [laid #f]) (line t (delay (rope->string t)) (delay (and laid (laid)))))
(define (layout-of g) (force (line-laid g)))
(define (one-step s pos dir) (if (eq? dir 'back) (grapheme-previous s pos) (grapheme-next s pos)))
