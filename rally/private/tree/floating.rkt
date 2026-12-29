#lang racket/base
;; A picture or an element that stands beside a text, or over or under it, and not in a line (layer 1; docs/DESIGN.md section 11, C2b; rally #537). A character with the
;; property 'floating, a name, has it, and a text view's #:floating says what stands there for the name.
;;
;;   (floating content #:stands 'beside #:x 'right #:y 0 #:x-from 'text #:y-from 'paragraph #:apart 8)
;;       content    an inline-image or an inline-view (text-decoration.rkt)
;;       #:stands   'beside: the rows next to it are shorter; 'between: there are none next to it; 'over the text or 'under it, which takes no room
;;       #:x        how far right of the left edge it starts, or 'left, 'center or 'right for a place between the edges
;;       #:x-from   whose edges: 'text, the column of text, or 'page, the paper
;;       #:y        how far down it starts, or 'top, 'center or 'bottom, of the page or its text alone
;;       #:y-from   from where: 'paragraph, the first line of the paragraph with the character, below the space above it; 'line, the character's own line; 'text, where the text of the
;;                  page starts; 'page, the paper's upper edge
;;       #:apart    how much is left free between it and the text, on all sides
;;
;; Lengths are in the pixels that the text is laid out in, as those of a picture in a line are.
(require "../base/contract.rkt" "text-decoration.rkt")
(define stands/c (or/c 'beside 'between 'over 'under))
(define x/c (or/c rational? 'left 'center 'right))
(define y/c (or/c rational? 'top 'center 'bottom))
(define y-from/c (or/c 'paragraph 'line 'text 'page))
(define content/c (or/c inline-image? inline-view?))
(provide
 (contract-out
  [floating? (-> any/c boolean?)]
  [rename new-floating floating (->* (content/c) (#:stands stands/c #:x x/c #:x-from (or/c 'text 'page) #:y y/c #:y-from y-from/c #:apart (and/c rational? (>=/c 0))) floating?)]
  [floating-content (-> floating? content/c)]
  [floating-stands (-> floating? stands/c)]
  [floating-x (-> floating? x/c)]
  [floating-x-from (-> floating? (or/c 'text 'page))]
  [floating-y (-> floating? y/c)]
  [floating-y-from (-> floating? y-from/c)]
  [floating-apart (-> floating? (and/c rational? (>=/c 0)))]
  [floating-takes-room? (-> floating? boolean?)]))

(struct floating (content stands x x-from y y-from apart) #:transparent)
(define (new-floating content #:stands [stands 'beside] #:x [x 'right] #:x-from [x-from 'text] #:y [y 0] #:y-from [y-from 'paragraph] #:apart [apart 8])
  (define (wrong why) (raise-arguments-error 'floating why "stands" stands "y" y "y-from" y-from))
  (when (and (symbol? y) (memq y-from '(paragraph line))) (wrong "a place at the top, in the middle or at the bottom is one on the page"))
  ;; the text's lines would go by where the page starts, and the page by its lines
  (when (and (memq stands '(beside between)) (not (eq? y-from 'paragraph))) (wrong "what the text makes room for stands by its paragraph"))
  ;; an element is a child of the view, and is drawn after the view's own text
  (when (and (eq? stands 'under) (inline-view? content)) (wrong "an element cannot stand under the text"))
  (floating content stands x x-from y y-from apart))
(define (floating-takes-room? v) (and (memq (floating-stands v) '(beside between)) #t))
