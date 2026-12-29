#lang racket/base
;; What a text view keeps (rally #468): what is the person's, its document and its text-view-state, which go along when an element is made
;; in its place (#:keeps), and the rest. What is asked of those alone is here too.
(require "../../tree/element.rkt" "../../runtime/element-services.rkt" "../../base/geom.rkt" "../../base/text-lib.rkt" "../../mechanisms/text-view-state.rkt")
(provide (struct-out text-state) state (struct-out heights) heights-moved! kept-document keep-document! view keep-view!
         printed? make-printed! margin-view? make-margin-view! ranges-of one-range? selected-spans lone-caret same-selection? selection-within view-selecting
         laid-out? active? typing? focus-inside? holds-focus?)

;; Everything that is the element's own. Each is #f while there is nothing to say.
(struct text-state
  (;; the document as it came
   watching?     ; whether the element hears of a document or a change that is set
   taken         ; the last transaction of #:change that led from the text held to the one given: each is used once
   sources       ; (cons decorations sources): the #:decorations as given, and as moved by the edits since
   ;; the text laid out
   laying        ; the size that a layout under way gives the view
   flow          ; (cons key (cons flow state)), the text as shown, and what it was made from (geometry.rkt)
   cache         ; what one flow leaves for the next
   sizes         ; a number that goes up when an element in the text turns out to have another size
   heights       ; how high all of the text is (sheets.rkt)
   ;; on sheets of paper (sheets.rkt, edges.rkt)
   sections      ; #(text properties setup sections), where the sections start (column.rkt)
   plan          ; what the pages go by, and what that was made of (sheets.rkt)
   pages         ; where each page starts, of the heights' flow
   desk          ; #(pages top offset part Y), where the view was last scrolled to
   counted       ; how many pages there are said to be: while they are being worked out, what it was
   told-pages    ; the number that on-pages was last told
   edges         ; the headers and footers laid out, by what they say
   ;; in something that scrolls
   band          ; (cons from to), what of the view is painted and told of (geometry.rkt)
   more-below?   ; whether the text ended below the view when its height was last known (bar.rkt)
   ;; the scrolling that waits
   revealed?     ; whether the view is where it is for its caret to be in sight
   unsettled?    ; before the view has a size: 'reveal, a caret to show; #t, a place to scroll to
   reported      ; the top row that on-scroll was last told of
   pinned        ; what was at the pointer before the text changed its size (scroll.rkt)
   ;; the pointer
   drag          ; a selection being dragged out (pointer.rkt)
   held          ; (cons x y), where the pointer that drags it is
   holding?      ; whether the text scrolls because that is past the edge
   pressed-on    ; the button went down on the selection, and has not moved yet nor been let go
   dragged       ; the text that is being dragged, and where it is in the document (drag.rkt)
   drop-at       ; where what is over the view would go, (cons position side)
   ;; what stands in the text or over it
   inlines       ; the elements in the text, by their keys (geometry.rkt)
   layer         ; the element that holds those in view
 completer     ; the list of what could be typed (completions.rkt)
   ;; what stands at a page's foot and in its margins
   foot          ; (cons key plan), the foot-plan of the pages, and what it was made of (sheets.rkt)
   margin)       ; the text in a margin or at a foot that is being edited (margin.rkt)
  #:mutable #:authentic)
(define (state el)
  (define data (element-data el))
  (or (hash-ref data 'text #f)
      (let ([st (text-state #f #f #f #f #f #f 0 #f #f #f #f #f #f #f #f #f #f #f #f 0 #f #f #f #f #f #f #f #f #f #f #f #f)])
        (hash-set! data 'text st)
        st)))

;; A view that is drawn on paper and not shown: it has no scroll bar.
(define (printed? el) (element-datum el 'printed #f))
(define (make-printed! el) (hash-set! (element-data el) 'printed #t))
;; A view that edits a text in a margin of another view's page, in its place (margin.rkt): the other says what of it shows, so it never scrolls by itself. Its text ends with
;; a line break that stays, and the caret does not go behind it.
(define (margin-view? el) (element-datum el 'margin #f))
(define (make-margin-view! el) (hash-set! (element-data el) 'margin #t))

(define (kept-document el) (element-datum el 'document #f))
(define (keep-document! el d) (hash-set! (element-data el) 'document d))
(define (keep-view! el s) (hash-set! (element-data el) 'view s))
(define (view el) (element-datum el 'view initial-text-view-state))

;; ---- the selection ----------------------------------------------------------------------------------

;; Whether one range is all of the selection; its ranges, and those of them that are not empty as (cons from to).
(define (ranges-of s) (selection-ranges (text-view-state-selection s)))
(define (one-range? s) (null? (cdr (ranges-of s))))
(define (selected-spans s) (for/list ([r (in-list (ranges-of s))] #:unless (sel-range-empty? r)) (cons (sel-range-from r) (sel-range-to r))))
;; Where the caret is when it is all there is of the selection, else #f.
(define (lone-caret s) (and (one-range? s) (= (text-view-state-anchor s) (text-view-state-caret s)) (text-view-state-caret s)))
(define (same-selection? a b) (equal? (text-view-state-selection a) (text-view-state-selection b)))
;; The selection held to a text of n characters.
(define (selection-within sel n)
  (if (selection-length-ok? sel n) sel (selection-update sel (lambda (r _i) (sel-range (min n (sel-range-anchor r)) (min n (sel-range-head r)))))))
;; The state with sel selected, and nothing being composed.
(define (view-selecting s sel affinity)
  (struct-copy text-view-state (view-ranges s (selection-ranges sel) (selection-main-index sel) affinity) [preedit #f]))

;; ---- the element ------------------------------------------------------------------------------------

(define (laid-out? el) (not (rect-empty? (element-bounds el))))
;; It has the focus, or the menu that has it opened here.
(define (active? el) (or (has-state? el 'focused) (has-state? el 'menu)))
(define (typing? el) (and (active? el) (element-enabled? el)))
;; Whether an element in the text has the focus; and whether k or something in it has.
(define (focus-inside? el)
  (define r (element-root-of el))
  (define f (and r (root-focused r)))
  (and f (not (eq? f el)) (memq el (element-ancestors f)) #t))
(define (holds-focus? el k)
  (define r (element-root-of el))
  (define f (and r (root-focused r)))
  (and f (or (eq? f k) (memq k (element-ancestors f))) #t))

;; ---- the heights ------------------------------------------------------------------------------------

;; of-flow: a flow-heights. edits: what led from the text of its flow to the document, or #f where that is not known, as after an input
;; method's composition.
(struct heights (of-flow [edits #:mutable]))
(define (heights-moved! el c)
  (define held (text-state-heights (state el)))
  (when (and held (heights-edits held)) (set-heights-edits! held (changes-compose (heights-edits held) c))))
