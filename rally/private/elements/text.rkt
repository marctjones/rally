#lang racket/base
;; text (layer 4; primitive): measures and draws a line or a paragraph of text.
;;
;;   (text "Name" #:style-class 'caption)
;;   (text "OK" #:look-from 'parent)      in a button: the button's font and colour, by state
;;
;; A primitive because nothing else measures and draws text. The pointer goes through a label to
;; what is under it, unless the label has a tooltip or a context menu of its own.
;;
;; With #:align it is in the middle of a box that is wider, or at its end edge, each line of a wrapped one on its own
;; (rally #290).
;; With #:wrap? #t it goes over as many lines as its width needs, keeping the line breaks it has
;; (rally #217); lines that do not fit in its height are not drawn.
;;
;; Its content is a string, or a list of strings and spans in styles of their own (text-span.rkt, rally #345), which wrap as
;; one paragraph. The text draws all of it. A link in it is a child besides, over the link's own words: that is what Tab
;; stops at, what the pointer presses and what assistive technology finds, with the role 'link.
(require "../base/contract.rkt" racket/list racket/math "../base/geom.rkt" (only-in "../drawing/gfx.rkt" gfx? fill-rect! call-with-clip) "../tree/element.rkt" "../tree/semantics.rkt"
         (only-in "../drawing/look.rkt" text-size) "../drawing/text-layout.rkt"
         "../tree/text-span.rkt" "../drawing/text-style.rkt" "../drawing/theme.rkt" "../tree/action.rkt" "../runtime/behavior.rkt" "../mechanisms/layout.rkt" "../runtime/element-services.rkt" "../mechanisms/input.rkt" (only-in "../tree/property.rkt" takes/c)
         "../paint-kit/base.rkt")
(define align/c (or/c 'start 'center 'end))
(provide text text-type
         (contract-out [text? (-> any/c boolean?)]
                       [draw-text! (->* (gfx? real? real? string? (and/c hash? immutable?)) (#:direction (or/c 'ltr 'rtl) #:align align/c) any)]))

;; The start edge is the left, or the right where the direction is right to left (#200).
(define (draw-text! g w h s look #:direction [direction 'ltr] #:align [align 'start])
  (draw-text-in! g s 0 0 w h look #:center? (eq? align 'center) #:end? (eq? align (if (eq? direction 'rtl) 'start 'end))))
(define (font-of el) (look-ref (element-look el) 'font))

;; The line breaks a string may hold; each piece between them is a paragraph.
(define line-break #rx"\r\n|[\n\r\u2028\u2029]")
;; Whether the content is one string, in one style: the usual case, which goes the short way.
(define (plain? el) (string? (property el 'text)))
(define (paragraphs el) (regexp-split line-break (property el 'text)))
;; A word, or one character of a script written without spaces, which may wrap anywhere.
(define unbreakable #px"[\u2E80-\u9FFF\uF900-\uFAFF\uFF00-\uFFEF]|[^\\s\u2E80-\u9FFF\uF900-\uFAFF\uFF00-\uFFEF]+")

;; The natural size: on one line, or for a text that wraps, one for each of its paragraphs.
(define (natural-size el)
  (define-values (w h)
    (cond
      [(not (plain? el))
       (for/fold ([w 0] [h 0]) ([l (in-list (styled-layouts el #f))])
         (values (max w (text-layout-width l)) (+ h (text-layout-height l))))]
      [(property el 'wrap?)
        (for/fold ([w 0] [h 0]) ([p (in-list (paragraphs el))])
          (define-values (pw ph) (text-size p (font-of el)))
          (values (max w pw) (+ h ph)))]
      [else (text-size (property el 'text) (font-of el))]))
  (size (max 1 (exact-ceiling w)) (+ (exact-ceiling h) 2)))

(define (widest-word el)
  (and (property el 'wrap?)
       (for*/fold ([m 1]) ([s (in-list (spans el))]
                           [font (in-value (if (plain? el) (font-of el) (span-font el s)))]
                           [word (in-list (regexp-match* unbreakable (text-span-text s)))])
         (define-values (w h) (text-size word font))
         (max m (exact-ceiling w)))))

;; The paragraphs laid out in lines at width w, kept until the text, the font or the width is another.
(define (wrapped el w)
  (define key (list (property el 'text) (font-of el) w))
  (define kept (element-datum el 'wrapped #f))
  (cond
    [(and kept (equal? (car kept) key)) (cdr kept)]
    [else
     (define layouts
       (for/list ([p (in-list (paragraphs el))])
         (lay-out-text (list (styled-run p (font-of el) "black")) #:width w)))
     (hash-set! (element-data el) 'wrapped (cons key layouts))
     layouts]))

;; ---- several styles ----------------------------------------------------------------------------------

(define (spans el)
  (define content (property el 'text))
  (for/list ([s (in-list (if (list? content) content (list content)))]) (if (string? s) (text-span s) s)))
(define link-style (text-style #:color 'accent-text #:underline 'line))
;; A span's style with a name looked up in the theme; a link's own goes over the one that all links have.
(define (span-style el s)
  (define given (text-span-style s))
  (define style (if (symbol? given) (theme-text-style (element-theme el) given) given))
  (if (text-span-action s) (merge-text-styles link-style style) style))
(define (span-font el s) (text-style-font (font-of el) (span-style el s)))
;; A theme that has no colour of its own for links has 'accent.
(define (role-ink el v)
  (define ink (theme-value (element-theme el) v))
  (if (symbol? ink) (theme-value (element-theme el) 'accent) ink))
(define (span-ink el s enabled?)
  (define color (and enabled? (text-style-color (span-style el s))))
  (if color (role-ink el color) (look-ref (element-look el) 'foreground)))

;; What stands on each line of the content, cut at the line breaks: a list of (cons string span) for each paragraph.
(define (styled-paragraphs el)
  (define-values (done line)
    (for/fold ([done '()] [line '()]) ([s (in-list (spans el))])
      (define pieces (regexp-split line-break (text-span-text s)))
      (for/fold ([done done] [line (cons (cons (car pieces) s) line)]) ([p (in-list (cdr pieces))])
        (values (cons (reverse line) done) (list (cons p s))))))
  (reverse (cons (if (null? line) (list (cons "" (text-span ""))) (reverse line)) done)))
;; A paragraph's pieces with where each starts and ends in it: (list span from to).
(define (ranges paragraph)
  (define-values (out end)
    (for/fold ([out '()] [at 0]) ([p (in-list paragraph)])
      (define to (+ at (string-length (car p))))
      (values (cons (list (cdr p) at to) out) to)))
  (reverse out))

;; The paragraphs laid out at width w, or each on one line for #f; kept until something they are made of is another.
(define (styled-layouts el w)
  (define enabled (links-enabled el))
  (define key (list (property el 'text) (font-of el) (look-ref (element-look el) 'foreground) (element-theme el) enabled))
  (define kept (element-datum el 'styled #f))
  (define table (if (and kept (equal? (car kept) key)) (cdr kept) (make-hash)))
  (hash-set! (element-data el) 'styled (cons key table))
  (when (> (hash-count table) 4) (hash-clear! table))
  (hash-ref! table w
             (lambda ()
               (define off (for/list ([s (in-list (links el))] [on? (in-list enabled)] #:unless on?) s))
               (for/list ([paragraph (in-list (styled-paragraphs el))])
                 (lay-out-text #:width w
                               (for/list ([p (in-list paragraph)])
                                 (define s (cdr p))
                                 (define style (span-style el s))
                                 (styled-run (car p) (span-font el s) (span-ink el s (and (element-enabled? el) (not (memq s off))))
                                             #:underline (let ([line (text-style-underline style)]) (case line [(line wavy) line] [(dotted) 'line] [else #f]))
                                             #:underline-ink (let ([color (text-style-underline-color style)]) (and color (element-enabled? el) (role-ink el color)))
                                             #:strike? (eq? (text-style-strike style) 'line))))))))

;; The width that the paragraphs are laid out for in a box of width w.
(define (line-room el w) (and (property el 'wrap?) w))
;; Calls (proc paragraph layout left-of y) for each paragraph in a box of width w: left-of gives how far a line is moved
;; from its place in the layout.
(define (for-each-paragraph el w proc)
  (for/fold ([y 1]) ([paragraph (in-list (styled-paragraphs el))] [l (in-list (styled-layouts el (line-room el w)))])
    (proc paragraph l (lambda (line) (- (line-left el l line w) (layout-line-x line))) y)
    (+ y (text-layout-height l)))
  (void))
;; The rectangles from one position of a paragraph to another, where they are drawn.
(define (rects-of l from to left-of y)
  (for*/list ([line (in-list (text-layout-lines l))]
              [r (in-list (text-layout-selection l (max from (layout-line-from line)) (max from (min to (layout-line-to line)))))]
              #:when (= (rect-y r) (layout-line-top line)))
    (rect-translate r (left-of line) y)))

(define (draw-styled! g w h el)
  (for-each-paragraph el w
    (lambda (paragraph l left-of y)
      (define grounds (for*/list ([r (in-list (ranges paragraph))] [ground (in-value (text-style-background (span-style el (car r))))] #:when ground)
                      (cons ground (rects-of l (cadr r) (caddr r) left-of y))))
      (for* ([m (in-list grounds)] [ground (in-value (car m))] [r (in-list (cdr m))])
        (fill-rect! g (role-ink el ground) (rect-x r) (rect-y r) (rect-w r) (rect-h r)))
      (for ([line (in-list (text-layout-lines l))] [i (in-naturals)])
        (define top (+ y (layout-line-top line)))
        (when (<= (+ top (layout-line-height line)) (+ h 1))
          (draw-text-layout-line! g l i (left-of line) top))))))

;; ---- links -------------------------------------------------------------------------------------------

;; What is pressed of a text: it covers the words of one link, on however many lines, and draws only the ring round them.
(define-element link-area
  #:properties (append look-properties
                       (properties [text "" accessibility #:contract string?]
                                   [action void #:contract (takes/c (-> any))]
                                   [visited? #f accessibility #:contract boolean?]
                                   [rects '() paint #:contract (listof rect?)]))
  #:hit (lambda (el x y) (for/or ([r (in-list (property el 'rects))]) (rect-contains? r x y)))
  #:paint (lambda (el g w h)
            (when (focused? el)
              (for ([r (in-list (property el 'rects))])
                (draw-focus-ring! g (rect-x r) (rect-y r) (rect-w r) (rect-h r) (hash-set (element-look el) 'radius 2)))))
  #:overflow ring-overflow
  #:cursor (lambda (el x y) 'pointer)
  #:on-event (lambda (el e) (press-behavior el e (lambda () (follow! el))))
  #:focusable? #t
  #:role 'link
  #:semantics (lambda (el)
                (semantics #:role 'link #:name (property el 'text) #:text (property el 'text) #:states (if (property el 'visited?) '(visited) '())
                           #:actions (hasheq 'press (lambda (arg) (fire! el (make-pointer-event 'click)))))))

;; A link that was followed says so from then on. The text keeps which: its words, and how many links before it have the same, so that they are
;; known again when the program makes its list again.
(define (follow! area)
  (define el (element-parent area))
  (when el
    (hash-set! (element-data el) 'followed (hash-set (followed el) (element-datum area 'place #f) #t))
    (set-property! area 'visited? #t))
  (run-callback! area 'action))
(define (followed el) (element-datum el 'followed (hash)))
(define (places-of its)
  (for/fold ([seen (hash)] [out '()] #:result (reverse out)) ([s (in-list its)])
    (define words (text-span-text s)) (define n (hash-ref seen words 0))
    (values (hash-set seen words (add1 n)) (cons (cons words n) out))))

(define (links el) (if (plain? el) '() (filter text-span-action (spans el))))
(define (enabled-of run) (if (action? run) (action-enabled? run) #t))
(define (links-enabled el)
  (define areas (element-children el))
  (define its (links el))
  (if (= (length areas) (length its)) (map element-enabled? areas) (map (lambda (s) #t) its)))

;; One child for each link. A child stays when its link says the same, so that one with the focus keeps it though the
;; program made its list again.
(define (sync-links! el)
  (define its (links el))
  (define old (element-children el))
  (define new
    (for/list ([s (in-list its)] [place (in-list (places-of its))] [i (in-naturals)])
      (define run (text-span-action s))
      (define before (and (< i (length old)) (list-ref old i)))
      (cond
        [(and before (equal? (property before 'text) (text-span-text s))
              (eq? (element-datum before 'enabled-of #f) (enabled-of run)))
         (set-property! before 'action run)
         before]
        [else
         (define area (link-area #:text (text-span-text s) #:action run #:enabled? (enabled-of run) #:visited? (hash-ref (followed el) place #f)))
         (hash-set! (element-data area) 'enabled-of (enabled-of run))
         (hash-set! (element-data area) 'place place)
         (watch-properties! area '(enabled?) (lambda () (invalidate! el '(measure paint))))
         area])))
  (unless (and (= (length old) (length new)) (andmap eq? old new)) (set-children! el new)))

(define (place-links! el w)
  (define areas (element-children el))
  (unless (null? areas)
    (define found (make-hasheq))   ; span -> its rectangles, the last ones first
    (for-each-paragraph el w
      (lambda (paragraph l left-of y)
        (for ([r (in-list (ranges paragraph))] #:when (text-span-action (car r)))
          (hash-update! found (car r) (lambda (rs) (append rs (rects-of l (cadr r) (caddr r) left-of y))) '()))))
    (for ([s (in-list (links el))] [area (in-list areas)])
      (define rects (hash-ref found s '()))
      (define all (if (null? rects) (rect 0 0 0 0) (for/fold ([all (car rects)]) ([r (in-list (cdr rects))]) (rect-union all r))))
      (set-property! area 'rects (for/list ([r (in-list rects)]) (rect-translate r (- (rect-x all)) (- (rect-y all)))))
      (layout-child! area (tight (rect-w all) (rect-h all)))
      (place-child! area (rect-x all) (rect-y all)))))

;; ---- the element -------------------------------------------------------------------------------------

(define (layout el c)
  (sync-links! el)
  (define n (natural-size el))
  (define s
    (constraints-clamp c (if (and (property el 'wrap?) (< (constraints-max-w c) (size-w n)))
                        (let ([w (constraints-max-w c)])
                          (size w (+ 2 (exact-ceiling (for/sum ([l (in-list (if (plain? el) (wrapped el w) (styled-layouts el w)))])
                                                        (text-layout-height l))))))
                        n)))
  (place-links! el (size-w s))
  s)

;; Where a line starts in a box of width w. Its start edge is the right where the element or the paragraph goes from right
;; to left; its end edge is the other.
(define (line-left el l line w)
  (define align (property el 'align))
  (define rtl? (or (eq? (property el 'direction) 'rtl) (text-layout-rtl? l)))
  (define room (- w (layout-line-width line)))
  (cond [(eq? align 'center) (floor (/ room 2))] [(eq? align (if rtl? 'start 'end)) room] [else 0]))
(define (draw-wrapped! g w h el)
  ;; a letter wider than the whole box is cut off there: nothing outside it is painted again with it
  (if (for*/or ([l (in-list (wrapped el w))] [line (in-list (text-layout-lines l))]) (> (layout-line-width line) w))
      (call-with-clip g 0 0 w h (lambda () (draw-lines! g w h el)))
      (draw-lines! g w h el)))
(define (draw-lines! g w h el)
  (define ink (look-ref (element-look el) 'foreground))
  (for/fold ([y 1]) ([l (in-list (wrapped el w))])
    (define inked (text-layout-in-ink l ink))
    (for ([line (in-list (text-layout-lines l))] [i (in-naturals)])
      (define top (+ y (layout-line-top line)))
      (when (<= (+ top (layout-line-height line)) (+ h 1))
        ;; the layout has a place for the line, which is taken off again
        (draw-text-layout-line! g inked i (- (line-left el l line w) (layout-line-x line)) top)))
    (+ y (text-layout-height l)))
  (void))

(define-element text
  #:properties (append look-properties (properties [text "" measure paint accessibility #:contract text-content/c]
                                                   [wrap? #f measure paint #:contract boolean?]
                                                   [align 'start measure paint #:contract align/c]))
  #:keeps '(followed)
  #:content 'text
  #:intrinsic natural-size
  #:min-content widest-word
  #:layout layout
  #:paint (lambda (el g w h)
            (cond
              [(not (plain? el)) (draw-styled! g w h el)]
              [(property el 'wrap?) (draw-wrapped! g w h el)]
              [else (draw-text! g w h (property el 'text) (element-look el) #:direction (property el 'direction)
                                #:align (property el 'align))]))
  #:hit (lambda (el x y) (and (or (property el 'context-menu) (property el 'tooltip)) #t))
  #:role 'label
  #:semantics (lambda (el)
                (define s (text-content-string (property el 'text)))
                (semantics #:role 'label #:name (and (not (string=? s "")) s) #:text s)))
