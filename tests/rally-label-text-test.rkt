#lang racket/base
;; One text path (rally #164): labels, list rows, menus and menu titles are text layouts, as a text field's
;; text is, so Arabic is joined and an emoji is one character in every control. What a control draws is read
;; from its display list; pixels are read once, to show that what is drawn is as wide as the layout says.
(require rackunit racket/class racket/draw racket/list racket/string
         "../geom.rkt" "../gfx.rkt" "../element.rkt" "../layout.rkt" "../root.rkt" "../look.rkt" "../controls/base.rkt" "../text-layout.rkt" "../pango-text.rkt"
         "../private/display-list.rkt" "../item-source.rkt" "../menu-bar.rkt" "../theme.rkt"
         "../controls/simple.rkt" "../controls/menu.rkt" "../elements/list-view.rkt" "../elements/menu-strip.rkt"
         "../elements/text-field.rkt" "../theme/default.rkt" "../host/headless.rkt")

(define salaam "\u0633\u0644\u0627\u0645")       ; four Arabic letters, joined; lam and alef are one shape
(define family "\U0001F468\u200D\U0001F469\u200D\U0001F467")   ; one emoji of five code points
(define font (theme-font light-theme))
(define (lay s) (lay-out-text pango-shaper (list (styled-run s font "black"))))
(define (width s) (text-layout-width (lay s)))

;; The text layouts in a display list, however deep: each as (list text x y).
(define (texts-drawn ops)
  (append*
   (for/list ([op (in-list ops)])
     (case (car op)
       [(drawn) (define what (cadr op))
                (list (list (string-append* (map car (car (cadr what)))) (caddr what) (cadddr what)))]
       [(clip translate) (texts-drawn (last op))]
       [else '()]))))
(define (drawn-strings el) (map car (texts-drawn (element-display-list el))))

;; The columns of img that hold ink, first and last.
(define (ink-columns img)
  (define w (send img get-width)) (define h (send img get-height))
  (define bs (make-bytes (* 4 w h)))
  (send img get-argb-pixels 0 0 w h bs)
  (define cols (for*/list ([x (in-range w)] #:when (for/or ([y (in-range h)]) (< (bytes-ref bs (+ 1 (* 4 (+ x (* y w))))) 128))) x))
  (values (first cols) (last cols)))

(test-case "a label is drawn as wide as its layout: Arabic letters are joined, not set one by one"
  (define apart (for/sum ([c (in-string salaam)]) (width (string c))))
  (check-true (> (abs (- apart (width salaam))) 2) "joined, the word has another width than its letters apart")
  (define img (make-image 120 40 #:opaque? #t))
  (define g (image-gfx img))
  (fill-rect! g "white" 0 0 120 40)
  (draw-label! g salaam 10 8 font "black")
  (define-values (left right) (ink-columns img))
  (check-true (>= left 9))
  (check-= (- (add1 right) left) (width salaam) 3 "the ink is as wide as the layout, less the letters' side bearings")
  (define-values (w h) (text-size salaam font))
  (check-= w (width salaam) 0 "and that is the width a control is measured with"))

(test-case "a button, a list row, a menu item and a menu title each draw an Arabic label as one layout"
  (define b (button salaam))
  (define lst (list-view #:source (list-source (list salaam "two") #:label values)))
  (define m (menu (list (menu-item salaam void) (menu-item "Close" void))))
  (define hl (make-headless (column b lst) #:width 300 #:height 300 #:theme light-theme))
  (headless-frame! hl)
  (check-equal? (drawn-strings (car (element-children b))) (list salaam))
  (check-equal? (drawn-strings lst) (list salaam "two"))
  (root-open-overlay! (headless-root hl) m 10 10)
  (headless-frame! hl)
  (check-equal? (drawn-strings m) (list salaam "Close"))
  ;; the button is as wide as the joined word asks
  (define-values (w h) (text-size salaam (look-ref (element-look (car (element-children b))) 'font)))
  (check-true (>= (rect-w (element-bounds (car (element-children b)))) w))
  ;; a menu bar's titles
  (define frame (menu-bar-frame (column (text-field "body")) #:bar (menu-bar (bar-menu salaam (menu-command "Open" void))) #:os 'unix))
  (define hl2 (make-headless frame #:width 300 #:height 200 #:theme light-theme))
  (headless-frame! hl2)
  (check-equal? (drawn-strings (menu-bar-frame-strip frame)) (list salaam)))

(test-case "a mnemonic's underline is under its letter where the layout drew it"
  (define frame (menu-bar-frame (column (text-field "body")) #:bar (menu-bar (bar-menu "Fi&le" (menu-command "Open" void))) #:os 'unix))
  (define hl (make-headless frame #:width 300 #:height 200 #:theme light-theme))
  (root-key! (headless-root hl) 'key-down 'alt)      ; Alt shows the mnemonics
  (headless-frame! hl)
  (define s (menu-bar-frame-strip frame))
  (define ops (element-display-list s))
  (define title (car (texts-drawn ops)))
  (define l (lay-out-text pango-shaper (list (styled-run "File" (look-ref (element-look s) 'font) "black"))))
  (define span (car (text-layout-selection l 2 3)))
  (define rule (for/first ([op (in-list ops)] #:when (and (eq? (car op) 'fill-rect) (= (list-ref op 5) 1) (< (list-ref op 4) 20))) op))
  (check-not-false rule "an underline is drawn")
  (check-= (list-ref rule 2) (+ (cadr title) (rect-x span)) 0.01)
  (check-= (list-ref rule 4) (rect-w span) 0.01))

(test-case "text too wide is cut between whole characters, at the end as it is read, and what is left fits"
  (define (fits? s w) (let-values ([(tw th) (text-size s font)]) (<= tw w)))
  (check-equal? (fit-text "short" 500 font) "short")
  (check-equal? (fit-text "anything" 0 font) "")
  (define long "The quick brown fox jumps over the lazy dog")
  (define cut (fit-text long 120 font))
  (check-true (string-suffix? cut "…"))
  (check-true (string-prefix? long (substring cut 0 (sub1 (string-length cut)))))
  (check-true (fits? cut 120))
  (check-false (fits? (string-append (substring long 0 (string-length cut)) "…") 120) "one more character would not fit")
  ;; an emoji of several code points goes whole or stays whole
  (define row (string-append "ab" family family family))
  (for ([w (in-range 20 (inexact->exact (ceiling (width row))) 7)])
    (define c (fit-text row w font))
    (define kept (substring c 0 (max 0 (sub1 (string-length c)))))
    (check-not-false (member kept (list "" "a" "ab" (string-append "ab" family) (string-append "ab" family family)))
                     (format "cut at ~a" w))
    (check-true (or (string=? c "…") (fits? c w))))
  ;; a letter keeps its accent
  (define accents (string-append* (for/list ([i 12]) "e\u0301")))
  (define ac (fit-text accents 40 font))
  (check-true (even? (sub1 (string-length ac))))
  ;; right-to-left text loses its end, the letters read last
  (define arabic (string-join (for/list ([i 8]) salaam) " "))
  (define rc (fit-text arabic 90 font))
  (check-true (string-prefix? arabic (substring rc 0 (sub1 (string-length rc)))))
  (check-true (fits? rc 90)))

(test-case "labels in one font share a line: a taller script changes no row's height"
  (define-values (w1 h1) (text-size "Save" font))
  (define-values (w2 h2) (text-size salaam font))
  (define-values (w3 h3) (text-size family font))
  (check-equal? h1 h2)
  (check-equal? h1 h3))

(test-case "a label is laid out once: measuring it again, drawing it, or a font that is alike makes no new layout"
  (define s "a label no other test draws 1")
  (define before (label-layouts-made))
  (text-size s font)
  (check-equal? (- (label-layouts-made) before) 1)
  (text-size s font)
  (fit-text s 1000 font)
  (draw-label! (image-gfx (make-image 10 10)) s 0 0 font (ink 'text))
  (define alike (make-font #:size (send font get-size #t) #:size-in-pixels? #t #:face (send font get-face) #:family (send font get-family)
                           #:weight (send font get-weight) #:style (send font get-style)))
  (text-size s alike)
  (check-equal? (- (label-layouts-made) before) 1 "with the text colour of the theme it is the layout it was measured with")
  (draw-label! (image-gfx (make-image 10 10)) s 0 0 font "red")
  (check-equal? (- (label-layouts-made) before) 2 "another colour is another layout, and no new measurement"))
