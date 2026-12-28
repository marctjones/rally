#lang racket/base
;; One text path (rally #164): labels, list rows, menus and menu titles are text layouts, as a text field's
;; text is, so Arabic is joined and an emoji is one character in every control. What a control draws is read
;; from its display list; pixels are read once, to show that what is drawn is as wide as the layout says.
(require rackunit "pixels.rkt" racket/class racket/list racket/match racket/string
         (rename-in "../rally/private/drawing/font.rkt" [font new-font]) "../rally/private/base/geom.rkt" "../rally/private/drawing/gfx.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/drawing/look.rkt" "../rally/private/paint-kit/base.rkt" "../rally/private/drawing/text-layout.rkt"
         "../rally/private/runtime/display-list.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/menu-bar.rkt" "../rally/private/drawing/theme.rkt"
         "../rally/private/controls/simple.rkt" "../rally/private/controls/menu.rkt" "../rally/private/elements/list-view.rkt" "../rally/private/elements/menu-strip.rkt"
         "../rally/private/elements/text-field.rkt" "../rally/private/theme/default.rkt" (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless)
         "../rally/private/elements/grid-view.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/elements/dock.rkt" "../rally/private/mechanisms/dock-layout.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/tooltip.rkt"
         (submod "../rally/private/drawing/gfx.rkt" recording))

(define salaam "\u0633\u0644\u0627\u0645")       ; four Arabic letters, joined; lam and alef are one shape
(define family "\U0001F468\u200D\U0001F469\u200D\U0001F467")   ; one emoji of five code points
(define font (theme-font light-theme))
(define (lay s) (lay-out-text (list (styled-run s font "black"))))
(define (width s) (text-layout-width (lay s)))

;; The text layouts in a display list, however deep: each as (list text x y).
(define (texts-drawn ops)
  (append*
   (for/list ([op (in-list ops)])
     (case (car op)
       [(text) (match-define (list _ (list runs _ ...) _ x y _) op)
               (list (list (string-append* (map car runs)) x y))]
       [(clip translate) (texts-drawn (last op))]
       [else '()]))))
(define (drawn-strings el) (map car (texts-drawn (element-display-list el))))

(test-case "columns too wide for a list leave its names room, and run past its end (#632)"
  (define (shown width)
    (define l (list-view #:source (list-source '("Papers" "Pictures") #:cells (lambda (_) '("14 KB" "Today"))) #:grow 1
                         #:columns '(("Name" #f) ("Size" 80 end) ("Changed" 140 end))))
    (make-headless (column #:padding 0 l) #:width width #:height 100 #:theme light-theme)
    (define drawn (drawn-strings l))
    (for/list ([s '("Name" "Papers" "Pictures")]) (and (member s drawn) #t)))
  (check-equal? (shown 400) '(#t #t #t))
  (check-equal? (shown 240) '(#t #t #t))
  (check-equal? (shown 200) '(#t #t #t))
  (define folders (list-view #:source (tree-source '("Papers") (lambda (_) '()) #:leaf? (lambda (_) #f) #:icon (lambda (_) 'folder) #:cells (lambda (_) '("14 KB" "Today")))
                             #:grow 1 #:columns '(("Name" #f) ("Size" 80 end) ("Changed" 140 end))))
  (make-headless (column #:padding 0 folders) #:width 240 #:height 100 #:theme light-theme)
  (check-not-false (member "Papers" (drawn-strings folders)) "in a tree, beside the arrow and the icon"))

;; The columns of img that hold ink, first and last.
(define (ink-columns img)
  (define w (image-width img)) (define h (image-height img))
  (define bs (make-bytes (* 4 w h)))
  (get-argb-pixels img 0 0 w h bs)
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
  (root-open-overlay! (headless-root hl) m #:anchor (rect 10 10 0 0) #:placement 'pointer)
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
  (define l (lay-out-text (list (styled-run "File" (look-ref (element-look s) 'font) "black"))))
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
  (define-values (exact th) (text-size "Open Recent" font))
  (check-equal? (fit-text "Open Recent" (- exact 0.4) font) "Open Recent" "whole when it is over by less than a pixel")
  (check-true (string-suffix? (fit-text "Open Recent" (- exact 1.5) font) "…"))
  ;; an emoji of several code points goes whole or stays whole
  (define row (string-append "ab" family family family))
  (for ([w (in-range 20 (inexact->exact (ceiling (width row))) 7)])
    (define c (fit-text row w font))
    (define kept (substring c 0 (max 0 (sub1 (string-length c)))))
    (unless (string=? c row)     ; whole, when it is over by less than a pixel
      (check-not-false (member kept (list "" "a" "ab" (string-append "ab" family) (string-append "ab" family family)))
                       (format "cut at ~a" w))
      (check-true (or (string=? c "…") (fits? c w)))))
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
  (define alike (new-font #:family (font-families font) #:size (font-size font) #:weight (font-weight font)))
  (text-size s alike)
  (check-equal? (- (label-layouts-made) before) 1 "it is drawn with the layout it was measured with")
  (draw-label! (image-gfx (make-image 10 10)) s 0 0 font "red")
  (check-equal? (- (label-layouts-made) before) 1 "and so in any colour"))

(test-case "no label is shortened at the size it asked for, at scales 1, 1.5 and 2"
  (define labels '("Save" "Open Recent" "A label with several words" "\u0633\u0644\u0627\u0645 \u0639\u0644\u064A\u0643\u0645" "Wj.fi 12:30"))
  (define (whole? el) (for/and ([s (in-list (drawn-strings el))]) (not (string-suffix? s "…"))))
  (for ([scale (in-list '(1 1.5 2))])
    (define buttons (map button labels))
    (define texts (map text labels))
    (define boxes (map checkbox labels))
    (define rows (list-view #:source (list-source labels #:label values) #:role 'list-box))
    (define tabs (list-view #:source (list-source labels #:label values) #:role 'tab-list))
    (define cells (grid-view #:source (grid-source #:rows (lambda () 2) #:columns (lambda () 3)
                                                   #:cell (lambda (r c) (if (zero? r) "Head" "ab"))
                                                   #:cell-kind (lambda (r c) (if (zero? r) 'header 'plain)))
                             #:frozen-rows 1))
    (define d (dock #:layout (signal (dock-layout (dock-tabs '(first second))))
                    #:tab (lambda (id) (dock-tab (if (eq? id 'first) "A pane's title" "Another")))
                    #:pane (lambda (id) (column (text "body")))))
    (define m (menu (for/list ([s (in-list labels)]) (menu-item s void))))
    (define tip (make-tooltip "A tip of a few words" light-theme))
    (define hl (make-headless (column (apply row buttons) (apply column texts) (apply column boxes) rows tabs cells d)
                              #:width 1200 #:height 900 #:scale scale #:theme light-theme))
    (root-open-overlay! (headless-root hl) m #:anchor (rect 10 10 0 0) #:placement 'pointer)
    (root-open-overlay! (headless-root hl) tip #:anchor (rect 400 10 0 0) #:placement 'pointer)
    (headless-frame! hl)
    (for ([el (in-list (append (list rows tabs cells m tip) texts
                               (for*/list ([c (in-list (append buttons boxes))] [k (in-list (element-descendants c))]) k)
                               (element-descendants d)))])
      (check-true (whole? el) (format "~a at scale ~a: ~s" (element-type-name (element-type el)) scale (drawn-strings el))))
    (check-equal? (drawn-strings rows) labels)
    (check-equal? (drawn-strings tabs) labels)
    (check-equal? (drawn-strings m) labels)
    (check-equal? (drawn-strings tip) '("A tip of a few words"))
    (check-not-false (member "A pane's title" (append-map drawn-strings (element-descendants d))))
    (check-not-false (member "Head" (drawn-strings cells)))))

(test-case "a line break in a label is drawn as a space"
  (define t (text "one\ntwo"))
  (define hl (make-headless (column t) #:width 200 #:height 100 #:theme light-theme))
  (headless-frame! hl)
  (check-equal? (drawn-strings t) '("one two"))
  (define-values (w h) (text-size "one\ntwo" font))
  (check-= w (width "one two") 0))

(test-case "one line of a wrapped layout is an operation of its own, and a replay draws its pixels"
  (define l (lay-out-text (list (styled-run "one two three four five six seven" font "black")) #:width 80))
  (check-true (> (length (text-layout-lines l)) 2))
  (define (shot paint!)
    (define img (make-image 100 30 #:opaque? #t))
    (define g (image-gfx img))
    (fill-rect! g "white" 0 0 100 30)
    (paint! g)
    (define bs (make-bytes (* 4 100 30)))
    (get-argb-pixels img 0 0 100 30 bs)
    bs)
  (define direct (shot (lambda (g) (draw-text-layout-line! g l 1 4 5))))
  (define r (recording-gfx (measure-gfx)))
  (draw-text-layout-line! r l 1 4 5)
  (define ops (recorded r))
  (check-equal? (length ops) 1)
  (check-equal? (vector-ref (car ops) 0) 'text)
  (check-equal? (vector-ref (car ops) 2) 1)
  (check-true (for/or ([b (in-bytes direct)]) (< b 100)) "the line was drawn")
  (check-equal? (shot (lambda (g) (draw-list! g ops 0 0))) direct)
  (check-not-equal? (shot (lambda (g) (draw-text-layout-line! g l 0 4 5))) direct "another line is other pixels"))

(test-case "a text wider than its string starts at the start edge: the right, where the direction is right to left (#200)"
  (define (heading-x direction)
    (define heading (text "Heading"))
    (define hl (make-headless (column #:direction direction #:width 300 heading (button "A button below")) #:width 320 #:height 120
                              #:theme light-theme))
    (headless-frame! hl)
    (check-true (> (rect-w (element-bounds heading)) 200) "the column stretched it")
    (define-values (tw th) (text-size "Heading" (look-ref (element-look heading) 'font)))
    (values (cadr (car (texts-drawn (element-display-list heading)))) (- (rect-w (element-bounds heading)) tw)))
  (define-values (ltr room) (heading-x 'ltr))
  (define-values (rtl room2) (heading-x 'rtl))
  (check-true (< ltr 2))
  (check-= rtl room2 1.5 "its end is the box's right edge"))
