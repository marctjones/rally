#lang racket/base
;; Text layout (text-layout.rkt, pango-text.rkt) and what the text field makes of it: the caret, a click and a
;; selection in right-to-left text, joined letters, emoji and accents (#149). The expected places are orders and
;; joins, never pixel numbers, which follow the machine's fonts.
(require rackunit racket/class racket/draw racket/list racket/promise racket/string "../color.rkt" "../geom.rkt" "../gfx.rkt" "../text-layout.rkt" "../pango-text.rkt"
         "../text-lib.rkt" "../field-model.rkt" "../elements/text-field.rkt" "../private/element.rkt" "../root.rkt" "../input.rkt"
         "../host/headless.rkt" "../theme/default.rkt" "../fonts.rkt" "../layout.rkt" (only-in "../elements/text.rkt" text))

(define font (make-font #:size 16 #:family 'swiss #:size-in-pixels? #t))
(define (lay s #:width [w #f] #:direction [d 'auto]) (lay-out-text pango-shaper (list (styled-run s font "black")) #:width w #:direction d))
(define (caret-x l p [side 'after]) (rect-x (text-layout-caret l p side)))
;; the positions a caret passes, stepping one way from p until it stays
(define (walk l p side dir)
  (let loop ([p p] [side side] [n 0])
    (define-values (q s) (text-layout-move l p side dir))
    (cond [(or (> n 100) (and (= p q) (eq? side s))) '()] [else (cons q (loop q s (add1 n)))])))

(define mixed "abc \u05E9\u05DC\u05D5\u05DD def")          ; abc, four Hebrew letters, def
(define salaam "\u0633\u0644\u0627\u0645")                  ; four Arabic letters, joined; lam and alef are one shape
(define family "a\U0001F468\u200D\U0001F469\u200D\U0001F467\u200D\U0001F466b")
(define accent "e\u0301x")

(test-case "graphemes: the boundaries of a string"
  (define (stops s) (let loop ([p 0]) (if (= p (string-length s)) (list p) (cons p (loop (grapheme-next s p))))))
  (check-equal? (stops family) '(0 1 8 9))
  (check-equal? (stops accent) '(0 2 3))
  (check-equal? (stops "a\r\nb") '(0 1 3 4))
  (for ([s (list family accent mixed "a\r\nb" "\U0001F1EB\U0001F1F7\U0001F1E9\U0001F1EA" "日本語 text" "")])
    (define all (stops s))
    (for ([p (in-range (add1 (string-length s)))])
      (check-equal? (grapheme-floor s p) (last (filter (lambda (q) (<= q p)) all)) (format "~s ~a" s p))
      (check-equal? (grapheme-previous s p) (if (= p 0) 0 (last (filter (lambda (q) (< q p)) all))) (format "~s ~a" s p)))))

(test-case "a mixed Hebrew and English line: the caret goes the way the arrow points"
  (define l (lay mixed))
  (check-false (text-layout-rtl? l))
  (for ([dir '(right left)] [start '(0 12)] [side '(after before)])
    (define path (walk l start side dir))
    (check-equal? (length path) 12 (format "every character is passed once, going ~a" dir))
    (define xs
      (let loop ([p start] [s side] [n 12])
        (define x (caret-x l p s))
        (if (= n 0) (list x) (let-values ([(q t) (text-layout-move l p s dir)]) (cons x (loop q t (sub1 n)))))))
    (check-true (apply (if (eq? dir 'right) < >) xs) (format "each step goes ~a: ~a" dir xs)))
  ;; inside the Hebrew word a later position is further left
  (check-true (> (caret-x l 5) (caret-x l 6) (caret-x l 7)))
  ;; where the directions meet one position has two places
  (check-true (< (caret-x l 4 'before) (caret-x l 4 'after)))
  ;; a selection of c, the space and the first Hebrew letter is two pieces
  (check-equal? (length (text-layout-selection l 2 5)) 2)
  (check-equal? (length (text-layout-selection l 0 12)) 1)
  (check-equal? (text-layout-selection l 3 3) '()))

(test-case "a click lands beside the character it hit"
  (for ([s (list mixed salaam family accent)])
    (define l (lay s))
    (for ([c (in-vector (layout-line-clusters (car (text-layout-lines l))))] #:when (> (cluster-w c) 2))
      (define-values (left lside) (text-layout-hit l (+ (cluster-x c) 0.5) 1))
      (define-values (right rside) (text-layout-hit l (+ (cluster-x c) (cluster-w c) -0.5) 1))
      (check-equal? (list left right) (if (cluster-rtl? c) (list (cluster-to c) (cluster-from c)) (list (cluster-from c) (cluster-to c))))
      (check-= (caret-x l left lside) (cluster-x c) 0.01)
      (check-= (caret-x l right rside) (+ (cluster-x c) (cluster-w c)) 0.01))
    (define-values (end _s) (text-layout-hit l 10000 1))
    (check-equal? end (if (text-layout-rtl? l) 0 (string-length s)))))

(test-case "an Arabic word: right to left, one stop for each letter, joined"
  (define l (lay salaam))
  (check-true (text-layout-rtl? l))
  (check-equal? (walk l 0 'after 'left) '(1 2 3 4))
  (define xs (for/list ([p 5]) (caret-x l p (if (= p 4) 'before 'after))))
  (check-true (apply > xs) (format "no two stops in one place: ~a" xs))
  ;; a selection's colour does not break the join: the word is as wide in two colours as in one
  (define two (lay-out-text pango-shaper (list (styled-run (substring salaam 0 2) font "black") (styled-run (substring salaam 2) font "red"))))
  (check-= (text-layout-width two) (text-layout-width l) 0.01))

(test-case "a family emoji and an accented letter are one step each"
  (check-equal? (walk (lay family) 0 'after 'right) '(1 8 9))
  (check-equal? (walk (lay family) 9 'before 'left) '(8 1 0))
  (check-equal? (walk (lay accent) 0 'after 'right) '(2 3))
  (check-equal? (caret-x (lay family) 4) (caret-x (lay family) 1) "a position inside is drawn at its start"))

(test-case "wrapped lines: every line is reached, and the text is all there"
  (define s "The quick brown \u05E9\u05DC\u05D5\u05DD \u05E2\u05D5\u05DC\u05DD fox jumps over")
  (define l (lay s #:width 90))
  (define lines (text-layout-lines l))
  (check-true (> (length lines) 2))
  (check-equal? (layout-line-from (first lines)) 0)
  (check-equal? (layout-line-to (last lines)) (string-length s))
  (check-true (apply < (map layout-line-top lines)))
  ;; each step passes one character, and none twice, whichever line it is on
  (for ([dir '(right left)] [start (list 0 (string-length s))] [side '(after before)])
    (check-equal? (length (walk l start side dir)) (string-length s) (format "going ~a" dir))))

;; the same for text of both directions wrapped anywhere, in paragraphs of either direction
(test-case "in any wrapped text the arrows pass every character once, and come back"
  (define words '("abc" "\u05E9\u05DC\u05D5\u05DD" "de" "\u05E2\u05DD" "12" "\u0633\u0644\u0627\u0645" "fox"))
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng])
    (random-seed 149)
    (for* ([_ 40] [d '(ltr rtl)])
      (define s (string-join (for/list ([_ (+ 2 (random 7))]) (list-ref words (random (length words)))) " "))
      (define l (lay s #:width (+ 50 (random 100)) #:direction d))
      (define end (string-length s))
      (define on (if (eq? d 'ltr) 'right 'left))
      (define back (if (eq? d 'ltr) 'left 'right))
      (define (edge dir) (let loop ([p 0] [side 'after] [n 0])   ; the paragraph's first or last place as drawn
                           (define-values (q t) (text-layout-move l p side dir))
                           (if (or (> n 200) (and (= p q) (eq? t side))) (list p side) (loop q t (add1 n)))))
      (define first-place (edge back)) (define last-place (edge on))
      (check-equal? (length (walk l (car first-place) (cadr first-place) on)) end (format "~s on, ~a" s d))
      (check-equal? (length (walk l (car last-place) (cadr last-place) back)) end (format "~s back, ~a" s d)))))

(test-case "an empty paragraph has a line, a height and a caret"
  (define l (lay ""))
  (check-equal? (length (text-layout-lines l)) 1)
  (check-true (> (text-layout-height l) 5))
  (check-true (> (rect-h (text-layout-caret l 0)) 5))
  (check-equal? (walk l 0 'after 'right) '()))

(test-case "a line break is refused, and characters Pango stops at are not"
  (check-exn exn:fail:contract? (lambda () (lay "a\nb")))
  (check-equal? (vector-length (layout-line-clusters (car (text-layout-lines (lay "a\u0000b"))))) 3))

;; the ink in an image's part: how many pixels are not white
(define (ink img x y w h)
  (define s (inexact->exact (send img get-backing-scale)))
  (define bs (make-bytes (* 4 w s h s)))
  (send img get-argb-pixels (* s x) (* s y) (* w s) (* h s) bs #:unscaled? #t)
  (for/sum ([i (in-range 0 (bytes-length bs) 4)]) (if (< (bytes-ref bs (add1 i)) 200) 1 0)))
(define (canvas scale) (define img (make-image 200 60 #:scale scale #:opaque? #t)) (fill-rect! (image-gfx img) "white" 0 0 200 60) img)

(test-case "drawing keeps to the origin and to nested clips, at both scales"
  (for ([scale '(1.0 2.0)])
    (define img (canvas scale)) (define g (image-gfx img))
    (call-with-translation g 50 10
      (lambda ()
        (call-with-clip g 0 0 40 40
          (lambda ()
            (call-with-translation g 10 0
              (lambda () (call-with-clip g 0 0 500 500 (lambda () (draw-text-layout! g (lay "MMMMMMMMMMMMMMMM") 0 0)))))))))
    (check-true (> (ink img 60 10 30 30) 20) "inside")
    (check-equal? (ink img 0 0 60 60) 0 "left of the origin")
    (check-equal? (ink img 90 0 110 60) 0 "right of the outer clip")))

;; ---- the text field ---------------------------------------------------------------------------------

(define (field text) (define f (text-field text #:width 200)) (define hl (make-headless f #:width 200 #:height 30 #:theme light-theme)) (root-focus! (headless-root hl) f) (headless-frame! hl) (values f hl))
(define (caret-of hl) (rect-x (root-caret-rect (headless-root hl))))

(test-case "Backspace and Delete take a whole character"
  (define st (make-field-state family))
  (check-equal? (field-text (field-delete (field-move st 'left) 'back)) "ab")
  (check-equal? (field-text (field-delete (field-move (field-move st 'start) 'right) 'forward)) "ab")
  (check-equal? (field-text (field-delete (field-move (make-field-state accent) 'left) 'back)) "x")
  (check-equal? (field-caret (field-place (make-field-state family) 4)) 1 "never inside one")
  (check-equal? (field-word-right "cafe\u0301 au" 0) 5 "an accent belongs to its word"))

(test-case "the field's arrows follow what is drawn, or the reading order"
  (parameterize ([current-caret-order 'visual])
    (define-values (f hl) (field mixed))
    (headless-key! hl 'home)
    (define xs (cons (caret-of hl) (for/list ([_ 12]) (headless-key! hl 'right) (caret-of hl))))
    (check-true (apply < xs) (format "~a" xs)))
  (parameterize ([current-caret-order 'logical])
    (define-values (f hl) (field salaam))
    (headless-key! hl 'home)
    (define x0 (caret-of hl))
    (headless-key! hl 'left)
    (check-true (< (caret-of hl) x0) "in right-to-left text Left goes on")
    (headless-key! hl 'right)
    (check-equal? (caret-of hl) x0)))

(test-case "right-to-left text starts at the field's right, and a click finds its character"
  (define-values (f hl) (field salaam))
  (headless-key! hl 'home)
  (check-true (> (caret-of hl) 150))
  (headless-key! hl 'end)
  (define end-x (caret-of hl))
  (headless-key! hl 'home)
  (headless-click! hl (+ end-x 1) 15)
  (check-equal? (caret-of hl) end-x))

(test-case "a long line scrolls so the caret shows, in both directions"
  (for ([s (list (make-string 300 #\m) (string-append* (make-list 80 (string-append salaam " "))))])
    (define-values (f hl) (field s))
    (for ([k '(end home end)])
      (headless-key! hl k)
      (check-true (<= 0 (caret-of hl) 200) (format "~a: ~a" k (caret-of hl))))))

(test-case "a layout made for one direction is drawn as measured after one of the other direction is made"
  (define (picture l)
    (define bm (make-bitmap 120 24))
    (draw-text-layout! (image-gfx bm) l 0 0)
    (define px (make-bytes (* 4 120 24))) (send bm get-argb-pixels 0 0 120 24 px) px)
  (define s "\u05E9\u05DC\u05D5\u05DD ab")
  (define rtl (lay s #:direction 'rtl))
  (define before (picture rtl))
  (define ltr (lay s #:direction 'ltr))
  (check-equal? (picture rtl) before)
  (check-not-equal? (picture ltr) before))

(test-case "a joiner drawn away from its letter leaves the letter where it is"
  ;; before a tab, the joiner takes the paragraph's direction
  (define l (lay "\u05E9 ab\u65E5\u200D\tb"))
  (define (x p) (rect-x (text-layout-caret l p)))
  (check-true (< (x 2) (x 3) (x 4)))
  (for ([p '(2 3 4)]) (define-values (q side) (text-layout-hit l (+ (x p) 1) 1)) (check-equal? q p)))

(test-case "steps go on as drawn to the first good place, and end"
  (define l (lay "one two"))
  (define-values (p side) (text-layout-step l 1 'after 'right (lambda (q side) (= q 5))))
  (check-equal? p 5)
  (define-values (q _s) (text-layout-step l 1 'after 'right (lambda (q side) #f)))
  (check-equal? q 1))

(test-case "a line's width is that of its characters, and reading them is not needed to measure or draw"
  (for* ([s (list "" "plain" "ffi office" "say \u05E9\u05DC\u05D5\u05DD now" "\u0633\u0644\u0627\u0645 abc" "\u2764\uFE0F e\u0301 a\tb" "one two  three   four five ")]
         [wrap '(#f 60 25)] [direction '(auto ltr rtl)])
    (define l (lay-out-text (current-text-shaper) (list (styled-run s font "black")) #:width wrap #:direction direction))
    (for ([ln (in-list (text-layout-lines l))])
      (define cs (layout-line-clusters ln))
      (define right (for/fold ([m (layout-line-x ln)]) ([c (in-vector cs)]) (max m (+ (cluster-x c) (cluster-w c)))))
      (check-= (+ (layout-line-x ln) (layout-line-width ln)) right 0.01 (format "~s ~a ~a" s wrap direction))))
  (define lazy (text-shaper 'lazy
                            (lambda (runs width direction indent one-ink?)
                              (values #f (list (make-layout-line 0 2 0 0 20 10 8 (delay (error "read")))) 'handle))
                            (lambda (g handle line x y ink) (void))))
  (define l (lay-out-text lazy (list (styled-run "ab" font "black"))))
  (check-equal? (text-layout-width l) 20)
  (draw-text-layout! (image-gfx (make-image 10 10)) l 0 0)
  (check-exn #rx"read" (lambda () (text-layout-hit l 1 1))))

(test-case "a layout in another ink draws as one laid out in it: letters, underline, colour emoji, a translucent ink"
  (define (shot l)
    (define im (make-image 160 30 #:opaque? #t))
    (define g (image-gfx im))
    (fill-rect! g "#406080" 0 0 160 30)
    (draw-text-layout! g l 3 4)
    (define bs (make-bytes (* 4 160 30)))
    (send im get-argb-pixels 0 0 160 30 bs)
    bs)
  (define underlined (make-font #:size 14 #:underlined? #t))
  (for* ([f (list font underlined)] [ink (list "#C02040" "#80204060" "white")])
    (define (lay ink) (lay-out-text (current-text-shaper) (list (styled-run "Ag \u2764\uFE0F \u05E9\u05DC" f ink))))
    (check-equal? (shot (text-layout-in-ink (lay "black") ink)) (shot (lay ink)))
    (check-not-equal? (shot (lay "black")) (shot (lay ink)))
    ;; two runs that share the ink but for a hair carry it as attributes (each has an underline of its own, which
    ;; meet on a blended pixel, so not compared)
    (define c (parse-color ink))
    (define near (make-color (send c red) (send c green) (if (= 0 (send c blue)) 1 (sub1 (send c blue))) (send c alpha)))
    (define two (lay-out-text (current-text-shaper) (list (styled-run "Ag \u2764\uFE0F \u05E9" f ink) (styled-run "\u05DC" f near))))
    (unless (eq? f underlined) (check-true (<= (for/fold ([m 0]) ([a (in-bytes (shot two))] [b (in-bytes (shot (lay ink)))]) (max m (abs (- a b)))) 2) (format "~a" ink)))))

(test-case "a box in a line takes its width and height, is one step of the caret, and draws nothing"
  (define (run s) (styled-run s font "black"))
  (define box (make-box-run font "black" 40 30 10))
  (define plain (lay-out-text pango-shaper (list (run "ab"))))
  (define l (lay-out-text pango-shaper (list (run "a") box (run "b"))))
  (check-equal? (text-layout-text l) "a\uFFFCb")
  (check-= (text-layout-width l) (+ 40 (text-layout-width (lay "a")) (text-layout-width (lay "b"))) 0.1)
  (check-true (>= (text-layout-height l) 40))
  (check-= (- (caret-x l 2 'before) (caret-x l 1)) 40 0.1)
  (check-equal? (walk l 0 'after 'right) '(1 2 3))
  (define ln (car (text-layout-lines l)))
  (check-= (- (layout-line-baseline ln) (layout-line-top ln)) 30 1)
  (define wrapped (lay-out-text pango-shaper (list (run "a ") box box box) #:width 90))
  (check-equal? (map layout-line-from (text-layout-lines wrapped)) '(0 3))
  (define (dark l) (define im (make-image 120 60 #:opaque? #t)) (define g (image-gfx im)) (fill-rect! g "white" 0 0 120 60) (draw-text-layout! g l 0 0)
    (define bs (make-bytes (* 4 120 60))) (send im get-argb-pixels 0 0 120 60 bs) (for/sum ([b (in-bytes bs)]) (- 255 b)))
  (check-equal? (dark (lay-out-text pango-shaper (list box))) (dark (lay "")))
  (check-not-equal? (text-layout-width l) (text-layout-width plain))
  (check-equal? (text-layout-width (text-layout-in-ink l "red")) (text-layout-width l)))

;; On a surface that is not an image, a printer's or a PDF's, a layout is drawn in outlines (#165). record-dc% is such a
;; surface, and what it recorded can be drawn on an image and compared with the layout drawn there itself.
(define arabic-and-emoji (string-append salaam " Ag \u2764\uFE0F \u05E9\u05DC"))
(define (on-white draw)
  (define im (make-image 200 60 #:scale 2 #:opaque? #t))
  (define g (image-gfx im))
  (fill-rect! g "white" 0 0 200 60)
  (draw g)
  (define bs (make-bytes (* 4 400 120)))
  (send im get-argb-pixels 0 0 400 120 bs #:unscaled? #t)
  bs)
(define (in-outlines draw)
  (define dc (new record-dc% [width 200] [height 60]))
  (draw (->gfx dc))
  (define replay (send dc get-recorded-procedure))
  (define im (make-image 200 60 #:scale 2 #:opaque? #t))
  (define to (new bitmap-dc% [bitmap im]))
  (send to set-background "white") (send to clear)
  (replay to)
  (define bs (make-bytes (* 4 400 120)))
  (send im get-argb-pixels 0 0 400 120 bs #:unscaled? #t)
  bs)
;; The ink in each block of 4 x 4 units, for each colour part. A system draws a letter's edges heavier or lighter than a
;; fill of its outline, so pixels differ where what is drawn, and where, does not.
(define (blocks bs)
  (for*/list ([top (in-range 0 120 8)] [left (in-range 0 400 8)] [part (in-range 1 4)])
    (for*/sum ([y (in-range top (+ top 8))] [x (in-range left (+ left 8))]) (- 255 (bytes-ref bs (+ part (* 4 (+ x (* 400 y)))))))))
;; how much of a's ink b has elsewhere, in another amount or in another colour, as a part of a's
(define (difference a b)
  (define as (blocks a))
  (/ (for/sum ([x (in-list as)] [y (in-list (blocks b))]) (abs (- x y))) 1.0 (max 1 (apply + as))))
(define alike 0.2)

(test-case "a layout drawn in outlines looks as it does on an image: Arabic, an emoji, colours, an underline, lines"
  (define underlined (make-font #:size 16 #:underlined? #t #:size-in-pixels? #t))
  (define several (list (styled-run "ab" font "#C02040") (make-box-run font "black" 10 8 2) (styled-run salaam underlined "#2040C0") (styled-run "cd \u2764\uFE0F" font "#80204060")))
  (for ([l (list (lay "Ag") (lay salaam) (lay "\u2764\uFE0F") (lay arabic-and-emoji) (lay-out-text pango-shaper several)
                 (lay "one two three four five six" #:width 60) (lay (string-append salaam " " salaam) #:width 60 #:direction 'rtl))]
        [i (in-naturals)])
    (define (draw g) (draw-text-layout! g l 3 4))
    (define direct (on-white draw)) (define outlined (in-outlines draw))
    (check-true (< (difference direct outlined) alike) (format "layout ~a: ~a" i (difference direct outlined)))
    (check-true (> (difference direct (in-outlines (lambda (g) (draw-text-layout! g l 6 4)))) alike) "3 units aside is told")))
(test-case "one line drawn in outlines is that line, where it is on an image"
  (define l (lay (string-append "one two " salaam " four") #:width 60))
  (for ([i (in-range (length (text-layout-lines l)))])
    (define (draw g) (draw-text-layout-line! g l i 5 7))
    (define direct (on-white draw))
    (check-true (< (difference direct (in-outlines draw)) alike) (format "line ~a: ~a" i (difference direct (in-outlines draw))))))
(test-case "an emoji in outlines keeps its colours, and a letter is not taken for a picture"
  (define (red? bs) (for/or ([p (in-range 0 (bytes-length bs) 4)])
                      (> (bytes-ref bs (+ p 1)) (+ 60 (bytes-ref bs (+ p 2))))))
  (check-true (red? (in-outlines (lambda (g) (draw-text-layout! g (lay "\u2764\uFE0F") 3 4)))))
  (check-false (red? (in-outlines (lambda (g) (draw-text-layout! g (lay salaam) 3 4))))))
(test-case "a layout with Arabic and an emoji draws into a PDF"
  (define (pdf . layouts)
    (define out (open-output-bytes))
    (define dc (new pdf-dc% [interactive #f] [use-paper-bbox #f] [width 200] [height 60] [output out]))
    (send* dc (start-doc "test") (start-page))
    (for ([l (in-list layouts)]) (draw-text-layout! (->gfx dc) l 3 4))
    (send* dc (end-page) (end-doc))
    (get-output-bytes out))
  (define written (pdf (lay arabic-and-emoji)))
  (check-true (regexp-match? #rx#"^%PDF" written))
  (check-true (> (bytes-length written) (+ 500 (bytes-length (pdf)))))
  (check-true (regexp-match? #rx#"/Subtype */Image" written) "the emoji")
  (check-false (regexp-match? #rx#"/Subtype */Image" (pdf (lay salaam))) "letters are outlines"))
(test-case "a text is as wide at 1 device pixel a unit as at 2, and its ink ends where it was measured to (#41)"
  (define inter (ensure-inter!))
  (check-true (string? inter) "the font that comes with Rally")
  (for ([theme (in-list (list (fluent-theme #:font-face inter) (fluent-theme #:font-face inter #:text-scale 3/2)))])
    ;; the measured width, and where the ink ends in units
    (define (shown scale)
      (define label (text "Quarterly figures, in thousands"))
      (define hl (make-headless (row label) #:width 500 #:height 60 #:scale scale #:theme theme))
      (define bm (headless-bitmap hl))
      (define-values (w h) (values (* scale 500) (* scale 60)))
      (define bs (make-bytes (* 4 w h)))
      (send bm get-argb-pixels 0 0 w h bs #:unscaled? #t)
      (define (ink? x) (for/or ([y (in-range h)]) (< (bytes-ref bs (+ 1 (* 4 (+ x (* y w))))) 128)))
      (values (rect-w (element-bounds label)) (/ (add1 (for/last ([x (in-range w)] #:when (ink? x)) x)) scale)))
    (define-values (w1 ink1) (shown 1))
    (define-values (w2 ink2) (shown 2))
    (check-= w1 w2 1 "the measure")
    (check-= ink1 ink2 1 "the ink")
    (check-= w2 ink2 3 "the two agree, but for the room beside the last letter")))
