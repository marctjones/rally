#lang racket/base
;; Text layout (text-layout.rkt, drawing/skia/text.rkt) and what the text field makes of it: the caret, a click and a
;; selection in right-to-left text, joined letters, emoji and accents (#149). The expected places are orders and
;; joins, never pixel numbers, which follow the machine's fonts.
(require rackunit "pixels.rkt" file/gunzip racket/list racket/promise racket/string "../rally/private/drawing/color.rkt" "../rally/private/drawing/font.rkt" "../rally/private/base/geom.rkt" "../rally/private/drawing/gfx.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) (except-in "../rally/private/drawing/text-layout.rkt" lay-out-text styled-run) (only-in (submod "../rally/private/drawing/text-layout.rkt" checked) lay-out-text)
         "../rally/private/base/text-lib.rkt" "../rally/private/mechanisms/line-editing.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/tree/element.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/input.rkt"
         "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt" "../rally/private/drawing/fonts.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/drawing/current-backend.rkt" "../rally/private/drawing/drawing-backend.rkt"
         (only-in "../rally/private/drawing/shaped-text.rkt" make-layout-line) (only-in (submod "../rally/private/drawing/shaped-text.rkt" checked) styled-run) (only-in "../rally/private/elements/text.rkt" text)
         (only-in "../rally/private/drawing/path.rkt" path))

(define plain (font #:size 16 #:family 'sans-serif))
(define (lay s #:width [w #f] #:direction [d 'auto]) (lay-out-text (list (styled-run s plain "black")) #:width w #:direction d))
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
  (for ([s (list family accent mixed "a\r\nb" "\U0001F1EB\U0001F1F7\U0001F1E9\U0001F1EA" "日本語 text" "" salaam "e\u0301e\u0301" "\u0600\u0661 \u0600a" "क्षि ab" "한ᄀ\u1161 กำ")])
    (define all (stops s))
    (for ([p (in-range (add1 (string-length s)))])
      (check-equal? (grapheme-floor s p) (last (filter (lambda (q) (<= q p)) all)) (format "~s ~a" s p))
      (check-equal? (grapheme-previous s p) (if (= p 0) 0 (last (filter (lambda (q) (< q p)) all))) (format "~s ~a" s p)))))

;; Skia ends the process for the clusters of a line of more than 32,767 glyphs of one look, however many runs that came in (#504)
(test-case "a line that is not wrapped may be of any length"
  (define (check-line runs what)
    (define l (lay-out-text runs))
    (define s (apply string-append (map styled-run-text runs)))
    (define cs (layout-line-clusters (car (text-layout-lines l))))
    (check-equal? (length (text-layout-lines l)) 1 what)
    (check-equal? (text-layout-text l) s what)
    (check-equal? (sort (for/list ([c (in-vector cs)]) (cluster-from c)) <)
                  (let loop ([p 0]) (if (= p (string-length s)) '() (cons p (loop (+ p (string-grapheme-span s p)))))) what)
    (define-values (at _side) (text-layout-hit l (+ (caret-x l 20000) 1) 1))
    (check-equal? at 20000 what)
    l)
  (define n 70000)
  (define (run s [ink "black"]) (styled-run s plain ink))
  (define letters (make-string n #\w))
  (define l (check-line (list (run letters)) "one word"))
  (check-= (text-layout-width l) (* 70 (text-layout-width (lay (make-string 1000 #\w)))) (* 0.002 (text-layout-width l)) "as wide as its letters")
  (check-line (list (run (string-append* (for/list ([_ (quotient n 5)]) "wwww ")))) "short words")
  (check-line (list (run (make-string n #\u6F22))) "Chinese")
  (check-line (list (run (string-append* (for/list ([_ (quotient n 2)]) "e\u0301")))) "letters with accents")
  (check-line (for/list ([i 10]) (run (make-string 7000 #\w) (if (even? i) "black" "red"))) "runs that differ in colour only")
  (define boxed (list (run (make-string 15000 #\w)) (make-box-run plain "black" 30 10 2) (run (make-string 20000 #\w))))
  (define boxed-width (text-layout-width (check-line boxed "a box where a piece ends")))
  (check-= boxed-width (+ 30 (* 35 (text-layout-width (lay (make-string 1000 #\w))))) (* 0.002 boxed-width))
  (check-true (> (length (text-layout-lines (lay letters #:width 300))) 100) "wrapped"))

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
  (define two (lay-out-text (list (styled-run (substring salaam 0 2) plain "black") (styled-run (substring salaam 2) plain "red"))))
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
  (check-equal? (walk l 0 'after 'right) '())
  (define wrapped (lay "" #:width 60 #:direction 'rtl))
  (check-equal? (length (text-layout-lines wrapped)) 1)
  (check-= (caret-x wrapped 0) 60 0.01 "right-to-left text starts at the right"))

(test-case "the caret goes through the spaces a text ends in, away from its letters"
  (for ([s '("ab" "\u05E9\u05DC")] [d '(ltr rtl)])
    (define l (lay (string-append s "  ") #:direction d))
    (define letters (text-layout-width (lay s #:direction d)))
    (define (from-start p) (abs (- (caret-x l p (if (= p 4) 'before 'after)) (caret-x l 0))))
    (check-= (from-start 2) letters 0.01)
    (check-true (< (from-start 1) (from-start 2) (from-start 3) (from-start 4)))
    (check-= (text-layout-width l) (from-start 4) 0.01)))

(test-case "a line break is refused, and a character of code 0 is not"
  (check-exn exn:fail:contract? (lambda () (lay "a\nb")))
  (check-equal? (vector-length (layout-line-clusters (car (text-layout-lines (lay "a\u0000b"))))) 3))

;; the ink in an image's part: how many pixels are not white
(define (ink img x y w h)
  (define s (inexact->exact (image-scale img)))
  (define bs (make-bytes (* 4 w s h s)))
  (get-argb-pixels img (* s x) (* s y) (* w s) (* h s) bs #:unscaled? #t)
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
  (check-equal? (field-caret (field-move (field-move (make-field-state "cafe\u0301 au") 'start) 'word-right)) 5 "an accent belongs to its word"))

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
    (define bm (make-image 120 24))
    (draw-text-layout! (image-gfx bm) l 0 0)
    (define px (make-bytes (* 4 120 24))) (get-argb-pixels bm 0 0 120 24 px) px)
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
    (define l (lay-out-text (list (styled-run s plain "black")) #:width wrap #:direction direction))
    (for ([ln (in-list (text-layout-lines l))])
      (define cs (layout-line-clusters ln))
      (define right (for/fold ([m (layout-line-x ln)]) ([c (in-vector cs)]) (max m (+ (cluster-x c) (cluster-w c)))))
      (check-= (+ (layout-line-x ln) (layout-line-width ln)) right 0.01 (format "~s ~a ~a" s wrap direction))))
  (define lazy
    (struct-copy drawing-backend (current-drawing-backend)
      [shape (lambda (runs width direction indent justify?)
               (values #f (list (make-layout-line 0 2 0 0 20 10 8 (lambda () (error "read")))) 'handle))]
      [hit (lambda (handle x y) (error "read"))]))
  (define l (parameterize ([current-drawing-backend lazy]) (lay-out-text (list (styled-run "ab" plain "black")))))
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
    (get-argb-pixels im 0 0 160 30 bs)
    bs)
  (for* ([underline? '(#f #t)] [ink (list "#C02040" "#80204060" "white")])
    (define (lay ink) (lay-out-text (list (styled-run "Ag \u2764\uFE0F \u05E9\u05DC" plain ink #:underline? underline?))))
    (check-equal? (shot (text-layout-in-ink (lay "black") ink)) (shot (lay ink)))
    (check-not-equal? (shot (lay "black")) (shot (lay ink)))
    ;; two runs that share the ink but for a hair carry it as attributes (each has an underline of its own, which
    ;; meet on a blended pixel, so not compared)
    (define c (parse-color ink))
    (define near (rgba (rgba-red c) (rgba-green c) (if (= 0 (rgba-blue c)) 1 (sub1 (rgba-blue c))) (rgba-alpha c)))
    (define two (lay-out-text (list (styled-run "Ag \u2764\uFE0F \u05E9" plain ink #:underline? underline?) (styled-run "\u05DC" plain near #:underline? underline?))))
    (unless underline? (check-true (<= (for/fold ([m 0]) ([a (in-bytes (shot two))] [b (in-bytes (shot (lay ink)))]) (max m (abs (- a b)))) 2) (format "~a" ink)))))

(test-case "a box in a line takes its width and height, is one step of the caret, and draws nothing"
  (define (run s) (styled-run s plain "black"))
  (define box (make-box-run plain "black" 40 30 10))
  (define unboxed (lay-out-text (list (run "ab"))))
  (define l (lay-out-text (list (run "a") box (run "b"))))
  (check-equal? (text-layout-text l) "a\uFFFCb")
  (check-= (text-layout-width l) (+ 40 (text-layout-width (lay "a")) (text-layout-width (lay "b"))) 0.1)
  (check-true (>= (text-layout-height l) 40))
  (check-= (- (caret-x l 2 'before) (caret-x l 1)) 40 0.1)
  (check-equal? (walk l 0 'after 'right) '(1 2 3))
  (define ln (car (text-layout-lines l)))
  (check-= (- (layout-line-baseline ln) (layout-line-top ln)) 30 1)
  (define wrapped (lay-out-text (list (run "a ") box box box) #:width 90))
  (check-equal? (map layout-line-from (text-layout-lines wrapped)) '(0 3))
  (define (dark l) (define im (make-image 120 60 #:opaque? #t)) (define g (image-gfx im)) (fill-rect! g "white" 0 0 120 60) (draw-text-layout! g l 0 0)
    (define bs (make-bytes (* 4 120 60))) (get-argb-pixels im 0 0 120 60 bs) (for/sum ([b (in-bytes bs)]) (- 255 b)))
  (check-equal? (dark (lay-out-text (list box))) (dark (lay "")))
  (check-not-equal? (text-layout-width l) (text-layout-width unboxed))
  (check-equal? (text-layout-width (text-layout-in-ink l "red")) (text-layout-width l)))

(test-case "Left goes on through wrapped right-to-left text, also over a space that a full line ends in"
  (define s (string-join (for/list ([_ 8]) "\u05E9\u05DC\u05D5\u05DD") " "))
  (for* ([width (in-range 60 200)] [justify? '(#f #t)])
    (define l (lay-out-text (list (styled-run s plain "black")) #:width width #:justify? justify?))
    (check-equal? (walk l 0 'after 'left) (range 1 (add1 (string-length s))) (format "~a ~a" width justify?))))

(test-case "a justified paragraph fills its width, and the caret, a click and a selection are at its letters (#405)"
  (define (both s w #:indent [indent 0])
    (for/list ([justify? '(#f #t)]) (lay-out-text (list (styled-run s plain "black")) #:width w #:indent indent #:justify? justify?)))
  (define words "one two three four five six seven eight nine ten")
  (for* ([s (list words (string-join (for/list ([_ 12]) "\u05E9\u05DC\u05D5\u05DD") " ")
                  "abc \u05E9\u05DC\u05D5\u05DD \u05E2\u05D5\u05DC\u05DD def ghi jkl mno pqr office waffle" "one\u00A0two e\u0301t three four five six seven")]
         [indent '(0 20 -20)])
    (define-values (start justified) (apply values (both s 150 #:indent indent)))
    (define lines (text-layout-lines justified))
    (define (say what) (format "~a: ~s ~a" what s indent))
    (check-true (> (length lines) 1))
    (check-equal? (map layout-line-from lines) (map layout-line-from (text-layout-lines start)) (say "it wraps as it did"))
    (check-equal? (text-layout-rtl? justified) (text-layout-rtl? start))
    (for ([ln (drop-right lines 1)] [i (in-naturals)])
      (define set-in (if (= i 0) (max 0 indent) (max 0 (- indent))))
      (check-= (layout-line-width ln) (- 150 set-in) 0.1 (say "full"))
      (check-= (layout-line-x ln) (if (text-layout-rtl? justified) 0 set-in) 0.1 (say "from edge to edge"))
      ;; a selection of the line is one piece, spaces and all
      (define picked (text-layout-selection justified (layout-line-from ln) (layout-line-to ln)))
      (check-= (for/sum ([r picked]) (rect-w r)) (- 150 set-in) 0.5 (say "selected")))
    (check-= (layout-line-width (last lines)) (layout-line-width (last (text-layout-lines start))) 0.01 (say "not the last"))
    (for ([p (in-range (add1 (string-length s)))] #:when (= p (grapheme-floor s p)))
      (define r (text-layout-caret justified p))
      (define-values (q side) (text-layout-hit justified (rect-x r) (+ 1 (rect-y r))))
      (check-= (rect-x (text-layout-caret justified q side)) (rect-x r) 0.1 (say p))))
  ;; it is another text to a display list, though all else about it is the same
  (define-values (start justified) (apply values (both words 150)))
  (define (list-of l) (define g (make-gfx 200 200 1)) (draw-text-layout! g l 0 0) (recorded g))
  (check-not-equal? (list-of start) (list-of justified))
  (check-equal? (list-of justified) (list-of (second (both words 150))))
  ;; with no width there is nothing to fill
  (check-equal? (apply equal? (map list-of (both words #f))) #t))

(test-case "a layout with Arabic and an emoji is drawn into a PDF, as text"
  (define arabic-and-emoji (lay (string-append salaam " Ag \u2764\uFE0F \u05E9\u05DC")))
  (define (pdf . layouts) (write-pdf 200 60 (lambda (g) (for ([l (in-list layouts)]) (draw-text-layout! g l 3 4)))))
  (define written (pdf arabic-and-emoji))
  (check-true (regexp-match? #rx#"^%PDF" written))
  (check-true (regexp-match? #rx#"/FontFile" written) "its fonts are in it")
  (check-false (regexp-match? #rx#"/FontFile" (pdf))))
(test-case "a PDF has a page for each drawing"
  (define (draw g) (draw-text-layout! g (lay "Ag") 3 4))
  (define written (write-pdf 200 60 draw draw draw #:title "Three"))
  ;; the pages may be in compressed streams: two bytes of zlib's, and then what inflate reads
  (define streams
    (for/list ([at (in-list (regexp-match-positions* #rx#"/FlateDecode.*?stream\r?\n" written))])
      (define out (open-output-bytes))
      (inflate (open-input-bytes (subbytes written (+ 2 (cdr at)))) out)
      (get-output-bytes out)))
  (check-equal? (for/sum ([part (in-list (cons written streams))]) (length (regexp-match* #rx#"/Type */Page[^s]" part))) 3))
(test-case "a text is as wide at 1 device pixel a unit as at 2, and its ink ends where it was measured to (#41)"
  (define inter (ensure-inter!))
  (check-true (string? inter) "the font that comes with Rally")
  (for ([theme (in-list (list (rally-theme #:font-face inter) (rally-theme #:font-face inter #:text-scale 3/2)))])
    ;; the measured width, and where the ink ends in units
    (define (shown scale)
      (define label (text "Quarterly figures, in thousands"))
      (define hl (make-headless (row label) #:width 500 #:height 60 #:scale scale #:theme theme))
      (define bm (window-picture hl))
      (define-values (w h) (values (* scale 500) (* scale 60)))
      (define bs (make-bytes (* 4 w h)))
      (get-argb-pixels bm 0 0 w h bs #:unscaled? #t)
      (define (ink? x) (for/or ([y (in-range h)]) (< (bytes-ref bs (+ 1 (* 4 (+ x (* y w))))) 128)))
      (values (rect-w (element-bounds label)) (/ (add1 (for/last ([x (in-range w)] #:when (ink? x)) x)) scale)))
    (define-values (w1 ink1) (shown 1))
    (define-values (w2 ink2) (shown 2))
    (check-= w1 w2 1 "the measure")
    (check-= ink1 ink2 1 "the ink")
    (check-= w2 ink2 3 "the two agree, but for the room beside the last letter")))

(test-case "a wrapped line that begins with a tab starts at the left edge (rally #533)"
  (define words "several words that go on for more than a line of them, and then a few more")
  (define lines (text-layout-lines (lay-out-text (list (styled-run (string-append "\t" words) (font #:size 20) "#000000")) #:width 300)))
  (check-true (> (length lines) 1))
  (check-equal? (layout-line-x (car lines)) 0.0)
  (check-true (<= (layout-line-width (car lines)) 300)))

(test-case "call-with-clip turns with the drawing (rally #624)"
  (define (drawn clip)
    (define image (make-image 100 100))
    (call-with-transform (image-gfx image) 50 50 #:rotate 45
      (lambda () (clip (image-gfx image) (lambda () (fill-rect! (image-gfx image) "#000000" 0 0 100 100)))))
    (define pixels (make-bytes (* 4 100 100)))
    (get-argb-pixels image 0 0 100 100 pixels)
    (for/sum ([alpha (in-bytes pixels 0 #f 4)]) (if (> alpha 127) 1 0)))
  (define by-rectangle (drawn (lambda (g draw) (call-with-clip g 30 30 40 40 draw))))
  (define by-path (drawn (lambda (g draw) (call-with-clip-path g (path '((move 30 30) (line 70 30) (line 70 70) (line 30 70) (close))) 0 0 draw))))
  (check-= by-rectangle by-path 40))
