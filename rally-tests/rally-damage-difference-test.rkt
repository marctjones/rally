#lang racket/base
;; Damage by difference (docs/DESIGN.md §6 "Drawing", rally #183): an element that asks for it is repainted where what
;; it draws differs from what it drew last, and the window then shows what painting all of it would.
(require rackunit "pixels.rkt" racket/class racket/list racket/string
         "../rally/private/base/geom.rkt" "../rally/private/drawing/gfx.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) "../rally/private/drawing/display-difference.rkt" (only-in "../rally/private/drawing/paint.rkt" pen) "../rally/private/tree/element.rkt"
         "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/tree/text-decoration.rkt" "../rally/private/drawing/text-style.rkt" "../rally/private/elements/button.rkt" (only-in "../rally/private/elements/text.rkt" text-type)
         "../rally/private/elements/text-view.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt" "../rally/private/drawing/theme.rkt"
         "../rally/private/drawing/text-layout.rkt")

(define (bytes-of bm)
  (define w (* (image-width bm) (inexact->exact (image-scale bm))))
  (define h (* (image-height bm) (inexact->exact (image-scale bm))))
  (define bs (make-bytes (* 4 w h)))
  (get-argb-pixels bm 0 0 w h bs #:unscaled? #t)
  bs)
(define (record draw) (let ([g (recording-gfx (measure-gfx))]) (draw g) (recorded g)))
(define area (rect 0 0 60 60))
(define (area-of rs) (for/sum ([r (in-list rs)]) (* (rect-w r) (rect-h r))))

;; laid out anew each time, so lists are compared by what a text was made from
(define (draw-word! g word)
  (draw-text-layout! g (lay-out-text (list (styled-run word (theme-font light-theme) "black"))) 0 0))

(test-case "lists that draw the same differ nowhere, though they are other lists"
  (define (draw g)
    (fill-rect! g "white" 0 0 60 60)
    (call-with-clip g 0 0 20 20 (lambda () (draw-word! g "a") (fill-rect! g "red" 1 1 5 5))))
  (check-equal? (display-difference (record draw) (record draw) area) '()))

(test-case "a difference is as large as what differs, and as its clip when that cannot be told"
  (define ((rows a b) g)
    (fill-rect! g "white" 0 0 60 60)
    (call-with-clip g 0 0 60 20 (lambda () (draw-word! g a)))
    (call-with-translation g 0 20 (lambda () (call-with-clip g 0 0 60 20 (lambda () (fill-rect! g b 10 5 1 10))))))
  (check-equal? (display-difference (record (rows "a" "red")) (record (rows "b" "red")) area) (list (rect 0 0 60 20)))
  (for ([r (in-list (display-difference (record (rows "a" "red")) (record (rows "a" "blue")) area))])
    (check-equal? r (rect 9 24 3 12)))
  (define ((smoothed mode) g)
    (call-with-clip g 5 5 20 20 (lambda () (gfx-set-smoothing! g mode) (stroke-line! g "red" 1 6 6 9 9))))
  (check-equal? (display-difference (record (smoothed 'aligned)) (record (smoothed 'smoothed)) area) (list (rect 5 5 20 20))
                "smoothing holds for all that follows in its clip"))

(test-case "an operation added or taken away leaves the ones around it alone"
  (define ((fills . xs) g) (for ([x (in-list xs)]) (fill-rect! g "red" x 0 4 4)))
  (for ([pair (in-list (list (cons '(0 10 20 30) '(0 10 30)) (cons '(0 30) '(0 10 30))))])
    (define d (display-difference (record (apply fills (car pair))) (record (apply fills (cdr pair))) area))
    (check-true (and (pair? d) (andmap (lambda (r) (and (>= (rect-x r) 9) (<= (rect-right r) 25))) d)) (format "~a" d))))

;; Near rectangles are joined, but not for the price of all that lies between them.
(test-case "a thin strip and a wide row that touch stay two, and near ones are joined"
  (define strip (rect 490 0 6 40)) (define line (rect 0 36 490 20))
  (check-equal? (length (merge-damage (list strip line))) 2)
  (check-equal? (merge-damage (list (rect 0 0 100 20) (rect 0 20 100 20) (rect 5 3 1 10))) (list (rect 0 0 100 40)))
  (define many (for/list ([i 20]) (rect (* 20 i) (* 20 i) 4 4)))
  (define merged (merge-damage many))
  (check-equal? (length merged) max-damage)
  (for ([r (in-list many)])
    (check-true (for/or ([m (in-list merged)]) (equal? (rect-union m r) m)) "each is covered")))

(test-case "whatever is damaged stays covered, by a few rectangles inside what it spans"
  (for ([seed 400])
    (random-seed seed)
    (define rs (for/list ([_ (random 1 60)]) (rect (random 500) (random 400) (random 80) (random 40))))
    (define real (filter (lambda (r) (not (rect-empty? r))) rs))
    (define merged (merge-damage rs))
    (check-true (<= (length merged) max-damage))
    (for ([r (in-list real)])
      (check-true (for/or ([m (in-list merged)]) (equal? (rect-union m r) m)) (format "seed ~a: ~a" seed r)))
    (unless (null? real)
      (check-equal? (foldl rect-union (car merged) (cdr merged)) (foldl rect-union (car real) (cdr real))))))

;; Every cell of a table changed, with a gap around each: it took the cube of their number (rally #704).
(test-case "joining many rectangles that do not touch costs in step with their number"
  (define (cells rows) (for*/list ([y rows] [x 12]) (rect (* 68 x) (* 24 y) 40 20)))
  (define (cost rs)
    (merge-damage rs)
    (define before (current-memory-use 'cumulative))
    (for ([_ 20]) (merge-damage rs))
    (- (current-memory-use 'cumulative) before))
  (define few (cells 10)) (define many (cells 80))
  (check-true (< (cost many) (* 16 (cost few)))))

(define shade 20)   ; of 255
;; What the damage is for: painting the new list in the difference, over the old one's pixels, gives the new one's.
(test-case "painting the difference gives the pixels of painting it all"
  (define colors '#("red" "green" "blue" "white"))
  (define (pick n) (random n))
  (define (random-ops depth)
    (for/list ([_ (in-range (+ 1 (pick 5)))])
      (define (at) (- (pick 60) 5)) (define (extent) (+ 1 (pick 30))) (define color (vector-ref colors (pick 4)))
      (case (if (= depth 0) (pick 4) (pick 6))
        [(0) (vector 'fill-rect color (at) (at) (extent) (extent))]
        [(1) (vector 'stroke-rect color (+ 1 (pick 3)) (at) (at) (extent) (extent))]
        [(2) (vector 'stroke-line color (+ 1 (pick 3)) (at) (at) (at) (at))]
        [(3) (vector 'stroke-line color (+ 1 (pick 3)) (at) (at) (at) (at)
                     (pen (vector-ref #(butt round square) (pick 3)) 'miter 4 (and (< 0 (pick 3)) (list (pick 5) (+ 1 (pick 4)))) (pick 9)))]
        [(4) (vector 'clip (at) (at) (extent) (extent) (random-ops (sub1 depth)))]
        [else (vector 'translate (pick 9) (pick 9) (random-ops (sub1 depth)))])))
  (define (changed ops)
    (append* (for/list ([op (in-list ops)])
               (case (pick 6)
                 [(0) '()] [(1) (random-ops 0)] [(2) (cons op (random-ops 0))]
                 [else (list (case (vector-ref op 0)
                               [(clip) (vector 'clip (vector-ref op 1) (vector-ref op 2) (vector-ref op 3) (vector-ref op 4) (changed (vector-ref op 5)))]
                               [(translate) (vector 'translate (vector-ref op 1) (vector-ref op 2) (changed (vector-ref op 3)))]
                               [else op]))]))))
  (define (paint! bm ops rects)
    (define g (image-gfx bm))
    (for ([r (in-list rects)])
      (call-with-clip g (rect-x r) (rect-y r) (rect-w r) (rect-h r)
                      (lambda () (fill-rect! g "black" 0 0 60 60) (draw-list! g ops 0 0)))))
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed 183)
    (for ([i 400])
      (define was (random-ops 3)) (define now (changed was))
      (define bm (make-image 60 60)) (define fresh (make-image 60 60))
      (paint! bm was (list area))
      (paint! bm now (display-difference was now area))
      (paint! fresh now (list area))
      ;; a slanted edge's pixel at a clip's edge may be a shade off, as the rasteriser reckons it: no more than that
      (check-true (for/and ([a (in-bytes (bytes-of bm))] [b (in-bytes (bytes-of fresh))]) (<= (abs (- a b)) shade)) (format "~a: ~s ~s" i was now)))))

(test-case "a pen's edge is the same inside a clip that ends beside it as without one (#188)"
  (define (shot clip draw)
    (define bm (make-image 60 60)) (define g (image-gfx bm))
    (if clip (call-with-clip g clip clip 13 13 (lambda () (draw g))) (draw g))
    bm)
  (define (inside bm at) (let ([bs (make-bytes (* 4 13 13))]) (get-argb-pixels bm at at 13 13 bs) bs))
  (for* ([draw (list (lambda (g) (stroke-rect! g "red" 1 10.5 10.5 30 30)) (lambda (g) (stroke-rect! g "red" 2 10 10 30 30))
                     (lambda (g) (stroke-rounded-rect! g "red" 1 10.5 10.5 30 30 6)) (lambda (g) (stroke-line! g "red" 2 20 10 20 50)))]
         [at (in-range 0 45)])
    (check-true (equal? (inside (shot at draw) at) (inside (shot #f draw) at)) (format "~a" at))))

(test-case "a smoothing mode ends with the clip or the translation it was set in, replayed or drawn"
  (define (line g) (stroke-line! g "red" 1 5.3 5 5.3 30))
  (define ((after wrap) g) (wrap g (lambda () (gfx-set-smoothing! g 'smoothed))) (line g))
  (define (pixels draw) (let ([bm (make-image 60 60)]) (draw (image-gfx bm)) (bytes-of bm)))
  (for ([wrap (list (lambda (g thunk) (call-with-clip g 40 40 5 5 thunk)) (lambda (g thunk) (call-with-translation g 1 1 thunk)))])
    (check-equal? (pixels (after wrap)) (pixels line))
    (check-equal? (pixels (lambda (g) (draw-list! g (record (after wrap)) 0 0))) (pixels line)))
  (check-not-equal? (pixels (lambda (g) (gfx-set-smoothing! g 'smoothed) (line g))) (pixels line) "the mode shows"))

(test-case "a line of text has the same pixels inside a clip that cuts it as without one (#188)"
  (for* ([scale '(1 2)] [str '("Hamburgefonstiv (){}[] @#%&")])
    (define l (lay-out-text (list (styled-run str (theme-font light-theme) "black"))))
    (define (shot clip)
      (define bm (make-image 240 30 #:scale scale)) (define g (image-gfx bm))
      (fill-rect! g "white" 0 0 240 30)
      (define (text) (draw-text-layout! g l 5.4 4))
      (if clip (call-with-clip g (rect-x clip) (rect-y clip) (rect-w clip) (rect-h clip) text) (text))
      bm)
    (define (inside bm c)
      (define-values (x y w h) (apply values (map (lambda (v) (* scale v)) (list (rect-x c) (rect-y c) (rect-w c) (rect-h c)))))
      (define bs (make-bytes (* 4 w h)))
      (get-argb-pixels bm x y w h bs #:unscaled? #t)
      bs)
    (define whole (shot #f))
    (for ([clip (append (for/list ([h (in-range 6 28 3)]) (rect 0 0 240 h))
                        (for/list ([y (in-range 6 28 3)]) (rect 0 y 240 (- 30 y)))
                        (for/list ([w (in-range 7 200 9)]) (rect 0 0 w 30)))])
      (check-true (equal? (inside (shot clip) clip) (inside whole clip)) (format "~a at scale ~a" clip scale)))
    ;; and nothing outside it
    (check-true (for/and ([b (in-bytes (inside (shot (rect 0 0 60 30)) (rect 60 0 180 30)))]) (= b 255)))))

(test-case "damage rectangles that overlap paint a round corner once (#191)"
  (define hl (make-headless (row (button "Save" #:style-class 'accent)) #:width 80 #:height 80 #:theme light-theme))
  (define (pixels) (bytes-of (window-picture hl)))
  (headless-paint-all! hl)
  (define once (pixels))
  (define twice (image-frame (make-image 80 80)))
  (root-paint! (headless-root hl) twice (list (rect 0 0 80 60) (rect 0 20 80 60)))
  (check-true (equal? (bytes-of twice) once)))

(test-case "a frame counts what its own window did, and not what another did between its layout and its painting (#490)"
  (define (window) (make-headless (apply column (for/list ([i 5]) (button (format "Button ~a" i)))) #:width 200 #:height 300 #:theme light-theme))
  (define (work-of other?)
    (define hl (window)) (define r (headless-root hl))
    (define works '())
    (root-watch! r (window-watcher (lambda (e target) void) (lambda (w) (set! works (cons w works))) (lambda (type x y) #f) void void))
    (define b (car (element-children (root-element r))))
    (invalidate! b '(measure paint))
    (define damage (root-frame! r))
    (when other? (headless-paint-all! (window)))
    (root-paint! r (image-frame (make-image 200 300)) damage)
    (list (length works) (frame-work-layouts (car works)) (frame-work-paints (car works))))
  (define alone (work-of #f))
  (check-true (andmap positive? alone))
  (check-equal? (work-of #t) alone))

;; ---- the text view ------------------------------------------------------------------------------------

(define text (string-join (for/list ([i 60]) (format "line ~a of a text, with a word or two" i)) "\n"))
(define (show el #:scale [scale 1])
  (define hl (make-headless (column el) #:width 500 #:height 300 #:scale scale #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
;; After what was done to hl: the pixels its frames left are those of painting the whole window.
(define (check-pixels hl what)
  (headless-frame! hl)
  (define left (bytes-of (window-picture hl)))
  (headless-paint-all! hl)
  (check-true (equal? left (bytes-of (window-picture hl))) what))

(test-case "a key repaints the row it is on, a moved caret two of them, and nothing changed repaints nothing"
  (define el (text-view (text-document text) #:grow 1 #:gutter '((numbers . 3)) #:decorations (line-number-source)))
  (define hl (show el))
  (text-view-select! el 100 100) (headless-frame! hl)
  (define row-room 40)   ; a row and what may reach out of it
  (define (damaged thunk) (thunk) (root-frame! (headless-root hl)))
  (define typed (damaged (lambda () (root-key! (headless-root hl) 'key-down #\x))))
  (check-true (< 0 (area-of typed) (* 500 (+ row-room 10))) (format "~a" typed))
  (define moved (damaged (lambda () (root-key! (headless-root hl) 'key-down 'down))))
  (check-true (< 0 (area-of moved) 200) (format "a caret's width each: ~a" moved))
  (check-equal? (damaged (lambda () (invalidate! el '(paint)))) '())
  (define entered (damaged (lambda () (root-key! (headless-root hl) 'key-down 'enter))))
  (check-true (> (area-of entered) (* 100 row-room)) "the rows below moved"))

(test-case "what is on screen after each change is what painting all of it draws"
  (for ([scale (in-list '(1 2))])
    (define picture (render-picture 30 24 (lambda (g) (fill-rect! g "teal" 0 0 30 24))))
    (define marks
      (decoration-set (list (style-range 12 30 (text-style #:background "yellow" #:underline 'wavy))
                            (replace-range 60 64 (inline-image picture #:description "a picture"))
                            (virtual-text 90 "hint" #:style 'dim))))
    (define el (text-view (text-document (string-append "stacked a\u0301\u0302\u0303\u0304\u0306\u0307\u0308 e\u0323\u0324\u0325\u0330\n" text))
                          #:grow 1 #:gutter '((numbers . 3)) #:decorations (list marks (line-number-source))))
    (define hl (show el #:scale scale))
    (define r (headless-root hl))
    (define (key! k . mods) (headless-key! hl k #:mods mods))
    (define (step what thunk) (thunk) (check-pixels hl (format "~a at scale ~a" what scale)))
    (step "typing" (lambda () (text-view-select! el 5 5) (for ([c "abc"]) (key! c))))
    (step "a new line" (lambda () (key! 'enter)))
    (step "joining lines" (lambda () (key! 'backspace)))
    (step "moving" (lambda () (key! 'down) (key! 'down) (key! 'right)))
    (step "selecting" (lambda () (key! 'down 'shift) (key! 'down 'shift) (key! 'down 'shift)))
    (step "typing over it" (lambda () (key! #\z)))
    (step "a composition" (lambda () (root-text-input! r 'compose "にほん" #:start 3 #:length 0)))
    (step "committing it" (lambda () (root-text-input! r 'commit "日本")))
    (step "the wheel" (lambda () (root-pointer! r 'wheel 50 50 #:dy -3)))
    (step "the end" (lambda () (text-view-run! el 'text-end)))
    (step "a long line" (lambda () (for ([i 90]) (key! (if (= 4 (modulo i 5)) #\space #\w)))))
    (step "decorations" (lambda () (set-property! el 'decorations (list (line-number-source)))))
    (step "no wrapping" (lambda () (set-property! el 'wrap? #f)))
    (step "the focus lost" (lambda () (root-focus! r #f)))
    (step "another theme" (lambda () (root-set-theme! r dark-theme)))
    (step "another size" (lambda () (headless-resize! hl 420 260 scale)))
    (step "hidden" (lambda () (set-property! el 'visible? #f)))
    (step "typed into while hidden" (lambda () (text-view-run! el (lambda (c) (view-replace c "new " #:from 0 #:to 0)))))
    (step "shown again" (lambda () (set-property! el 'visible? #t)))
    (step "taken out" (lambda () (remove-child! (root-element r) el)))
    (step "put back" (lambda () (append-child! (root-element r) el)))
    ;; moved, it keeps the list it drew (rally #1015): where it was and where it is are painted, and nothing else is stale
    (define other (column #:grow 1 (button "Beside it")))
    (step "a container beside it" (lambda () (insert-child! (root-element r) other 0)))
    (step "moved into another container" (lambda () (move-child! el other)))
    (step "typed into there" (lambda () (key! #\m)))
    (step "moved before what is there" (lambda () (move-child! el other 0)))
    (step "moved back" (lambda () (move-child! el (root-element r))))))

(test-case "an element shown in a text is repainted with it, and what lies over the text stays"
  (define el (text-view (text-document text) #:grow 1
                        #:decorations (decoration-set (list (replace-range 5 9 (inline-view (inputs button-type #:key 'press (inputs text-type "Press"))))))))
  (define hl (show el))
  (check-pixels hl "shown")
  (text-view-select! el 0 0)
  (for ([k (in-list '(#\a #\b enter down))]) (headless-key! hl k) (check-pixels hl (format "~a" k)))
  (define r (headless-root hl))
  (define note (column #:width 80 #:height 60 #:backdrop (lambda (el g w h) (fill-rect! g "orange" 0 0 w h))))
  (root-open-overlay! r note #:anchor (rect 40 10 0 0) #:placement 'pointer)
  (check-pixels hl "an overlay")
  (headless-key! hl #\c) (check-pixels hl "typing under it")
  (root-close-overlay! r note)
  (check-pixels hl "closed"))
