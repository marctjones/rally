#lang racket/base
;; Damage by difference (docs/DESIGN.md §6 "Drawing", rally #183): an element that asks for it is repainted where what
;; it draws differs from what it drew last, and the window then shows what painting all of it would.
(require rackunit racket/class racket/list racket/string
         "../geom.rkt" "../gfx.rkt" (submod "../gfx.rkt" recording) "../private/display-difference.rkt" "../private/element.rkt"
         "../layout.rkt" "../root.rkt" "../text-lib.rkt" "../text-view-state.rkt" "../text-decoration.rkt" "../text-style.rkt" "../elements/button.rkt" (only-in "../elements/text.rkt" text-type)
         "../elements/text-view.rkt" "../host/headless.rkt" "../theme/default.rkt")

(define (bytes-of bm)
  (define w (* (send bm get-width) (inexact->exact (send bm get-backing-scale))))
  (define h (* (send bm get-height) (inexact->exact (send bm get-backing-scale))))
  (define bs (make-bytes (* 4 w h)))
  (send bm get-argb-pixels 0 0 w h bs #f #f #:unscaled? #t)
  bs)
(define (record draw) (let ([g (recording-gfx (measure-gfx))]) (draw g) (recorded g)))
(define area (rect 0 0 60 60))
(define (area-of rs) (for/sum ([r (in-list rs)]) (* (rect-w r) (rect-h r))))

(test-case "lists that draw the same differ nowhere, though they are other lists"
  (define (draw g)
    (fill-rect! g "white" 0 0 60 60)
    (call-with-clip g 0 0 20 20 (lambda () (draw-or-record! g '(text "a") void) (fill-rect! g "red" 1 1 5 5))))
  (check-equal? (display-difference (record draw) (record draw) area) '()))

(test-case "a difference is as large as what differs, and as its clip when that cannot be told"
  (define ((rows a b) g)
    (fill-rect! g "white" 0 0 60 60)
    (call-with-clip g 0 0 60 20 (lambda () (draw-or-record! g (list 'text a) void)))
    (call-with-translation g 0 20 (lambda () (call-with-clip g 0 0 60 20 (lambda () (fill-rect! g b 10 5 1 10))))))
  (check-equal? (display-difference (record (rows "a" "red")) (record (rows "b" "red")) area) (list (rect 0 0 60 20)))
  (for ([r (in-list (display-difference (record (rows "a" "red")) (record (rows "a" "blue")) area))])
    (check-equal? r (rect 9 24 3 12)))
  (check-equal? (display-difference '() (record (lambda (g) (gfx-set-smoothing! g 'aligned))) area) (list area)
                "smoothing holds for all that follows"))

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

;; What the damage is for: painting the new list in the difference, over the old one's pixels, gives the new one's.
(test-case "painting the difference gives the pixels of painting it all"
  (define colors '#("red" "green" "blue" "white"))
  (define (pick n) (random n))
  (define (random-ops depth)
    (for/list ([_ (in-range (+ 1 (pick 5)))])
      (define (at) (- (pick 60) 5)) (define (extent) (+ 1 (pick 30))) (define color (vector-ref colors (pick 4)))
      (case (if (= depth 0) (pick 3) (pick 5))
        [(0) (vector 'fill-rect color (at) (at) (extent) (extent))]
        [(1) (vector 'stroke-rect color (+ 1 (pick 3)) (at) (at) (extent) (extent))]
        [(2) (vector 'stroke-line color (+ 1 (pick 3)) (at) (at) (at) (at))]
        [(3) (vector 'clip (at) (at) (extent) (extent) (random-ops (sub1 depth)))]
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
                      (lambda () (fill-rect! g "black" 0 0 60 60) (replay! g ops #:within r)))))
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed 183)
    (for ([i 400])
      (define was (random-ops 3)) (define now (changed was))
      (define bm (make-image 60 60)) (define fresh (make-image 60 60))
      (paint! bm was (list area))
      (paint! bm now (display-difference was now area))
      (paint! fresh now (list area))
      (paint! fresh now (display-difference was now area))   ; a slanted line's pixels at a clip's edge depend on the clip
      (check-true (equal? (bytes-of bm) (bytes-of fresh)) (format "~a: ~s ~s" i was now)))))

;; ---- the text view ------------------------------------------------------------------------------------

(define text (string-join (for/list ([i 60]) (format "line ~a of a text, with a word or two" i)) "\n"))
(define (show el #:scale [scale 1])
  (define hl (make-headless (column el) #:width 500 #:height 300 #:scale scale #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
;; After what was done to hl: the pixels its frames left are those of painting the whole window.
(define (check-pixels hl what)
  (headless-frame! hl)
  (define left (bytes-of (headless-bitmap hl)))
  (headless-paint-all! hl)
  (check-true (equal? left (bytes-of (headless-bitmap hl))) what))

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
    (define picture (make-image 30 24))
    (fill-rect! (image-gfx picture) "teal" 0 0 30 24)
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
    (step "a long line" (lambda () (for ([i 90]) (key! (if (= 4 (modulo i 5)) 'space #\w)))))
    (step "decorations" (lambda () (set-property! el 'decorations (list (line-number-source)))))
    (step "no wrapping" (lambda () (set-property! el 'wrap? #f)))
    (step "the focus lost" (lambda () (root-focus! r #f)))
    (step "another theme" (lambda () (root-set-theme! r dark-theme)))
    (step "another size" (lambda () (headless-resize! hl 420 260 scale)))
    (step "hidden" (lambda () (set-property! el 'visible? #f)))
    (step "typed into while hidden" (lambda () (text-view-run! el (lambda (c) (view-replace c "new " #:from 0 #:to 0)))))
    (step "shown again" (lambda () (set-property! el 'visible? #t)))
    (step "taken out" (lambda () (remove-child! (root-element r) el)))
    (step "put back" (lambda () (append-child! (root-element r) el)))))

(test-case "an element shown in a text is repainted with it, and what lies over the text stays"
  (define el (text-view (text-document text) #:grow 1
                        #:decorations (decoration-set (list (replace-range 5 9 (inline-view (inputs button-type #:key 'press (inputs text-type "Press"))))))))
  (define hl (show el))
  (check-pixels hl "shown")
  (text-view-select! el 0 0)
  (for ([k (in-list '(#\a #\b enter down))]) (headless-key! hl k) (check-pixels hl (format "~a" k)))
  (define r (headless-root hl))
  (define note (column #:width 80 #:height 60 #:backdrop (lambda (el g w h) (fill-rect! g "orange" 0 0 w h))))
  (root-open-overlay! r note 40 10)
  (check-pixels hl "an overlay")
  (headless-key! hl #\c) (check-pixels hl "typing under it")
  (root-close-overlay! r note)
  (check-pixels hl "closed"))
