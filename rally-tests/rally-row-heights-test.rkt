#lang racket/base
;; Rows of different heights in lists and trees (rally #138), on the headless host: which rows are asked their height,
;; that the place holds when heights change, and that the pointer, the keys and assistive technology find the rows.
(require rackunit racket/list racket/set racket/string
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/input.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/items.rkt" "../rally/private/mechanisms/accessibility.rkt"
         (only-in "../rally/private/runtime/display-list.rkt" call-with-replay-check)
         (only-in "../rally/private/elements/list/kind.rkt" row-h) (only-in "../rally/private/drawing/font.rkt" font)
         "../rally/private/controls/simple.rkt" "../rally/private/elements/list-view.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt")

(define (shown el #:width [w 300] #:height [h 200])
  (define hl (make-headless (column el) #:width w #:height h #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl)
  hl)
(define (wheel! hl pixels) (root-pointer! (headless-root hl) 'wheel 50 50 #:dy (/ pixels wheel-step)) (headless-frame! hl))
(define (y-of el i) (rect-y (list-view-row-rect el i)))
(define (names el) (map second (fifth (accessibility-tree el))))
(define (settle! hl) (headless-frame! hl) (headless-frame! hl))

(define (tall i) (+ 20 (* 10 (modulo i 3))))      ; 20 30 40, 90 for three

(test-case "a height for each item: 100,000 rows, of which the ones in view are asked"
  (define asked 0)
  (define el (list-view #:grow 1 #:row-height (lambda (i) (set! asked (add1 asked)) (tall i))
                        #:source (list-source (build-vector 100000 values) #:label number->string)))
  (define hl (shown el))
  (check-equal? (map (lambda (i) (y-of el i)) '(0 1 2 3)) '(4 24 54 94))
  (check-equal? (names el) '("0" "1" "2" "3" "4" "5" "6"))
  (set! asked 0)
  (headless-key! hl 'end)
  (check-equal? (property el 'selected) 99999)
  (check-equal? (rect-bottom (list-view-row-rect el 99999)) 196)
  (check-true (< asked 2000) (format "~a rows asked to go to the end" asked))
  (wheel! hl -45)
  (check-equal? (rect-bottom (list-view-row-rect el 99999)) 241)
  (headless-key! hl 'home)
  (check-equal? (y-of el 0) 4)
  (wheel! hl 25)
  (check-equal? (list (list-view-top el) (y-of el 1)) '(1 -1))
  (headless-click! hl 50 30)
  (check-equal? (property el 'selected) 2)
  (check-equal? (list-view-row-at el 50 28) 1)
  (define-values (stale _compared) (call-with-replay-check (lambda () (for ([i 12]) (wheel! hl 13)))))
  (check-equal? stale '())
  (check-exn #rx"did not give a height" (lambda () (shown (list-view #:grow 1 #:row-height (lambda (i) 0) #:source (list-source '(a)))))))

(test-case "a list with separators is a list like another: it scrolls, and chooses several"
  (define el (list-view #:grow 1 #:row-height 20 #:selection 'many #:selected 0
                        #:source (list-source (range 1000) #:label number->string #:separator? (lambda (i) (= (modulo i 10) 5)))))
  (define hl (shown el))
  (check-equal? (- (y-of el 6) (y-of el 5)) 9)
  (check-equal? (length (names el)) 10 "the rows in view, less the separator")
  (for ([_ 5]) (headless-key! hl 'down #:mods '(shift)))
  (check-equal? (property el 'selected-keys) (set 0 1 2 3 4 6))
  (headless-key! hl 'end)
  (check-equal? (rect-bottom (list-view-row-rect el 999)) 196)
  (define last-row (last (accessibility-node-children (accessibility-root el))))
  (check-equal? (map (lambda (k) (cdr (assq k (accessibility-node-extras last-row)))) '(position set-size)) '(900 900) "separators do not count"))

;; ---- 'content: as high as the row's element ---------------------------------------------------------------

(define heights (make-hasheqv))            ; item -> the signal of its box's height
(define (height-signal i) (hash-ref! heights i (lambda () (signal (tall i)))))
(define made '())
(define (box-of i sel?) (set! made (cons i made)) (column #:height (height-signal i) (text (number->string i))))
(define (content-list source)
  (hash-clear! heights) (set! made '())
  (list-view #:grow 1 #:row-height 'content #:row box-of #:source source))
(define (thousand [n 100000]) (list-source (build-vector n values) #:label number->string))

(test-case "each row is as high as its element, and only rows near the view are made"
  (define el (content-list (thousand)))
  (define hl (shown el))
  (check-equal? (map (lambda (i) (y-of el i)) '(0 1 2 3)) '(4 24 54 94))
  (check-equal? (length made) 7)
  (set! made '())
  (list-view-scroll-to! el 70000) (headless-frame! hl)
  (check-equal? (rect-bottom (list-view-row-rect el 70000)) 196)
  (check-true (< (length made) 12) (format "~a" (length made)))
  (check-equal? (length (element-children el)) (length (names el)) "a row out of view keeps no element")
  (headless-key! hl 'end)
  (check-equal? (rect-bottom (list-view-row-rect el 99999)) 196)
  (wheel! hl 1000)
  (check-equal? (rect-bottom (list-view-row-rect el 99999)) 196 "no further than the end")
  (wheel! hl -25)
  (check-equal? (rect-bottom (list-view-row-rect el 99998)) 201)
  (headless-key! hl 'home)
  (check-equal? (y-of el 0) 4)
  (define-values (stale _compared) (call-with-replay-check (lambda () (for ([i 12]) (wheel! hl 13)))))
  (check-equal? stale '()))

(test-case "the place holds when a height above it changes; a row in view that grows pushes the ones below"
  (define el (content-list (thousand 1000)))
  (define hl (shown el))
  (wheel! hl 1000)
  (define top (list-view-top el))
  (define at (y-of el (+ top 1)))
  (signal-set! (height-signal (- top 3)) 500) (settle! hl)
  (check-equal? (list (list-view-top el) (y-of el (+ top 1))) (list top at))
  (define below (y-of el (+ top 3)))
  (signal-update! (height-signal (+ top 1)) (lambda (h) (+ h 15))) (settle! hl)
  (check-equal? (list (y-of el (+ top 1)) (y-of el (+ top 3))) (list at (+ below 15)))
  ;; the last rows shrink: the last still ends at the bottom
  (headless-key! hl 'end)
  (signal-set! (height-signal 999) 5) (settle! hl)
  (check-equal? (rect-bottom (list-view-row-rect el 999)) 196))

(test-case "rows that arrive above leave what is read where it is"
  (define data (mutable-items (range 100 200)))
  (define el (content-list (list-source data #:label number->string)))
  (define hl (shown el))
  (wheel! hl 500)
  (define top (list-view-top el))
  (define-values (key y) (values (car (names el)) (y-of el top)))
  (items-insert! data 0 1 2 3)
  (check-equal? (list-view-top el) (+ top 3) "known before the next frame")
  (settle! hl)
  (check-equal? (list (car (names el)) (list-view-top el) (y-of el (+ top 3))) (list key (+ top 3) y)))

(test-case "text that wraps makes its row higher, and a narrower list higher still"
  (define words (string-join (for/list ([_ 12]) "several") " "))
  (define el (list-view #:grow 1 #:row-height 'content #:source (list-source (list "one" words "two"))
                        #:row (lambda (s sel?) (text s #:wrap? #t))))
  (define (height-at w) (define hl (shown el #:width w)) (begin0 (rect-h (list-view-row-rect el 1)) (remove-child! (element-parent el) el)))
  (define wide (height-at 1000)) (define middle (height-at 300)) (define narrow (height-at 160))
  (check-true (< wide middle narrow) (format "~a ~a ~a" wide middle narrow)))

(test-case "a wheel step and a key in one frame are both done, in order; the row under the pointer is found again"
  (define el (content-list (thousand 1000)))
  (define hl (shown el))
  (define r (headless-root hl))
  (root-pointer! r 'wheel 50 50 #:dy (/ 900 wheel-step))
  (list-view-scroll-to! el 0)
  (root-pointer! r 'wheel 50 50 #:dy (/ 25 wheel-step))
  (headless-frame! hl)
  (check-equal? (list (list-view-top el) (y-of el 1)) '(1 -1)))

(test-case "a tree's rows are as high as their elements, and a branch closed leaves no gap at the end"
  (define (kids i) (if (< i 10) (range (* 10 (add1 i)) (* 10 (+ i 2))) '()))
  (hash-clear! heights)
  (define el (list-view #:grow 1 #:row-height 'content #:row box-of #:selected 9
                        #:source (tree-source (range 10) kids #:label number->string)))
  (define hl (shown el))
  (headless-key! hl 'right) (headless-key! hl 'end)
  (check-equal? (property el 'selected) 109)
  (check-equal? (rect-bottom (list-view-row-rect el 19)) 196)
  (headless-key! hl 'left) (headless-key! hl 'left)
  (check-equal? (rect-bottom (list-view-row-rect el 9)) 196))

(test-case "'content needs #:row"
  (check-exn #rx"needs #:row" (lambda () (shown (list-view #:grow 1 #:row-height 'content #:source (list-source '(a)))))))

(test-case "rows that arrive in batches (rally #153) leave the place, the selection and the end in order"
  (define data (mutable-items (range 20)))
  (define el (content-list (list-source data #:label number->string)))
  (define hl (shown el))
  (headless-key! hl 'end)
  (define-values (top y) (values (list-view-top el) (y-of el 19)))
  (for ([batch 5])
    (apply items-append! data (range (+ 20 (* batch 1000)) (+ 20 (* (add1 batch) 1000))))
    (headless-frame! hl))
  (check-equal? (list (list-view-top el) (y-of el 19) (property el 'selected)) (list top y 19))
  ;; a placeholder's row takes the height of what comes in its place
  (items-set! data 19 6000) (signal-set! (height-signal 6000) 60) (settle! hl)
  (check-equal? (list (list-view-top el) (y-of el 19) (rect-h (list-view-row-rect el 19))) (list top y 60))
  (headless-key! hl 'end)
  (check-equal? (rect-bottom (list-view-row-rect el 5019)) 196))

(test-case "a row that is made again, higher, keeps the focus in it (rally #308)"
  (define data (mutable-items '((1 30) (2 30) (3 30))))
  (define el (list-view #:grow 1 #:row-height 'content #:source (list-source data #:key car)
                        #:row (lambda (it sel?) (column (button "Go" #:key 'go #:height (cadr it))))))
  (define hl (shown el))
  (define (go i) (car (element-children (list-ref (element-children el) i))))
  (define before (go 1))
  (root-focus! (headless-root hl) before)
  (items-set! data 1 '(2 70)) (settle! hl)
  (check-false (eq? (go 1) before) "made again")
  (check-eq? (root-focused (headless-root hl)) (go 1))
  (check-equal? (map (lambda (i) (y-of el i)) '(1 2)) '(34 104)))

(test-case "a usual row is as high as its font and its theme say, also after either changes, and is measured once for them"
  (define (a-list) (list-view #:grow 1 #:source (list-source '("a" "b" "c"))))
  (define el (a-list))
  (define hl (shown el))
  (define heights
    (for/list ([size '(#f 40 40 #f 24)] [theme (list light-theme light-theme (fluent-theme #:text-scale 3) (fluent-theme #:text-scale 3) (fluent-theme #:density 'touch))])
      (define (set-up! el hl)
        (if size (set-property! el 'font (font #:size size #:family 'sans-serif)) (clear-property! el 'font))
        (root-set-theme! (headless-root hl) theme)
        (settle! hl)
        (rect-h (list-view-row-rect el 1)))
      (define other (a-list))
      (define height (set-up! el hl))
      (check-equal? height (set-up! other (shown other)) (format "~a" size))
      height))
  (check-true (< (first heights) (second heights) (third heights)) (format "the font counts, and then the theme: ~a" heights))
  ;; measuring a line took some 3,800 bytes each time
  (define before (current-memory-use 'cumulative))
  (for ([_ 1000]) (row-h el))
  (define each (/ (- (current-memory-use 'cumulative) before) 1000.0))
  (check-true (< each 2500) (format "~a bytes each time it is asked" each)))
