#lang racket/base
;; A text view that is higher than what is in sight of it, since something it is in scrolls (rally #615): only the rows in sight, and some beside them,
;; are painted and told to assistive technology, and more as it is scrolled.
(require rackunit racket/list racket/string "pixels.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt"
         "../rally/private/tree/text-decoration.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/tree/semantics.rkt"
         "../rally/private/runtime/root.rkt" "../rally/private/runtime/accessibility-bridge.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/base/geom.rkt"
         "../rally/private/elements/scroll-area.rkt" "../rally/private/elements/button.rkt" (only-in "../rally/private/elements/text.rkt" text-type)
         "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")

(define (host el w h) (define hl (make-headless el #:width w #:height h #:theme light-theme)) (headless-frame! hl) hl)
(define many (string-join (for/list ([i 300]) (format "line ~a" i)) "\n"))
(define high 9000)   ; more than the 300 lines take
(define (told el)
  (for*/list ([r (in-list (text-content-runs ((semantics-text-runs (element-semantics el)))))] [m (in-value (regexp-match #rx"[0-9]+" (text-run-text r)))] #:when m)
    (string->number (car m))))
;; The pixels of the left part, where no bar is, of h rows from y on.
(define (pixels hl y h) (define bs (make-bytes (* 4 200 h))) (get-argb-pixels (headless-picture hl) 0 y 200 h bs) bs)

(test-case "in a scroll area only the lines about what is in sight are told, and all in sight are drawn as in a view that is seen whole"
  (define whole (host (text-view (text-document many) #:height high) 400 high))
  (define el (text-view (text-document many) #:height high))
  (define area (scroll-area el))
  (define hl (host area 400 300))
  (check-equal? (length (told (root-element (headless-root whole)))) 300)
  (check-equal? (first (told el)) 0)
  (check-true (< (length (told el)) 60) "not all of them")
  (for ([to (in-list '(100 140 2000 5200 5190 40 0))])
    (scroll-area-scroll-to! area to) (headless-frame! hl)
    (check-true (< (length (told el)) 60))
    (check-equal? (pixels hl 0 300) (pixels whole to 300) (format "scrolled to ~a" to)))
  (scroll-area-scroll-to! area 3000) (headless-frame! hl)
  (check-true (> (first (told el)) 50) "what is above is not told of"))

(test-case "a change far out of sight, and one in sight, are both there when they are seen"
  (define el (text-view (text-document many) #:height high))
  (define area (scroll-area el))
  (define hl (host area 400 300))
  (root-focus! (headless-root hl) el)
  (define (put! at str) (text-view-select! el at at) (for ([c (in-string str)]) (headless-key! hl c)))
  (put! 0 "first")
  (put! (editor-state-length (text-view-document el)) "last")
  (root-focus! (headless-root hl) #f)
  (define whole (host (text-view (text-view-document el) #:height high) 400 high))
  (for ([to (in-list '(0 5000))])
    (scroll-area-scroll-to! area to) (headless-frame! hl)
    (check-equal? (pixels hl 0 300) (pixels whole to 300))))

(test-case "elements in the text come as they are scrolled to, and do what they are for"
  (define pressed '())
  (define t (string->rope many))
  (define el (text-view (text-document many) #:height high
                        #:decorations (decoration-set
                                       (for/list ([line (in-range 5 300 10)])
                                         (virtual-text (rope-line->offset t line)
                                                       (inline-view (inputs button-type #:key line (inputs text-type (format "~a" line)) #:action (lambda () (set! pressed (cons line pressed))))))))))
  (define area (scroll-area el))
  (define hl (host area 400 300))
  (define (buttons) (let find ([e el]) (append* (for/list ([k (in-list (element-children e))]) (if (button? k) (list k) (find k))))))
  (scroll-area-scroll-to! area 3000) (headless-frame! hl)
  (check-true (< 0 (length (buttons)) 10))
  (define shown (for/first ([b (in-list (buttons))] #:when (< 20 (rect-y (element-absolute-bounds b)) 250)) b))
  (check-true (element? shown) "one is in sight in the very frame of the scrolling")
  (define at (element-absolute-bounds shown))
  (headless-click! hl (+ (rect-x at) 5) (+ (rect-y at) 5))
  (check-equal? (length pressed) 1))

(test-case "a table in a text view that stands in another's text"
  (define-values (c _sel)
    (insert-table (state-rich-text (text-document "" #:extensions (list (rich-text-extension)))) 0
                  (table-text (for/list ([r 250]) (for/list ([c 6]) (format "~a" (+ (* r 10) c)))))))
  (define d0 (text-document "" #:extensions (list (rich-text-extension))))
  (define d (apply-transaction d0 (rich-text-transaction d0 c)))
  (define outer (text-view (text-document (string-append "above\n" "x\n" "below"))
                           #:decorations (decoration-set (list (virtual-text 6 (inline-view (inputs text-view-type d #:key 'table #:width 360 #:height 7000)))))))
  (define hl (host outer 400 300))
  (define (table) (let find ([e outer]) (for/or ([k (in-list (element-children e))]) (if (text-view? k) k (find k)))))
  (define before (told (table)))
  (check-true (< (length before) 300) "of 1500 cells")
  (define (wheel! n) (for ([_ n]) (root-pointer! (headless-root hl) 'wheel 100 150 #:dy 3) (headless-frame! hl)))
  (wheel! 40)
  (define after (told (table)))
  (check-true (> (first after) (first before)))
  (check-true (< (length after) 300))
  (define nodes (let all ([ns (accessibility-nodes (table))]) (append-map (lambda (n) (cons n (all (accessibility-node-children n)))) ns)))
  (check-true (< (count (lambda (n) (eq? (accessibility-node-role n) 'cell)) nodes) 300)))

(test-case "a view that ends before its text has its bar, and one that is as high as it has none"
  (define (bar? height)
    (define el (text-view (text-document many) #:height height))
    (define area (scroll-area el))
    (define hl (host area 400 300))
    (for ([_ 5000] #:break (not (root-next-deadline (headless-root hl)))) (root-tick! (headless-root hl) (root-next-deadline (headless-root hl))) (headless-frame! hl))
    (define (wheel!) (root-pointer! (headless-root hl) 'wheel 50 50 #:dy 3) (headless-frame! hl))
    (wheel!)
    (define s (text-view-state-of el))
    (list (> (+ (text-view-state-top s) (text-view-state-offset s)) 0) (> (scroll-area-offset area) 0)))
  (check-equal? (bar? 2000) '(#t #f) "the wheel moves the text")
  (check-equal? (bar? high) '(#f #t) "the wheel moves what it is in"))
