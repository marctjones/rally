#lang racket/base
;; What a page of the gallery (demo/gallery.rkt) is, and what is done with one: shown, checked and timed.
;;
;;   (page 'lists "Lists" #:icon 'document #:about "one line"
;;         #:view (lambda () element)              a new copy of the page
;;         #:exercise (exercise "scroll" start)    what is timed; (start el root) gives a procedure of a step's number,
;;                                                 which does one thing a person does, by input
;;         #:checks (list (check "a click selects a row" (lambda (hl el) ...)) ...)
;;         #:gaps (list (gap 138 "Rows of different heights") ...))      what is missing, by Rally issue
;;
;; A check runs on a new copy of the page in an off-screen window, so the app can run them while the page is in use.
;; It fails by raising, as expect does. An error in one of the page's own callbacks fails it too.
(require racket/class racket/contract/base racket/list racket/math
         "../../element.rkt" "../../geom.rkt" "../../invoker.rkt" "../../root.rkt" "../../semantics.rkt" "../../accessibility.rkt"
         "../../theme.rkt" "../../theme/default.rkt" "../../layout.rkt" "../../controls/simple.rkt" "../../controls/menu.rkt" "../../input.rkt" "../../host/headless.rkt")
(provide
 (contract-out
  [page? (-> any/c boolean?)]
  [page-id (-> page? symbol?)]
  [page-title (-> page? string?)]
  [page-icon (-> page? symbol?)]
  [page-about (-> page? string?)]
  [page-view (-> page? (-> element?))]
  [page-exercise (-> page? (or/c #f exercise?))]
  [page-checks (-> page? (listof check?))]
  [page-gaps (-> page? (listof gap?))]
  [rename make-page page
          (->* (symbol? string? #:icon symbol? #:about string? #:view (-> element?))
               (#:exercise (or/c #f exercise?) #:checks (listof check?) #:gaps (listof gap?))
               page?)]
  [struct exercise ([what string?] [start (-> element? root? (-> exact-nonnegative-integer? any))])]
  [struct check ([what string?] [run (-> headless? element? any)])]
  [struct gap ([issue exact-positive-integer?] [what string?])]
  ;; checking
  [struct result ([what string?] [failure (or/c #f 'not-run string?)])]
  [run-checks (->* (page?) (#:theme theme?) (listof result?))]
  [failures (-> (listof result?) (listof result?))]
  [expect (-> string? any/c any/c void?)]
  ;; timing
  [struct speed ([median real?] [slow real?] [worst real?])]
  [time-steps (->* ((-> exact-nonnegative-integer? any) (-> any)) (#:steps exact-positive-integer?) speed?)]
  [page-speed (->* (page? element? root? (-> any)) (#:steps exact-positive-integer?) (or/c #f speed?))]
  [open-offscreen (->* (page?) (#:theme theme? #:direction (or/c 'ltr 'rtl)) (values headless? element?))]
  ;; finding and driving parts of a page
  [part (-> element? any/c element?)]
  [middle (-> element? (values real? real?))]
  [click! (-> headless? element? any)]
  [focus! (-> headless? element? any)]
  [type! (-> headless? string? any)]
  [press! (->* (root? (or/c char? symbol?)) (#:mods (listof symbol?)) any)]
  [wheel! (-> root? element? real? any)]
  [said (-> element? any/c string?)]
  [choose-at! (-> headless? element? string? any)]
  [call-with-own-clipboard (-> (-> any) any)]
  [wait-for (-> headless? string? (-> any/c) void?)]
  [pixels (-> headless? bytes?)]
  ;; building
  [section (->* (string?) () #:rest (listof (or/c #f element?)) element?)]))

(struct page (id title icon about view exercise checks gaps))
(struct exercise (what start))
(struct check (what run))
(struct gap (issue what) #:transparent)
(define (make-page id title #:icon icon #:about about #:view view #:exercise [exercise #f] #:checks [checks '()] #:gaps [gaps '()])
  (page id title icon about view exercise (append checks common-checks) gaps))

;; ---- checking ---------------------------------------------------------------------------------------

(struct result (what failure) #:transparent)
(define (failures rs) (filter (lambda (r) (string? (result-failure r))) rs))

(define (expect what actual expected)
  (unless (equal? actual expected)
    (raise-arguments-error (string->symbol what) "not what was expected" "expected" expected "got" actual)))

(define width 780) (define height 460)     ; about what the app gives a page
(define (open-offscreen p #:theme [theme light-theme] #:direction [direction 'ltr])
  (define el ((page-view p)))
  (values (make-headless (column #:direction direction el) #:width width #:height height #:theme theme) el))

(define (run-checks p #:theme [theme light-theme])
  (for/list ([c (in-list (page-checks p))])
    (define hl #f)
    (define failure
      (with-handlers ([exn:fail? exn-message])
        ;; so that an error in a callback is the check's, not a line in the log
        (parameterize ([current-invoker direct-invoker])
          (define-values (h el) (open-offscreen p #:theme theme))
          (set! hl h)
          ((check-run c) hl el)
          #f)))
    (when hl (root-close! (headless-root hl)))     ; ends what the page's elements started
    (result (check-what c) failure)))

;; What holds for any page, so every page is checked for it.
(define common-checks
  (list
   (check "everything the keyboard reaches has a name for a screen reader"
          (lambda (hl el)
            (define order (focus-order (headless-root hl)))
            (define unnamed (filter (lambda (e) (not (semantics-name (element-semantics e)))) order))
            (expect "elements without a name" (map (lambda (e) (element-type-name (element-type e))) unnamed) '())))
   (check "Tab goes through the page and comes round"
          (lambda (hl el)
            (define r (headless-root hl))
            (define n (length (focus-order r)))
            (define reached (for/list ([_ (in-range n)]) (press! r 'tab) (headless-frame! hl) (root-focused r)))
            (expect "stops" (length (remove-duplicates reached eq?)) n)))
   (check "what is drawn a part at a time is what drawing it all gives"
          (lambda (hl el)
            (define r (headless-root hl))
            (for ([key (in-list '(tab tab tab down down page-down up tab))]) (press! r key) (headless-frame! hl))
            (wheel! r el 7) (headless-frame! hl)
            (define by-parts (pixels hl))
            (headless-paint-all! hl)
            (expect "the same picture" (equal? by-parts (pixels hl)) #t)))
   (check "it draws right to left, in the dark and in high contrast"
          (lambda (hl el)
            (define r (headless-root hl))
            (set-property! (root-element r) 'direction 'rtl)
            (for ([t (in-list (list dark-theme high-contrast-theme))])
              (root-set-theme! r t)
              (headless-paint-all! hl))))))

;; The picture as bytes, to compare.
(define (pixels hl)
  (define b (headless-bitmap hl))
  (define w (send b get-width)) (define h (send b get-height))
  (define bytes (make-bytes (* 4 w h)))
  (send b get-argb-pixels 0 0 w h bytes)
  bytes)

;; ---- timing -----------------------------------------------------------------------------------------

;; Milliseconds for one step and its frame: the median, the 95th of a hundred, and the longest.
(struct speed (median slow worst) #:prefab)
(define warm-up 5)

(define (time-steps step! frame! #:steps [steps 60])
  (for ([i (in-range warm-up)]) (step! i) (frame!))
  (define times
    (sort (for/list ([i (in-range warm-up (+ warm-up steps))])
            (define t0 (current-inexact-milliseconds))
            (step! i)
            (frame!)
            (- (current-inexact-milliseconds) t0))
          <))
  (define (at part) (list-ref times (min (sub1 steps) (exact-floor (* part steps)))))
  (speed (at 1/2) (at 95/100) (last times)))

;; p's exercise on el, a copy of the page that r shows; frame! draws what changed.
(define (page-speed p el r frame! #:steps [steps 60])
  (define x (page-exercise p))
  (and x
       (let ([step! ((exercise-start x) el r)])
         (frame!)
         (time-steps step! frame! #:steps steps))))

;; ---- a page's parts ---------------------------------------------------------------------------------

;; The element in el with this #:key.
(define (part el key)
  (or (findf (lambda (e) (equal? (element-key e) key)) (cons el (element-descendants el)))
      (raise-arguments-error 'part "no element has this key" "key" key)))
(define (middle el)
  (define b (element-absolute-bounds el))
  (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))
(define (click! hl el) (define-values (x y) (middle el)) (headless-click! hl x y))
;; Opens el's menu with a right press on its first letter, and takes what is called label there.
(define (choose-at! hl el label)
  (define r (headless-root hl))
  (define-values (_x y) (middle el))
  (define x (+ 14 (rect-x (element-absolute-bounds el))))
  (root-pointer! r 'pointer-down x y #:button 'right) (root-pointer! r 'pointer-up x y #:button 'right)
  (headless-frame! hl)
  (define m (findf menu? (root-overlays r)))
  (define i (and m (index-where (menu-entries m) (lambda (e) (and (menu-item? e) (equal? (menu-item-label e) label))))))
  (unless i (raise-arguments-error 'choose-at! "the menu has no such command" "label" label "menu" (and m (menu-entries m))))
  (menu-activate! m i)
  (headless-frame! hl))
;; So that a check does not touch what the person has copied.
(define (call-with-own-clipboard proc)
  (define held "")
  (parameterize ([current-clipboard (case-lambda [() held] [(s) (set! held s)])]) (proc)))
(define (focus! hl el) (root-focus! (headless-root hl) el) (headless-frame! hl))
(define (type! hl s) (for ([c (in-string s)]) (headless-key! hl c)))
(define (press! r key #:mods [mods '()])
  (root-key! r 'key-down key #:mods mods)
  (root-key! r 'key-up key #:mods mods))
(define (wheel! r el dy) (define-values (x y) (middle el)) (root-pointer! r 'wheel x y #:dy dy))
;; What the text with this key shows.
(define (said el key) (property (part el key) 'text))

;; Frames until ready? holds, for ten seconds at most: for what comes from another thread.
(define (wait-for hl what ready?)
  (define end (+ (current-inexact-milliseconds) 10000))
  (let loop ()
    (headless-frame! hl)
    (cond [(ready?) (void)]
          [(> (current-inexact-milliseconds) end) (raise-arguments-error 'wait-for "it did not happen in ten seconds" "what" what)]
          [else (sleep 0.01) (loop)])))
(define (section title . children)
  (apply column #:gap 6 #:align 'start (text title #:style-class 'heading) children))
