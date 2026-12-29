#lang racket/base
;; The gallery (rally-demo/gallery.rkt): every page's own checks, and the application around the pages. Headless.
(require (except-in rackunit check) racket/list racket/string
         "../rally-demo/gallery.rkt" "../rally-demo/gallery/page.rkt" "../rally/private/tree/action.rkt" "../rally/private/controls/choice.rkt" "../rally/private/controls/simple.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/elements/list-view.rkt" "../rally/private/host/headless.rkt"
         "../rally/private/runtime/root.rkt" (only-in "../rally/private/mechanisms/input.rkt" shortcut-mod) "../rally/private/tree/invoker.rkt" (only-in "../rally/private/drawing/theme.rkt" default-theme) "../rally/private/theme/default.rkt" "../rally/private/drawing/system-look.rkt" "../rally/private/mechanisms/layout.rkt")

(void (putenv "RALLY_HOST" "headless"))      ; a page may use a service of the host, which starts it

(for ([p (in-list gallery-pages)])
  (test-case (page-title p)
    (for ([r (in-list (run-checks p))])
      (check-false (result-failure r) (string-append (page-title p) ": " (result-what r))))))

;; default-theme has colours and no rule for any control: what a program gets that makes a theme of its own.
(test-case "every page is drawn in a theme with no rules, with each control focused and all of it selected (#318)"
  (define (with-inner el) (cons el (append-map with-inner (element-children el))))
  (for ([p (in-list gallery-pages)])
    (define view ((page-view p)))
    (define (check-drawn what thunk)
      (check-not-exn (lambda () (parameterize ([current-invoker direct-invoker]) (thunk))) (format "~a: ~a" (page-title p) what)))
    (check-drawn "as it opens"
      (lambda ()
        (define hl (make-headless view #:width 900 #:height 700 #:theme default-theme))
        (headless-paint-all! hl)
        (for ([el (in-list (with-inner view))] #:when (element-focusable? el))
          (check-drawn (element-type-name (element-type el))
            (lambda ()
              (root-focus! (headless-root hl) el)
              (headless-key! hl 'down)
              (headless-key! hl #\a #:mods (list (shortcut-mod)))
              (headless-paint-all! hl))))))))

(test-case "no two pages have one id"
  (check-false (check-duplicates (map page-id gallery-pages))))

;; The gallery in an off-screen window. What it leaves for the host's next turn waits in a queue, which run! empties.
(define (in-window #:pages [pages gallery-pages])
  (define g (make-gallery #:pages pages))
  (define hl (make-headless (gallery-view g) #:width 1040 #:height 760 #:theme light-theme))
  (define queue '())
  (gallery-attach! g (headless-root hl) #:frame! (lambda () (headless-frame! hl)) #:soon (lambda (thunk) (set! queue (append queue (list thunk)))))
  (define (run!) (let loop () (unless (null? queue) (define t (car queue)) (set! queue (cdr queue)) (t) (loop))) (headless-frame! hl))
  (values g hl run!))
(define (try-page id #:checks [checks '()] #:exercise [x #f])
  (page id (symbol->string id) #:icon 'info #:about "" #:exercise x #:checks checks #:view (lambda () (column (button "One" #:key 'one)))))

(test-case "each page opens in the app, from the list of pages, and is kept"
  (define-values (g hl run!) (in-window))
  (focus-on! hl (part (gallery-view g) 'pages))
  (for ([p (in-list gallery-pages)])
    (headless-key! hl 'down)
    (check-eq? (gallery-current g) (page-id p))
    (check-equal? (said (gallery-view g) 'title) (page-title p)))
  (define last-page (gallery-page-element g))
  (headless-key! hl 'up) (headless-key! hl 'down)
  (check-eq? (gallery-page-element g) last-page))

(test-case "Return on the overview opens a page"
  (define-values (g hl run!) (in-window))
  (define l (part (gallery-view g) 'overview))
  (focus-on! hl l) (headless-key! hl 'home) (headless-key! hl 'enter)
  (check-eq? (gallery-current g) (page-id (car gallery-pages))))

(test-case "checking waits for the host's turn, and reports what fails and why"
  (define-values (g hl run!)
    (in-window #:pages (list (try-page 'good) (try-page 'bad #:checks (list (check "two is three" (lambda (hl el) (expect "two" 2 3))))))))
  ((gallery-action g 'check-all))
  (check-equal? (gallery-results g) (hasheq))
  (check-false (action-offered? (gallery-action g 'check-all)) "not twice at once")
  (run!)
  (check-equal? (map result-what (failures (hash-ref (gallery-results g) 'bad))) '("two is three"))
  (check-equal? (failures (hash-ref (gallery-results g) 'good)) '())
  (check-equal? (gallery-status g) "1 of 9 checks fail")
  (check-true (action-offered? (gallery-action g 'check-all))))

(test-case "an error in a page's own callback fails its check"
  (define p (page 'raises "Raises" #:icon 'info #:about "" #:view (lambda () (column (button "One" #:key 'one #:action (lambda () (error "no")))))
                  #:checks (list (check "a press" (lambda (hl el) (click! hl (part el 'one)))))))
  (check-equal? (map result-what (failures (run-checks p))) '("a press")))

(test-case "measuring works the page, notes its speed, and puts back the page and the focus"
  (define steps '())
  (define-values (g hl run!)
    (in-window #:pages (list (try-page 'a #:exercise (exercise "Count" (lambda (el r) (lambda (i) (set! steps (cons i steps)))))) (try-page 'still))))
  (define l (part (gallery-view g) 'overview))
  (focus-on! hl l)
  ((gallery-action g 'measure-all)) (run!)
  (check-true (> (length steps) 50))
  (check-equal? (hash-keys (gallery-speeds g)) '(a) "a page with nothing to measure has no speed")
  (check-true (speed? (hash-ref (gallery-speeds g) 'a)))
  (check-eq? (gallery-current g) 'overview)
  (check-eq? (root-focused (headless-root hl)) l))

(test-case "a page whose exercise raises stops the measuring and says so"
  (define-values (g hl run!) (in-window #:pages (list (try-page 'a #:exercise (exercise "Break" (lambda (el r) (lambda (i) (error "broken"))))))))
  ((gallery-action g 'measure-all)) (run!)
  (check-equal? (gallery-status g) "a stopped: broken")
  (check-true (action-offered? (gallery-action g 'measure-all))))

(test-case "the theme and the direction are the window's"
  (define-values (g hl run!) (in-window))
  (define c (part (gallery-view g) 'look))
  (click! hl c) (headless-key! hl 'down) (headless-key! hl 'down) (headless-key! hl 'enter)
  (check-false (choice-open? c))
  (check-eq? (element-theme (gallery-view g)) dark-theme)
  (check-eq? (gallery-theme g (make-system-look)) dark-theme "a chosen theme stays when the system's changes")
  (click! hl (part (gallery-view g) 'rtl))
  (check-eq? (property (gallery-page-element g) 'direction) 'rtl))

(test-case "the report says what fails"
  (define out (open-output-string))
  (check-true (report (list (try-page 'good)) out))
  (check-false (report (list (try-page 'bad #:checks (list (check "two is three" (lambda (hl el) (expect "two" 2 3)))))) out))
  (check-true (string-contains? (get-output-string out) "FAILS two is three")))
