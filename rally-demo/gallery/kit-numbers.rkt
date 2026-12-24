#lang racket/base
;; The gallery's page of rally-kit's numbers and keys: charts and a shortcut recorder (rally #244, #245).
(require racket/contract/base racket/list
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/main.rkt" "../../rally/element.rkt" "../../rally-kit/main.rkt"
         (only-in "../../rally/test.rkt" headless-frame! headless-key! headless-root))
(provide (contract-out [kit-number-pages (listof page?)]))

(define charts
  (example
   (define week '(("Mon" . 3) ("Tue" . 5) ("Wed" . 2) ("Thu" . 8) ("Fri" . 6)))
   (column #:gap 10 #:align 'start
           (chart week #:key 'bars #:name "Letters sent" #:height 150)
           (chart week #:name "Letters received" #:kind 'line #:height 150)
           (row #:gap 12 #:align 'center
                (sparkline (map cdr week) #:key 'spark #:name "This week")
                (progress-ring 0.4 #:key 'ring #:name "Copying")))))

(define keys
  (example
   (define save (signal #f))
   (column #:gap 10 #:align 'start
           (shortcut-recorder #:key 'recorder #:name "Save" #:value save
                              #:on-change (lambda (spec) (signal-set! save spec)))
           (button "Forget it" #:key 'forget #:action (lambda () (signal-set! save #f))))))

(define entries
  (list (list 'charts "Charts" "Bars, a line, a sparkline and a ring. A screen reader says their numbers." charts)
        (list 'keys "Shortcut recorder" "Press it, then the keys. Escape leaves what there was, and Tab goes on." keys)))

(define (show! hl el id) (show-example! hl el entries id))

(define numbers-page
  (page 'kit-numbers "Kit: numbers and keys" #:icon 'search #:about "Charts and a shortcut recorder, from rally-kit, with their code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "a chart, a sparkline and a ring say their numbers"
                (lambda (hl el)
                  (define x (show! hl el 'charts))
                  (expect "bars" (property (part x 'bars) 'name) "Letters sent: Mon 3, Tue 5, Wed 2, Thu 8, Fri 6")
                  (expect "a ring" (property (part x 'ring) 'name) "Copying: 40%")))
         (check "a recorder takes a shortcut, Escape leaves it, and Tab leaves the recorder"
                (lambda (hl el)
                  (define x (show! hl el 'keys))
                  (define recorder (part x 'recorder))
                  (click! hl recorder) (headless-key! hl 'f5) (headless-frame! hl)
                  (expect "recorded" (button-text recorder) "F5")
                  (click! hl recorder) (headless-key! hl 'escape) (headless-frame! hl)
                  (expect "left as it was" (button-text recorder) "F5")
                  (click! hl recorder) (headless-key! hl 'tab) (headless-frame! hl)
                  (expect "gone on" (root-focused (headless-root hl)) (part x 'forget))))
         (example-code-check entries))))

(define kit-number-pages (list numbers-page))
