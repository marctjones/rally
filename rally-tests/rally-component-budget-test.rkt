#lang racket/base
;; What each control may cost (rally #429), in what is counted and not in time, so that a busy machine changes nothing: the
;; elements it is made of, what is allocated to make and show it and to change it, and what Racket holds for it. A budget is
;; the figure saved in rally-tools/component-bench.rktd and a quarter more. rally-tools/component-bench.rkt says what each figure is, and
;; gives the times.
;; Fonts and compiled code differ from one kind of machine to another, and what is allocated with them. So the budgets hold on the kind
;; that the figures are of, and on another only the elements are counted.
;; If one fails, look for what the control has begun to do before the figures are saved again (--save), and say in the commit
;; why they are higher. With RALLY_BUDGETS set, the test prints what each control used.
(require rackunit racket/file racket/list racket/runtime-path "../rally-tools/component-bench.rkt")
(define-runtime-path manuals "../rally/scribblings")

(define saved (saved-figures))
(define here? (equal? this-machine (saved-machine)))
(define-check (check-budget name what v old)
  (define most (+ (* 1.25 old) 1))     ; and one more, for figures near nothing
  (when (getenv "RALLY_BUDGETS") (printf "~a, ~a: ~a of ~a\n" name what v most))
  (unless (<= v most) (fail-check (format "~a, ~a: ~a, and the budget is ~a" name what v most))))

(for ([name (in-list control-names)])
  (test-case (format "what a ~a costs" name)
    (define old (hash-ref saved name #f))
    (check-not-false old "it has no saved figures: racket rally-tools/component-bench.rkt --save --only its name")
    (when old
      (cond
        [here? (define figures (measure-control name))
               (for ([what (in-list counted)]) (check-budget name what (hash-ref figures what) (hash-ref old what)))]
        [else (check-budget name 'elements (control-elements name) (hash-ref old 'elements))]))))

(test-case "every control in the manual has figures, or a reason why not"
  (define named
    (remove-duplicates
     (for*/list ([file (in-directory manuals)] #:when (regexp-match? #rx"[.]scrbl$" (path->string file))
                 [m (in-list (regexp-match* #px"@constructor-entry\\[\\([a-z/-]+ ([a-z-]+)\\)" (file->string file) #:match-select cadr))])
       (string->symbol m))))
  (check-true (> (length named) 30) "the manual's controls are found")
  (check-equal? (filter (lambda (name) (not (or (memq name control-names) (hash-has-key? left-out name)))) named) '()))
