#lang racket/base
;; What the root holds of an element that leaves its tree (rally #157): the focus, the hover and the
;; pointer capture are let go, whichever container took the element out.
(module+ test
  (require rackunit "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/tree/signal.rkt" "../rally/private/runtime/root.rkt" "../rally/private/host/headless.rkt"
           "../rally/private/elements/text-field.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/signal-view.rkt"
           "../rally/private/description/describe.rkt" "../rally/private/description/description-view.rkt" "../rally/private/theme/default.rkt")

  (define (find top pred) (findf* pred (cons top (element-descendants top))))
  (define (findf* pred els) (for/first ([e (in-list els)] #:when (pred e)) e))
  (define (field? e) (eq? (element-type e) text-field-type))

  ;; el, focused in a window of its own, is taken out by (change!)
  (define (check-let-go top change!)
    (define s (make-headless top #:theme light-theme))
    (define r (headless-root s))
    (headless-frame! s)
    (define old (find top field?))
    (root-focus! r old)
    (check-eq? (root-focused r) old)
    (change!)
    (headless-frame! s)
    (check-false (element-root-of old) "it left the tree")
    (check-false (root-focused r))
    (check-false (has-state? old 'focused))
    (check-false (root-caret-rect r))
    (check-false (root-text-input! r 'commit "x") "nothing takes the text")
    ;; Tab starts over in the tree that is there
    (root-key! r 'key-down 'tab)
    (check-pred element? (root-focused r)))

  (test-case "signal-view"
    (define mode (signal 'edit))
    (check-let-go (column (signal-view mode (lambda (m) (if (eq? m 'edit) (text-field) (button "Edit")))) (button "Other"))
                  (lambda () (signal-set! mode 'view))))

  (test-case "keyed-view"
    (define names (signal '("a" "b")))
    (check-let-go (column (keyed-view names (lambda (n) (text-field #:key n)) #:key values) (button "Other"))
                  (lambda () (signal-set! names '("b")))))

  (test-case "data-view: a description without the field"
    (define v (signal (column/data (field/data #:key 'name) (button/data "Save" #:key 'save))))
    (check-let-go (description-view v #:on-event void)
                  (lambda () (signal-set! v (column/data (button/data "Save" #:key 'save))))))

  (test-case "an element taken out and put back before the frame keeps the focus"
    (define f (text-field))
    (define a (column f)) (define b (column))
    (define s (make-headless (column a b) #:theme light-theme))
    (define r (headless-root s))
    (headless-frame! s)
    (root-focus! r f)
    (remove-child! a f)
    (check-false (root-focused r) "not in the tree now")
    (append-child! b f)
    (headless-frame! s)
    (check-eq? (root-focused r) f)
    (check-true (has-state? f 'focused)))

  (test-case "an element focused before the frame that adds it (rally #166)"
    (define a (text-field)) (define b (text-field)) (define c (text-field))
    (define shown (signal a))
    (define s (make-headless (column (signal-view shown values)) #:theme light-theme))
    (define r (headless-root s))
    (define (typed! ch) (root-key! r 'key-down ch))
    (root-focus! r a)
    (signal-set! shown b)
    (root-focus! r b)
    (check-false (element-root-of b) "not there yet")
    (check-eq? (root-focused r) b)
    (check-false (has-state? a 'focused))
    (typed! #\x)
    (headless-frame! s)
    (check-eq? (root-focused r) b "there now, with the focus")
    (typed! #\y)
    (check-equal? (text-field-value b) "xy" "no key was lost")
    ;; back to one that was shown before, and has left
    (signal-set! shown a) (root-focus! r a) (headless-frame! s)
    (check-eq? (root-focused r) a)
    ;; it has left, the frame has not run, and it is asked for again
    (signal-set! shown b) (headless-frame! s)
    (root-focus! r b) (signal-set! shown a) (signal-set! shown b) (root-focus! r b) (headless-frame! s)
    (check-eq? (root-focused r) b)
    ;; one the frame does not add is let go
    (root-focus! r c)
    (headless-frame! s)
    (check-false (root-focused r))
    (check-false (has-state? c 'focused)))

  (test-case "the hover and the capture"
    (define clicked 0)
    (define b (button "Go" #:action (lambda _ (set! clicked (add1 clicked)))))
    (define top (column b))
    (define s (make-headless top #:theme light-theme))
    (define r (headless-root s))
    (headless-frame! s)
    (root-pointer! r 'pointer-move 5 5)
    (root-pointer! r 'pointer-down 5 5)
    (check-pred element? (root-hovered r))
    (remove-child! top b)
    (check-false (root-hovered r))
    (headless-frame! s)
    (root-pointer! r 'pointer-up 5 5)
    (check-equal? clicked 0)
    (check-equal? (for*/list ([e (in-list (cons b (element-descendants b)))]
                              [st (in-list '(hover pressed focused))] #:when (has-state? e st)) st)
                  '())))
(module+ test
  (require (only-in "../rally/private/elements/text-view.rkt" text-view text-document) (only-in "../rally/private/drawing/theme.rkt" make-theme theme-color theme-colors))
  (test-case "a text with the focus that another one takes the place of is not measured any more, where it has only the bare theme (#715)"
    (define own (make-theme #:colors (hash-set (theme-colors light-theme) 'mine (theme-color light-theme 'accent))))
    (define which (signal 0))
    (define (note i) (text-view (text-document (if (= i 0) "one" "two")) #:name (format "Note ~a" i) #:border 'mine #:height 84))
    (define first-note (note 0))
    (define hl (make-headless (column (signal-view which (lambda (i) (if (= i 0) first-note (note i))))) #:width 300 #:height 120 #:theme own))
    (root-focus! (headless-root hl) first-note)
    (headless-key! hl #\x)
    (signal-set! which 1)
    (check-not-exn (lambda () (headless-frame! hl)))
    (check-false (eq? (root-focused (headless-root hl)) first-note))))
