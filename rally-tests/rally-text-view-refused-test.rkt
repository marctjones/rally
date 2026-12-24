#lang racket/base
;; An edit that the application does not store, or stores otherwise (rally #390).
(require rackunit "../rally/editor.rkt" "../rally/main.rkt" "../rally/test.rkt")

(define (caret-of view) (let-values ([(_anchor caret) (text-view-selection view)]) caret))
(define (view-of doc on-change)
  (define view (text-view doc #:on-change on-change))
  (define w (make-headless view #:width 200 #:height 100 #:theme light-theme))
  (root-focus! (headless-root w) view)
  (values view w))

(test-case "a refused character leaves the caret, and the next one can be typed"
  (define doc (signal (text-document "abc")))
  (define refuse? #t)
  (define-values (view w) (view-of doc (lambda (new _tr) (unless refuse? (signal-set! doc new)))))
  (text-view-select! view 1 3)
  (headless-key! w #\x)
  (check-equal? (editor-state-string (text-view-document view)) "abc")
  (check-equal? (call-with-values (lambda () (text-view-selection view)) list) '(1 3))
  (text-view-select! view 3 3)
  (headless-key! w #\x)
  (check-equal? (caret-of view) 3)
  (set! refuse? #f)
  (headless-key! w #\d)
  (check-equal? (editor-state-string (text-view-document view)) "abcd")
  (check-equal? (caret-of view) 4))

(test-case "a document of the application's own with the same text is the edit taken"
  (define doc (signal (text-document "abc")))
  (define-values (view w) (view-of doc (lambda (new _tr) (signal-set! doc (text-document (editor-state-string new))))))
  (text-view-select! view 1 1)
  (headless-key! w #\x)
  (check-equal? (editor-state-string (text-view-document view)) "axbc")
  (check-equal? (caret-of view) 2))
