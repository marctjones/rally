#lang racket/base
;; a grid of 100,000 rows that is scrolled to its end after half a second, in jumps of 12,800 pixels (#:dy counts steps of 16), so each shows new rows
(require "api-grid.rkt")
(define g (grid-view #:source (grid-source #:rows (lambda () 100000) #:columns (lambda () 24) #:cell (lambda (r c) (format "~a" (+ (* 24 r) c))))
                          #:name "Cells" #:column-width 60 #:grow 1))
(define w (open-window g #:title "Grid" #:width 1200 #:height 900))
(define r (window-root w))
(define (again i) (when (< i 250) (root-pointer! r 'wheel 600 400 #:phase 'changed #:dy 800) (call-after 5 (lambda () (again (add1 i))))))
(void (call-after 500 (lambda () (again 0))))
(wait-for-windows)
