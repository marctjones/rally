#lang racket/base
;; a small window: a form of 12 rows and a list
(require "api-small.rkt")
(void (open-window #:title "Start" #:width 800 #:height 600
       (row #:padding 10 #:gap 12 #:align 'stretch
            (apply column #:gap 4 #:align 'start
                   (for/list ([i 12]) (row #:gap 8 (text (format "Setting ~a" i) #:width 100) (text-field #:value "a value" #:width 200) (checkbox "On"))))
            (list-view #:source (list-source (for/list ([i 1000]) (format "Row ~a" i))) #:name "Rows" #:grow 1))))
(wait-for-windows)
