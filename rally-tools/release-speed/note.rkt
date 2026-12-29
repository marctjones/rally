#lang racket/base
;; note.rkt LINES: a text of so many lines, the caret at its start, for keys.rkt
(require racket/string "api-note.rkt")
(define line "The tenant shall keep the premises in good repair and order now.")
(define d (signal (text-document (string-join (for/list ([i (string->number (vector-ref (current-command-line-arguments) 0))]) line) "\n")) #:equal? eq?))
(define v (text-view d #:name "Text" #:grow 1 #:on-change (lambda (new _tr) (signal-set! d new))))
(define w (open-window v #:title "Note" #:width 1000 #:height 700))
(void (call-after 300 (lambda () (text-view-select! v 0 0) (root-focus! (window-root w) v))))
(wait-for-windows)
