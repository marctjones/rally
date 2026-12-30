#lang racket/base
;; long.rkt MB: a long formatted text with lists, about 590,000 letters, and MB of small things beside it, as a program holds that has a large
;; document open. The window comes first and the document is opened in it a second later. Prints "open" with what is in use then, for pauses.sh.
(require racket/list racket/string "../rally/main.rkt" "../rally/editor.rkt" "../rally/print.rkt" (only-in "../rally/private/runtime/root.rkt" root-focus!))
(define MB (string->number (vector-ref (current-command-line-arguments) 0)))
(define words (string-split "the rows of a table and the lines of a paragraph are laid out only where a person can see them so a long text opens at once"))
(define (some from n) (string-join (for/list ([i (in-range from (+ from n))]) (list-ref words (modulo i (length words))))))
(define pages (page-setup #:paper (quote letter) #:margins 72))
(define (make)
  (define ps (for/list ([i 3000]) (some (* 7 i) 45)))
  (define d (text-document (string-append (string-join ps "\n") "\n") #:extensions (list (rich-text-extension))))
  (define steps
    (append* (for/fold ([l '()] [at 0] #:result (reverse l)) ([p ps] [i (in-naturals)])
               (define end (+ at (string-length p)))
               (values (cons (append (list (property-step at (+ at 30) 'bold #t) (property-step end (add1 end) 'space-after 8))
                                     (if (< (modulo i 5) 3) (list (property-step end (add1 end) 'list-level 1) (property-step end (add1 end) 'list-marker 'decimal)) '())) l)
                       (add1 end)))))
  (apply-transaction d (rich-text-transaction d (rich-text-change (changes-empty (editor-state-length d)) steps) #f)))
;; about 100 bytes a piece: a hash's entry would do as well, but its table would be one large thing
(define (beside) (for/list ([i (in-range (* MB 10000))]) (vector i (number->string i) (list i i))))
;; what a program does with each letter: here it counts the words, for a status bar
(define words-now 0)
(define (count! s) (set! words-now (for/fold ([n 0] [in? #f] #:result n) ([c (in-string (editor-state-string s))]) (define word? (not (char-whitespace? c))) (values (if (and word? (not in?)) (add1 n) n) word?))))
(define d (signal (text-document "" #:extensions (list (rich-text-extension))) #:equal? eq?))
(define v (text-view d #:name "Text" #:grow 1 #:styled? #t #:pages pages #:on-change (lambda (new _tr) (eprintf "change\n") (signal-set! d new) (count! new))))
(define w (open-window v #:title "Long" #:width 1000 #:height 700))
(define kept #f)
(define go (vector-ref (current-command-line-arguments) 1))
(void (call-after 14000 (lambda ()
  (set! kept (beside)) (signal-set! d (make)) (text-view-select! v 0 0) (root-focus! (window-root w) v)
  (call-after (string->number (vector-ref (current-command-line-arguments) 2)) (lambda () (call-with-output-file go void) (eprintf "open ~a MB\n" (quotient (current-memory-use) 1000000)))))))
(define gaps (thread (lambda () (let loop ([at (current-inexact-milliseconds)]) (sleep 0.01) (define now (current-inexact-milliseconds)) (when (> (- now at) 80) (eprintf "STALL in Racket ~a ms\n" (round (- now at)))) (loop now)))))
(wait-for-windows)
(when (void? kept) (display kept))
