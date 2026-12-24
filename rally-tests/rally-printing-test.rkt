#lang racket/base
;; A tree as pages (pages.rkt), as a PDF (print-page.rkt), and the print dialog on the headless host (windows/print.rkt); #283.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list racket/match "../rally/private/windows/pages.rkt" "../rally/private/drawing/print-page.rkt" "../rally/private/windows/print.rkt" "../rally/private/windows/window.rkt" "../rally/private/mechanisms/layout.rkt"
         "../rally/private/elements/text.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) "../rally/private/drawing/shaped-text.rkt")

(define (paper lines) (apply column (for/list ([i (in-range lines)]) (text (format "line ~a" i)))))
;; the texts a page draws, in order
(define (texts-of page)
  (define g (make-gfx (print-page-width page) (print-page-height page) 1))
  ((print-page-draw page) g)
  (let loop ([ops (recorded g)])
    (append-map (match-lambda
                  [(vector 'text shaped _ ...) (map styled-run-text (shaped-text-runs shaped))]
                  [(vector 'translate _ _ inner) (loop inner)]
                  [(vector 'clip _ _ _ _ inner) (loop inner)]
                  [(vector 'opacity _ _ _ _ _ inner) (loop inner)]
                  [_ '()])
                ops)))

(test-case "every line is on one page, in order"
  (define pages (paginate (paper 200) #:paper 'a4))
  (check-true (> (length pages) 1))
  (check-equal? (append-map texts-of pages) (for/list ([i 200]) (format "line ~a" i))))

(test-case "a short tree is one page of the paper asked for, and so is an empty one"
  (define pages (paginate (paper 1) #:paper '(300 . 200)))
  (check-equal? (map (lambda (p) (cons (print-page-width p) (print-page-height p))) pages) '((300 . 200)))
  (check-equal? (length (paginate (column))) 1))

(test-case "a header and a footer are given the page and the count"
  (define pages (paginate (paper 200) #:paper 'a5 #:header (lambda (n count) (and (= n 1) (text "Title")))
                          #:footer (lambda (n count) (text (format "~a/~a" n count)))))
  (check-not-false (member "Title" (texts-of (first pages))))
  (check-false (member "Title" (texts-of (second pages))))
  (check-not-false (member (format "2/~a" (length pages)) (texts-of (second pages)))))

(test-case "margins that leave no room are an error"
  (check-exn #rx"no room" (lambda () (paginate (paper 1) #:paper '(100 . 100) #:margins 50))))

(test-case "pages of two sizes make one PDF"
  (check-regexp-match #rx#"^%PDF" (pages->pdf (append (paginate (paper 1) #:paper 'a4) (paginate (paper 1) #:paper '(300 . 200))))))

(test-case "the dialog's answer comes back"
  (define w (open-window (text "a window")))
  (define pages (paginate (paper 1)))
  (define said '())
  (define (ask) (check-true (print-pages! w pages #:title "Report" #:then (lambda (printed?) (set! said (cons printed? said))))))
  (define (turns) (for ([_ 4]) (run-host-step!)))
  (turns)
  (ask) (turns)
  (define asked #f)
  (parameterize ([current-print-answer (lambda (title pages) (set! asked (list title (length pages))) #t)]) (ask) (turns))
  (check-equal? said '(#t #f))
  (check-equal? asked '("Report" 1))
  (window-close! w)
  (check-exn exn:fail:contract? (lambda () (print-pages! w pages))))
