#lang racket/base
;; What was cut and copied before (layer 1; rally #691), for a key profile with keys that paste an earlier one, or cut
;; more and more of a line. It is in this program's memory alone, and only while the profile in use has such a key: clearing the
;; clipboard does not reach it, so nothing is kept that nobody asked for. A password is never copied, so it does not get here
;; (line-editing.rkt).
;;
;;   (keep-cut! st)        a styled text that was cut or copied is the newest
;;   (extend-cut! st where)  cut right after the newest: it goes on it, 'before or 'after. -> all of it, a styled text
;;   (earlier-cut i)       the i-th, the newest 0, going round; #f when there is none
;;   (cut-history-length)
(require racket/list "../base/contract.rkt" (only-in "../base/text-lib.rkt" styled-text? styled-text-join) "signal.rkt" "key-profile.rkt")
(provide (contract-out
          [keep-cut! (-> styled-text? void?)]
          [extend-cut! (-> styled-text? (or/c 'before 'after) styled-text?)]
          [earlier-cut (-> exact-nonnegative-integer? (or/c #f styled-text?))]
          [cut-history-length (-> exact-nonnegative-integer?)]))

(define most 60)
(define kept '())     ; the newest first
;; #t from the first cut on; it all goes as soon as the profile in use has no such key
(define watching? #f)
(define wanted?
  (computed (lambda () (for/or ([c (in-hash-values (default-text-keymap))]) (and (memq c '(paste-earlier cut-to-line-end cut-word-forward cut-word-back)) #t)))))
(define (watch!)
  (unless watching?
    (set! watching? #t)
    (signal-observe! wanted? (lambda (yes?) (unless yes? (set! kept '()))))))
(define (kept-now) (if (signal-peek wanted?) kept '()))
(define (keep! all)
  (when (signal-peek wanted?)
    (watch!)
    (set! kept (if (> (length all) most) (take all most) all))))
(define (keep-cut! st)
  (keep! (cons st (kept-now))))
(define (extend-cut! st where)
  (define before (kept-now))
  (define whole (cond [(null? before) st]
                      [else (styled-text-join (if (eq? where 'before) (list st (car before)) (list (car before) st)) "")]))
  (keep! (cons whole (if (null? before) '() (cdr before))))
  whole)
(define (earlier-cut i) (let ([all (kept-now)]) (and (pair? all) (list-ref all (modulo i (length all))))))
(define (cut-history-length) (length (kept-now)))
