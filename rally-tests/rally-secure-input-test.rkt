#lang racket/base
;; Secure input for passwords (rally #222): on while a password field has the focus in the key window of the active
;; application, and off again whichever way that ends. The system's two calls are stand-ins here, so nothing is turned on
;; and it runs on every OS: host/cocoa/secure-input.rkt by itself, then under the driver.
(require rackunit
         "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/controls/simple.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/host/cocoa/secure-input.rkt" "../rally/private/host/native/backend.rkt" "../rally/private/host/native/driver.rkt" "../rally/private/host/native/test-backend.rkt")

;; The system's count, which must be 0 or 1: what it is now is (count).
(define (stand-in)
  (define n 0)
  (define (by d) (lambda () (set! n (+ n d)) (check-true (<= 0 n 1) (format "the system's count is ~a" n))))
  (values (make-secure-input (by 1) (by -1)) (lambda () n)))

(test-case "on for a wanted key window of the active application only"
  (define-values (s count) (stand-in))
  (secure-input-wanted! s 'a #t) (check-equal? (count) 0)
  (secure-input-key! s 'a #t) (check-equal? (count) 0 "the application is not the active one")
  (secure-input-active! s #t) (check-equal? (count) 1)
  (secure-input-wanted! s 'a #t) (secure-input-active! s #t) (check-equal? (count) 1 "said again")
  (secure-input-active! s #f) (check-equal? (count) 0)
  (secure-input-active! s #t) (check-equal? (count) 1)
  ;; the next window becomes key before the first says that it is not
  (secure-input-key! s 'b #t) (check-equal? (count) 0)
  (secure-input-key! s 'a #f) (check-equal? (count) 0)
  (secure-input-key! s 'b #f) (secure-input-key! s 'a #t) (check-equal? (count) 1)
  (secure-input-off! s) (check-equal? (count) 0)
  (check-false (secure-input-on? s)))

(test-case "whatever comes in whatever order, the count is right"
  (define-values (s count) (stand-in))
  (define-values (wanted key active?) (values (make-hasheq) #f #f))
  (for ([_ 5000])
    (define w (list-ref '(a b c) (random 3))) (define on? (zero? (random 2)))
    (case (random 3)
      [(0) (secure-input-wanted! s w on?) (hash-set! wanted w on?)]
      [(1) (secure-input-key! s w on?) (cond [on? (set! key w)] [(eq? key w) (set! key #f)])]
      [(2) (secure-input-active! s on?) (set! active? on?)])
    (check-equal? (count) (if (and active? key (hash-ref wanted key #f)) 1 0))))

;; A window with a password field, a plain one and a button, the key window of the active application.
(define (fixture)
  (define-values (s count) (stand-in))
  (define-values (b ctl) (make-test-backend #:secure-input! (lambda (h on?) (secure-input-wanted! s h on?))))
  (define secret (text-field "" #:obscured? #t))
  (define plain (text-field ""))
  (define nw (open-native-window b (column #:padding 8 #:gap 8 secret plain (button "OK")) #:width 300 #:height 200 #:theme light-theme))
  (secure-input-active! s #t)
  (secure-input-key! s (native-window-handle nw) #t)
  (drain! b)
  (values b ctl nw secret plain count))
(define (drain! b) (native-host-step! b #:timeout 0) (native-host-step! b #:timeout 0))
(define (focus! nw el) (root-focus! (native-window-root nw) el))

(test-case "it follows the focus, and is on before the next key"
  (define-values (b ctl nw secret plain count) (fixture))
  (define h (native-window-handle nw))
  (check-equal? (count) 0)
  (focus! nw secret) (native-host-step! b #:timeout 0)
  (check-equal? (count) 1)
  (ctl 'post! (host-key h 'key-down 'tab '() #f)) (native-host-step! b #:timeout 0)
  (check-true (has-state? plain 'focused))
  (check-equal? (count) 0 "Tab left the field")
  (ctl 'post! (host-key h 'key-down 'tab '(shift) #f)) (native-host-step! b #:timeout 0)
  (check-equal? (count) 1)
  (set-property! secret 'obscured? #f) (drain! b)
  (check-equal? (count) 0 "the password is shown")
  (set-property! secret 'obscured? #t) (drain! b)
  (check-equal? (count) 1)
  (native-window-close! nw)
  (check-equal? (count) 0 "its window closed"))

(test-case "a loop that an error or a break ends leaves it off, and one that goes on turns it on again"
  (define-values (b ctl nw secret plain count) (fixture))
  (focus! nw secret) (drain! b)
  (check-equal? (count) 1)
  (for ([how (in-list (list (lambda () (error "the program failed")) (lambda () (break-thread (current-thread)) (sleep 0))))])
    (with-handlers ([void void]) (native-host-run! b #:until (lambda () (check-equal? (count) 1) (how) #f)))
    (check-equal? (count) 0)
    (drain! b)
    (check-equal? (count) 1))
  (native-window-close! nw)
  (check-equal? (count) 0))
