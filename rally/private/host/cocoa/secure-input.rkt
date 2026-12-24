#lang racket/base
;; When secure event input is on (layer 3; rally #222). While it is, the keys go to the application with the keyboard and
;; no other program can watch them. It holds for the whole Mac: left on behind another application it stops that one's
;; shortcuts and typing tools. So it is on only while a password field has the focus in the key window of the active
;; application, and AppKit's own word that this has ended turns it off, not an event that waits its turn in the driver.
;; The system counts how often it was turned on, so this turns it on at most once before it turns it off.
;; When the process ends, however it does, the system turns it off (CarbonEventsCore.h, EnableSecureEventInput).
;;
;;   (make-secure-input enable! disable!)   the system's two calls, or a test's stand-ins for them
;;   (secure-input-wanted! s w on?)   whether a password field has the focus in window w; the window that closes: #f
;;   (secure-input-key! s w on?)      whether w is the key window
;;   (secure-input-active! s on?)     whether the application is the active one
;;   (secure-input-off! s)            off, and nothing is wanted: the program's custodian shuts down
;;   (secure-input-on? s)
;;
;; It knows nothing of AppKit, so it is tested on every OS (rally-tests/rally-secure-input-test.rkt).
(require racket/contract/base ffi/unsafe/atomic)
(provide (contract-out
          [make-secure-input (-> (-> any) (-> any) secure-input?)]
          [secure-input? (-> any/c boolean?)]
          [secure-input-wanted! (-> secure-input? any/c boolean? void?)]
          [secure-input-key! (-> secure-input? any/c boolean? void?)]
          [secure-input-active! (-> secure-input? boolean? void?)]
          [secure-input-off! (-> secure-input? void?)]
          [secure-input-on? (-> secure-input? boolean?)]))

;; wanted: the windows with a password field that has the focus; key: the key window, or #f
(struct secure-input (enable! disable! [wanted #:mutable] [key #:mutable] [active? #:mutable] [on? #:mutable]))
(define (make-secure-input enable! disable!) (secure-input enable! disable! '() #f #f #f))

;; Atomic: AppKit's callbacks and the driver's thread both come here.
(define (change! s set)
  (call-as-atomic
   (lambda ()
     (set)
     (define on? (and (secure-input-active? s) (secure-input-key s) (memq (secure-input-key s) (secure-input-wanted s)) #t))
     (unless (eq? on? (secure-input-on? s))
       (set-secure-input-on?! s on?)
       (if on? ((secure-input-enable! s)) ((secure-input-disable! s))))
     (void))))

(define (secure-input-wanted! s w on?)
  (change! s (lambda ()
               (define others (remq w (secure-input-wanted s)))
               (set-secure-input-wanted! s (if on? (cons w others) others)))))
;; One window becomes the key one before or after another says that it is not any more.
(define (secure-input-key! s w on?)
  (change! s (lambda ()
               (cond [on? (set-secure-input-key! s w)]
                     [(eq? w (secure-input-key s)) (set-secure-input-key! s #f)]))))
(define (secure-input-active! s on?) (change! s (lambda () (set-secure-input-active?! s on?))))
(define (secure-input-off! s) (change! s (lambda () (set-secure-input-wanted! s '()))))
