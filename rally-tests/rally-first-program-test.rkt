#lang racket/base
;; What tripped the authors of first programs, who had only the manual (rally #674): an error names what was wrong in the program, and a test
;; can take a picture of a window.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit
         "../rally/main.rkt" "../rally/draw.rkt" "../rally/editor.rkt" "../rally/element.rkt" "../rally/system.rkt" "../rally/test.rkt" "../rally/text.rkt")

(define (message-of thunk) (with-handlers ([exn:fail? exn-message]) (thunk) "no error"))

(test-case "a colour that the theme lacks is told by element, option and name"
  (define (shown el) (message-of (lambda () (make-headless (column el) #:theme light-theme))))
  (define said (shown (text "Hi" #:foreground 'eror)))
  (check-regexp-match #rx"^text: the theme has no colour of this name; did you mean 'error[?]" said)
  (check-regexp-match #rx"option: #:foreground" said)
  (check-regexp-match #rx"colours it has: .*accent.*text-2" said)
  (check-regexp-match #rx"^button: .*option: #:background" (shown (button "Save" #:background 'dangerous)))
  (check-equal? (shown (text "Hi" #:foreground 'error)) "no error")
  (check-equal? (shown (text "Hi" #:foreground "#123456")) "no error"))

(test-case "the colours that the manual lists are in each of Rally's themes"
  (for ([t (list light-theme dark-theme high-contrast-theme)]
        [role '(text text-2 text-disabled window surface stroke divider accent on-accent accent-text success caution error selection on-selection match)])
    (check-true (hash-has-key? (theme-colors t) role) (format "~a" role))))

(test-case "a role that no element has is answered with the nearest and with those there are"
  (define h (make-headless (column (text "x")) #:theme light-theme))
  (define said (message-of (lambda () (find-all h #:role 'progress-indicator))))
  (check-regexp-match #rx"did you mean 'progress[?]" said)
  (check-regexp-match #rx"one of .*text-input" said)
  (check-equal? (find-all h #:role 'button) '())
  (check-equal? (length (find-all h #:role #f #:name "x")) 1))

(test-case "a picture of an open window shows what has changed"
  (define shown (signal "before"))
  (define w (open-window (column (text shown)) #:title "A" #:width 120 #:height 60))
  (define before (headless-picture w))
  (define-values (wide high) (picture-size before))
  (check-equal? (list wide high) '(120 60))
  (check-equal? (write-picture before) (write-picture (headless-picture w)))
  (signal-set! shown "after")
  (check-not-equal? (write-picture before) (write-picture (headless-picture w)))
  (window-close! w)
  (check-exn exn:fail:contract? (lambda () (headless-picture w))))

(test-case "what was in a window that is closed can be shown in another"
  (define area (text-area "tea\nand more tea" #:decorations (search-source (text-search "tea"))))
  (define tree (column area))
  (define w (open-window tree #:width 200 #:height 100))
  (headless-picture w)
  (window-close! w)
  (when (element-parent tree) (remove-child! (element-parent tree) tree))
  (define again (make-headless tree #:width 200 #:height 100 #:theme light-theme))
  (define fresh (make-headless (column (text-area "tea\nand more tea" #:decorations (search-source (text-search "tea")))) #:width 200 #:height 100 #:theme light-theme))
  (check-equal? (write-picture (headless-picture again)) (write-picture (headless-picture fresh))))
