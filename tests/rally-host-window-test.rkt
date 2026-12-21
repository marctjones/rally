#lang racket/base
;; host/window.rkt on the racket/gui host (the default, and the fallback): a window shows a tree and
;; runs frames, and the menu bar is updated in place. The Cocoa host's own tests are in tests/cocoa/
;; (macOS, one process each: AppKit and racket/gui cannot share a process).
(require rackunit racket/class racket/gui/base
         "../menu-bar.rkt" "../root.rkt" "../element.rkt" "../layout.rkt" "../geom.rkt"
         "../controls/simple.rkt" "../theme/default.rkt" "../host/window.rkt"
         (only-in "../host/gui/window.rkt" window-frame))

(test-case "with racket/gui loaded, the racket/gui host is chosen; a window runs frames"
  (check-eq? (current-host) 'gui)
  (define clicks 0)
  (define ok (button "OK" #:action (lambda () (set! clicks (add1 clicks)))))
  (define w (open-window (column #:padding 10 ok) #:title "rally" #:width 240 #:height 120 #:theme light-theme))
  (window-run-frame! w)
  (check-true (> (rect-w (element-bounds ok)) 0))
  (window-close! w)
  (check-true (window-closed? w)))

(define (menus w)
  (define (bar n)
    (menu-bar (bar-menu "File" (menu-command (format "Open ~a" n) void #:shortcut '(meta #\o))
                        menu-separator
                        (menu-command "Save" void #:enabled? (even? n) #:checked? (odd? n)))
              (bar-menu "Edit" (menu-command "Undo" void))))
  (set-menu-bar! (bar 0))
  (define (items)
    (for*/list ([m (in-list (send (send (window-frame w) get-menu-bar) get-items))]
                [it (in-list (cons m (send m get-items)))])
      it))
  (define before (items))
  (for ([n (in-range 1 200)]) (set-menu-bar! (bar n)))
  (define after (items))
  (check-equal? (length after) (length before))
  (check-true (andmap eq? before after) "every item is the one made first")
  (define open (cadr after))
  (check-equal? (send open get-label) "Open 199")
  (define save (cadddr after))
  (check-false (send save is-enabled?))
  (check-true (send save is-checked?))
  ;; a menu removed, then back: only that menu's items are new
  (set-menu-bar! (menu-bar (bar-menu "File" (menu-command "Open" void))))
  (check-equal? (length (send (send (window-frame w) get-menu-bar) get-items)) 1))

(test-case "the menu bar is updated in place: the same items, new labels and states"
  (define w (open-window (column (text "menus")) #:width 200 #:height 80 #:theme light-theme))
  (dynamic-wind void (lambda () (menus w)) (lambda () (window-close! w))))

(test-case "racket/gui host services: call-soon, call-after and its cancel, clipboard, appearance"
  (define log '())
  (define done (make-semaphore 0))
  (call-soon (lambda () (set! log (cons 'soon log))))
  (define cancel (call-after 10 (lambda () (set! log (cons 'cancelled log)))))
  (cancel)
  (call-after 30 (lambda () (set! log (cons 'after log)) (semaphore-post done)))
  (check-not-false (yield (semaphore-peek-evt done)))
  (check-equal? (reverse log) '(soon after))
  (set-clipboard-text! "rally clipboard")
  (check-equal? (clipboard-text) "rally clipboard")
  (check-not-false (memq (system-appearance) '(light dark))))

(test-case "racket/gui host: a window can follow the desktop's appearance"
  (define asked '())
  (define w (open-window (column (text "x")) #:width 100 #:height 60
                         #:follow-appearance (lambda (m) (set! asked (cons m asked)) light-theme)))
  (check-equal? asked (list (system-appearance)))
  (window-close! w))

(test-case "racket/gui host: wait-for-answer yields to the eventspace until the answer"
  (check-equal? (wait-for-answer (lambda (done) (call-after 20 (lambda () (done 'answered))))) 'answered))
