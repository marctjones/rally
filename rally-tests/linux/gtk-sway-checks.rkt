#lang racket/base
;; The GTK host on a Wayland compositor that can be told what to do (sway.rkt): what needs a pointer, or a display that
;; changes, and what headless Weston cannot give. Run by rally-tools/gtk-host-checks.sh. Without sway it is skipped.
(require rackunit racket/math racket/runtime-path racket/system compiler/find-exe
         "sway.rkt" "../missing.rkt" "../../rally/private/host/native/driver.rkt" "../../rally/private/host/gtk/backend.rkt" "../../rally/private/runtime/root.rkt" "../../rally/private/base/geom.rkt" "../../rally/private/tree/drag.rkt"
         "../../rally/private/tree/element-author.rkt" "../../rally/private/mechanisms/layout.rkt" "../../rally/private/controls/simple.rkt" "../../rally/private/controls/menu.rkt" "../../rally/private/theme/default.rkt")
(define-runtime-path drag-peer "drag-peer.rkt")

(define (run ms)
  (define t0 (current-inexact-milliseconds))
  (let loop () (when (< (current-inexact-milliseconds) (+ t0 ms)) (native-host-step! gtk-backend #:timeout 0.01) (loop))))
(define (wait-for done?) (for ([_ 100] #:unless (done?)) (run 50)))
(define (open title el w h)
  (define nw (open-native-window gtk-backend el #:title title #:width w #:height h #:theme light-theme))
  (root-set-menus! (native-window-root nw) menus)
  nw)
;; floats, with its corner there
(define (put! title x y)
  (wait-for (lambda () (sway-window title)))
  (sway! "[title=\"^~a$\"] floating enable, move absolute position ~a ~a" title x y)
  (run 200))
;; the middle of el on the screen. GTK's own title bar is above what Rally draws, and GTK's shadow around it is no part
;; of a window for sway
(define (middle title nw el)
  (define all (node-content (sway-window title)))
  (define b (element-absolute-bounds el))
  (define top (- (rect-h all) (root-height (native-window-root nw))))
  (values (+ (rect-x all) (rect-x b) (/ (rect-w b) 2)) (+ (rect-y all) top (rect-y b) (/ (rect-h b) 2))))

(cond
  [(not (sway?)) (missing! "sway is not running")]
  [else
   (test-case "a menu that is open follows its display's scale, and so does its window (#67)"
     (define picked #f)
     (define more (button "More" #:context-menu (for/list ([i 14]) (menu-item (format "Entry ~a" i) (lambda () (set! picked i))))))
     (define w (open "Rally scale check" (column #:padding 8 #:align 'start more) 240 80))
     (define r (native-window-root w))
     (put! "Rally scale check" 100 100)
     (define-values (x y) (middle "Rally scale check" w more))
     (pointer! x y) (run 100)
     (button! 'down 3) (button! 'up 3) (run 500)
     (check-equal? (length (root-overlays r)) 1 "the menu is open")
     (define (size-of-menu) (define b (element-absolute-bounds (car (root-overlays r)))) (list (rect-w b) (rect-h b)))
     (define at-1 (size-of-menu))
     (for ([scale '(2 1.5 1)])
       (sway! "output * scale ~a" scale)
       (run 800)
       (check-equal? (exact->inexact (root-scale r)) (exact->inexact scale) "the window's")
       (check-equal? (length (root-overlays r)) 1 "still open")
       (define popups (gtk-window-popup-frames (native-window-handle w)))
       (check-equal? (length popups) 1)
       (define-values (pw ph s) (apply values (car popups)))
       (define size (size-of-menu))
       (check-equal? (exact->inexact s) (exact->inexact scale) "the menu is drawn at the new scale")
       ;; and with it the shadow that it throws (#330)
       (define-values (left top right bottom) (apply values (hash-ref (element-data (car (root-overlays r))) 'margins)))
       (check-equal? (list pw ph) (for/list ([v size] [more (list (+ left right) (+ top bottom))]) (exact-ceiling (* scale (+ (exact-ceiling v) more))))
                     "all of it")
       (for ([now size] [then at-1]) (check-true (<= (abs (- now then)) 3) (format "~a points, ~a at scale 1" size at-1)))
       (define shots (getenv "RALLY_SHOTS"))   ; a folder, for a person who wants to look
       (when shots (system* (find-executable-path "grim") (build-path shots (format "menu-~a.png" scale)))))
     ;; and a press finds the row it shows
     (define b (element-absolute-bounds (car (root-overlays r))))
     (define all (node-content (sway-window "Rally scale check")))
     (define top (- (rect-h all) (root-height r)))
     (pointer! (+ (rect-x all) (rect-x b) 20) (+ (rect-y all) top (rect-bottom b) -12)) (run 200)
     (button! 'down 1) (button! 'up 1) (run 400)
     (check-equal? picked 13)
     (native-window-close! w)
     (run 100))

   (test-case "drags between two windows and with another application (#16)"
     (define heard '())
     (define (hear! . v) (set! heard (append heard (list v))))
     (define (heard!) (begin0 heard (set! heard '())))
     (define pear
       (text "pear" #:height 60 #:drag (lambda (x y) (drag (drag-data #:text "pear ✓" #:files '("/tmp/pear 1.txt") #:value 'pear)
                                                           #:preview (text "a pear") #:on-end (lambda (a) (hear! 'ended a))))))
     (define basket
       (text "basket" #:height 60
             #:drop (drop-target #:over drop-event-action
                                 #:on-drop (lambda (e action)
                                             (define d (drop-event-data e))
                                             (hear! action (drag-data-text d) (drag-data-files d) (drag-data-value d))))))
     (define from (open "Rally drag from" (column #:align 'stretch pear) 200 60))
     (define to (open "Rally drag to" (column #:align 'stretch basket) 200 60))
     (define-values (peer peer-out peer-in _err)
       (subprocess #f #f (current-error-port) (find-exe) "-l" "racket/base" "-e" (format "(require (submod (file ~s) main))" (path->string drag-peer))))
     (define said '())
     (define reader (thread (lambda () (let loop () (define v (read peer-out)) (unless (eof-object? v) (set! said (append said (list v))) (loop))))))
     (define (said!) (begin0 said (set! said '())))
     (dynamic-wind
      void
      (lambda ()
        (for ([_ 400] #:unless (member '(ready) said)) (run 50))
        (check-equal? (said!) '((ready)))
        (put! "Rally drag from" 100 100) (put! "Rally drag to" 500 100) (put! "Rally drag peer" 100 400)
        (define-values (px py) (middle "Rally drag from" from pear))
        (define-values (bx by) (middle "Rally drag to" to basket))
        (define peer-at (node-content (sway-window "Rally drag peer")))
        (define peer-x (+ (rect-x peer-at) 60))
        (define target-y (- (rect-bottom peer-at) 30))   ; what it takes is below what it gives, 60 points each
        (define source-y (- target-y 60))
        ;; in steps, with the loop running, as a hand does it
        (define (drag! x0 y0 x1 y1)
          (pointer! x0 y0) (run 100)
          (button! 'down 1) (run 100)
          (for ([i (in-range 1 11)])
            (define (part a b) (+ a (* (/ i 10) (- b a))))
            (pointer! (part x0 x1) (part y0 y1)) (run 60))
          (pointer! (add1 x1) y1) (run 400)
          (button! 'up 1) (run 100))
        (define (ended?) (assq 'ended heard))

        (drag! px py bx by)
        (wait-for ended?)
        (check-equal? (heard!) '((move "pear ✓" ("/tmp/pear 1.txt") pear) (ended move)) "to another window, value and all")

        (drag! px py peer-x target-y)
        (wait-for (lambda () (and (ended?) (pair? said))))
        (check-equal? (said!) '((dropped copy "pear ✓" ("/tmp/pear 1.txt"))) "to another application, a copy")
        (check-equal? (heard!) '((ended copy)))

        (drag! peer-x source-y bx by)
        (wait-for (lambda () (and (pair? heard) (pair? said))))
        (check-equal? (heard!) '((copy "from the peer ✓" ("/tmp/a b.txt" "/tmp/dïr/#1.txt") #f)) "from another application")
        (check-equal? (said!) '((ended copy)))

        (drag! px py 1000 900)
        (wait-for ended?)
        (check-equal? (heard!) '((ended #f)) "let go where nothing takes it")

        (drag! px py bx by)
        (wait-for ended?)
        (check-equal? (length (heard!)) 2 "and the next drag works"))
      (lambda ()
        (close-output-port peer-in)
        (for ([_ 60] #:when (eq? (subprocess-status peer) 'running)) (run 50))
        (when (eq? (subprocess-status peer) 'running) (subprocess-kill peer #t))
        (kill-thread reader)
        (close-input-port peer-out)
        (native-window-close! from) (native-window-close! to)
        (run 100))))])
