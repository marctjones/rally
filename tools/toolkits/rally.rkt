#lang racket/base
;; The windows of run.rkt in Rally. RALLY_HIDDEN=1, which run.rkt sets, has nothing to see and takes no focus.
(require racket/list "told.rkt" "../../main.rkt" (only-in "../../test.rkt" current-host-loop run-host-step!)
         (only-in "../../host/native/driver.rkt" native-window-frame-times))

(define (small) (column #:padding 20 #:gap 8 #:align 'start (text "Hello") (button "OK" #:action void)))
(define (form)
  (row #:padding 10 #:gap 12 #:align 'stretch
       (apply column #:gap 4 #:align 'start
              (for/list ([i settings])
                (row #:gap 8 (text (format "Setting ~a" i) #:width 100) (text-field #:value (format "value ~a" i) #:width 260)
                     (checkbox (format "Option ~a" i)))))
       (list-view #:source (list-source (for/list ([i rows]) (format "Row ~a: some text in a list" i))) #:grow 1)))

;; Turned here, so that the first frame is seen as it ends; a turn waits for an event, as in a loop of Rally's own.
(current-host-loop 'stepped)
(define w
  (case (which-window)
    [(small) (open-window #:title "Small" #:width 400 #:height 300 (small))]
    [(form) (open-window #:title "Form" #:width 1200 #:height 800 (form))]))
(let loop () (when (empty? (native-window-frame-times w)) (run-host-step!) (loop)))
(tell-first-frame!)
(let loop () (run-host-step!) (loop))
