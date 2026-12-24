#lang racket/base
;; The windows of run.rkt in racket/gui. Its first frame is taken to be there once the events of showing the window are handled:
;; the controls are the system's and tell of no frame.
(require "unseen.rkt" "told.rkt" racket/class racket/gui/base)

(define frame
  (case (which-window)
    [(small) (new (unseen frame%) [label "Small"] [width 400] [height 300])]
    [(form) (new (unseen frame%) [label "Form"] [width 1200] [height 800])]))
(case (which-window)
  [(small)
   (define all (new vertical-panel% [parent frame] [alignment '(left top)] [border 20] [spacing 8]))
   (void (new message% [parent all] [label "Hello"]) (new button% [parent all] [label "OK"]))]
  [(form)
   (define all (new horizontal-panel% [parent frame] [border 10] [spacing 12]))
   (define left (new vertical-panel% [parent all] [alignment '(left top)] [spacing 4] [stretchable-width #f]))
   (for ([i settings])
     (define line (new horizontal-panel% [parent left] [spacing 8] [stretchable-height #f]))
     (new message% [parent line] [label (format "Setting ~a" i)] [min-width 100])
     (new text-field% [parent line] [label #f] [init-value (format "value ~a" i)] [min-width 260])
     (new check-box% [parent line] [label (format "Option ~a" i)]))
   (void (new list-box% [parent all] [label #f] [choices (for/list ([i rows]) (format "Row ~a: some text in a list" i))]))])
(send frame show #t)
(let loop () (when (yield) (loop)))
(flush-display)
(tell-first-frame!)
(void (yield (make-semaphore 0)))
