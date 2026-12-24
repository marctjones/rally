#lang racket/base
;; The windows of run.rkt in gui-easy, whose package (gui-easy-lib) has to be installed. The first frame is as in racket-gui.rkt.
(require "unseen.rkt" "told.rkt" (only-in racket/gui/base yield flush-display) racket/gui/easy)

(define tree
  (case (which-window)
    [(small)
     (window #:title "Small" #:size '(400 300) #:mixin unseen
             (vpanel #:alignment '(left top) #:margin '(20 20) #:spacing 8 (text "Hello") (button "OK" void)))]
    [(form)
     (window #:title "Form" #:size '(1200 800) #:mixin unseen
             (hpanel #:margin '(10 10) #:spacing 12
                     (apply vpanel #:alignment '(left top) #:spacing 4 #:stretch '(#f #t)
                            (for/list ([i settings])
                              (hpanel #:alignment '(left center) #:spacing 8 #:stretch '(#t #f)
                                      (text (format "Setting ~a" i) #:min-size '(100 #f))
                                      (input (format "value ~a" i) #:min-size '(260 #f))
                                      (checkbox void #:label (format "Option ~a" i)))))
                     (table '("Rows") (for/vector ([i rows]) (vector (format "Row ~a: some text in a list" i))))))]))
(void (render tree))
(let loop () (when (yield) (loop)))
(flush-display)
(tell-first-frame!)
(void (yield (make-semaphore 0)))
