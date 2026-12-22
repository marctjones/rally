#lang racket/base
;; TRIAL: a screen of real controls, 1920 x 1080 units at scale 2 (4K), as a display list.
(require racket/class racket/draw "../gfx.rkt" (submod "../gfx.rkt" recording) "../layout.rkt" "../root.rkt" "../host/headless.rkt" "../text-layout.rkt"
         "../controls/simple.rkt" "../elements/text-field.rkt" "../elements/list-view.rkt" "../item-source.rkt" "../theme/default.rkt" "../pango-text.rkt")
(provide make-scene scene-ops W H S)
(define W 1920) (define H 1080) (define S 2)
(define turn 0)
(define (a-list) (list-view #:grow 1 #:source (list-source (for/vector ([i 5000]) (format "Row ~a.~a: the quick brown fox jumps over the lazy dog" turn i)))))
(define (make-scene shaper)
  (set! turn (add1 turn))
  (parameterize ([current-text-shaper shaper])
    (make-headless #:width W #:height H #:scale S #:theme light-theme
     (column #:padding 12 #:gap 8
      (apply row #:gap 6 (for/list ([i 14]) (button (format "Action ~a" i))))
      (apply row #:gap 6 (for/list ([i 8]) (text-field (format "Field ~a" i))))
      (row #:gap 12 #:grow 1
           (a-list) (a-list) (a-list)
           (apply column #:gap 6 (for/list ([i 34]) (checkbox (format "Setting number ~a of the document" i)))))))))
;; the whole screen's display list, as one paint would send it
(define (scene-ops hl shaper)
  (define rec (recording-gfx (image-gfx (headless-bitmap hl))))
  (parameterize ([current-text-shaper shaper]) (root-paint! (headless-root hl) rec))
  (recorded rec))
