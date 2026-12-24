#lang racket/base
;; Plots (#353): Racket's `plot` library in Rally.
;;
;;   (plot-view (function sin -5 5) #:x-label "Time" #:name "A sine wave" #:grow 1)
;;   (plot-view (signal-map lines measured) #:height 200)          drawn again when the signal changes
;;
;; The plot fills the element and is drawn again when its size changes, in the colours of the theme. What this leaves out
;; (the parameters of `plot`, or a plot in three dimensions) goes through pict-view, whose procedure may set them:
;;
;;   (pict-view (lambda (w h) (parameterize ([plot-x-transform log-transform]) (plot-pict r #:width w #:height h))))
(require racket/contract/base
         (only-in plot/no-gui plot/dc plot-foreground plot-background plot-background-alpha renderer2d? nonrenderer?)
         (only-in plot/utils treeof legend-anchor/c)
         "../rally/draw.rkt" "../rally/element.rkt" "private/drawn.rkt")
(provide plot-view plot-view-type
         (contract-out [plot-view? (-> any/c boolean?)]))

(define limit/c (or/c #f rational?))
(define label/c (or/c #f string?))

(define-element plot-view
  #:properties (append look-properties
                (properties [plot '() paint #:contract (treeof (or/c renderer2d? nonrenderer?))]
                            [title #f paint #:contract label/c]
                            [x-label #f paint #:contract label/c] [y-label #f paint #:contract label/c]
                            [x-min #f paint #:contract limit/c] [x-max #f paint #:contract limit/c]
                            [y-min #f paint #:contract limit/c] [y-max #f paint #:contract limit/c]
                            [legend 'top-left paint #:contract legend-anchor/c]))
  #:content 'plot
  #:intrinsic (lambda (el) (size 320 240))
  #:paint (lambda (el g w h)
            (define (of name) (property el name))
            (define ink (look-ref (element-look el) 'foreground))
            (when (and (>= w 1) (>= h 1))
              (define shown
                (drawn-picture w h (gfx-backing-scale g) ink
                  (lambda (dc)
                    ;; the ground is what is behind the element; the legend's box still needs its colour
                    (parameterize ([plot-foreground (channels ink)] [plot-background (channels (theme-color (element-theme el) 'surface))]
                                   [plot-background-alpha 0])
                      (plot/dc (of 'plot) dc 0 0 w h #:title (of 'title) #:x-label (of 'x-label) #:y-label (of 'y-label)
                               #:x-min (of 'x-min) #:x-max (of 'x-max) #:y-min (of 'y-min) #:y-max (of 'y-max)
                               #:legend-anchor (of 'legend))))))
              (draw-on-pixels! g shown 0 0)))
  #:hit (lambda (el x y) (and (property el 'tooltip) #t))
  #:role 'image)

(define (channels c) (let ([c (parse-color c)]) (list (rgba-red c) (rgba-green c) (rgba-blue c))))
