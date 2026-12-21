#lang racket/base
;; A theme: the colours, fonts and metrics rally's controls are drawn with, as one immutable value.
;; Pure, racket/draw only.
;;
;;   (make-theme #:colors h #:font f #:bold-font b #:metrics m)   h: role -> a color% or color name;
;;                                         m: metric name -> number (see default-metrics)
;;   theme-color  theme-font  theme-bold-font  theme-metric
;;   (current-theme)                       the theme a drawing uses now (below)
;;   (call-with-theme t thunk)             draw with t: a control's own theme, for one paint
;;   (set-theme-source! thunk)             the app's theme when no drawing names one: a thunk, asked
;;                                         each time, so it can follow light and dark itself
;;
;; Which theme a drawing uses: the one call-with-theme names for its dynamic extent (a control with
;; a theme of its own paints under it), else the app's source, else rally's own light theme. A
;; drawing function never reads a theme from anywhere else, so a test draws any theme it is given.
;;
;; The roles controls use: surface (a box's fill), text, text-2 (quieter text), text-disabled,
;; stroke (outlines and rules), line-highlight (a sunk fill), selection, accent (focus, the chosen
;; item), success, error. An app's theme may hold more; a role missing falls back to `text`.
(require racket/class racket/draw)
(provide (struct-out theme) make-theme theme-color theme-metric default-theme default-metrics
         theme-control-rules theme-refine theme-set-control
         current-theme call-with-theme set-theme-source!)

;; controls: element class name -> its control theme, a list of rules (style.rkt's `rule`), in order;
;; app-rules: the same, appended by the application (theme-refine), applied at the style level above.
(struct theme (colors font bold-font metrics controls app-rules))

;; Metrics a control's layout reads from its theme, with rally's own values.
(define default-metrics
  (hasheq 'radius-sm 3         ; inputs: fields, pop-ups
          'radius-md 4         ; buttons
          'list-row-pad 4      ; above and below a list row's text
          'list-pad 4          ; above a list's first row and below its last
          'list-inset 12       ; a flat list's text from its edge
          'list-indent 16      ; per tree level
          'list-marker 2))     ; the selected row's accent marker

(define (bold-of f)
  (make-font #:face (send f get-face) #:family (send f get-family)
             #:size (send f get-size) #:size-in-pixels? (send f get-size-in-pixels) #:weight 'bold))

(define (make-theme #:colors colors #:font [font (make-font #:size 13 #:family 'system)]
                    #:bold-font [bold #f] #:metrics [metrics default-metrics] #:controls [controls (hasheq)])
  (theme (for/hasheq ([(k v) (in-hash colors)]) (values k (->color v))) font (or bold (bold-of font))
         (for/fold ([m default-metrics]) ([(k v) (in-hash metrics)]) (hash-set m k v))
         controls (hasheq)))

;; A control class's rules: the control theme's, then the application's.
(define (theme-control-rules t class)
  (values (hash-ref (theme-controls t) class '()) (hash-ref (theme-app-rules t) class '())))
;; t with rules appended for class at the application's level (restyling without subclassing).
(define (theme-refine t class rules)
  (struct-copy theme t [app-rules (hash-update (theme-app-rules t) class (lambda (rs) (append rs rules)) '())]))
;; t with class's whole control theme replaced.
(define (theme-set-control t class rules)
  (struct-copy theme t [controls (hash-set (theme-controls t) class rules)]))

;; A colour: a color%, a colour name, or "#RRGGBB" / "#RRGGBBAA" (racket/draw's colour names do
;; not include hex, so hex becomes a color% here).
(define (->color v)
  (cond
    [(and (string? v) (regexp-match #px"^#([0-9A-Fa-f]{6})([0-9A-Fa-f]{2})?$" v))
     => (lambda (m)
          (define n (string->number (cadr m) 16))
          (make-object color% (arithmetic-shift n -16) (bitwise-and (arithmetic-shift n -8) 255) (bitwise-and n 255)
                       (if (caddr m) (/ (string->number (caddr m) 16) 255.0) 1.0)))]
    [else v]))

(define (theme-color t role)
  (define c (theme-colors t))
  (hash-ref c role (lambda () (hash-ref c 'text "black"))))
(define (theme-metric t key) (hash-ref (theme-metrics t) key))

;; rally's own: a light, quiet palette.
(define default-theme
  (make-theme #:colors (hasheq 'surface "#F8F8F6" 'text "#2A2A28" 'text-2 "#686860" 'text-disabled "#888880"
                               'stroke "#DCDCD4" 'line-highlight "#EFEFE9" 'selection "#D5E3D3"
                               'accent "#4A7C4A" 'success "#3A5C3A" 'error "#7A3526")))

(define theme-source #f)
(define (set-theme-source! thunk) (set! theme-source thunk))

(define drawing-theme (make-parameter #f))
(define (current-theme) (or (drawing-theme) (and theme-source (theme-source)) default-theme))
(define (call-with-theme t thunk)
  (if t (parameterize ([drawing-theme t]) (thunk)) (thunk)))
