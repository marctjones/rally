#lang racket/base
;; What every Rally control shares (layer 4; design §6): the look properties a element style sets,
;; and the resolved look a painter is handed.
;;
;; A painter never reads a theme. It is called as (draw-<name> g w h look ...) with `look`, an
;; immutable hash of the element's look properties after precedence (animation, local, style,
;; theme, inherited, default) with theme names resolved to values: a colour role ('accent) to the
;; element's theme's colour, a metric name ('radius-md) to its metric, and a font of #f to the
;; theme's font. So a test paints any look it builds by hand, and controls hold no colour literals.
;;
;;   look-props                 the properties below, for a control's #:props
;;   (element-look el [part])   the resolved look; with a part, that part's control-theme rules
;;   (resolve-look-value t v)   one value resolved against theme t
(require racket/list racket/draw "../gfx.rkt" (only-in "../look.rkt" text-size fit-text focus-width) "../prop.rkt" "../element.rkt" "../theme.rkt" "../style.rkt" "../root.rkt")
(provide look-props element-look resolve-look-value look-ref measure-gfx-for
         draw-box* draw-focus-ring* draw-text-in focused?)

;; background, border, foreground: a colour role or a colour; radius: a metric name or a number;
;; font: #f for the theme's, 'bold for its bold font, or a type role ('caption 'body 'body-strong
;; 'subtitle 'title 'display); focus: the focus ring's colour; border-width in pixels;
;; control-height: a box's height (a metric name, so density sets it).
(define look-props
  (props [background #f paint] [border #f paint] [foreground 'text paint] [focus 'accent paint]
         [radius 0 paint] [border-width 1 paint] [font #f measure paint]
         [control-height 'control-height measure paint]
         ;; padding-x: the inset of a button's content from its box's sides
         [padding-x 0 measure paint]))
(define look-names (map prop-name look-props))

(define (resolve-look-value t v)
  (cond
    [(and (symbol? v) (hash-has-key? (theme-colors t) v)) (theme-color t v)]
    [(and (symbol? v) (hash-has-key? (theme-metrics t) v)) (theme-metric t v)]
    [else v]))

;; An element with 'look-from draws with its parent's look (or one part of it).
(define (element-look el [part #f])
  (define t (element-theme el))
  (define from (prop-ref el 'look-from))
  (cond
    [(and from (not part) (element-parent el))
     (element-look (element-parent el) (if (eq? from 'parent) #f from))]
    [part
     ;; a part's rules, for the element's states and style class (the class's own, or its nearest
     ;; ancestor class's), resolved as the element's own are
     (define states (element-style-states el))
     (define sc (prop-ref el 'style-class))
     (define control (prop-ref el 'style))
     (define m
       (let loop ([c (element-type el)])
         (define-values (s th) (resolve-look t (or control (element-type-name c)) part states sc))
         (cond [(or (positive? (hash-count s)) (positive? (hash-count th)) (not (element-type-super c)))
                (for/fold ([m th]) ([(k v) (in-hash s)]) (hash-set m k v))]
               [else (loop (element-type-super c))])))
     (for/hasheq ([(k v) (in-hash m)]) (values k (resolve-font t k (resolve-look-value t v))))]
    [else
     (for/hasheq ([n (in-list look-names)])
       (values n (resolve-font t n (resolve-look-value t (prop-ref el n)))))]))

;; A font of #f is the theme's font; 'bold is its bold font; another symbol is a type role.
(define (resolve-font t k v)
  (cond [(not (eq? k 'font)) v] [(not v) (theme-font t)] [(eq? v 'bold) (theme-bold-font t)]
        [(symbol? v) (theme-type t v)] [else v]))
(define (look-ref look k [default #f]) (hash-ref look k default))

;; A surface to measure text on at the element's scale: Cairo lays text out at the device scale, so
;; text measured at 1x can come out 2 px wider at 2x and be shortened with "…" when drawn.
(define measure-surfaces (make-hash))
(define (measure-gfx-for el)
  (define s (prop-ref el 'scale))
  (hash-ref! measure-surfaces s (lambda () (image-gfx (make-bitmap 1 1 #:backing-scale s)))))

;; ---- the parts controls draw ------------------------------------------------------------------

;; A box: the look's background and border, its radius.
(define (draw-box* g x y w h look)
  (define r (look-ref look 'radius 0))
  (define bg (look-ref look 'background)) (define line (look-ref look 'border))
  (when bg (if (> r 0) (fill-rounded-rect! g bg x y w h r) (fill-rect! g bg x y w h)))
  (when line
    (define bw (look-ref look 'border-width 1))
    (if (> r 0)
        (stroke-rounded-rect! g line bw (+ x 0.5) (+ y 0.5) (- w 1) (- h 1) r)
        (stroke-rect! g line bw (+ x 0.5) (+ y 0.5) (- w 1) (- h 1)))))

;; The keyboard focus ring: a 2 px ring in the look's focus colour, outside the box.
(define (draw-focus-ring* g x y w h look)
  (define off (+ 1 (/ focus-width 2)))
  (stroke-rounded-rect! g (look-ref look 'focus) focus-width (- x off) (- y off) (+ w (* 2 off)) (+ h (* 2 off))
                        (+ (look-ref look 'radius 0) off)))

(define (draw-text-in g s x y w h look #:center? [center? #f])
  (define font (look-ref look 'font))
  (define shown (fit-text g s (max 0 w) font))
  (define-values (tw th) (text-size g shown font))
  (draw-text! g shown (floor (if center? (+ x (/ (- w tw) 2)) x)) (floor (+ y (/ (- h th) 2)))
              font (look-ref look 'foreground)))


;; Whether el shows the keyboard focus: it has it and is enabled.
(define (focused? el) (and (has-state? el 'focused) (element-enabled? el)))

;; ---- controls as functions -----------------------------------------------------------------------

;; A control is a function over a primitive (rally/elements/): (control-procedure name prim own build)
;; makes a procedure that accepts its own keywords (own, a list) and every keyword the primitive's
;; class accepts, so procedure-keywords lists them all. (build opts pass arg ...) gets the own
;; keywords' values in opts (a hasheq keyword -> value) and `pass`, which calls a constructor with
;; the caller's other keywords: (pass button #:style 'button child ...). A keyword given to pass
;; is a default: the caller's own keyword wins.
(provide control-procedure type-keywords)
(define (type-keywords c)
  (cons '#:key (for/list ([n (in-hash-keys (element-type-props c))]) (string->keyword (symbol->string n)))))
(define (control-procedure name prim own build)
  (define kws (sort (remove-duplicates (append own (type-keywords prim))) keyword<?))
  (define proc
    (make-keyword-procedure
     (lambda (ks vs . args)
       (define opts (for/hasheq ([k (in-list ks)] [v (in-list vs)] #:when (memq k own)) (values k v)))
       (define given (for/list ([k (in-list ks)] [v (in-list vs)] #:unless (memq k own)) (cons k v)))
       (define pass
         (make-keyword-procedure
          (lambda (ks2 vs2 ctor . xs)
            (define merged
              (for/fold ([h (for/hasheq ([k (in-list ks2)] [v (in-list vs2)]) (values k v))])
                        ([p (in-list given)])
                (hash-set h (car p) (cdr p))))
            (define sorted (sort (hash-keys merged) keyword<?))
            (keyword-apply ctor sorted (map (lambda (k) (hash-ref merged k)) sorted) xs))))
       (apply build opts pass args))))
  (procedure-rename (procedure-reduce-keyword-arity proc (arity-at-least 0) '() kws) name))
