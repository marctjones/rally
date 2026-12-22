#lang racket/base
;; What every Rally control shares (layer 4; docs/DESIGN.md §6): the look properties an element style
;; sets, and the resolved look a painter is handed.
;;
;; A painter never reads a theme. It is called as (draw-<name> g w h look ...) with `look`, an
;; immutable hash of the element's look properties. Each has come from the first of its three sources
;; (argument, element style, default; property.rkt) and its theme names are resolved to values: a
;; colour role ('accent) to the element's theme's colour, a metric name ('radius-md) to its metric,
;; and a font of #f to the theme's font. So a test paints any look it builds by hand, and controls
;; hold no colour literals.
;;
;;   look-properties                 the properties below, for a control's #:properties
;;   (element-look el [part])   the resolved look; with a part, that part's element-style rules
(require racket/class racket/list racket/draw racket/contract/base "../gfx.rkt" (only-in "../look.rkt" text-size fit-text draw-label! focus-width focus-margin) "../property.rkt" "../text-style.rkt" "../private/constructor.rkt" "../private/element.rkt" "../theme.rkt" "../style.rkt" "../root.rkt" "../moving.rkt")
;; Only that it is an immutable hash: a painter is handed one many times a frame.
(define look/c (and/c hash? immutable?))
(define box-drawer/c (-> gfx? real? real? real? real? look/c any))
(provide
 (contract-out
  [look-properties (listof property-spec?)]
  [element-look (->* (element?) ((or/c #f symbol?)) look/c)]
  [look-ref (->* (look/c symbol?) (any/c) any/c)]
  [draw-box* box-drawer/c]
  [draw-focus-ring* box-drawer/c]
  [draw-text-in (->* (gfx? string? real? real? real? real? look/c) (#:center? any/c #:end? any/c) any)]
  [focused? (-> element? boolean?)]
  [looks-made (-> exact-nonnegative-integer?)]
  [ring-overflow (-> element? real?)]
  [control-procedure (->* (symbol? element-type? (listof property-spec?) procedure?) (#:wraps? boolean?) constructor?)]))

;; background, border: a paint, which is a colour or a gradient (paint.rkt), or the name of a role or an effect of the
;; theme's; foreground: a colour role or a colour; radius: a metric name or a number;
;; font: #f for the theme's, 'bold for its bold font, or a type role ('caption 'body 'body-strong
;; 'subtitle 'title 'display), a font%, or a text-style laid over the theme's font, (text-style #:size 1.5) for one
;; half as large again; focus: the focus ring's colour; border-width in pixels;
;; control-height: a box's height (a metric name, so density sets it).
;; Of a text-style only what makes a font means anything here; the others are refused and not dropped in silence.
(define (font-style? v)
  (and (text-style? v)
       (not (or (text-style-color v) (text-style-background v) (text-style-underline v) (text-style-strike v)))))
(define font-value/c
  (flat-named-contract '(or/c #f symbol? (is-a?/c font%) text-style?)
                       (lambda (v) (or (not v) (symbol? v) (is-a? v font%) (font-style? v)))))
(define look-properties
  (properties [background #f paint] [border #f paint] [foreground 'text paint] [focus 'accent paint]
         [radius 0 paint] [border-width 1 paint] [font #f measure paint #:contract font-value/c]
         [control-height 'control-height measure paint]
         ;; padding-x: the inset of a button's content from its box's sides
         [padding-x 0 measure paint]))
(define look-names (map property-spec-name look-properties))

;; An element with 'look-from draws with its parent's look (or one part of it). What the style's 'transition covers is
;; on its way there (moving.rkt); reader is the element that asked, which is the one to draw again.
;; A theme need have no rule for a type or a part (rally #318). An element's look has every property all the same, with #f
;; for a background or a border that is not drawn. A part's has what its rules give, and its element's font and
;; control-height where they give none and it has them. It may lack a foreground, which its painter answers for: selected text without one
;; keeps its own colours. An element that draws with its parent's part has nobody to ask, so it gets the parent's.
(define (element-look el [part #f]) (look-for el part el))
(define (look-for el part reader)
  (define t (element-theme el))
  (define from (property el 'look-from))
  (cond
    [(and from (not part) (element-parent el))
     (define look (look-for (element-parent el) (if (eq? from 'parent) #f from) reader))
     (if (look-ref look 'foreground)
         look
         (hash-set look 'foreground (look-ref (look-for (element-parent el) #f reader) 'foreground)))]
    [part
     ;; a part's rules, for the element's states and style class, resolved as the element's own are
     (define-values (s th)
       (resolve-look t (or (property el 'style) (element-type-name (element-type el))) part
                     (element-style-states el) (property el 'style-class)))
     (define (make)
       (define m (for/fold ([m (for/fold ([m th]) ([(k v) (in-hash s)]) (hash-set m k v))]) ([k (in-list '(font control-height))])
                   (if (or (hash-has-key? m k) (not (type-property (element-type el) k))) m (hash-set m k (property el k)))))
       (for/hasheq ([(k v) (in-hash m)]) (values k (resolve-font t k (theme-value t v)))))
     (moving el part (kept-look el part t s th make) reader)]
    [else
     (define (make)
       (for/hasheq ([n (in-list look-names)])
         (values n (resolve-font t n (theme-value t (property el n))))))
     (define look (kept-look el #f t #f #f make))
     (define spec (hash-ref (element-style-map el) 'transition #f))   ; the style's to say: no property of an element
     (if spec (moving el #f (hash-set look 'transition spec) reader) look)]))
;; The look made last for el or its part, or (make) when what it is made from is another: the theme t, the element's type,
;; its own values and style, and a part's rules, the application's s and the theme's th. Each is immutable and kept by its
;; owner, so the same one has the same content, and an element laid out and painted has its look made once (rally #257).
(struct kept (theme type locals style s th answer))
(define made 0)
(define (looks-made) made)               ; so far, for a test to count
(define (kept-look el part t s th make)
  (define table (hash-ref! (element-data el) 'looks make-hasheq))
  (define k (hash-ref table part #f))
  (cond
    [(and k (eq? (kept-theme k) t) (eq? (kept-type k) (element-type el)) (eq? (kept-locals k) (element-locals el))
          (eq? (kept-style k) (element-style-map el)) (eq? (kept-s k) s) (eq? (kept-th k) th))
     (kept-answer k)]
    [else
     (set! made (add1 made))
     (define look (make))
     (hash-set! table part (kept t (element-type el) (element-locals el) (element-style-map el) s th look))
     look]))
(define (moving el part look reader)
  (if (hash-ref look 'transition #f) (moving-look el part look #:draws reader) look))

;; A font of #f is the theme's font; 'bold is its bold font; another symbol is a type role; a text-style is laid over the
;; theme's font.
(define (resolve-font t k v)
  (cond [(not (eq? k 'font)) v] [(not v) (theme-font t)] [(eq? v 'bold) (theme-bold-font t)]
        [(symbol? v) (theme-type t v)] [(text-style? v) (text-style-font (theme-font t) v)] [else v]))
(define (look-ref look k [default #f]) (hash-ref look k default))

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

;; end?: at the box's right edge, where a right-to-left text starts
(define (draw-text-in g s x y w h look #:center? [center? #f] #:end? [end? #f])
  (define font (look-ref look 'font))
  (define shown (fit-text s (max 0 w) font))
  (define-values (tw th) (text-size shown font))
  (draw-label! g shown (floor (cond [center? (+ x (/ (- w tw) 2))] [end? (+ x (max 0 (- w tw)))] [else x])) (floor (+ y (/ (- h th) 2)))
               font (look-ref look 'foreground)))


;; Whether el draws the focus ring: it has the focus, the person is using the keyboard (root.rkt's note-input!), and it is
;; enabled. What says where typing goes (a caret, a field's edge, a grid's active cell) shows for 'focused, however it came.
(define (focused? el) (and (has-state? el 'focus-visible) (element-enabled? el) #t))
;; The #:overflow of a type whose painter draws the ring round its whole box. A control's size is its box's, so that boxes,
;; labels and headings share an edge; the ring goes outside it while it shows (#272).
(define (ring-overflow el) (if (focused? el) focus-margin 0))

;; ---- controls as functions -----------------------------------------------------------------------

;; A control is a function over a primitive (rally/elements/): (control-procedure name prim own build)
;; makes a constructor that accepts its own keywords and every keyword the primitive's type accepts. `own` is
;; a list of properties (`properties`): a keyword, its default and its contract, which a value is checked against as
;; an element's property is. (build opts pass arg ...) gets their values in opts (a hasheq keyword -> value, the
;; default where the caller gave none) and `pass`, which calls a constructor with
;; the caller's other keywords: (pass button #:style 'button child ...). A keyword given to pass
;; is a default: the caller's own keyword wins.
;; #:wraps? #t is for a control that is not the primitive but a panel around it: (build opts pass place arg ...)
;; gets a second such procedure, `place`, for the panel. The caller's keywords that say where the control is among its
;; siblings, or that hold for a whole subtree (placing-keywords), go to it and the others to `pass`, so a control that is
;; asked to grow, or to hide, does so whole (rally #201).
(define placing-keywords
  (append '(#:key #:visible? #:enabled? #:width #:height #:min-width #:min-height #:max-width #:max-height
            #:grow #:align-self #:grid-row #:grid-column #:row-span #:column-span)
          (for/list ([p (in-list (type-properties base-type))] #:when (property-spec-inherits? p))
            (string->keyword (symbol->string (property-spec-name p))))))
(define (control-procedure name prim own build #:wraps? [wraps? #f])
  (define mine (for/hasheq ([p (in-list own)]) (values (property-keyword p) p)))
  (define defaults (for/hasheq ([(k p) (in-hash mine)] #:unless (property-spec-required? p)) (values k (property-spec-default p))))
  (define proc
    (make-keyword-procedure
     (lambda (ks vs . args)
       (define opts
         (for/fold ([h defaults]) ([k (in-list ks)] [v (in-list vs)] #:when (hash-has-key? mine k))
           (check-argument name (hash-ref mine k) v)
           (hash-set h k v)))
       (define given (for/list ([k (in-list ks)] [v (in-list vs)] #:unless (hash-has-key? mine k)) (cons k v)))
       (cond
         [wraps?
          (define-values (placing others) (partition (lambda (p) (memq (car p) placing-keywords)) given))
          (apply build opts (passing others) (passing placing) args)]
         [else (apply build opts (passing given) args)]))))
  (element-constructor-of name proc prim #:own own #:result element?))
;; Calls a constructor with the keywords it is given, over which `given` win, a list of (cons keyword value).
(define (passing given)
  (make-keyword-procedure
   (lambda (ks vs ctor . xs)
     (define merged
       (for/fold ([h (for/hasheq ([k (in-list ks)] [v (in-list vs)]) (values k v))])
                 ([p (in-list given)])
         (hash-set h (car p) (cdr p))))
     (define sorted (sort (hash-keys merged) keyword<?))
     (keyword-apply ctor sorted (map (lambda (k) (hash-ref merged k)) sorted) xs))))

