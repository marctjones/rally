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
;;   (draw-part! g el part x y w h [drawer])   draws a part: with the drawer that the theme gives it (its look's 'draw,
;;                              rally #356), or with this one. A painter that has the part's look calls draw-look!
(require (for-syntax racket/base) racket/list racket/string (only-in "../base/site.rkt" placed) "../base/nearest-name.rkt" "../base/contract.rkt" "../drawing/color.rkt" "../drawing/font.rkt" "../drawing/gfx.rkt" (only-in "../drawing/look.rkt" text-size fit-text draw-label!) "../tree/property.rkt" "../drawing/text-style.rkt" "../tree/constructor.rkt" "../tree/element.rkt" "../runtime/kept-look.rkt" "../tree/look-properties.rkt" "../drawing/theme.rkt" "../mechanisms/style.rkt" "../runtime/element-services.rkt" "../runtime/moving.rkt")
;; Only that it is an immutable hash: a painter is handed one many times a frame.
(define look/c (and/c hash? immutable?))
(define box-drawer/c (-> gfx? real? real? real? real? look/c any))
(provide
 look-properties define-control
 (contract-out
  [element-look (->* (element?) ((or/c #f symbol?) #:draws element?) look/c)]
  [look-ref (->* (look/c symbol?) (any/c) any/c)]
  [draw-part! (->* (gfx? element? symbol? real? real? real? real?) (box-drawer/c) any)]
  [draw-style-ground! (-> element? gfx? real? real? any)]
  [draw-look! (->* (gfx? real? real? real? real? look/c) (procedure?) any)]
  [draw-ring! (->* (gfx? element? real? real? real? real?) (look/c) any)]
  [draw-scroll-thumb! (-> gfx? element? real? real? real? real? any/c any)]
  [look-over (-> look/c look/c look/c)]
  [ring-look (-> element? look/c look/c)]
  [fill-ground (-> (or/c #f real?) procedure?)]
  [draw-box! box-drawer/c]
  [draw-focus-ring! box-drawer/c]
  [draw-text-in! (->* (gfx? string? real? real? real? real? look/c) (#:center? any/c #:end? any/c) any)]
  [draw-wave! (-> gfx? color/c real? real? real? void?)]
  [draw-dots! (-> gfx? color/c real? real? real? void?)]
  [focused? (-> element? boolean?)]
  [ring-overflow (-> element? real?)]
  [ring-reach (-> element? real?)]
  [control-procedure (->* (symbol? element-type? (listof property-spec?) procedure?) (#:wraps? boolean? #:without (listof symbol?)) constructor?)]))

;; A wave of whole pixels under text, w wide, from its left end on.
(define (draw-wave! g ink x y w)
  (for ([i (in-range 0 (ceiling (/ w 2)))])
    (fill-rect! g ink (+ x (* 2 i)) (+ y (if (even? i) 0 1)) (min 2 (- w (* 2 i))) 1)))

;; Dots under text, w wide, from its left end on, each a pixel wide and two apart
(define (draw-dots! g ink x y w)
  (for ([i (in-range 0 w 3)]) (fill-rect! g ink (+ x i) y (min 1 (- w i)) 1)))

(define look-names (map property-spec-name look-properties))

;; An element with 'look-from draws with its parent's look (or one part of it). What the style's 'transition covers is
;; on its way there (moving.rkt); reader (#:draws) is the element that asked, which is the one to draw again.
;; A theme need have no rule for a type or a part (rally #318). An element's look has every property all the same, with #f
;; for a background or a border that is not drawn. A part's has what its rules give, and its element's font and
;; control-height where they give none and it has them. It may lack a foreground, which its painter answers for: selected text without one
;; keeps its own colours. An element that draws with its parent's part has nobody to ask, so it gets the parent's.
(define (element-look el [part #f] #:draws [reader el]) (look-for el part reader))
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
       (define look (for/hasheq ([n (in-list look-names)]) (values n (resolve-font t n (known-colour el t n (theme-value t (property el n)))))))
       (define spec (hash-ref (element-style-map el) 'transition #f))   ; the style's to say: no property of an element
       (if spec (hash-set look 'transition spec) look))
     (define shown (moving el #f (kept-look el #f t #f #f make) reader))
     ;; the root lays glass in place of the background (root.rkt)
     (if (element-datum el 'glass #f) (hash-set shown 'background #f) shown)]))
;; A name that no table of the theme has is still a name here. The theme's own rules were checked when it was made, so it is the program's.
(define (known-colour el t name v)
  (when (and (symbol? v) (memq name '(background border foreground)))
    (define colours (sort (hash-keys (theme-colors t)) symbol<?))
    ;; the fine shades that only the theme's own rules use are left out: control-fill-color-secondary
    (define short (filter (lambda (c) (not (regexp-match? #rx"-color-" (symbol->string c)))) colours))
    (raise-arguments-error (element-type-name (element-type el))
                           (string-append "the theme has no colour of this name" (did-you-mean v colours))
                           "name" (unquoted-printing-string (format "'~a" v)) "option" (unquoted-printing-string (format "#:~a" name)) "element" el
                           "colours it has" (unquoted-printing-string (string-join (map symbol->string short) " "))))
  v)
(define (moving el part look reader)
  (if (hash-ref look 'transition #f) (moving-look el part look #:draws reader) look))

;; A font of #f is the theme's font; 'bold is its bold font; another symbol is a type role; a text-style is laid over the
;; theme's font.
(define (resolve-font t k v)
  (cond [(not (eq? k 'font)) v] [(not v) (theme-font t)] [(eq? v 'bold) (theme-bold-font t)]
        [(symbol? v) (theme-type t v)] [(text-style? v) (text-style-font (theme-font t) v)] [else v]))
(define (look-ref look k [default #f]) (hash-ref look k default))

;; ---- a part, which a theme may draw -------------------------------------------------------------

;; A part's look may hold a drawer, 'draw, a box-drawer/c: a theme's own. Without one the type's draws it.
(define (draw-look! g x y w h look [drawer draw-box!])
  ((or (look-ref look 'draw) drawer) g x y w h look))
;; The #:backdrop of a box, such as a column, whose type has no look: the ground and the edge that the theme gives its #:style.
(define (draw-style-ground! el g w h)
  (define t (element-theme el))
  (define-values (given ruled) (resolve-look t (property el 'style) #f (element-style-states el) (property el 'style-class)))
  (draw-look! g 0 0 w h (for*/hasheq ([rules (in-list (list ruled given))] [(k v) (in-hash rules)]) (values k (resolve-font t k (theme-value t v))))))
(define (draw-part! g el part x y w h [drawer (if (eq? part 'focus-ring) draw-focus-ring! draw-box!)])
  (draw-look! g x y w h (if (eq? part 'focus-ring) (ring-look el (element-look el)) (element-look el part)) drawer))

;; What a part's look sets, over another look; the other's drawer is not the part's.
(define (look-over under part)
  (for/fold ([look (hash-remove under 'draw)]) ([(k v) (in-hash part)]) (hash-set look k v)))

;; Every element has the part 'focus-ring, whose look is its rules over that of what the ring goes round.
(define (ring-look el look)
  (define t (element-theme el))
  (look-over (hash-set* look 'focus-width (theme-metric t 'focus-width) 'focus-gap (theme-metric t 'focus-gap))
             (element-look el 'focus-ring)))
(define (draw-ring! g el x y w h [look (element-look el)])
  (draw-look! g x y w h (ring-look el look) draw-focus-ring!))

;; A drawer that fills a part's background, with corners of this radius, or square ones for #f.
(define ((fill-ground radius) g x y w h look)
  (define c (look-ref look 'background))
  (when c (if radius (fill-rounded-rect! g c x y w h (max 0.01 radius)) (fill-rect! g c x y w h))))

;; The part 'scroll-bar, a thumb: in ink where its rules give no background.
(define (draw-scroll-thumb! g el x y w h ink)
  (draw-look! g x y w h (look-over (hasheq 'background ink) (element-look el 'scroll-bar)) (fill-ground 2)))

;; ---- the parts controls draw ------------------------------------------------------------------

;; A box: the look's background and border, its radius.
(define (draw-box! g x y w h look)
  (define r (look-ref look 'radius 0))
  (define bg (look-ref look 'background)) (define line (look-ref look 'border))
  (when bg (if (> r 0) (fill-rounded-rect! g bg x y w h r) (fill-rect! g bg x y w h)))
  (when line
    (define bw (look-ref look 'border-width 1))
    (if (> r 0)
        (stroke-rounded-rect! g line bw (+ x 0.5) (+ y 0.5) (- w 1) (- h 1) r)
        (stroke-rect! g line bw (+ x 0.5) (+ y 0.5) (- w 1) (- h 1)))))

;; The keyboard focus ring in the look's focus colour, as wide as the theme's metric focus-width and that of focus-gap outside
;; the box (2 px and one, where a look built by hand has neither); and in that gap the line of its focus-inner colour, which on
;; Windows makes the ring show on any ground.
(define (draw-focus-ring! g x y w h look)
  (define (ring! color width off)
    (stroke-rounded-rect! g color width (- x off) (- y off) (+ w (* 2 off)) (+ h (* 2 off)) (+ (look-ref look 'radius 0) off)))
  (define inner (look-ref look 'focus-inner))
  (define width (look-ref look 'focus-width 2))
  (define gap (look-ref look 'focus-gap 1))
  (when (and inner (positive? gap)) (ring! inner gap (/ gap 2)))
  (ring! (look-ref look 'focus) width (+ gap (/ width 2))))

;; end?: at the box's right edge, where a right-to-left text starts
(define (draw-text-in! g s x y w h look #:center? [center? #f] #:end? [end? #f])
  (define font (look-ref look 'font))
  (define shown (fit-text s (max 0 w) font))
  (define-values (tw th) (text-size shown font))
  (define (draw!)
    (draw-label! g shown (floor (cond [center? (+ x (/ (- w tw) 2))] [end? (+ x (max 0 (- w tw)))] [else x])) (floor (+ y (/ (- h th) 2)))
                 font (look-ref look 'foreground)))
  ;; where not even "…" fits, what is past the box is cut off: nothing there is painted again with it (rally #689)
  (if (> tw w) (call-with-clip g x y (max 0 w) h draw!) (draw!)))


;; Whether el draws the focus ring: it has the focus, the person is using the keyboard (root.rkt's note-input!), and it is
;; enabled. What says where typing goes (a caret, a field's edge, a grid's active cell) shows for 'focused, however it came.
(define (focused? el) (and (has-state? el 'focus-visible) (element-enabled? el) #t))
;; The #:overflow of a type whose painter draws the ring round its whole box. A control's size is its box's, so that boxes,
;; labels and headings share an edge; the ring goes outside it while it shows (#272).
(define (ring-overflow el) (if (focused? el) (ring-reach el) 0))
;; How far a ring reaches outside its box.
(define (ring-reach el)
  (define t (element-theme el))
  (+ (theme-metric t 'focus-width) (theme-metric t 'focus-gap)))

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
;; What build gives is marked as that control (element-control), and so is what pass makes for one with #:wraps?.
;; #:without names the primitive's properties that are not the caller's to give.
;; (define-control name prim own build) defines name as this, with the same options in any place, and as what checks the keywords it is
;; called with while the caller's module compiles, as define-element's constructor does: own is a (properties ...) or a list from
;; define-properties, and #:without a quoted list.
(define placing-keywords
  (append '(#:key #:visible? #:enabled? #:width #:height #:min-width #:min-height #:max-width #:max-height
            #:grow #:align-self #:grid-row #:grid-column #:row-span #:column-span)
          (for/list ([p (in-list (type-properties base-type))] #:when (property-spec-inherits? p))
            (string->keyword (symbol->string (property-spec-name p))))))
(define-syntax (define-control stx)
  (syntax-case stx ()
    [(_ name prim given ...)
     (let loop ([rest (syntax->list #'(given ...))] [hidden #''()] [own #f])
       (cond
         [(null? rest)
          (unless own (raise-syntax-error #f "needs its own properties, which may be '(), and a procedure that builds it" stx))
          #`(define-constructor name prim #,own #,hidden (control-procedure 'name prim given ...))]
         [(and (keyword? (syntax-e (car rest))) (pair? (cdr rest)))
          (loop (cddr rest) (if (eq? (syntax-e (car rest)) '#:without) (cadr rest) hidden) own)]
         [else (loop (cdr rest) hidden (or own (car rest)))]))]))
(define (control-procedure name prim own build #:wraps? [wraps? #f] #:without [without '()])
  (define mine (for/hasheq ([p (in-list own)]) (values (property-keyword p) p)))
  (define defaults (for/hasheq ([(k p) (in-hash mine)] #:unless (property-spec-required? p)) (values k (property-spec-default p))))
  (define taken (if wraps? 3 2))      ; what build gets besides the caller's own
  (define proc
    (make-keyword-procedure
     (lambda (ks vs . args)
       (unless (procedure-arity-includes? build (+ taken (length args)))
         (placed (raise-arguments-error name "called with a wrong number of arguments beside its options"
                                        "expected" (unquoted-printing-string (own-arity (procedure-arity build) taken)) "given" (length args))))
       (define opts
         (for/fold ([h defaults]) ([k (in-list ks)] [v (in-list vs)] #:when (hash-has-key? mine k))
           (check-argument name (hash-ref mine k) v)
           (hash-set h k v)))
       (define given (for/list ([k (in-list ks)] [v (in-list vs)] #:unless (hash-has-key? mine k)) (cons k v)))
       (define el
        (cond
         [wraps?
          (define-values (placing others) (partition (lambda (p) (memq (car p) placing-keywords)) given))
          (apply build opts (passing others name) (passing placing) args)]
         [else (apply build opts (passing given) args)]))
       (when (element? el) (mark-control! el name))
       el)))
  (element-constructor-of name proc prim #:own own #:without without #:result element?))
;; For an error: how many arguments the caller gives of what a procedure takes
(define (own-arity a taken)
  (cond [(list? a) (apply string-append (add-between (map (lambda (one) (own-arity one taken)) a) " or "))]
        [(arity-at-least? a) (format "at least ~a" (max 0 (- (arity-at-least-value a) taken)))]
        [else (format "~a" (- a taken))]))
;; Calls a constructor with the keywords it is given, over which `given` win, a list of (cons keyword value). control: what
;; the element that is made is part of, and stands for where the panel around it means nothing of its own.
(define (passing given [control #f])
  (make-keyword-procedure
   (lambda (ks vs ctor . xs)
     (define merged
       (for/fold ([h (for/hasheq ([k (in-list ks)] [v (in-list vs)]) (values k v))])
                 ([p (in-list given)])
         (hash-set h (car p) (cdr p))))
     (define sorted (sort (hash-keys merged) keyword<?))
     (define v (keyword-apply ctor sorted (map (lambda (k) (hash-ref merged k)) sorted) xs))
     (when (and control (element? v)) (mark-control! v control))
     v)))

