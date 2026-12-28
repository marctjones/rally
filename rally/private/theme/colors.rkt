#lang racket/base
;; The colours of Rally's themes (layer 5; docs/DESIGN.md §10): the roles that the styles name (controls.rkt), and their
;; values for a scheme and an accent.
;;
;;   semantic-roles                       the role names every theme defines
;;   (scheme-colors scheme accent os)     role -> colour: light, dark, high-contrast or high-contrast-light
;;   (legible-accent scheme accent)       that accent, darker or lighter until text on it, and text of it, can be read
;;   (color-token scheme name)            a palette token of a light or dark scheme, as Fluent writes it
;;   (hash-union a b ...)                 the entries of all; a later one's stands
;;
;; Colours, three layers (design §10, "Tokens"):
;;   palette     the Fluent 2 (WinUI 3) tokens, imported from a pinned Avalonia release by
;;               rally-tools/import-fluent-tokens.rkt into fluent-tokens.rkt, under their own names
;;               (text-fill-color-primary, control-fill-color-default, ...), and an accent ramp
;;               computed from the accent as Avalonia computes it;
;;   semantic    Rally's short roles (text, text-2, surface, control, accent, ...), each one a
;;               palette token, which the element styles and Rackmac name;
;;   component   the element styles (controls.rkt): rules that pick roles per state, part and style class.
;; A translucent token is flattened onto the window's ground, but for smoke, which dims what is under it.
;; High contrast is Rally's own: every token maps to one of eight system colours, modelled on
;; Windows' "High Contrast Black" and "High Contrast White", so a test can hold its text to 7:1.
(require "../drawing/color.rkt" "../drawing/paint.rkt" "fluent-tokens.rkt")
(provide semantic-roles scheme-colors legible-accent color-token hash-union)

;; Rally's semantic roles: role -> the palette token it is, per scheme where they differ.
(define semantic
  `((window          solid-background-fill-color-base)
    (surface         solid-background-fill-color-quarternary)
    (control         control-fill-color-default)
    (control-hover   control-fill-color-secondary)
    (control-pressed control-fill-color-tertiary)
    (control-disabled control-fill-color-disabled)
    (subtle-hover    subtle-fill-color-secondary)
    (subtle-pressed  subtle-fill-color-tertiary)
    (text            text-fill-color-primary)
    (text-2          text-fill-color-secondary)
    (text-disabled   text-fill-color-disabled)
    (stroke          control-stroke-color-default)
    (stroke-strong   control-strong-stroke-color-default)
    (divider         divider-stroke-color-default)
    (line-highlight  subtle-fill-color-secondary)
    (accent          accent-fill-color-default)
    (accent-hover    accent-fill-color-secondary)
    (accent-pressed  accent-fill-color-tertiary)
    (accent-disabled accent-fill-color-disabled)
    (accent-text     accent-text-fill-color-primary)
    (on-accent       text-on-accent-fill-color-primary)
    (on-accent-disabled text-on-accent-fill-color-disabled)
    (focus-outer     focus-stroke-color-outer)
    (focus-inner     focus-stroke-color-inner)
    (success         system-fill-color-success)
    (caution         system-fill-color-caution)
    (error           system-fill-color-critical)
    (strip-line      control-strong-stroke-color-disabled)
    (match           system-fill-color-caution-background)
    (smoke           smoke-fill-color-default)))
(define semantic-roles (append (map car semantic) '(selection on-selection row-selection on-row-selection selection-ground row-hover focus-ring focus-ring-inner typing-ring shadow)))

;; The accent's seven shades: base, dark1..3, light1..3.
(define (accent-shades accent)
  (cond
    [(not accent)
     (hash-set (for/hasheq ([(k v) (in-hash fluent-default-accent-shades)]) (values k (parse-color v)))
               'base (parse-color fluent-default-accent))]
    [else
     (define a (parse-color accent))
     (define (step k) (hash-ref fluent-accent-steps k))
     (hasheq 'base a
             'dark1 (color-shade a (- (step 'dark1step))) 'dark2 (color-shade a (- (step 'dark2step)))
             'dark3 (color-shade a (- (step 'dark3step))) 'light1 (color-shade a (step 'light1step))
             'light2 (color-shade a (step 'light2step)) 'light3 (color-shade a (step 'light3step)))]))

;; Every palette token of a light or dark scheme, opaque, on the window's ground. The roles that no token is:
;;   selection, on-selection          what is selected in a text or a grid, and in a list that does not have the focus
;;   row-selection, on-row-selection  a selected row of the list with the focus: on macOS the accent, as AppKit draws it
;;   selection-ground                 a selected row that a view of #:row's is on, which keeps the colours it has
;;   subtle-pressed                   the fill under the pointer three times over: Fluent's own is fainter than that one
(define (fluent-colors scheme accent)
  (define pal (hash-ref fluent-palette scheme))
  (define shades (accent-shades accent))
  (define ground (parse-color (hash-ref pal 'solid-background-fill-color-base)))
  (define tokens
    (for/fold ([h (for/hasheq ([(k v) (in-hash pal)]) (values k (color-over (parse-color v) ground)))])
              ([(k v) (in-hash (hash-ref fluent-accent-tokens scheme))])
      (define c (parse-color (hash-ref shades (car v))))
      (hash-set h k (color-over (color-with-alpha c (cadr v)) ground))))
  (define roles
    (for/hasheq ([r (in-list semantic)]) (values (car r) (hash-ref tokens (cadr r)))))
  (define-values (away back) (if (eq? scheme 'light) (values 0.02 -0.02) (values -0.02 0.02)))   ; from the text's colour, and to it
  (define (text-readable? c) (readable? (hash-ref tokens 'text-fill-color-primary) c))
  ;; the ground of what is selected: text on it can be read, and it is told from the fill under the pointer, which a grey accent's
  ;; shade is close to in a light scheme (rally #421)
  (define selection
    (shade-until (shade-until (color-over (hash-ref shades (if (eq? scheme 'light) 'light3 'dark2)) ground) away text-readable?)
                 back (lambda (c) (and (text-readable? c) (>= (color-distance c (hash-ref roles 'subtle-hover)) grounds-apart)))))
  (for/fold ([h (hash-union tokens roles)])
            ([(k v) (in-hash (hasheq 'selection selection
                                     'on-selection (hash-ref tokens 'text-fill-color-primary)
                                     'subtle-pressed (let ([hover (hash-ref pal 'subtle-fill-color-secondary)])
                                                       (for/fold ([under ground]) ([_ 3]) (color-over (parse-color hover) under)))
                                     'smoke (parse-color (hash-ref pal 'smoke-fill-color-default))
                                     'shadow (rgba 0 0 0 (if (eq? scheme 'light) 0.14 0.26))))])
    (hash-set h k v)))
;; colours with the roles of a selected row, which each system has its own way with. Secondary text too can be read on
;; the ground that a row's elements are on.
(define (with-row-selection h scheme os)
  (define-values (ground ink) (if (eq? os 'macos) (values 'accent 'on-accent) (values 'selection 'on-selection)))
  ;; subtle-hover is flattened onto the window. A list's ground is surface, and in a dark scheme the two are nearly the same.
  (define surface (hash-ref h 'surface))
  (define hover (hash-ref h 'subtle-hover))
  (hash-set* h 'row-selection (hash-ref h ground) 'on-row-selection (hash-ref h ink)
             'selection-ground (shade-until (hash-ref h 'selection) (if (eq? scheme 'light) 0.02 -0.02)
                                            (lambda (c) (readable? (hash-ref h 'text-2) c)))
             'row-hover (if (>= (color-distance hover surface) 4)
                            hover
                            (shade-until hover (if (eq? scheme 'light) -0.02 0.02)
                                         (lambda (c) (>= (color-distance c surface) 4))))))

;; colours with the focus ring of Windows, near black with white inside it, and the other way round in a dark scheme.
;; macOS's own is the accent at half its strength: here as much of it as shows on what a control stands on (3 to 1), and so
;; still another colour than an accent button's, which it touches. A text's ring there is the same. Elsewhere, and in high
;; contrast, the ring is the accent's, as make-theme has it.
(define (with-focus-ring h os)
  (cond [(eq? os 'windows) (hash-set* h 'focus-ring (hash-ref h 'focus-outer) 'focus-ring-inner (hash-ref h 'focus-inner))]
        [(eq? os 'macos)
         (define accent (hash-ref h 'accent))
         (define grounds (list (hash-ref h 'window) (hash-ref h 'surface)))
         (define (shows? c) (for/and ([g (in-list grounds)]) (>= (contrast-ratio c g) 3.2)))
         (define ring
           (or (for/first ([strength (in-range 50 100 5)]
                           #:do [(define c (color-over (color-with-alpha accent (/ strength 100.0)) (car grounds)))]
                           #:when (shows? c))
                 c)
               ;; an accent that shows too little itself, as a light yellow
               (shade-until accent (if (> (relative-luminance (car grounds)) 0.5) -0.02 0.02) shows?)))
         (hash-set* h 'focus-ring ring 'typing-ring ring)]
        [else h]))

;; c, made lighter or darker by dl at a time until ok? is true of it; c as it is when it never is.
(define (shade-until c dl ok?)
  (or (for/first ([i (in-range 51)] #:do [(define s (if (zero? i) c (color-shade c (* i dl))))] #:when (ok? s)) s) c))
(define (readable? text ground) (>= (contrast-ratio text ground) 4.5))
;; How far apart two colours look: their distance in CIE Lab, where one of about 2 can just be seen. Two grounds that mean
;; different things are told apart at a glance at 10; the 12 leaves room for rounding.
(define grounds-apart 12)
(define (color-distance a b)
  (define (lab c)
    (define (linear v) (let ([s (/ v 255.0)]) (if (<= s 0.04045) (/ s 12.92) (expt (/ (+ s 0.055) 1.055) 2.4))))
    (define-values (r g b) (values (linear (rgba-red c)) (linear (rgba-green c)) (linear (rgba-blue c))))
    (define (f t) (if (> t 0.008856) (expt t 1/3) (+ (* 7.787 t) 16/116)))
    (define x (f (/ (+ (* 0.4124 r) (* 0.3576 g) (* 0.1805 b)) 0.9505)))
    (define y (f (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b))))
    (define z (f (/ (+ (* 0.0193 r) (* 0.1192 g) (* 0.9505 b)) 1.089)))
    (list (- (* 116 y) 16) (* 500 (- x y)) (* 200 (- y z))))
  (sqrt (for/sum ([p (in-list (lab a))] [q (in-list (lab b))]) (* (- p q) (- p q)))))

(define (hash-union a . more) (for*/fold ([a a]) ([b (in-list more)] [(k v) (in-hash b)]) (hash-set a k v)))

;; High contrast: eight system colours, and the fills under the pointer and pressed, which are greys.
(define hc-black
  (hasheq 'hover "#1A1A1A" 'pressed "#333333"
           'window "#000000" 'window-text "#FFFFFF" 'highlight "#1AEBFF" 'highlight-text "#000000"
          'gray-text "#3FF23F" 'button-face "#000000" 'button-text "#FFFFFF" 'hotlight "#FFFF00"))
(define hc-white
  (hasheq 'hover "#E6E6E6" 'pressed "#CCCCCC"
          'window "#FFFFFF" 'window-text "#000000" 'highlight "#37006E" 'highlight-text "#FFFFFF"
          'gray-text "#600000" 'button-face "#FFFFFF" 'button-text "#000000" 'hotlight "#00009F"))
(define (hc-token hc name)
  (define s (symbol->string name))
  (define (has? rx) (regexp-match? rx s))
  (hash-ref hc
            (cond
              ;; the ground of a disabled control, on which its text is the gray one
              [(has? #rx"^control-(alt-)?fill-color-disabled") 'button-face]
              [(has? #rx"accent-fill-color-disabled") 'button-face]
              [(has? #rx"text-on-accent-fill-color-disabled") 'gray-text]
              [(has? #rx"disabled") 'gray-text]
              [(has? #rx"^text-on-accent|on-accent-fill") 'highlight-text]
              [(has? #rx"^accent-text") 'hotlight]
              [(has? #rx"^accent-|attention$") 'highlight]
              [(has? #rx"^text-fill-color-inverse") 'window]
              [(has? #rx"^text-fill|^focus-stroke-color-outer") 'window-text]
              [(has? #rx"stroke") 'button-text]
              [(has? #rx"^system-fill-color-(success|caution|critical)$") 'hotlight]
              [(has? #rx"^control-strong-fill") 'button-text]
              [(has? #rx"^(control|subtle|control-alt)-fill") 'button-face]
              [else 'window])))
(define (high-contrast-colors hc)
  (define (of name) (parse-color (hash-ref hc name)))
  (define tokens (for/hasheq ([k (in-hash-keys (hash-ref fluent-palette 'light))]) (values k (parse-color (hc-token hc k)))))
  (define all (for/fold ([h tokens]) ([k (in-hash-keys (hash-ref fluent-accent-tokens 'light))])
                (hash-set h k (parse-color (hc-token hc k)))))
  (define roles (for/hasheq ([r (in-list semantic)]) (values (car r) (hash-ref all (cadr r)))))
  (hash-union (hash-union all roles)
              (hasheq 'selection (of 'highlight) 'on-selection (of 'highlight-text)
                      'row-selection (of 'highlight) 'on-row-selection (of 'highlight-text) 'selection-ground (of 'pressed)
                      'control-hover (of 'hover) 'control-pressed (of 'pressed)
                      'subtle-hover (of 'hover) 'subtle-pressed (of 'pressed) 'row-hover (of 'hover)
                      'line-highlight (of 'hover) 'match (of 'pressed) 'strip-line (of 'button-text)
                      'accent-hover (of 'hotlight) 'accent-pressed (of 'window-text)
                      'shadow (rgba 0 0 0 0.0))))

;; The colours of a scheme on a system.
(define (scheme-colors scheme accent os)
  (case scheme
    [(high-contrast) (high-contrast-colors hc-black)]
    [(high-contrast-light) (high-contrast-colors hc-white)]
    [else (with-focus-ring (with-row-selection (fluent-colors scheme accent) scheme os) os)]))

;; An accent is any colour, yellow for one: it is taken darker (lighter in a dark scheme) until text on it, and text of it,
;; can be read.
(define (legible-accent scheme accent)
  (define (legible? c)
    (define roles (fluent-colors scheme c))
    (for/and ([pair (in-list '((on-accent accent) (on-accent accent-hover) (on-accent accent-pressed)
                               (accent-text surface) (accent-text window)
                               (accent surface) (accent subtle-pressed) (accent-hover surface) (accent-pressed surface)))])
      (readable? (hash-ref roles (car pair)) (hash-ref roles (cadr pair)))))
  (shade-until accent (if (eq? scheme 'light) -0.02 0.02) legible?))

(define (color-token scheme name) (hash-ref (hash-ref fluent-palette scheme) name))
