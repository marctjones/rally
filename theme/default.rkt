#lang racket/base
;; Rally's default theme (layer 5; design §6 and §10): Fluent-inspired tokens on three axes, and one
;; element style per class. A theme requires no host and no control module: it names control
;; classes and parts by symbol.
;;
;;   (fluent-theme #:scheme 'light #:accent #f #:density 'compact #:os <this system>
;;                 #:reduced-motion? #f #:font-face #f)
;;       scheme: light, dark or high-contrast; accent: the system's accent colour, or #f for the
;;       default; density: compact (24 px controls), normal (32) or touch (40); font-face: #f for
;;       Inter (bundled, fonts.rkt) or the system font where Inter cannot be registered
;;   light-theme  dark-theme  high-contrast-theme     the default accent, compact, this system
;;   default-control-themes                           class -> rules
;;   semantic-roles                                   the role names every theme defines
;;   motion-durations  type-sizes                     the motion and type tokens
;;
;; Colours, three layers (design §10, "Tokens"):
;;   palette     the Fluent 2 (WinUI 3) tokens, imported from a pinned Avalonia release by
;;               tools/import-fluent-tokens.rkt into fluent-tokens.rkt, under their own names
;;               (text-fill-color-primary, control-fill-color-default, ...), and an accent ramp
;;               computed from the accent as Avalonia computes it;
;;   semantic    Rally's short roles (text, text-2, surface, control, accent, ...), each one a
;;               palette token, which the element styles and Rackmac name;
;;   component   the element styles below: rules that pick roles per state, part and style class.
;; A translucent token is flattened onto the window's ground: Rally draws on one opaque canvas.
;; High contrast is Rally's own: every token maps to one of eight system colours, modelled on
;; Windows' "High Contrast Black", so a test can hold its text to 7:1.
(require racket/class racket/draw "../theme.rkt" "../style.rkt" "../color.rkt" "../fonts.rkt" "fluent-tokens.rkt")
(provide fluent-theme light-theme dark-theme high-contrast-theme default-control-themes
         semantic-roles motion-durations type-sizes)

;; ---- element styles ---------------------------------------------------------------------------------

;; One element style per class, in the order the rules apply (the last match wins).
(define default-control-themes
  (hasheq
   'text
   (list (rule* 'foreground 'text)
         (rule* #:class 'secondary 'foreground 'text-2)
         (rule* #:class 'heading 'font 'body-strong)
         (rule* #:class 'caption 'font 'caption 'foreground 'text-2)
         (rule* #:class 'subtitle 'font 'subtitle)
         (rule* #:class 'title 'font 'title)
         ;; a status that matters: a find bar's count, a field's complaint
         (rule* #:class 'accent 'foreground 'accent-text)
         (rule* #:class 'error 'foreground 'error)
         (rule* #:states '(disabled) 'foreground 'text-disabled))
   'button
   (list (rule* 'background 'control 'border 'stroke 'foreground 'text 'radius 'radius-md 'padding-x 14)
         (rule* #:states '(hover) 'background 'control-hover)
         (rule* #:states '(pressed) 'background 'control-pressed 'foreground 'text-2)
         (rule* #:class 'accent 'background 'accent 'border 'accent 'foreground 'on-accent)
         (rule* #:class 'accent #:states '(hover) 'background 'accent-hover 'border 'accent-hover)
         (rule* #:class 'accent #:states '(pressed) 'background 'accent-pressed 'border 'accent-pressed)
         (rule* #:class 'subtle 'background #f 'border #f)
         (rule* #:class 'subtle #:states '(hover) 'background 'subtle-hover)
         (rule* #:class 'subtle #:states '(pressed) 'background 'subtle-pressed)
         (rule* #:states '(disabled) 'background 'control-disabled 'border 'stroke 'foreground 'text-disabled))
   'checkbox
   (list (rule* 'foreground 'text)
         (rule* #:states '(disabled) 'foreground 'text-disabled)
         (rule* #:part 'box 'background 'control 'border 'stroke-strong 'foreground 'on-accent
                'radius 'radius-sm 'focus 'accent)
         (rule* #:part 'box #:states '(hover) 'background 'control-hover)
         (rule* #:part 'box #:states '(pressed) 'background 'control-pressed)
         (rule* #:part 'box #:states '(checked) 'background 'accent 'border 'accent)
         (rule* #:part 'box #:states '(checked hover) 'background 'accent-hover 'border 'accent-hover)
         (rule* #:part 'box #:states '(checked pressed) 'background 'accent-pressed 'border 'accent-pressed)
         (rule* #:part 'box #:states '(disabled) 'background 'control-disabled 'border 'stroke)
         (rule* #:part 'box #:states '(checked disabled) 'background 'text-disabled 'border 'text-disabled))
   'text-field
   (list (rule* 'background 'surface 'border 'stroke-strong 'foreground 'text 'radius 'radius-sm)
         (rule* #:states '(hover) 'border 'text-2)
         (rule* #:states '(focused) 'border 'stroke-strong)
         (rule* #:states '(disabled) 'background 'control-disabled 'border 'stroke 'foreground 'text-disabled)
         (rule* #:part 'selection 'background 'selection 'foreground 'on-selection)
         (rule* #:part 'placeholder 'foreground 'text-2))
   'choice
   (list (rule* 'background 'control 'border 'stroke 'foreground 'text 'radius 'radius-sm)
         (rule* #:states '(hover) 'background 'control-hover)
         (rule* #:states '(pressed) 'background 'control-pressed)
         (rule* #:states '(disabled) 'background 'control-disabled 'foreground 'text-disabled))
   'menu
   (list (rule* 'background 'surface 'border 'stroke 'foreground 'text 'radius 'radius-md)
         (rule* #:part 'selected 'background 'subtle-hover 'foreground 'text)
         (rule* #:part 'detail 'foreground 'text-2)
         (rule* #:part 'disabled 'foreground 'text-disabled))
   ;; a drawn menu bar (Windows, Linux): the band and its bottom line, a title's highlight
   'menu-strip
   (list (rule* 'background #f 'border 'divider 'foreground 'text 'radius 'radius-sm)
         (rule* #:part 'hover 'background 'subtle-hover 'foreground 'text)
         (rule* #:part 'open 'background 'subtle-pressed 'foreground 'text))
   'scroll-area
   (list (rule* 'border 'stroke-strong))
   'icon
   (list (rule* 'foreground 'text)
         (rule* #:states '(disabled) 'foreground 'text-disabled))
   'icon-button
   (list (rule* 'background #f 'border #f 'foreground 'text 'radius 'radius-md 'padding-x 4)
         (rule* #:states '(hover) 'background 'subtle-hover)
         (rule* #:states '(pressed) 'background 'subtle-pressed 'foreground 'text-2)
         (rule* #:states '(checked) 'background 'accent 'foreground 'on-accent)
         (rule* #:states '(checked hover) 'background 'accent-hover)
         (rule* #:states '(checked pressed) 'background 'accent-pressed 'foreground 'on-accent)
         (rule* #:class 'accent 'background 'accent 'border 'accent 'foreground 'on-accent)
         (rule* #:states '(disabled) 'background #f 'foreground 'text-disabled))
   'toolbar
   (list (rule* 'background #f 'border #f)
         (rule* #:class 'status 'background 'surface 'border 'divider 'foreground 'text-2))
   'toolbar-separator
   (list (rule* 'border 'divider 'foreground #f))   ; decorative: WCAG asks no contrast of it
   'tabs
   (list (rule* 'background #f 'border 'divider 'foreground 'text-2 'radius 'radius-md)
         (rule* #:states '(disabled) 'foreground 'text-disabled)
         (rule* #:part 'hover-tab 'background 'subtle-hover 'foreground 'text)
         (rule* #:part 'selected-tab 'foreground 'text 'font 'body-strong)
         (rule* #:part 'indicator 'background 'accent))
   'split-pane
   (list (rule* 'background 'divider)
         (rule* #:states '(hover) 'background 'stroke-strong)
         (rule* #:states '(pressed) 'background 'accent)
         (rule* #:states '(focused) 'background 'accent))
   'list-view
   (list (rule* 'background #f 'border #f 'foreground 'text 'radius 'radius-sm)
         (rule* #:states '(disabled) 'foreground 'text-disabled)
         (rule* #:part 'hover 'background 'subtle-hover 'foreground 'text)
         (rule* #:part 'selected 'background 'subtle-hover 'foreground 'text)
         (rule* #:part 'selected-hover 'background 'subtle-pressed 'foreground 'text)
         (rule* #:part 'indicator 'background 'accent)
         (rule* #:part 'expander 'foreground 'text-2)
         (rule* #:part 'expander #:states '(disabled) 'foreground 'text-disabled)
         (rule* #:part 'detail 'foreground 'text-2)
         (rule* #:part 'disabled 'foreground 'text-disabled))
   ;; the data grid: cells on the surface, lines between them, letters and numbers in a band
   'grid-view
   (list (rule* 'background 'surface 'border 'stroke 'foreground 'text)
         (rule* #:states '(disabled) 'foreground 'text-disabled)
         (rule* #:part 'gridline 'border 'divider)
         (rule* #:part 'heading 'background 'control 'foreground 'text-2 'border 'stroke)
         (rule* #:part 'heading-selected 'background 'subtle-pressed 'foreground 'text)
         (rule* #:part 'header 'font 'body-strong)
         (rule* #:part 'row-header 'background 'control 'font 'body-strong)
         (rule* #:part 'section 'background 'subtle-hover 'font 'body-strong)
         (rule* #:part 'selected 'background 'selection 'foreground 'on-selection)
         (rule* #:part 'active 'border 'text-2)
         (rule* #:part 'editor 'background 'surface 'border 'accent 'foreground 'text 'radius 0)
         (rule* #:part 'editor-selection 'background 'selection 'foreground 'on-selection))
   ;; a list in a popup (a choice's): a surface with a border
   'popup-list
   (list (rule* 'background 'surface 'border 'stroke 'foreground 'text 'radius 'radius-md)
         (rule* #:part 'hover 'background 'subtle-hover 'foreground 'text)
         (rule* #:part 'selected 'background 'subtle-hover 'foreground 'text)
         (rule* #:part 'selected-hover 'background 'subtle-pressed 'foreground 'text)
         (rule* #:part 'indicator 'background 'accent)
         (rule* #:part 'disabled 'foreground 'text-disabled))
   'tab-list
   (list (rule* 'background #f 'border 'divider 'foreground 'text-2 'radius 'radius-md)
         (rule* #:states '(disabled) 'foreground 'text-disabled)
         (rule* #:part 'hover 'background 'subtle-hover 'foreground 'text)
         (rule* #:part 'selected 'foreground 'text 'font 'body-strong)
         (rule* #:part 'selected-hover 'background 'subtle-hover 'foreground 'text 'font 'body-strong)
         (rule* #:part 'indicator 'background 'accent)
         (rule* #:part 'disabled 'foreground 'text-disabled))))

;; ---- tokens -------------------------------------------------------------------------------------------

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
    (accent-text     accent-text-fill-color-primary)
    (on-accent       text-on-accent-fill-color-primary)
    (focus-outer     focus-stroke-color-outer)
    (focus-inner     focus-stroke-color-inner)
    (success         system-fill-color-success)
    (caution         system-fill-color-caution)
    (error           system-fill-color-critical)
    (smoke           smoke-fill-color-default)))
(define semantic-roles (append (map car semantic) '(selection on-selection shadow)))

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
             'dark1 (shade a (- (step 'dark1step))) 'dark2 (shade a (- (step 'dark2step)))
             'dark3 (shade a (- (step 'dark3step))) 'light1 (shade a (step 'light1step))
             'light2 (shade a (step 'light2step)) 'light3 (shade a (step 'light3step)))]))

;; Every palette token of a light or dark scheme, opaque, on the window's ground.
(define (fluent-colors scheme accent)
  (define pal (hash-ref fluent-palette scheme))
  (define shades (accent-shades accent))
  (define ground (parse-color (hash-ref pal 'solid-background-fill-color-base)))
  (define tokens
    (for/fold ([h (for/hasheq ([(k v) (in-hash pal)]) (values k (over (parse-color v) ground)))])
              ([(k v) (in-hash (hash-ref fluent-accent-tokens scheme))])
      (define c (parse-color (hash-ref shades (car v))))
      (hash-set h k (over (make-object color% (send c red) (send c green) (send c blue) (cadr v)) ground))))
  (define roles
    (for/hasheq ([r (in-list semantic)]) (values (car r) (hash-ref tokens (cadr r)))))
  (for/fold ([h (hash-union tokens roles)])
            ([(k v) (in-hash (hasheq 'selection (over (hash-ref shades (if (eq? scheme 'light) 'light3 'dark2)) ground)
                                     'on-selection (hash-ref tokens 'text-fill-color-primary)
                                     'shadow (make-object color% 0 0 0 (if (eq? scheme 'light) 0.14 0.26))))])
    (hash-set h k v)))

(define (hash-union a b) (for/fold ([a a]) ([(k v) (in-hash b)]) (hash-set a k v)))

;; High contrast: eight system colours, modelled on Windows' "High Contrast Black".
(define hc
  (hasheq 'window "#000000" 'window-text "#FFFFFF" 'highlight "#1AEBFF" 'highlight-text "#000000"
          'gray-text "#3FF23F" 'button-face "#000000" 'button-text "#FFFFFF" 'hotlight "#FFFF00"))
(define (hc-token name)
  (define s (symbol->string name))
  (define (has? rx) (regexp-match? rx s))
  (hash-ref hc
            (cond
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
(define (high-contrast-colors)
  (define tokens (for/hasheq ([k (in-hash-keys (hash-ref fluent-palette 'light))]) (values k (parse-color (hc-token k)))))
  (define all (for/fold ([h tokens]) ([k (in-hash-keys (hash-ref fluent-accent-tokens 'light))])
                (hash-set h k (parse-color (hc-token k)))))
  (define roles (for/hasheq ([r (in-list semantic)]) (values (car r) (hash-ref all (cadr r)))))
  (hash-union (hash-union all roles)
              (hasheq 'selection (parse-color (hash-ref hc 'highlight))
                      'on-selection (parse-color (hash-ref hc 'highlight-text))
                      ;; hover and pressed fills are hues, not greys, in high contrast: a visible change
                      'control-hover (parse-color "#1A1A1A") 'control-pressed (parse-color "#333333")
                      'subtle-hover (parse-color "#1A1A1A") 'subtle-pressed (parse-color "#333333")
                      'line-highlight (parse-color "#1A1A1A")
                      'accent-hover (parse-color (hash-ref hc 'hotlight)) 'accent-pressed (parse-color (hash-ref hc 'hotlight))
                      'shadow (make-object color% 0 0 0 0.0))))

;; ---- metrics, type and motion ---------------------------------------------------------------------------

(define density-metrics
  (hasheq 'compact (hasheq 'control-height 24 'list-row-pad 2 'list-pad 4)
          'normal  (hasheq 'control-height 32 'list-row-pad 6 'list-pad 4)
          'touch   (hasheq 'control-height 40 'list-row-pad 10 'list-pad 6)))
;; macOS draws slightly rounder corners (design §10, per-platform adaptation).
(define (radii os) (if (eq? os 'macos) (hasheq 'radius-sm 5 'radius-md 6 'radius-lg 10) (hasheq 'radius-sm 4 'radius-md 4 'radius-lg 8)))

;; Type ramp (design §10): pixel sizes; body-strong is body in semibold.
(define type-sizes (hasheq 'caption 12 'body 14 'body-strong 14 'subtitle 20 'title 28 'display 40))
;; Motion (design §10): durations in milliseconds, all zero under reduced motion.
(define motion-durations (hasheq 'faster 83 'fast 167 'normal 250 'slow 500))

(define (type-ramp face)
  (define (font px weight)
    (if face
        (make-font #:face face #:size px #:size-in-pixels? #t #:weight weight)
        (make-font #:family 'system #:size px #:size-in-pixels? #t #:weight weight)))
  (for/hasheq ([(role px) (in-hash type-sizes)])
    (values role (font px (if (memq role '(body-strong subtitle title display)) 600 'normal)))))

(define this-os (case (system-type 'os) [(macosx) 'macos] [(windows) 'windows] [else 'linux]))

(define (fluent-theme #:scheme [scheme 'light] #:accent [accent #f] #:density [density 'compact]
                      #:os [os this-os] #:reduced-motion? [reduced-motion? #f] #:font-face [face #f])
  (unless (memq scheme '(light dark high-contrast))
    (raise-argument-error 'fluent-theme "(or/c 'light 'dark 'high-contrast)" scheme))
  (unless (hash-ref density-metrics density #f)
    (raise-argument-error 'fluent-theme "(or/c 'compact 'normal 'touch)" density))
  (define ramp (type-ramp (or face (ensure-inter!))))
  (make-theme
   #:font (hash-ref ramp 'body)
   #:bold-font (hash-ref ramp 'body-strong)
   #:type ramp
   #:controls default-control-themes
   #:metrics (hash-union (hash-union (hash-ref density-metrics density) (radii os))
                         (for/hasheq ([(k v) (in-hash motion-durations)])
                           (values (string->symbol (format "motion-~a" k)) (if reduced-motion? 0 v))))
   #:axes (hasheq 'scheme scheme 'density density 'os os 'reduced-motion? reduced-motion?
                  'primary-modifier (if (eq? os 'macos) 'cmd 'ctrl)
                  'dialog-buttons (if (eq? os 'windows) '(ok cancel) '(cancel ok))
                  'overlay-scrollbars? (eq? os 'macos))
   #:colors (if (eq? scheme 'high-contrast) (high-contrast-colors) (fluent-colors scheme accent))))

(define light-theme (fluent-theme #:scheme 'light))
(define dark-theme (fluent-theme #:scheme 'dark))
(define high-contrast-theme (fluent-theme #:scheme 'high-contrast))
