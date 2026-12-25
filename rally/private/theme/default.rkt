#lang racket/base
;; Rally's default theme (layer 5; design §6 and §10): Fluent-inspired tokens on three axes, and one
;; element style per element type. It requires no host. It requires the modules of the controls for the names they
;; declare that a style may use (style.rkt), and names their types by symbol.
;;
;;   (fluent-theme #:scheme 'light #:accent #f #:density 'compact #:os <this system>
;;                 #:reduced-motion? #f #:reduced-transparency? #f #:font-face #f #:text-scale 1)
;;       scheme: light, dark, high-contrast or high-contrast-light; accent: the system's accent colour, or #f for the
;;       default; density: compact (24 px controls), normal (32) or touch (40); font-face: #f for
;;       Inter (bundled, fonts.rkt) or the system font where Inter cannot be registered;
;;       text-scale: all text, and the controls that hold it, so many times as large
;;   (system-theme look #:density 'compact)           that theme as the desktop asks for it (system-look.rkt)
;;   light-theme  dark-theme  high-contrast-theme     the default accent, compact, this system
;;   default-control-themes                           type name -> rules
;;   semantic-roles                                   the role names every theme defines
;;   effect-names                                     the outline and the shadows every theme defines (below)
;;   motion-durations  type-sizes                     the motion and type tokens
;;
;; Colours, three layers (design §10, "Tokens"):
;;   palette     the Fluent 2 (WinUI 3) tokens, imported from a pinned Avalonia release by
;;               rally-tools/import-fluent-tokens.rkt into fluent-tokens.rkt, under their own names
;;               (text-fill-color-primary, control-fill-color-default, ...), and an accent ramp
;;               computed from the accent as Avalonia computes it;
;;   semantic    Rally's short roles (text, text-2, surface, control, accent, ...), each one a
;;               palette token, which the element styles and Rackmac name;
;;   component   the element styles below: rules that pick roles per state, part and style class.
;; A translucent token is flattened onto the window's ground, but for smoke, which dims what is under it.
;; High contrast is Rally's own: every token maps to one of eight system colours, modelled on
;; Windows' "High Contrast Black" and "High Contrast White", so a test can hold its text to 7:1.
(require (only-in racket/string string-split) "../base/this-system.rkt" "../drawing/theme.rkt" "../drawing/font.rkt" "../mechanisms/style.rkt" "../drawing/motion.rkt" "../drawing/color.rkt" "../drawing/paint.rkt" (only-in "../drawing/effect.rkt" blur-filter) "../drawing/material.rkt" "../drawing/fonts.rkt" "../drawing/system-look.rkt" "fluent-tokens.rkt"
         (only-in "../elements/slider.rkt" slider-style-names) (only-in "../elements/progress.rkt" progress-style-names)
         (only-in "../elements/text-field.rkt" text-field-style-names) (only-in "../elements/stepper.rkt" stepper-style-names)
         (only-in "../elements/text-view.rkt" text-view-style-names) (only-in "../elements/menu-strip.rkt" menu-strip-style-names)
         (only-in "../elements/dialog.rkt" dialog-layer-style-names)
         (only-in "../elements/dock.rkt" dock-tab-style-names) (only-in "../elements/grid-view.rkt" grid-view-style-names)
         (only-in "../elements/list-view.rkt" list-view-style-names popup-list-style-names tab-list-style-names)
         (only-in "../controls/simple.rkt" checkbox-style-names switch-style-names radio-button-style-names)
         (only-in "../controls/menu.rkt" menu-style-names) (only-in "../controls/icon-button.rkt" icon-button-style-names)
         (only-in "../controls/toolbar.rkt" toolbar-style-names))
(provide fluent-theme system-theme light-theme dark-theme high-contrast-theme default-control-themes
         semantic-roles effect-names motion-durations type-sizes)

;; ---- element styles ---------------------------------------------------------------------------------

;; One element style per element type, in the order the rules apply (the last match wins). Only what goes from
;; one place to another takes time (a switch, with its colours; what opens; progress; a list's selection mark and a wheel's notch); elsewhere hover and press answer at once.
(define default-control-themes
  (hasheq
   'text
   (element-style [foreground 'text]
                  [#:class secondary foreground 'text-2]
                  [#:class heading font 'body-strong]
                  [#:class caption font 'caption foreground 'text-2]
                  [#:class subtitle font 'subtitle]
                  [#:class title font 'title]
                  ;; a status that matters: a find bar's count, a field's complaint
                  [#:class accent foreground 'accent-text]
                  [#:class error foreground 'error]
                  [#:states (disabled) foreground 'text-disabled])
   'button
   (element-style [background 'control border 'control-line foreground 'text radius 'radius-md padding-x 14]
                  [#:states (hover) background 'control-hover border 'stroke-strong]
                  [#:states (pressed) background 'subtle-pressed border 'stroke-strong foreground 'text-2]
                  [#:class accent background 'accent border 'accent foreground 'on-accent]
                  [#:class accent #:states (hover) background 'accent-hover border 'accent-hover]
                  [#:class accent #:states (pressed) background 'accent-pressed border 'accent-pressed]
                  ;; without a box, its colour tells it from a label
                  [#:class subtle background #f border #f foreground 'accent]
                  [#:class subtle #:states (hover) background 'subtle-hover border #f]
                  [#:class subtle #:states (pressed) background 'subtle-pressed border #f foreground 'accent]
                  [#:states (disabled) background 'control-disabled border 'stroke foreground 'text-disabled]
                  [#:class subtle #:states (disabled) background #f border #f]
                  ;; still the one that Return would press, as a checked box that is disabled is still checked
                  [#:class accent #:states (disabled) background 'text-disabled border 'text-disabled foreground 'on-accent])
   'checkbox
   (element-style #:for checkbox
                  [foreground 'text radius 'radius-md]   ; it has no box: the corners are its focus ring's
                  [#:states (disabled) foreground 'text-disabled]
                  [#:part box background 'control border 'stroke-strong foreground 'on-accent
                   radius 'radius-sm control-height 'mark-size]
                  [#:part box #:states (hover) background 'control-hover]
                  [#:part box #:states (pressed) background 'control-pressed]
                  [#:part box #:states (checked) background 'accent border 'accent]
                  [#:part box #:states (checked hover) background 'accent-hover border 'accent-hover]
                  [#:part box #:states (checked pressed) background 'accent-pressed border 'accent-pressed]
                  [#:part box #:states (disabled) background 'control-disabled border 'stroke]
                  [#:part box #:states (checked disabled) background 'text-disabled border 'text-disabled])
   'switch
   (element-style #:for switch
                  [foreground 'text radius 'radius-md]   ; it has no box: the corners are its focus ring's
                  [#:states (disabled) foreground 'text-disabled]
                  [#:part box background 'control border 'stroke-strong foreground 'stroke-strong control-height 'mark-size transition (transition 'motion-fast)]
                  [#:part box #:states (hover) background 'control-hover]
                  [#:part box #:states (pressed) background 'control-pressed]
                  [#:part box #:states (checked) background 'accent border 'accent foreground 'on-accent]
                  [#:part box #:states (checked hover) background 'accent-hover border 'accent-hover]
                  [#:part box #:states (checked pressed) background 'accent-pressed border 'accent-pressed]
                  [#:part box #:states (disabled) background 'control-disabled border 'stroke foreground 'text-disabled]
                  [#:part box #:states (checked disabled) background 'text-disabled border 'text-disabled foreground 'on-accent])
   'radio-button
   (element-style #:for radio-button
                  [foreground 'text radius 'radius-md]   ; it has no box: the corners are its focus ring's
                  [#:states (disabled) foreground 'text-disabled]
                  [#:part box background 'control border 'stroke-strong foreground 'on-accent control-height 'mark-size]
                  [#:part box #:states (hover) background 'control-hover]
                  [#:part box #:states (pressed) background 'control-pressed]
                  [#:part box #:states (checked) background 'accent border 'accent]
                  [#:part box #:states (checked hover) background 'accent-hover border 'accent-hover]
                  [#:part box #:states (checked pressed) background 'accent-pressed border 'accent-pressed]
                  [#:part box #:states (disabled) background 'control-disabled border 'stroke]
                  [#:part box #:states (checked disabled) background 'text-disabled border 'text-disabled])
   'slider
   (element-style #:for slider
                  [#:part track background 'stroke-strong]
                  [#:part fill background 'accent]
                  [#:part thumb background 'surface border 'stroke-strong foreground 'accent control-height 'mark-size]
                  [#:part thumb #:states (hover) foreground 'accent-hover]
                  [#:part thumb #:states (pressed) foreground 'accent-pressed]
                  [#:part track #:states (disabled) background 'stroke]
                  [#:part fill #:states (disabled) background 'text-disabled]
                  [#:part thumb #:states (disabled) border 'stroke foreground 'text-disabled])
   'progress
   (element-style #:for progress
                  [#:part track background 'control border 'stroke-strong]
                  [#:part fill background 'accent
                   transition (list (transition 'motion-fast #:of '(value)) (transition 'motion-loop #:of '(busy) #:easing 'linear))]
                  [#:part fill #:states (disabled) background 'text-disabled])
   'reveal
   (element-style [transition (transition 'motion-normal #:of '(open))])
   'text-field
   ;; the ring of a text and of a grid's cell says where typing goes, however the focus came: in the accent on Windows too
   (element-style #:for text-field
                  [background 'surface border 'stroke-strong foreground 'text radius 'radius-sm focus 'typing-ring focus-inner #f]
                  [#:states (hover) border 'text-2]
                  [#:states (focused) border 'stroke-strong]
                  [#:states (invalid) border 'error]
                  [#:states (disabled) background 'control-disabled border 'stroke foreground 'text-disabled]
                  [#:part selection background 'selection foreground 'on-selection]
                  [#:part placeholder foreground 'text-2])
   'stepper
   (element-style #:for stepper
                  [background 'control border 'stroke radius 'radius-sm]
                  [#:part half background #f foreground 'text]
                  [#:part over background 'control-hover foreground 'text]
                  [#:part held background 'control-pressed foreground 'text-2]
                  [#:part disabled background #f foreground 'text-disabled])
   'text-view
   (element-style #:for text-view
                  [background 'surface foreground 'text focus 'typing-ring focus-inner #f]
                  [#:states (disabled) foreground 'text-disabled]
                  [#:class field border 'stroke-strong radius 'radius-sm]
                  [#:class field #:states (hover) border 'text-2]
                  [#:class field #:states (focused) border 'stroke-strong]
                  [#:class field #:states (disabled) background 'control-disabled border 'stroke]
                  [#:part selection background 'selection foreground 'on-selection]
                  [#:part table-line border 'stroke-strong]
                  [#:part desk background 'window]
                  [#:part page background 'surface border 'stroke]
                  [#:part scroll-bar background 'stroke-strong])
   'choice
   (element-style [background 'control border 'control-line foreground 'text radius 'radius-sm padding-x 10]
                  [#:states (hover) background 'control-hover border 'stroke-strong]
                  [#:states (pressed) background 'subtle-pressed border 'stroke-strong]
                  [#:states (disabled) background 'control-disabled border 'stroke foreground 'text-disabled])
   'menu
   (element-style #:for menu
                  [background 'surface border 'stroke foreground 'text radius 'radius-overlay padding-x 'list-inset control-height 'row-height shadow 'shadow-flyout]
                  [#:part selected background 'surface-hover foreground 'text radius 'radius-md]
                  [#:part detail foreground 'text-2]
                  [#:part disabled foreground 'text-disabled])
   ;; a drawn menu bar (Windows, Linux): the band and its bottom line, a title's highlight
   'menu-strip
   (element-style #:for menu-strip
                  [background #f border 'divider foreground 'text radius 'menu-title-radius control-height 'menu-bar-height]
                  [#:part title control-height 'menu-title-height padding-x 'menu-title-padding]
                  [#:part hover background 'subtle-hover foreground 'text]
                  [#:part open background 'subtle-pressed foreground 'text])
   'scroll-area
   (element-style [border 'stroke-strong])
   'image
   (element-style [foreground 'text]
                  [#:states (disabled) foreground 'text-disabled])
   'icon-button
   (element-style #:for icon-button
                  [background #f border #f foreground 'text radius 'radius-md padding-x 4]
                  [#:states (hover) background 'subtle-hover]
                  [#:states (pressed) background 'subtle-pressed foreground 'text-2]
                  [#:states (checked) background 'accent foreground 'on-accent]
                  [#:states (checked hover) background 'accent-hover]
                  [#:states (checked pressed) background 'accent-pressed foreground 'on-accent]
                  [#:class accent background 'accent border 'accent foreground 'on-accent]
                  [#:states (disabled) background #f foreground 'text-disabled])
   'toolbar
   (element-style #:for toolbar
                  [#:class status #:part band background 'surface border 'divider])
   'toolbar-separator
   (element-style [border 'divider foreground #f])   ; decorative: WCAG asks no contrast of it
   'tabs   ; a stack, which draws nothing: the strip in it is a list
   (element-style)
   'split-pane
   (element-style [background 'divider]
                  [#:states (hover) background 'stroke-strong]
                  [#:states (pressed) background 'accent]
                  [#:states (focused) background 'accent])
   ;; the dock: a strip's tabs are drawn as tabs' are, with a bar and a mark for a drop
   'dock
   (element-style [control-height 'row-height])
   'dock-strip
   (element-style [border 'strip-line])
   'dock-tab
   (element-style #:for dock-tab
                  [foreground 'text-2 radius 'radius-md control-height 'row-height]
                  [#:states (disabled) foreground 'text-disabled]
                  [#:part hover background 'subtle-hover foreground 'text radius 'radius-md]
                  [#:part selected foreground 'text font 'body-strong radius 'radius-md]
                  [#:part selected #:states (hover) background 'subtle-hover]
                  [#:part close-hover background 'subtle-pressed foreground 'text]
                  [#:part indicator background 'accent])
   'dock-divider
   (element-style [background 'divider]
                  [#:states (hover) background 'stroke-strong]
                  [#:states (pressed) background 'accent]
                  [#:states (focused) background 'accent])
   'dock-hint
   (element-style [border 'accent])
   'list-view
   (element-style #:for list-view
                  [background 'surface border 'stroke foreground 'text radius 'radius-sm padding-x 'list-inset control-height 'row-height
                   transition (transition 'motion-fast #:of '(scroll))]
                  [#:states (disabled) foreground 'text-disabled]
                  ;; one that fills a panel which has an edge of its own, such as a side bar
                  [#:class plain background #f border #f]
                  [#:part hover background 'surface-hover foreground 'text]
                  [#:part selected background 'selection foreground 'on-selection]
                  [#:part selected #:states (focused) background 'row-selection foreground 'on-row-selection]
                  [#:part selected-hover background 'selection foreground 'on-selection]
                  [#:part selected-hover #:states (focused) background 'row-selection foreground 'on-row-selection]
                  [#:part selected-view background 'selection-ground foreground 'text]
                  [#:part indicator background 'accent transition (transition 'motion-fast #:of '(place))]
                  [#:part scroll-bar background 'stroke-strong]
                  [#:part expander foreground 'text-2]
                  [#:part expander #:states (disabled) foreground 'text-disabled]
                  [#:part detail foreground 'text-2]
                  [#:part disabled foreground 'text-disabled])
   ;; the data grid: cells on the surface, lines between them, letters and numbers in a band
   'grid-view
   (element-style #:for grid-view
                  [background 'surface border 'stroke foreground 'text focus 'typing-ring focus-inner #f control-height 'row-height
                   transition (transition 'motion-fast #:of '(scroll))]
                  [#:states (disabled) foreground 'text-disabled]
                  [#:part gridline border 'divider]
                  [#:part heading background 'control foreground 'text-2 border 'stroke]
                  [#:part heading-selected background 'subtle-pressed foreground 'text]
                  [#:part header font 'body-strong]
                  [#:part row-header background 'control font 'body-strong]
                  [#:part section background 'surface-hover font 'body-strong]
                  [#:part selected background 'selection foreground 'on-selection]
                  [#:part active border 'text-2]
                  [#:part editor background 'surface border 'accent foreground 'text radius 0]
                  [#:part editor-selection background 'selection foreground 'on-selection])
   ;; the box of a dialog throws the shadow; the layer it is on draws both
   'dialog
   (element-style [shadow 'shadow-flyout shadow-radius 'radius-overlay])
   'dialog-layer
   ;; glass over the window, which is still while the dialog is open, and the scrim on it
   (element-style #:for dialog-layer [background (material (list (blur-filter 8)) #:fallback #f)]
                  [#:part scrim background 'smoke]
                  [#:part box background 'window border 'stroke foreground 'text radius 'radius-overlay])
   ;; its painter has its own colours (tooltip.rkt); this is its shadow
   'tooltip
   (element-style [shadow 'shadow-card shadow-radius 'radius-md])
   ;; for a program's own panel at the side of a window, (column #:style 'sidebar ...): the system's glass, where it has any
   'sidebar
   (element-style [background (material 'sidebar #:fallback 'surface)])
   ;; a list in a popup (a choice's): a surface with a border
   'popup-list
   (element-style #:for popup-list
                  [background 'surface border 'stroke foreground 'text radius 'radius-overlay padding-x 'list-inset control-height 'row-height shadow 'shadow-flyout]
                  [#:part hover background 'surface-hover foreground 'text radius 'radius-md]
                  [#:part selected background 'selection foreground 'on-selection radius 'radius-md]
                  [#:part selected #:states (focused) background 'row-selection foreground 'on-row-selection radius 'radius-md]
                  [#:part selected-hover background 'selection foreground 'on-selection radius 'radius-md]
                  [#:part selected-hover #:states (focused) background 'row-selection foreground 'on-row-selection radius 'radius-md]
                  [#:part indicator background 'accent]
                  [#:part scroll-bar background 'stroke-strong]
                  [#:part disabled foreground 'text-disabled])
   'tab-list
   (element-style #:for tab-list
                  [background #f border 'strip-line foreground 'text-2 radius 'radius-md control-height 'row-height]
                  [#:states (disabled) foreground 'text-disabled]
                  [#:part hover background 'subtle-hover foreground 'text]
                  [#:part selected foreground 'text font 'body-strong]
                  [#:part selected-hover background 'subtle-hover foreground 'text font 'body-strong]
                  [#:part indicator background 'accent transition (transition 'motion-fast #:of '(place))]
                  [#:part disabled foreground 'text-disabled])))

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
    (strip-line      control-strong-stroke-color-disabled)
    (match           system-fill-color-caution-background)
    (smoke           smoke-fill-color-default)))
(define semantic-roles (append (map car semantic) '(selection on-selection row-selection on-row-selection selection-ground surface-hover focus-ring focus-ring-inner typing-ring shadow)))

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
;;   surface-hover                    the fill under the pointer in what stands on a surface: a list, a menu. In a dark scheme a surface is lighter
;;                                    than the window, and what shows on the window would not on it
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
                                     'surface-hover (color-over (parse-color (hash-ref pal 'subtle-fill-color-secondary)) (if (eq? scheme 'light) ground (hash-ref roles 'surface)))
                                     'smoke (parse-color (hash-ref pal 'smoke-fill-color-default))
                                     'shadow (rgba 0 0 0 (if (eq? scheme 'light) 0.14 0.26))))])
    (hash-set h k v)))
;; colours with the roles of a selected row, which each system has its own way with. Secondary text too can be read on
;; the ground that a row's elements are on.
(define (with-row-selection h scheme os)
  (define-values (ground ink) (if (eq? os 'macos) (values 'accent 'on-accent) (values 'selection 'on-selection)))
  (hash-set* h 'row-selection (hash-ref h ground) 'on-row-selection (hash-ref h ink)
             'selection-ground (shade-until (hash-ref h 'selection) (if (eq? scheme 'light) 0.02 -0.02)
                                            (lambda (c) (readable? (hash-ref h 'text-2) c)))))

;; colours with the focus ring of Windows, near black with white inside it, and the other way round in a dark scheme; and with that of
;; macOS, whose own is the accent at half its strength: here as much of it as shows on what a control stands on (3 to 1), and so
;; still another colour than an accent button's, which it touches. Elsewhere it is the accent's, as make-theme has it, and so is
;; high contrast's.
(define (with-focus-ring h os)
  (case os
    [(windows) (hash-set* h 'focus-ring (hash-ref h 'focus-outer) 'focus-ring-inner (hash-ref h 'focus-inner))]
    [(macos)
     (define accent (hash-ref h 'accent))
     (define grounds (list (hash-ref h 'window) (hash-ref h 'surface)))
     (define ring
       (or (for/first ([strength (in-range 50 100 5)]
                       #:do [(define c (color-over (color-with-alpha accent (/ strength 100.0)) (car grounds)))]
                       #:when (for/and ([g (in-list grounds)]) (>= (contrast-ratio c g) 3.2)))
             c)
           ;; an accent that shows too little itself, as a light yellow
           (shade-until accent (if (> (relative-luminance (car grounds)) 0.5) -0.02 0.02)
                        (lambda (c) (for/and ([g (in-list grounds)]) (>= (contrast-ratio c g) 3.2))))))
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
                      'subtle-hover (of 'hover) 'surface-hover (of 'hover) 'subtle-pressed (of 'pressed)
                      'line-highlight (of 'hover) 'match (of 'pressed) 'strip-line (of 'button-text)
                      'accent-hover (of 'hotlight) 'accent-pressed (of 'window-text)
                      'shadow (rgba 0 0 0 0.0))))

;; ---- effects --------------------------------------------------------------------------------------------

;; What an element style names where one colour is not enough (docs/DESIGN.md §6 "Paints, shadows and opacity"): the
;; outline of a button, a little stronger along the edge away from the light, and two shadows, for what lies on the window
;; and for what is above it. High contrast has a plain outline, and nothing throws a shadow.
(define (effects-of scheme)
  (define (token name) (hash-ref (hash-ref fluent-palette scheme) name))
  (if (memq scheme '(high-contrast high-contrast-light))
      (hasheq 'control-line 'stroke 'shadow-card '() 'shadow-flyout '())
      (hasheq 'control-line (linear-gradient #:from (if (eq? scheme 'light) 'bottom 'top) #:length 3
                                             (list (cons 0 (token 'control-strong-stroke-color-default)) (cons 1 (token 'control-strong-stroke-color-disabled))))
              'shadow-card (list (shadow #:y 2 #:blur 4) (shadow #:blur 2))
              'shadow-flyout (list (shadow #:y 8 #:blur 16) (shadow #:blur 2)))))
(define effect-names (hash-keys (effects-of 'high-contrast)))

;; ---- metrics, type and motion ---------------------------------------------------------------------------

(define density-metrics
  (hasheq 'compact (hasheq 'control-height 24 'row-height 24 'mark-size 16 'list-pad 4 'thumb-reach 0 'stepper-reach 4 'divider-reach 3)
          'normal  (hasheq 'control-height 32 'row-height 32 'mark-size 20 'list-pad 4 'thumb-reach 0 'stepper-reach 4 'divider-reach 3)
          'touch   (hasheq 'control-height 40 'row-height 40 'mark-size 24 'list-pad 6 'thumb-reach 8 'stepper-reach 15 'divider-reach 12)))
;; What macOS has other sizes for, measured on macOS 26 with rally-tools/mac-controls.rkt: a push button is 20 points high and a large one 28,
;; and a check box 16 in either. Compact is between the two, and close to a table's row of 24, so it is as everywhere.
(define mac-metrics
  (hasheq 'normal (hasheq 'control-height 28 'row-height 28 'mark-size 16)))
;; The keyboard focus ring of macOS goes round a box without a gap, and 3 points out from it.
(define (ring-metrics os scheme) (if (and (eq? os 'macos) (memq scheme '(light dark))) (hasheq 'focus-width 3 'focus-gap 0) (hasheq)))
;; macOS draws slightly rounder corners, and Windows 11 twice as round ones on what is above the window as on a control
;; (docs/DESIGN.md §6, "One look, with touches of each system").
(define (radii os)
  (case os
    [(macos) (hasheq 'radius-sm 5 'radius-md 6 'radius-lg 10 'radius-overlay 6)]
    [(windows) (hasheq 'radius-sm 4 'radius-md 4 'radius-lg 8 'radius-overlay 8)]
    [else (hasheq 'radius-sm 4 'radius-md 4 'radius-lg 8 'radius-overlay 4)]))

;; A drawn menu bar, as each desktop has its own (#87). Windows 11: WinUI's MenuBar_themeresources.xaml (a bar of 40 with
;; titles of 32, 4 around each, text 10 from the sides). GNOME: libadwaita's _menus.scss (a line of text with 4 above and
;; below and 8 beside it, over a line of 1; corners as a button's). KDE: Breeze's breezemetrics.h (6 above and below, 10
;; beside; frames' corners of 5). A title is never lower than the density's controls, so that a finger can hit it.
(define (menu-bar-metrics os desktop control scale)
  (define (over-text pad) (max control (+ (round (* 20 scale)) (* 2 pad))))   ; 20: a line of either's text
  (define-values (title around padding radius)
    (cond [(eq? os 'windows) (values control 8 10 4)]
          [(eq? os 'macos) (values control 6 10 5)]   ; never shown: macOS has a bar of its own
          [(eq? desktop 'kde) (values (over-text 6) 1 10 5)]
          [else (values (over-text 4) 1 8 9)]))
  (hasheq 'menu-title-height title 'menu-bar-height (+ title around) 'menu-title-padding padding 'menu-title-radius radius))

;; Type ramp (design §10): pixel sizes; body-strong is body in semibold.
(define type-sizes (hasheq 'caption 12 'body 14 'body-strong 14 'subtitle 20 'title 28 'display 40))
;; Motion (design §10): durations in milliseconds (loop: once round, for what goes on), all zero under reduced motion.
(define motion-durations (hasheq 'fast 150 'normal 250 'loop 2000))

(define (type-ramp face scale)
  (for/hasheq ([(role px) (in-hash type-sizes)])
    (values role (font #:family (or face 'system) #:size (* px scale) #:weight (if (memq role '(body-strong subtitle title display)) 'semibold 'normal)))))

;; Which of Linux's desktops: XDG_CURRENT_DESKTOP is a list, as "ubuntu:GNOME". One that is neither is taken for GNOME.
(define this-desktop (if (member "KDE" (string-split (or (getenv "XDG_CURRENT_DESKTOP") "") ":")) 'kde 'gnome))

(define (fluent-theme #:scheme [scheme 'light] #:accent [accent #f] #:density [density 'compact]
                      #:os [os (current-system)] #:desktop [desktop this-desktop] #:reduced-motion? [reduced-motion? #f] #:reduced-transparency? [reduced-transparency? #f] #:font-face [face #f] #:text-scale [text-scale 1])
  (unless (memq scheme '(light dark high-contrast high-contrast-light))
    (raise-argument-error 'fluent-theme "(or/c 'light 'dark 'high-contrast 'high-contrast-light)" scheme))
  (unless (hash-ref density-metrics density #f)
    (raise-argument-error 'fluent-theme "(or/c 'compact 'normal 'touch)" density))
  (unless (memq desktop '(gnome kde)) (raise-argument-error 'fluent-theme "(or/c 'gnome 'kde)" desktop))
  (define ramp (type-ramp (or face (ensure-inter!)) text-scale))
  (define density-set
    (for/fold ([m (hash-union (hash-ref density-metrics density) (if (eq? os 'macos) (hash-ref mac-metrics density (hasheq)) (hasheq)))]) ([k (in-list '(control-height row-height))])
      (hash-update m k (lambda (h) (round (* h text-scale))))))
  (make-theme
   #:font (hash-ref ramp 'body)
   #:bold-font (hash-ref ramp 'body-strong)
   #:type ramp
   #:controls default-control-themes
   #:effects (effects-of scheme)
   #:metrics (hash-union (hash-union density-set (radii os) (ring-metrics os scheme)) (menu-bar-metrics os desktop (hash-ref density-set 'control-height) text-scale)
                         (for/hasheq ([(k v) (in-hash motion-durations)])
                           (values (string->symbol (format "motion-~a" k)) (if reduced-motion? 0 v))))
   #:axes (hasheq 'scheme scheme 'density density 'os os 'desktop (and (eq? os 'linux) desktop) 'reduced-motion? reduced-motion? 'reduced-transparency? reduced-transparency?
                  'primary-modifier (if (eq? os 'macos) 'cmd 'ctrl)
                  'dialog-buttons (if (eq? os 'windows) '(ok cancel) '(cancel ok))
                  'overlay-scrollbars? (eq? os 'macos) 'springy-scrolling? (and (eq? os 'macos) (not reduced-motion?)))
   #:colors (case scheme
              [(high-contrast) (high-contrast-colors hc-black)]
              [(high-contrast-light) (high-contrast-colors hc-white)]
              [else (with-focus-ring (with-row-selection (fluent-colors scheme accent) scheme os) os)])))

;; The theme the desktop asks for. An accent is any colour, yellow for one: it is taken darker (lighter in a dark scheme)
;; until text on it, and text of it, can be read.
(define (system-theme look #:density [density 'compact])
  (define scheme (system-look-scheme look))
  (define contrast? (system-look-high-contrast? look))
  (fluent-theme #:scheme (cond [(not contrast?) scheme] [(eq? scheme 'light) 'high-contrast-light] [else 'high-contrast])
                #:accent (and (not contrast?) (system-look-accent look) (legible-accent scheme (system-look-accent look)))
                #:density density #:reduced-motion? (system-look-reduced-motion? look)
                #:reduced-transparency? (system-look-reduced-transparency? look)
                #:font-face (system-look-font-face look) #:text-scale (system-look-text-scale look)))
(define (legible-accent scheme accent)
  (define (legible? c)
    (define roles (fluent-colors scheme c))
    (for/and ([pair (in-list '((on-accent accent) (on-accent accent-hover) (on-accent accent-pressed)
                               (accent-text surface) (accent-text window)
                               (accent surface) (accent subtle-pressed) (accent-hover surface) (accent-pressed surface)))])
      (readable? (hash-ref roles (car pair)) (hash-ref roles (cadr pair)))))
  (shade-until accent (if (eq? scheme 'light) -0.02 0.02) legible?))

(define light-theme (fluent-theme #:scheme 'light))
(define dark-theme (fluent-theme #:scheme 'dark))
(define high-contrast-theme (fluent-theme #:scheme 'high-contrast))
