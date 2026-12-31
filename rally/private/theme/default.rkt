#lang racket/base
;; Rally's default theme (layer 5; design §6 and §10): Fluent-inspired tokens on three axes, and one
;; element style per element type. It requires no host. It requires the modules of the controls for the names they
;; declare that a style may use (style.rkt), and names their types by symbol.
;;
;;   (rally-theme #:scheme 'light #:accent #f #:density 'compact #:os <this system>
;;                 #:reduced-motion? #f #:reduced-transparency? #f #:font-face #f #:text-scale 1 #:family rally-family #:tab-indicator 'underline)
;;       scheme: light, dark, high-contrast or high-contrast-light; accent: a colour, or #f for the family's
;;       own; density: compact (24 px controls, 28 on macOS), normal (32) or touch (40); font-face: #f for
;;       Inter (bundled, fonts.rkt) or the system font where Inter cannot be registered;
;;       text-scale: all text, and the controls that hold it, so many times as large; family: its colours and shapes (families.rkt);
;;       tab-indicator: the chosen tab's one mark, 'underline or 'pill
;;   (system-theme look #:density 'compact #:family rally-family #:accent #f)
;;                                                that theme as the desktop asks for it (system-look.rkt)
;;   light-theme  dark-theme  high-contrast-theme     the default accent, compact, this system
;;   default-control-themes                           type name -> rules
;;   semantic-roles                                   the role names every theme defines
;;   effect-names                                     the outline and the shadows every theme defines (below)
;;   motion-durations  type-sizes                     the motion and type tokens
;;
;; The colours are in colors.rkt, and the look of each control in controls.rkt.
(require (only-in racket/string string-split) "../drawing/theme.rkt" "../drawing/font.rkt" "../drawing/paint.rkt"
         "../drawing/fonts.rkt" "../drawing/system-look.rkt" (only-in "../base/host-os.rkt" current-host-os)
         "colors.rkt" "controls.rkt" "families.rkt")
(provide rally-theme system-theme light-theme dark-theme high-contrast-theme default-control-themes
         semantic-roles effect-names motion-durations type-sizes)

;; ---- effects --------------------------------------------------------------------------------------------

;; What an element style names where one colour is not enough (docs/DESIGN.md §6 "Paints, shadows and opacity"): the
;; outline of a button, and two shadows, for what lies on the window and for what is above it. A button is told by its fill and has
;; no outline, but in high contrast, where it is plain and nothing throws a shadow. A family may have one (Classic's edges).
(define (effects-of scheme)
  (if (memq scheme '(high-contrast high-contrast-light))
      (hasheq 'control-line 'stroke 'shadow-card '() 'shadow-flyout '())
      (hasheq 'control-line "#00000000"
              'shadow-card (list (shadow #:y 2 #:blur 4) (shadow #:blur 2))
              'shadow-flyout (list (shadow #:y 8 #:blur 16) (shadow #:blur 2)))))
(define effect-names (hash-keys (effects-of 'high-contrast)))

;; ---- metrics, type and motion ---------------------------------------------------------------------------

(define density-metrics
  (hasheq 'compact (hasheq 'control-height 24 'mark-size 16 'list-row-pad 2 'list-pad 4 'thumb-reach 0 'stepper-reach 4 'divider-reach 3)
          'normal  (hasheq 'control-height 32 'mark-size 20 'list-row-pad 6 'list-pad 4 'thumb-reach 0 'stepper-reach 4 'divider-reach 3)
          'touch   (hasheq 'control-height 40 'mark-size 24 'list-row-pad 10 'list-pad 6 'thumb-reach 8 'stepper-reach 15 'divider-reach 12 'touch-size 40)))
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

;; How wide the keyboard focus ring is and how far from its box: AppKit's touches the control. High contrast keeps the gap.
(define (ring-metrics os scheme) (if (and (eq? os 'macos) (memq scheme '(light dark))) (hasheq 'focus-width 3 'focus-gap 0) (hasheq)))

(define (rally-theme #:scheme [scheme 'light] #:accent [accent #f] #:density [density 'compact]
                      #:os [os (current-host-os)] #:desktop [desktop this-desktop] #:reduced-motion? [reduced-motion? #f] #:reduced-transparency? [reduced-transparency? #f] #:font-face [face #f] #:text-scale [text-scale 1] #:family [family rally-family]
                      #:tab-indicator [tab-indicator 'underline])
  (unless (memq scheme '(light dark high-contrast high-contrast-light))
    (raise-argument-error 'rally-theme "(or/c 'light 'dark 'high-contrast 'high-contrast-light)" scheme))
  (unless (memq tab-indicator '(underline pill)) (raise-argument-error 'rally-theme "(or/c 'underline 'pill)" tab-indicator))
  (unless (hash-ref density-metrics density #f)
    (raise-argument-error 'rally-theme "(or/c 'compact 'normal 'touch)" density))
  (unless (memq desktop '(gnome kde)) (raise-argument-error 'rally-theme "(or/c 'gnome 'kde)" desktop))
  ;; high contrast is one look, in every family
  (define own (and (memq scheme '(light dark)) family))
  (define seeds (and own (theme-family-colors own scheme)))
  (define added (if own (theme-family-rules own) high-contrast-rules))
  (define ramp (type-ramp (or face (ensure-inter!)) text-scale))
  ;; Apple's default control is 28 points; compact elsewhere is 24, which is still in Apple's range (#437)
  (define compact-height (if (and (eq? os 'macos) (eq? density 'compact)) 28 (hash-ref (hash-ref density-metrics density) 'control-height)))
  (define density-set   ; what stands beside text is as many times as large as the text
    (let ([of (hash-ref density-metrics density)])
      (hash-set* of 'control-height (round (* compact-height text-scale)) 'mark-size (round (* (hash-ref of 'mark-size) text-scale))
                 'icon-size (round (* 16 text-scale)))))
  (define shape (hash-union (radii os) (if own (theme-family-metrics own) (hasheq))))
  (make-theme
   #:font (hash-ref ramp 'body)
   #:bold-font (hash-ref ramp 'body-strong)
   #:type ramp
   #:controls (for/fold ([h default-control-themes]) ([(type rules) (in-hash added)])
                (hash-update h type (lambda (rs) (append rs rules)) '()))
   #:effects (hash-union (effects-of scheme) (if own (theme-family-effects own) (hasheq)))
   #:metrics (hash-union (hash-union density-set (ring-metrics os scheme) shape)
                                     ;; a check box is square enough to be told from a radio button, however round the rest is
                                     (hasheq 'radius-mark (min 5 (hash-ref shape 'radius-sm))) (menu-bar-metrics os desktop (hash-ref density-set 'control-height) text-scale) (if own (theme-family-metrics own) (hasheq))
                         (for/hasheq ([(k v) (in-hash motion-durations)])
                           (values (string->symbol (format "motion-~a" k)) (if reduced-motion? 0 v))))
   #:axes (hasheq 'scheme scheme 'tab-indicator tab-indicator 'family (theme-family-id family) 'density density 'os os 'desktop (and (eq? os 'linux) desktop) 'reduced-motion? reduced-motion? 'reduced-transparency? reduced-transparency?
                  'primary-modifier (if (eq? os 'macos) 'cmd 'ctrl)
                  'dialog-buttons (if (eq? os 'windows) '(ok cancel) '(cancel ok))
                  'overlay-scrollbars? (eq? os 'macos) 'springy-scrolling? (and (eq? os 'macos) (not reduced-motion?)))
   #:colors (scheme-colors scheme accent os seeds)))

;; The theme the desktop asks for, with an accent that can be read.
(define (system-theme look #:density [density 'compact] #:family [family rally-family] #:accent [chosen #f])
  (define scheme (system-look-scheme look))
  (define contrast? (system-look-high-contrast? look))
  ;; the program's, or else the family's own, or else the person's
  (define seeds (theme-family-colors family scheme))
  (define accent (and (not contrast?) (or chosen (and (not (hash-ref seeds 'accent #f)) (system-look-accent look)))))
  (rally-theme #:scheme (cond [(not contrast?) scheme] [(eq? scheme 'light) 'high-contrast-light] [else 'high-contrast])
                #:family family #:accent (and accent (legible-accent scheme accent seeds))
                #:density density #:reduced-motion? (system-look-reduced-motion? look)
                #:reduced-transparency? (system-look-reduced-transparency? look)
                #:font-face (system-look-font-face look) #:text-scale (system-look-text-scale look)))
(define light-theme (rally-theme #:scheme 'light))
(define dark-theme (rally-theme #:scheme 'dark))
(define high-contrast-theme (rally-theme #:scheme 'high-contrast))
