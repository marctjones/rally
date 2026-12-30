#lang racket/base
;; Rally M2's exit tests (design §12): the imported tokens, the contrast matrix over every control
;; theme in every scheme, and a theme switch on a live tree; with the density, OS, type and motion
;; axes and the bundled font. Headless: no window.
(require rackunit "pixels.rkt" syntax/macro-testing racket/list racket/set
         "../rally/private/drawing/color.rkt" "../rally/private/drawing/font.rkt" "../rally/private/drawing/paint.rkt" "../rally/private/drawing/theme.rkt" "../rally/private/drawing/text-style.rkt" "../rally/private/drawing/material.rkt" "../rally/private/mechanisms/style.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" (except-in "../rally/private/runtime/root.rkt" make-root root-set-theme!) (only-in (submod "../rally/private/runtime/root.rkt" checked) make-root root-set-theme!) "../rally/private/tree/signal.rkt"
         "../rally/private/drawing/fonts.rkt" (except-in "../rally/private/drawing/system-look.rkt" make-system-look) (only-in (submod "../rally/private/drawing/system-look.rkt" checked) make-system-look) "../rally/private/base/geom.rkt" "../rally/private/drawing/icon.rkt"
         "../rally/private/paint-kit/base.rkt" "../rally/private/controls/simple.rkt" "../rally/private/elements/text-field.rkt"
         "../rally/private/tree/property.rkt" "../rally/private/theme/default.rkt" (except-in "../rally/private/theme/families.rkt" theme-family) (only-in (submod "../rally/private/theme/families.rkt" checked) theme-family) "../rally/private/elements/button.rkt" "../rally/private/theme/fluent-tokens.rkt" (except-in "../rally/private/host/headless.rkt" make-headless) (only-in (submod "../rally/private/host/headless.rkt" checked) make-headless))

(define (exact-round* x) (inexact->exact (round x)))
(define schemes (list (cons 'light light-theme) (cons 'dark dark-theme) (cons 'high-contrast high-contrast-theme)
                      (cons 'high-contrast (rally-theme #:scheme 'high-contrast-light))))
;; macOS's accents and Windows' and GNOME's default ones, and the two colours that leave no room on one side.
(define accents '("#007AFF" "#A550A7" "#F74F9E" "#FF5257" "#F7821B" "#FFC600" "#62BA46" "#8C8C8C" "#0078D4" "#3584E4" "#000000" "#FFFFFF"))
;; every family that comes with Rally, and one whose author chose colours that can hardly be read
(define poor
  (theme-family 'poor "Poor" #:light (hasheq 'window "#E0E0E0" 'surface "#FFFFFF" 'text "#303030" 'accent "#FFE066")
                #:dark (hasheq 'window "#202020" 'surface "#303030" 'text "#E0E0E0" 'accent "#202060")))
(define of-families
  (for*/list ([f (in-list (cons poor (remq rally-family theme-families)))] [scheme '(light dark)])
    (cons (format "~a ~a" (theme-family-id f) scheme) (rally-theme #:scheme scheme #:family f))))
(define followed
  (append of-families (for*/list ([scheme '(light dark)] [accent (in-list accents)])
    (cons (format "~a with ~a" scheme accent) (system-theme (make-system-look #:scheme scheme) #:accent accent)))))

(test-case "colours: parsing, compositing, shades and WCAG contrast"
  (check-equal? (color->hex (parse-color "#336699")) "#336699")
  (check-equal? (color->hex (parse-color "#80FFFFFF")) "#80FFFFFF" "XAML's order: alpha first")
  (check-equal? (color->hex (color-over "#80FFFFFF" "#000000")) "#808080")
  (check-equal? (exact-round* (contrast-ratio "#000000" "#FFFFFF")) 21)
  (check-equal? (exact-round* (* 10 (contrast-ratio "#767676" "#FFFFFF"))) 45 "WCAG's own 4.5:1 grey")
  (check-equal? (color->hex (color-shade "#808080" 0)) "#808080"))


(test-case "tokens: imported from a pinned Avalonia release, every role in every scheme"
  (check-regexp-match #rx"^AvaloniaUI/Avalonia [0-9]+[.][0-9]+[.][0-9]+, " fluent-source)
  (for ([s '(light dark)])
    (check-true (>= (hash-count (hash-ref fluent-palette s)) 60) (format "~a: about 60 roles or more" s))
    (check-equal? (list->set (hash-keys (hash-ref fluent-palette s))) (list->set (hash-keys (hash-ref fluent-palette 'light)))
                  "light and dark name the same tokens"))
  (for* ([p (in-list schemes)] [role (in-list (append semantic-roles (hash-keys (hash-ref fluent-palette 'light))))])
    (check-not-false (hash-ref (theme-colors (cdr p)) role #f) (format "~a has ~a" (car p) role))))

(test-case "the accent: Rally's own as it is, and Avalonia's steps for one that is given"
  (check-equal? (color->hex (theme-color light-theme 'accent)) (hash-ref (theme-family-colors rally-family 'light) 'accent))
  ;; the steps were derived from the default accent's shades, so applied to it they land within a
  ;; rounding step of them
  (define computed (rally-theme #:accent "#0078D8"))
  (define (channels c) (let ([c (parse-color c)]) (list (rgba-red c) (rgba-green c) (rgba-blue c))))
  (for ([a (channels (theme-color computed 'accent))] [b (channels (hash-ref fluent-default-accent-shades 'dark1))])
    (check-true (<= (abs (- a b)) 3)))
  (define green (rally-theme #:accent "#107C10"))
  (check-not-equal? (color->hex (theme-color green 'accent)) (color->hex (theme-color light-theme 'accent)))
  (check-true (>= (contrast-ratio (theme-color green 'on-accent) (theme-color green 'accent)) 4.5)))

(test-case "in high contrast a disabled control's text shows on its ground"
  (check-true (>= (contrast-ratio (theme-color high-contrast-theme 'text-disabled) (theme-color high-contrast-theme 'control-disabled)) 7)))

(test-case "the text of a row's own elements can be read on the ground of a selected row"
  (for* ([p (in-list (append schemes followed))] [ink (in-list '(text text-2))])
    (define t (cdr p))
    (check-true (>= (contrast-ratio (theme-color t ink) (theme-color t 'selection-ground)) 4.5) (format "~a: ~a" (car p) ink))))

;; ---- the contrast matrix ------------------------------------------------------------------------------

;; Text needs 4.5:1 (WCAG 1.4.3), 7:1 in high contrast; a check mark and an input's or a box's
;; outline 3:1 (1.4.11). Disabled controls are exempt, as WCAG makes them.
(define (text-min scheme) (if (eq? scheme 'high-contrast) 7 4.5))

;; Every combination the rules of a class name: parts, style classes and state sets.
(define (combinations rules)
  (define parts (remove-duplicates (cons #f (map style-rule-part rules))))
  (define classes (remove-duplicates (cons #f (map style-rule-class rules))))
  (define states (remove-duplicates (cons '() (map style-rule-states rules))))
  (for*/list ([p parts] [c classes] [s states]) (list p c s)))

(define (resolved t cls part states sc)
  (define-values (style th) (resolve-look t cls part states sc))
  (for/fold ([m th]) ([(k v) (in-hash style)]) (hash-set m k v)))
;; What a material falls back to is what stands behind the text where the system draws none.
(define (ink t v)
  (cond [(material? v) (ink t (material-fallback v))]
        [else (and v (if (symbol? v) (theme-color t v) (parse-color v)))]))

(test-case "contrast matrix: every element style, part, style class and state, in every scheme"
  (define checked 0)
  (for* ([p (in-list (append schemes followed))]
         [(cls rules) (in-hash default-control-themes)]
         [combo (in-list (combinations rules))])
    (define scheme (car p)) (define t (cdr p))
    (define-values (part sc states) (apply values combo))
    (unless (or (memq 'disabled states) (eq? part 'disabled))
      (define own (resolved t cls #f states sc))
      (define m (if part (resolved t cls part states sc) own))
      (define bg (or (ink t (hash-ref m 'background #f)) (ink t (hash-ref own 'background #f)) (theme-color t 'window)))
      (define fg (ink t (hash-ref m 'foreground #f)))
      (define where (format "~a ~a part ~a class ~a states ~a" scheme cls part sc states))
      (cond
        [(and (eq? cls 'checkbox) (eq? part 'box))
         ;; the box's outline against the window; the check mark against the box when checked
         (define line (ink t (hash-ref m 'border #f)))
         (when line (check-true (>= (contrast-ratio (if (memq 'checked states) bg line) (theme-color t 'window)) 3) where))
         (when (memq 'checked states) (check-true (>= (contrast-ratio fg bg) 3) where))]
        [(and fg (not (memq part '(box))))
         (set! checked (add1 checked))
         (check-true (>= (contrast-ratio fg bg) (text-min scheme))
                     (format "~a: ~a:1" where (/ (round (* 10 (contrast-ratio fg bg))) 10.0)))])
      ;; an input's outline is all that shows where it is
      (when (and (eq? cls 'text-field) (not part))
        (check-true (>= (contrast-ratio (ink t (hash-ref m 'border)) (theme-color t 'window)) 3) where))))
  (check-true (> checked 100) "the matrix covers the element styles"))

(test-case "contrast: the roles a painter pairs outside the element styles"
  (for ([p (in-list (append schemes followed))])
    (define t (cdr p)) (define min (text-min (car p)))
    (for ([pair '((text window) (text surface) (text-2 window) (text-2 surface) (text line-highlight)
                  (on-selection selection) (on-accent accent) (accent-text surface) (error surface))])
      (check-true (>= (contrast-ratio (theme-color t (car pair)) (theme-color t (cadr pair))) min)
                  (format "~a: ~a on ~a" (car p) (car pair) (cadr pair))))
    (check-true (>= (contrast-ratio (theme-color t 'accent) (theme-color t 'surface)) 3) "the focus ring")))

;; WCAG 1.4.11, as for an input's outline
(test-case "contrast: the thumb of each scroll bar on what it is drawn on"
  (define grounds   ; the strip of a grid's bar has the look of its headings
    `((list-view surface) (popup-list surface) (diagram surface) (text-view surface window)
      (grid-view control) (scroll-area window surface)))
  (for* ([p (in-list (append schemes followed))] [one (in-list grounds)] [ground (in-list (cdr one))])
    (define t (cdr p))
    (define own (resolved t (car one) #f '() #f)) (define bar (resolved t (car one) 'scroll-bar '() #f))
    (define thumb (ink t (or (hash-ref bar 'background #f) (hash-ref own 'border #f))))
    (check-true (>= (contrast-ratio thumb (theme-color t ground)) 3) (format "~a ~a on ~a" (car p) (car one) ground))))

;; ---- effects ---------------------------------------------------------------------------------------------

(test-case "effects: a theme's names for gradients and shadows, with its roles as colours"
  (define two (list (shadow #:y 2 #:blur 4) (shadow #:blur 1 #:color 'accent)))
  (define t (make-theme #:colors (hasheq 'text "black" 'accent "#0000FF" 'shadow "#80000000")
                        #:effects (hasheq 'edge (linear-gradient (list (cons 0 'accent) (cons 1 "red"))) 'lift two 'mark 'accent)))
  (check-equal? (gradient-stops (theme-value t 'edge)) (list (cons 0 (parse-color "#0000FF")) (cons 1 (parse-color "red"))))
  (check-equal? (map shadow-color (theme-value t 'lift)) (list (parse-color "#80000000") (parse-color "#0000FF")))
  (check-equal? (theme-value t 'mark) (parse-color "#0000FF"))
  (check-equal? (theme-value t two) (theme-value t 'lift) "one written in an element style resolves the same")
  (check-equal? (theme-value t 'radius-sm) 3)
  (check-equal? (theme-value t 'nothing) 'nothing)
  (check-equal? (rgba-alpha (shadow-color (theme-value (make-theme #:colors (hasheq 'text "black")) (shadow)))) 0.0
                "a theme with no shadow role draws none"))

(test-case "high contrast has flat lines and no shadows"
  (for* ([t (in-list (list high-contrast-theme (rally-theme #:scheme 'high-contrast-light)))] [(name v) (in-hash (theme-effects t))]) (check-true (or (null? v) (rgba? v)) (format "~a" name)))
  (check-equal? (rgba-alpha (theme-value light-theme 'control-line)) 0.0 "elsewhere a button is told by its fill")
  (check-true (gradient? (theme-value (rally-theme #:family (find-theme-family 'classic)) 'control-line)) "but where a family has edges"))

;; ---- the theme switch ---------------------------------------------------------------------------------

(define (pixel hl x y)
  (define bm (window-picture hl))
  (define px (make-bytes 4))
  (get-argb-pixels bm x y 1 1 px)
  (format "#~a~a~a" (h2 (bytes-ref px 1)) (h2 (bytes-ref px 2)) (h2 (bytes-ref px 3))))
(define (h2 n) (string-upcase (if (< n 16) (format "0~x" n) (format "~x" n))))
(define (hex c) (color->hex c))

(test-case "theme switch: the whole tree restyles, relayouts and repaints in one frame"
  (define ok (button "OK"))
  (define name (text-field "x"))
  (define note (text "Note" #:style-class 'secondary))
  (define hl (make-headless (column #:padding 8 #:gap 8 ok name note) #:width 240 #:height 160 #:theme light-theme))
  (define r (headless-root hl))
  (define (centre el) (let ([b (element-absolute-bounds el)]) (values (+ (rect-x b) 20) (+ (rect-y b) (quotient (rect-h b) 2)))))
  (define-values (bx by) (centre ok))
  (check-equal? (pixel hl bx by) (hex (theme-color light-theme 'control)))
  (check-equal? (pixel hl 236 156) (hex (theme-color light-theme 'window)))
  (root-set-theme! r dark-theme)
  (check-true (root-needs-frame? r))
  (define damage (headless-frame! hl))
  (check-equal? damage (list (rect 0 0 240 160)) "the whole surface repaints")
  (check-equal? (pixel hl bx by) (hex (theme-color dark-theme 'control)))
  (check-equal? (pixel hl 236 156) (hex (theme-color dark-theme 'window)))
  (check-equal? (hex (hash-ref (element-look note) 'foreground)) (hex (theme-color dark-theme 'text-2)))
  ;; a thunk the app answers from the system's appearance: the root asks again when told
  (define dark? #f)
  (root-set-theme! r (lambda () (if dark? dark-theme light-theme)))
  (headless-frame! hl)
  (check-equal? (pixel hl bx by) (hex (theme-color light-theme 'control)))
  (set! dark? #t)
  (root-theme-changed! r)
  (headless-frame! hl)
  (check-equal? (pixel hl bx by) (hex (theme-color dark-theme 'control)))
  ;; a denser or looser theme changes sizes, so the switch lays out again
  (define h0 (rect-h (element-bounds ok)))
  (root-set-theme! r (rally-theme #:density 'touch))
  (headless-frame! hl)
  (check-equal? (- (rect-h (element-bounds ok)) h0) (- 40 (theme-metric light-theme 'control-height))
                "touch controls are 40 px, compact this system's"))

(test-case "a subtree carries its own theme: a dark sidebar in a light window"
  (define a (button "A")) (define b (button "B"))
  (define side (column #:theme dark-theme b))
  (make-headless (column a side) #:theme light-theme)
  (check-equal? (hex (hash-ref (element-look a) 'background)) (hex (theme-color light-theme 'control)))
  (check-equal? (hex (hash-ref (element-look b) 'background)) (hex (theme-color dark-theme 'control))))

;; ---- axes: density, the system, type, motion ------------------------------------------------------------

(test-case "density sets control heights"
  (define compact (theme-metric (rally-theme #:density 'compact) 'control-height))
  (for ([d '(compact normal touch)] [h (list compact 32 40)])
    (define t (rally-theme #:density d))
    (check-equal? (theme-metric t 'control-height) h)
    (define b (button "OK"))
    (make-headless b #:theme t)
    (check-equal? (hash-ref (element-look b) 'control-height) h)))

(test-case "the system axis is data: button order, the primary modifier, scrollbars"
  (define mac (rally-theme #:os 'macos)) (define win (rally-theme #:os 'windows)) (define gnome (rally-theme #:os 'linux))
  (check-equal? (theme-axis mac 'dialog-buttons) '(cancel ok))
  (check-equal? (theme-axis win 'dialog-buttons) '(ok cancel))
  (check-equal? (theme-axis gnome 'dialog-buttons) '(cancel ok))
  (check-equal? (theme-axis mac 'primary-modifier) 'cmd)
  (check-equal? (theme-axis win 'primary-modifier) 'ctrl)
  (check-true (theme-axis mac 'overlay-scrollbars?))
  (check-false (theme-axis win 'overlay-scrollbars?))
  (check-equal? (theme-axis high-contrast-theme 'scheme) 'high-contrast))

(test-case "menus and dialogs are rounder than controls, and Windows has a focus ring of two lines that show on any ground"
  (define (corners os) (map (lambda (m) (theme-metric (rally-theme #:os os) m)) '(radius-md radius-overlay)))
  (for ([os (in-list '(windows linux macos))]) (check-equal? (corners os) '(8 12) (format "~a" os)))
  (define (ring t) (map (lambda (role) (theme-color t role)) '(focus-ring focus-ring-inner)))
  (for ([scheme (in-list '(light dark))])
    (define t (rally-theme #:os 'windows #:scheme scheme))
    (check-true (>= (apply contrast-ratio (ring t)) 7) "the two lines on each other")
    (for ([ground (in-list '(window surface control accent selection))])
      (check-true (>= (apply max (map (lambda (c) (contrast-ratio c (theme-color t ground))) (ring t))) 3) (format "~a on ~a" scheme ground)))
    (check-equal? (first (ring (rally-theme #:os 'linux #:scheme scheme))) (theme-color (rally-theme #:os 'linux #:scheme scheme) 'accent)))
  (define own (make-theme #:colors (hasheq 'text "#000000" 'accent "#336699")))
  (check-equal? (color->hex (first (ring own))) "#336699" "a theme that says nothing of it has its accent")
  (check-equal? (rgba-alpha (second (ring own))) 0.0 "and one line"))

(test-case "the Mac's focus ring is wide and touches the control, and shows on the window with any accent (#437)"
  (define (measures . args) (define t (keyword-apply rally-theme '(#:os #:scheme) args '())) (map (lambda (m) (theme-metric t m)) '(focus-width focus-gap)))
  (check-equal? (measures 'macos 'light) '(3 0))
  (check-equal? (measures 'macos 'high-contrast) '(2 1) "which keeps the ring apart from the control")
  (check-equal? (measures 'linux 'light) '(2 1))
  (for* ([scheme (in-list '(light dark))] [accent (in-list '(#f "#007aff" "#ffcc00" "#8e8e93" "#ff9500" "#34c759" "#000000" "#ffffff"))]
         [role (in-list '(focus-ring typing-ring))] [ground (in-list '(window surface))])
    (define t (rally-theme #:os 'macos #:scheme scheme #:accent accent))
    (check-true (>= (contrast-ratio (theme-color t role) (theme-color t ground)) 3) (format "~a, accent ~a, ~a on ~a" scheme accent role ground))))

(test-case "a drawn menu bar has each desktop's measures (#87)"
  (define (measures . args)
    (define t (keyword-apply rally-theme '(#:density #:desktop #:os) args '()))
    (map (lambda (m) (theme-metric t m)) '(menu-bar-height menu-title-height menu-title-padding menu-title-radius)))
  (check-equal? (measures 'normal 'gnome 'windows) '(40 32 10 4))
  (check-equal? (measures 'compact 'gnome 'linux) '(29 28 8 9))
  (check-equal? (measures 'compact 'kde 'linux) '(33 32 10 5))
  (check-equal? (measures 'touch 'gnome 'linux) '(41 40 8 9) "high enough for a finger"))

(test-case "the type ramp, and labels that name a role"
  (for ([(role px) (in-hash type-sizes)])
    (check-= (font-size (theme-type light-theme role)) px 0 (format "~a" role)))
  (check-equal? (font-weight (theme-type light-theme 'body-strong)) 600)
  (define title (text "Settings" #:style-class 'title))
  (define body (text "Wrap lines"))
  (make-headless (column title body) #:theme light-theme)
  (check-= (font-size (hash-ref (element-look title) 'font)) 28 0)
  (check-= (font-size (hash-ref (element-look body) 'font)) 14 0)
  (check-true (> (rect-h (element-bounds title)) (rect-h (element-bounds body)))))

(test-case "a text-style as a font is laid over the theme's: a signal of one zooms, in any control"
  (define zoom (signal 1))
  (define t (text "Total" #:font (signal-map (lambda (z) (text-style #:size z)) zoom)))
  (define b (button "OK" #:font (text-style #:weight 'bold)))
  (define hl (make-headless (column t b) #:theme light-theme))
  (define (font-of el) (hash-ref (element-look el) 'font))
  (define h (rect-h (element-bounds t)))
  (signal-set! zoom 2) (headless-frame! hl)
  (check-equal? (font-size (font-of t)) (* 2 (font-size (theme-font light-theme))))
  (check-equal? (car (font-families (font-of t))) (car (font-families (theme-font light-theme))))
  (check-true (> (rect-h (element-bounds t)) (* 1.7 h)))
  (check-equal? (font-weight (font-of b)) 700)
  (check-exn #rx"font" (lambda () (text "x" #:font (text-style #:color 'accent))) "what a font has no part in is refused")
  (check-exn #rx"font" (lambda () (text "x" #:font 14))))

;; ---- what the desktop asks for (rally #39, #41, #274) ------------------------------------------------------

(test-case "system-theme: the desktop's scheme, contrast, accent, font, text size and motion"
  (define plain (system-theme (make-system-look)))
  (check-equal? (theme-axis plain 'scheme) 'light)
  (check-equal? (hex (theme-color plain 'accent)) (hex (theme-color light-theme 'accent)) "no accent: Rally's own")
  (check-equal? (car (font-families (theme-font plain))) (ensure-inter!) "no font named: Rally's own")
  (check-equal? (theme-axis (system-theme (make-system-look #:scheme 'dark)) 'scheme) 'dark)
  (check-equal? (for/list ([s '(light dark)]) (theme-axis (system-theme (make-system-look #:scheme s #:high-contrast? #t #:accent "#FFC600")) 'scheme))
                '(high-contrast-light high-contrast))
  (check-equal? (hex (theme-color (system-theme (make-system-look #:high-contrast? #t #:accent "#FFC600")) 'window)) "#FFFFFF")
  (check-equal? (hex (theme-color (system-theme (make-system-look #:accent "#0078D4")) 'accent)) (hex (theme-color light-theme 'accent)) "Rally's own accent, and not the person's")
  ;; the program's wins over both; one that can be read as it is stays the one Avalonia's ramp makes of it
  (check-equal? (hex (theme-color (system-theme (make-system-look #:accent "#FFC600") #:accent "#0078D4") 'accent))
                (hex (theme-color (rally-theme #:accent "#0078D4") 'accent)))
  (define large (system-theme (make-system-look #:font-face "Inter" #:text-scale 3/2 #:reduced-motion? #t) #:density 'normal))
  (check-equal? (car (font-families (theme-font large))) "Inter")
  (check-= (font-size (theme-font large)) 21 0)
  (check-= (font-size (theme-type large 'title)) 42 0)
  (check-equal? (theme-metric large 'control-height) 48)
  (check-equal? (list (theme-axis large 'reduced-motion?) (theme-metric large 'motion-fast)) '(#t 0))
  (check-equal? usual-text-size (hash-ref type-sizes 'body) "what a backend's text-scale is measured by"))

(test-case "a family: its own colours, corners and accent, and the system's wishes as ever"
  (define paper (find-theme-family 'paper))
  (check-false (find-theme-family 'none)) (check-false (find-theme-family #f))
  (check-equal? (length (remove-duplicates (map theme-family-id theme-families))) (length theme-families))
  (define look (make-system-look #:scheme 'dark #:accent "#107C10"))
  (define t (system-theme look #:family paper))
  (check-equal? (list (theme-axis t 'family) (theme-axis t 'scheme)) '(paper dark))
  (check-equal? (hex (theme-color t 'window)) (hex (hash-ref (theme-family-colors paper 'dark) 'window)))
  (check-equal? (hex (theme-color t 'accent)) (hex (theme-color (system-theme (make-system-look #:scheme 'dark) #:family paper) 'accent)) "its own accent stays")
  (define plain (theme-family 'plain "Plain" #:light (hasheq 'window "#FFFFFF" 'surface "#FFFFFF" 'text "#000000") #:dark (hasheq 'window "#000000" 'surface "#101010" 'text "#FFFFFF")))
  (check-not-equal? (hex (theme-color (system-theme look #:family plain) 'accent)) (hex (theme-color (system-theme (make-system-look #:scheme 'dark) #:family plain) 'accent))
                    "without one of its own it has the person's")
  (check-equal? (theme-metric (rally-theme #:family (find-theme-family 'classic)) 'radius-md) 0)
  (for ([f (in-list theme-families)])
    (check-true (<= (theme-metric (rally-theme #:family f) 'radius-mark) 5) "a check box is no radio button"))
  (check-equal? (theme-axis (system-theme look) 'family) 'rally)
  (check-exn exn:fail:contract? (lambda () (theme-family 'x "X" #:light (hasheq 'window "#FFFFFF") #:dark (hasheq)))))

(test-case "high contrast is the same in every family"
  (for* ([f (in-list theme-families)] [scheme '(high-contrast high-contrast-light)])
    (define t (rally-theme #:scheme scheme #:family f)) (define usual (rally-theme #:scheme scheme))
    (check-equal? (theme-colors t) (theme-colors usual))
    (check-equal? (for/list ([m '(radius-sm radius-md radius-lg radius-overlay)]) (theme-metric t m))
                  (for/list ([m '(radius-sm radius-md radius-lg radius-overlay)]) (theme-metric usual m)))))

(test-case "system-look: equal when it says the same; the accent is one form of text"
  (check-equal? (make-system-look #:accent "#0A84FF") (make-system-look #:accent (unit-rgb->hex 10/255 132/255 1.0)))
  (check-equal? (unit-rgb->hex 0 -0.1 1.2) "#0000FF")
  (check-exn exn:fail:contract? (lambda () (make-system-look #:accent "blue"))))

(test-case "Inter is bundled and registered for this process, with its licence"
  (for ([f (in-list inter-files)]) (check-true (file-exists? f)))
  (check-true (file-exists? (build-path (let-values ([(d n _) (split-path (car inter-files))]) d) "Inter-OFL.txt")))
  (when (memq (system-type 'os) '(unix macosx))
    (check-equal? (ensure-inter!) "Inter")
    (check-equal? (car (font-families (theme-font light-theme))) "Inter")))

(test-case "motion tokens, all zero under reduced motion"
  (check-equal? (theme-metric light-theme 'motion-fast) 150)
  (check-equal? (theme-metric light-theme 'motion-loop) 2000)
  (define calm (rally-theme #:reduced-motion? #t))
  (for ([k '(motion-fast motion-normal motion-loop)]) (check-equal? (theme-metric calm k) 0))
  (check-true (theme-axis calm 'reduced-motion?)))

(test-case "icons: the imported subset draws, and directional ones mirror right to left"
  (check-true (>= (length (icon-names)) 30))
  (check-true (icon-mirrors? 'arrow-left))
  (check-false (icon-mirrors? 'add))
  (define (ink-at name dir x y)
    (define bm (make-image 40 40))
    (draw-icon! (image-gfx bm) name 0 0 40 "black" #:direction dir)
    (define px (make-bytes 4)) (get-argb-pixels bm x y 1 1 px) (bytes-ref px 0))
  (check-true (> (ink-at 'add 'ltr 20 20) 128) "the plus crosses the centre")
  ;; the arrow's head is at the left in ltr, at the right in rtl
  (check-true (> (ink-at 'arrow-left 'ltr 8 20) 128))
  (check-true (> (ink-at 'arrow-left 'rtl 32 20) 128))
  ;; lists have a drawing of their own for right to left: the lines go to the other side, and the numbers aren't mirrored
  (for ([name '(text-number-list text-bullet-list)])
    (check-true (icon-mirrors? name))
    (check-true (> (ink-at name 'ltr 28 19) 128)) (check-false (> (ink-at name 'ltr 11 19) 128))
    (check-true (> (ink-at name 'rtl 11 19) 128)) (check-false (> (ink-at name 'rtl 28 19) 128)))
  (check-false (for*/and ([y 40] [x 14]) (equal? (> (ink-at 'text-number-list 'ltr x y) 128) (> (ink-at 'text-number-list 'rtl (- 39 x) y) 128)))
               "its numbers can still be read"))

(define-element dial
  #:style-names (#:parts (knob track) #:states (open) #:properties (needle))
  #:properties (append look-properties (properties [needle 'accent paint])))
(define-style-names big-dial #:from dial #:parts (rim))

(test-case "element-style checks its names while it compiles, and gives style-rule's rules"
  (define-element-style s #:for dial
    [background 'surface radius 2 needle 'accent]
    [#:states (hover open) #:part knob #:class accent background 'brand font 'title])
  (check-equal? s (list (style-rule 'background 'surface 'radius 2 'needle 'accent)
                        (style-rule #:states '(hover open) #:part 'knob #:class 'accent 'background 'brand 'font 'title)))
  (check-equal? (element-style #:for big-dial [#:part rim border 'stroke] [#:part knob border 'stroke])
                (list (style-rule #:part 'rim 'border 'stroke) (style-rule #:part 'knob 'border 'stroke)))
  (define-syntax-rule (refuses rx form) (check-exn rx (lambda () (convert-compile-time-error form))))
  (refuses #rx"unknown state" (element-style [#:states (hovered) background 'surface]))
  (refuses #rx"unknown state" (element-style [#:states (open) background 'surface]))
  (refuses #rx"unknown style property" (element-style [backgruond 'surface]))
  (refuses #rx"unknown part.*knob" (element-style #:for dial [#:part nob background 'surface]))
  (refuses #rx"unknown part" (element-style [#:part knob background 'surface]))
  (refuses #rx"gauge-style-names is not defined" (element-style #:for gauge [background 'surface]))
  (refuses #rx"twice" (element-style [radius 1 radius 2])))

(test-case "a theme has every name that its rules and effects give (#357)"
  (define (refuses rx thunk) (check-exn (lambda (x) (and (exn:fail:contract? x) (regexp-match? rx (exn-message x)))) thunk))
  (define (refine . kvs) (lambda () (theme-refine light-theme 'dial (list (apply style-rule kvs)))))
  (refuses #rx"theme-refine:.*name: 'surfaec.*property: 'background.*names it has" (refine 'background 'surfaec))
  (refuses #rx"radius" (refine 'radius 'surface))
  (refuses #rx"font" (refine 'font 'surface))
  (refuses #rx"shadow" (refine 'shadow 'shadow-crad))
  (refuses #rx"no colour for a role.*acent" (refine 'shadow (shadow #:color 'acent)))
  (check-pred theme? ((refine 'background 'control-line 'shadow 'shadow-card 'font 'bold 'radius 'radius-sm)))
  (check-pred theme? ((refine 'needle 'pointed)) "a property of the type's own may hold any symbol")
  (refuses #rx"theme-set-control:" (lambda () (theme-set-control light-theme 'dial (element-style [border 'brand]))))
  (refuses #rx"make-theme:" (lambda () (make-theme #:colors (hasheq 'text "black") #:controls (hasheq 'dial (element-style [border 'brand])))))
  (refuses #rx"make-theme:.*accent" (lambda () (make-theme #:colors (hasheq 'text "black") #:effects (hasheq 'edge 'accent))))
  (check-pred theme? (make-theme #:colors (hasheq 'text "black" 'brand "red") #:controls (hasheq 'dial (element-style [border 'brand])))))

(test-case "two themes with other effects are not the same"
  (define (with-edge c) (make-theme #:colors (hasheq 'text "black") #:effects (hasheq 'edge c)))
  (check-true (same-theme? (with-edge "red") (with-edge "red")))
  (check-false (same-theme? (with-edge "red") (with-edge "blue"))))

(test-case "contrast: every named text style on a text's ground, and on a search match"
  (for* ([s (in-list schemes)] [(name style) (in-hash default-text-styles)] [ground '(surface match)])
    (define t (cdr s))
    (define ink (or (text-style-color style) 'text))
    (check-true (>= (contrast-ratio (theme-color t ink) (theme-color t ground)) (if (eq? (car s) 'high-contrast) 7 4.5))
                (format "~a ~a on ~a: ~a" (car s) name ground (contrast-ratio (theme-color t ink) (theme-color t ground)))))
  (for ([s (in-list schemes)])
    (check-false (equal? (color->hex (theme-color (cdr s) 'match)) (color->hex (theme-color (cdr s) 'selection))) "told from the selection")))

(test-case "what is not a theme is refused where it is given (#33)"
  (define (blames rx thunk) (check-exn (lambda (x) (and (exn:fail:contract? x) (regexp-match? rx (exn-message x)))) thunk))
  (blames #rx"make-root: contract violation" (lambda () (make-root (column) #:theme 'dark)))
  (blames #rx"make-headless: contract violation" (lambda () (make-headless (column) #:theme "dark")))
  (blames #rx"theme" (lambda () (column #:theme 'dark)))
  (define r (make-root (column) #:theme (lambda () light-theme)))
  (check-equal? (theme-axis (element-theme (root-element r)) 'scheme) 'light)
  (blames #rx"root-set-theme!: contract violation" (lambda () (root-set-theme! r 'dark)))
  (blames #rx"root-set-theme!: broke its own contract|root-set-theme!: contract violation"
          (lambda () (root-set-theme! r (lambda () 'dark)) (element-theme (root-element r))))
  (root-set-theme! r #f)
  (check-true (theme? (element-theme (root-element r)))))

(test-case "a window given no theme has text that can be read on its ground"
  (check-true (>= (contrast-ratio (theme-color default-theme 'text) (theme-color default-theme 'window)) 4.5)))

(test-case "a quiet button has no box while it is disabled either"
  (define-values (_style th) (resolve-look light-theme 'button #f '(disabled) 'subtle))
  (check-equal? (map (lambda (k) (hash-ref th k)) '(background border foreground)) '(#f #f text-disabled)))

(test-case "a style or a class that the theme does not have is said once, with the names there are, and the control is drawn"
  (define (said theme . els)
    (define r (make-log-receiver (current-logger) 'error 'rally))
    (define hl (make-headless (apply column els) #:width 300 #:height 200 #:theme theme))
    (headless-frame! hl)
    (let loop () (define v (sync/timeout 0 r)) (if v (cons (vector-ref v 1) (loop)) '())))
  (define wrong-style (said (theme-refine light-theme 'text '()) (button "Save" #:style 'primary) (button "Again" #:style 'primary)))
  (check-equal? (length wrong-style) 1)
  (check-regexp-match #rx"button: the theme has no element style for #:style 'primary; it has: .*button.*For #:style-class, 'button has: accent, subtle"
                      (first wrong-style))
  (define wrong-class (said (theme-refine light-theme 'text '()) (button "Go" #:style-class 'acent)))
  (check-equal? (length wrong-class) 1)
  (check-regexp-match #rx"'button has no rule for #:style-class 'acent; it has: accent, subtle" (first wrong-class))
  (check-equal? (said (theme-refine light-theme 'button (element-style [#:class danger background 'error])) (button "Delete" #:style-class 'danger)) '()
                "a class the application's own rules name")
  (check-equal? (said default-theme (button "Go" #:style-class 'accent #:style 'mine)) '() "a theme that styles nothing"))

(test-case "the default theme has every colour that Rally's own have, so a name that is right in a window is right before (#720)"
  (for ([role (in-list semantic-roles)]) (check-true (hash-has-key? (theme-colors default-theme) role) (format "~a" role)))
  (for* ([role '(stroke-strong)] [ground '(window surface)]) (check-true (>= (contrast-ratio (theme-color default-theme role) (theme-color default-theme ground)) 3) (format "~a on ~a" role ground)))
  (for ([pair '((on-accent accent) (on-selection selection) (accent-on-selection selection) (on-row-selection row-selection) (accent-text window) (caution window) (text control) (text-2 control))])
    (check-true (>= (contrast-ratio (theme-color default-theme (car pair)) (theme-color default-theme (cadr pair))) 4.5) (format "~a" pair))))
