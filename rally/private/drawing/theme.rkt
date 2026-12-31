#lang racket/base
;; A theme: the colours, fonts and metrics rally's controls are drawn with, as one immutable value.
;; Pure.
;;
;;   (make-theme #:colors h #:font f #:bold-font b #:metrics m #:type t #:axes a #:controls c
;;                                         h: role -> an rgba, a colour name, "#RRGGBB" or "#AARRGGBB";
;;                                         m: metric name -> number (see default-metrics);
;;                                         t: type role ('caption 'body ...) -> a font;
;;                                         a: the axes the theme was made for (below)
;;               #:effects e)               e: name -> a colour, a role, a gradient, a shadow, a list of shadows or one of filters
;;                                          (effect.rkt), or a material
;;                                         (paint.rkt), which may name roles: what an element style may name where
;;                                         one colour is not enough
;;   theme-color  theme-font  theme-bold-font  theme-metric  theme-type  theme-axis  theme-effects
;;   (theme-value t v)                     what v stands for: a role's colour, a metric or an effect by its name, a
;;                                         gradient or shadows with their roles as colours, a material's fallback; anything else is itself
;;   (theme-material t v)                  the material (material.rkt) that v is or names, with its tint a colour, or #f
;;
;; Axes (design §10, "Per-platform adaptation"): data, not code branches. 'scheme (light, dark,
;; high-contrast, high-contrast-light), 'density (compact, normal, touch), 'os (macos, windows, linux), 'reduced-motion?,
;; 'reduced-transparency?, ;; and what follows from the OS: 'primary-modifier (cmd or ctrl), 'dialog-buttons (the order of
;; affirmative and cancel: '(cancel ok) on macOS and GNOME, '(ok cancel) on Windows),
;; 'overlay-scrollbars?, 'springy-scrolling? (what fingers scroll gives way past its end). A theme made without them answers the defaults in default-axes.
;;   theme/c                               what a root and a window take: a theme, or a thunk giving one
;;   (current-theme)                       the theme a drawing uses now (below)
;;   (call-with-theme t thunk)             draw with t: a control's own theme, for one paint
;;   (set-theme-source! thunk)             the app's theme when no drawing names one: a thunk, asked
;;                                         each time, so it can follow light and dark itself
;;   (has-theme-source?)                   whether the app has set one
;;
;; Which theme a drawing uses: the one call-with-theme names for its dynamic extent (a control with
;; a theme of its own paints under it), else the app's source, else rally's own light theme. A
;; drawing function never reads a theme from anywhere else, so a test draws any theme it is given.
;;
;; The roles controls use: window (what everything is drawn on), surface (a box's fill), text, text-2 (quieter text), text-disabled,
;; stroke (outlines and rules), line-highlight (a sunk fill), selection, accent (focus, the chosen
;; item), match (behind what a search found), success, error, shadow (what a shadow is made of). An app's theme may hold
;; more; a role missing falls back to `text`, and a theme with no shadow role draws no shadow.
(require "../base/contract.rkt" "color.rkt" "effect.rkt" "font.rkt" "material.rkt" "paint.rkt" "text-style.rkt" "style-rule.rkt"
         (only-in "../base/host-os.rkt" current-host-os))
;;
;; The names that a theme's element styles give as values, and the roles in its effects, are checked when a theme is
;; made, also by theme-refine and theme-set-control: a rule that names what the theme lacks raises, with the names it has.
;; What is built is checked in full, once. What is read is not: every control reads its theme on every
;; frame, and walking the palette on each read doubled the frame's time.
(define role->rules/c (hash/c symbol? (listof style-rule?) #:immutable #t #:flat? #t))
(define metrics/c (hash/c symbol? real? #:immutable #t #:flat? #t))
(define axes/c (hash/c symbol? any/c #:immutable #t #:flat? #t))
(define effects/c (hash/c symbol? (or/c symbol? color/c gradient? shadow? (listof shadow?) (listof filter-value?) material?) #:immutable #t #:flat? #t))
(provide
 (contract-out
  [theme? (-> any/c boolean?)]
  [theme/c contract?]
  [theme-colors (-> theme? hash?)]
  [theme-font (-> theme? font?)]
  [theme-bold-font (-> theme? font?)]
  [theme-metrics (-> theme? hash?)]
  [theme-axes (-> theme? hash?)]
  [make-theme (->* (#:colors (hash/c symbol? color/c #:flat? #t))
                   (#:font font? #:bold-font (or/c #f font?) #:metrics metrics/c #:controls role->rules/c
                    #:type (hash/c symbol? font? #:flat? #t) #:axes axes/c
                    #:text-styles (hash/c symbol? text-style? #:flat? #t) #:effects effects/c)
                   theme?)]
  [theme-effects (-> theme? hash?)]
  [theme-value (-> theme? any/c any/c)]
  [theme-material (-> theme? any/c (or/c #f material?))]
  [theme-color (-> theme? symbol? (or/c string? rgba?))]
  [theme-metric (-> theme? symbol? real?)]
  [theme-type (-> theme? symbol? font?)]
  [theme-axis (-> theme? symbol? any/c)]
  [theme-text-style (-> theme? symbol? text-style?)]
  [default-text-styles (and/c hash? immutable?)]
  [default-theme theme?]
  [default-metrics metrics/c]
  [default-axes axes/c]
  [theme-control-rules (-> theme? symbol? (values list? list?))]
  [theme-style-names (-> theme? (listof symbol?))]
  [theme-refine (-> theme? symbol? (listof style-rule?) theme?)]
  [theme-set-control (-> theme? symbol? (listof style-rule?) theme?)]
  [current-theme (-> theme?)]
  [call-with-theme (-> (or/c #f theme?) (-> any) any)]
  [set-theme-source! (-> (or/c #f (-> theme?)) void?)]
  [has-theme-source? (-> boolean?)]
  [same-theme? (-> theme? theme? boolean?)]))

;; controls: element type name -> its element style, a list of rules (style.rkt's `rule`), in order;
;; app-rules: the same, appended by the application (theme-refine), applied after them.
(struct theme (colors font bold-font metrics controls app-rules type-ramp axes text-styles effects))
(define theme/c (or/c theme? (-> theme?)))
;; Whether a window looks the same in both: their parts are equal.
(define (same-theme? a b)
  (or (eq? a b)
      (for/and ([part (in-list (list theme-colors theme-font theme-bold-font theme-metrics theme-controls theme-app-rules
                                     theme-type-ramp theme-axes theme-text-styles theme-effects))])
        (equal? (part a) (part b)))))

;; Metrics a control's layout reads from its theme, with rally's own values.
(define default-metrics
  (hasheq 'radius-sm 3         ; inputs: fields, pop-ups
          'radius-mark 3       ; a check box
          'radius-md 4         ; buttons
          'radius-lg 8         ; cards and what holds other things
          'radius-overlay 4    ; what is above the window: menus, lists in popups, dialogs
          'list-row-pad 4      ; above and below a list row's text
          'list-pad 4          ; above a list's first row and below its last
          'list-inset 12       ; a flat list's text from its edge
          'list-indent 16      ; per tree level
          'list-marker 2       ; the selected row's accent marker
          'mark-size 16        ; a check box, a radio button, a switch's height (it is twice as wide), a slider's thumb
          'icon-size 16        ; an icon that is given no size: a button's, a list's row's, a tab's
          'thumb-reach 0       ; how far beside a slider's thumb it is still hit
          'stepper-reach 4     ; beside a stepper's chevrons
          'divider-reach 3     ; on each side of a split pane's or a dock divider's line, which is 1 wide
          'touch-size 0        ; how large a small thing to press is at the least: half a stepper, a tree's chevron, a tab's close button
          'control-height 22   ; a button's, a field's and a pop-up's box (density sets it in a Fluent theme)
          'border-width 1      ; a line around a control, and a cell's border when its style names none
          'focus-width 2 'focus-gap 1 ; the keyboard focus ring, and how far outside its box it starts
          'dock-strip-pad 4    ; a dock strip's height over a control's
          ;; a drawn menu bar: how high it and a title in it are, a title's text from its sides, its highlight's corners
          'menu-bar-height 28 'menu-title-height 22 'menu-title-padding 10 'menu-title-radius 3
          'motion-fast 150 'motion-normal 250 'motion-loop 2000)) ; how long a change takes, and once round, in ms

(define (axes-of os)
  (hasheq 'scheme 'light 'density 'compact 'os os 'desktop #f
          'reduced-motion? #f 'reduced-transparency? #f 'primary-modifier (if (eq? os 'macos) 'cmd 'ctrl)
          'dialog-buttons (if (eq? os 'windows) '(ok cancel) '(cancel ok))
          'tab-indicator 'underline      ; how a chosen tab is marked: 'underline or 'pill
          'overlay-scrollbars? (eq? os 'macos) 'springy-scrolling? (eq? os 'macos)))
(define default-axes (axes-of (current-host-os)))

;; The named text styles (text-style.rkt) every theme has; #:text-styles replaces some or adds more.
(define default-text-styles
  (hasheq 'strong (text-style #:weight 'bold) 'emphasis (text-style #:slant 'italic) 'code (text-style #:family 'code)
          'heading (text-style #:weight 'bold #:size 1.25) 'link (text-style #:color 'accent #:underline 'line)
          'keyword (text-style #:color 'accent) 'string (text-style #:color 'success)
          'comment (text-style #:color 'text-2 #:slant 'italic) 'dim (text-style #:color 'text-2)
          'hint (text-style #:color 'text-2 #:size 0.9) 'line-number (text-style #:color 'text-2 #:size 0.9)
          'match (text-style #:background 'match) 'error (text-style #:underline 'wavy #:underline-color 'error)
          'recognized (text-style #:underline 'dotted #:underline-color 'text-2)
          'composition (text-style #:underline 'line)))

(define (bold-of f) (font-with f #:weight 'bold))

(define (make-theme #:colors colors #:font [font (font #:family 'system #:size 13)]
                    #:bold-font [bold #f] #:metrics [metrics default-metrics] #:controls [controls (hasheq)]
                    #:type [type (hasheq)] #:axes [axes (hasheq)] #:text-styles [text-styles (hasheq)]
                    #:effects [effects (hasheq)])
  ;; a theme that says nothing of the focus ring has it in its accent, with no line inside it
  (define given (for/hasheq ([(k v) (in-hash colors)]) (values k (parse-color v))))
  (define roles
    (for/fold ([m given]) ([(role c) (in-hash (hasheq 'focus-ring (role-color given 'accent) 'focus-ring-inner no-color 'typing-ring (role-color given 'accent)))])
      (if (hash-has-key? m role) m (hash-set m role c))))
  (for ([(name v) (in-hash effects)] #:unless (color/c v))
    (define fallback (and (material? v) (material-fallback v)))
    (for ([role (in-list (cond [(symbol? v) (list v)]
                               [(and (symbol? fallback) (not (hash-has-key? effects fallback))) (cons fallback (roles-in v))]
                               [else (roles-in v)]))])
      (check-role 'make-theme role roles "effect" name)))
  (define made
    (theme roles font (or bold (bold-of font))
           (for/fold ([m default-metrics]) ([(k v) (in-hash metrics)]) (hash-set m k v))
           controls (hasheq) type
           (for/fold ([a (axes-of (current-host-os))]) ([(k v) (in-hash axes)]) (hash-set a k v))
           (for/fold ([m default-text-styles]) ([(k v) (in-hash text-styles)]) (hash-set m k v))
           (for/hasheq ([(k v) (in-hash effects)])
             (values k (cond [(symbol? v) (role-color roles v)] [(color/c v) (parse-color v)]
                             [else (resolve v (lambda (role) (role-color roles role)))])))))
  (for ([(style rules) (in-hash controls)]) (check-rules 'make-theme made style rules))
  made)

;; ---- the names a rule gives ---------------------------------------------------------------------------

;; Type roles that need no entry in the ramp: theme-type answers for them.
(define type-roles (for/hasheq ([r (in-list '(bold caption body body-strong subtitle title display))]) (values r #t)))
;; The tables that a name for this look property may be in; #f for a type's own property, whose symbols may mean anything.
(define (tables-for t property)
  (case property
    [(background border) (list (theme-colors t) (theme-effects t))]
    [(foreground focus) (list (theme-colors t))]
    [(radius border-width control-height padding-x shadow-radius) (list (theme-metrics t))]
    [(font) (list type-roles (theme-type-ramp t))]
    [(shadow effects) (list (theme-effects t))]
    [else #f]))
(define (check-rules who t style rules)
  (for* ([r (in-list rules)] [(property v) (in-hash (style-rule-values r))])
    (define arity (case property [(draw) (and (style-rule-part r) 6)] [(backdrop) 4] [else #f]))
    (when (and arity v (not (and (procedure? v) (procedure-arity-includes? v arity))))
      (raise-arguments-error who (format "a rule's ~a is not a procedure of ~a arguments" property arity) "given" v "element style" style))
    (define named (if (material? v) (material-fallback v) v))
    (define tables (and (symbol? named) (not arity) (tables-for t property)))
    (when tables
      (unless (for/or ([names (in-list tables)]) (hash-has-key? names named))
        (raise-arguments-error who "the theme has nothing by the name that a rule gives"
                               "name" named "element style" style "property" property
                               "names it has" (sort (apply append (map hash-keys tables)) symbol<?))))
    (for ([role (in-list (roles-in v))]) (check-role who role (theme-colors t) "element style" style))))
;; A theme with no shadow role draws no shadow, on purpose.
(define (check-role who role colors what name)
  (unless (or (eq? role 'shadow) (hash-has-key? colors role))
    (raise-arguments-error who "the theme has no colour for a role" "role" role what name
                           "roles it has" (sort (hash-keys colors) symbol<?))))
(define (holds-roles? v) (or (gradient? v) (material? v) (shadow? v) (and (pair? v) (list? v) (or (andmap shadow? v) (filters? v)))))
(define (filters? v) (andmap filter-value? v))
;; v, which holds roles, with colours in their place. A material's fallback that is a name stays one: it may name an effect.
(define (resolve v role->color)
  (define (color-of c) (if (symbol? c) (role->color c) c))
  (cond
    [(material? v) (map-material v color-of (lambda (p) (if (gradient? p) (resolve-roles p role->color) p)))]
    [(and (pair? v) (filters? v)) (for/list ([f (in-list v)]) (if (tint-filter? f) (tint-filter (color-of (tint-filter-color f)) (tint-filter-amount f)) f))]
    [else (resolve-roles v role->color)]))
(define (roles-in v)
  (define found '())
  (when (holds-roles? v) (resolve v (lambda (role) (set! found (cons role found)) no-color)))
  found)

;; An element type's rules: the element style's, then the application's.
(define (theme-control-rules t type)
  (values (hash-ref (theme-controls t) type '()) (hash-ref (theme-app-rules t) type '())))
;; The element styles t has rules for, in alphabetical order.
(define (theme-style-names t)
  (sort (hash-keys (for/fold ([m (theme-controls t)]) ([(k v) (in-hash (theme-app-rules t))]) (hash-set m k v))) symbol<?))
;; t with rules appended for an element type, applied after the theme's own.
(define (theme-refine t type rules)
  (check-rules 'theme-refine t type rules)
  (struct-copy theme t [app-rules (hash-update (theme-app-rules t) type (lambda (rs) (append rs rules)) '())]))
;; t with an element type's whole element style replaced.
(define (theme-set-control t type rules)
  (check-rules 'theme-set-control t type rules)
  (struct-copy theme t [controls (hash-set (theme-controls t) type rules)]))

(define (theme-color t role) (role-color (theme-colors t) role))
(define (role-color colors role)
  (hash-ref colors role (lambda () (if (eq? role 'shadow) no-color (hash-ref colors 'text "black")))))
(define no-color (parse-color "#00000000"))
(define (theme-value t v)
  (cond
    [(symbol? v)
     (define named
       (hash-ref (theme-colors t) v
                 (lambda () (hash-ref (theme-metrics t) v (lambda () (hash-ref (theme-effects t) v v))))))
     (if (material? named) (theme-value t (material-fallback named)) named)]
    [(material? v) (theme-value t (material-fallback v))]
    [(holds-roles? v)
     (resolve v (lambda (role) (theme-color t role)))]
    [else v]))
(define (theme-material t v)
  (define m (if (symbol? v) (hash-ref (theme-effects t) v #f) v))
  (and (material? m) (resolve m (lambda (role) (theme-color t role)))))
(define (theme-metric t key) (hash-ref (theme-metrics t) key))
;; A type role's font ('caption 'body 'body-strong 'subtitle 'title 'display); the theme's font for a
;; role it has no ramp entry for.
(define (theme-type t role) (hash-ref (theme-type-ramp t) role (lambda () (if (eq? role 'body-strong) (theme-bold-font t) (theme-font t)))))
;; A name no theme knows is plain, so an extension's text is readable under a theme that has never heard of it.
(define (theme-text-style t name) (hash-ref (theme-text-styles t) name plain-text-style))
(define (theme-axis t key) (hash-ref (theme-axes t) key (lambda () (hash-ref (axes-of (current-host-os)) key #f))))

;; rally's own: a light, quiet palette. It has every role that a theme of Rally's has (semantic-roles), as an element that is in no window yet is
;; looked at in it, and a name that is right in the window has to be right there.
(define default-theme
  (make-theme #:colors (hasheq 'control "#EDEDE8" 'control-hover "#E4E4DE" 'control-pressed "#DADAD2" 'control-disabled "#F3F3EF"
                               'subtle-hover "#EFEFE9" 'subtle-pressed "#E2E2DB" 'row-hover "#EFEFE9" 'stroke-strong "#84847C" 'divider "#E4E4DE" 'strip-line "#B8B8B0"
                               'accent-hover "#567F56" 'accent-pressed "#3F6B3F" 'accent-disabled "#C9CFC7" 'accent-text "#3A633A"
                               'on-accent "#FFFFFF" 'on-accent-disabled "#6A6F68" 'focus-outer "#2A2A28" 'focus-inner "#FFFFFF" 'caution "#7A5A1E" 'smoke "#4D000000"
                               'on-selection "#2A2A28" 'accent-on-selection "#325632" 'row-selection "#D5E3D3" 'on-row-selection "#2A2A28" 'selection-ground "#E6EEE5"
                               'window "#FFFFFF" 'surface "#F8F8F6" 'text "#2A2A28" 'text-2 "#686860" 'text-disabled "#888880"
                               'stroke "#DCDCD4" 'line-highlight "#EFEFE9" 'selection "#D5E3D3" 'match "#F6E8B4"
                               'accent "#4A7C4A" 'success "#3A5C3A" 'error "#7A3526" 'shadow "#24000000")))

(define theme-source #f)
(define (set-theme-source! thunk) (set! theme-source thunk))
(define (has-theme-source?) (and theme-source #t))

(define drawing-theme (make-parameter #f))
(define (current-theme) (or (drawing-theme) (and theme-source (theme-source)) default-theme))
(define (call-with-theme t thunk)
  (if t (parameterize ([drawing-theme t]) (thunk)) (thunk)))
