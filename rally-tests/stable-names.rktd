;; Written by `racket rally-tools/stable.rkt record`: what each stable name takes. See that file.
((signal
  rally
  procedure
  (arguments "1")
  (required)
  (options name equal?)
  (contract
   "(->* (any/c) (#:equal? (-> any/c any/c any/c) #:name (or/c #f symbol? string?)) writable-signal?)"))
 (signal?
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> any/c boolean?)"))
 (writable-signal?
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> any/c boolean?)"))
 (signal-ref
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> signal? any/c)"))
 (signal-peek
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> signal? any/c)"))
 (signal-set!
  rally
  procedure
  (arguments "2")
  (required)
  (options)
  (contract "(-> writable-signal? any/c any/c)"))
 (signal-update!
  rally
  procedure
  (arguments "2")
  (required)
  (options)
  (contract "(-> writable-signal? (-> any/c any/c) any/c)"))
 (signal-post!
  rally
  procedure
  (arguments "2")
  (required)
  (options)
  (contract "(-> writable-signal? any/c void?)"))
 (computed
  rally
  procedure
  (arguments "1")
  (required)
  (options name equal?)
  (contract
   "(->* ((-> any/c)) (#:equal? (-> any/c any/c any/c) #:name (or/c #f symbol? string?)) signal?)"))
 (signal-map
  rally
  procedure
  (arguments "#(struct:arity-at-least 1)")
  (required)
  (options equal?)
  (contract
   "(->* ((unconstrained-domain-> any/c) signal?) (#:equal? (-> any/c any/c any/c)) #:rest (listof signal?) signal?)"))
 (signal-observe!
  rally
  procedure
  (arguments "2")
  (required)
  (options)
  (contract "(-> signal? (-> any/c any/c) (-> void?))"))
 (with-transaction rally syntax)
 (while-attached!
  rally
  procedure
  (arguments "2")
  (required)
  (options)
  (contract "(-> element? (-> any) element?)"))
 (open-window
  rally
  procedure
  (arguments "1")
  (required)
  (options
   title
   width
   height
   min-width
   min-height
   resizable?
   theme
   follow-appearance
   can-close?
   on-close
   owner
   modal?
   icon)
  (contract
   "(->* (element?) (#:can-close? (or/c (-> any/c) (-> (-> any) any)) #:edited? (or/c boolean? signal?) #:file (or/c #f path-string? signal?) #:follow-appearance (or/c #f (-> system-look? (or/c #f (or/c theme? (-> theme?))))) #:height (or/c (and/c real? positive?) (quote content)) #:icon (or/c #f picture?) #:menu-bar? boolean? #:min-height (or/c (>=/c 0) (quote content)) #:min-width (or/c (>=/c 0) (quote content)) #:modal? boolean? #:on-activate (-> boolean? any) #:on-close (-> any) #:owner (or/c #f open-window?) #:placement (or/c #f placement?) #:resizable? boolean? #:screen (or/c #f natural?) #:theme (or/c #f (or/c theme? (-> theme?))) #:title (or/c string? signal?) #:width (or/c (and/c real? positive?) (quote content)) #:x (or/c #f rational?) #:y (or/c #f rational?)) native-window?)"))
 (window? rally procedure (arguments "1") (required) (options) (contract #f))
 (window-close!
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> native-window? any)"))
 (window-closed?
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> native-window? boolean?)"))
 (window-content
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> open-window? element?)"))
 (window-to-front!
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> open-window? void?)"))
 (wait-for-windows
  rally
  procedure
  (arguments "0")
  (required)
  (options)
  (contract #f))
 (call-soon
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> (-> any) void?)"))
 (call-now
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> (-> any) any)"))
 (call-after
  rally
  procedure
  (arguments "2")
  (required)
  (options)
  (contract "(-> (>=/c 0) (-> any) (-> void?))"))
 (focus!
  rally
  procedure
  (arguments "(1 2)")
  (required)
  (options)
  (contract "(->* (element?) ((or/c #f open-window?)) any)"))
 (ask-choice
  rally
  procedure
  (arguments "4")
  (required)
  (options title detail default until)
  (contract
   "(->* ((or/c #f open-window?) string? (and/c (listof string?) pair? .../windows/window.rkt:190:75) (-> (or/c #f natural?) any)) (#:default (or/c #f natural?) #:detail (or/c #f string?) #:title (or/c #f string?) #:until (or/c #f signal? evt?)) void?)"))
 (choose-file
  rally
  procedure
  (arguments "3")
  (required)
  (options title directory name filters multiple?)
  (contract
   "(->* ((or/c #f open-window?) (or/c (quote open) (quote save) (quote folder)) (-> (or/c #f (listof path?)) any)) (#:add-ending? (or/c boolean? (-> string? any/c)) #:directory (or/c #f path-string?) #:filters (listof (list/c string? (listof string?))) #:multiple? boolean? #:name (or/c #f string?) #:title (or/c #f string?)) void?)"))
 (request-clipboard-text
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> (-> (or/c #f string?) any) void?)"))
 (set-clipboard-text!
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> string? void?)"))
 (row
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (gap "(>=/c 0)" "0")
  (align
   "(or/c (quote start) (quote center) (quote end) (quote stretch))"
   "(quote stretch)")
  (padding "(>=/c 0)" "0")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (column
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (gap "(>=/c 0)" "0")
  (align
   "(or/c (quote start) (quote center) (quote end) (quote stretch))"
   "(quote stretch)")
  (padding "(>=/c 0)" "0")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (stack
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (wrap-row
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (gap "(>=/c 0)" "0")
  (line-gap "(>=/c 0)" "0")
  (align "(or/c (quote start) (quote center) (quote end))" "(quote center)")
  (padding "(>=/c 0)" "0")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (grid
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (columns "(listof (or/c (>=/c 0) (quote auto) fr?))" "(list (fr 1))")
  (rows "(listof (or/c (>=/c 0) (quote auto) fr?))" "(list (quote auto))")
  (column-gap "(>=/c 0)" "0")
  (row-gap "(>=/c 0)" "0")
  (padding "(>=/c 0)" "0")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (fr
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> (and/c real? positive?) fr?)"))
 (scroll-area
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (scroll "(or/c (quote vertical) (quote both))" "(quote vertical)")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (split-pane
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (position "(>=/c 0)" "240")
  (min "(>=/c 0)" "0")
  (max "(>=/c 0)" "+inf.0")
  (orientation
   "(or/c (quote horizontal) (quote vertical))"
   "(quote horizontal)")
  (on-change "(or/c #f (-> real? any))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (reveal
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (open? "boolean?" "#f")
  (gap "(>=/c 0)" "0")
  (align
   "(or/c (quote stretch) (quote start) (quote center) (quote end))"
   "(quote stretch)")
  (padding "(>=/c 0)" "0")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (element? rally procedure (arguments "1") (required) (options) (contract #f))
 (text
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (wrap? "boolean?" "#f")
  (align "(or/c (quote start) (quote center) (quote end))" "(quote start)")
  (font "(or/c #f symbol? font? text-style?)" "#f")
  (foreground "any/c" "(quote text)")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (button
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (action "(or/c #f (-> any))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (icon-button
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (action "(or/c #f (-> any))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (checkbox
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (checked? "boolean?" "#f")
  (on-change "(or/c #f (-> boolean? any))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (switch
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (checked? "boolean?" "#f")
  (on-change "(or/c #f (-> boolean? any))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (choice
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (label "(-> any/c string?)" "default-label")
  (selected "any/c" "the-first")
  (on-change "(or/c #f (-> any/c any))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (radio-group
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (label "(-> any/c string?)" "default-label")
  (selected "any/c" "the-first")
  (on-change "(or/c #f (-> any/c any))" "#f")
  (orientation "(or/c (quote vertical) (quote horizontal))" "(quote vertical)")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (slider
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (value "rational?" "0")
  (min "rational?" "0")
  (max "rational?" "100")
  (step "(or/c #f (and/c rational? positive?))" "1")
  (format "(or/c #f (-> rational? string?))" "#f")
  (on-change "(or/c #f (-> rational? any))" "#f")
  (orientation
   "(or/c (quote horizontal) (quote vertical))"
   "(quote horizontal)")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (slider-value
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> slider? rational?)"))
 (progress
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (value "(or/c #f (real-in 0 1))" "0")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (number-field
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (min "real?" "-inf.0")
  (max "real?" "+inf.0")
  (step "(and/c rational? positive?)" "1")
  (decimals "natural?" "0")
  (placeholder "string?" "\"\"")
  (validate "(or/c #f (-> rational? (or/c #f string?)))" "#f")
  (on-change "(or/c #f (-> any/c any))" "#f")
  (on-enter "(or/c #f (-> any/c any))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (text-field
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (placeholder "string?" "\"\"")
  (obscured? "boolean?" "#f")
  (parse "(or/c #f (-> string? (or/c any/c invalid?)))" "#f")
  (format "(or/c #f (-> any/c string?))" "#f")
  (validate "(or/c #f (-> any/c (or/c #f string?)))" "#f")
  (on-change "(or/c #f (-> any/c any))" "#f")
  (on-enter "(or/c #f (-> any/c any))" "#f")
  (on-problem "(or/c #f (-> (or/c #f string?) any))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (text-field-text
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> text-field? string?)"))
 (text-field-value
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> text-field? any/c)"))
 (text-area
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (on-change "(or/c #f (-> string? any))" "#f")
  (wrap? "boolean?" "#t")
  (read-only? "boolean?" "#f")
  (lines "(or/c #f (quote all) exact-positive-integer?)" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (text-area-text
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> text-view? string?)"))
 (combo-box
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (placeholder "string?" "\"\"")
  (format "(or/c #f (-> any/c string?))" "#f")
  (parse "(or/c #f (-> string? (or/c any/c invalid?)))" "#f")
  (validate "(or/c #f (-> any/c (or/c #f string?)))" "#f")
  (on-change "(or/c #f (-> any/c any))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (tabs
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (selected "(or/c #f natural?)" "0")
  (on-change "(or/c #f (-> exact-nonnegative-integer? any))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (tab
  rally
  procedure
  (arguments "2")
  (required)
  (options icon)
  (contract
   "(->* (string? (or/c element? (-> element?))) (#:icon (or/c #f symbol?)) tab?)"))
 (toolbar
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (image
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (size "(>/c 0)" "16")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (icon
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (size "(>/c 0)" "16")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (canvas
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (on-pointer "(or/c #f (-> event? any))" "#f")
  (on-key "(or/c #f (-> key-event? any/c))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (list-source
  rally
  procedure
  (arguments "1")
  (required)
  (options label key icon detail cells enabled? separator?)
  (contract
   "(->* ((or/c (listof any/c) items?)) (#:cells (-> any/c (listof string?)) #:checked? (-> any/c (or/c #f (quote off) (quote on))) #:detail (-> any/c any/c) #:dimmed? (-> any/c any/c) #:enabled? (-> any/c any/c) #:icon (-> any/c any/c) #:key (-> any/c any/c) #:label (-> any/c any/c) #:mnemonic (-> any/c (or/c #f natural?)) #:popup (-> any/c (or/c #f (quote closed) (quote open))) #:presents (-> any/c any/c) #:separator? (or/c #f (-> any/c any/c)) #:text (or/c #f (-> any/c string?))) item-source?)"))
 (list-view
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (source "item-source?" "(list-source (quote ()))")
  (row "(or/c #f (procedure-arity-includes/c 2))" "#f")
  (row-height
   "(or/c #f (>/c 0) (quote content) (procedure-arity-includes/c 1))"
   "#f")
  (columns
   "(or/c #f (listof (or/c (list/c string? (or/c #f (>/c 0))) (list/c string? (or/c #f (>/c 0)) (or/c (quote start) (quote center) (quote end))))))"
   "#f")
  (selected "any/c" "#f")
  (selection "(or/c (quote one) (quote many))" "(quote one)")
  (selected-keys "immutable-set-of-keys" "(set)")
  (on-select "(or/c #f (-> any/c any))" "#f")
  (on-select-keys "(or/c #f (-> any/c any))" "#f")
  (on-activate "(or/c #f (-> any/c any))" "#f")
  (activate-on "(or/c (quote double) (quote click))" "(quote double)")
  (empty "(or/c #f string?)" "#f")
  (sorted
   "(or/c #f (cons/c natural? (or/c (quote ascending) (quote descending))))"
   "#f")
  (on-sort
   "(or/c #f (-> exact-nonnegative-integer? (or/c (quote ascending) (quote descending)) any))"
   "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (tree
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (label "(-> any/c any/c)" "~a")
  (item-key "(-> any/c any/c)" "values")
  (icon "(-> any/c any/c)" "(const #f)")
  (leaf? "(or/c #f (-> any/c any/c))" "#f")
  (selected "any/c" "#f")
  (on-select "(or/c #f (-> any/c any))" "#f")
  (on-activate "(or/c #f (-> any/c any))" "#f")
  (expanded "(and/c hash? immutable?)" "(hash)")
  (on-expand "(or/c #f (-> any/c boolean? any))" "#f")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(-> any/c any/c)" "(const #t)")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (mutable-items
  rally
  procedure
  (arguments "(0 1)")
  (required)
  (options)
  (contract
   "(->* () ((or/c (listof any/c) vector? treelist?)) mutable-items*?)"))
 (items?
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> any/c boolean?)"))
 (items-count
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> items? natural?)"))
 (items-ref
  rally
  procedure
  (arguments "2")
  (required)
  (options)
  (contract "(-> items? natural? any/c)"))
 (items->list
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> items? (listof any/c))"))
 (items-set!
  rally
  procedure
  (arguments "3")
  (required)
  (options)
  (contract "(-> mutable-items*? natural? any/c void?)"))
 (items-insert!
  rally
  procedure
  (arguments "#(struct:arity-at-least 2)")
  (required)
  (options)
  (contract "(->* (mutable-items*? natural?) #:rest (listof any/c) void?)"))
 (items-append!
  rally
  procedure
  (arguments "#(struct:arity-at-least 1)")
  (required)
  (options)
  (contract "(->* (mutable-items*?) #:rest (listof any/c) void?)"))
 (items-remove!
  rally
  procedure
  (arguments "(2 3)")
  (required)
  (options)
  (contract "(->* (mutable-items*? natural?) (natural?) void?)"))
 (items-move!
  rally
  procedure
  (arguments "(3 4)")
  (required)
  (options)
  (contract "(->* (mutable-items*? natural? natural?) (natural?) void?)"))
 (items-reset!
  rally
  procedure
  (arguments "2")
  (required)
  (options)
  (contract
   "(-> mutable-items*? (or/c (listof any/c) vector? treelist?) void?)"))
 (items-revision
  rally
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> items? (or/c #f signal?))"))
 (items-filter
  rally
  procedure
  (arguments "2")
  (required)
  (options)
  (contract "(-> (or/c signal? (-> any/c any/c)) items? items?)"))
 (items-sort
  rally
  procedure
  (arguments "2")
  (required)
  (options)
  (contract
   "(->* ((or/c signal? (-> any/c any/c any/c)) items?) (#:key (-> any/c any/c)) items?)"))
 (signal-view
  rally
  element
  (arguments "2")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (keyed-view
  rally
  element
  (arguments "2")
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (task-view
  rally
  element
  (arguments "#(struct:arity-at-least 0)")
  (done "(-> any/c (or/c element? inputs?))" required)
  (pending "(-> (or/c element? inputs?))" required)
  (failed "(-> any/c (or/c element? inputs?))" required)
  (name "(or/c #f string?)" "#f")
  (role "(or/c #f role/c)" "#f")
  (grow "(>=/c 0)" "0")
  (width "(or/c #f (>=/c 0))" "#f")
  (height "(or/c #f (>=/c 0))" "#f")
  (min-width "(>=/c 0)" "0")
  (min-height "(>=/c 0)" "0")
  (max-width "(>=/c 0)" "+inf.0")
  (max-height "(>=/c 0)" "+inf.0")
  (visible? "boolean?" "#t")
  (enabled? "(or/c boolean? ...ate/tree/action.rkt:38:33)" "#t")
  (tooltip "(or/c #f string?)" "#f")
  (keys
   "(hash/c |key-spec/c (one of named-keys or a character, or modifiers and one)| (-> any) #:flat? #t)"
   "(hash)")
  (style-class "(or/c #f symbol?)" "#f")
  (align-self
   "(or/c #f (quote start) (quote center) (quote end) (quote stretch))"
   "#f")
  (grid-row "natural?" "0")
  (grid-column "natural?" "0")
  (row-span "exact-positive-integer?" "1")
  (column-span "exact-positive-integer?" "1"))
 (inputs
  rally
  procedure
  (arguments "#(struct:arity-at-least 1)")
  (required)
  (options)
  (contract "(unconstrained-domain-> inputs?)"))
 (light-theme rally value)
 (dark-theme rally value)
 (high-contrast-theme rally value)
 (system-theme
  rally
  procedure
  (arguments "1")
  (required)
  (options accent density)
  (contract #f))
 (rally-theme
  rally
  procedure
  (arguments "0")
  (required)
  (options scheme accent density)
  (contract #f))
 (rect rally/draw procedure (arguments "4") (required) (options) (contract #f))
 (rect?
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract #f))
 (rect-x
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract #f))
 (rect-y
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract #f))
 (rect-w
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract #f))
 (rect-h
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract #f))
 (font
  rally/draw
  procedure
  (arguments "0")
  (required)
  (options family size weight slant)
  (contract
   "(->* () (#:family (or/c (or/c (and/c string? #px\"^[^,\\u0000]+$\") (or/c (quote system) (quote monospace) (quote serif) (quote sans-serif))) (non-empty-listof (or/c (and/c string? #px\"^[^,\\u0000]+$\") (or/c (quote system) (quote monospace) (quote serif) (quote sans-serif))))) #:features (hash/c (and/c string? #px\"^[ -~]{4}$\") natural? #:immutable #t) #:size (and/c rational? (>/c 0)) #:slant (or/c (quote normal) (quote slant) (quote italic)) #:weight (or/c (integer-in 100 1000) (quote thin) (quote ultralight) (quote light) (quote semilight) (quote book) (quote normal) (quote medium) (quote semibold) (quote bold) (quote ultrabold) (quote heavy) (quote ultraheavy))) font?)"))
 (font?
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract #f))
 (path
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract
   "(->* ((listof (or/c (move x y) (line x y) (curve x1 y1 x2 y2 x y) (close)))) (#:rule (or/c (quote nonzero) (quote evenodd))) path?)"))
 (fill-rect!
  rally/draw
  procedure
  (arguments "6")
  (required)
  (options)
  (contract
   "(-> gfx? (or/c color/c gradient-of-colours?) real? real? real? real? void?)"))
 (fill-rounded-rect!
  rally/draw
  procedure
  (arguments "7")
  (required)
  (options)
  (contract
   "(-> gfx? (or/c color/c gradient-of-colours?) real? real? real? real? real? void?)"))
 (fill-path!
  rally/draw
  procedure
  (arguments "5")
  (required)
  (options)
  (contract
   "(-> gfx? (or/c color/c gradient-of-colours?) path? real? real? void?)"))
 (stroke-rect!
  rally/draw
  procedure
  (arguments "7")
  (required)
  (options)
  (contract
   "(-> gfx? (or/c color/c gradient-of-colours?) (and/c real? (not/c negative?)) real? real? real? real? void?)"))
 (stroke-rounded-rect!
  rally/draw
  procedure
  (arguments "8")
  (required)
  (options)
  (contract
   "(-> gfx? (or/c color/c gradient-of-colours?) (and/c real? (not/c negative?)) real? real? real? real? real? void?)"))
 (stroke-line!
  rally/draw
  procedure
  (arguments "7")
  (required)
  (options cap dash)
  (contract
   "(->* (gfx? (or/c string? rgba?) (and/c real? (not/c negative?)) real? real? real? real?) (#:cap (or/c (quote butt) (quote round) (quote square)) #:dash (or/c #f (and/c (listof (>=/c 0)) (not/c (listof 0)))) #:dash-offset rational?) void?)"))
 (draw-label!
  rally/draw
  procedure
  (arguments "6")
  (required)
  (options)
  (contract "(-> gfx? string? real? real? font? (or/c string? rgba?) void?)"))
 (draw-text-layout!
  rally/draw
  procedure
  (arguments "4")
  (required)
  (options)
  (contract "(-> gfx? text-layout? real? real? void?)"))
 (text-size
  rally/draw
  procedure
  (arguments "(1 2)")
  (required)
  (options)
  (contract "(->* (string?) (font?) (values real? real?))"))
 (lay-out-text
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options width direction)
  (contract
   "(->* ((non-empty-listof styled-run?)) (#:direction (or/c (quote auto) (quote ltr) (quote rtl)) #:indent real? #:justify? boolean? #:width (or/c #f (>=/c 0))) text-layout?)"))
 (styled-run
  rally/draw
  procedure
  (arguments "3")
  (required)
  (options)
  (contract
   "(->* (text-without-line-breaks font? (or/c string? rgba?)) (#:baseline (or/c (quote normal) (quote raised) (quote lowered) rational?) #:strike? boolean? #:underline (or/c #f (quote line) (quote wavy)) #:underline-ink (or/c #f (or/c string? rgba?)) #:underline? boolean?) styled-run?)"))
 (text-layout-width
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> text-layout? (>=/c 0))"))
 (text-layout-height
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> text-layout? (>=/c 0))"))
 (draw-image!
  rally/draw
  procedure
  (arguments "4")
  (required)
  (options part size)
  (contract
   "(->* (gfx? picture? real? real?) (#:part (or/c #f (list/c real? real? (and/c real? (not/c negative?)) (and/c real? (not/c negative?)))) #:size (or/c #f (cons/c (and/c real? (not/c negative?)) (and/c real? (not/c negative?))))) void?)"))
 (call-with-clip
  rally/draw
  procedure
  (arguments "6")
  (required)
  (options)
  (contract "(-> gfx? real? real? real? real? (-> any) any)"))
 (call-with-translation
  rally/draw
  procedure
  (arguments "4")
  (required)
  (options)
  (contract "(-> gfx? real? real? (-> any) any)"))
 (picture?
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract #f))
 (render-picture
  rally/draw
  procedure
  (arguments "3")
  (required)
  (options scale)
  (contract
   "(->* (exact-positive-integer? exact-positive-integer? (-> gfx? any)) (#:scale (and/c real? positive?)) picture?)"))
 (read-picture
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract
   "(->* ((or/c bytes? path-string? input-port?)) (#:scale (or/c (and/c real? positive?) (quote file)) #:too-large (-> exact-positive-integer? exact-positive-integer? any/c)) any/c)"))
 (write-picture
  rally/draw
  procedure
  (arguments "(1 2)")
  (required)
  (options)
  (contract "(->* (picture?) ((or/c (quote png) (quote jpeg))) bytes?)"))
 (picture-size
  rally/draw
  procedure
  (arguments "1")
  (required)
  (options)
  (contract
   "(-> picture? (values (and/c rational? (>/c 0)) (and/c rational? (>/c 0))))"))
 (find
  rally/test
  procedure
  (arguments "1")
  (required)
  (options role name value states without)
  (contract
   "(->* ((or/c native-window? .../entry/test-kit.rkt:36:30)) (#:name (or/c #f string? regexp?) #:role (or/c #f role/c) #:states (listof state/c) #:value (or/c #f string? real? regexp?) #:without (listof state/c)) any)"))
 (find-all
  rally/test
  procedure
  (arguments "1")
  (required)
  (options role name value states without)
  (contract
   "(->* ((or/c native-window? .../entry/test-kit.rkt:36:30)) (#:name (or/c #f string? regexp?) #:role (or/c #f role/c) #:states (listof state/c) #:value (or/c #f string? real? regexp?) #:without (listof state/c)) any)"))
 (click!
  rally/test
  procedure
  (arguments "1")
  (required)
  (options button clicks mods)
  (contract
   "(->* (handle?) (#:button (or/c (quote left) (quote right) (quote middle)) #:clicks exact-positive-integer? #:mods (listof (or/c (quote shift) (quote control) (quote alt) (quote meta)))) void?)"))
 (press!
  rally/test
  procedure
  (arguments "2")
  (required)
  (options)
  (contract
   "(-> (or/c native-window? .../entry/test-kit.rkt:36:30) |key-spec/c (one of named-keys or a character, or modifiers and one)| void?)"))
 (type!
  rally/test
  procedure
  (arguments "2")
  (required)
  (options)
  (contract
   "(-> (or/c native-window? .../entry/test-kit.rkt:36:30) string? void?)"))
 (wait-until
  rally/test
  procedure
  (arguments "2")
  (required)
  (options what timeout)
  (contract
   "(->* (native-window? (-> any/c)) (#:on evt? #:timeout (>/c 0) #:what string?) any/c)"))
 (make-headless
  rally/test
  procedure
  (arguments "1")
  (required)
  (options width height theme)
  (contract
   "(->* (element?) (#:clock (or/c #f (-> real?)) #:height (and/c real? (not/c negative?)) #:scale (and/c real? positive?) #:theme (or/c #f (or/c theme? (-> theme?))) #:width (and/c real? (not/c negative?))) headless?)"))
 (headless-frame!
  rally/test
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> headless? (listof rect?))"))
 (window-picture
  rally/test
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> (or/c headless? drawn-by-test-backend?) picture?)"))
 (run-host-step!
  rally/test
  procedure
  (arguments "0")
  (required)
  (options)
  (contract "(->* () (#:timeout (or/c #f (>=/c 0))) any)"))
 (headless-close-box!
  rally/test
  procedure
  (arguments "1")
  (required)
  (options)
  (contract "(-> open-window? void?)"))
 (current-choice-answer
  rally/test
  procedure
  (arguments "(0 1)")
  (required)
  (options)
  (contract #f))
 (current-file-choice
  rally/test
  procedure
  (arguments "(0 1)")
  (required)
  (options)
  (contract #f)))
