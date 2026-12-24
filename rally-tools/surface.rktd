;; Rally's public surface (rally #29): the table tools/surface.rkt applies. See that file for the commands.
;;
;; facades   the modules a program requires: (name file what-for)
;; moves     files that give up their path to a facade of the same name: (from to)
;; modules   a rule for every module outside private/: (module facade ... status) or (module internal).
;;           A key that ends in / is a folder; the longest key wins. status: settled, a promise: the name, its
;;           arguments and what it does stay; or may-change, provisional, marked so in the manual. A part becomes
;;           settled at the end of the release that docs/DESIGN.md 13.2 gives it, and not because it is finished.
;; names     exceptions, first match wins: (module name-or-regexp facade ... status) or (... internal);
;;           the module "*" is every module.
;; renames   (module name new-name): the name the public modules give it.
;; gone      names a public module no longer has, and what to write instead: (facade name instead). A program that uses
;;           one gets that as its error, until the entry is taken out here.
;; shadows-racket-base   public names that racket/base also has, each allowed here on purpose.
((facades
  (rally "main.rkt" "an application: signals, actions, layout, controls and views, menus, data, windows, themes")
  (rally/editor "editor.rkt" "an application that edits text: the text view, its styles, decorations and keys, and the text model")
  (rally/text "text.rkt" "a program that works on texts and has no window: the text model, rich text, changes, and undo for any kind of data")
  (rally/draw "draw.rkt" "what a canvas paints: the drawing layer, colours, icons, geometry, paragraphs of text")
  (rally/element "element.rkt" "someone who makes a new kind of element: define-element, layout, events, semantics, styles")
  (rally/test "test.rkt" "tests: the headless host, handles by role and name, the accessibility tree")
  (rally/description "description.rkt" "an interface sent as data, and the views that show it")
  (rally/door "door.rkt" "a program that lets scripts and models read its windows and act in them")
  (rally/door-client "door-client.rkt" "a script outside the program: it finds a door, reads the windows and acts in them"))

 (moves
  ("main.rkt" "private/drawing-and-look.rkt")
  ("element.rkt" "private/element-author.rkt")
  ("test.rkt" "private/test-kit.rkt"))

 (modules
  ;; an application
  ("signal.rkt" rally settled)
  ("action.rkt" rally settled)
  ("subscribe.rkt" rally settled)
  ("layout.rkt" rally settled)
  ("controls/" rally settled)
  ("elements/" rally settled)
  ("menu-bar.rkt" rally settled)
  ("edit-menu.rkt" rally settled)
  ("dock-layout.rkt" rally settled)
  ("text-span.rkt" rally may-change)       ; several styles and links in one label (#345): new
  ("item-source.rkt" rally settled)
  ("items.rkt" rally settled)
  ("arriving.rkt" rally may-change)        ; rows that are still being fetched (#153): new
  ("grid-source.rkt" rally settled)
  ("host/window.rkt" rally settled)
  ("host/print.rkt" rally may-change)        ; the print dialog, and pages (#283): new
  ("pages.rkt" rally may-change)
  ("print-page.rkt" rally may-change)
  ("host/application.rkt" rally may-change)  ; files from the desktop, one running copy, recent files (#344): new
  ("host/global-keys.rkt" rally may-change)  ; shortcuts that reach the program from others (#361): new
  ("host/notifications.rkt" rally may-change) ; what the desktop shows of the program (#361): new
  ("host/tray.rkt" rally may-change)         ; the icon of a program with no window (#361): new
  ("host/app-progress.rkt" rally may-change) ; progress on the Dock and taskbar icon (#361): new
  ("host/document-set.rkt" rally may-change)    ; several documents in one window (#392): new
  ("host/documents.rkt" rally may-change)    ; New, Open, Save, copies of unsaved work (#347): new
  ("settings.rkt" rally may-change)          ; signals kept on disk (#347): new
  ("theme.rkt" rally rally/element settled)
  ("theme/default.rkt" rally rally/test settled)
  ("keys.rkt" rally settled)
  ("words.rkt" rally settled)
  ("system-look.rkt" rally may-change)     ; what the desktop says about looks (#39, #41): new
  ("drag.rkt" rally rally/element may-change)
  ("motion.rkt" rally rally/element may-change)
  ("reload.rkt" rally may-change)
  ("live.rkt" rally may-change)
  ("inspector.rkt" rally may-change)
  ("controls/record-form.rkt" rally may-change)
  ("controls/combo-box.rkt" rally may-change)
  ("elements/popup.rkt" rally may-change)
  ("elements/dialog.rkt" rally may-change)   ; a dialog inside the window (#215): new
  ;; an editor
  ("elements/text-view.rkt" rally/editor settled)
  ("text-view-state.rkt" rally/editor settled)
  ("text-decoration.rkt" rally/editor settled)
  ("text-style.rkt" rally/editor settled)
  ("text-lib.rkt" rally/text rally/editor settled)
  ("rally-text/rich-text.rkt" rally/text rally/editor may-change)   ; paragraphs and tables (#363, #413): new
  ("rally-text/edits.rkt" rally/text may-change)   ; edits of a string (#475): new
  ;; drawing
  ("gfx.rkt" rally/draw settled)
  ("color.rkt" rally/draw settled)
  ("font.rkt" rally/draw settled)
  ("path.rkt" rally/draw settled)
  ("picture.rkt" rally/draw settled)
  ("paint.rkt" rally/draw may-change)      ; gradients and shadows (#21, #260): new
  ("effect.rkt" rally/draw may-change)     ; filters (#358, #263): new
  ("material.rkt" rally/draw may-change)   ; glass (#262): new
  ("icon.rkt" rally/draw settled)
  ("geom.rkt" rally/draw rally/element settled)
  ("text-layout.rkt" rally/draw settled)
  ;; a new kind of element
  ("element.rkt" rally/element settled)
  ("controls/base.rkt" rally/element settled)
  ("behavior.rkt" rally/element settled)
  ("semantics.rkt" rally/element rally/test settled)
  ("input.rkt" rally/element rally/test settled)
  ("root.rkt" rally/element rally/test settled)
  ("style.rkt" rally/element settled)
  ("cursor.rkt" rally/element settled)
  ("invoker.rkt" rally/element rally/test settled)
  ("moving.rkt" rally/element may-change)
  ;; tests
  ("test.rkt" rally/test settled)
  ("host/headless.rkt" rally/test settled)
  ("accessibility.rkt" rally/test rally/element settled)
  ;; an interface as data
  ("describe.rkt" rally/description may-change)
  ("controls/description-view.rkt" rally/description may-change)
  ("controls/place-view.rkt" rally/description may-change)
  ;; the door for scripts and models (#366): new
  ("host/door.rkt" rally/door may-change)
  ("door-link.rkt" rally/door-client may-change)
  ;; Rally's own
  ("main.rkt" internal)                 ; replaced by the facade
  ("rally-text/" internal)              ; the text package: reached through rally/text and rally/editor, and a package of its own later
  ("host/native/" internal)
  ("host/native/watchdog.rkt" rally may-change)   ; a report of a stuck interface thread (#368): new
  ("host/cocoa/" internal)
  ("host/gtk/" internal)
  ("host/win32/" internal)
  ("theme/fluent-tokens.rkt" internal)
  ("elements/menu-strip.rkt" internal)
  ("accessibility-bridge.rkt" internal)
  ("property.rkt" internal)
  ("view.rkt" internal)
  ("tooltip.rkt" internal)
  ("elements/toolbar-panel.rkt" internal)   ; controls/toolbar.rkt's own
  ("fonts.rkt" internal)
  ("text-flow.rkt" internal)
  ("host/print-service.rkt" internal)   ; the print service (#283): host/print.rkt is what a program calls
  ("clipboard.rkt" rally may-change)       ; what is copied, in several forms (#43): new
  ("host/backdrop.rkt" internal)        ; the system's glass, which a material names (#262)
  ("host/service.rkt" internal)         ; host services as values (#38): for a service's own module
  ("platform-lib.rkt" internal)         ; rally-platform's services, for Rally's own modules
  ("skia/" internal)
  ("look.rkt" internal)                 ; but see names: what a canvas needs to draw a label as a control does
  ("field-model.rkt" internal))

 (names
  ;; a test keeps settings and copies in a folder of its own, and chooses how numbers are written
  ("platform-lib.rkt" "^(current-paths-backend|make-test-paths-backend|current-locale-backend|make-test-locale-backend)$" rally/test may-change)
  ;; numbers, dates and plurals as the person writes them (#348), of rally/platform/locale: new
  ("platform-lib.rkt" "^(current-format-locale|date-style[?]|first-day-of-week|format-date|format-number|locale-tag[?]|parse-number|plural)$" rally may-change)
  ;; never public: a struct's descriptor, the menu bar's built values
  ("*" "^struct:" internal)
  ;; an element's type is what inputs takes, so whoever gives a list's row as inputs names one (#336)
  ("controls/base.rkt" "^(draw-look!|draw-ring!|draw-scroll-thumb!|look-over|ring-look|fill-ground)$" internal)   ; draw-part! is what an author needs
  ("elements/menu-strip.rkt" "-type$" internal)
  ("elements/menu-strip.rkt" "-style-names$" rally may-change)
  ("elements/toolbar-panel.rkt" "-type$" internal)
  ("elements/text-view.rkt" "-type$" rally/editor rally/element may-change)
  ("elements/text-view.rkt" "^text-view-(position-rect|range-rects|position-at)$" rally/editor may-change)   ; where a position is on screen (#351): new
  ("elements/text-view.rkt" "^text-view-completion" rally/editor may-change)                                  ; a list at the caret (#352): new
  ("elements/text-view.rkt" "^text-view-set-selection!$" rally/editor may-change)                             ; several selections at once (#355): new
  ("text-decoration.rkt" "^styled-text-source$" rally/editor may-change)                                       ; styled text (#380): new
  ("text-decoration.rkt" "^(paragraph-source|line-look-indent-(start|end))$" rally/editor may-change)          ; rich text (#363): new
  ("text-lib.rkt" "decoration" rally/text rally/editor settled)                                                ; what a view shows of a text: a program with no window computes them for a view elsewhere (#475)
  ("text-lib.rkt" "^rope-for-each-chunk$" internal)                                                            ; a text's own bytes, not a copy (#447)
  ("rally-text/rich-text.rkt" "^(fit-styled-text|text->table|styled-text-table[?])$" internal)                 ; how the view fits what is pasted
  ("text-lib.rkt" "^((state-)?styled-text.*|(html|rtf)->styled-text)$" rally/text rally/editor may-change)
  ("text-view-state.rkt" "^styled-text->clip$" rally/editor may-change)
  ("elements/text-view.rkt" "^text-view-styles$" rally/editor may-change)                                     ; bold and italic by command (#343): new
  ("text-view-state.rkt" "^(view-context-style(s|d[?])|text-view-state-switched)$" rally/editor may-change)
  ("elements/text-view.rkt" "^text-view-refusal$" rally/editor may-change)                                   ; rich text (#363): new
  ("text-view-state.rkt" "^view-context-typed$" rally/editor may-change)                                       ; which properties typed text goes on with (#363): new
  ("text-view-state.rkt" "^(text-view-state|view-context)$" internal)   ; no public constructor: they gain fields
  ("text-view-state.rkt" "^(view-(singles|composing|settle)|text-view-state-corners|document-slice|command-refusal)$" internal)
  ("text-view-state.rkt" "^(at-each-caret|view-ranges|view-paste|text-view-state-others)$" rally/editor may-change)
  ("text-view-state.rkt" "^(completions?|completions?-.*|completions?[?]|word-completions)$" rally/editor may-change)
  ("elements/" "-type$" rally rally/element may-change)
  ("controls/" "-type$" rally rally/element may-change)
  ("layout.rkt" "^(grid|stack|wrap-row)-type$" rally rally/element may-change)
  ("layout.rkt" "^wrap-row" rally may-change)
  ("layout.rkt" "^(natural-size|layouts-run|overflowing-elements)$" internal)
  ("theme.rkt" "^(same-theme[?]|theme-material)$" internal)
  ("font.rkt" "^(weight|slant)/c$" internal)
  ("color.rkt" "^color-string[?]$" internal)
  ("gfx.rkt" "^(write-pdf|current-picture-limit)$" rally/draw may-change)
  ("inspector.rkt" "^(inspect-on-key!|make-window-inspector|window-inspector.*)$" internal)
  ("menu-bar.rkt" "[*]" internal)
  ("menu-bar.rkt" "^menu-bar-with-application$" internal)
  ("host/window.rkt" "^(set-application-actions!|front-window|all-windows)$" internal)
  ("host/application.rkt" "^headless-" rally/test may-change)
  ("host/global-keys.rkt" "^headless-" rally/test may-change)
  ("host/global-keys.rkt" "global-keys" internal)                 ; the service itself
  ("host/notifications.rkt" "^headless-" rally/test may-change)
  ("host/notifications.rkt" "^(make-|memory-)?notifications[?]?$" internal)
  ("host/tray.rkt" "^headless-" rally/test may-change)
  ("host/tray.rkt" "^(make-tray-service|memory-tray|tray-service[?]|tray-icon-picture)$" internal)
  ("host/app-progress.rkt" "^headless-" rally/test may-change)
  ("host/app-progress.rkt" "^(make-|memory-)?app-progress[?]?$" internal)
  ("host/service.rkt" "^host-offers[?]$" rally may-change)        ; whether the desktop has a tray, global shortcuts (#361): new
  ("menu-bar.rkt" "^menu-label-text$" rally/element may-change)   ; an action's title as it is read (#362)
  ;; windows: what only a test uses
  ("host/native/watchdog.rkt" "watchdog(\\?|-.*!)$|^make-" internal)
  ("host/print.rkt" "^current-print-answer$" rally/test may-change)
  ;; plain text is host/window.rkt's set-clipboard-text! and request-clipboard-text; a clipboard made of procedures is a host's
  ("clipboard.rkt" "^(clip-part[?]|set-system-clipboard!|clipboard|clipboard-(read|write|forms))$" internal)
  ("clipboard.rkt" "^((current|memory)-clipboard|clipboard[?])$" rally rally/test may-change)
  ;; gestures, a pen, and a wheel's phases: promised with touch (docs/DESIGN.md 13.2)
  ("input.rkt" "gesture|^swipe-direction/c$|^wheel-(phase/c|event-phase)$|^pointer-event-(device|id|pressure)$|^(device|pressure)/c$" rally/element rally/test may-change)
  ("root.rkt" "^root-gesture!$" rally/element rally/test may-change)
  ("drag.rkt" "^(arriving-drag-data|drag-data-clip)$" internal)   ; a host makes the one and hands out the other
  ("host/window.rkt" "^headless-" rally/test settled)
  ("host/window.rkt" "^current-(choice-answer|file-choice)$" rally/test settled)
  ("host/window.rkt" "^(current-host-loop|run-host-step!|window-run-frame!|wait-for-answer)$" rally/test settled)
  ("host/window.rkt" "^(set-event-wrapper!|current-event-wrapper|current-host|root-window-title)$" internal)
  ;; a root: an application focuses and asks for the root; the rest is for element authors and tests
  ("root.rkt" "^(root-focused|element-root-of|root[?])$" rally rally/element rally/test settled)
  ("moving.rkt" "^(motion-value!|motion-takes-time[?])$" internal)
  ("root.rkt" "^(element-may-move[?]|root-accessibility-dirty[?]|set-root-accessibility-dirty[?]!|all-roots|set-context-menu-maker!|root-set-drag-out!|root-set-backdrops!|element-shown-bounds)$" internal)
  ("root.rkt" "^(root-current-theme|root-renew-theme!|set-root-theme-maker!|set-root-made-hook!|root-watch!|root-damage!|(struct:)?(window-watcher|frame-work).*)$" internal)   ; reload.rkt's and inspector.rkt's
  ;; an element: what an application uses of one
  ("element.rkt" "^(while-attached!|element[?]|property|set-property!|inputs|element-children|set-children!|append-child!|insert-child!|remove-child!|invalidate!)$" rally rally/element settled)
  ("element.rkt" "^(element-types|element-type-source|check-bound-values[?])$" internal)
  ;; layout: placing children is an author's
  ("layout.rkt" "^(in-flow-children|intrinsic-size|layout-child!|min-content-width|place-child!|relayout!)$" rally/element settled)
  ;; the shared painters and the parts of a text input are an author's
  ("controls/" "^draw-" rally/element settled)
  ("elements/" "^draw-" rally/element settled)
  ("elements/text-field.rkt" "^text-input-(hit|on-selection[?])$" internal)   ; for private/text-drag.rkt's lines
  ("elements/text-field.rkt" "^text-input-" rally/element settled)
  ;; a canvas that draws text as the controls do (demo/apps/minesweeper.rkt): until the painters have one home
  ("look.rkt" "^(draw-label!|text-size|fit-text|ink)$" rally/draw may-change)
  ("system-look.rkt" "^(unit-rgb->hex|usual-text-size)$" internal)
  ;; what a view reads from an item source is its author's; an application makes the source
  ("item-source.rkt" "^(rows-|source-)" rally/element settled)
  ;; signals: what a host and a test use
  ("signal.rkt" "^(run-posted-signals!|set-signal-wake!|signals-posted-evt|keep-reading)$" internal)
  ("signal.rkt" "^signal-observer-count$" rally/test settled)
  ;; a menu's entries are actions, separators and submenus; what a menu makes of them is its own
  ("controls/menu.rkt" "^menu-(item|entries$|highlight|activate|open-submenu|close-submenu|show-mnemonics|button$)" internal)
  ;; the button over a crowded strip, for tests; what a data grid's bar asks of its grid
  ("elements/dock.rkt" "^dock-more-buttons$" internal)
  ("elements/grid-view.rkt" "^grid-view-(text-at|edit-text-at|row-label|takes-text[?])$" internal)
  ;; the menu bar: what a host reads of it, and the command it makes of an action
  ("menu-bar.rkt" "^(assign-mnemonics|bar-items-commands|bar-items-flat|action->command|shortcut-key$|shortcut-mods$|menu-bar-command-for|menu-command|menu-label-|menu-bar-commands|menu-bar-ready)" internal)
  ;; an application gives an action, a key, a transition or a drag; who makes a control reads them
  ("action.rkt" "^(action-check-now|action-enabled-now[?]|action-offered[?]|action-ready[?]|edits/c|perform)$" rally/element settled)
  ("menu-bar.rkt" "^shortcut-matches[?]$" rally/element settled)
  ("keys.rkt" "^(os/c|current-unshifted-key|pressed-chords)$" internal)
  ("keys.rkt" "^(key/c|named-keys|sign[?]|key-chord|pressed-chord|key-lookup|keymap-lookup|key-mods-on)$" rally/element settled)
  ("words.rkt" "^word$" internal)
  ("theme.rkt" "^(theme-control-rules|theme-style-names|has-theme-source[?]|theme-value)$" rally/element settled)
  ("paint.rkt" "^(resolve-roles|shadow-reach)$" internal)            ; a theme's and the root's
  ("theme.rkt" "^theme-effects$" rally rally/element may-change)     ; the names a theme has for shadows and filters
  ("theme/default.rkt" "^effect-names$" rally rally/test may-change)
  ("material.rkt" "^(material-(shown|glass)|map-material|backdrop.*|struct:backdrop)$" internal)
  ("effect.rkt" "^(filters-(opacity|reach|matrix)|picture-filters|matrix-(point|inverse|box)|filter-(alike[?]|at-rest))$" internal)
  ("motion.rkt" "^easing-span$" internal)
  ("motion.rkt" "^(interpolate|prop:interpolate|mixable[?]|ease|transition-for|transition-value/c|transition-(duration|easing|of)|cubic-bezier-[xy][12])$" rally/element may-change)
  ("drag.rkt" "^(drag-(actions|dragged|on-end|preview|within-window[?])|drop-target-(over|on-drop|on-leave))$" rally/element may-change)
  ("elements/text-field.rkt" "^line-break-symbols$" rally/element settled)
  ("elements/list-view.rkt" "^list-view-role$" rally/element settled)
  ("host/window.rkt" "^window-menu-strip$" rally/test settled)
  ;; newest
  ("items.rkt" "^items-(filter|sort|map|index-after|arriving)$" rally may-change)
  ("text-lib.rkt" "^(undo-queue|person-queue|history-queues)" rally/text rally/editor may-change)
  ("text-lib.rkt" "^(undo-plan|undo-at-transaction|history-(steps|undo-plan|undo-at|node-relies-on)|relies-on-annotation|state-undo-plan|state-past|history-pa(st|th)$|history-moment|change-places|change-depends[?]|changes-depend[?])" rally/text rally/editor may-change)
  ("text-lib.rkt" "^(list-change|list-splice|list-changes-between|keyed-|value-change|parts-change)" rally/text rally/editor may-change)
  ("text-lib.rkt" "^(search-|text-search)" rally/text rally/editor may-change))

 (renames)

 (gone
  (rally/draw make-path "path, given all its steps: (path '((move 0 0) (line 10 0) (close)))")
  (rally/draw path-move-to! "path, with the step (move x y)")
  (rally/draw path-line-to! "path, with the step (line x y)")
  (rally/draw path-curve-to! "path, with the step (curve x1 y1 x2 y2 x y)")
  (rally/draw path-close! "path, with the step (close)")
  (rally/draw path-scale! "path-scale, which returns another path")
  (rally/draw gfx-path? "drawing-path?")
  (rally/draw make-image "render-picture, which draws and returns a picture")
  (rally/draw image-gfx "render-picture, which draws and returns a picture")
  (rally/draw ->gfx "render-picture for a surface to draw on; the package rally-racket-draw will draw on racket/draw's (#353)")
  (rally/draw gfx-bitmap-target "the drawing calls of rally/draw: a surface no longer shows what is behind it")
  (rally/draw clear-rect! "render-picture, whose picture is clear to begin with")
  (rally/draw use-drawing-backend! "nothing: Skia draws everything")
  (rally/draw text-shaper "lay-out-text without a shaper: the drawing backend shapes")
  (rally/element copy-to-clipboard! "set-clipboard-text!, of rally")
  (rally/element call-with-clipboard-text "request-clipboard-text, of rally")
  (rally/test headless-bitmap "headless-picture, a picture")
  (rally/editor inline-image-bitmap "inline-image-picture"))

 (shadows-racket-base))
