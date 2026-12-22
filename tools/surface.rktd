;; Rally's public surface (rally #29): the table tools/surface.rkt applies. See that file for the commands.
;;
;; facades   the modules a program requires: (name file what-for)
;; moves     files that give up their path to a facade of the same name: (from to)
;; modules   a rule for every module outside private/: (module facade ... status) or (module internal).
;;           A key that ends in / is a folder; the longest key wins. status: settled, or may-change (in the
;;           stable release, marked "may still change").
;; names     exceptions, first match wins: (module name-or-regexp facade ... status) or (... internal);
;;           the module "*" is every module.
;; renames   (module name new-name): the name the public modules give it.
;; shadows-racket-base   public names that racket/base also has, each allowed here on purpose.
((facades
  (rally "main.rkt" "an application: signals, actions, layout, controls and views, menus, data, windows, themes")
  (rally/editor "editor.rkt" "an application that edits text: the text view, its styles, decorations and keys, and the text model")
  (rally/draw "draw.rkt" "what a canvas paints: the drawing layer, colours, icons, geometry, paragraphs of text")
  (rally/element "element.rkt" "someone who makes a new kind of element: define-element, layout, events, semantics, styles")
  (rally/test "test.rkt" "tests: the headless host, handles by role and name, the accessibility tree")
  (rally/description "description.rkt" "an interface sent as data, and the views that show it"))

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
  ("item-source.rkt" rally settled)
  ("items.rkt" rally settled)
  ("arriving.rkt" rally may-change)        ; rows that are still being fetched (#153): new
  ("grid-source.rkt" rally settled)
  ("host/window.rkt" rally settled)
  ("theme.rkt" rally rally/element settled)
  ("theme/default.rkt" rally rally/test settled)
  ("keys.rkt" rally settled)
  ("words.rkt" rally settled)
  ("system-look.rkt" rally may-change)     ; what the desktop says about looks (#39, #41): new
  ("drag.rkt" rally rally/element may-change)
  ("motion.rkt" rally rally/element may-change)
  ("reload.rkt" rally may-change)
  ("live.rkt" rally may-change)
  ("controls/record-form.rkt" rally may-change)
  ("controls/combo-box.rkt" rally may-change)
  ("elements/popup.rkt" rally may-change)
  ;; an editor
  ("elements/text-view.rkt" rally/editor settled)
  ("text-view-state.rkt" rally/editor settled)
  ("text-decoration.rkt" rally/editor settled)
  ("text-style.rkt" rally/editor settled)
  ("text-lib.rkt" rally/editor settled)
  ;; drawing
  ("gfx.rkt" rally/draw settled)
  ("color.rkt" rally/draw settled)
  ("paint.rkt" rally/draw may-change)      ; gradients and shadows (#21, #260): new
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
  ("view-data.rkt" rally/description may-change)
  ("controls/data-view.rkt" rally/description may-change)
  ("controls/place-view.rkt" rally/description may-change)
  ;; Rally's own
  ("main.rkt" internal)                 ; replaced by the facade
  ("rally-text/" internal)              ; the text package: reached through rally/editor, and a package of its own later
  ("host/native/" internal)
  ("host/cocoa/" internal)
  ("host/gtk/" internal)
  ("host/win32/" internal)
  ("theme/fluent-tokens.rkt" internal)
  ("elements/menu-strip.rkt" internal)
  ("accessibility-bridge.rkt" internal)
  ("property.rkt" internal)
  ("view.rkt" internal)
  ("tooltip.rkt" internal)
  ("fonts.rkt" internal)
  ("text-flow.rkt" internal)
  ("pango-text.rkt" internal)
  ("look.rkt" internal)                 ; but see names: what a canvas needs to draw a label as a control does
  ("field-model.rkt" internal))

 (names
  ;; never public: a struct's descriptor, an element type's descriptor, the menu bar's built values
  ("*" "^struct:" internal)
  ("elements/" "-type$" internal)
  ("controls/" "-type$" internal)
  ("layout.rkt" "^(grid|stack)-type$" internal)
  ("menu-bar.rkt" "[*]" internal)
  ;; windows: what only a test uses
  ("host/window.rkt" "^headless-" rally/test settled)
  ("host/window.rkt" "^current-(choice-answer|file-choice)$" rally/test settled)
  ("host/window.rkt" "^(run-host-step!|window-run-frame!|wait-for-answer)$" rally/test settled)
  ("host/window.rkt" "^(set-event-wrapper!|current-host)$" internal)
  ;; a root: an application focuses and asks for the root; the rest is for element authors and tests
  ("root.rkt" "^(root-focus!|root-focused|root-element|element-root-of|root[?])$" rally rally/element rally/test settled)
  ("root.rkt" "^(root-accessibility-dirty[?]|set-root-accessibility-dirty[?]!|all-roots|set-context-menu-maker!|root-set-drag-out!)$" internal)
  ;; an element: what an application uses of one
  ("element.rkt" "^(while-attached!|element[?]|property|set-property!|inputs|element-children|set-children!|append-child!|insert-child!|remove-child!|invalidate!)$" rally rally/element settled)
  ("element.rkt" "^(element-types|element-type-source|check-bound-values[?])$" internal)
  ;; layout: placing children is an author's
  ("layout.rkt" "^(in-flow-children|intrinsic-size|layout-child!|min-content-width|place-child!|relayout!)$" rally/element settled)
  ;; the shared painters and the parts of a text input are an author's
  ("controls/" "^draw-" rally/element settled)
  ("elements/" "^draw-" rally/element settled)
  ("elements/text-field.rkt" "^text-input-" rally/element settled)
  ;; a canvas that draws text as the controls do (demo/apps/minesweeper.rkt): until the painters have one home
  ("look.rkt" "^(draw-label!|text-size|fit-text|ink)$" rally/draw may-change)
  ("system-look.rkt" "^(unit-rgb->hex|usual-text-size)$" internal)
  ;; what a view reads from an item source is its author's; an application makes the source
  ("item-source.rkt" "^(rows-|source-)" rally/element settled)
  ;; signals: what a host and a test use
  ("controls/base.rkt" "^looks-made$" internal)
  ("signal.rkt" "^(run-posted-signals!|set-signal-wake!|signals-posted-evt)$" internal)
  ("signal.rkt" "^signal-observer-count$" rally/test settled)
  ;; the menu bar: what a host reads of it
  ("menu-bar.rkt" "^(assign-mnemonics|bar-items-commands|bar-items-flat|action->command|menu-label-|menu-bar-commands|menu-bar-ready|menu-command-ready[?]|menu-command-check)" internal)
  ;; newest
  ("items.rkt" "^items-(filter|sort|map|index-after|arriving)$" rally may-change)
  ("text-lib.rkt" "^(undo-queue|person-queue|history-queues)" rally/editor may-change)
  ("text-lib.rkt" "^(search-|text-search)" rally/editor may-change))

 (renames
  ("text-lib.rkt" empty-text empty-rope)
  ("text-lib.rkt" string->text string->rope)
  ("text-lib.rkt" text->bytes rope->bytes)
  ("text-lib.rkt" text->string rope->string)
  ("text-lib.rkt" text-append rope-append)
  ("text-lib.rkt" text-byte-length rope-byte-length)
  ("text-lib.rkt" text-char-ref rope-char-ref)
  ("text-lib.rkt" text-chunk-max rope-chunk-max)
  ("text-lib.rkt" text-chunk-min rope-chunk-min)
  ("text-lib.rkt" text-chunks rope-chunks)
  ("text-lib.rkt" text-delete rope-delete)
  ("text-lib.rkt" text-depth rope-depth)
  ("text-lib.rkt" text-insert rope-insert)
  ("text-lib.rkt" text-invariant-errors rope-invariant-errors)
  ("text-lib.rkt" text-leaf-count rope-leaf-count)
  ("text-lib.rkt" text-length rope-length)
  ("text-lib.rkt" text-line->offset rope-line->offset)
  ("text-lib.rkt" text-line-count rope-line-count)
  ("text-lib.rkt" text-line-end rope-line-end)
  ("text-lib.rkt" text-line-string rope-line-string)
  ("text-lib.rkt" text-lines-in rope-lines-in)
  ("text-lib.rkt" text-offset->byte rope-offset->byte)
  ("text-lib.rkt" text-offset->line rope-offset->line)
  ("text-lib.rkt" text-ref-string rope-ref-string)
  ("text-lib.rkt" text-replace rope-replace)
  ("text-lib.rkt" text-shared-ends rope-shared-ends)
  ("text-lib.rkt" text? rope?)
  ("text-lib.rkt" bytes->text bytes->rope))

 (shadows-racket-base))
