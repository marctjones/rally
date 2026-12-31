#lang scribble/manual
@(require scribble/example "constructor-entry.rkt" "stable-names.rkt" "include-subsection.rkt" "version.rkt"
          (for-label racket/base racket/contract/base (only-in racket/flonum flvector flvector? for*/flvector) (only-in racket/list first) racket/draw racket/treelist racket/generic racket/set racket/place json
                     (only-in ffi/unsafe ctype? cpointer? cast _fun _int _fpointer)
                     ;; the public modules, in this order: a name that several give is linked by the last, which
                     ;; is the one its entry declares first
                     rally rally/grid rally/dock rally/documents rally/print rally/forms (except-in rally/records invalid invalid? invalid-message parse-with) rally/transfer rally/system rally/owners
                     rally/dev rally/prompt rally/editor rally/text rally/draw rally/objects rally/diagram rally/pictures rally/element rally/test rally/description rally/door rally/door-tools rally/door-client rally/door-mcp
                     ;; what is not public, name by name, so that a public name is linked by its public module
                     (only-in rally/private/tree/property property-spec property-spec? property-spec-name property-spec-default property-spec-inherits? property-spec-affects property-spec-contract property-spec-comparable? property-spec-required? property-spec-default-source property-spec-described event-form event-form? event-form-value event-form-of make-property-spec property-accepts? property-same? property-spec-affects-layout?)
                     (only-in rally/private/drawing/fonts ensure-inter! inter-files)
                     (only-in rally/private/drawing/look label-layout label-layouts-made text-width box-pad-x text-pad-y)
                     (only-in rally/private/mechanisms/line-editing make-field-state field-text field-caret field-anchor field-range field-selected-text field-insert field-drop field-delete field-move field-place field-select-all field-undo field-redo field-edits field-command field-key field-composed)
                     (only-in rally/private/mechanisms/text-flow make-text-flow text-flow? text-flow-text make-flow-cache flow-cache? flow-row-at flow-top-row flow-row-after flow-row-before flow-row? flow-row-start flow-row-end flow-row-left flow-row-width flow-row-height flow-row-space-before flow-row-space-after flow-row-line-height flow-row-baseline flow-row-first? flow-row-last? flow-row-rtl? flow-row-look row-look row-look? row-look-style row-look-gutter flow-row-shown flow-shown flow-shown? flow-shown-content flow-shown-from flow-shown-to flow-shown-bounds flow-caret-x flow-hit flow-spans flow-move flow-step flow-hidden-range flow-style-font flow-style-ink flow-color)
                     (only-in rally/private/paint-kit/text-flow draw-flow-cells! draw-flow-box! draw-flow-row! draw-flow-text!)
                     (only-in rally/private/runtime/view keyed-children!)
                     (only-in rally/private/elements/menu-strip menu-bar-frame menu-bar-frame-set-bar! menu-bar-frame-strip menu-bar-frame-content menu-bar-frame? menu-strip? menu-strip-open-index menu-strip-active-index menu-strip-open-menu menu-strip-title-rect menu-bar-frame-type menu-strip-type)
                     (only-in rally/private/drawing/drawing-backend frame frame?)
                     (only-in rally/private/host/native/backend backend-service host-key-unshifted host-seen host-seen? host-seen-window host-seen-seen? host-call host-call? host-call-thunk backend backend? backend-services backend-name backend-start! backend-event-evt backend-pump! backend-open-window backend-window-pixels! backend-window-present! backend-window-size backend-window-scale backend-window-set-title! backend-window-close! backend-window-request-frame! backend-window-set-input-rect! backend-window-set-input-enabled! backend-window-set-menu-bar! backend-window-attach-accessibility! backend-appearance backend-choose-file! backend-ask-choice! backend-screens backend-window-set-fullscreen! backend-window-set-cursor! backend-window-placement backend-window-to-front! backend-window-begin-drag! backend-window-answer-drag! backend-popups backend-window-set-edited! backend-window-set-file! backend-window-set-dark! backend-window-resize! popup-surfaces popup-surfaces? popup-surfaces-room popup-surfaces-open! popup-surfaces-place! popup-surfaces-position popup-surfaces-pixels! popup-surfaces-present! popup-surfaces-close! make-window-options window-options window-options? window-options-title window-options-width window-options-height window-options-x window-options-y window-options-screen window-options-maximized? window-options-min-width window-options-min-height window-options-resizable? window-options-owner window-options-modal? window-options-icon window-options-place? host-event? host-pointer host-pointer? host-pointer-window host-pointer-type host-pointer-x host-pointer-y host-pointer-button host-pointer-clicks host-pointer-mods host-wheel host-wheel? host-wheel-window host-wheel-x host-wheel-y host-wheel-dx host-wheel-dy host-wheel-mods host-key host-key? host-key-window host-key-type host-key-key host-key-mods host-text host-text? host-text-window host-text-type host-text-text host-text-start host-text-length host-resize host-resize? host-resize-window host-resize-w host-resize-h host-resize-scale host-frame host-frame? host-frame-window host-close host-close? host-close-window host-focus host-focus? host-focus-window host-focus-in? host-appearance host-appearance? host-appearance-look host-menu host-menu? host-menu-window host-menu-id host-accessibility-action host-accessibility-action? host-accessibility-action-window host-accessibility-action-id host-accessibility-action-action host-accessibility-action-arg host-file-chosen host-file-chosen? host-file-chosen-window host-file-chosen-token host-file-chosen-paths host-choice-made host-choice-made? host-choice-made-window host-choice-made-token host-choice-made-index host-drag-over host-drag-over? host-drag-over-window host-drag-over-x host-drag-over-y host-drag-over-data host-drag-over-actions host-drag-over-mods host-drag-leave host-drag-leave? host-drag-leave-window host-drop host-drop? host-drop-window host-drop-x host-drop-y host-drop-data host-drop-actions host-drop-mods host-drag-ended host-drag-ended? host-drag-ended-window host-drag-ended-action host-popup-moved host-popup-moved? host-popup-moved-window host-popups-dismissed host-popups-dismissed? host-popups-dismissed-window backend-capabilities backend-window-set-secure-input! host-capabilities host-capabilities? host-capabilities-os host-capabilities-key-os host-capabilities-native-menu-bar? make-host-capabilities make-backend)
                     (only-in rally/private/host/native/placement fit-window placement-screen-index centred-in)
                     (only-in rally/private/host/native/driver native-clipboard native-host-callback native-host-services open-native-window native-window? native-window-root native-window-handle open-windows can-close/c native-window-request-close! native-window-resize! native-window-close! native-window-title native-window-set-title! native-window-render! native-window-placement native-window-to-front! native-window-frame-times native-window-backend native-window-frame native-window-frames native-window-damage native-window-request-frame! native-window-hear! native-host-run! native-host-own-loop! native-host-call native-host-step! native-host-wait native-host-queue! native-host-after! native-window-choose-file! native-window-ask-choice! native-set-clipboard-text! native-screens native-system-look native-request-clipboard-text)
                     (only-in rally/private/host/native/test-backend make-test-backend new-test-backend test-backend? test-backend-control)
                     (only-in rally/private/runtime/accessibility-bridge attach-accessibility! accessibility-session-start! accessibility-session-owes? accessibility-session-tell! detach-accessibility! accessibility-session? accessibility-update accessibility-update? accessibility-update-nodes accessibility-update-removed accessibility-update-focus accessibility-update-root accessibility-update-announcements accessibility-update-live window-node accessibility-session-node accessibility-action! accessibility-node-says)
                     (only-in rally/private/host/native/accesskit accesskit-available? make-accesskit-adapter accesskit-set-window-focused! accesskit-close! update->json role->accesskit action-argument)
                     (only-in rally/private/host/native/callback callback-type callback-type? callback-type-ctype callback-type-default foreign-callback guarded)
                     (only-in rally/private/tree/signal run-posted-signals! signals-posted-evt set-signal-wake! keep-reading)
                     (only-in rally/private/tree/element-author element-types element-type-source check-bound-values?)
                     (only-in rally/private/drawing/system-look usual-text-size unit-rgb->hex)
                     (only-in rally/private/mechanisms/menu-bar menu-bar-with-application menu-command menu-command-shortcut menu-command-single-key menu-bar-command-for shortcut-key shortcut-mods menu-label-mnemonic-index bar-items-commands bar-items-flat menu-bar-commands action->command menu-command-ready? menu-bar-ready menu-command-check menu-bar* menu-bar*? menu-bar*-menus bar-menu* bar-menu*? bar-menu*-label bar-menu*-items menu-command* menu-command*? menu-command*-label menu-command*-action menu-command*-shortcuts menu-command*-enabled? menu-command*-checked? menu-command*-checkable? menu-command*-icon submenu* submenu*? submenu*-label submenu*-items submenu*-enabled? menu-label-mnemonic assign-mnemonics)
                     (only-in rally/private/windows/window all-windows front-window set-application-actions! current-host current-event-wrapper set-event-wrapper! root-window-title)
                     (only-in rally/private/mechanisms/layout overflowing-elements natural-size layouts-run size-under)
                     (only-in rally/private/tree/drag arriving-drag-data drag-data-clip)
                     (only-in rally/private/tree/clipboard set-system-clipboard!)
                     (only-in rally/private/drawing/paint resolve-roles shadow-reach pen cap/c join/c dash/c blend-modes gradient-mix sweep-gradient? sweep-gradient-center sweep-gradient-rotation)
                     (only-in rally/private/runtime/root element-may-move? element-shown-bounds element-sight element-watch-sight! root-set-backdrops! root-set-drag-out! root-accessibility-dirty? set-root-accessibility-dirty?! all-roots root-set-menus! root-menus root-current-theme set-root-theme-maker! root-renew-theme! root-watch! window-watcher window-watcher? window-watcher-on-event window-watcher-on-frame window-watcher-on-pointer window-watcher-paint window-watcher-on-close frame-work frame-work? frame-work-ms frame-work-layouts frame-work-paints frame-work-damage root-damage! set-root-made-hook!)))

@(define ev (make-base-eval))
@(ev '(require racket/contract/base rally/private/tree/keys rally/private/tree/key-profile rally/private/base/words rally/private/mechanisms/edit-menu rally/private/drawing/text-layout rally/private/drawing/font rally/private/drawing/path rally/private/drawing/path-shapes racket/flonum rally/private/drawing/picture (only-in racket/list first) rally/private/tree/signal rally/private/tree/action rally/private/tree/invoker rally/private/drawing/color rally/private/drawing/look rally/private/drawing/fonts rally/private/drawing/icon rally/private/mechanisms/line-editing rally/private/tree/property rally/private/tree/text-span rally/private/elements/slider rally/private/elements/dialog rally/private/elements/progress rally/private/elements/reveal rally/private/drawing/motion rally/private/runtime/moving rally/private/paint-kit/base
               rally/element rally/private/tree/subscribe rally/private/controls/task-view rally/private/tree/semantics
               rally/private/mechanisms/accessibility rally/private/mechanisms/style rally/private/drawing/system-look rally/private/drawing/theme rally/private/base/geom rally/private/drawing/gfx rally/private/drawing/paint rally/private/mechanisms/layout
               rally/private/elements/list-view rally/private/mechanisms/item-source rally/private/mechanisms/items rally/private/mechanisms/arriving rally/private/elements/signal-view rally/private/controls/toolbar rally/private/elements/text rally/private/elements/button
               rally/private/controls/simple rally/private/controls/record-form rally/private/controls/number-field rally/private/controls/combo-box rally/private/controls/text-area rally/private/runtime/behavior rally/private/host/headless rally/private/theme/default rally/private/runtime/root
               rally/private/mechanisms/grid-source rally/private/elements/grid-view rally/private/controls/data-grid rally/private/controls/record-table rally/private/elements/text-field
               rally/private/elements/text-view rally/private/tree/text-decoration rally/private/drawing/text-style rally/private/mechanisms/text-view-state rally/private/mechanisms/text-flow rally/private/base/text-lib rally-text/rich-text
               rally/private/mechanisms/menu-bar rally/private/elements/menu-strip
                     rally/private/mechanisms/dock-layout rally/private/elements/dock
                     (only-in rally/private/entry/with-menus make-headless make-root)))   ; those that have menus
@; Its own evaluator: rally/private/description/describe's item and the names of the other examples stay apart.
@(define data-ev (make-base-eval))
@(data-ev '(require racket/place racket/match racket/list rally/private/tree/signal rally/private/tree/action rally/private/tree/invoker rally/element rally/private/elements/signal-view
                    rally/private/host/headless rally/private/theme/default
                    rally/private/description/describe rally/private/description/description-view rally/private/description/place-view
                    (only-in rally/private/entry/with-menus make-headless make-root)))
@; Its own evaluator too, and environment: the host is chosen from RALLY_HOST the first time it is used.
@(define win-ev (make-base-eval))
@(win-ev '(begin (current-environment-variables (environment-variables-copy (current-environment-variables)))
                 (void (putenv "RALLY_HOST" "headless"))))
@(win-ev '(require rally/private/windows/window rally/private/mechanisms/layout rally/private/elements/text-field rally/private/theme/default rally/private/runtime/root))

@; What a program and code that it did not write require.
@(define owner-ev (make-base-eval))
@(owner-ev '(require rally rally/grid rally/dock rally/documents rally/print rally/forms (except-in rally/records invalid invalid? invalid-message parse-with) rally/transfer rally/system rally/owners rally/editor rally/element (only-in rally/test make-headless headless-root headless-key! memory-clipboard)))

@; rally/test's names are plain words: find, click!.
@(define test-ev (make-base-eval))
@(test-ev '(require rally/test rally/private/tree/signal rally/private/mechanisms/layout rally/private/elements/text rally/private/controls/simple rally/private/elements/text-field rally/private/theme/default
                    rally/private/host/headless (only-in rally/private/entry/with-menus make-headless make-root)))
@; The driver and the test backend, which need no window system.
@(define drag-ev (make-base-eval))
@(drag-ev '(require rally/test rally/private/tree/drag rally/private/tree/signal rally/private/mechanisms/layout rally/private/elements/text rally/private/elements/button rally/private/host/headless (only-in rally/private/entry/with-menus make-headless make-root)))
@(define objects-ev (make-base-eval))
@(objects-ev '(require rally/objects rally rally/test (only-in rally/draw fill-rect! rect rect-x rect-y)))
@(define diagram-ev (make-base-eval))
@(diagram-ev '(require rally/diagram rally rally/test (only-in rally/draw rect-x rect-y)))
@(define live-ev (make-base-eval))
@(live-ev '(require racket/file rally/private/runtime/reload rally/private/tree/signal rally/private/runtime/root rally/element rally/private/elements/text rally/private/host/headless rally/private/theme/default (only-in rally/private/entry/with-menus make-headless make-root)))
@; A logger of its own: the example of a callback that raises logs an error, which would otherwise print while the package installs.
@(define host-ev (parameterize ([current-logger (make-logger)]) (make-base-eval)))
@(host-ev '(require rally/private/base/geom rally/private/mechanisms/layout rally/private/elements/button rally/private/elements/text rally/private/theme/default rally/private/runtime/root rally/private/tree/signal
                    rally/private/mechanisms/accessibility rally/private/runtime/accessibility-bridge rally/private/host/native/backend rally/private/host/native/placement rally/private/host/native/driver
                    rally/private/host/native/test-backend rally/private/host/native/accesskit rally/private/host/native/callback ffi/unsafe))

@title[#:version rally-version]{Rally: a GUI framework for Racket}
@author{Marc Jones}

Rally draws a retained tree of elements, in windows of its own on macOS, Linux and Windows. An application builds its interface once, from functions; the
interface changes because the @tech{signals} it reads change. Rally requires nothing of Rackmac.

A program requires one or more public modules, and never a file of Rally's by path. @racketmodname[rally] is for every application. What
not every one needs has a module of its own: @racketmodname[rally/grid] for grids of cells and tables, @racketmodname[rally/dock] for panes that can be moved,
@racketmodname[rally/documents] for files that are opened and saved, @racketmodname[rally/print] for paper, @racketmodname[rally/forms] for a form over a record,
@racketmodname[rally/work] for a program whose data have undo, @racketmodname[rally/app] to join the parts of a whole application, @racketmodname[rally/scripts] to do again what was done, @racketmodname[rally/transfer] for the clipboard in several forms and for drag and drop, @racketmodname[rally/system] for notifications, the tray and keys that work
everywhere, and @racketmodname[rally/owners] for a program that runs other people's code in its windows. Beside these there are
@racketmodname[rally/editor] for one that edits text, @racketmodname[rally/text] for one that works on texts without a window, @racketmodname[rally/draw] for what a canvas paints,
@racketmodname[rally/objects] for one whose names on the screen stay linked to what they stand for,
@racketmodname[rally/diagram] for things and what joins them, laid out as a graph, @racketmodname[rally/pictures] for one that shows pictures made by strangers,
@racketmodname[rally/dev] while a program is being written, @racketmodname[rally/element] to make a new kind of element, @racketmodname[rally/test] for tests,
@racketmodname[rally/description] for an interface sent as data, @racketmodname[rally/describe] for a place that only makes one, and @racketmodname[rally/door] with
@racketmodname[rally/door-client] for a script or a model that reads the windows and acts in them; @racketmodname[rally/door-mcp]
gives a model tools for that. The reference has a section
for each, and a name's entry is in the section of the module that provides it. The names that nearly every program uses are
stable: @secref["stable-names"] lists them, and says what is promised. Every other name may still change.

New here? Start with @secref["tutorial"], which makes a small application step by step. @secref["language"] is a shorter way to write the same programs. The other sections are the reference.

@include-section["tutorial.scrbl"]
@include-section["language.scrbl"]
@include-section["coming-from.scrbl"]
@include-section["stable.scrbl"]
@include-section["bundle.scrbl"]

@section[#:tag "module-rally"]{Applications: @racketidfont{rally}}
@defmodule[rally]

An application: signals, actions, layout, controls and views, menus, data, windows and themes.

@subsection{Signals}
@declare-exporting[rally]
@stable[signal signal? writable-signal? signal-ref signal-peek signal-set! signal-update! signal-post! computed signal-map signal-observe!
        with-transaction]

A @deftech{signal} is a value that tells whatever depends on it when it changes. State is a
writable signal; a value derived from others is a @racket[computed] signal, which can be read but
not set. Elements read signals; actions write them. Data flows one way.

@defproc[(signal [v any/c] [#:name name (or/c #f symbol? string?) #f]
                 [#:equal? same? (-> any/c any/c any/c) equal?]) writable-signal?]{
A writable signal holding @racket[v]. Setting it to a value that is @racket[same?] as the one it
holds is no change; @racket[#:equal? eq?] suits a large value.}

@defproc[(signal? [v any/c]) boolean?]{Whether @racket[v] is a signal, writable or computed.}
@defproc[(writable-signal? [v any/c]) boolean?]{Whether @racket[v] is a signal that
@racket[signal-set!] accepts.}
@defproc[(signal-ref [s signal?]) any/c]{The value of @racket[s] now. Inside @racket[computed],
reading a signal makes the computed signal depend on it.}
@defproc[(signal-peek [s signal?]) any/c]{The value of @racket[s] now, without depending on it.}
@defproc[(signal-set! [s writable-signal?] [v any/c]) any/c]{Stores @racket[v] and tells the
observers of @racket[s], unless @racket[v] is the same as the value it replaces.}
@defproc[(signal-update! [s writable-signal?] [f (-> any/c any/c)]) any/c]{Stores
@racket[(f (signal-peek s))].}
@defproc[(signal-post! [s writable-signal?] [v any/c]) void?]{Sets @racket[s] from another thread:
the change is queued, and the interface's thread makes what is queued as one transaction. Of several values posted to one
signal before that, the last counts, so a thread may post as fast as it likes. The other procedures here belong to the interface's thread: once a window is open, setting a signal on another thread is an error that says so.}
@defproc[(computed [thunk (-> any/c)] [#:name name (or/c #f symbol? string?) #f]
                   [#:equal? same? (-> any/c any/c any/c) equal?]) signal?]{A read-only signal whose
value is @racket[(thunk)]. It depends on exactly the signals the last call read. It is lazy: a change
marks it, and the thunk runs once, when something next needs the value.}
@defproc[(signal-map [f procedure?] [s signal?] ...+ [#:equal? same? (-> any/c any/c any/c) equal?]) signal?]{
A read-only signal of @racket[f] applied to the values of the @racket[s]s.}
@defproc[(signal-observe! [s signal?] [f (-> any/c any/c)]) (-> void?)]{Calls @racket[f] with each
new value of @racket[s]; the result stops observing. @racket[f] is called through the
@tech{invoker}, so an observer that raises does not stop the others.

An observation lasts until it is stopped. The program need keep neither @racket[s] nor the result: while a
@racket[computed] signal is observed, the signals it read keep it, and so does each signal in between. A computed signal
that nobody observes is kept only by the program, and is collected once the program lets go of it. An observation that
is to end with a view goes in @racket[while-attached!].}
@defproc[(signal-observe-weakly! [s signal?] [f (-> any/c any/c)]) (-> void?)]{Observes @racket[s] without keeping it, for
a view that may be dropped without a word, as Rally's own elements do. The observation lasts while the program keeps the
result or @racket[s].}

@examples[#:eval ev
(define document (signal "Untitled"))
(void (signal-observe! (signal-map string-upcase document) displayln))
(collect-garbage)
(signal-set! document "letter")]

@defform[(with-transaction body ...+)]{Runs the @racket[body]s so that observers see the signals
they change only once, after the last one, in a consistent state.}
@defproc[(call-with-transaction [thunk (-> any/c)]) any/c]{The procedure form of
@racket[with-transaction].}

A host, or a program that runs without one, uses two more:

@defidform[signal-drop]{What an observer returns to be removed.}

@examples[#:eval ev
(define count (signal 0))
(define label (signal-map (lambda (n) (format "Pressed ~a times" n)) count))
(signal-update! count add1)
(signal-ref label)
(thread-wait (thread (lambda () (signal-post! count 5))))
(signal-ref label)
(run-posted-signals!)
(signal-ref label)
(writable-signal? label)]

@subsubsection[#:style 'unnumbered]{Signals, from @racketmodname[rally/test]}
@declare-exporting[rally/test]

@defproc[(signal-observer-count [s signal?]) exact-nonnegative-integer?]{How many observers and
computed signals follow @racket[s] now, for tests.}

@subsection{Actions}
@declare-exporting[rally]

An @deftech{action} is one command, wherever it shows. A button, a toolbar, a menu bar, a context
menu and a key binding all take the same value, so its title, its keys and whether it can run now are
said once.

@defproc[(action [id symbol?] [title string?] [#:run run (-> any) #f]
                 [#:keys keys (listof shortcut/c) '()]
                 [#:enabled? enabled? (or/c boolean? off-because? signal?) #t]
                 [#:checked? checked? (or/c 'none boolean? signal?) 'none]
                 [#:icon icon (or/c #f icon-name?) #f]
                 [#:edit edit (or/c #f edit/c) #f]) action?]{
A command. @racket[id] names it to tests and to views written as data. An @litchar{&} in
@racket[title] marks its mnemonic. Menus show the first of @racket[keys]. An action is also a
procedure of no arguments: applying it calls @racket[run] through the @tech{invoker}, or does nothing
while it is not enabled, and gives the reason when there is one.

@racket[enabled?] is @racket[#t], @racket[#f], or in place of that an @racket[off-because], which says why the command is off
(@secref["why-off"]). As a signal it holds one of these, and whatever shows the action follows it.

A command that is on or off (Show Toolbar) says so with @racket[checked?], a boolean or a signal of one: a
menu shows it as a check item, marked while it is on, and a toolbar as a toggle. It is a check item whether or
not it is on now, which assistive technology is told. Running the action is what changes the state; nothing
that shows it turns it on by itself. @racket['none] is a plain command. @racket[icon] is shown by a toolbar,
with the title as the button's name, and before the title in a menu.

A standard editing command says which one it is with @racket[edit]. Chosen from a menu, or by its shortcut in the
menu bar, it goes first to the element with the focus: Copy copies from the text field the person is in, and
@racket[run] is for when no element there takes it, and may be left out: the command is then not enabled there. Any other
action needs a @racket[run]. @racket[edit-menu] makes the usual ones. In a context menu the element is the one the menu opened at.
A menu shows such a command as enabled while that element has something for it to do, so Copy is grey until something is
selected. @racket[enabled?] says so only when no element takes the command.

Two actions are @racket[equal?] when their fields are, with @racket[run] and an @racket[enabled?]
signal compared by identity.}
@defproc[(action-with [a action?] [#:id id symbol? (action-id a)] [#:title title string? (action-title a)]
                      [#:run run (-> any) (code:line)]
                      [#:keys keys (listof shortcut/c) (action-keys a)]
                      [#:enabled? enabled? (or/c boolean? off-because? signal?) (action-enabled? a)]
                      [#:checked? checked? (or/c 'none boolean? signal?) (action-checked? a)]
                      [#:icon icon (or/c #f icon-name?) (action-icon a)]
                      [#:edit edit (or/c #f edit/c) (action-edit a)]) action?]{
The command @racket[a] with something changed, such as another title in one menu, or an icon for a toolbar. What is not given
is as in @racket[a], @racket[run] too. An action made without a @racket[#:run] that is given one here is enabled, unless
@racket[enabled?] says otherwise.}
@defproc[(action? [v any/c]) boolean?]{}
@defproc[(action-id [a action?]) symbol?]{}
@defproc[(action-title [a action?]) string?]{}
@defproc[(action-keys [a action?]) (listof list?)]{Each shortcut as a list of modifiers, then the key. A menu shows
the first, and each runs the action. A sequence of keys is as it was written.}
@defproc[(action-keys-now [a action?]) (listof list?)]{The same under the key profile in use (@secref["key-profiles"]): this is what a menu shows and
hears, and what a program shows that lists its commands. Inside a computed signal it follows the profile.}
@defproc[(action-enabled? [a action?]) (or/c boolean? off-because? signal?)]{As it was given.}
@defproc[(action-checked? [a action?]) (or/c 'none boolean? signal?)]{As it was given.}
@defproc[(action-icon [a action?]) (or/c #f icon-name?)]{}
@defproc[(action-edit [a action?]) (or/c #f edit/c)]{}
@defthing[edit/c flat-contract? #:value (or/c 'copy 'cut 'paste 'select-all 'undo 'redo)]{The standard editing commands.}
@defthing[shortcut/c flat-contract?]{A key (a character or a symbol such as @racket['f5]), or a list
of @racket['shift], @racket['control], @racket['alt] and @racket['meta] that ends in one.
@racket['meta] is Command on macOS and Control elsewhere.

Or keys that are pressed one after the other: @racket['(sequence (control #\x) (control #\s))]. The first key must be one that types nothing.
Everywhere a program gives keys it may give a sequence: for an action, in an element's @racket[#:keys], in a text view's keymap. After the first key
the window waits, says at its foot which keys it has, and tells a screen reader. Escape ends that, as does a press of the pointer. A key that no sequence goes on
with is not typed, and the window says for a moment that it does nothing. Where one key is a shortcut of its own and begins a sequence too, the sequence goes
first. The menu bar of macOS hears no sequences: there Rally hears them, and the menu shows one behind the title of a command that has no other shortcut.}

@examples[#:eval ev
(define dirty? (signal #f))
(define save (action 'save "Save" #:keys '((meta #\s)) #:enabled? dirty?
                     #:run (lambda () (displayln "saved") (signal-set! dirty? #f))))
(code:line (save) (code:comment "nothing to save"))
(signal-set! dirty? #t)
(define h (make-headless (row (button #:action save)
                              (column #:context-menu (list save) #:width 40 #:height 40))))
(headless-click! h 10 10)
(action-enabled-now? save)]

@subsubsection[#:tag "why-off"]{Why a command is off}
@declare-exporting[rally]

A command that is grey leaves a person to guess. One that is off for a reason can say it, and offer the step that would allow it. Whatever takes @racket[#:enabled?] takes the reason in place of @racket[#f]: an
@racket[action], a @racket[command], a @racket[submenu], the rows of a @racket[list-source], and every element.

@racketblock[
(define reopen (action 'reopen "Reopen the Invoice" #:run (lambda () (signal-set! sent? #f))))
(define send
  (action 'send "Send" #:run send!
          #:enabled? (computed (lambda ()
                                 (if (signal-ref sent?)
                                     (off-because "This invoice is already sent" #:offer reopen)
                                     #t)))))
]

Every place that shows the command then says it:

@itemlist[
@item{@bold{The pointer} rests on it: the reason is its tooltip, after the tooltip of its own if it has one. A press shows the reason at once, and with an offer a small panel with a button for that step.}
@item{@bold{The keyboard}: a control that says why by itself is a stop for Tab, though it is off, and shows the reason like a tooltip. Return or Space asks, and with an offer the panel's button has the focus. Escape goes back. Any other key goes to
what the control is in.}
@item{@bold{Menus} that Rally draws: the arrows stop at the command, the reason stands beside its row, and Return, a click or the arrow that opens submenus shows the offer. Taking it closes the menu. The menu bar of macOS shows the reason as the
item's tooltip, without the offer, since it has no place for a button. The menu of a tray icon shows neither.}
@item{@bold{Its shortcut}: the reason shows at the caret, or at what has the focus, which stays where it is. The next key takes it away.}
@item{@bold{A screen reader} hears the reason as the control's description, and has the offer among its actions.}
@item{@bold{The command palette} of @racketmodname[rally-kit/main #:indirect] lists it after the others, with the reason, and choosing it shows the offer.}
@item{@bold{A program at the door} reads the reason in the tree. When it tries to press the control, the error says the reason, and the offer is an action of the node.}
@item{@bold{A script} at the prompt of @racketidfont{rally-kit/scripting} gets the reason as its error.}]

A command that is off with @racket[#f] is shown as before: grey, no stop, and silent. An element's reason holds for all that is in it: a form in a column that is off says that column's reason at each field to a pointer and a screen reader, and has no stops.
In a list, a row that is off says why to the pointer and to a screen reader; the keys pass over it, as a row that they stop at is a row that is chosen.

An @racket[off-because] is a value, and so it is true to @racket[if], @racket[and] and @racket[not]. Code that computes with whether a command is on asks @racket[action-enabled-now?] or tests for @racket[#t], and doesn't write @racket[(if (signal-ref may-send) ....)].

Say what is so, in the person's words, in one sentence: @italic{This invoice is already sent}, and not @italic{Sending is not possible}. Offer a step only when it would allow the command, and let the button say what it does.

@defproc[(off-because [why string?] [#:offer offer (or/c #f action?) #f]) off-because?]{Off, for the reason @racket[why], which has at least one letter. @racket[offer] is the step that would allow the command. It is offered while it is enabled itself. Two that say the
same and offer the same are @racket[equal?].}
@deftogether[(@defproc[(off-because? [v any/c]) boolean?]
              @defproc[(off-because-why [o off-because?]) string?]
              @defproc[(off-because-offer [o off-because?]) (or/c #f action?)])]{What it was given.}
@defproc[(action-off-because [a action?] [edits edits/c (hasheq)]) (or/c #f off-because?)]{Why @racket[a] is off now, or @racket[#f] when it is on or gives no reason. Inside a computed signal it follows the action's signal.
@racket[edits] is as for @racket[action-ready?].}
@deftogether[(@defproc[(current-author) (or/c 'person author?)]
              @defproc[(call-as-author [a (or/c 'person author?)] [thunk (-> any)]) any])]{Who asked for what runs now. It is @racket['person], or an @racket[author] while a script, a client of a @tech{door} or an extension is served, and that holds for all that comes of it at once, so also for a
program's @racket[#:on-change]. What a timer or another thread does later, or a button that the person presses in a dialog, is the person's again. A program that has another way in calls its commands within @racket[call-as-author]; an @tech{owner}'s code can't.}
@defstruct*[author ([kind (or/c 'script 'client 'extension)] [name string?])]{Who asked, where it was not the person. The name of a client is its own word and proves nothing: show it, and let it decide nothing.}

@examples[#:eval ev
(define sent? (signal #t))
(define reopen (action 'reopen "Reopen" #:run (lambda () (signal-set! sent? #f))))
(define send
  (action 'send "Send" #:run (lambda () (displayln "sent"))
          #:enabled? (signal-map (lambda (s) (if s (off-because "This invoice is already sent" #:offer reopen) #t)) sent?)))
(off-because-why (send))
((off-because-offer (action-off-because send)))
(send)]

@subsubsection[#:style 'unnumbered]{Actions, from @racketmodname[rally/element]}
@declare-exporting[rally/element]

What a control asks of an action it was given, and how it runs one.

@defproc[(action-enabled-now? [a action?]) boolean?]{}
@defproc[(action-check-now [a action?]) (or/c #f 'off 'on)]{Its check as a menu shows one: @racket[#f] for a
plain command. Inside a computed signal it follows the action's signal.}
@defproc[(action-offered? [a action?]) boolean?]{Whether its shortcut in a menu bar, or its button, may run it now: while
it is enabled, and always for an editing command.}
@defproc[(action-ready? [a action?] [edits edits/c]) boolean?]{Whether a menu shows it as enabled, where the elements take
@racket[edits].}
@defthing[edits/c flat-contract? #:value (hash/c edit/c boolean? #:immutable #t)]{The editing commands that an element
takes, each with whether there is anything for it to do now.}
@defproc[(menu-label-text [label string?]) string?]{An action's title, or another label of a menu, as it is shown: @litchar{&} marks
removed, @litchar{&&} a literal @litchar{&}.}

@defproc[(perform [f procedure?] [arg any/c] ... [#:default default any/c (void)]
                  [#:kind kind invocation-kind/c 'callback] [#:name name (or/c #f symbol?) #f] [#:element element any/c #f]
                  [#:owner owner (or/c #f owner?) (if element (element-owner element) (current-owner))]) any]{Calls
@racket[f], an action or any procedure, through the @tech{invoker} exactly once. The keywords tell the invoker what is called, as those
of @racket[invoke-callback]; an action is always its own maker's code.}

@subsection{Hearing events while a view is shown}
@declare-exporting[rally]

@defproc[(subscribe! [el element?] [evt evt?] [proc procedure?] [#:once? once? any/c #f]) element?]{Calls
@racket[proc] with each value that @racket[evt] gives while @racket[el] is in a @tech{root}, and returns
@racket[el]. @racket[evt] is anything @racket[sync] takes: a channel,
a place, a timer. It is waited for on a thread, and @racket[proc] runs on the interface thread, through
the @tech{invoker}, so it may set signals and change elements. When @racket[evt] gives several values at once,
@racket[proc] takes as many arguments.

Values keep their order. Each one taken is given to @racket[proc], also when @racket[el] is leaving; those that come
while @racket[el] is in no root stay where they come from. An event that stays ready once it is, such as the end of a
thread, would be heard again and again: use @racket[#:once?], which hears the first value and no other. An event whose
own wrapper raises is reported and heard no more. A wrapper (@racket[wrap-evt]) runs on the waiting thread and must not
wait itself, because the subscription waits for it when it ends.}

@examples[#:eval ev
(define messages (make-channel))
(define last-message (signal "none yet"))
(define status (subscribe! (text last-message) messages (lambda (m) (signal-set! last-message m))))
(define h (make-headless status #:theme light-theme))
(channel-put messages "3 files changed")]
@(ev '(sleep 0.05))
@examples[#:eval ev #:label #f
(void (headless-frame! h))
(property status 'text)]

A clock is an event made anew each time it is waited for:
@racketblock[
(subscribe! view
            (guard-evt (lambda () (alarm-evt (+ (current-inexact-milliseconds) 1000))))
            (lambda (_) (signal-set! now (current-seconds))))]

To show the result of slow work, use @racket[task-view].

@subsection[#:tag "motion"]{Transitions}
@declare-exporting[rally/element rally]

A look changes at once unless the style says that it takes time. The property @racket['transition] of a rule says so: its value
is a @deftech{transition}, or a list of them, of which the first that covers a property counts.
Numbers and colours go from the old value to the new one. A change on the way turns
back from what is on the screen. The first showing and a change of theme are at once, and so is everything
in a theme for reduced motion (@racket[rally-theme]). The window draws only while something moves, and only that.

@defproc[(transition [duration (or/c symbol? (>=/c 0))] [#:of of (or/c #t (listof symbol?)) #t]
                     [#:easing easing easing/c 'decelerate]) transition?]{The properties named in @racket[of], or all of them, take
@racket[duration]: milliseconds, or the name of a metric of the theme's. Rally's themes have @racket['motion-fast]
(150 ms), @racket['motion-normal] (250 ms), and @racket['motion-loop] for once round of what goes on.}
@deftogether[(@defproc[(transition? [v any/c]) boolean?]
              @defproc[(transition-duration [t transition?]) (or/c symbol? (>=/c 0))]
              @defproc[(transition-of [t transition?]) (or/c #t (listof symbol?))]
              @defproc[(transition-easing [t transition?]) easing/c])]{What it was made from.}

@examples[#:eval ev #:label "Buttons of the class soft whose colours fade:"
(define-element-style soft-style
  [#:class soft transition (transition 'motion-fast #:of '(background foreground) #:easing 'linear)]
  [#:class soft #:states (hover) background 'accent foreground 'on-accent])
(define now 0)
(define soft-window
  (make-headless (column (button "Soft" #:key 'soft #:style-class 'soft)) #:width 80 #:height 30
                 #:theme (theme-refine light-theme 'button soft-style) #:clock (lambda () now)))
(void (headless-move! soft-window 20 10))
(set! now 80)
(void (headless-frame! soft-window))
(window-picture soft-window)
(set! now 200)
(void (headless-frame! soft-window))
(window-picture soft-window)
(root-needs-frame? (headless-root soft-window))]

@defthing[easing/c flat-contract?]{How a change goes along in its time: @racket['decelerate], fast and then slow, which suits
what answers a person; @racket['linear]; a @racket[cubic-bezier] of your own; or a procedure from the fraction of the time that
is past to how far along the change is, such as a @racket[spring].}
@defstruct*[cubic-bezier ([x1 (real-in 0 1)] [y1 real?] [x2 (real-in 0 1)] [y2 real?]) #:transparent]{A curve by its two middle
points, as in CSS. One whose @racket[y1] or @racket[y2] is outside 0 to 1 may go past the end and come back.}
@defproc[(ease [easing easing/c] [t (real-in 0 1)]) real?]{How far along the change is at the fraction @racket[t] of its time.}
@deftogether[(@defproc[(mixable? [a any/c] [b any/c]) boolean?]
              @defproc[(interpolate [a any/c] [b any/c] [t real?]) any/c])]{Whether there is anything between two values, and what
is there: numbers; colours and gradients; and shadows, one or a list. @racket[#f] beside a colour or a shadow is none at
all, so either comes out of nothing. Two gradients mix when they run the same way. So do structs of one type that has
@racket[prop:interpolate]. A value that cannot be mixed is @racket[b] at once.}
@deftogether[(@defthing[transition-value/c flat-contract?]
              @defproc[(transition-for [value transition-value/c] [name symbol?]) (or/c #f transition?)])]{What a rule may give for
@racket['transition], and the one in it that covers a property.}

@examples[#:eval ev
(ease 'decelerate 1/4)
(interpolate 10 20 (ease 'linear 1/4))
(mixable? 'left 'right)]

@include-subsection["motion.scrbl"]

@subsection[#:tag "themes"]{Themes}
@declare-exporting[rally/element rally]

A @deftech{theme} is an immutable value with the colours, fonts and measures everything is drawn with. Colours have names
that say what they are for, their @italic{roles}. Rally's own themes, light, dark and of high contrast, all have these and more, and
@racket[semantic-roles] lists them:
@tabular[#:sep @hspace[2] #:style 'boxed
(list (list @elem{@racket['text], @racket['text-2], @racket['text-disabled]} "text, text that matters less, and that of what can't be used")
      (list @elem{@racket['window], @racket['surface]} "what a window and what lies on it are filled with")
      (list @elem{@racket['stroke], @racket['divider]} "lines around a thing, and between two")
      (list @elem{@racket['accent], @racket['on-accent], @racket['accent-text]} "the accent colour, text on it, and text in it")
      (list @elem{@racket['success], @racket['caution], @racket['error]} "what went well, what to look at, and what is wrong")
      (list @elem{@racket['selection], @racket['on-selection], @racket['match]} "what is selected, text on it, and what a search found"))]
An element whose @racket[#:foreground], @racket[#:background] or @racket[#:border] names a colour that its theme lacks raises an error
at the window's first frame, and the error lists the colours there are.
@defproc[(theme? [v any/c]) boolean?]{}
@defthing[theme/c contract? #:value (or/c theme? (-> theme?))]{What a window and a @tech{root} take: a theme, or a procedure
that gives one. When what the procedure gives has changed, call @racket[root-set-theme!] again.}
@defproc[(make-theme [#:colors colors (hash/c symbol? color/c)]
                     [#:font font font? (font #:size 13)]
                     [#:bold-font bold-font (or/c #f font?) #f]
                     [#:metrics metrics (hash/c symbol? real?) (hasheq)]
                     [#:type type (hash/c symbol? font?) (hasheq)]
                     [#:axes axes (hash/c symbol? any/c) (hasheq)]
                     [#:controls controls (hash/c symbol? (listof style-rule?)) (hasheq)]
                     [#:text-styles text-styles (hash/c symbol? text-style?) (hasheq)]
                     [#:effects effects (hash/c symbol? (or/c symbol? color/c gradient? shadow? (listof shadow?) (listof filter-value?) material?)) (hasheq)])
         theme?]{A theme from its
parts. @racket[controls] gives each element type's rules (@racket[element-style]) by the type's name.
@racket[effects] names what an element style may name where one colour is not enough: gradients, for a
@racket[background] or a @racket[border], shadows, filters (@secref["filters"]) and materials (@secref["materials"]). A role in them, or in place of one, is this theme's.
Metrics, axes and text styles go over the defaults below. Most applications
change one of @racketmodname[rally]'s with @racket[theme-refine].

Every role, metric, type role and effect that the rules name, and every role in the effects, must be one that the theme has. An
error names the one that is not, with those there are.}
@deftogether[(@defproc[(theme-refine [t theme?] [type-name symbol?] [rules (listof style-rule?)]) theme?]
              @defproc[(theme-set-control [t theme?] [type-name symbol?] [rules (listof style-rule?)]) theme?])]{@racket[t] with more rules for
one element type, which win over its own, or with others in place of its own. The names in them are checked as
@racket[make-theme] checks them.}
@deftogether[(@defproc[(theme-color [t theme?] [role symbol?]) color/c]
              @defproc[(theme-font [t theme?]) font?]
              @defproc[(theme-bold-font [t theme?]) font?]
              @defproc[(theme-type [t theme?] [role symbol?]) font?]
              @defproc[(theme-metric [t theme?] [name symbol?]) real?]
              @defproc[(theme-axis [t theme?] [name symbol?]) any/c]
              @defproc[(theme-text-style [t theme?] [name symbol?]) text-style?])]{What a theme says. A role that it lacks has
the colour of @racket['text], but for @racket['shadow], which is then clear: such a theme draws no shadow.}
@defproc[(theme-value [t theme?] [v any/c]) any/c]{What @racket[v] stands for in @racket[t]: the colour of a role, a measure or
an effect, by its name; and a gradient, a shadow or a list of them with its roles as colours. What is none of these is returned as
it is.}
@deftogether[(@defproc[(theme-colors [t theme?]) hash?]
              @defproc[(theme-metrics [t theme?]) hash?]
              @defproc[(theme-axes [t theme?]) hash?]
              @defproc[(theme-effects [t theme?]) hash?])]{All of a theme's colours, measures, axes and effects, by name.}
@defproc[(theme-style-names [t theme?]) (listof symbol?)]{The element styles that @racket[t] has rules for, by name: element
types, and what @racket[#:style] may be given.}
@defproc[(theme-control-rules [t theme?] [type-name symbol?]) (values list? list?)]{An element type's rules: the theme's own,
and those added with @racket[theme-refine], which are applied after them.}
@deftogether[(@defproc[(current-theme) theme?]
              @defproc[(call-with-theme [t (or/c #f theme?)] [draw (-> any)]) any])]{The theme that drawing uses now, and
calling @racket[draw] with another. A window's root does the second when it paints, so a painter reads the window's theme.
With no theme given it is the one from @racket[set-theme-source!], or else @racket[default-theme].}
@deftogether[(@defthing[default-theme theme?] @defthing[default-metrics hash?] @defthing[default-axes hash?]
              @defthing[default-text-styles hash?])]{What
@racket[make-theme] starts from. @racket[default-theme] has a colour for each of @racket[semantic-roles], as an element in no window is looked at in it. The axes are what a theme was made
for, such as @racket['scheme], @racket['density] and @racket['springy-scrolling?], whether what fingers scroll gives way past its
end. Among the metrics are @racket['control-height], a button's or a field's (compact is 24, or 28 on macOS);
@racket['radius-overlay], the corners of menus, lists in popups and dialogs; @racket['mark-size], how high a check box, a radio button, a switch and a slider's thumb are; @racket['icon-size], how large the icons of Rally's own controls are; and @racket['list-inset], how far a
list's or a menu's text is from its sides. @racket['thumb-reach], @racket['stepper-reach] and @racket['divider-reach] are how
far beside its mark a slider, a stepper and the divider of a split pane or a dock are still hit, which is more for fingers.
@racket['touch-size] is how large half of a stepper, a tree's chevron and a tab's close button are to press at the least: 40 under the density
@racket['touch], and otherwise 0, which leaves them as small as they look. A list's rows take
@racket['list-row-pad] above and below their text, and the list @racket['list-pad] above its first row and below its last.
The keyboard focus ring is @racket['focus-width] wide and starts
@racket['focus-gap] outside its box: 2 and 1, or 3 and 0 on macOS. The window's edge cuts it, so give a container as much @racket[#:padding] as
the two together when controls are at that edge. A dock strip is a control's height and @racket['dock-strip-pad]. A drawn menu bar has @racket['menu-bar-height], @racket['menu-title-height],
@racket['menu-title-padding] and @racket['menu-title-radius].}
@defproc[(set-theme-source! [source (or/c #f (-> theme?))]) void?]{Sets the theme of every window and drawing that is
given none. @racket[source] is asked each time the theme is read; @racket[#f] takes it away.}
@defproc[(has-theme-source?) boolean?]{Whether the program has set one.}

@subsection{Rally's own themes}
@declare-exporting[rally/test rally]
@stable[light-theme dark-theme high-contrast-theme system-theme rally-theme]

@defproc[(rally-theme [#:scheme scheme (or/c 'light 'dark 'high-contrast 'high-contrast-light) 'light]
                       [#:accent accent (or/c #f color/c) #f]
                       [#:family family theme-family? rally-family]
                       [#:density density (or/c 'compact 'normal 'touch) 'compact]
                       [#:os os (or/c 'macos 'windows 'linux) (theme-axis default-theme 'os)]
                       [#:desktop desktop (or/c 'gnome 'kde) _this-desktop]
                       [#:reduced-motion? reduced-motion? boolean? #f]
                       [#:reduced-transparency? reduced-transparency? boolean? #f]
                       [#:font-face font-face (or/c #f string?) #f]
                       [#:text-scale text-scale (>/c 0) 1]) theme?]{Rally's own theme. @racket[family] gives it other
colours and corners (@racket[theme-families]). @racket[text-scale] makes all text,
the controls that hold it, and the icons and marks beside it, so many times as large. @racket[desktop] is whose menu bar it has on Linux; without it, that of the
desktop the program runs on. With
@racket[reduced-motion?] nothing in it takes time, for a person who asked for less motion; with @racket[reduced-transparency?]
every material shows its fallback.}
@defproc[(system-theme [look system-look?] [#:family family theme-family? rally-family] [#:accent accent (or/c #f color/c) #f]
                       [#:density density (or/c 'compact 'normal 'touch) 'compact]) theme?]{That theme as
the desktop asks for it, which a window has when the program gives it none. High contrast has colours of its own and wins
over the accent and over the @racket[family]. The accent is @racket[accent], or else the family's own, which Rally's usual look and all of @racket[theme-families]
have, or else the one the person chose in the system. It is made darker, or lighter in a dark scheme, until text on it can be read. A program that
is to have the person's accent gives it: @racket[(system-theme look #:accent (system-look-accent look))]. A program that changes only a part of the theme starts from this one:
@racket[(open-window view #:follow-appearance (lambda (look) (theme-refine (system-theme look) 'button _rules)))].}
@defthing[theme-families (listof theme-family?)]{The themes that come with Rally, to choose from: @racket[rally-family], and Paper, Forest,
Harbor, Graphite, Berry and Classic, each light and dark. @racketmodname[rally-kit/main] has a @tt{theme-picker} that shows them.}
@defthing[rally-family theme-family?]{The usual look.}
@defproc[(find-theme-family [id any/c]) (or/c #f theme-family?)]{The one of @racket[theme-families] with this id, or @racket[#f]. What a
program keeps among its settings is the id: @racket['paper], for one.}
@defproc[(theme-family [id symbol?] [name string?]
                       [#:light light (and/c hash? immutable?)] [#:dark dark (and/c hash? immutable?)]
                       [#:metrics metrics (hash/c symbol? real?) (hasheq)]
                       [#:effects effects (hash/c symbol? any/c) (hasheq)]
                       [#:rules rules (hash/c symbol? (listof style-rule?)) (hasheq)]) theme-family?]{A theme of one's own, from a few colours for
light and a few for dark. Each is a table from a role to a colour with @racket['window], @racket['surface] and @racket['text] at the least. With
@racket['accent] it has that accent, and otherwise the one the person chose in the system. The other roles are worked out from these, and a text,
an outline or an accent that could not be read is moved until it can. Any other role of
@racket[semantic-roles] that is given is taken as it is. @racket[metrics] are mostly the corners: @racket['radius-sm], @racket['radius-md],
@racket['radius-lg] and @racket['radius-overlay]. @racket[effects] and @racket[rules], by element type, go over the theme's own.
@racketblock[
(define sand
  (theme-family 'sand "Sand"
                #:light (hasheq 'window "#EFE6D8" 'surface "#FBF7EF" 'text "#33291E" 'accent "#8A5A1C")
                #:dark (hasheq 'window "#221C15" 'surface "#2D261D" 'text "#EDE3D3" 'accent "#E0B070")))
(open-window view #:follow-appearance (lambda (look) (system-theme look #:family sand)))]}
@deftogether[(@defproc[(theme-family? [v any/c]) boolean?]
              @defproc[(theme-family-id [f theme-family?]) symbol?]
              @defproc[(theme-family-name [f theme-family?]) string?])]{Whether it is one, what it is known by, and what a person reads.}
@deftogether[(@defthing[light-theme theme?] @defthing[dark-theme theme?] @defthing[high-contrast-theme theme?])]{It, with the
default accent, compact, for this system.}
@defthing[default-control-themes (hash/c symbol? (listof style-rule?))]{Its rules for each element type, by the type's name, to give
@racket[make-theme] as @racket[#:controls].}
@defthing[semantic-roles (listof symbol?)]{The colours that each of these themes has. A selected row is on @racket['row-selection], with
its text in @racket['on-row-selection], in the list with the focus, and on @racket['selection] in any other. On macOS
the first is the accent; elsewhere the two are alike. @racket['accent-on-selection] is the text of what is switched on, as a toolbar's button, on @racket['selection]. @racket['focus-ring] is the focus ring's colour, and @racket['focus-ring-inner] that of
the line inside it, which only Windows shows. @racket['typing-ring] is that of a text and of a grid's active cell: the accent, and on macOS the focus ring's.
A theme from @racket[make-theme] that names none of them has its accent and no line.}
@defthing[effect-names (listof symbol?)]{The effects that each has: @racket['control-line], the outline of a button, which shows in high contrast and in the family Classic;
@racket['shadow-card], for what lies on the window; and @racket['shadow-flyout], for what is above it, which menus and lists in
popups throw. In high contrast there are no shadows. To turn a menu's off in another theme:
@racketblock[(theme-refine light-theme 'menu (element-style [shadow #f]))]}
@deftogether[(@defthing[type-sizes (hash/c symbol? real?)]
              @defthing[motion-durations (hash/c symbol? real?)])]{The sizes of its fonts by type role, in pixels, and how long
its movements take, in milliseconds.}

@examples[#:eval ev
(theme-metric light-theme 'control-height)
(theme-axis dark-theme 'scheme)
(theme-axis (system-theme (make-system-look #:scheme 'dark #:high-contrast? #t)) 'scheme)
(color->hex (theme-color (system-theme (make-system-look) #:accent "#FFC600") 'accent))]

@subsection{What the desktop asks for}
@declare-exporting[rally/system]

@defstruct*[system-look ([scheme (or/c 'light 'dark)] [high-contrast? boolean?] [accent (or/c #f string?)]
                         [font-face (or/c #f string?)] [text-scale (real-in 1/2 4)] [reduced-motion? boolean?]
                         [reduced-transparency? boolean?])
            #:transparent #:omit-constructor]{What a desktop says of how things look. @racket[accent] is the colour the person
chose, as @racket["#RRGGBB"], and @racket[font-face] the name of the interface font; each is @racket[#f] where the desktop
gives none that can be used. @racket[text-scale] is how much larger than usual text is to be. A program gets one from
@racket[system-appearance] or in @racket[#:follow-appearance] and mostly hands it to @racket[system-theme]. Its constructor is not public, so
@racket[struct-copy] can't change a part of it: make another with @racket[make-system-look], or give @racket[rally-theme] what it is to have.

What each desktop tells: macOS the scheme, the contrast, the accent, the motion and the transparency; GNOME and others with GTK all but the transparency; Windows
all of them. Under one of Windows' contrast themes the accent is the theme's colour for what is selected.}
@defproc[(make-system-look [#:scheme scheme (or/c 'light 'dark) 'light] [#:high-contrast? high-contrast? boolean? #f]
                           [#:accent accent (or/c #f string?) #f] [#:font-face font-face (or/c #f string?) #f]
                           [#:text-scale text-scale (real-in 1/2 4) 1] [#:reduced-motion? reduced-motion? boolean? #f]
                           [#:reduced-transparency? reduced-transparency? boolean? #f])
         system-look?]{One made by hand, for a test or a backend. Two that say the same are @racket[equal?].}

@subsection{Layout}
@declare-exporting[rally]
@stable[row column stack wrap-row grid fr]

@constructor-entry[(rally/private/mechanisms/layout row) ([child (or/c #f element? list?)] ...)
                   element?]{Lays its children out left to right (right to left when the direction is
@racket['rtl]). Children with a @racket[#:grow] share the space left over in proportion. Accepts
@seclink["common-properties"]{every common property}.

Among the children of any element, @racket[#f] is no child, and a list is the children in it, to any depth:}
@examples[#:eval ev
(define choices (row (text "Size") (for/list ([s '("S" "M" "L")]) (button s))))
(map button-text (cdr (element-children choices)))]
@constructor-entry[(rally/private/mechanisms/layout column) ([child (or/c #f element? list?)] ...)
                   element?]{Lays its children out top to bottom.}

@constructor-entry[(rally/private/mechanisms/layout wrap-row) ([child (or/c #f element? list?)] ...)
                   element?]{Lays its children out as a @racket[row] does, each as wide as it would like to be, and goes on in a
new line when the next one does not fit: tags, tiles, the buttons of a narrow pane. @racket[gap] is between the children of a line and
@racket[line-gap] between lines, and @racket[align] places a child in the height of its line. A child with a @racket[#:grow] takes a
share of what is left of its own line. One that is wider than the whole panel gets the panel's width.}
@defproc[(wrap-row? [v any/c]) boolean?]{}
@examples[#:eval ev
(define tags (wrap-row #:gap 6 #:line-gap 6 (for/list ([s '("letters" "drafts" "invoices" "travel" "taxes")]) (button s))))
(define pane (make-headless (column tags) #:width 220 #:height 200 #:theme light-theme))
(for/list ([tag (element-children tags)]) (rect-y (element-bounds tag)))]
@constructor-entry[(rally/private/mechanisms/layout grid) ([child (or/c #f element? list?)] ...)
                   element?]{Places each child in the cell named by its @racket[#:grid-row] and
@racket[#:grid-column]. A track is a size in pixels (@racket[px]), @racket[auto] (its content's
size), or a share of what is left (@racket[fr]).}
@defproc[(fr [weight (and/c real? positive?)]) fr?]{A share of a grid's leftover space.}
@defproc[(fr? [v any/c]) boolean?]{}
@defproc[(fr-weight [f fr?]) (and/c real? positive?)]{}
@defproc[(px [n (and/c real? (not/c negative?))]) real?]{A track of @racket[n] pixels.}
@defthing[auto symbol?]{A track sized by its content.}
@defproc[(row? [v any/c]) boolean?]{}
@defproc[(column? [v any/c]) boolean?]{}
@defproc[(grid? [v any/c]) boolean?]{}
@constructor-entry[(rally/private/mechanisms/layout stack) ([child (or/c #f element? list?)] ...)
                   element?]{A @racket[column] or a @racket[row], for a control that can be either.}
@defproc[(stack? [v any/c]) boolean?]{Whether @racket[v] is a row or a column.}

@subsection{Primitives}
@declare-exporting[rally]

Rally's elements are a small set of primitives; the controls in the next section are functions
that compose them.

@subsection{Text}
@declare-exporting[rally]
@stable[text]

@constructor-entry[(rally/private/elements/text text) #:content (text) ([content (or/c text-content/c signal?)])
                   element?]{A line or paragraph of text, in the
element style's font and colour. Accepts @seclink["common-properties"]{every common property}. Given more width than its text needs, it draws at the
start edge: the left, or the right where its @racket[#:direction] is @racket['rtl]. With @racket[#:align] it draws in the
middle, or at the other edge, as a column of amounts does.

A label is one line, cut with an ellipsis, unless @racket[#:wrap?] is true: then it goes over as many lines as its
width needs and keeps the line breaks it has. It goes no narrower than its longest word. Lines that do not fit in a
height it was given are not drawn. @racket[#:align] places each line on its own. A word with soft hyphens (U+00AD) in it may be divided at
one, and shows a hyphen there; elsewhere they are not seen. That holds for a text view and on paper too.

Give a text no @racket[#:name] unless it is to be read as something else: a name takes the place of the text for a screen reader, and in a
test's @racket[find].}
@examples[#:eval ev #:label "A paragraph that follows the window's width:"
(define note (text "A paragraph in a dialog goes onto as many lines as its width needs." #:wrap? #t))
(define narrow (make-headless (column note) #:width 160 #:height 120 #:theme light-theme))
(> (rect-h (element-bounds note)) 40)]
@deftogether[(@defproc[(text? [v any/c]) boolean?])]{Whether @racket[v] is such an
element. An editor's text is a @racket[rope?].}

A label may have several styles, and links. Its content is then a list of strings and spans, which wrap as one paragraph. It is
plain data, so a signal may hold it. A screen reader reads one text with its links in it. Tab stops at each link, and Return,
Space or a click runs it.
@defproc[(text-span [text string?] [style (or/c symbol? text-style?) plain-text-style]) text-span?]{A stretch of a label in
@racket[style], or in the style that the theme has under that name (@racket[theme-text-style]).}
@defproc[(text-link [text string?] [run (or/c action? (-> any))] [style (or/c symbol? text-style?) plain-text-style]) text-span?]{A
stretch that is pressed. One of an action that cannot run now is shown as plain text and takes no press. For a link that stands
alone, make a label of nothing else.}
@deftogether[(@defproc[(text-span? [v any/c]) boolean?]
              @defproc[(text-span-text [s text-span?]) string?]
              @defproc[(text-span-style [s text-span?]) (or/c symbol? text-style?)]
              @defproc[(text-span-action [s text-span?]) (or/c #f action? (-> any))])]{}
@defthing[text-content/c flat-contract?]{A string, a span, or a list of those.}
@defproc[(text-content-string [content text-content/c]) string?]{The words alone.}
@examples[#:eval ev
(define advice
  (list "Read " (text-span "all" (text-style #:weight 'bold)) " of " (text-link "the manual" void) " first."))
(text-content-string advice)
(define hint (text advice #:wrap? #t))
(define hint-window (make-headless (column hint) #:width 120 #:height 90 #:theme light-theme))
(map (lambda (link) (semantics-name (element-semantics link))) (element-children hint))]

@subsubsection[#:style 'unnumbered]{Text, from @racketmodname[rally/element]}
@declare-exporting[rally/element]

@defproc[(draw-text! [g gfx?] [w real?] [h real?] [s string?] [look (and/c hash? immutable?)]
                     [#:direction direction (or/c 'ltr 'rtl) 'ltr]
                     [#:align align (or/c 'start 'center 'end) 'start]) any]{A text's painter, in a box of that size. It
starts at the left, or at the right when the direction is @racket['rtl].}

@subsection{Images and drawing}
@declare-exporting[rally]
@stable[image icon canvas]

@constructor-entry[(rally/private/elements/image image) #:content (picture) ([picture (or/c icon-name? picture? signal?)])
                   element?]{An
icon by name, or a picture. Decorative to assistive technology unless it has a @racket[#:name]. With a @racket[#:size] of @racket[#f] it is as large as the theme's metric
@racket['icon-size], which is 16 and grows with the system's text size, as the icons of Rally's own controls do.}
@constructor-entry[(rally/private/elements/image canvas) #:content (draw) ([draw (or/c #f (-> gfx? real? real? hash? any))])
                   element?]{Runs @racket[(draw g w h look)] to paint its box. With @racket[on-pointer], it
takes the pointer events over it, in its own coordinates; with @racket[on-key], it can take the
focus and receives its keys: it answers @racket[#f] for a key it did not use, which then does what it does in the
window. Tab and Shift-Tab go on to the next and the previous control unless it answers @racket[#t] itself, so that the keyboard
can always leave a canvas that has no use for them. A @racket['context-menu] event is taken only when
@racket[on-pointer] answers @racket[#t]; otherwise a context menu of the canvas, or of what it is in, opens. A ring just inside the box shows that it has the focus; give @racket[#:focus-ring? #f]
when the drawing shows that itself. Without a @racket[#:width] and @racket[#:height] it is 16 by 16 or, with
@racket[#:aspect], as high as its element style's @racket[control-height] and that many times as wide, so that a theme sizes it.}
@constructor-entry[(rally/private/elements/image icon) #:content (picture) ([name (or/c icon-name? signal?)])
                   element?]{The same as @racket[image].}
@deftogether[(@defproc[(image? [v any/c]) boolean?] @defproc[(canvas? [v any/c]) boolean?])]{}

@subsubsection[#:style 'unnumbered]{Images and drawing, from @racketmodname[rally/element]}
@declare-exporting[rally/element]

@defproc[(draw-picture! [g gfx?] [w real?] [h real?] [picture (or/c #f icon-name? picture?)] [size real?]
                      [look (and/c hash? immutable?)] [#:direction direction (or/c 'ltr 'rtl) 'ltr]) any]{An image's painter: the
picture in the middle of a box, an icon in the look's foreground.}

@subsection{Buttons}
@declare-exporting[rally]
@stable[button]

@constructor-entry[(rally/private/elements/button button) ([content (or/c #f string? signal? element?)] ...)
                   element?]{Something a person presses with a click, Space or Return. Its content is any
elements; a string, or a signal of one, becomes text in the button's look. A toggle reports its
new state through @racket[on-change]; given a signal for @racket[checked?] it shows the signal,
so the caller stores the change. @racket[action] runs on every activation. Given an @tech{action},
the button takes its title when it has no other content, and is enabled when the action is. A standard editing command
(@racket[action]'s @racket[#:edit]) goes first to the element with the focus. A press on the button takes the focus there
unless @racket[focus-on-press?] is @racket[#f]. With @racket[tab-stop?] @racket[#f] the button never has the focus, for one whose
work the keys do elsewhere, such as the arrow of a @racket[combo-box]. A button that opens a menu says so to assistive technology with
@racket[has-popup?], and with @racket[expanded?] whether the menu is open.

In Rally's themes a button with the @racket[#:style-class] @racket['accent] is the one that the window is for, such as Save, and one with
@racket['subtle] has no box until the pointer is over it, and its text is in the accent's colour, which tells it from a label.}

@deftogether[(@defproc[(button? [v any/c]) boolean?])]{A @racket[checkbox] and an
@racket[icon-button] are buttons too.}
@defproc[(button-text [b element?]) (or/c #f string?)]{The words on a button, which name it to assistive technology when it has
no @racket[#:name].}

@subsection{Text fields}
@declare-exporting[rally]
@stable[text-field text-field-text text-field-value]

@constructor-entry[(rally/private/elements/text-field text-field) #:content (value) ([value any/c ""])
                   element?]{One line of editable text, with selection, the clipboard, undo and inline input
methods. Each edit is reported to @racket[on-change]; given a signal, the field shows the signal,
so the caller stores what is typed. With @racket[#:line-breaks 'keep] it keeps line breaks and tabs
that are pasted or set, drawn as symbols (@racket[line-break-symbols]); by default they become spaces. A right press opens
a menu of the editing commands (@racket[edit-menu]), of which a password's field offers Paste and Select All;
@racket[#:context-menu] gives another, and @racket[#f] none.

A second click selects the word there and a third all of the text; in a password's field a second click selects all.
What a word is, for the clicks and for the keys that go or delete by word, @racket[#:words] says as in a text view (@secref["text-view"]).
The selection can be dragged, within the field and out of it, and text dropped on the field goes in where the pointer is, as one
step for Undo (@secref["drag"]). A password's field takes text and gives none. A drag with files in it is left to what the field is
in, and the field's own @racket[#:drag] and @racket[#:drop], when given, come first.

While a password's field has the focus on macOS, no other program sees what is typed, as in the system's own password fields.
That ends when the focus, the window or the application changes. On Linux the input method is told that the field holds a
password, and on Windows the field has no input method, so that none learns or suggests it.

A field can hold a value that is not text. @racket[#:format] gives a value's text, and @racket[#:parse] a text's value, or
an @racket[invalid] when it is none. @racket[#:validate] says what is wrong with a value, or @racket[#f]. Then
@racket[value], @racket[#:on-change] and @racket[#:on-enter] are about values, and only right ones are reported. What is typed
stays as typed while the value is the one it stands for, and becomes the value's own text when the field is left.

A field that is left as it was, with nothing typed, is not checked, so an empty field that has to be filled shows nothing yet: call
@racket[text-field-check!], or @racket[record-form-check!] for a form, when the person presses Save.

A wrong text is not called wrong while it is being typed. The problem shows when the field is left or Return is pressed: the
field is in the state @racket['invalid], which the theme draws, assistive technology hears why, and @racket[#:on-problem] gets
the message, for the application to show beside it. It gets @racket[#f] as soon as the text is right.
@racket[record-form] does this for a whole record. A program that decides itself what is wrong, and when to say so, gives the message as
@racket[#:problem], or a signal of it: the field shows it whatever is typed. @racket[#:on-leave] is called when the field is left, also when
nothing was typed in it.

With @racket[#:on-step], Up and Down call it with 1 and -1, and Page Up and Page Down with 10 and -10, instead of moving the
caret; assistive technology can step the field too, and is told its @racket[#:range]. @racket[number-field] is such a field.

A field with @racket[#:on-enter] has the accessibility action @racket['submit], which does what Return does: a script or a test
sets the text with @racket['set-value] and then submits it.

@racket[#:on-edit] gets the text after each edit, whether or not it is right. @racket[#:suggestions] is a @racket[list-view] that is
the content of a @racket[popup] of the kind @racket['suggestions], or is in the window beside the field: while it shows, Up, Down and the paging keys move in it,
Return activates its row, and assistive technology follows that row. @racket[combo-box] is such a field.}
@deftogether[(@defproc[(text-field? [v any/c]) boolean?]
              @defproc[(text-field-value [f text-field?]) any/c]
              @defproc[(text-field-text [f text-field?]) string?]
              @defproc[(set-text-field-value! [f text-field?] [value any/c]) any]
              @defproc[(text-field-enter-value! [f text-field?] [value any/c]) any]
              @defproc[(text-field-reset! [f text-field?]) any]
              @defproc[(text-field-select-all! [f text-field?]) any])]{The field's value and what is typed in it now. They
are the same in a plain field; in one that parses, the value is the last right one. Setting the value shows its text with the
caret at the end, and does not call @racket[#:on-change]. A field that follows a signal no longer does then, so set the signal
instead; @racket[text-field-reset!] puts back the text of the value the field has, and leaves the signal. @racket[text-field-enter-value!]
puts a value's text in as if it were typed: it is checked and reported, and undo takes it back.}
@deftogether[(@defproc[(text-field-problem [f text-field?]) (or/c #f string?)]
              @defproc[(text-field-check! [f text-field?]) (or/c #f string?)])]{What the field shows to be wrong, and the same
after checking what is typed now, for a dialog's OK button.}
@defproc[(text-field-pending? [f text-field?]) signal?]{A read-only signal: whether what is typed is no value, and so is in the
field and nowhere else. It is @racket[#t] before the field shows a problem, while a person is still typing, and asking changes
nothing. A program that asks before unsaved work is lost counts it as unsaved.}
@defstruct*[invalid ([message string?]) #:transparent]{What a @racket[#:parse] answers for a text that is no value.}
@defproc[(parse-with [proc (-> string? any/c)] [message string?]) (-> string? any/c)]{A @racket[#:parse] from a procedure
that answers @racket[#f] for a text it cannot read.}

@examples[#:eval ev
(define heard '())
(define port
  (text-field 80 #:format number->string #:parse (parse-with string->number "Enter a number")
              #:validate (lambda (n) (and (not (<= 1 n 65535)) "Between 1 and 65535"))
              #:on-change (lambda (n) (set! heard (cons n heard)))))
(define h (make-headless (column port) #:theme light-theme))
(root-focus! (headless-root h) port)
(for ([c "80x"]) (headless-key! h c))
heard
(list (text-field-text port) (text-field-value port))
(text-field-check! port)]

@subsubsection[#:style 'unnumbered]{Text fields, from @racketmodname[rally/element]}
@declare-exporting[rally/element]

@defproc[(line-break-symbols [s string?]) string?]{@racket[s] with each line break and tab as a
symbol, one character for one, so a position in @racket[s] is a position in what is drawn.}
@defproc[(text-input-key [state any/c] [e key-event?] [#:obscured? obscured? any/c #f]
                         [#:words words (or/c 'unicode 'programmer (-> char? any/c)) 'unicode]) any/c]{One key on a field state, for an element that edits a line of text (a text field,
a grid's cell editor): the next state, @racket[#t] when the key was used without changing the state
(a copy), @racket['paste] when the element should insert what @racket[request-clipboard-text] gives it, or
@racket[#f] when it is not an editing key. Enter, Tab and Escape are the element's.}

@defproc[(text-input-edit [state any/c] [edit edit/c] [#:obscured? obscured? any/c #f]
                          [#:words words (or/c 'unicode 'programmer (-> char? any/c)) 'unicode]) any/c]{The same for an editing command: the next state,
@racket[#t] when there is nothing to change, or @racket['paste].}

@defproc[(text-input-arrow [state any/c] [e key-event?] [shown string?] [font any/c] [affinity affinity/c])
         (values any/c affinity/c)]{Left or Right, alone or with Shift, on a field state whose text is drawn as
@racket[shown]: the next state and the caret's @tech{affinity}, or @racket[#f] and @racket[affinity] for another key.
Which way it goes in right-to-left text is @racket[current-caret-order]'s to say. Try it before
@racket[text-input-key].}

@defproc[(text-input-scroll [shown string?] [font any/c] [scroll (or/c #f (>=/c 0))] [caret exact-nonnegative-integer?]
                            [width (>=/c 0)] [affinity affinity/c 'after]) (or/c #f (>=/c 0))]{How much of a line too
long for @racket[width] to hide at its left so that the caret shows, moving as little as it can from @racket[scroll].
It is @racket[#f] when the whole line fits.}
@deftogether[(@defproc[(text-input-press [state any/c] [shown string?] [font any/c] [scroll (or/c #f (>=/c 0))] [width (>=/c 0)]
                                         [x real?] [clicks exact-positive-integer?] [#:obscured? obscured? any/c #f]
                                         [#:words words (or/c 'unicode 'programmer (-> char? any/c)) 'unicode])
                       (values any/c list? affinity/c)]
              @defproc[(text-input-drag [state any/c] [press list?] [shown string?] [font any/c] [scroll (or/c #f (>=/c 0))]
                                        [width (>=/c 0)] [x real?]) (values any/c affinity/c)])]{The pointer on such a line, drawn as
@racket[shown] with this @racket[scroll] in a room @racket[width] wide, @racket[x] from where the room starts. A press
puts the caret there; the second click in a row selects the word, which is what @racket[words] says as in a @racket[text-view], and the third all of the text. It gives the next state, the
press, and the caret's @tech{affinity}. Until the button is let go, @racket[text-input-drag] takes that press and gives the
state whose selection reaches to @racket[x].}

@defproc[(draw-text-input! [g gfx?] [w real?] [h real?] [s string?] [scroll (or/c #f (>=/c 0))] [from exact-nonnegative-integer?]
                           [to exact-nonnegative-integer?] [caret exact-nonnegative-integer?] [look hash?] [selected-look hash?] [placeholder-look hash?]
                           [#:placeholder placeholder string? ""] [#:focused? focused? any/c #f]
                           [#:marked marked (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)) #f]
                           [#:affinity affinity affinity/c 'after]
                           [#:drop-at drop-at (or/c #f (cons/c exact-nonnegative-integer? affinity/c)) #f]
                           [#:ring ring (and/c hash? immutable?) look]) rect?]{The painter of a line being edited: @racket[s]
with the characters from @racket[from] to @racket[to] selected. @racket[scroll] is what @racket[text-input-scroll] gave.
@racket[marked] is the part an input method is still composing, which is underlined. @racket[drop-at] is where text dragged over the line would go, a position and its
@tech{affinity}, which is marked as a caret is. @racket[ring] is the look of the focus ring. The result is the caret's place, which an
element keeps under @racket['caret-rect] in its @racket[element-data] for the input method's window.}

@subsection{Steppers}
@declare-exporting[rally]

@constructor-entry[(rally/private/elements/stepper stepper) () element?]{Two small buttons, up and down. @racket[#:on-step] gets 1 or
-1 when one is pressed, and again and again while it is held. The stepper takes no focus and assistive technology is not told of
it, so what it steps must have keys for the same.}
@defproc[(stepper? [v any/c]) boolean?]{}

@subsection{Scrolling}
@declare-exporting[rally]
@stable[scroll-area]

@constructor-entry[(rally/private/elements/scroll-area scroll-area) ([child element?])
                   element?]{Shows part of a
larger child, scrolled up and down by the wheel and by its scroll bar: drag the thumb, or press beside it to go a view
at a time, which goes on while the press is held. Page Up, Page Down, Home and End scroll too, when no element inside
takes the key; at its end an area lets the key go on, to an area that holds it. The wheel goes on only from an area
that shows its whole child; one that is at its end keeps it. Moving the keyboard focus to an element
out of sight scrolls it into view.

The child is laid out at the view's width, so text in it wraps. With @racket[scroll] @racket['both] it is laid out at
its own width where that is more, and scrolls sideways as well, by the wheel and by a second bar along the bottom.
The bars are there only when the child does not fit, and take their room from the view; the child is drawn, and
takes the pointer, only inside the view. The bar for up and down is on the right, and on the left when the
@racket[#:direction] is @racket['rtl]; a view that scrolls sideways then starts at the child's right end.

With the theme's axis @racket['springy-scrolling?], as on macOS, two fingers on a trackpad pull the child past its end, and it
springs back when they let go. Reduced motion turns that off. @racket[scroll-area-offset] stays at the end meanwhile.

It clips the child, so it is a @tech{repaint boundary}, and a @tech{relayout boundary} wherever its own size is fixed
by what holds it (a pane, a growing child of a column).}
@defproc[(scroll-area? [v any/c]) boolean?]{Whether @racket[v] is a scroll area.}
@defproc[(scroll-area-offset [area scroll-area?]) real?]{How far down the child is scrolled, in pixels.}
@defproc[(scroll-area-offset-x [area scroll-area?]) real?]{How far across, from the child's left end, or from
its right end when the direction is @racket['rtl]; 0 unless the area scrolls both ways.}
@defproc[(scroll-area-scroll-to! [area scroll-area?] [y real?] [x (or/c #f real?) #f]) boolean?]{Scrolls to
@racket[y], and to @racket[x] where one is given, each kept within what there is to scroll. Answers whether anything
moved.}

@subsection{Sliders}
@declare-exporting[rally]
@stable[slider slider-value]

@constructor-entry[(rally/private/elements/slider slider) ()
                   element?]{A value picked along a track, from @racket[#:min] to @racket[#:max] in steps of @racket[#:step], or
any value between with a step of @racket[#f]. The pointer drags the thumb or presses the track; the arrow keys move a step,
Page Up and Page Down a tenth of the range, Home and End to its ends. Right to left the least is at the right, and a vertical
slider's is at the bottom. A value that is not on a step shows as the nearest that is. Give it a @racket[#:name];
@racket[#:format] says its value in words, for a screen reader.}

@examples[#:eval ev #:label #f
(define zoom (slider #:name "Zoom" #:value 1 #:min 0.5 #:max 4 #:step 0.1))
(slider-value zoom)]
@deftogether[(@defproc[(slider? [v any/c]) boolean?]
              @defproc[(slider-value [s slider?]) rational?])]{The last is the value it shows.}

@subsubsection[#:style 'unnumbered]{Sliders, from @racketmodname[rally/element]}
@declare-exporting[rally/element]

@defproc[(draw-slider! [g gfx?] [box rect?] [along (real-in 0 1)] [track (and/c hash? immutable?)] [fill (and/c hash? immutable?)] [thumb (and/c hash? immutable?)]
                       [#:horizontal? horizontal? any/c #t] [#:from-end? from-end? any/c #f]) any]{The painter, with the looks of its
three parts; the least is at the right or the bottom with @racket[from-end?].}

@subsection{Progress bars}
@declare-exporting[rally]
@stable[progress]

@constructor-entry[(rally/private/elements/progress progress) ()
                   element?]{How far work has come, from 0 to 1, or @racket[#f] while that is not known. It takes no input. Give it
a @racket[#:name]. While it is not known a part of the bar goes along it, or stands still in a theme for reduced motion.}

@examples[#:eval ev #:label #f
(define copied (signal 0))
(define copying (progress #:name "Copying" #:value copied))
(signal-set! copied 1/2)]
@defproc[(progress? [v any/c]) boolean?]{Whether @racket[v] is a progress bar.}

@subsubsection[#:style 'unnumbered]{Progress bars, from @racketmodname[rally/element]}
@declare-exporting[rally/element]

@deftogether[(@defproc[(draw-progress! [g gfx?] [w real?] [h real?] [value (or/c #f (real-in 0 1))] [track (and/c hash? immutable?)] [fill (and/c hash? immutable?)]
                                       [#:from-end? from-end? any/c #f] [#:phase phase (or/c #f (real-in 0 1)) #f]) any])]{The painter of a @racket[progress].
With no @racket[value], @racket[phase] is how far the moving part has come, or @racket[#f] for one that stands still.}

@subsection{Content that opens and closes}
@declare-exporting[rally]
@stable[reveal]

@constructor-entry[(rally/private/elements/reveal reveal) ([child (or/c #f element?)] ...)
                   element?]{A column of the children that shows while @racket[#:open?] is true: the inside of an expander, or a line that says what
is wrong. It slides out from under what is above it, and what is below makes room. While it is closed it takes no room, and
neither Tab nor a screen reader comes to it. The transition of the element style @racket['reveal] that covers
@racket['open] says how long it takes.}

@examples[#:eval ev #:label "An expander:"
(define more? (signal #f))
(define options
  (column (button "Options" #:expanded? more? #:action (lambda () (signal-update! more? not)))
          (reveal #:open? more? #:gap 4 (checkbox "Keep a copy") (checkbox "Tell me when it is done"))))
(define h (make-headless options #:width 200 #:height 100 #:theme light-theme))
(void (headless-click! h 20 10))
(window-picture h)]
@deftogether[(@defproc[(reveal? [v any/c]) boolean?])]{}

@subsection{Split panes}
@declare-exporting[rally]
@stable[split-pane]

@constructor-entry[(rally/private/elements/split-pane split-pane) ([first element?] [second element?])
                   element?]{Two panes with a divider a person can drag or move with the arrow keys. Each pane is
laid out at exactly its share and clipped to it, so each is a @tech{relayout boundary} and a
@tech{repaint boundary}: a change in one pane lays out and damages nothing in the other.}

@deftogether[(@defproc[(split-pane? [v any/c]) boolean?]
              @defproc[(split-pane-position [s split-pane?]) real?])]{The last is the first pane's size now, within the limits and
the room there is. It is 0 while the first pane is hidden.}

@subsubsection[#:style 'unnumbered]{Split panes, from @racketmodname[rally/element]}
@declare-exporting[rally/element]

@defproc[(draw-split-pane! [g gfx?] [divider rect?] [look (and/c hash? immutable?)] [#:focused? focused? any/c #f]
                           [#:horizontal? horizontal? any/c #t] [#:ring ring (and/c hash? immutable?) look]) any]{The divider's
painter. @racket[ring] is the look of its focus ring.}

@subsection[#:tag "dock-layouts"]{Dock layouts}
@declare-exporting[rally/dock]
@defmodule[rally/dock #:no-declare]

How a window's panes are arranged, as one immutable value, and each change a person can make to it, as
another. Nothing here draws: @racketmodname[rally] draws a layout and reports edits, the
application keeps the layout wherever it keeps its state, and @racket[dock-apply] makes the next one.

A @deftech{pane id} is any value but @racket[#f], compared with @racket[equal?], and is in a layout once.
A @deftech{dock path} names a node: the part it is in, then the index of a child at each split on the way
down. @racket['(center)] is the middle's node, @racket['(center 1 0)] the first child of its second child
and @racket['(start)] the start side's node. Sides and edges are start and end, not left and right, so a
dock under direction @racket['rtl] mirrors its layout.

@defproc[(dock-layout [center dock-node?] [side dock-side?] ...) dock-layout?]{The middle, and at most one
side panel for each side.}
@defproc[(dock-tabs [panes (listof any/c)] [selected any/c (and (pair? panes) (car panes))]) dock-tabs?]{A
tab group: its @tech{pane ids}, and the one that shows (@racket[#f] in an empty group).}
@defproc[(dock-split [axis (or/c 'horizontal 'vertical)] [children (listof dock-node?)]
                     [weights (listof (and/c rational? positive?)) (map (lambda (c) 1) children)])
         dock-split?]{Two or more nodes in a row (@racket['horizontal]) or a column, sharing the room by weight.}
@defproc[(dock-side [side (or/c 'start 'end 'bottom)] [content dock-node?]
                    [#:size size (and/c rational? positive?) 240] [#:open? open? boolean? #t])
         dock-side?]{A side panel, @racket[size] pixels wide, or high at the bottom. A closed one keeps its
content and size.}
@defproc[(dock-node? [v any/c]) boolean?]{A @racket[dock-tabs] or a @racket[dock-split].}
@defthing[dock-path/c contract?]{A @tech{dock path}.}
@deftogether[(@defproc[(dock-layout? [v any/c]) boolean?]
              @defproc[(dock-layout-center [l dock-layout?]) dock-node?]
              @defproc[(dock-layout-sides [l dock-layout?]) (listof dock-side?)]
              @defproc[(dock-tabs? [v any/c]) boolean?]
              @defproc[(dock-tabs-panes [g dock-tabs?]) list?]
              @defproc[(dock-tabs-selected [g dock-tabs?]) any/c]
              @defproc[(dock-split? [v any/c]) boolean?]
              @defproc[(dock-split-axis [s dock-split?]) (or/c 'horizontal 'vertical)]
              @defproc[(dock-split-children [s dock-split?]) (listof dock-node?)]
              @defproc[(dock-split-weights [s dock-split?]) (listof (and/c rational? positive?))]
              @defproc[(dock-side? [v any/c]) boolean?]
              @defproc[(dock-side-side [s dock-side?]) (or/c 'start 'end 'bottom)]
              @defproc[(dock-side-content [s dock-side?]) dock-node?]
              @defproc[(dock-side-size [s dock-side?]) (and/c rational? positive?)]
              @defproc[(dock-side-open? [s dock-side?]) boolean?])]{The parts of a layout.}

@defproc[(dock-panes [v (or/c dock-layout? dock-node?)]) list?]{Every pane id: the middle's, then the sides'.}
@defproc[(dock-find [l dock-layout?] [pane any/c]) (or/c #f dock-path/c)]{The path of the tab group
@racket[pane] is in.}
@defproc[(dock-node-at [l dock-layout?] [path dock-path/c]) (or/c #f dock-node?)]{}
@defproc[(dock-first-group [l dock-layout?] [part (or/c 'center 'start 'end 'bottom)]) (or/c #f dock-path/c)]{The
path of a part's first tab group.}
@defproc[(dock-side-of [l dock-layout?] [side (or/c 'start 'end 'bottom)]) (or/c #f dock-side?)]{}
@defproc[(dock-selected? [l dock-layout?] [pane any/c]) boolean?]{Whether @racket[pane] is its group's
selected one.}

@defproc[(dock-apply [l dock-layout?] [edit dock-edit?]) dock-layout?]{The layout after @racket[edit], whose
paths are read in @racket[l]. An edit that names a pane or a node @racket[l] does not have changes nothing, so
a stale edit is harmless. After a move, a split or a close the layout is tidied: a tab group left empty
goes (the middle's last one, and a side panel's, stay, empty), a split left with one child becomes that
child, and a split directly inside another of its axis joins it.}
@defproc[(dock-edit? [v any/c]) boolean?]{One of these:}
@defstruct*[dock-move-tab-edit ([pane any/c] [path dock-path/c] [index exact-nonnegative-integer?])
            #:transparent]{The pane into the tab group at @racket[path], before that group's
@racket[index]-th other tab.}
@defstruct*[dock-split-edit ([pane any/c] [path dock-path/c] [edge (or/c 'start 'end 'top 'bottom)])
            #:transparent]{The pane into a new tab group at an edge of the node at @racket[path].}
@defstruct*[dock-resize-edit ([path dock-path/c] [weights (listof (and/c rational? positive?))])
            #:transparent]{New weights for the split at @racket[path].}
@defstruct*[dock-resize-side-edit ([side (or/c 'start 'end 'bottom)] [size (and/c rational? positive?)])
            #:transparent]{A new size for a side panel.}
@defstruct*[dock-close-edit ([pane any/c]) #:transparent]{}
@defstruct*[dock-select-edit ([pane any/c]) #:transparent]{Shows the pane, opening its side panel if that is closed.}

@defproc[(dock-insert [l dock-layout?] [pane any/c] [path dock-path/c (dock-first-group l 'center)]
                      [#:index index (or/c #f exact-nonnegative-integer?) #f])
         dock-layout?]{A pane the application opens, selected, in the tab group at @racket[path]; last when
@racket[index] is @racket[#f]. One already in the layout is selected where it is.}
@defproc[(dock-set-side-open [l dock-layout?] [side (or/c 'start 'end 'bottom)] [open? boolean?])
         dock-layout?]{}

@examples[#:eval ev
(define l (dock-layout (dock-tabs '(notes plan)) (dock-side 'start (dock-tabs '(files)))))
(define beside (dock-apply l (dock-split-edit 'plan '(center) 'end)))
(dock-layout-center beside)
(dock-find beside 'plan)
(code:comment "closing the pane leaves one group, so the split goes")
(dock-layout-center (dock-apply beside (dock-close-edit 'plan)))
(equal? (dock-apply l (dock-close-edit 'no-such-pane)) l)]

@subsection[#:tag "dock"]{The dock}
@declare-exporting[rally/dock]

@constructor-entry[(rally/private/elements/dock dock) ()
                   element?]{Panes in splits, tab groups and side panels, as @racket[layout] says. The dock keeps no
layout: what a person does is reported to @racket[on-edit], and shows once the application stores the
layout @racket[dock-apply] makes of it. Dragging a divider reports an edit for each step. An application with undo
records the layouts as whole values, and with @racket[dock-drag] for the group the edits of one drag are one step:
@racketblock[
(define (edited edit)
  (define new (dock-apply layout edit))
  (set! history (history-record history (value-change layout new) layout #:group (dock-drag the-dock)))
  (set! layout new))]

@racket[pane] makes a pane's element from its @tech{pane id} the first time the pane shows, and
@racket[tab] its tab. Both are kept while the id is in the layout, wherever it moves, so a pane keeps its
scroll position, caret and focus.

@racket[on-focus-pane] is called with a pane's id each time the focus comes into the pane from outside it: by a
click, by Tab, or because the application or the dock put it there. Moving about inside a pane reports
nothing. The focus on a tab is not in a pane; choosing another tab reports a @racket[dock-select-edit].

Dragging a tab moves its pane: onto a strip, into the middle of a pane, near a pane's edge for a new group
there, or to the dock's edge for a side panel that is closed or empty, or that the layout has not yet. Escape drops nothing. The
middle button or the × closes a tab. With the keyboard, Tab stops at each group's selected tab; the
arrows, Home and End show another pane; Control+Shift with an arrow moves the tab; Return or Down enters
the pane; Delete closes it. A divider moves with the arrows, by one pixel with Shift.

Tabs that do not all fit in their strip get narrower. When there is no room for them even so, the strip scrolls, and a button at
its end opens a menu of all the group's tabs, by their titles, with the selected one checked. Choosing one reports a
@racket[dock-select-edit] and puts the focus in its pane, as a click on the tab does.

Each pane is laid out at exactly its size and clipped to it, so each is a @tech{relayout boundary} and
a @tech{repaint boundary}, as is each tab strip.}
@constructor-entry[(rally/private/elements/dock dock-tab) #:content (title) ([title (or/c string? signal?)])
                   dock-tab?]{A pane's tab. While @racket[#:edited?] is true there is something to save in the pane: a dot
after the title shows it, in the menu of all the tabs too, and assistive technology is told. It may be a signal, such as
a document's @racket[document-unsaved]. Every element's keywords work too, @racket[#:tooltip] and
@racket[#:context-menu] among them.}
@defproc[(dock-focus-pane! [d dock?] [pane any/c]) boolean?]{Puts the focus in @racket[pane]: on what had it
there last, or on the first element that can take it. A pane the application has just put in the layout
takes it in the next frame. The answer is @racket[#f], and nothing happens, when the layout does not show the
pane.}
@defproc[(dock? [v any/c]) boolean?]{}
@defproc[(dock-tab? [v any/c]) boolean?]{}
@defproc[(dock-pane-element [d dock?] [pane any/c]) (or/c #f element?)]{What @racket[pane] shows, once it
has been made. For tests and tools, as are the next two.}
@defproc[(dock-tab-element [d dock?] [pane any/c]) (or/c #f dock-tab?)]{}
@defproc[(dock-drag [d dock?]) any/c]{While a divider is dragged, a value for that drag, equal to no other's; else @racket[#f].}
@defproc[(dock-dividers [d dock?]) (listof element?)]{In reading order.}

@examples[#:eval ev
(define layout (signal (dock-layout (dock-tabs '(notes plan)) (dock-side 'start (dock-tabs '(files)) #:size 200))))
(define d (dock #:layout layout
                #:pane (lambda (id) (text (format "the ~a pane" id)))
                #:on-edit (lambda (e) (signal-update! layout (lambda (l) (dock-apply l e))))))
(define h (make-headless d #:width 800 #:height 500 #:theme light-theme))
(code:comment "the divider's arrow key makes the side panel wider")
(void (root-focus! (headless-root h) (first (dock-dividers d))))
(void (headless-key! h 'right))
(dock-side-size (dock-side-of (signal-peek layout) 'start))

(code:comment "which pane has the focus, and giving it to another")
(define current (signal #f))
(define fields (dock #:layout (dock-layout (dock-split 'horizontal (list (dock-tabs '(a)) (dock-tabs '(b)))))
                     #:pane (lambda (id) (column (text-field "")))
                     #:on-focus-pane (lambda (id) (signal-set! current id))))
(define h2 (make-headless fields #:width 400 #:height 200 #:theme light-theme))
(void (headless-click! h2 300 42))
(signal-peek current)
(dock-focus-pane! fields 'a)
(signal-peek current)]

@subsection{Popups}
@declare-exporting[rally]

@constructor-entry[(rally/private/elements/popup popup) ([content element?])
                   element?]{Shows @racket[content] above the window, beside the popup's parent (or beside
@racket[anchor], a rectangle in the parent's coordinates, such as a menu bar's title), while
@racket[open?] is true. It takes no room in its parent. A click outside or Escape calls
@racket[on-dismiss]; the caller closes it by changing @racket[open?].

@racket[kind] says what it does with the focus and the pointer. For @racket['menu], as it is at first, the focus goes to
@racket[content], or to the first element in it that can take it, and back when it closes, and a press outside does no more than
close it. @racket['suggestions] leaves the focus where it is: a press in it works, and a press elsewhere, but for the popup's
parent, closes it and still does what it does there; so do the wheel and the focus going elsewhere.
@racket['tooltip] takes neither the focus nor the pointer. @racket['modal] is what a @racket[dialog] is made with: it lies over all of the window.

It is as wide as @racket[content] wants to be, and follows what it is beside. Where there is no room for it in the window it
goes past the window's edge, on macOS and Linux; on Windows it is shifted, and cut if it must be, to stay inside. It closes
as for a press outside when the person turns to the window's title bar or to another window.}
@defproc[(popup? [v any/c]) boolean?]{}
@defproc[(popup-shown? [p popup?]) boolean?]{Whether the popup is on screen now.}
@defproc[(popup-content [p popup?]) (or/c #f element?)]{}

@subsection{Dialogs inside the window}
@declare-exporting[rally]

@constructor-entry[(rally/private/elements/dialog dialog) ([content (or/c #f element? list?)] ...)
                   element?]{A box in the middle of the window, over all of it, while @racket[open?] is true. What is behind
is dimmed and takes no input until the dialog closes, Tab stays inside, and assistive technology reads only the dialog, which has
the role @racket['dialog] and @racket[title] as its name. It may stand anywhere among the window's elements and takes no room there.

Below @racket[content] is a row of buttons: @racket[default], which Return runs too when nothing in the dialog takes the
key; Cancel, unless @racket[cancel?] is false; and @racket[others] at the other edge. Their order is the system's. Cancel and
Escape call @racket[on-dismiss]. Neither they nor @racket[default] close a dialog whose @racket[open?] is a signal: the program
sets it, so that it can refuse what was filled in.

The focus goes to the first element of @racket[content] that takes it, or to the default button, and back when the dialog closes.
The box is as wide as its content wants to be, between @racket[min-width] and @racket[max-width]. Put what may be longer than the
window in a @racket[scroll-area]. The menu bar's shortcuts go on working: give an action that must not run meanwhile an
@racket[#:enabled?] that says so. For a question with a few answers there is @racket[ask-choice], the system's own.}
@defproc[(dialog? [v any/c]) boolean?]{}
@defproc[(dialog-shown? [d dialog?]) boolean?]{Whether the dialog is on screen now.}
@examples[#:eval ev
(define asking? (signal #t))
(define folder (signal ""))
(define new-folder
  (dialog #:title "New folder" #:open? asking? #:on-dismiss (lambda () (signal-set! asking? #f))
          #:default (action 'create "Create" #:enabled? (signal-map (lambda (s) (not (string=? s ""))) folder)
                            #:run (lambda () (signal-set! asking? #f)))
          (text-field folder #:on-change (lambda (s) (signal-set! folder s)))))
(define behind (make-headless (column (button "Behind") new-folder) #:width 480 #:height 320 #:theme light-theme))
(dialog-shown? new-folder)
(headless-key! behind 'escape)
(signal-ref asking?)]

@subsection{Lists, trees and menus}
@declare-exporting[rally]
@stable[list-view]

@constructor-entry[(rally/private/elements/list-view list-view) ()
                   element?]{Rows over an @tech{item source}, with a selection, keyboard navigation and
type-ahead. Only the rows on screen are made. The role picks the keyboard profile: a tree opens
and closes branches with Right and Left, a menu wraps and skips separators.

Without @racket[row] a row is the source's label, icon and cells, drawn by the list. With it, a row is
whatever @racket[(row item selected?)] gives: any element, which the list makes its child and places in
the row, after a tree's chevron. The function is asked when
a row comes into view, and again when the row's item changes or it becomes selected or not; a row that
scrolls out of view lets its element go, so 100,000 rows still cost a page of them. An element
that it gives takes the place of the one before, and takes over what the person was doing there: the focus, the caret, what
is typed. Its parts continue those before by @racket[#:key], or as the next of their kind, and a part that is given another
value than before shows that value. When the function gives @racket[inputs], the element made before stays and is brought up to date in
what differs, which is quicker for a row of many parts. The list still draws the row's
background and the selection. A press on a row's plain content selects the row; a control in a row (a button, a
field: whatever takes the focus) takes its own presses, which neither select nor activate the row. When an item
changes (@racket[items-set!], @racket[items-touch!]) only its row is asked for again. The source's label stays the row's name for assistive technology, type-ahead and Find, and
what in the row can be acted on (a button, a field) is told under the row. A menu, a tab strip and a list
with @racket[#:columns] draw their own rows and refuse @racket[row].

@racket[#:row-height] says how high the rows are (rally #138). A number is every row's height, and without it they are as
high as the theme's controls. A function is given a row's item and gives that row's height, for rows whose heights the
application knows, drawn by the list or by @racket[row]; it should be quick, and give the same height until the
item changes. @racket['content] makes each row as high as its element (@racket[row] is needed), laid out at the width the row
has, so a text that wraps makes its row higher, and more so in a narrow list. Only the rows in view, and those passed on
the way to it, are asked or laid out, so none of this depends on how many rows there are. The list keeps its place by the row at
the top of the view: a row above that changes its height moves nothing, and a row in view that grows moves the ones
below it. A scroll bar shows at the end edge of a list or tree when not all rows are in view: drag its thumb, or press beside it to go a page.
It counts rows, not pixels, so it holds still while heights become known. With @racket['content] a wheel step, a key or @racket[list-view-scroll-to!] moves the list when it is next laid out,
which is before the next frame.

With @racket[#:tile-size], a pair of a width and a height, a list shows its items as tiles, as pictures and files often are (rally #640). As many are
beside each other as there is room for, and they share the width of the list, so a tile may be wider than was asked but no narrower, unless the list is. A tile shows the
source's icon, and under it the label and the detail, or the element that @racket[#:row] gives, in the tile's size less 6 pixels on each side. Everything else is as in a list of rows: only the
tiles in sight are made, and the selection, drags and drops, type-ahead and Copy go by the item. Left and Right go to the tile before and after, on from one line to the next, and Up and
Down stay in the column. A drop is before or after a tile at its sides, and on it in the middle. When the width changes, the tile that was first in view stays in view. Given a signal, the list
changes between rows and tiles, and keeps its selection and its place. A tree, a menu, a list with @racket[#:columns] or @racket[#:row-height], and a source with separators have no tiles.

@racketblock[
(list-view #:source (list-source pictures #:label picture-name)
           #:tile-size (cons 140 120)
           #:row (lambda (p selected?) (column (canvas (draw-small p) #:grow 1) (text (picture-name p)))))]

A list with no rows shows @racket[#:empty], and a screen reader reads it as the focus comes to the list. While its items say that more may come (@racket[items-arriving]), it shows
@racket[#:empty-while-arriving] instead where that is given, and assistive technology hears that it is @racket['busy].

With @racket[#:selection 'many] several rows can be chosen (rally #218). @racket[#:selected] stays what it is with
@racket['one]: the key of the current row, the one the keyboard moves and assistive technology calls active.
@racket[#:selected-keys] is the immutable set of the keys of the rows chosen, and @racket[#:on-select-keys] hears the
new set; given a signal the set is the application's, and changes only when it sets it. A click chooses one row. The
shortcut modifier (Command on macOS, Control elsewhere) with a click adds a row or takes it away. Shift with a click, an
arrow, Page Up or Down, Home or End chooses the rows from the anchor to that row, the anchor being the row last
clicked, added or taken away. The shortcut modifier with A chooses every row that can be chosen, and Space adds or takes
away the current row. In a list of many thousand rows, give the source short keys, such as numbers: a set of long strings or
paths that begin alike is slow to make. A press on one of several chosen rows leaves them chosen until its click, so that
@racket[#:drag-row] can give them all. A row is drawn selected, and told so to @racket[#:row]'s function and to
assistive technology, when it is in the set. The list changes the set only by these gestures, and never adds a row that cannot be
chosen. A key stays in the set when its row is hidden by a closed branch or a search, or goes: an application that
hides rows decides whether they stay chosen. With no anchor yet, a range is from the current row. Select All from a
menu (an action with @racket[#:edit 'select-all]) reaches a list of several that has the focus. Choosing all reads
every row's key (a third of a second for 100,000). A menu and a tab strip choose one, and
refuse @racket['many].

@(ev '(require racket/set rally/private/tree/clipboard rally/private/tree/row-texts rally/private/runtime/root-text))
@examples[#:eval ev
(define picked (signal (set "b")))
(define several
  (list-view #:source (list-source '("a" "b" "c" "d")) #:row-height 20 #:selection 'many
             #:selected-keys picked #:on-select-keys (lambda (keys) (signal-set! picked keys))))
(define several-window (make-headless several #:width 200 #:height 100 #:theme light-theme))
(code:comment "a click on a, then Shift with Down twice")
(void (headless-click! several-window 30 10)
      (headless-key! several-window 'down #:mods '(shift))
      (headless-key! several-window 'down #:mods '(shift)))
(sort (set->list (signal-peek picked)) string<?)
(property several 'selected)]

Copy, from a menu or with the shortcut modifier and C, puts the chosen rows on the clipboard as text (rally #409): a line for each, in the
rows' order, those out of view too, and in a list with @racket[#:columns] a tab between a row's cells, so that they go into a spreadsheet
as cells. In a list that chooses one it copies that row. @racket[#:copy] changes that. A procedure is given the list of the chosen
items and gives a string, a @racket[clip] of several forms, or @racket[#f] to copy nothing; @racket[#f] leaves Copy to the
application, which then handles the command or the key itself. Menus, tab strips and lists of suggestions copy nothing.

@examples[#:eval ev
(parameterize ([current-clipboard (memory-clipboard "")])
  (root-focus! (headless-root several-window) several)
  (root-perform! (headless-root several-window) (action 'copy "Copy" #:edit 'copy #:run void))
  (request-clipboard '(text) (lambda (form copied) (displayln copied))))]

Each of a list's @racket[#:columns] is a @racket[column/c]: a heading and a width, @racket[#f] for what the others leave (80 at least, 120 in a tree, or the list's
whole width where that is less: columns that do not fit then run past the list's end), and
where wanted @racket['start], @racket['center] or @racket['end] for its heading and what is under it. The first shows the
source's label, after its icon, and the others the source's cells. Numbers are compared by their ends, so give a column of them
@racket['end]: @racket['(("Name" #f) ("Size" 80 end))]. The start and the end follow the direction of the writing.

A list with @racket[#:columns] can be sorted by a press on a heading (rally #219). The application sorts; the list
tells the press and shows the mark. @racket[#:on-sort] is called with the column's index and @racket['ascending] or
@racket['descending] when a heading is clicked: the sorted column's heading asks for the other direction, another's for
@racket['ascending]. @racket[#:sorted] is @racket[#f] or @racket[(cons column direction)], what the rows are sorted by
now, and puts a mark after that heading. The list keeps no order of its own: the application sets @racket[#:sorted]
from what it hears, and sorts with @racket[items-sort] under the source, its order a signal. Each heading is told to assistive
technology as a @racket['column-header]. With @racket[#:on-sort] it can be pressed there, and the sorted one has the
state @racket['sorted-ascending] or @racket['sorted-descending]. The keyboard reaches the headings too (rally #292): Up from the
first row, or with no row chosen, goes to the sorted column's heading, or else the first; there Left and Right move among the headings, Space
or Return presses one, and Down or Escape goes back to the rows. The selection stays as it is meanwhile, the heading has
the focus ring, and assistive technology is told the heading as the focused node.

When its data changes by more than it can tell (a search over many rows, another order, any change under a tree), the
list finds the reader's place again from the rows that were in view. When those still there are in the order they
had, the order was kept, and the first of them stays where it was on screen. In another order, as after a sort, the
selected row stays where it was on screen if it was in view; otherwise the list stays as far down as it was. A list
at its start stays at its start.

@examples[#:eval ev
(define fruit-order (signal #f))
(define fruit-less?
  (signal-map (lambda (by) (cond [(not by) (lambda (a b) #f)]
                                 [(eq? (cdr by) 'ascending) string<?]
                                 [else string>?]))
              fruit-order))
(define fruit-sorted (items-sort fruit-less? (vector "pear" "apple" "fig")))
(define by-heading
  (list-view #:columns '(("Fruit" #f)) #:row-height 20
             #:source (list-source fruit-sorted)
             #:sorted fruit-order
             #:on-sort (lambda (column direction) (signal-set! fruit-order (cons column direction)))))
(define fruit-window (make-headless by-heading #:width 200 #:height 100 #:theme light-theme))
(code:comment "a click on the heading")
(void (headless-click! fruit-window 30 10))
(signal-peek fruit-order)
(items->list fruit-sorted)]

@examples[#:eval ev
(define tasks (mutable-items '("Write" "Send")))
(define todo
  (list-view #:source (list-source tasks) #:row-height 30
             #:row (lambda (task selected?)
                     (row (text task #:grow 1)
                          (button "Done" #:action (lambda () (void)))))))
(define hl (make-headless todo #:width 240 #:height 120 #:theme light-theme))
(length (element-children todo))
(items-append! tasks "Rest")
(void (headless-frame! hl))
(length (element-children todo))
(list-ref (accessibility-tree todo) 4)]}
@defproc[(list-view? [v any/c]) boolean?]{}
@defthing[column/c contract?]{A column of a list: @racket[(list heading width)] or @racket[(list heading width align)].}
@defproc[(list-view-select! [l list-view?] [key any/c]) boolean?]{Selects the row with that key, as a
click would, and scrolls to it, on screen or not; @racket[#f] when there is no such row.}
@defproc[(list-view-expand! [l list-view?] [key any/c] [open? boolean?]) any]{Opens or closes a branch. When the selected
row was in a branch that closes, the branch is selected.}
@deftogether[(@defproc[(list-view-scroll-to! [l list-view?] [key any/c]) any]
              @defproc[(list-view-top [l list-view?]) exact-nonnegative-integer?]
              @defproc[(list-view-visible-rows [l list-view?]) exact-nonnegative-integer?]
              @defproc[(list-view-row-rect [l list-view?] [i exact-nonnegative-integer?]) rect?])]{Scrolls until a row shows whole; and the first
row in view, how many fit whole, and where row @racket[i] is in the view's coordinates. A list scrolls by pixels, so the first
row in view may show in part: it then starts above the view. Of tiles
the first is the first in its line, and those that fit are the tiles of whole lines.}
@defproc[(list-view-row-at [l list-view?] [x real?] [y real?]) (or/c #f exact-nonnegative-integer?)]{The index of the row at a
point of the view, or @racket[#f] where there is none: for an application that handles a drag over the list itself.}
@(ev '(require rally/private/tree/drag (only-in racket/list index-of)))
@defproc[(row-drop [#:over over (-> drop-event? any/c (or/c 'before 'on 'after) (or/c #f drop-action/c))]
                   [#:on-drop on-drop (-> drop-event? drop-action/c any/c (or/c 'before 'on 'after) any)])
         row-drop?]{What a list or a tree takes when something is dropped among its rows: its @racket[#:drop-row] (rally #247).
@racket[over] is asked, as a drag moves over the list, whether it may go @racket['before], @racket['on] or @racket['after] the
row of an item, and answers the action or @racket[#f]; @racket[on-drop] hears where it was dropped. The top quarter of a row
asks @racket['before], the bottom quarter @racket['after] and between them @racket['on]; what @racket[over] refuses, the list
asks the next best of. So a list that is only put in order refuses @racket['on], and a tree of folders refuses the other two.
Below the last row is @racket['after] the last, and an empty list is @racket['on] with an item of @racket[#f]. In a tree
a place is among a row's siblings, with two rules of its own. After an open branch that shows children, the line is above
its first child, and @racket['before] that child is what is asked. After the last row of a branch, the line could be in
the branch or after a branch that ends there: how far left the pointer is says which, one step of the indent for each
level, so something can be put after the last open branch of a tree. The list draws
a line between two rows, or a frame round one, where the drop would go, and a closed branch of a tree that a drag rests on
opens.

What a row drags is the list's @racket[#:drag-row]: a procedure from the item of the row a press began on to a
@racket[drag], or @racket[#f] for a row that drags nothing. A press on a tree's chevron or on a control in a row's element
drags nothing.

@examples[#:eval ev
(define letters (mutable-items '(a b c)))
(define (where x) (index-of (items->list letters) x))
(define reorder
  (row-drop #:over (lambda (e item place) (and (not (eq? place 'on)) 'move))
            #:on-drop (lambda (e action item place)
                        (define moved (drag-data-value (drop-event-data e)))
                        (items-remove! letters (where moved))
                        (items-insert! letters (+ (where item) (if (eq? place 'after) 1 0)) moved))))
(define sortable
  (list-view #:source (list-source letters) #:row-height 20
             #:drag-row (lambda (item) (drag (drag-data #:value item) #:actions '(move)))
             #:drop-row reorder))
(define window (make-headless sortable #:width 200 #:height 100 #:theme light-theme))
(code:comment "a is pressed, moved, and let go on the lower edge of c's row")
(void (headless-down! window 50 10) (headless-move! window 60 10)
      (headless-move! window 50 58) (headless-up! window 50 58))
(items->list letters)]}
@defproc[(row-drop? [v any/c]) boolean?]{Whether @racket[v] is what @racket[row-drop] makes.}
@defproc[(list-view-rows [l list-view?]) rows?]{The rows there are, on screen or not, those of open branches included.}

@subsubsection[#:style 'unnumbered]{Lists, from @racketmodname[rally/element]}
@declare-exporting[rally/element]

@defproc[(list-view-role [l list-view?]) symbol?]{Its role: when none was given, @racket['tree] over a @racket[tree-source] and
@racket['list] over another.}

@subsection{Items}
@declare-exporting[rally]
@stable[mutable-items items? items-count items-ref items->list items-set! items-insert! items-append! items-remove! items-move!
        items-reset! items-revision]

@deftech{Items} are the data under a list, a tree or a grid: so many values, read by position. Rally
reads them through a generic interface, so a view can show data where it is kept (rally #137).

@defthing[gen:items any/c]{The interface. A vector, a treelist and a list follow it as they are. A
struct follows it by giving @racket[items-count] and @racket[items-ref]; one whose items change also
gives @racket[items-revision] and @racket[items-changes-since], and one that more may come to, @racket[items-arriving].

@examples[#:eval ev
(struct squares (n) #:methods gen:items
  [(define (items-count s) (squares-n s))
   (define (items-ref s i) (* i i))])
(items->list (squares 5))
(items-count (vector 'a 'b))]}
@defproc[(items? [v any/c]) boolean?]{}
@defproc[(items-count [xs items?]) exact-nonnegative-integer?]{How many items there are now.}
@defproc[(items-ref [xs items?] [i exact-nonnegative-integer?]) any/c]{The item at @racket[i].}
@defproc[(items->list [xs items?]) list?]{All of them.}
@defproc[(items-revision [xs items?]) (or/c #f signal?)]{@racket[#f] for items that never change.
Otherwise a signal of a number that goes up with each change, so that a view, or a computed signal,
that reads it follows the items.}
@defproc[(items-changes-since [xs items?] [revision exact-nonnegative-integer?])
         (or/c #f (listof items-change?))]{What happened after the revision @racket[revision], oldest
first; @racket['()] when nothing did, and @racket[#f] when it is more than can be told, so that the
items are to be read again. A view asks once a frame, however many changes there were.}
@defproc[(items-arriving [xs items?]) (or/c #f signal?)]{@racket[#f] when what there is, is all there is until somebody
changes it. Otherwise a signal of whether more may still come, as for @racket[arriving-items]. Items made with
@racket[items-filter], @racket[items-sort] and @racket[items-map] say what their source says. A list is
@racket['busy] to assistive technology while it is true.}
@defstruct*[items-change ([kind (or/c 'insert 'remove 'update 'move)] [at exact-nonnegative-integer?]
                          [count exact-nonnegative-integer?] [to (or/c #f exact-nonnegative-integer?)])]{
One change. @racket['insert]: @racket[count] items are now at @racket[at]. @racket['remove]:
@racket[count] items that were at @racket[at] are gone. @racket['update]: the @racket[count] items at
@racket[at] changed. @racket['move]: @racket[count] items that were at @racket[at] are now at
@racket[to], a position in the list without them.}

@defproc[(mutable-items [seq (or/c list? vector? treelist?) '()]) mutable-items?]{Items that change:
a list an application adds to, removes from and reorders, and that its views follow. Each change costs
the logarithm of the length. Like a signal, it belongs to the interface thread.

@examples[#:eval ev
(define m (mutable-items '(a b c)))
(items-insert! m 1 'x 'y)
(items-move! m 0 3)
(items->list m)
(items-changes-since m 0)]}
@defproc[(mutable-items? [v any/c]) boolean?]{}
@defproc[(mutable-items-treelist [m mutable-items?]) treelist?]{What @racket[m] holds now, as an
immutable treelist. It is made when it is asked for the first time after a change, which reads every item.}
@defproc[(items-insert! [m mutable-items?] [i exact-nonnegative-integer?] [item any/c] ...) void?]{Puts
the items at @racket[i].}
@defproc[(items-append! [m mutable-items?] [item any/c] ...) void?]{Puts the items at the end.}
@defproc[(items-remove! [m mutable-items?] [i exact-nonnegative-integer?] [count exact-nonnegative-integer? 1]) void?]{
Removes @racket[count] items from @racket[i].}
@defproc[(items-move! [m mutable-items?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]
                      [count exact-nonnegative-integer? 1]) void?]{Moves @racket[count] items from
@racket[from] to @racket[to], a position in the list without them. A view keeps the selection and its
place through a move, as it cannot through a removal and an insertion.}
@defproc[(items-set! [m mutable-items?] [i exact-nonnegative-integer?] [item any/c]) void?]{The item at
@racket[i] is now @racket[item].}
@defproc[(items-touch! [m mutable-items?] [i exact-nonnegative-integer?] [count exact-nonnegative-integer? 1]) void?]{
Says that the @racket[count] items at @racket[i] changed inside (a mutable value's field), so that
their rows are drawn again.}
@defproc[(items-reset! [m mutable-items?] [seq (or/c list? vector? treelist?)]) void?]{Replaces all
the items.}

@subsubsection{Items made from other items}
@stable[items-filter items-sort]
What other toolkits call a filter or sort model. Each of these gives @tech{items} that follow their source: it tells
its own changes from the source's, so a list over it keeps its selection and its place while the data is searched,
sorted or added to. Nothing is computed until something reads the result, and they chain (rally #255).

@defproc[(items-filter [keep? (or/c signal? (-> any/c any/c))] [xs items?]) items?]{The items of @racket[xs] that
@racket[keep?] says yes to. An insert asks @racket[keep?] of the new items only, and one that keeps none is no change;
an update that makes an item kept is an insert, and one that drops it a remove. @racket[keep?] may be a signal of a
procedure (the text of a search field, mapped): when it changes every item is asked once, and what left and what came
is told as removes and inserts, or, past 128 of them, as "read it all again". A list view then finds the reader's place
again from the rows that were in view: see @racket[list-view]. The selection, a key, is kept in either case. A @racket[keep?] that raises leaves the result to be made again at the next read.

@examples[#:eval ev
(define numbers (mutable-items '(1 2 3 4)))
(define evens (items-filter even? numbers))
(items->list evens)
(items-insert! numbers 0 6 7)
(items->list evens)
(items-changes-since evens 0)]}
@defproc[(items-sort [less? (or/c signal? (-> any/c any/c any/c))] [xs items?] [#:key key (-> any/c any/c) values])
         items?]{The items of @racket[xs] in the order of @racket[less?] on each one's @racket[(key item)]; equal ones
are in the source's order. An insert goes to its place by binary search, an update whose key changed is a move, and
a move in the source moves an item only among its equals. A change of more than 64 items at once is sorted again and
told as "read it all again". @racket[less?] may be a signal of a procedure (a column heading's order): when it
changes the items are sorted again.

@examples[#:eval ev
(define fruit (mutable-items '("pear" "apple")))
(define sorted (items-sort string<? fruit))
(items-append! fruit "fig")
(items->list sorted)
(items-changes-since sorted 0)]}
@defproc[(items-map [f (-> any/c any/c)] [xs items?]) items?]{@racket[(f item)] for each item of @racket[xs], applied
each time one is read. Its changes are the source's. Since two readings give two values, a list over it wants a
@racket[#:key] that is the same for both.

@examples[#:eval ev
(items->list (items-map add1 (vector 1 2 3)))]}
@defproc[(items-index-after [i exact-nonnegative-integer?] [change items-change?]) (or/c #f exact-nonnegative-integer?)]{
Where the item that was at @racket[i] is after @racket[change], or @racket[#f] when the change removed it. For the
author of a view or of items made from others, who is told several changes at once and reads the items as they are at
last.

@examples[#:eval ev
(items-index-after 5 (items-change 'insert 2 3 #f))
(items-index-after 5 (items-change 'remove 4 2 #f))]}

@subsection{Items that arrive over time}
@declare-exporting[rally]

A folder, a search or a server's answer comes a part at a time, and may never say how much is left. Arriving items are
@tech{items} that work on a thread of its own fills, so a list, a tree or a sorted list shows them as they come, and
the selection and the reader's place stay where they were.

@defproc[(arriving-items) arriving-items?]{Items with nothing in them yet.

@examples[#:eval ev
(define squares-found (arriving-items))
(define squares-list
  (list-view #:source (list-source squares-found) #:empty "None" #:empty-while-arriving "Looking…"))
(define squares-window (make-headless squares-list #:width 200 #:height 100 #:theme light-theme))
(items-fetch! squares-found (lambda (arrive!) (for ([i 5]) (arrive! (* i i)))))
(signal-peek (arriving-items-state squares-found))
(code:comment "a window's loop does this")
(let loop ()
  (when (signal-peek (items-arriving squares-found))
    (sleep 0.01)
    (headless-frame! squares-window)
    (loop)))
(items->list squares-found)]}
@defproc[(arriving-items? [v any/c]) boolean?]{}
@defproc[(items-fetch! [a arriving-items?] [work (-> (->* () #:rest list? void?) any)] [#:keep? keep? any/c #f]) void?]{
Runs @racket[(work arrive!)] on a thread of its own, which takes turns with the interface thread, and stops the fetch before
it. @racket[work] calls @racket[arrive!] with the items it has found, as often as it likes; what came since the window
last looked is one change. It must not touch elements or signals, and what it opened is closed when it ends.

The items there were go at once. With @racket[keep?] they stay until the work is done, and what came then takes their
place, as for a refresh; if the work fails they stay.}
@defproc[(items-fetch-stop! [a arriving-items?]) void?]{Stops the fetch that runs, if one does: its thread ends, and the
ports and processes it opened are closed. What had come stays, and nothing more comes.}
@defproc[(arriving-items-state [a arriving-items?]) signal?]{A signal of @racket['idle] before the first fetch,
@racket['arriving], @racket['done], @racket['stopped], or the exception that the work raised.}
@defproc[(fetch-while-attached! [el element?] [a arriving-items?] [input signal?]
                                [work (-> any/c (->* () #:rest list? void?) any)] [#:keep? keep? any/c #f]) element?]{
Fetches @racket[(work i arrive!)] for the value @racket[i] of @racket[input] while @racket[el] is in a window: again when
@racket[input] changes, as with a search's text, and stopped when @racket[el] leaves. When @racket[el] comes back, it is
fetched again only if it was not all there. Gives @racket[el]. Where several views show the same items, call
@racket[items-fetch!] from the program instead.}

@subsection{Grids}
@declare-exporting[rally/grid]
@defmodule[rally/grid #:no-declare]

@constructor-entry[(rally/private/elements/grid-view grid-view) ()
                   element?]{A spreadsheet's grid over a @tech{grid source}, virtualized in both
directions: only the rows and columns on screen are read, drawn or given to assistive technology,
so a million rows cost what thirty do. Column letters run across the top and row numbers down the
side; @racket[frozen-rows] rows stay at the top and @racket[frozen-columns] columns at the left. Dragging a heading's right edge resizes a column;
a double click there fits it. When the rows or the columns do not all fit there is a scroll bar down the right (the
left when the @racket[#:direction] is @racket['rtl]) or along the bottom, in a strip of its own beside the cells: drag its thumb to any row or column of a long table, or
press beside the thumb to go a view at a time. The grid scrolls by pixels, so the first row and column in
view may show in part; the keys bring the active cell fully into view.

The selection is a rectangle with an active cell. Arrows move and Shift-arrows extend; the
shortcut modifier with an arrow goes to the edge of the data; Home, End, Page Up, Page Down, Tab
and the shortcut modifier with A select as in a spreadsheet. Return edits the active cell keeping
its text, and typing (or an input method) edits it replacing its text, in an editor over the cell.
While editing, words are what @racket[words] says, as in a @racket[text-view]; Return and Tab commit and move, the shortcut modifier with Return commits to every
selected cell, Alt-Return breaks the line and Escape cancels. The editor's selected text can be dragged to another
place in it, or out of it, and text dropped on the editor goes in there; a cell that is not being edited takes none. Delete reports the selection to
@racket[on-clear].

The grid changes no data: an edit is a @racket[cell-edit] handed to @racket[on-edit], which
updates the application's model and changes the source's @racket[#:revision] signal, which the grid
follows while it is in a window. An edit whose cell went from under it, because the rows changed, ends
without writing anything. The grid takes no notice of what @racket[on-edit] answers: a text is refused with @racket[check-edit]. When an edit ends,
@racket[on-edit] is called first, and then @racket[on-draft] with @racket[#f]. A heading that is pressed selects its column, unless
the grid has an @racket[on-sort]. The selection is a place and not a row: after a sort it is on whatever is there now, so select the
row again that the person had. With no
@racket[on-edit] the grid is read-only. A key the grid does not use goes to @racket[on-key] (an
application's keymap), which answers whether it used it.

With @racket[on-column-move], columns that are selected whole can be dragged by a heading to between two others. It is called with
the first and the last of them and the column they go before, which is one past the last column at the end, and moves them in the
application's data. The grid's own column widths and selection follow, unless it answers @racket[#f], which refuses the move. An
application that binds @racket[column-widths] to a signal moves those itself.

Copy, from a menu or with the shortcut modifier and C, puts the selected cells on the clipboard as text (rally #409): a line for each
row and a tab between its cells, out of view or not, as spreadsheets take them. A cell with a tab, a line break or a quotation mark at its start
is put in quotation marks. A merged cell gives its text once, in its first cell's place. The cells
are on the clipboard as an HTML table too, with their fills, letters, lines, alignment, indents and merged cells,
which word processors and spreadsheets take. Colors are those of the theme in use, and a text that is the theme's own color is left to where it is pasted.
More than 20,000 cells go as text only. @racket[copy] changes all of that: a procedure is given the
selected @racket[grid-range] and gives a string, a @racket[clip] of several forms, or @racket[#f] to copy nothing; @racket[#f] leaves
Copy to the application. While a cell is edited, Copy is the editor's. Cut and Paste are the application's: only it knows what a cell
may hold.

Given @racket[on-sort], a press on a heading asks for the rows in that column's order, as in a list with columns, and selects nothing; with Shift it
selects the column. @racket[sorted] says which column has the mark, and which way. Up from the first row goes to the headings, where Return or
Space sorts, and so does a screen reader's press. The application sorts, and keeps the selection on the row that it was on; @racket[record-table] does both.

@racket[check-edit] is asked what is wrong with a typed text before it is an edit: given the row, the column and the text, it answers in words, or
@racket[#f]. The editor then stays open with the text, the words show beside it, and a screen reader says them; Escape gives up. Where one text goes into several
cells it is asked for each. @racket[choices] gives the texts one of which a cell may be, or @racket[#f] for a cell that takes any: editing such a cell
opens them as a menu.

@racket[column-menu] is asked for a heading's menu: a list of @tech{actions}, a @racket[menu], or @racket[#f] for none, given the
column. A right press on the heading opens it, and so do the Menu key and Shift-F10 while the column is selected whole. A press on
one of several selected columns leaves them selected, so that an action can be for all of them.

With @racket[on-row-add] there is a line for a new row under the last. It is called with the column and the text when text is typed
there, and adds the row to the application's data. In @racket[grid-view-selection] that line is one past the source's last row. It is
only ever selected alone, and the source is never asked for it.
@racketblock[
(grid-view #:source source
           #:on-edit put-text!
           #:on-column-move (lambda (first last before) (move-columns! first last before))
           #:column-menu (lambda (column)
                           (list (action 'sort "Sort" #:run (lambda () (sort-by! column)))
                                 (action 'delete "Delete Column" #:run (lambda () (delete-column! column)))))
           #:on-row-add (lambda (column text) (add-row! column text)))]

@examples[#:eval ev
(define cells (vector (vector "Name" "Age") (vector "Ada" "36") (vector "Grace" "85")))
(define g
  (grid-view #:source (grid-source #:rows (lambda () (vector-length cells))
                                   #:columns (lambda () 2)
                                   #:cell (lambda (r c) (vector-ref (vector-ref cells r) c)))
             #:on-edit (lambda (e)
                         (for ([rc (grid-range-cells (cell-edit-range e))])
                           (vector-set! (vector-ref cells (car rc)) (cdr rc) (cell-edit-text e))))))
(define h (make-headless g #:theme light-theme))
(root-focus! (headless-root h) g)
(void (headless-key! h 'down) (headless-key! h #\B) (headless-key! h 'enter))
(vector-ref cells 1)
(grid-view-selection g)]}
@defproc[(grid-view? [v any/c]) boolean?]{}
@defproc[(grid-view-selection [g grid-view?]) (or/c #f grid-selection?)]{The selection, inside the
table as it is now.}
@defproc[(grid-view-active-cell [g grid-view?]) (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]{The
cell typing would edit, as @racket[(cons row column)].}
@defproc[(grid-view-editing? [g grid-view?]) boolean?]{}
@defproc[(grid-view-draft [g grid-view?]) (or/c #f string?)]{The cell editor's text, while editing.}
@defproc[(grid-view-begin-edit! [g grid-view?] [text (or/c #f string?) #f]) boolean?]{Edits the active
cell, starting from @racket[text] or, without it, from the cell's own (@racket[grid-source-cell-edit-text]); @racket[#f] when it cannot be edited.}
@defproc[(grid-view-set-draft! [g grid-view?] [text string?]) boolean?]{Sets the editor's text,
starting an edit if there is none: how a cell bar types into the cell.}
@defproc[(grid-view-commit! [g grid-view?] [#:all? all? boolean? #f]) void?]{Ends the edit and
reports it, to the cell it began in or, with @racket[all?], to every selected cell.}
@defproc[(grid-view-cancel-edit! [g grid-view?]) void?]{}
@defproc[(grid-view-scroll-to! [g grid-view?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) void?]{}
@defproc[(grid-view-select! [g grid-view?] [key any/c]) boolean?]{Selects the cell or row a key
names, @racket['(cell row column)] or @racket['(row row)], and scrolls to it; @racket[#f] when there is none.}
@defproc[(grid-view-top [g grid-view?]) exact-nonnegative-integer?]{The first scrolling row in view, whole or in part.}
@defproc[(grid-view-left [g grid-view?]) exact-nonnegative-integer?]{The first column in view, whole or in part.}
@defproc[(grid-view-visible-rows [g grid-view?]) exact-positive-integer?]{}
@defproc[(grid-view-column-width [g grid-view?] [column exact-nonnegative-integer?]) (>/c 0)]{}
@defproc[(grid-view-cell-rect [g grid-view?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?])
         (or/c #f rect?)]{The cell's rectangle in the grid, or @racket[#f] when it is not in view. For a merged cell it is all of
it, whichever of its cells is asked for.}
@defproc[(grid-view-selected-range [g grid-view?]) (or/c #f grid-range?)]{The cells that are selected: the rectangle of
@racket[grid-view-selection], grown until it cuts no merged cell. It is what @racket[#:on-clear] and an edit of all selected
cells are given.}

@defproc[(grid-drop [#:over over (-> drop-event? grid-place/c (or/c #f drop-action/c))]
                    [#:on-drop on-drop (-> drop-event? drop-action/c grid-place/c any)])
         grid-drop?]{What a grid takes when something is dropped on it: its @racket[#:drop-cells] (rally #278). @racket[over] is
asked, as a drag moves over the grid, whether it may go to a place, and answers the action or @racket[#f]; @racket[on-drop] hears
where it was dropped and changes the application's data, as @racket[#:on-edit]'s procedure does. Over the cells the cell is asked
first, then the nearer line between two rows, then the one between two columns; over the headings and past the last row or
column only the lines are. The grid frames the cells, or draws the line, where the drop would go. While a cell is being edited,
only its text takes a drop.

What a grid drags is its @racket[#:drag-cells]: a procedure from what is dragged and its @racket[grid-range] to a
@racket[drag], or @racket[#f] for nothing. A press that moves in a grid selects a range, so a drag begins on the edge of the
selected range, where the first argument is @racket['cells], or on the heading of rows or columns that are selected whole, where
it is @racket['rows] or @racket['columns]. A range dragged by its edge within its grid keeps its place under the pointer: the cell
that @racket[over] and @racket[on-drop] hear is where its first cell would go.

@racketblock[
(grid-view #:source source
           #:drag-cells (lambda (what range) (and (eq? what 'rows) (drag (drag-data #:value range) #:actions '(move))))
           #:drop-cells (grid-drop #:over (lambda (e place) (and (eq? (car place) 'before-row) 'move))
                                   #:on-drop (lambda (e action place)
                                               (move-rows! (drag-data-value (drop-event-data e)) (cadr place)))))]}
@defproc[(grid-drop? [v any/c]) boolean?]{Whether @racket[v] is what @racket[grid-drop] makes.}
@defthing[grid-place/c flat-contract?]{Where a drop on a grid goes: @racket[(list 'cell _row _column)],
@racket[(list 'before-row _row)] or @racket[(list 'before-column _column)]. The last two may be one past the last row or column.}

@subsection[#:tag "grid-cells"]{Styles, heights and merged cells}
@declare-exporting[rally/grid]

A spreadsheet's cells may differ in how they look, its rows in height, and several cells may be one (rally #105). Each of the
three is given by itself, and a grid that uses none is drawn as before.

@bold{Styles.} A source's @racket[#:cell-style] gives a cell's @racket[cell-style], or @racket[#f]. It adds to the look of the
cell's kind. Left, middle and right are the source's @racket[#:align]. A selected cell with a fill keeps it under a tint of the
selection. With @racket[#:overflow?] and without @racket[#:wrap?], text that does not fit runs over empty neighbours in the
direction of the alignment, up to the next cell with content, and the grid lines under it are not drawn; the cell stays one cell.
A centered text stays over the middle of its cell where there is room on both sides. A merged cell, one whose text is still to come and
the one being edited count as cells with content, and a merged cell's own text stays in it. The text goes on past the edge of the frozen columns, and into
view from a cell that has scrolled out of it, up to 100 columns away. With @racket[#:border] a
@racket[cell-border] gives each edge a @racket[cell-line], or none. A line's width, when it is @racket[#f], is the theme's
@racket['border-width]; its colour, when it is @racket[#f], is the theme's @racket['text], which tells it from the grid's own lines. Two neighbours that name their
shared edge: the wider line shows, and if they are as wide the one above or to the left. A line one pixel wide takes the place of
the grid line, a wider one goes over the edge to both sides, and at the table's own top and left it is inside. A merged cell takes the border of
its range. A @racket['double] line is two with a gap between them, which shows the ground of the cells and goes on around a corner; of two lines
as wide the double one shows.

With @racket[#:indent] the text starts that much further in from the side it is aligned to; a centered one has no indent. A number that is cut off reads
as another number, so with @racket[#:whole?] a text that does not fit in one line is not shown in part: the cell is filled with @litchar{#} instead, until
its column is wide enough. What is copied, edited and told to a screen reader is the text itself. With @racket[#:mark] a cell has a small triangle in its
upper corner at the end of the row, as one with a comment has. The mark's text is shown when the pointer rests on the cell, and a
screen reader says it after the cell's own.

@bold{Drawings.} A source's @racket[#:cell-drawing] gives a @racket[cell-drawing] for a cell that the program draws in, such as a bar behind a
number or a small chart, and @racket[#f] for the others (rally #639). Its procedure is called as a @racket[canvas]'s is: with the surface, the cell's
width and height and its look, whose @racket['foreground] is the ink that the text has there, also in a selected cell. It draws in the cell's own
coordinates over the cell's ground and under its text, and what goes past the cell's edge is cut off. A merged cell's drawing has all of its range. It is called when the
grid is drawn again, for each such cell in view, so it should do little and read what was worked out before.

Give the cell a text that says what the drawing shows. The text is what is copied, edited and told to a screen reader. With
@racket[#:text? #f] it isn't drawn, and it makes no row higher and no column wider. A text of a neighbour doesn't run over a cell with a drawing.
If the procedure fails, nothing of its drawing is left and the text shows.

@racketblock[
(define (bar part)                       (code:comment "part: 0 to 1")
  (cell-drawing (lambda (g w h look)
                  (fill-rect! g (theme-color (current-theme) 'match) 2 2 (* part (- w 5)) (- h 5)))))
(grid-source #:rows (lambda () (vector-length parts)) #:columns (lambda () 1)
             #:cell (lambda (r c) (format "~a%" (round (* 100 (vector-ref parts r)))))
             #:cell-drawing (lambda (r c) (bar (vector-ref parts r))))]

@bold{Heights.} A grid's @racket[#:row-height] is a number for every row, @racket['content], or a procedure that is given a row
and gives a number, @racket['content] or @racket[#f] for a usual row. A @racket['content] row is as high as the highest text of
its cells with a style, wrapped where the style wraps, and at least a usual row. It is measured when it comes into view, which asks for the style
of every cell in it, and again when the data or a column's width changed. Only rows in view, or passed on the way, are
asked their height, however many there are. The procedure is asked again when the source's @racket[#:revision] changed.

With @racket[#:on-row-resize], a row's lower edge can be dragged in the row numbers. It is called with the row and its new height,
which the application keeps and @racket[#:row-height] then gives. A double click on the edge calls it with the height that fits.

With @racket[#:on-scroll] the grid tells which cells are in view when they are others than before: it is called with a @racket[grid-range]
of those beside the frozen rows and columns, or with @racket[#f] when there are none. A program that loads its cells when they are needed does it there.

@bold{Merged cells.} A source's @racket[#:merges] is given a range and gives the merged ranges that touch it; it may give others
too, and no two overlap. The top left cell stands for all of a merged range: its text, kind and style are what is seen, and a click, an edit
or an arrow anywhere in it is on that cell. An arrow leaves it on the far side, in the row or column it came by. A selection
grows until it cuts no merged cell. A merged cell over the edge of the frozen rows or columns is drawn in each part. Text in the middle of
a merged cell that goes more than 200 rows beyond the view may shift as the grid scrolls, because rows further away are taken
to be of the usual height.

An edit of several cells must not leave a value under a merged cell, where nobody sees it. So an application puts the text in
the cells that @racket[grid-source-edit-cells] gives, not in all of the edit's range:

@racketblock[
(define plan
  (grid-source #:rows (lambda () 100000) #:columns (lambda () 8)
               #:cell (lambda (r c) (hash-ref texts (cons r c) ""))
               #:cell-style (lambda (r c) (and (= r 0) (cell-style #:text (text-style #:weight 'bold) #:fill 'match)))
               #:merges (lambda (range) (list (grid-range 0 0 0 4)))
               #:revision changed))
(grid-view #:source plan
           #:row-height (lambda (r) (hash-ref heights r 'content))
           #:on-row-resize (lambda (r height) (hash-set! heights r height))
           #:on-edit (lambda (edit)
                       (for ([at (in-list (grid-source-edit-cells plan edit))])
                         (hash-set! texts at (cell-edit-text edit)))
                       (signal-update! changed add1)))]

To assistive technology a merged cell is one cell, at its first row and column. How many rows and columns it covers is in the
accessibility tree (@racket[vnode]) and in the cell's description, which a screen reader says after its text: "Merged cell, 2 × 3", rows first.

@defproc[(cell-style [#:text text text-style? plain-text-style] [#:fill fill (or/c #f symbol? color/c) #f]
                     [#:wrap? wrap? boolean? #f] [#:vertical-align vertical-align (or/c 'top 'center 'bottom) 'center]
                     [#:overflow? overflow? boolean? #f] [#:border border (or/c #f cell-border?) #f]
                     [#:indent indent (and/c rational? (>=/c 0)) 0] [#:whole? whole? boolean? #f] [#:mark mark (or/c #f cell-mark?) #f])
         cell-style?]{How a cell looks. @racket[text] has the weight, slant, colour, size and lines of its text. A colour is a role
of the theme's, such as @racket['match], or a colour, which is the same in every theme: give the text a colour too where the fill has one.
@racket[wrap?] breaks the text into lines in the column's width. @racket[overflow?] lets text that does not wrap run over
empty neighbours. @racket[border] is the lines of its edges. @racket[indent] is room before the text, @racket[whole?] shows a text that does not fit as
@litchar{#}, and @racket[mark] is a mark in the cell's corner. All that is in a style is symbols, numbers, strings,
booleans and colours, so an application can store it, and two that say the same are @racket[equal?].
@examples[#:eval ev
(equal? (cell-style #:fill "#ffeeaa" #:wrap? #t) (cell-style #:wrap? #t #:fill "#ffeeaa"))]}
@defproc[(cell-style? [v any/c]) boolean?]{}
@deftogether[(@defproc[(cell-style-text [s cell-style?]) text-style?]
              @defproc[(cell-style-fill [s cell-style?]) (or/c #f symbol? color/c)]
              @defproc[(cell-style-wrap? [s cell-style?]) boolean?]
              @defproc[(cell-style-vertical-align [s cell-style?]) (or/c 'top 'center 'bottom)]
              @defproc[(cell-style-overflow? [s cell-style?]) boolean?]
              @defproc[(cell-style-border [s cell-style?]) (or/c #f cell-border?)]
              @defproc[(cell-style-indent [s cell-style?]) (and/c rational? (>=/c 0))]
              @defproc[(cell-style-whole? [s cell-style?]) boolean?]
              @defproc[(cell-style-mark [s cell-style?]) (or/c #f cell-mark?)])]{What it was made of.}
@defproc[(cell-drawing [draw (-> gfx? real? real? hash? any)] [#:text? text? boolean? #t]) cell-drawing?]{What a program draws in a cell.
@racket[draw] is given the surface, the cell's width and height, and its look. @racket[text?] is whether the cell's text is drawn over it.}
@defproc[(cell-drawing? [v any/c]) boolean?]{}
@deftogether[(@defproc[(cell-drawing-draw [d cell-drawing?]) (-> gfx? real? real? hash? any)]
              @defproc[(cell-drawing-text? [d cell-drawing?]) boolean?])]{What it was made of.}
@defproc[(cell-mark [text string?] [#:color color (or/c #f symbol? color/c) #f]) cell-mark?]{A mark in a cell's corner, with what it says. @racket[color]
of @racket[#f] is the theme's @racket['accent].}
@defproc[(cell-mark? [v any/c]) boolean?]{}
@deftogether[(@defproc[(cell-mark-text [m cell-mark?]) string?]
              @defproc[(cell-mark-color [m cell-mark?]) (or/c #f symbol? color/c)])]{What it was made of.}
@defproc[(cell-line [#:width width (or/c #f (and/c real? positive?)) #f]
                    [#:color color (or/c #f symbol? color/c) #f]
                    [#:kind kind (or/c 'solid 'double 'dashed 'dotted) 'solid])
         cell-line?]{One edge of a cell. @racket[width] of @racket[#f] is the theme's @racket['border-width]; @racket[color]
of @racket[#f] is the theme's @racket['text]. The width of a double line is that of both with their gap, 3 pixels at least.}
@defproc[(cell-line? [v any/c]) boolean?]{}
@deftogether[(@defproc[(cell-line-width [ln cell-line?]) (or/c #f (and/c real? positive?))]
              @defproc[(cell-line-color [ln cell-line?]) (or/c #f symbol? color/c)]
              @defproc[(cell-line-kind [ln cell-line?]) (or/c 'solid 'double 'dashed 'dotted)])]{What it was made of.}
@defproc[(cell-border [#:top top (or/c #f cell-line?) #f] [#:right right (or/c #f cell-line?) #f]
                      [#:bottom bottom (or/c #f cell-line?) #f] [#:left left (or/c #f cell-line?) #f])
         cell-border?]{The four edges of a cell, each a line or none.}
@defproc[(cell-border? [v any/c]) boolean?]{}
@deftogether[(@defproc[(cell-border-top [b cell-border?]) (or/c #f cell-line?)]
              @defproc[(cell-border-right [b cell-border?]) (or/c #f cell-line?)]
              @defproc[(cell-border-bottom [b cell-border?]) (or/c #f cell-line?)]
              @defproc[(cell-border-left [b cell-border?]) (or/c #f cell-line?)])]{What it was made of.}
@defproc[(grid-source-cell-style [s grid-source?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) (or/c #f cell-style?)]{}
@defproc[(grid-source-cell-drawing [s grid-source?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) (or/c #f cell-drawing?)]{}
@defproc[(grid-source-loading? [s grid-source?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) boolean?]{Whether the cell's text is still to come.}
@defproc[(grid-source-merges? [s grid-source?]) boolean?]{Whether it has a @racket[#:merges].}
@defproc[(grid-source-merges [s grid-source?] [range grid-range?]) (listof grid-range?)]{What the source's @racket[#:merges] gives.}
@defproc[(grid-source-merged-at [s grid-source?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) (or/c #f grid-range?)]{The merged range that a cell is in.}
@defproc[(grid-source-whole-range [s grid-source?] [range grid-range?]) grid-range?]{@racket[range], grown until it cuts no merged range.}
@defproc[(grid-source-edit-cells [s grid-source?] [edit cell-edit?]) (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]{The
cells, as @racket[(cons _row _column)], that an edit puts its text in: those of its range that no merged cell covers.
@examples[#:eval ev
(define titled
  (grid-source #:rows (lambda () 3) #:columns (lambda () 2) #:cell (lambda (r c) "")
               #:merges (lambda (range) (list (grid-range 0 0 0 1)))))
(grid-source-edit-cells titled (cell-edit (grid-range 0 0 1 1) "x"))]}

@subsection{Grid sources}
@declare-exporting[rally/grid]

A @deftech{grid source} says what the cells are, reading the application's data as it is; the view
keeps the scroll, the selection and the column widths. A source whose data changes says so as items do
(@racket[items-revision]): its @racket[#:revision] is a signal whose value changes when the data did, and
every grid over the source reads the cells in view again (rally #110). The value is a number that goes up,
after an undo too, so that a later version can tell a view what changed since the number it saw.

A grid is positional: a cell is a row and a column, and a selection stays at its indexes when rows come
and go, as in a spreadsheet. So a grid source has no keys. Rows that are records, with a selection that
follows its record, are a @racket[list-view]'s with @racket[#:columns].
@defproc[(grid-source [#:rows rows (-> exact-nonnegative-integer?)]
                      [#:columns columns (-> exact-nonnegative-integer?)]
                      [#:cell cell (-> exact-nonnegative-integer? exact-nonnegative-integer? string?)]
                      [#:cell-edit-text cell-edit-text (or/c #f (-> exact-nonnegative-integer? exact-nonnegative-integer? string?)) #f]
                      [#:column-label column-label (-> exact-nonnegative-integer? string?) column-letters]
                      [#:row-label row-label (-> exact-nonnegative-integer? string?) (lambda (r) (number->string (add1 r)))]
                      [#:cell-kind cell-kind (-> exact-nonnegative-integer? exact-nonnegative-integer? (or/c 'plain 'header 'row-header 'section)) (const 'plain)]
                      [#:align align (-> exact-nonnegative-integer? exact-nonnegative-integer? (or/c 'start 'center 'end)) (const 'start)]
                      [#:editable? editable? (-> exact-nonnegative-integer? exact-nonnegative-integer? any/c) (const #t)]
                      [#:presents presents (-> exact-nonnegative-integer? exact-nonnegative-integer? any/c) (const #f)]
                      [#:cell-style cell-style (or/c #f (-> exact-nonnegative-integer? exact-nonnegative-integer? (or/c #f cell-style?))) #f]
                      [#:cell-drawing cell-drawing (or/c #f (-> exact-nonnegative-integer? exact-nonnegative-integer? (or/c #f cell-drawing?))) #f]
                      [#:merges merges (or/c #f (-> grid-range? (listof grid-range?))) #f]
                      [#:loading? loading? (or/c #f (-> exact-nonnegative-integer? exact-nonnegative-integer? any/c)) #f]
                      [#:revision revision (or/c #f signal?) #f])
         grid-source?]{A cell's kind is @racket['plain], @racket['header] (drawn in a medium weight),
@racket['row-header] (shaded) or @racket['section] (a band). @racket[revision] is @racket[#f] for data
that never changes. An edit of a cell starts from the text it shows, or from what @racket[cell-edit-text] gives: a date shown long and typed
short, a number shown rounded and edited in full. The bar of a @racket[data-grid] shows that text too. What an edit puts in the cell is the
program's to read. What @racket[cell-style], @racket[cell-drawing] and @racket[merges] say is in @secref["grid-cells"].
@racket[loading?] says that a cell's text is still to come, which assistive technology is told; what is shown meanwhile is what @racket[cell] gives.
@examples[#:eval ev
(define sales (make-hash '(((0 . 0) . "12"))))
(define sales-changed (signal 0))
(define sales-source
  (grid-source #:rows (lambda () 3) #:columns (lambda () 2)
               #:cell (lambda (r c) (hash-ref sales (cons r c) ""))
               #:revision sales-changed))
(hash-set! sales '(1 . 0) "30")
(signal-update! sales-changed add1)
(grid-source-cell sales-source 1 0)]}
@defproc[(items-grid-source [items items?]
                            [#:columns columns (or/c exact-nonnegative-integer? (-> exact-nonnegative-integer?))]
                            [#:cell cell (-> any/c exact-nonnegative-integer? string?)]
                            [#:cell-edit-text cell-edit-text (or/c #f (-> any/c exact-nonnegative-integer? string?)) #f]
                            [#:column-label column-label (-> exact-nonnegative-integer? string?) column-letters]
                            [#:row-label row-label (-> exact-nonnegative-integer? string?) (lambda (r) (number->string (add1 r)))]
                            [#:cell-kind cell-kind (-> any/c exact-nonnegative-integer? (or/c 'plain 'header 'row-header 'section)) (const 'plain)]
                            [#:align align (-> any/c exact-nonnegative-integer? (or/c 'start 'center 'end)) (const 'start)]
                            [#:editable? editable? (-> any/c exact-nonnegative-integer? any/c) (const #t)]
                            [#:presents presents (-> any/c exact-nonnegative-integer? any/c) (const #f)]
                            [#:cell-style cell-style (or/c #f (-> any/c exact-nonnegative-integer? (or/c #f cell-style?))) #f]
                            [#:cell-drawing cell-drawing (or/c #f (-> any/c exact-nonnegative-integer? (or/c #f cell-drawing?))) #f]
                            [#:merges merges (or/c #f (-> grid-range? (listof grid-range?))) #f])
         grid-source?]{A source whose rows are @racket[items]: a @racket[mutable-items], an
@racket[items-filter], an @racket[items-sort] or any other. Its revision is the items', so a grid over it
follows them. @racket[cell] and the other procedures of a cell take the row's item and the column. The
selection stays at its indexes when the items are sorted or filtered, as in any grid.
@examples[#:eval ev
(define people (mutable-items (list (vector "Grace" "85") (vector "Ada" "36"))))
(define by-name (items-sort (lambda (a b) (string<? (vector-ref a 0) (vector-ref b 0))) people))
(define people-source (items-grid-source by-name #:columns 2 #:cell vector-ref))
(grid-source-cell people-source 0 0)
(items-append! people (vector "Alan" "41"))
(list (grid-source-rows people-source) (grid-source-cell people-source 0 0))]}
@defproc[(grid-source-revision [s grid-source?]) (or/c #f signal?)]{The signal that changes when the
source's data did, or @racket[#f].}
@defproc[(vector-grid-source [rows (or/c vector? list?)] [#:header-rows header-rows exact-nonnegative-integer? 0])
         grid-source?]{A source over rows of strings; a short row reads as empty cells.
@examples[#:eval ev
(define s (vector-grid-source '(("a" "b") ("c"))))
(list (grid-source-rows s) (grid-source-columns s) (grid-source-cell s 1 1))]}
@defproc[(grid-source? [v any/c]) boolean?]{}
@defproc[(grid-source-rows [s grid-source?]) exact-nonnegative-integer?]{}
@defproc[(grid-source-columns [s grid-source?]) exact-nonnegative-integer?]{}
@defproc[(grid-source-cell [s grid-source?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) string?]{}
@defproc[(grid-source-cell-edit-text [s grid-source?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) string?]{What an edit
of the cell starts from: the text it shows, unless the source says another.}
@defproc[(grid-source-column-label [s grid-source?] [column exact-nonnegative-integer?]) string?]{}
@defproc[(grid-source-row-label [s grid-source?] [row exact-nonnegative-integer?]) string?]{}
@defproc[(grid-source-cell-kind [s grid-source?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) (or/c 'plain 'header 'row-header 'section)]{}
@defproc[(grid-source-align [s grid-source?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) (or/c 'start 'center 'end)]{}
@defproc[(grid-source-editable? [s grid-source?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) boolean?]{}
@defproc[(grid-source-presents [s grid-source?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) any/c]{}
@defproc[(column-letters [i exact-nonnegative-integer?]) string?]{A spreadsheet's name for column @racket[i].
@examples[#:eval ev (map column-letters '(0 25 26 701 702))]}
@defstruct*[grid-range ([top exact-nonnegative-integer?] [left exact-nonnegative-integer?]
                        [bottom exact-nonnegative-integer?] [right exact-nonnegative-integer?])]{Cells
from @racket[top] to @racket[bottom] and @racket[left] to @racket[right], inclusive. A range whose top
is past its bottom, or its left past its right, is refused where it is made; so is a selection or a range
with an index that is not a natural number, and an edit whose text is not a string.
@examples[#:eval ev (eval:error (grid-range 3 0 1 0))]}
@defstruct*[grid-selection ([row exact-nonnegative-integer?] [column exact-nonnegative-integer?]
                            [end-row exact-nonnegative-integer?] [end-column exact-nonnegative-integer?])]{The
active cell (@racket[row], @racket[column]), which typing edits and Shift-arrows keep, and the
corner the Shift-arrows move. The selection is the rectangle they span.}
@defstruct*[cell-edit ([range grid-range?] [text string?])]{What an edit asks: put @racket[text] in
every cell of @racket[range], but for those that a merged cell covers: @racket[grid-source-edit-cells] gives the ones it is for.}
@defproc[(cell-selection [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) grid-selection?]{One cell.}
@defproc[(grid-selection-range [s grid-selection?]) grid-range?]{
@examples[#:eval ev (grid-selection-range (grid-selection 3 4 1 6))]}
@defproc[(grid-selection-contains? [s grid-selection?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) boolean?]{}
@defproc[(grid-selection-single? [s grid-selection?]) boolean?]{}
@defproc[(grid-selection-clamp [s grid-selection?] [rows exact-nonnegative-integer?] [columns exact-nonnegative-integer?])
         (or/c #f grid-selection?)]{The part of @racket[s] inside a table of that size.}
@defproc[(grid-range-contains? [r grid-range?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?]) boolean?]{}
@defproc[(grid-range-count [r grid-range?]) exact-positive-integer?]{}
@defproc[(grid-range-cells [r grid-range?]) (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]{Row by row.}

@subsection{Views of a signal}
@declare-exporting[rally]
@stable[signal-view keyed-view]

@constructor-entry[(rally/private/elements/signal-view signal-view) ([value signal?] [make (-> any/c (or/c element? inputs?))])
                   signal-view?]{
The element that @racket[make] returns for the signal's value, made again when the value changes.
With @racket[keep?], each element made is kept by its value, so switching back shows the same one,
with its scrolling and selection. When @racket[make] returns @tech{inputs} and @racket[keep?] is
@racket[#f], the child stays and changes only where they differ. Accepts @seclink["common-properties"]{every common property}.}
@defproc[(keyed-view [items signal?] [make (-> any/c (or/c element? inputs?))] [#:key key (-> any/c any/c)]
                     [#:orientation orientation (or/c 'vertical 'horizontal) 'vertical]) element?]{
One element for each item of a list a signal holds, in a @racket[column] or a @racket[row], whose
keywords it accepts. An item whose @racket[key] stays keeps its element and that element's state;
two items with one key are an error. When @racket[make] returns @tech{inputs}, an item that changed
under its key updates its element.}
@defproc[(signal-view? [v any/c]) boolean?]{}
@defproc[(signal-view-child [v signal-view?]) element?]{The child shown now.}

@examples[#:eval ev
(define files (signal '("a.txt" "b.txt")))
(define shown (keyed-view files text #:key values #:gap 2))
(define h (make-headless shown #:theme light-theme))
(define kept (cadr (element-children shown)))
(signal-set! files '("b.txt" "c.txt"))
(eq? kept (car (element-children shown)))]

@subsection{Controls}
@declare-exporting[rally]

Controls are functions over the primitives. Each accepts every keyword of the primitive it is
built on: a @racket[text-area] those of a @racket[text-view], such as @racket[#:decorations].

@subsection[#:tag "simple-controls"]{Checkboxes, switches and radio buttons}
@declare-exporting[rally]
@stable[checkbox switch radio-group]

@constructor-entry[(rally/private/controls/simple checkbox) ([content (or/c string? signal? element?)])
                   element?]{A toggle button with a check mark;
see @racket[button] for @racket[#:checked?] and @racket[#:on-change].}
@defproc[(checkbox? [v any/c]) boolean?]{}

@constructor-entry[(rally/private/controls/simple switch) ([content (or/c string? signal? element?)])
                   element?]{A setting that is on or off as soon as it is turned. It works as a @racket[checkbox] does and
reads as a switch; a checkbox suits a choice that waits for a button such as Save.}
@defproc[(switch? [v any/c]) boolean?]{}

@constructor-entry[(rally/private/controls/simple radio-group) ([choices list?])
                   element?]{A few choices, all in view, of which one is chosen; @racket[choice] is for more. It is a
@racket[stack] and one stop in the Tab order, at the chosen one, where the arrow keys choose.
The choices are any values, and @racket[#:label] says what each is shown as. @racket[#:selected] is one of them or a signal of one,
compared by @racket[equal?]; a value that is none of them, such as @racket[#f], shows as nothing chosen, and the first is chosen when it is not given.
@racket[#:on-change] gets the value chosen. Give it a @racket[#:name].}

@examples[#:eval ev #:label #f
(define chosen-size (signal 12))
(define (size-name points) (format "~a points" points))
(define sizes (radio-group '(10 12 14) #:label size-name #:name "Size" #:selected chosen-size
                           #:on-change (lambda (points) (signal-set! chosen-size points))))
(radio-group-selected sizes)]
@deftogether[(@defproc[(radio-group? [v any/c]) boolean?]
              @defproc[(radio-group-selected [g radio-group?]) any/c])]{The last is the value chosen.}

@subsubsection[#:style 'unnumbered]{Checkboxes, switches and radio buttons, from @racketmodname[rally/element]}
@declare-exporting[rally/element]

@defproc[(draw-check-mark! [g gfx?] [w real?] [h real?] [look (and/c hash? immutable?)] [#:checked? checked? any/c]
                           [#:mark mark (and/c hash? immutable?) look]) any]{The
painter of its box and, in the look @racket[mark], the check in it.}

@deftogether[(@defproc[(draw-switch-mark! [g gfx?] [w real?] [h real?] [look (and/c hash? immutable?)] [#:on on real?] [#:from-end? from-end? any/c]
                                          [#:mark mark (and/c hash? immutable?) look]) any]
              @defproc[(draw-radio-mark! [g gfx?] [w real?] [h real?] [look (and/c hash? immutable?)] [#:checked? checked? any/c]
                                         [#:mark mark (and/c hash? immutable?) look]) any])]{The painters
of a switch's pill and a radio button's circle. @racket[on] is how far the switch's knob is from the side for off, 0, to the side
for on, 1; the off side is the right with @racket[from-end?].}

@subsection{Choices}
@declare-exporting[rally]
@stable[choice]

@constructor-entry[(rally/private/controls/choice choice) ([choices list?])
                   element?]{A button that shows the chosen item and opens the choices in a popup. Up and
Down on the closed choice step through them. @racket[#:label], @racket[#:selected] and @racket[#:on-change] are as those of a @racket[radio-group].}
@defproc[(choice? [v any/c]) boolean?]{}
@defproc[(choice-open? [c choice?]) boolean?]{}
@defproc[(choice-selected [c choice?]) any/c]{The value chosen.}

@subsection{Menus}
@declare-exporting[rally]

@defproc[(menu [entries (listof menu-entry?)]
               [#:on-close on-close (or/c #f (-> any)) #f]
               [#:keys keys hash? (hash)])
         element?]{A menu of @tech{actions}, for @racket[#:context-menu] or a popup. @racket[on-close] runs when an
item runs, before its action; @racket[keys] are more key bindings, as an element's @racket[#:keys].}
@defproc[(menu-entry? [v any/c]) boolean?]{What a menu, a menu of a menu bar and a submenu take: an @tech{action},
@racket[menu-separator], or a @racket[submenu] of these. One list serves all three, and a @racket[toolbar] too.}
@defproc[(submenu [label string?] [entry (or/c menu-entry? (listof menu-entry?))] ...
                  [#:enabled? enabled? any/c #t])
         submenu*?]{A submenu (File, Open Recent), to any depth: a row that shows a menu of its own beside it. A @litchar{&} in
@racket[label] marks its mnemonic, as in an action's title. One that is not @racket[enabled?], or that has an @racket[off-because] there, shows and does not open, and its
commands' shortcuts do not run.

In a menu that Rally draws, the submenu shows while its row is highlighted. Right,
Return, Space, its mnemonic or a click goes into that menu; Left or Escape comes back out, one level. A command
chosen at any depth closes every menu, as does a press outside them. Where the direction is right to left the submenu opens to the left, Left goes in and Right comes out. A
menu takes the direction and the theme of the element it opens for. A pointer that moves from the row toward
the submenu keeps it open while it crosses the rows below; a row it stops on is taken up after 300 milliseconds.

The macOS menu bar shows it as a menu beside its row too, and updates it in place. So does the menu of a tray icon on
Windows.}
@defproc[(menu? [v any/c]) boolean?]{}
@defproc[(menu-set-entries! [m menu?] [entries (listof menu-entry?)]) void?]{
Gives an open menu new entries in place: the same element, the highlight on the same position. An open
submenu whose row is still a submenu takes its new entries the same way.}

@subsection{Menu bars}
@declare-exporting[rally]

A menu bar as plain data: what @racket[set-menu-bar!] (in @racketmodname[rally]) shows,
natively on macOS and drawn by Rally (@racketmodname[rally/private/elements/menu-strip]) on Windows and
Linux.
@defproc[(menu-bar [menu bar-menu*?] ...) menu-bar*?]{A menu bar of these menus, from left to right.}
@defproc[(bar-menu [label string?] [item (or/c menu-entry? (listof menu-entry?))] ...) bar-menu*?]{A menu
of @tech{actions}, separators and submenus. A list of them, as a toolbar or a context menu takes,
is spliced in. An item may also be a signal of a list of them, which the menu follows, as Open Recent does.}
@defthing[menu-separator 'separator]{A line between groups of a menu.}

@defproc[(shortcut->string [s (or/c #f shortcut/c)] [#:os os (or/c 'macosx 'windows 'unix) (current-key-os)])
         string?]{The shortcut as a menu shows it on @racket[os].}

@examples[#:eval ev
(menu-label-text "Save &As…")
(assign-mnemonics '("File" "Edit" "Format" "&Find"))
(shortcut->string '(meta shift #\z) #:os 'windows)
(shortcut->string '(meta shift #\z) #:os 'macosx)]

@defproc[(menu-separator? [v any/c]) boolean?]{}

@subsection{Icon buttons}
@declare-exporting[rally]
@stable[icon-button]

@constructor-entry[(rally/private/controls/icon-button icon-button) ([icon (or/c symbol? picture?)])
                   element?]{A subtle button showing an icon. An icon alone must have a name, which
assistive technology reads and which is its tooltip; given an @tech{action}, its title is the name.}
@defproc[(icon-button? [v any/c]) boolean?]{}

@subsection{Toolbars}
@declare-exporting[rally]
@stable[toolbar]

@constructor-entry[(rally/private/controls/toolbar toolbar) ([child (or/c #f element? action? 'separator submenu*? (listof any/c))] ...)
                   element?]{A band of
controls, one stop in the Tab order; the arrow keys move along it. An @tech{action} becomes a button,
@racket['separator] a line, and a list is spliced in, so a menu's list of actions makes a toolbar. The actions and submenus
that a narrow toolbar has no room for are in a menu behind a More button at its end. The button
shows the action's icon, named by its title, or the title when it has none. An action that is on or off is a
toggle that shows the action's state; pressing it runs the action. A press on an action's button leaves the focus where it
is, so a Copy button copies from the text field the person is in, and is dimmed while that has nothing to copy. A submenu (@racket[submenu]) is a button
with its title that opens its menu below it.}
@defproc[(toolbar? [v any/c]) boolean?]{}
@defproc[(toolbar-separator [#:orientation orientation (or/c 'vertical 'horizontal) 'vertical])
         element?]{}

@subsection{Tabs}
@declare-exporting[rally]
@stable[tabs tab]

@constructor-entry[(rally/private/controls/tabs tabs) ([entries (listof tab?)])
                   element?]{A strip of labels over one page at a time. A page made from a thunk is made
the first time its tab is chosen, and kept.}
@defproc[(tab [label string?] [page (or/c element? (-> element?))]
              [#:icon icon (or/c #f symbol?) #f])
         tab?]{An entry of @racket[tabs].}
@defproc[(tab? [v any/c]) boolean?]{}

@deftogether[(@defproc[(tab-label [t tab?]) string?]
              @defproc[(tab-page [t tab?]) (or/c element? (-> element?))]
              @defproc[(tab-icon [t tab?]) (or/c #f symbol?)])]{}
@deftogether[(@defproc[(tabs? [v any/c]) boolean?]
              @defproc[(tabs-selected [t tabs?]) (or/c #f exact-nonnegative-integer?)]
              @defproc[(tabs-current-page [t tabs?]) (or/c #f element?)]
              @defproc[(tabs-strip [t tabs?]) element?])]{Which tab is chosen, the page that shows, and the strip of labels,
which is what takes the focus.}

@subsection{Trees}
@declare-exporting[rally]
@stable[tree]

@constructor-entry[(rally/private/controls/tree tree) ([roots (or/c list? signal?)] [children (-> any/c list?)])
                   element?]{A @racket[list-view] with the @racket['tree] role over a
@racket[tree-source], given every keyword of @racket[list-view] too, such as @racket[#:on-activate] and
@racket[#:columns]. Right opens a branch and then enters it; Left closes it and then climbs.
With @racket[#:columns] the first column is the item's label, after the chevron, and @racket[#:cells]
gives the later columns, as a list with columns does (rally #587).}

@defproc[(tree? [v any/c]) boolean?]{}

@subsection{Number fields}
@declare-exporting[rally]
@stable[number-field]

@constructor-entry[(rally/private/controls/number-field number-field) ([value (or/c #f rational? signal?)])
                   element?]{A @racket[text-field] for a number from @racket[#:min] to @racket[#:max], with a
@racket[stepper]. Up and Down go by @racket[#:step], and Page Up and Page Down by ten of them, and stop at the ends of the
range. It is given every keyword of @racket[text-field], and @racket[#:on-change] gets only numbers in the range. They are
exact whole numbers, or with @racket[#:decimals] above 0, inexact numbers of at most so many decimals. @racket[#:validate]
is asked about a number that is in the range. A value of @racket[#f] is an empty field, in which nothing has been typed yet.}
@defproc[(number-field? [v any/c]) boolean?]{}
@defproc[(number-field-text-field [f number-field?]) text-field?]{The field, for its text, its problem and the focus.}
@deftogether[(@defproc[(number->text [n rational?] [decimals exact-nonnegative-integer? 0]) string?]
              @defproc[(text->number [s string?] [decimals exact-nonnegative-integer? 0]) (or/c rational? invalid?)])]{A
number's text and back, as the field has them: written as the person's system writes numbers
(@racket[current-format-locale]), without group separators.}
@defproc[(step-number [n rational?] [by exact-integer?] [#:step step (and/c rational? positive?) 1] [#:min min real? -inf.0]
                      [#:max max real? +inf.0] [#:decimals decimals exact-nonnegative-integer? 0]) rational?]{The number
@racket[by] steps from @racket[n]. It counts in decimals, so ten steps of 0.1 from 0 are 1.0.}

@examples[#:eval ev
(define volume (signal 0.5))
(define f (number-field volume #:min 0 #:max 1 #:step 0.05 #:decimals 2 #:on-change (lambda (v) (signal-set! volume v))))
(define h (make-headless (column f) #:theme light-theme))
(root-focus! (headless-root h) (number-field-text-field f))
(headless-key! h 'up)
(signal-ref volume)
(headless-key! h 'page-up)
(signal-ref volume)
(text->number "0.123" 2)]

@subsection{Combo boxes}
@declare-exporting[rally]
@stable[combo-box]

@constructor-entry[(rally/private/controls/combo-box combo-box) ([value (or/c any/c signal?)] [choices (or/c list? signal?)])
                   element?]{A @racket[text-field] that takes any text, with a list of values to choose from. Typing opens the list
with those that go with the text, and the focus stays in the field; Up, Down and the button beside the field open all of
them. In the open list Up and Down move, and Return or a click chooses. Escape, Tab and a press elsewhere close it and leave the text.
Return with nothing chosen is the field's @racket[#:on-enter].

@racket[#:matches?] says whether a choice goes with what is typed, given both texts; those that start with it come
first. With @racket[#f] all are shown, as they come. The choices may be a signal, so a
program can look them up when @racket[#:on-edit] tells it what is typed, and the list opens when they come. A choice is put in as
if it were typed: @racket[#:on-change] hears of it, and undo takes it back. @racket[#:on-choose] hears only of choices.
Without its @racket[#:button?] it is a search field with suggestions. It is given every keyword of
@racket[text-field], so with @racket[#:format] and @racket[#:parse] its values need not be text. For one of a few things and
no other, use @racket[choice].}
@deftogether[(@defproc[(combo-box? [v any/c]) boolean?]
              @defproc[(combo-box-text-field [c combo-box?]) text-field?]
              @defproc[(combo-box-open? [c combo-box?]) boolean?])]{The field, for its text and the focus, and whether the list is open.}
@defproc[(has-the-words? [typed string?] [choice string?]) boolean?]{Whether each word of @racket[typed] is somewhere in
@racket[choice], in either case: what @racket[#:matches?] is at first.}

@examples[#:eval ev
(define city (signal ""))
(define c (combo-box city '("Lisbon" "London" "New York") #:on-change (lambda (v) (signal-set! city v))))
(define h (make-headless (column c) #:theme light-theme))
(root-focus! (headless-root h) (combo-box-text-field c))
(headless-key! h #\y)
(combo-box-open? c)
(headless-key! h 'down)
(headless-key! h 'enter)
(signal-ref city)
(has-the-words? "yo ne" "New York")]

@subsection{A field of several lines}
@declare-exporting[rally]
@stable[text-area text-area-text]

@constructor-entry[(rally/private/controls/text-area text-area) ([value (or/c string? signal?) ""]) element?]{A @racket[text-view] over a
string, with the look of a text field. Return starts a line, long lines wrap, and the height is that of @racket[#:lines] lines
unless one is given, or with @racket['all] that of the text. It takes a string or a signal of one, and gives @racket[#:on-change] each new string. A caller that stores
what it is given changes nothing in the field, which keeps its caret and its undo; another string starts a new text, with
nothing to undo. It takes the keywords of a @racket[text-view] too: with a @racket[search-source] as its @racket[#:decorations] it marks
what a search finds (@secref["find-in-text"]).}
@defproc[(text-area-text [area text-view?]) string?]{What is typed in it now.}

@examples[#:eval ev
(define note (signal "Tea"))
(define area (text-area note #:name "Note" #:lines 3 #:on-change (lambda (s) (signal-set! note s))))
(define h (make-headless (column area) #:width 240 #:height 120 #:theme light-theme))
(root-focus! (headless-root h) area)
(headless-key! h 'end)
(headless-key! h 'enter)
(for ([c "on Sundays"]) (headless-key! h c))
(signal-ref note)]

@subsection{Forms over a record}
@declare-exporting[rally/forms]
@defmodule[rally/forms #:no-declare]

A settings dialog is a list of fields over one immutable value. Each field is a label and a control for a part of the record.
A record declared with @racket[define-record] has its fields already.
@constructor-entry[(rally/private/controls/record-form record-form) ([fields (or/c record-declaration? (listof form-field?))] [record any/c])
                   element?]{Two columns, labels and controls. It shows @racket[record], or a signal of one, and gives
@racket[#:on-change] the whole new record that a change makes. Given a signal, the caller stores it. What is wrong with a field
shows below it, when @racket[text-field] says so, on one line: a message that is longer than the form is wide is cut. Until then a declared field's help stands there, which a screen reader says of the control.
A label and its control have the same name, so a test that looks for one says its role too: @racket[(find window #:role 'text-input #:name "Port")].}
@defform[(record-field struct-id field-id label-expr maybe-entry) #:grammar ([maybe-entry (code:line) entry-expr])]{A
@racket[form-field] for a field of a struct, changed with @racket[struct-copy]. Its key is @racket['field-id].}
@defproc[(form-field [label string?] [get (-> any/c any/c)] [set (-> any/c any/c any/c)] [entry form-entry? (text-entry)]
                     [#:key key any/c label]) form-field?]{A field of any value: @racket[get] reads its part of the record, and
@racket[set] takes the record and a new part, and returns a new record.}
@defproc[(form-field? [v any/c]) boolean?]{}
@deftogether[(@defproc[(text-entry [#:format format (-> any/c string?)] [#:parse parse (-> string? any/c)]
                                   [#:validate validate (-> any/c (or/c #f string?))] [#:placeholder placeholder string? ""]) form-entry?]
              @defproc[(text-area-entry [#:lines lines exact-positive-integer? 4]) form-entry?]
              @defproc[(number-entry [#:min min real? -inf.0] [#:max max real? +inf.0] [#:step step (and/c rational? positive?) 1]
                                     [#:decimals decimals exact-nonnegative-integer? 0]) form-entry?]
              @defproc[(check-entry) form-entry?]
              @defproc[(choice-entry [options (listof any/c)] [#:label label (-> any/c string?) (lambda (v) (format "~a" v))])
                       form-entry?])]{The controls for a field: a @racket[text-field], a
@racket[text-area] for a string of several lines, a @racket[number-field], a
@racket[checkbox], or a @racket[choice] of @racket[options], where the field's value is one of them.}
@defstruct*[form-entry ([make (-> signal? string? (-> any/c any) (-> (or/c #f string?) any) element?)] [label (or/c 'beside 'top 'itself)])]{An
entry of an application's own. @racket[make] gets a signal of the field's value, the label, a procedure to report a new value
with, and one to say what is wrong. @racket[label] is where the form shows the label: beside the middle of the control, beside
its first line (@racket['top]), or nowhere, when the control shows it itself, as a checkbox does. One for a password:
@racketblock[
(define (password-entry)
  (form-entry (lambda (value label report problem)
                (text-field value #:name label #:obscured? #t #:on-change report #:on-problem problem))
              'beside))]
Rally has no field for a date: use a @racket[text-entry] with a @racket[#:parse] that reads one, and show how it is written in
@racket[#:placeholder].}
@defproc[(record-form? [v any/c]) boolean?]{}
@defproc[(record-form-control [form record-form?] [key any/c]) (or/c #f element?)]{The control of the field with that key.}
@defproc[(record-form-check! [form record-form?]) (listof (cons/c string? string?))]{Shows what is wrong with each field and
gives the first wrong one the focus. The result has each one's label and message; it is empty when the form is right.}
@defproc[(record-form-reset! [form record-form?]) any]{Puts back the text of the value each field has, for a Cancel or Clear
button, since a wrong text is in no record. Call it too when the form is given another record: a form cannot tell that from a
change of the one it has, and a wrong text stays while the field's value is the same.}
@defproc[(record-form-pending [form record-form?]) signal?]{A read-only signal of the labels of the fields where what is typed
is no value (@racket[text-field-pending?]), and so is not in the record. It is empty when the record has all that was typed.
Unlike @racket[record-form-check!] it shows nothing, so a title or a question on closing can follow it.}

@examples[#:eval ev
(struct server (name port secure?) #:transparent)
(define current (signal (server "main" 80 #f)))
(define form
  (record-form (list (record-field server name "Name")
                     (record-field server port "Port"
                                   (text-entry #:format number->string #:parse (parse-with string->number "Enter a number")))
                     (record-field server secure? "Encrypt" (check-entry)))
               current #:on-change (lambda (new) (signal-set! current new))))
(define h (make-headless form #:width 320 #:height 160 #:theme light-theme))
(root-focus! (headless-root h) (record-form-control form 'port))
(for ([c "80"]) (headless-key! h c))
(signal-ref current)
(headless-key! h #\x)
(signal-ref (record-form-pending form))
(record-form-check! form)]

@subsection[#:tag "records"]{Records, declared once}
@declare-exporting[rally/records rally/forms]
@defmodule[rally/records #:no-declare]

One declaration says what a record holds, and gives its struct, its checks and what a person reads of each part. A form shows it, a dialog
asks for one, and a script reads it: this module loads nothing that draws. @racketmodname[rally/forms] gives the same names.

@defform[(define-record id [part-id label-expr kind-expr option ...] ...+)
         #:grammar ([option (code:line #:default expr) (code:line #:help expr) (code:line #:entry expr)])]{Defines an immutable, transparent
struct @racket[id] with these parts, and its declaration as @racket[id]@racketidfont{-record}. The struct's constructor raises for a value
that is not right, and names the part, so any @racket[id] there is is right. @racket[#:default] is evaluated each time a new record is begun.
@racket[#:help] is a string that a form shows below the control. @racket[#:entry] is a @racket[form-entry] in place of the
control that the kind has.}
@deftogether[(@defproc[(text-value [#:lines lines exact-positive-integer? 1] [#:placeholder placeholder string? ""]
                                   [#:format format (-> any/c string?)] [#:parse parse (-> string? any/c)]
                                   [#:validate validate (-> any/c (or/c #f string?))]) value-kind?]
              @defproc[(number-value [#:min min real? -inf.0] [#:max max real? +inf.0] [#:step step (and/c rational? positive?) 1]
                                     [#:decimals decimals exact-nonnegative-integer? 0]) value-kind?]
              @defproc[(boolean-value) value-kind?]
              @defproc[(choice-value [options (non-empty-listof any/c)] [#:label label (-> any/c string?) (lambda (v) (format "~a" v))]) value-kind?])]{What
a part may be. A text is a string, or a value of the program's own that @racket[format] writes and @racket[parse] reads;
@racket[parse] gives an @racket[invalid] for a text that is no value. @racket[validate] says what is wrong with a value. A number with no decimals is an exact
integer. A choice is one of @racket[options], compared with @racket[equal?].}
@defproc[(value-kind? [v any/c]) boolean?]{}
@defproc[(record-declaration? [v any/c]) boolean?]{}
@defproc[(record-declaration-name [d record-declaration?]) symbol?]{}
@defproc[(hash->record [d record-declaration?] [parts (hash/c symbol? any/c)]) any/c]{The record with these parts, the others by their
defaults, or a @racket[record-problems].}
@defproc[(record->hash [d record-declaration?] [record any/c]) (hash/c symbol? any/c)]{}
@defstruct*[record-problems ([each (listof (cons/c symbol? string?))])]{What is wrong with a hash that was to be a record: a part, and why in words.}

@examples[#:eval ev
(require rally/records)
(define-record site
  [name "Name" (text-value #:validate (lambda (s) (and (string=? s "") "A site has a name")))]
  [port "Port" (number-value #:min 1 #:max 65535) #:default 80 #:help "80 for most"]
  [secure? "Encrypt" (boolean-value)])
(site "main" 80 #f)
(eval:error (site "main" 0 #f))
(hash->record site-record (hasheq 'name "mail" 'port 25))
(hash->record site-record (hasheq 'port 0))]

@subsection{Asking for a record}
@declare-exporting[rally/forms]

@defproc[(ask-for-record! [place (or/c window? root? element?)] [declaration record-declaration?] [#:title title string?]
                          [#:on-answer on-answer (-> any/c any)]
                          [#:start start (or/c #f (hash/c symbol? any/c) any/c) #f] [#:done done string? "OK"]
                          [#:check check (or/c #f (-> any/c (or/c #f string?))) #f]) void?]{Opens a dialog over the window with a control for
each part, and returns. @racket[on-answer] gets the record once the person has filled it in, or @racket[#f] after Cancel or Escape.
It begins with @racket[start], a record or a hash of the parts that are known, and the defaults. A number, a choice, or a text that
@racket[""] is no value of, is empty until it is filled in. The button @racket[done] says what is missing or wrong, and closes the dialog when
nothing is. @racket[check] looks at the whole record, for what no part shows alone. An extension's code may not ask this way.}
@defproc[(record-need [declaration record-declaration?] [title (or/c string? procedure?)] [#:done done string? "OK"]
                      [#:check check (or/c #f (-> any/c (or/c #f string?))) #f]) need?]{For a @racket[command]'s @racket[#:takes]: what the person
fills in with such a dialog, where a @racket[need] is something to point at. @racket[title] is a string, or a procedure of the things that the command has by then.}
@defproc[(value-need [name symbol?] [title (or/c string? procedure?)] [kind value-kind?] [#:default default (or/c #f (-> any/c)) #f] [#:done done string? "OK"]) need?]{The same for one value, which the command gets by itself:
@racket[(value-need 'days "To be paid in how many days?" (number-value #:min 1))]. @racket[name] names it for a script and a door's client, and labels its control.}

@examples[#:eval ev
(require rally/objects rally/forms)
(define sites (signal '()))
(define new-site
  (command 'new-site "New site…" #:keys '((meta #\n))
           #:takes (list (record-need site-record "New site" #:done "Add"))
           #:run (lambda (s) (signal-update! sites (lambda (all) (cons s all))))))
(define place (column #:commands (list new-site) (button "Sites")))
(define asked (make-headless place #:width 480 #:height 360 #:theme light-theme))
((command-action new-site (headless-root asked)))
(headless-frame! asked)
(for ([c "main"]) (headless-key! asked c))
(headless-key! asked 'enter)
(signal-ref sites)]

@subsection{Data grids}
@declare-exporting[rally/grid]

@constructor-entry[(rally/private/controls/data-grid data-grid) ()
                   data-grid?]{A
@racket[grid-view], given every keyword of @racket[grid-view], with a cell bar above it: the active
cell's name and its whole text, editable. Typing in the bar edits the cell, which shows the text as
it is typed; Return commits and gives the focus back to the grid, the shortcut modifier with Return
commits to every selected cell, Escape puts the cell's text back. The bar keeps line breaks. It follows
the grid's source and selection, and the source's data: to say that the data changed, after an edit or an undo,
change the source's @racket[#:revision] signal. The keywords that place an element among others, such as @racket[#:grow], @racket[#:width],
@racket[#:key] and @racket[#:visible?], and those for a whole subtree, such as @racket[#:enabled?] and @racket[#:theme],
are the data grid's own; the rest are its @racket[grid-view]'s.
@examples[#:eval ev
(define dg (data-grid #:source (vector-grid-source '(("x" "y"))) #:on-edit void))
(text-field-value (data-grid-cell-bar dg))]}
@defproc[(data-grid? [v any/c]) boolean?]{}
@defproc[(data-grid-view [dg data-grid?]) grid-view?]{}
@defproc[(data-grid-cell-bar [dg data-grid?]) (or/c #f element?)]{}

@subsection{Tables of records}
@declare-exporting[rally/grid]

@constructor-entry[(rally/private/controls/record-table record-table) ([declaration record-declaration?] [records (or/c list? signal?)])
                   record-table?]{A table of records that a person sorts and edits: a @racket[grid-view] with a row for each of @racket[records] and a
column for each part of a @racket[define-record] declaration. A press on a heading sorts by it. A number is typed, and a choice or a yes or no is chosen from a menu.

As a @racket[record-form] does, it reports what an edit would make: @racket[on-change] is called with the record and the one to put in its
place, and only with right values. A text that is none stays in the editor with what is wrong. Without @racket[on-change] the table is only read. A signal of
records is the program's to change; a plain list is the table's own from then on, and @racket[record-table-records] gives it.

The order is the table's, and the program's list stays in its own. An edit leaves its row where it is, whatever it changed, and the rows are put in order again when
a heading is pressed and when records come or go. The active cell stays on its record. @racket[record-key] gives what tells a record from the others,
such as a number that no edit changes; without it that is its place in @racket[records], which is right as long as none comes or goes.

@racket[sorted] is the order at the start, a pair of a part's name and @racket['ascending] or @racket['descending]. Numbers sort as numbers, choices in the order
they were declared in, and texts without regard to case; @racket[orders] gives a part another, by its name: a procedure that says whether one value goes before another.
@racket[column-widths] goes by the parts' names too. @racket[on-select] is called with the record that the active cell comes to.
@examples[#:eval ev
(define-record chore [what "What" (text-value)] [hours "Hours" (number-value #:min 0)])
(define chores (signal (list (chore "Write" 5) (chore "Read" 2))))
(define board
  (record-table chore-record chores #:record-key chore-what #:sorted '(hours . ascending)
                #:on-change (lambda (old new)
                              (signal-update! chores (lambda (all) (for/list ([c all]) (if (eq? c old) new c)))))))
(map chore-what (record-table-records board))]}
@defproc[(record-table? [v any/c]) boolean?]{}
@defproc[(record-table-records [table record-table?]) list?]{The records in the order they show in.}
@defproc[(record-table-current [table record-table?]) any/c]{The record that the active cell is on, or @racket[#f].}
@defproc[(record-table-select! [table record-table?] [key any/c]) boolean?]{Makes the record with this key the current one, and shows it. Answers whether there is one.}

@subsection{Showing the result of slow work}
@declare-exporting[rally]
@stable[task-view]

@constructor-entry[(rally/private/controls/task-view task-view) ([input signal?] [work (-> any/c any/c)])
                   signal-view?]{
Runs @racket[(work (signal-ref input))] on a thread of its own, which takes turns with the interface thread, and shows
what @racket[done] makes of its result. Until then it shows what @racket[pending] gives, and if @racket[work] raises,
what @racket[failed] makes of the raised value. These three run on the interface thread; @racket[work] does not, so it
must not touch elements or signals. Accepts @seclink["common-properties"]{every common property}.

When @racket[input] changes, or the view leaves its @tech{root}, the run is cancelled: its thread ends, the ports and
processes it opened are closed, and its result is never shown. A view that comes back starts again only if it had no
result for the input there is. With @racket[#:keep-last?] the last result stays until the next is there, in place of the
pending view, as for a preview that follows typing.

What @racket[work] opened is closed when it returns, so its result should be a plain value. To let a person try again
after a failure, make the attempt part of the input: @racket[(signal-map list path attempt)].}

@examples[#:eval ev
(define chosen (signal "notes.txt"))
(define summary
  (task-view chosen (lambda (p) (sleep 0.02) (string-length p))
             #:pending (lambda () (text "Counting..."))
             #:done (lambda (n) (text (format "~a letters" n)))
             #:failed (lambda (e) (text "Could not be read"))))
(define h (make-headless summary #:theme light-theme))
(define (shown) (property (signal-view-child summary) 'text))
(void (headless-frame! h))
(shown)]
@(ev '(sleep 0.2))
@examples[#:eval ev #:label #f
(void (headless-frame! h))
(shown)]

@subsection{Running an interface}
@declare-exporting[rally]

@subsection[#:tag "windows"]{Windows}
@declare-exporting[rally]
@stable[open-window window? window-close! window-closed? window-content window-to-front! focus!]

What an application uses to open windows and to ask the system for things. The operations are the same on every
@deftech{host}: @racket['cocoa] on macOS, @racket['gtk] (GTK 4) on Linux and @racket['win32] on Windows, each the
default there, and @racket['headless], which has no windows on a screen and is for tests of an application. The
environment variable @envvar{RALLY_HOST} names another than the default. The host is chosen when one is first used,
and only its modules are loaded. No native host can run in a process that has loaded @tt{racket/gui}, and each
says so.

The first window starts Rally's loop on a thread of its own, the @deftech{interface thread}. A window lives from
@racket[open-window] on, while the program goes on: at a prompt of @exec{racket}, which stays free, or in a server. Everything a
host calls, such as an action, a timer or an answer, runs on the interface thread. One that raises is reported on the error
port, and the loop goes on. Racket exits when the program's main thread is done, so a program ends with
@racket[(wait-for-windows)].

Any thread may open and close windows, show a dialog, and look at a window or a signal. What changes an interface that shows is
the interface thread's alone: a signal, an element in a window, a window's title or size, the menu bar. On another thread it
raises @racket[exn:fail:contract]. There, set a signal with @racket[signal-post!], or give the work to the interface thread
with @racket[call-soon] or @racket[call-now]:

@racketblock[
(code:comment "at a prompt")
(define name (text-field ""))
(define window (open-window (column name) #:title "Contact"))
(call-soon (lambda () (focus! name)))]

A window's callbacks may run before @racket[open-window] has returned to another thread. A program whose callbacks use
the window itself opens it on the interface thread, where they wait until the whole of @racket[_open-notes] is done:

@racketblock[
(call-now open-notes)
(wait-for-windows)]

A window belongs to the @racket[current-custodian] that it was opened under, as a thread or a port does: shutting that down closes
the window, without asking @racket[can-close?].

A callback runs with the parameters of the code that gave it, whatever thread the loop runs on. A window keeps those that
@racket[open-window] was called with, for its actions, its painters and its @racket[on-close]. What is given to
@racket[call-soon], @racket[call-after], @racket[ask-choice] and the like keeps those of that call:

@racketblock[
(parameterize ([current-output-port log])
  (open-window (invoice-form)))]

Here every action of the form prints to @racket[log]. What they hold is what they held then: setting one
later, as in @racket[(current-output-port log)], changes nothing for a window that is open. A callback that sets one that way sets it for the
callbacks of that window.

@racketblock[
(require rally)
(set-app-name! "Hello")
(open-window (text "Hello") #:title "Hello")
(wait-for-windows)]

@defproc[(open-window [tree element?]
                      [#:title title (or/c string? signal?) ""]
                      [#:edited? edited? (or/c boolean? signal?) #f]
                      [#:file file (or/c #f path-string? signal?) #f]
                      [#:width width (or/c (and/c real? positive?) 'content) 480]
                      [#:height height (or/c (and/c real? positive?) 'content) 320]
                      [#:theme theme (or/c #f theme/c) #f]
                      [#:follow-appearance follow (or/c #f (-> system-look? (or/c #f theme/c))) #f]
                      [#:can-close? can-close? (or/c (-> any/c) (-> (-> any) any)) (lambda () #t)]
                      [#:on-close on-close (-> any) void]
                      [#:on-activate on-activate (-> boolean? any) void]
                      [#:menu-bar? menu-bar? boolean? #t]
                      [#:menu-bar menu-bar (or/c #f menu-bar?) #f]
                      [#:x x (or/c #f rational?) #f] [#:y y (or/c #f rational?) #f]
                      [#:screen screen (or/c #f exact-nonnegative-integer?) #f]
                      [#:placement placement (or/c #f placement?) #f]
                      [#:min-width min-width (or/c (>=/c 0) 'content) 0]
                      [#:min-height min-height (or/c (>=/c 0) 'content) 0]
                      [#:resizable? resizable? boolean? #t]
                      [#:owner owner (or/c #f window?) #f] [#:modal? modal? boolean? #f]
                      [#:icon icon (or/c #f picture?) #f])
         window?]{
Opens a window that shows @racket[tree], and returns it for the functions below. Its size is in logical pixels and
does not count the title bar. @racket['content] for one of them is what the tree takes by itself, in the fonts it is shown in:
@racketblock[(open-window form #:title "New contact" #:width 'content #:height 'content #:min-width 'content #:min-height 'content)
             (open-window message #:width 400 #:height 'content)]
The second is as high as the message needs at that width. Text that wraps is one long line when it is measured without
a width, so give a window of such text one. A window opened so gets no larger than what is free of its display, and
opens in the middle of the display if it is told no place and has no owner. If the content changes later, the window does
not: call @racket[window-resize!].

Given neither @racket[theme] nor @racket[follow], the window looks as the desktop asks for: light or dark, with its
accent colour, contrast, font and text size (@racket[system-theme]). If the program called @racket[set-theme-source!]
first, it has that theme. With @racket[follow], the window's theme is instead what @racket[follow] gives for the
desktop's @racket[system-look], now and whenever that changes or a @tech{signal} does that @racket[follow] asks, such as a
@racket[setting] for a light or dark look.

@racket[title] is the title bar's text. @racket[edited?] says whether there is something to save: macOS shows a dot in the close
box, and elsewhere one comes before the title. @racket[file] is the file that the window shows, whose icon macOS puts beside the
title. Each may be a @tech{signal}, which the window follows while it is open.

When the person closes the window with its close box, a key or Quit, or the program calls @racket[window-request-close!],
@racket[can-close?] is asked first. If a procedure of no arguments gives @racket[#f] or raises, the window stays; otherwise
@racket[on-close] runs, and the window closes. A procedure of one argument is for a program that has to ask the person: it is
given a procedure that closes the window so, and the window stays until that is called, as from the answer to
@racket[ask-choice]. @racket[window-close!] calls neither @racket[can-close?] nor @racket[on-close].

@racketblock[
(define window
  (open-window tree #:title name #:edited? unsaved?
               #:can-close? (lambda (close!)
                              (if (signal-peek unsaved?)
                                  (ask-choice window "Save the changes?" '("Save" "Don't Save" "Cancel")
                                              (lambda (answer)
                                                (case answer [(0) (save!) (close!)] [(1) (close!)] [else (void)])))
                                  (close!)))))
(define close (action 'close "&Close" #:keys '((meta #\w)) #:run (lambda () (window-request-close! window))))]

@racket[on-activate] gets @racket[#t] when the keyboard starts going to the window, and @racket[#f] when it stops.
@racket[menu-bar] is one of the window's own, in the place of the one that @racket[set-menu-bar!] sets: for a program with several documents, whose Save and Undo are then those of the
window they are chosen in. A window that is owned has its owner's. On macOS the system's bar is that of the window in front.
@racket[menu-bar?] says whether the window shows the menu bar on hosts where Rally draws it; a palette or a dialog
gives @racket[#f].

@racket[x] and @racket[y] are the window's top left corner, in logical pixels from the top left corner of the display at
the index @racket[screen] of @racket[(screens)], the main one by default. @racket[#f] for one of them is the middle. With
none of the three, a window with an owner opens over the owner's middle, and another where the system puts it.
@racket[placement], from @racket[window-placement], wins over them and over the size. A window that is told where to open
is brought wholly into what bars and docks leave free of the display, and gets smaller if it must. GTK 4 lets no program
place a window, on X11 or Wayland, so on Linux only the size and the state count.

@racket[min-width] and @racket[min-height] are the smallest size that the person can give the content, and
@racket['content] is what the tree takes by itself when the window opens;
@racket[resizable?] says whether the person can resize the window at all. @racket[icon] is the window's icon on Windows. macOS
and GNOME show the program's icon, and there it does nothing.

A window with an @racket[owner], another window, stays in front of it, has no place of its own in the task bar, and closes when the
owner does; its @racket[on-close] runs then, and its @racket[can-close?] is not asked. With @racket[modal?] too, the
owner takes no input and cannot be closed by the person while the window is open, and a click on the owner brings the
window forward. The loop goes on as always, so timers run and @racket[open-window] returns at once. On macOS the menu bar is the
application's, and its actions stay as they are: turn off with @racket[#:enabled?] those that should wait too.}
@defproc[(window? [v any/c]) boolean?]{Whether @racket[v] is a window that @racket[open-window] gave. It says no more of
itself than its title, when it is printed.

A window is also an event for @racket[sync]. It is ready once the
window has closed, whoever closed it, and its result is the window, so that any thread can wait for it alone or among other
events: @racket[(sync window)], or @racket[(sync/timeout 5 window)] for five seconds at most. A callback
must not wait so: it is on the @tech{interface thread}, and no window can close meanwhile.

Closing a window that is closed does nothing. Every other function below that takes a window raises
@racket[exn:fail:contract] for a closed one, but for @racket[window-closed?].}
@defproc[(window-placement [window window?]) placement?]{Where @racket[window] is, to open it there again. Ask in its
@racket[on-close], since a closed window has none.

@racketblock[
(define places (build-path (find-system-path 'pref-dir) "my-app.rktd"))
(define window
  (open-window tree #:title "Notes"
               #:placement (datum->placement (get-preference 'window (lambda () #f) 'timestamp places))
               #:on-close (lambda ()
                            (put-preferences '(window) (list (placement->datum (window-placement window)))
                                             void places))))]}
@deftogether[(@defproc[(window-width [window window?]) exact-positive-integer?]
              @defproc[(window-height [window window?]) exact-positive-integer?])]{The size of the window's content now, in
logical pixels. Where Rally draws the menu bar, the bar is part of it.

These two, @racket[window-placement] and @racket[window-active?] are read as signals are: a @racket[computed] signal that asks one of them follows
it, and is computed again when the person or the program has changed it. There is no way to set them;
@racket[window-resize!] and the like ask the system.

@racketblock[
(define narrow? (computed (lambda () (< (window-width window) 600))))]}
@defproc[(window-active? [window window?]) boolean?]{Whether the window has the keyboard. The @racket[on-activate] of
@racket[open-window] is told of the same changes.}
@defstruct*[placement ([screen rect?] [x (or/c #f rational?)] [y (or/c #f rational?)]
                       [width (and/c rational? positive?)] [height (and/c rational? positive?)]
                       [state (or/c 'normal 'maximized 'fullscreen)]) #:transparent]{A window's place: the rectangle of its
display, by which the display is found again; its corner in that display, @racket[#f] where the system does not tell; and its content's
size. For a window that is maximized or fills the display, these are what it goes back to.}
@deftogether[(@defproc[(placement->datum [placement placement?]) list?]
              @defproc[(datum->placement [v any/c]) (or/c #f placement?)])]{A placement as a value that @racket[write] and
@racket[read] keep, and back. The second gives @racket[#f] for anything it does not know, so a damaged file opens the window in its
usual place.}
@defproc[(window-to-front! [window window?]) void?]{Brings the window in front of the program's others and gives it the
keyboard. The desktop may refuse when another program is in use.}
@defproc[(window-close! [window window?]) any]{Closes the window, and the windows it owns.}
@defproc[(window-request-close! [window window?]) void?]{Closes the window as its close box does, for a program's own Close command:
@racket[open-window]'s @racket[can-close?] is asked, and its @racket[on-close] runs.}
@defproc[(window-resize! [window window?] [width (or/c #f (and/c real? positive?))] [height (or/c #f (and/c real? positive?))])
         void?]{Gives the window's content another size, also when the person may not resize the window. With @racket[#f] for one, it is
what the content takes by itself: @racket[(window-resize! window #f #f)] fits a window to what it holds, and
@racket[(window-resize! window 400 #f)] fits its height at that width.

The size is held between the smallest the window was opened with and what is free of its display. The window's corner stays, unless
the window would leave the display; on GNOME nothing can move a window, and on Wayland the size is a request that the desktop may
answer otherwise, as when it tiles windows. A window that is maximized or fills the display stays so, and has the new size when it
goes back.}
@defproc[(window-closed? [window window?]) boolean?]{Whether the window has closed, whoever closed it.}
@defproc[(set-window-title! [window window?] [title string?]) void?]{Changes the title of a window that was not given a signal for
one, which would change it again.}
@defproc[(window-content [window window?]) element?]{The tree the window was opened with.}
@defproc[(focus! [el element?] [window window?]) any]{Gives @racket[el] the keyboard focus, or the first in it
that takes it when @racket[el] is a row, say, with a field in it. @racket[window] may be left out when the
element is in a window. When a signal was set just now that is about to show the element, name the window: the
element has the keys from now on, and loses the focus if the window's next frame does not add it.}
@defproc[(window-root [window window?]) root?]{The window's @tech{root}, for @racket[root-set-theme!]. Where Rally draws the menu bar, the root's element holds the bar and the content.}

@defproc[(window-set-fullscreen! [window window?] [on? boolean?] [#:screen screen exact-nonnegative-integer? 0])
         void?]{Has the window fill the display at the index @racket[screen] of @racket[(screens)], or leave full
screen. Raises @racket[exn:fail:contract] when there is no such display.}
@defproc[(set-menu-bar! [bar menu-bar*?]) any]{Shows @racket[bar], made with @racket[menu-bar], as the application's
menu bar: the system's own on macOS, and one that Rally draws in each window elsewhere. The bar follows the
@racket[enabled?] signals of its actions. Set another bar to change it.}
@defproc[(set-app-name! [name string?]) void?]{The application's name: macOS shows it in the menu bar and the Dock, and
GTK files recent documents under it. Call it before the first window opens. It does nothing on Windows.}

@subsubsection[#:style 'unnumbered]{Windows, from @racketmodname[rally/test]}
@declare-exporting[rally/test]

@defproc[(window-menu-strip [window window?]) (or/c #f element?)]{The menu bar Rally draws in the window, or
@racket[#f] when it draws none there.}
@defproc[(window-run-frame! [window window?]) any]{Draws what has changed now, not at the display's next frame.}

@subsection{The loop and timers}
@declare-exporting[rally]
@stable[wait-for-windows call-soon call-now call-after]

@defproc[(wait-for-windows) any]{Returns when all windows are closed. On the @racket['headless] host it also runs the loop, on
the thread that calls it.}

@defproc[(call-soon [thunk (-> any)]) void?]{Runs @racket[thunk] at the loop's next turn. Any thread may call this,
to have something done on the @tech{interface thread}. Thunks run in the order they were given. When they take more than a few
milliseconds, the rest wait for the turns after, so that the windows still paint and hear input.}
@defproc[(call-now [thunk (-> any)]) any]{Runs @racket[thunk] on the @tech{interface thread} and returns what it returns, or raises
what it raises. On that thread it is a plain call. Another thread waits until the loop has come to it, so the interface
thread must not be waiting for that other thread. Before the first window it starts the loop.}
@defproc[(call-after [ms (>=/c 0)] [thunk (-> any)]) (-> void?)]{Runs @racket[thunk] once, @racket[ms] milliseconds
from now. Call the result before then to stop it.}
@subsection{When the windows stand still}
@declare-exporting[rally/owners]

@defparam[current-watchdog-limit ms (or/c #f (and/c real? positive?))]{How long the windows' thread may work without
taking a turn of the loop. When it has worked longer, the windows stand still, and @racket[current-watchdog-action] is called. At
first that logs one error to the @racket['rally] topic, which says for how long and where in the program the thread is. Racket prints such
an error unless it is told otherwise. At first this is 2000 where a program runs from its files, and @racket[#f], no report, in an executable that
@exec{raco exe} made. A program that ships chooses by setting it before its first window opens. A foreign call that does
not return stops the whole of Racket, and so this too.}
@defparam[current-watchdog-action act (-> stall? any)]{What is called when the limit is over, on a thread of its own, while the interface
thread is still at work: once for each stretch of work, and again if a call was ended and the work goes on past another. It is also called
when one call of an @tech{owner}'s code has taken longer than that owner's limit, whatever @racket[current-watchdog-limit] is. It may ask
@racket[end-stalled-call!] to break off the call, and must not touch elements. At first it is @racket[report-stall]. Set it, as the
limit, before the first window opens.}
@defproc[(report-stall [s stall?]) void?]{Logs what the stall is. Where an owner's limit is over it ends the call too.}
@deftogether[(@defproc[(stall? [v any/c]) boolean?]
              @defproc[(stall-ms [s stall?]) real?]
              @defproc[(stall-thread [s stall?]) thread?]
              @defproc[(stall-invocation [s stall?]) (or/c #f invocation?)]
              @defproc[(stall-overdue? [s stall?]) boolean?])]{How long it has taken so far, the interface thread, the call of the
application's code that is at work, or @racket[#f] where there is none, and whether it is an owner's limit that is over.}
@defproc[(end-stalled-call! [s stall?]) boolean?]{Breaks off the call, and says whether there was still one. In the call an
@racket[exn:break] is raised, which goes to the @tech{invoker} as anything raised there does; the call then answers its default. The
break waits while the call is inside Rally, setting a property or a signal, so the tree is never left half changed. What the
program's own code was in the middle of is left so.}

A program that shows a button to stop what hangs, in a process of its own, or that ends every call after ten seconds:

@racketblock[
(current-watchdog-limit 10000)
(current-watchdog-action (lambda (s) (report-stall s) (end-stalled-call! s)))]


@subsubsection[#:style 'unnumbered]{The loop and timers, from @racketmodname[rally/test]}
@declare-exporting[rally/test]
@stable[run-host-step!]

@defproc[(run-host-step! [#:timeout timeout (or/c #f (>=/c 0)) 0]) any]{One turn of the loop, for a test: waits up to @racket[timeout] seconds for something to do, or for as long as it takes with
@racket[#f], and does what there is. The thread that calls it is the @tech{interface thread} from then on. It is an error where the
loop has a thread of its own.}
@defparam[current-host-loop loop (or/c #f 'own 'stepped)]{Who turns the loop: @racket['own], a thread that Rally starts, or
@racket['stepped], the program, with @racket[run-host-step!] or @racket[wait-for-windows]. @racket[#f] is @racket['stepped] on
the @racket['headless] host and @racket['own] on the others. It is looked at once, when the host is first used, so set it before that.}

@subsection{Dialogs, the clipboard and displays}
@declare-exporting[rally]
@stable[ask-choice choose-file request-clipboard-text set-clipboard-text!]

@defproc[(choose-file [window (or/c #f window?)] [mode (or/c 'open 'save 'folder)]
                      [on-done (-> (or/c #f (listof path?)) any)]
                      [#:title title (or/c #f string?) #f]
                      [#:directory directory (or/c #f path-string?) #f]
                      [#:name name (or/c #f string?) #f]
                      [#:filters filters (listof (list/c string? (listof string?))) '()]
                      [#:multiple? multiple? boolean? #f]
                      [#:add-ending? add-ending? (or/c boolean? (-> string? any/c)) #t])
         void?]{
Shows the system's dialog for files to open, a file to save or a folder, over @racket[window], or over the oldest
window for @racket[#f]. With no window open it stands alone. It returns at once. @racket[on-done] later gets the paths chosen, or @racket[#f] when the person
cancels. @racket[directory] and @racket[name] are where the dialog starts. Each filter is a label and its patterns, as
in @racket['(("Markdown" ("*.md" "*.markdown")))].

A file to save gets an ending when the person types a name without one: that of @racket[name], or else the first that the filters have. If a file of that name is there
already, the person is asked before the path is given. @racket[add-ending?] decides otherwise: @racket[#f] leaves every name as it was typed, and a
procedure is given the name and answers whether it gets an ending, as @racket[(lambda (typed) (not (member typed '("Makefile" "README"))))] for an
editor of plain text. With either, the ending on Windows does not follow the filter that the person picks in the dialog.}
@defproc[(ask-choice [window (or/c #f window?)] [message string?] [buttons (listof string?)]
                     [on-done (-> (or/c #f exact-nonnegative-integer?) any)]
                     [#:title title (or/c #f string?) #f]
                     [#:detail detail (or/c #f string?) #f]
                     [#:default default (or/c #f exact-nonnegative-integer?) #f]
                     [#:until until (or/c #f signal? evt?) #f])
         void?]{
Asks a question in the system's alert, over a window as @racket[choose-file] is, with one to three @racket[buttons], the one that says yes first. It returns at
once. @racket[on-done] later gets the index of the button pressed, or @racket[#f] when the alert is dismissed.
@racket[default] is the index of the button that Return presses.

@racket[until] is for a question whose reason can go before anybody answers, such as a program that asked for something and has ended. Once the signal
is true, or the event is ready, the alert is taken away and @racket[on-done] gets @racket[#f].

Before the first window is open, ask with
@racket[wait-for-answer]: @racket[wait-for-windows] returns when no window is open, whether or not an alert is.}

@defproc[(request-clipboard-text [on-text (-> (or/c #f string?) any)]) void?]{Asks for the plain text on the clipboard,
which is the system's unless @racket[current-clipboard] is another, without waiting for it, since the program that owns it may take a while to hand it over: @racket[on-text] is
called once with the text, or @racket[#f] when the clipboard holds none, at once or later from the host's loop. Code that
must have it before going on asks with @racket[(wait-for-answer request-clipboard-text)].}
@defproc[(set-clipboard-text! [text string?]) void?]{Puts plain text on the clipboard. For the other forms, see
@secref["clipboard"].}
@defproc[(system-appearance) system-look?]{What the desktop says now of how things look. A @racket[computed] signal that asks
follows it.}
@defproc[(screens) (listof host-screen?)]{The displays, the main one first.}
@defstruct*[host-screen ([x real?] [y real?] [w real?] [h real?] [scale (and/c real? positive?)] [work rect?])
            #:transparent]{A display: its corner in the desktop, its size in its own logical pixels, how many device pixels one of
those is, and what menu bars, docks and task bars leave free, measured from its own top left corner.}

@subsubsection[#:style 'unnumbered]{Dialogs, the clipboard and displays, from @racketmodname[rally/test]}
@declare-exporting[rally/test]

@defproc[(wait-for-answer [start (-> (-> any/c void?) any)]) any/c]{For code that must have an answer before it goes
on. Calls @racket[start] with a procedure, and runs the loop until that procedure is called; what it was given is the
result. @racket[(wait-for-answer (lambda (done) (ask-choice w "Save?" '("Save" "Cancel") done)))] gives the index of the
button. An action may call this, since the loop can run inside itself.}

@subsection{Keys}
@declare-exporting[rally]

Keys as an application writes them and as a host sends them. A key is written as a character or a symbol, or as a
list of modifiers, in any order, ending in one: @racket['(meta shift #\z)]. @racket['meta] is the system's shortcut
key: Command on macOS, and Control elsewhere, where a key written with @racket['meta] and the same key written with
@racket['control] are one. A sign, such as @litchar{+}, is written as it is, without the Shift that a keyboard may need for it.
A key written with Shift and a sign or a digit, such as @racket['(meta shift #\7)], names Shift and that key, whatever
Shift makes it type: it is heard when @litchar{7} is what was typed, or what the key types without Shift in the layout in
use. A menu shows it as Shift and 7. A key written without Shift is tried first.
An element's @racket[#:keys], a menu bar's shortcuts and a described view's keys are all
matched this way.

@defthing[key-spec/c flat-contract?]{A key as an application may write it: a character, a name in @racket[named-keys], or a list of modifiers
that ends in one.}
@defparam[current-key-os os (or/c 'macosx 'windows 'unix)]{The system whose conventions hold: this one, unless a
test says otherwise.}

What the keys do in a text is a table too, one for each system, which the text field, the grid's cell editor and the
text view share. On macOS Option with an arrow moves by word, Command with an arrow goes to the end of the line or of the
text, and a few of Emacs's Control keys work. On Windows and GNOME Control with an arrow moves by word, Home and End
go to the ends of the line, and Control with them to the ends of the text.

@defproc[(default-text-keymap [#:os os (or/c 'macosx 'windows 'unix) (current-key-os)]) text-keymap/c]{The keys of a
text on @racket[os] under the key profile in use, each with the name of its command (@racket[text-commands]). Its keys are written with @racket['meta]
for Mod and their modifiers in alphabetical order; write one the same way to put another command in its place.}

@subsection[#:tag "key-profiles"]{Key profiles}
@declare-exporting[rally]

One switch for the keys of a whole program: a @deftech{key profile} says what the keys do in every text, field and cell, and which keys run the
program's commands. The system's own is in use until the program sets another, and a person who never hears of profiles has the shortcuts that their
system's other programs have. Rally comes with one more, the keys of Emacs. This keeps the person's choice, and the open windows change at once:

@racketblock[
(define chosen (setting 'keys 'system))
(set-key-profile! (signal-map (lambda (id) (or (find-key-profile id) system-key-profile)) chosen))]

@racketmodname[rally-kit/main] has a @tt{key-profile-picker} for the program's settings.

@defproc[(set-key-profile! [profile (or/c key-profile? signal?)]) void?]{Has the program use @racket[profile], or the one that a signal
holds. An owner's code cannot call this (@racketmodname[rally/owners]).}
@defproc[(current-key-profile) key-profile?]{The one in use. Inside a computed signal this follows it.}
@deftogether[(@defthing[system-key-profile key-profile?]
              @defthing[emacs-key-profile key-profile?])]{The system's own keys, and those of Emacs.}
@defthing[key-profiles (listof key-profile?)]{Both, to choose from.}
@defproc[(find-key-profile [id any/c]) (or/c #f key-profile?)]{The one of @racket[key-profiles] with this id, @racket['system] or
@racket['emacs], or @racket[#f].}
@deftogether[(@defproc[(key-profile? [v any/c]) boolean?]
              @defproc[(key-profile-id [p key-profile?]) symbol?]
              @defproc[(key-profile-name [p key-profile?]) string?])]{What a profile is called, for the program and for a person.}
@defproc[(key-profile [id symbol?] [name string?]
                      [#:from from key-profile? system-key-profile]
                      [#:commands commands (hash/c symbol? (listof shortcut/c)) (hasheq)]
                      [#:text text (or/c hash? (-> (or/c 'macosx 'windows 'unix) hash?)) (hash)]
                      [#:stands-for stands-for (hash/c key-spec/c key/c) (hash)]) key-profile?]{A profile of a program's own, which has all that
@racket[from] has besides.

@racket[commands] gives an @racket[action], or a declared @racket[command], its shortcuts by its id, the one a menu shows first. The shortcuts that the program
wrote for it count after these, but for those that begin with a key the profile uses for something else.

@racket[text] is a @tech{keymap}: keys to @racket[text-commands]. Where it depends on the system, it is a procedure that gives one for each.

@racket[stands-for] has a key heard as another one everywhere, in a list and a menu as in a text: @racket['(control #\n)] as @racket['down].}

@examples[#:eval ev #:label "A program's own command gets keys in the manner of Emacs:"
(define mine
  (key-profile 'mine "Emacs, and mine" #:from emacs-key-profile
               #:commands (hasheq 'build '((sequence (control #\c) (control #\b))))))
(define build (action 'build "Build" #:keys '((meta #\b)) #:run void))
(set-key-profile! mine)
(map shortcut->string (action-keys-now build))
(set-key-profile! system-key-profile)
(map shortcut->string (action-keys-now build))]

In the Emacs profile, C stands for Control and M for Alt, which is Option on a Mac:

@itemlist[
@item{Moving: C-f, C-b, C-n, C-p, C-a, C-e, M-f, M-b, M-<, M->, C-v and M-v. C-f, C-b, C-n, C-p, C-v and M-v are the arrows and the page keys, C-m is Return and
      C-g is Escape, so lists and menus know them too.}
@item{Selecting: C-Space sets the mark, and moving selects from there until C-g or an edit. C-x C-x goes to the other end, and C-x h selects everything. C-@"@" sets the
      mark too, for where the system or an input method takes C-Space.}
@item{Cutting and pasting: C-w cuts, M-w copies, C-y pastes, and M-y after it puts the cut before that in its place. C-k cuts to the end of the
      line, M-d a word and M-Backspace the word before; one after the other they are one cut. All go to the system's clipboard. The earlier ones are in the program's memory alone, 60 at most, and
      go when another profile is chosen. A password is never among them.}
@item{Undo: C-/, C-_ and C-x u. Redo: C-?.}
@item{Styled text: M-o b, M-o i and M-o u.}
@item{The commands with the ids @racket['open], @racket['save], @racket['save-as], @racket['close], @racket['quit], @racket['find] and @racket['replace]:
      C-x C-f, C-x C-s, C-x C-w, C-x k, C-x C-c, C-s and M-%.}]

A command that a menu showed with, say, Control-N on Windows and Linux has no shortcut then, unless the profile gives it one; the menu still has it.
On a Mac the usual shortcuts have Command and go on working beside these. Option with a key that the profile uses types no sign there; with
any other key it does. Emacs's way to run a command by its name, M-x, is not there, and neither is its Lisp.

A view made by other code (@racketmodname[rally/owners]) hears the profile's keys in its texts. Its actions and commands do not get the profile's shortcuts by an
id that is the same as the program's.

@subsubsection[#:style 'unnumbered]{Keys, from @racketmodname[rally/element]}
@declare-exporting[rally/element]

What matches a key-down with a key as written, for an element that takes keys itself.

@defthing[named-keys (listof symbol?)]{The names of the keys that are no character, on every system: @racket['enter],
@racket['escape], @racket['tab], @racket['backspace], @racket['delete], @racket['insert], the arrows @racket['left],
@racket['right], @racket['up] and @racket['down], @racket['home], @racket['end], @racket['page-up], @racket['page-down],
@racket['menu], @racket['help], @racket['alt] (Alt pressed alone, on Windows and Linux), and @racket['f1] to @racket['f24]. The space bar is @racket[#\space]. Any other name is refused
where it is written, since no host would send it.}
@defthing[key/c flat-contract?]{A key without modifiers, as a host sends it: a character, or one of @racket[named-keys].}
@defproc[(sign? [key any/c]) boolean?]{Whether a key is a character that is neither a letter nor a space. Shift does not
count with a key-down of one, unless the key is written with it.}
@defproc[(key-chord [key key-spec/c] [#:os os (or/c 'macosx 'windows 'unix) (current-key-os)]) any/c]{
The chord a key as written stands for on @racket[os]: the key alone, or the modifiers in a fixed order and then the
key, a letter in lower case. Two keys are the same key when their chords are @racket[equal?].}
@defproc[(pressed-chord [key key/c] [mods (listof symbol?)]
                        [#:os os (or/c 'macosx 'windows 'unix) (current-key-os)]) any/c]{The chord of a key-down.}
@defproc[(key-mods-on [mods (listof symbol?)] [os (or/c 'macosx 'windows 'unix)]) (listof symbol?)]{The modifiers
as they count on @racket[os]: each once, in a fixed order, Mod as Control outside macOS.}
@defproc[(key-lookup [table (and/c hash? immutable?)] [key key/c] [mods (listof symbol?)]
                     [#:os os (or/c 'macosx 'windows 'unix) (current-key-os)]) any/c]{What a hash from keys as written
holds for a key-down, or @racket[#f]. Where two of its keys are one chord on @racket[os], the one written without
@racket['meta] is the one meant.}
@defproc[(keymap-lookup [keymap (and/c hash? immutable?)] [key key/c] [mods (listof symbol?)]
                        [#:os os (or/c 'macosx 'windows 'unix) (current-key-os)]) (values any/c boolean?)]{What
@racket[keymap] holds for a key-down, and whether it is to extend the selection: Shift with a key that is not bound with it
is the key itself, extending.}
@defproc[(system-text-keymap [#:os os (or/c 'macosx 'windows 'unix) (current-key-os)]) (hash/c any/c symbol?)]{What the keys do in a
text on @racket[os], whatever key profile is in use.}

Keys in sequence reach an element as events. A table given to @racket[key-lookup] or @racket[keymap-lookup] may have sequences as keys. For a key that begins one, or goes on with
one, both give a value for which @racket[more-keys?] is true. The element then calls @racket[await-more-keys!] and takes the event.
The next key comes as a @racket[key-event] of the type @racket['key-sequence], and the same lookup of it knows those before. An element that does not
know the type leaves the event alone, and the key is lost to no other element.

@defproc[(shortcut-keys [s shortcut/c]) (listof key-spec/c)]{The keys of a shortcut, one after the other: one, or those of a sequence.}
@defproc[(shortcut-pressed [s shortcut/c] [key key/c] [mods (listof symbol?)]
                           [#:os os (or/c 'macosx 'windows 'unix) (current-key-os)]) any/c]{@racket[#t] when this key-down, after those before it, is all of
@racket[s]; a value for which @racket[more-keys?] is true when @racket[s] goes on after it; else @racket[#f].}
@defproc[(more-keys? [v any/c]) boolean?]{Whether a lookup says that a sequence goes on.}
@defproc[(await-more-keys!) void?]{Has the window wait for the next key of a sequence, when the element takes this one.}
@defproc[(shortcut-matches? [s (or/c #f pair?)] [key key/c] [mods (listof symbol?)]
                            [#:os os (or/c 'macosx 'windows 'unix) (current-key-os)])
         boolean?]{Whether a key-down of @racket[key] with @racket[mods] is @racket[s]: whether the two are one
@racket[key-chord].}
@examples[#:eval ev
(key-chord '(shift meta #\S) #:os 'macosx)
(key-chord '(shift meta #\S) #:os 'windows)
(equal? (pressed-chord #\s '(control) #:os 'unix) (key-chord '(meta #\s) #:os 'unix))
(shortcut-matches? '(meta #\o) #\o '(control) #:os 'unix)
(keymap-lookup (default-text-keymap #:os 'macosx) 'left '(alt shift) #:os 'macosx)
(keymap-lookup (default-text-keymap #:os 'windows) 'left '(control) #:os 'windows)]

@subsection{The editing commands}
@declare-exporting[rally]

The usual commands of an Edit menu, made once: a list for a menu of a menu bar, a @racket[toolbar] or a
@racket[#:context-menu]. A text field and a text view open it at a right press, at the Menu key and at Shift-F10.

@defproc[(edit-menu [#:commands commands (listof edit/c) edit-commands]
                    [#:keymap keymap (and/c hash? immutable?) (default-text-keymap)]
                    [#:run run (or/c #f (-> edit/c any)) #f]) (listof (or/c action? 'separator))]{The
standard editing commands as a list of @tech{actions} and separators: those in @racket[commands], in the
usual order whatever theirs is, in Rally's words (@racket[current-words]), each with the key @racket[keymap] has for it. The element with
the focus runs them, or the one that a context menu opens at, and a command is grey when that element has nothing for it to do.
Where the element with the focus takes no such command, as a button that was just clicked, @racket[run] is given its name. An
application with one text runs it there, with @racket[text-view-run!]. Without a @racket[run] the command is not enabled then. Put more before it or after it
for a menu that has both.}
@defthing[edit-commands (listof edit/c)]{All of them, in the order of the menu.}

@examples[#:eval ev
(define spelling (list (action 'fix "receive" #:run void) menu-separator))
(define note (text-field "recieve" #:context-menu (lambda () (append spelling (edit-menu #:commands '(cut copy paste))))))
(map (lambda (entry) (if (action? entry) (action-title entry) entry)) (edit-menu))
(define find (action 'find "&Find" #:keys '((meta #\f)) #:run void))
(define bar (menu-bar (bar-menu "&Edit" (edit-menu) menu-separator find)))]

@subsection{Rally's own words}
@declare-exporting[rally]

Every word that Rally itself shows, or tells a screen reader, is in one table. All the others are the application's.

@defparam[current-words words words/c]{The words to say in place of the English ones. A word it leaves out is said in English.
Set it before the first window opens.}
@defthing[english-words words/c]{All of Rally's words, each by its name.}
@defthing[words/c flat-contract?]{An immutable hash from names in @racket[english-words] to strings. A text has @tt{~a} where
the English one does: something is put in there, such as the application's name. In place of a string there may be a procedure
that takes what is put in and returns the text, for a language with more plurals than English: @racket['too-many-decimals] and
@racket['recover-many] give it a whole number, for @racket[plural].}

@examples[#:eval ev
(hash-ref english-words 'select-all)
(parameterize ([current-words (hasheq 'select-all "Alles auswählen")])
  (map (lambda (entry) (if (action? entry) (action-title entry) entry)) (edit-menu #:commands '(copy select-all))))]

@subsection[#:tag "drag"]{Drag and drop}
@declare-exporting[rally/element rally/transfer]

Any element can be dragged from, and any element can take what is dropped on it. @racket[#:drag] is asked when a left press in the
element has moved a few pixels, with the place of the press, and answers with a @racket[drag] or @racket[#f]. @racket[#:drop] is a
@racket[drop-target]. The nearest element under the pointer that takes the drag is its target; it has the state
@racket['drop-target], which an @tech{element style} can show. Escape ends a drag, and so does letting go where nothing takes it.
A list or another view that scrolls does so while a drag is held near its edge. A @racket[text-field] and a @racket[text-view]
drag their selection and take text by themselves.

A drag may leave the window, for another window of the program or for another application, and a target may be given text or files from
one. Neither needs code of its own. Other applications see a drag's text and files, or the forms of its @tech{clip}; its @racket[value] goes only to the program's
own windows. What comes from another application is offered as a copy, and as a move only when the person holds the key for that,
Command on macOS and Shift elsewhere, so that a drop never takes something away from where it was by accident. Under Wayland
such a move may still give a copy. On Windows a drag begun with a finger or a pen stays in its window.

Dragging is hard or impossible for some people, and a screen reader's user cannot do it. Give what it does as a command or a key too.

@examples[#:eval drag-ev
(define basket (signal "Basket"))
(define (fruit name)
  (text name #:drag (lambda (x y) (drag (drag-data #:text name)))))
(define shop
  (column (fruit "Pear") (fruit "Plum")
          (button basket
                  #:drop (drop-target
                          #:over (lambda (e) (and (drag-data-text (drop-event-data e)) 'copy))
                          #:on-drop (lambda (e action)
                                      (signal-set! basket (format "Basket: ~a" (drag-data-text (drop-event-data e)))))))))
(define t (make-headless shop #:theme test-theme))
(drag! (find t #:name "Plum") (find t #:role 'button))
(signal-ref basket)]

@defproc[(drag-data [#:text text (or/c #f string?) #f] [#:files files (listof path-string?) '()]
                    [#:clip clip (or/c #f clip?) #f] [#:value value any/c #f])
         drag-data?]{What is dragged, in one or more forms; at least one is needed. @racket[value] is any Racket value, for the
program's own targets, and never leaves the program.}
@deftogether[(@defproc[(drag-data? [v any/c]) boolean?] @defproc[(drag-data-text [d drag-data?]) (or/c #f string?)]
              @defproc[(drag-data-files [d drag-data?]) (listof string?)]
              @defproc[(drag-data-value [d drag-data?]) any/c])]{The parts that are at hand. The files are complete paths.}
@defproc[(drag-data-forms [d drag-data?]) (listof clip-form/c)]{Every form of what is dragged, which is known at once, so
@racket[#:over] decides by them. A drag of files that are not written yet has @racket['files] here and none in
@racket[drag-data-files]: an attachment out of Mail or Outlook, or a picture out of Photos.}
@defproc[(request-drag-data [d drag-data?] [wanted (listof clip-form/c)] [on-answer (-> (or/c #f clip-form/c) any/c any)]
                            [#:folder folder (or/c #f (and/c path-string? complete-path?)) #f]) any]{Asks for the first of
@racket[wanted] that can be had, as @racket[request-clipboard] does. @racket[on-answer] is called once, at once or later on
the interface thread, with the form and its value, or with @racket[#f] twice. Ask while @racket[#:on-drop] runs: afterwards
the system lets go of what was dropped. Files that were only promised are written to @racket[folder] first, or to a new
temporary folder that is then the program's to delete; that can take as long as a download.
@racketblock[
(drop-target #:over (lambda (e) (and (memq 'files (drag-data-forms (drop-event-data e))) 'copy))
             #:on-drop (lambda (e action)
                         (request-drag-data (drop-event-data e) '(files)
                                            (lambda (form files) (when form (attach! files))))))]}
@defproc[(drag [data drag-data?] [#:actions actions (non-empty-listof drop-action/c) '(move copy)] [#:preview preview (or/c #f element?) #f]
               [#:on-end on-end (-> (or/c #f drop-action/c) any) void] [#:within-window? within-window? boolean? #f]) drag?]{A drag of
@racket[data]. @racket[actions] are what the source allows. @racket[preview] is a new element, shown beside the pointer.
@racket[on-end] is called after the target has the data, with what was done, or with @racket[#f] when nothing took it; a source takes
away what was moved there. With @racket[within-window?] the drag is not offered to anything outside the window.}
@deftogether[(@defproc[(drag? [v any/c]) boolean?] @defproc[(drag-dragged [d drag?]) drag-data?]
              @defproc[(drag-actions [d drag?]) (non-empty-listof drop-action/c)] @defproc[(drag-preview [d drag?]) any/c]
              @defproc[(drag-on-end [d drag?]) (-> (or/c #f drop-action/c) any)]
              @defproc[(drag-within-window? [d drag?]) boolean?])]{The parts of a drag, for a host.}
@defproc[(drop-target [#:over over (-> drop-event? (or/c #f drop-action/c))] [#:on-drop on-drop (-> drop-event? drop-action/c any)]
                      [#:on-leave on-leave (-> any) void]) drop-target?]{What an element takes. @racket[over] is called at each move over
the element, and says what a drop there would do, or @racket[#f] to leave the drag to what the element is in. It must be quick. An
action the source does not allow counts as @racket[#f]. @racket[on-drop] is called with the action when the drop comes.
@racket[on-leave] is called when the element stops being the target, by a drop too, before @racket[on-drop]: a mark made in
@racket[over] is taken away there.}
@deftogether[(@defproc[(drop-target? [v any/c]) boolean?] @defproc[(drop-target-over [t drop-target?]) procedure?]
              @defproc[(drop-target-on-drop [t drop-target?]) procedure?]
              @defproc[(drop-target-on-leave [t drop-target?]) procedure?])]{}
@defstruct*[drop-event ([data drag-data?] [x real?] [y real?] [actions (non-empty-listof drop-action/c)]
                        [mods (listof (or/c 'shift 'control 'alt 'meta))])]{A drag over an element: what is dragged, where in the element,
what the source allows, and the modifiers held.}
@defproc[(drop-event-action [e drop-event?]) drop-action/c]{The action a person asks for, for a target that takes either: a copy
while the system's key for it is held, Option on macOS and Control elsewhere, or else a move; and only what the source allows.}
@defthing[drop-action/c flat-contract?]{@racket['move] or @racket['copy].}

@subsection[#:tag "owners"]{Views from other code}
@declare-exporting[rally/owners]
@defmodule[rally/owners #:no-declare]

A program may show views that it did not write: an extension's panel, or a preview that somebody else's module draws. Give each
such part an @deftech{owner}, a value that says whose code it is, and show its view with @racket[owned-view]. Then

@itemlist[
@item{what that code makes is the owner's: elements, @tech{inputs} and the elements made from them later, actions, observers, timers, and the threads it starts. The @tech{invoker} is told
the owner with each call, so the program can name the part at fault;}
@item{what it raises, also while its view is laid out or painted, costs its own view and nothing else of the window;}
@item{one call that takes longer than the owner's limit is ended;}
@item{it reaches its own view and no further. Walking up the tree stops at the edge, and what reads or drives the rest of the window is
refused.}]

This guards against mistakes. It does not stop an attacker: the code runs in the program's own process, and may require any module there
is. Code that is not to be trusted belongs in another place, or in another process, that describes its view
(@secref["views-as-data"]).

@constructor-entry[(rally/private/elements/owned-view owned-view) ([owner owner?] [make-view (-> (or/c element? inputs?))]) owned-view?]{
Shows the element that @racket[make-view] returns, called at once as @racket[owner]'s code. What the view paints ends at its bounds. When
@racket[make-view] raises, the @tech{invoker} is told, and the view is empty and takes no room. Accepts @seclink["common-properties"]{every common property}.}
@defproc[(owned-view? [v any/c]) boolean?]{}
@defproc[(owned-view-made? [v owned-view?]) boolean?]{Whether there is a view, for a program that shows something else where there is none.}

@examples[#:eval owner-ev
(define notes (make-owner "Notes" #:limit 500))
(define theirs
  (owned-view notes
    (lambda ()
      (column (button "Look it up" #:action (lambda () (error "nothing found")))))))
(define h (make-headless (column (text "My window") theirs) #:theme light-theme))
(define (telling thunk default what)
  (with-handlers ([exn:fail? (lambda (e)
                               (printf "~a: ~a\n" (invocation->string what) (exn-message e))
                               default)])
    (thunk)))
(define look-it-up (car (element-children (car (element-children theirs)))))
(parameterize ([current-invoker telling])
  (root-focus! (headless-root h) look-it-up)
  (headless-key! h 'enter))
(element-root look-it-up)
(eval:error (call-as-owner notes (lambda () (root-element (headless-root h)))))
(call-as-owner notes (lambda () (eq? (element-root look-it-up) (element-parent look-it-up))))]

An owner's code can do this in the window it is shown in:

@itemlist[
@item{@racket[element-parent], @racket[element-ancestors] and @racket[element-root] stop at the edge of its view.}
@item{@racket[root-focused], @racket[root-hit], @racket[root-hovered], @racket[root-caret-rect] and @racket[root-overlays] tell of what is
its own, and give @racket[#f] or leave out the rest.}
@item{@racket[focus!], @racket[root-focus!], @racket[root-open-overlay!], @racket[root-close-overlay!], @racket[root-dismiss-overlay!] and
@racket[fire!] take its own elements only. An event that it fires is not heard outside its view, and an overlay that it opens is not
@racket['modal].}
@item{Everything else that takes a @tech{root} raises, unless the whole root is the owner's own, as in a test it runs.}
@item{What sets something for the whole program raises: @racket[set-theme-source!], @racket[current-invoker],
@racket[current-watchdog-limit], @racket[current-watchdog-action], @racket[set-menu-bar!], @racket[set-app-name!], @racket[set-tray!],
@racket[set-global-key!], @racket[set-paste-check!], @racket[quit-application!], @racket[open-door], @racket[open-inspector] and
@racket[rally-reload!].}]

Rally's controls work in such a view as anywhere: a @racket[choice] opens its list, and a @racket[dialog] covers the window. The clipboard,
files, notifications and windows of its own are open to an owner's code too. The program can decide which pastes an element takes, with
@racket[set-paste-check!].

@subsubsection[#:style 'unnumbered]{Owners, from @racketmodname[rally] and @racketmodname[rally/element]}
@declare-exporting[rally/element rally/owners]

@defproc[(make-owner [name any/c] [#:custodian custodian custodian? (make-custodian)] [#:limit limit (or/c #f (and/c real? positive?)) #f])
         owner?]{An owner. @racket[name] is for the program's reports. The owner's code runs under @racket[custodian], so its threads and
ports end with it. @racket[limit] is how many milliseconds one call of its code may take on the @tech{interface thread}. A call that
goes on is ended after at most twice as long: @racket[current-watchdog-action].}
@deftogether[(@defproc[(owner? [v any/c]) boolean?]
              @defproc[(owner-name [o owner?]) any/c]
              @defproc[(owner-custodian [o owner?]) custodian?]
              @defproc[(owner-limit [o owner?]) (or/c #f (and/c real? positive?))])]{}
@deftogether[(@defproc[(close-owner! [o owner?]) void?]
              @defproc[(owner-closed? [o owner?]) boolean?])]{Shuts its custodian down. From then on Rally calls none of the owner's
code, and its view stays as it was last. Take the view out of the window, or put another in its place.}
@defproc[(call-as-owner [o owner?] [thunk (-> any)]) any]{Runs @racket[thunk] as the owner's code. @racket[owned-view] does so for a view;
use this to start what has none.}
@deftogether[(@defproc[(value-for-owner [o owner?] [contract contract?] [v any/c] [#:name name any/c #f]) any]
              @defproc[(value-from-owner [o owner?] [contract contract?] [v any/c] [#:name name any/c #f]) any])]{Gives @racket[v] under
@racket[contract], between the program and the owner's code. With @racket[value-for-owner] the program gives it to the owner's code, and with
@racket[value-from-owner] the owner's code gave it to the program. When either breaks the contract, then or in a later call, the error blames
that one by name, and @racket[fault-owner] answers it. @racket[name] is what the error calls the value.}

@examples[#:eval owner-ev
(require racket/contract/base)
(define mail (make-owner "Mail"))
(define send! (value-for-owner mail (-> string? void?) (lambda (to) (printf "sent to ~a\n" to)) #:name 'send!))
(send! "Ada")
(eval:error (send! 7))]

@defproc[(set-paste-check! [check (or/c #f (-> element? (or/c 'person 'program) any/c))]) void?]{Sets what is asked before an element
takes a paste: a text field, a text view, or the editor of a grid's cell. When @racket[check] gives @racket[#f], or raises, nothing is
pasted and the clipboard is not read. There is one check for the whole program, and an owner's code cannot set it. With @racket[#f], as at
first, every paste is done.

@racket[check] gets the element, whose @racket[element-owner] says whose it is, and who asked. That is @racket['person] for

@itemlist[
@item{the system's key for Paste, or for Paste as Plain Text, whatever the element's keymap has for it;}
@item{an entry of a menu, or a button, that is called Paste as Rally calls it, and whose action is Paste. A button or a menu strip that has
an owner does not count, whatever it is called.}]

It holds for one paste, into the element that hears of the key or the choice. Every other paste is @racket['program]: one that
@racket[text-view-run!], another key or another button does, one that code does while the person pastes somewhere else, one that a client of
a @tech{door} has done, and one from input that an owner's code makes up. A command that is chosen in a command palette is one too.

What it does not do:

@itemlist[
@item{It is asked about pastes into elements only. Code that calls @racket[request-clipboard-text], @racket[request-clipboard] or
@racket[current-clipboard] reads the clipboard without being asked about, so a program that keeps other code from the clipboard has to
withhold those as well.}
@item{It can tell other code's elements from the program's only by their owner. A view that is shown without @racket[owned-view], and not made
in @racket[call-as-owner], counts as the program's own.}
@item{An owner's code can focus its own field, and the person's next paste goes there.}
@item{Like all of this section it guards against mistakes, and does not stop an attacker, whose code runs in the same process.}]}

@examples[#:label "An add-on's elements take only what the person pastes:" #:eval owner-ev
(define album (call-as-owner notes (lambda () (text-view (make-editor-state "")))))
(set-paste-check! (lambda (el who) (or (eq? who 'person) (not (element-owner el)))))
(define (album-after paste!)
  (parameterize ([current-clipboard (memory-clipboard "a stamp")]) (paste!))
  (editor-state-string (text-view-document album)))
(album-after (lambda () (call-as-owner notes (lambda () (text-view-run! album 'paste)))))
(define window (make-headless album #:width 200 #:height 100))
(root-focus! (headless-root window) album)
(album-after (lambda () (headless-key! window #\v #:mods '(meta))))
(eval:error (call-as-owner notes (lambda () (set-paste-check! #f))))
(set-paste-check! #f)]
@defproc[(current-owner) (or/c #f owner?)]{Whose code is running: @racket[#f] for the program's own.}

@subsection[#:tag "live"]{Changing a running program: @racketidfont{rally/dev}}
@defmodule[rally/dev]

What a program's author uses while the program is being written: its code changed while it runs, and the inspector.
@racketmodname[rally] has none of it, and a program that does not require this module does not load it. A program with a
@racket[reloadable] in it requires this module also when it is finished.


While you write an application, run it with

@commandline{racket -l- rally/live app.rkt argument ...}

instead of @exec{racket app.rkt argument ...}. Each time you save one of its files, the change shows in the open window, and
what you typed, chose and scrolled to is kept. The files are those in the directory of @filepath{app.rkt} and
below it; @DFlag{under} @italic{dir} adds another directory. What was loaded, and what is wrong with a file that does
not load, is written to the error port. The old code stays until the file is right.

@itemlist[
@item{A changed @racket[define-element] applies to every element of that type.}
@item{A changed view shows where it stands in a @racket[reloadable]. Put one around each call of a view that you want to see
change, such as the content of the window, or each page of it.}
@item{A changed theme shows in each window that can make it anew: one that was given a procedure as its @racket[#:theme], such as
@racket[(lambda () my-theme)], or @racket[#:follow-appearance]. Rally's own themes are not reloaded.}
@item{A changed function is what every caller calls from then on.}]

The file is loaded again, and so is each of the application's that requires it, directly or not. The @racketid[main]
submodule is not run again, so your windows stay. Definitions run again and get new values, except that:

@itemlist[
@item{a @racket[signal] keeps its value, whether it is defined in a module or in a view, until you edit its definition;}
@item{what is defined with @racket[define-once], or kept with @racket[view-state], stays;}
@item{what the person did to a control that no signal holds stays, such as where a list is scrolled to, or what was typed in a @racket[text-view] with a
@racket[text-document] in the code, until you edit that text;}
@item{a module's structure types stay the same types while their names and the number of their fields do. After you add or remove a field,
start the application again.}]

An application that is started as usual has none of this, and pays nothing for it.

@subsection[#:tag "prompt"]{A prompt in the running program}
@declare-exporting[rally/dev]

@commandline{racket -l- rally/live --prompt app.rkt}

opens your program and a prompt in the terminal. What you type there is evaluated in the program as it runs, inside the module @filepath{app.rkt}: its private
names are there, a signal that you set shows in the window at once, and a definition replaces the program's own until the file is loaded again.
It is for you while you write the program: @exec{raco rally-bundle} refuses to pack it.

@verbatim|{> (signal-set! count 41)
41
> ,find button Add
$1 button “Add”
> (property $1 'enabled?)
#t}|

@itemlist[
@item{@litchar{,windows}, @litchar{,tree} and @litchar{,find} show what the windows hold, and number each element: @litchar{$1} is that element from then on, in any expression. A
result that is an element gets a number too. @litchar{,pick} waits until you click one in the window.}
@item{@litchar{,props} and @litchar{,source} say where an element's properties came from and which lines made it.}
@item{@litchar{,value} @italic{expression} shows a value as a tree in a window's prompt, and prints it here. Structs of the program show what they hold, also those that are opaque.}
@item{@litchar{,errors} shows what went wrong in callbacks, and @litchar{,reload} loads changed files now.}
@item{@litchar{,in} @italic{file} moves the prompt into another module of the program.}
@item{Expressions run on the interface thread, so they may touch elements, and the windows wait for them. @litchar{,bg} @italic{expression} runs on a thread of its own.
Control-C ends an evaluation, never the program; @litchar{,stop} ends a callback of the program that does not come back.}
@item{@litchar{,help} lists them all, and @litchar{,quit} ends the program.}]

@racketidfont{rally-kit/prompt-window} has the same prompt in a window beside yours.

@exec{rally/live} has these options for tools as well: @DFlag{door} @italic{name} opens a door (@secref["door"]) under that name, which also tells where an element was made and sends pictures of
the windows; @DFlag{door-directory} @italic{folder} says where its file goes; @DFlag{hidden} keeps the windows off the screen; and @DFlag{ends-with-input} ends the program when its standard input does.
@secref["door-mcp"] has the tools that use them.

@subsection[#:tag "module-rally-prompt"]{A prompt of your own: @racketidfont{rally/prompt}}
@defmodule[rally/prompt]

What the prompt is made of, for another place to type in (rally #474). A program that requires this module is refused by @exec{raco rally-bundle}.

@defproc[(make-prompt [file path-string?] [#:out out output-port? (current-output-port)]
                      [#:look look (or/c #f (-> any/c (-> any/c (or/c #f (listof symbol?))) inspector? any)) #f]
                      [#:limit limit (or/c #f (and/c real? positive?)) #f]) prompt?]{A prompt in the module in @racket[file], which @exec{rally/live} loaded. It writes to @racket[out]; a picture as itself
where that port takes values (@racket[write-special]). @racket[look] is what @litchar{,value} calls, with the value, a procedure that gives the names of a struct's fields, and an inspector that opens the program's structs.
An evaluation that holds up the windows for more than @racket[limit] milliseconds is ended.}
@defproc[(prompt? [v any/c]) boolean?]{Whether @racket[v] is a prompt.}
@defproc[(prompt-enter! [prompt prompt?] [text string?]) void?]{Does what was typed, and returns when it is done. Call it on a thread that is not the interface's.}
@defproc[(prompt-whole? [prompt prompt?] [text string?]) boolean?]{Whether every expression in @racket[text] is closed, so that Return should enter it.}
@defproc[(prompt-windows [prompt prompt?]) (listof window?)]{The program's windows, without the prompt's own.}
@defproc[(prompt-own-window! [prompt prompt?] [window window?]) void?]{Says which window it is typed in: @litchar{,windows} and the other commands leave it out.}

@subsection{Views and state that can be reloaded}
@declare-exporting[rally/dev]

@defform[(reloadable id body ...+)]{What @racket[body] makes, an element or an element's inputs, in a place of its own.
The place is made again when code that the names in @racket[body] lead to has changed. It is laid out as the element in it
would be, and nothing outside it is laid out or painted again unless its size changes. @racket[id] names it in the result
of @racket[rally-reload!].

The state of the elements before passes to those that take their places: what a person set, the focus, a text and its caret, a
scroll position. An element is matched by its key, or else as the next one of its type.

@racket[body] is best a call of a view function. The body itself is part of the code around it, so an edit of it shows when
that code runs again. In a program that is not being developed the form is @racket[(let () body ...)].}

@defproc[(view-state [key any/c] [make (-> any)]) any]{In a @racket[reloadable]'s body, or a view that it calls: the value of
@racket[(make)] from the first time, each time that the place is made again. @racket[key] tells it from the others in the
same place. A signal needs none of this when it is defined with @racket[(define name (signal v))]. Elsewhere it is
@racket[(make)].}

@defform[(define-once id expr)]{As @racket[(define id expr)] at a module's level, except that @racket[id] keeps its value when the
module is loaded again, until this definition is edited. For a cache or a connection, say.}

@subsection{Loading and reloading}
@declare-exporting[rally/dev]

These are what @exec{rally/live} is made of, for a program that reloads parts of itself, such as its extensions.

@defproc[(live-require [path path-string?] [#:under dirs (listof path-string?) (list (code:comment "path's directory"))]) void?]{
Runs the module in the file @racket[path], as @racket[(dynamic-require path #f)] does, so that it and the modules it requires
from @racket[dirs] and below can be loaded again.}

@defparam[current-live-redefinition? on? boolean?]{Whether the program is being developed: whether a @racket[reloadable] made
now can be made again. On while @racket[live-require] runs the module; set it for the whole program, as @exec{rally/live}
does, when views are made after that too. @racket[#f] unless set.}

@defproc[(rally-reload!) reloaded?]{Loads the files that have changed since, and what requires them, and brings every element up
to date. Call it on the interface thread. The windows show the change at their next frame.}

@defstruct*[reloaded ([files (listof path?)] [types (listof symbol?)] [views list?] [problems list?]) #:transparent]{What a
reload did: the files loaded, the names of the element types replaced, the ids of the @racket[reloadable]s made again, and
the exceptions raised on the way. Each of those has gone to the @tech{invoker} as well.}

@deftogether[(@defproc[(undo-code-change!) reloaded?] @defproc[(redo-code-change!) reloaded?])]{Runs the code from before the last save that changed any, as an editor's undo
does with a text, and so on back; and forward again. One undo takes back all files that were loaded together. The files stay as they are, so what runs is then not what is in them, and the next save
of any of them brings back what all of them say. What the program holds stays, as at a reload. With nothing to undo it does nothing.}
@defproc[(code-changes) (values exact-nonnegative-integer? exact-nonnegative-integer? (listof path?))]{How many times the code can be undone, how many times done again, and the files that
run with other code than they have on the disk.}

@defproc[(element-sources [el element?]) (listof srcloc?)]{Where @racket[el] was made: the calls in the program's code that were
going on then, the innermost first. A button's is the call of @racket[button], and then the call of the view that it is in.
For an element that code outside of @racket[live-require]'s directories made, and in a program that is not being developed, it is at most one: the
call of its constructor, or of the control that it is a part of. Errors say that place too, as @tt{called at} and @tt{made at}.}

@examples[#:eval live-ev
(define dir (make-temporary-file "live~a" 'directory))
(define file (build-path dir "hello.rkt"))
(define (save! greeting)
  (call-with-output-file file #:exists 'truncate
    (lambda (out)
      (fprintf out "#lang racket/base\n(require rally rally/dev)\n")
      (fprintf out "(provide app)\n(define (view) (text ~s))\n" greeting)
      (fprintf out "(define (app) (reloadable 'hello (view)))\n"))))
(save! "Hello")
(current-live-redefinition? #t)
(live-require file)
(define page ((dynamic-require file 'app)))
(define (shown) (property (car (element-children page)) 'text))
(shown)
(save! "Good morning")
(reloaded-views (rally-reload!))
(shown)
(srcloc-line (car (element-sources (car (element-children page)))))
(delete-directory/files dir)]

@subsection{Running an application so}
@declare-exporting[rally/dev]

@defproc[(run-live [path path-string?] [#:under dirs (listof path-string?) (list (code:comment "path's directory"))]
                   [#:arguments arguments (listof string?) '()]
                   [#:loaded loaded (-> any) void]) any]{
What @exec{racket -l- rally/live} does: runs the application in the file @racket[path], its @racketid[main] submodule
included, with @racket[arguments] as its command line, and calls @racket[rally-reload!] each time a file is saved.
@racket[loaded] is called when the module is there, before its @racketid[main] submodule runs. Returns when the @racketid[main] submodule does.}

@subsection[#:tag "inspector"]{Looking inside a window}
@declare-exporting[rally/dev]

The inspector is a second window that shows what a window of your program is made of. In a program run with
@exec{rally/live}, press Command-Option-I on macOS, or Ctrl-Alt-I elsewhere, in the window you want to look at. The same keys close it.

On the left is the tree of the window's elements. Choose one there, or turn on @italic{Pick} and click it in your window, which
does not get that click. Your window shows an outline round it, and the pages on the right say:

@itemlist[
@item{@italic{Properties}: each value, and whether it came from an argument, a signal, the style, the context or the default;}
@item{@italic{Layout}: where it is, and what size it was allowed;}
@item{@italic{Accessibility}: what a screen reader gets;}
@item{@italic{Source}: the lines of code that made it, the innermost call first. Return or a double click opens one;}
@item{@italic{Why}: each time that a change of a signal reached it, with the property, the signal's values before and after, and what set it;}
@item{@italic{Changes}: what the program did, step by step (below);}
@item{@italic{Events}: the latest events of the window, and which element took each;}
@item{@italic{Frames}: the time each of the latest frames took, how many elements were laid out and painted, and how much of the window was drawn.}]

@bold{Stepping back.} @italic{Changes} lists the last 200 steps: each call of your code that changed a signal, such as a button's action or a timer, with the values before and after. The list below shows
the elements that followed it; Return goes to one. @italic{Back} and @italic{Forward} give the signals the values they had a step earlier or later, and Return on a step the values after it. The window
shows that state, and works. What you do next goes on from there, and the steps you went back over stay in the list, so you can return to them.

Only signals go back. A file that was saved and a message that was sent stay so, and an observer of yours is called as for any change: one that saves a file saves it again. So does what an element
keeps for itself stay, such as a scroll position or a text that no signal holds. A value that can be changed in place, such as a mutable hash, is marked, since it may not be what it was. A signal is
shown under the name of its definition, or the one that @racket[#:name] gives it.

After a save has changed the running code, @italic{Undo code change} below the list runs the code from before it (@racket[undo-code-change!]).

The record begins with the program in one run with @exec{rally/live}, and otherwise when @italic{Record} is turned on, or by @racket[record-changes!].

To open a line in your editor, set the environment variable @envvar{RALLY_EDITOR} to its command, with @litchar{~a} for the
file and then for the line, such as @litchar{code -g ~a:~a}. Without it the file and line go to the clipboard.

@defproc[(open-inspector [w (or/c window? root?)] [#:at el (or/c #f element?) #f]) void?]{Opens the inspector for @racket[w], a window that @racket[open-window] gave or its root, or closes the one that is open, for a
menu command, say. With @racket[#:at] it opens with that element of the window chosen, and one that is open stays. Where elements were made is known only in a program run with @exec{rally/live}.}
@defproc[(record-changes! [on? any/c] [#:most most exact-positive-integer? 200]) void?]{Begins the record of changes that the inspector shows, of the last @racket[most] steps, or ends it and lets go of all in it. The record
holds the signals that changed, with their values, and so keeps them from being collected. A program without one pays nothing for it.}
@defparam[current-source-opener open (-> srcloc? (or/c #f string?))]{What opens a line of code. It gives a line to show in the
inspector, or @racket[#f].}

@include-subsection["application.scrbl"]
@include-subsection["clipboard.scrbl"]
@include-subsection["printing.scrbl"]
@include-subsection["services.scrbl"]

@section[#:tag "module-rally-text"]{Texts without a window: @racketidfont{rally/text}}
@defmodule[rally/text]

A program that works on texts and shows none, such as a server, a command-line tool, or the part of an application that knows nothing
of its windows. It loads no element, no host and nothing that draws. It provides the text model, whose manual is a book of its own: texts,
changes, markers and selections, properties, decorations, editor states, edits of a plain string, finding and replacing, HTML and RTF, and rich text, which is paragraphs with
attributes and tables. Undo is for any kind of data: a history of the program's own, with a queue for each source, takes every value
that has changes (@racket[gen:change]), and there are kinds of change for lists, tables by key and parts side by side.

@racketmodname[rally/editor] provides the same names, which are the same structures, and adds the text view, so a program with a view
requires that one alone. Only @racket[edit], @racket[normalize-edits], @racket[apply-edits] and @racket[map-position], which work on strings, are
here and not there. Decorations are what a view shows of a text; a program with no window can compute them for a view elsewhere.

@examples[#:eval ev #:label "A letter with a table, made and changed with no editor in sight:"
(define letter-text
  (rich-text (string->rope "Prices:\n") empty-property-set))
(define-values (put-in _selection) (insert-table letter-text 8 (table-text '(("Tea" "30") ("Coffee" "45")))))
(define-values (with-prices take-out) (change-apply put-in letter-text))
(for/list ([row (text-table-rows (text-table-at with-prices 8))])
  (for/list ([cell (text-table-row-cells row)])
    (rope-ref-string (rich-text-rope with-prices) (text-table-cell-from cell) (text-table-cell-to cell))))
(define-values (as-before _again) (change-apply take-out with-prices))
(rope->string (rich-text-rope as-before))]

@section[#:tag "module-rally-editor"]{Editing text: @racketidfont{rally/editor}}
@defmodule[rally/editor]

An application that edits text: the text view, its styles, decorations and keys. It also provides all of the text model, which has a manual of its own: a text there is a @racket[rope?].

@subsection[#:tag "text-view"]{Texts of many lines}
@declare-exporting[rally/editor]

A text view shows a document of the @racketmodname[rally-text/main] package, of any size, to read and to edit.
Only the rows in view are laid out and drawn. It has selection, the clipboard, undo, inline input methods and text of
either direction, and screen readers read its rows.

@examples[#:eval ev #:label "A program types into one, as a person would:"
(define heard (signal "nothing yet"))
(define letter
  (text-view (text-document "Dear all,\n")
             #:on-change (lambda (document transaction)
                           (signal-set! heard (editor-state-string document)))))
(define letter-window (make-headless letter #:width 300 #:height 120 #:theme light-theme))
(root-focus! (headless-root letter-window) letter)
(text-view-run! letter 'text-end)
(for ([c (in-string "Hello")]) (headless-key! letter-window c))
(signal-ref heard)
(text-view-run! letter 'undo)
(editor-state-string (text-view-document letter))]

@constructor-entry[(rally/private/elements/text-view text-view) #:content (document) ([document (or/c editor-state? signal?) (text-document)])
                   element?]{A view of @racket[document]. Each edit is reported to @racket[on-change] with the new document and the
transaction that made it. Given a signal, the view shows the signal, so the caller stores the new document. Two views of
one signal edit one text, each with its own caret, selection and scroll: a view given a document that it did not make
moves its places by what changed. A caller that does not store the new document has refused the edit, and the caret, the
selection and the scroll are as they were before it.

What changed in a document that the view did not make it works out from the two texts, as one edit from the first
difference to the last. An application that keeps the text and its undo itself knows more, and says it with
@racket[change]: the transaction that leads from the document before to the one it gives now. The caret, the selection
and the decorations then keep their places between several edits, and when the transaction has a selection, that becomes the view's and is
scrolled into sight, as after an Undo. Of two views of one text, give a selection only to the one that is to go there. @racket[on-change] is not called.
Set the document and the change in one @racket[with-transaction], or make both from one signal. Each transaction is
used once, and only when it starts at the text the view holds and gives the new one; otherwise it is ignored, so an old
one may stay. It may start at any document with that text.

@examples[#:eval ev #:label "The application makes two edits at once, and the caret between them stays with its word:"
(define shown (signal (text-document "red cat, red dog")))
(define made (signal #f))
(define pets (text-view shown #:change made))
(define pets-window (make-headless pets #:width 300 #:height 60 #:theme light-theme))
(text-view-select! pets 8 8)
(define (apply-edits! edits)
  (define before (signal-ref shown))
  (define edit (make-transaction before #:changes edits))
  (with-transaction
    (signal-set! shown (apply-transaction before edit))
    (signal-set! made edit)))
(apply-edits! '((0 3 "black") (9 12 "black")))
(text-view-selection pets)]

@racket[decorations] are this view's own (see @secref["text-decorations"]); what the document's extensions provide is
shown in every view of it. Decorations that the application has not made anew after an edit move with the text
meanwhile. @racket[gutter] lists the columns at the left, each a name and a width in digits, and @racket[on-gutter]
is called with the column and the line, counted from 1, when one is clicked. @racket[scroll-marks] lists positions whose
lines are marked on the bar (rally #549). @racket[measure] is the widest a row may be,
in digits; the text is centred then. @racket[lines] is the height it asks for, in lines of its font. Without @racket[wrap?] the view scrolls sideways. With
@racket[pages] the text is on sheets of paper, and @racket[on-pages] is told how many (@secref["text-pages"]). With
@racket[floating] pictures and boxes stand beside, over or under the text (@secref["text-floating"]). Where a paragraph has
@racket['space-after] and the next one @racket['space-before], both are left free; with @racket[paragraph-space] @racket['larger] the larger of them is, as in Word and on
web pages. A table's end is a line break, so a text that ends with a table has an empty line below it, where a person can go on writing. Without
@racket[line-after-table?] that line does not show, and the caret stays in the table: for a view that is only a table. A finger that moves over text scrolls it where there is more than the view
shows that way, and selects where there is not. In a @racket[read-only?] view the
caret and the selection work, and edits do nothing.

The scroll bar shows how much of the text's height is above what is in view. A long text is measured for it a little at a time while
nothing else happens, so the bar may still move a little just after the text opens. In a text of more than a million characters
it goes by what was shown so far and a guess for the rest.

Text properties with the names that @racketmodname[rally-text/main] gives them, @racket['bold], @racket['link] and so
on, are shown in every view, and what is copied or dragged goes to other programs as HTML and RTF beside the plain text.
With @racket[styled?] a paste or a drop also takes them from HTML or RTF; without it, the default, pasted text takes the
style of the text around it.

With @racket[styled?] the person can style the text as well. Command-B, Command-I and Command-U (Ctrl on Windows and Linux) make what is
selected bold, italic or underlined, or no longer so when all of it is. With nothing selected they switch the style of what is typed next.
Text typed after a bold word is bold. Option-Shift-Command-V, or Ctrl-Shift-V, pastes the text alone, in the style of the text
there. The view's own menu has those, and underline, strikethrough and code
(@racket['underline], @racket['strike], @racket['code]). What a link goes to, and which headings a document has, is for the program to say: it sets the properties
@racket['link] and @racket['heading] with a @racket[rich-text-transaction]. A view with a
@racket[keymap] of its own offers those that the keymap has.
Run them from a toolbar with @racket[text-view-run!] (rally #551).

A program's own text properties cover the text they were put on. What is typed inside such a range is in it, and what is typed after
it is not, but for those named in @racket[typed-properties]: typed text, and text pasted without a style, goes on with these as it does
with bold, also in a view that is not @racket[styled?].

@racket[words] says what a word is to a double click, to the keys that go or delete by word, and to the commands (rally #877). With @racket['unicode], the
default, words are Unicode's (UAX 29), found with dictionaries where a language writes no spaces, as Chinese, Japanese and Thai: @tt{don't},
@tt{snake_case} and @tt{1,234.5} are one word each, and @tt{foo.bar} and @tt{a-b} two. With @racket['programmer] a word is a run of letters, digits,
@litchar{_} and @litchar{'} in any script: for an editor of code. A procedure says of a character whether it is of a word.

@examples[#:eval ev #:label "The same place, by either rule:"
(define (word-at-start words)
  (define view (text-view (text-document "foo.bar") #:words words))
  (text-view-run! view 'text-start)
  (text-view-run! view 'delete-word-forward)
  (editor-state-string (text-view-document view)))
(word-at-start 'unicode)
(word-at-start (lambda (c) (not (char-whitespace? c))))]

Undo and Redo go through the document's own history. A program that keeps one history of this text and other things gives @racket[on-undo]: it is called with
@racket['undo] or @racket['redo] for the key, the view's menu and a menu bar, and the document's history is not used. @racket[can-undo?] and @racket[can-redo?] then
say whether there is anything to undo or redo.

A document that is a rich text, with paragraph attributes and tables, is shown with them. Give
@racket[text-document] a @racket[rich-text-extension] among its @racket[#:extensions]: it keeps a table whole through every
edit. In a cell, Tab goes to the next one and Shift-Tab to the one before; Tab in the last cell adds a row, and elsewhere both leave the text.
A selection from one cell into another is of whole cells: typing empties them and goes into the first. They are copied as a table, and as lines with
tabs for a program that takes only text. A table that is pasted into whole cells goes into them cell by cell from the first one on, and so do lines
with tabs, and as many lines as rows are selected; rows and columns are added where there are too few. Any other text goes into the first
cell. A table pasted elsewhere stays a table, but in a cell it is a paragraph for each of its cells. Tables of other programs come in with @racket[styled?], with
their merged cells, widths, fills, lines, margins, row heights and heading rows; without it a table comes as lines with tabs. Up and Down go to the cell
above or below. A cell's @racket['fill] is a color or the name of one of the theme's. A table that says nothing of its lines has thin ones around every cell. With @racket['table-lines],
@racket['cell-margins] and the sides of a single cell (see @racket[table-text]) a table has its own, in the view, on its pages and on paper: solid, double, dashed or dotted.
Its rows may say how high they are, a cell where in it the words stand, and the table where it is. In a row that is exactly as high as it says, what does not fit
is not seen, as the caret is not when it goes there. Where a table has
no line, one who can edit the text sees a faint one, in the look of the part @racket[table-guide]; it is not in a read-only view or in a header or footer, and not printed. A table goes the way that the first letter in it is read: its first column
is at the right when that is Hebrew or Arabic, and the arrow keys go to the cell that is seen on their side. A screen reader is told of rows and cells, and of a merged cell how many it covers. As the caret comes into a
table it hears how large the table is, and then the row and column of each cell that the caret goes to. Of a line with @racket['heading] or
@racket['list-level] it hears "Heading 2", or the item's number or "Bullet", as it stands before the line: where a
@racket[line-decoration] puts another prefix there, that is what it hears. Of a prefix before any other line it hears nothing. A document that cannot have merged cells says why in
@racket[rich-text-extension]: the command @racket['merge-cells] then does nothing, @racket[text-view-refusal] gives the
reason, for a button to show, and a table is pasted with its cells apart.

@racket[on-zoom] is called with what to multiply the text's size by, when a person pinches on a trackpad or turns the wheel with
Command held (Ctrl on Windows and Linux). The program changes the @racket[#:font], as with a signal of a
@racket[text-style] whose @racket[#:size] is the zoom, and the text under the pointer stays where it is. Or it gives the view @racket[#:zoom], what
everything in the document is multiplied by: the letters, and also the indents, tab stops, borders, spaces and column widths that a rich text says. In a view with
@racket[#:pages] the sheets are that many times as large.

The numbers and bullets of a rich text's lists are drawn before the items and are not in the text, so they are not selected or copied as plain text. A screen reader is told
each. Enter in an item makes the next one, since a new paragraph takes over what is said of the one it was divided from.

@racket[lines] says how high the view asks to be where nothing else does: so many lines of its font. With @racket['all] it is as high as its text at the width it
gets, and higher or lower as the text, its letters or an element in it changes (rally #582). Give it a @racket[#:max-height] too, and it grows with what is typed up to that height and
scrolls from there on. What is around it is laid out again when its height changes, and all of the text has to be measured first, so a long
text is better in a view that scrolls by itself.

The selection can be dragged, and dropped text goes in where the pointer is, as in a @racket[text-field]. A view that is
@racket[read-only?], or whose document's filters refuse the edit, takes no drop, and what is dragged out of it is a copy.}
@defproc[(text-document [text string? ""] [#:extensions extensions list? '()]) editor-state?]{A document with undo. A
program's own edits are kept out of undo with @tt{add-to-history-annotation} (@tt{rally-text}): Undo then takes back what the
person did and leaves the program's. A @tt{history-extension} among the @racket[extensions] takes the place of the usual
one, for undo queues or a limit of the program's own. A new @racket[text-document], for another text, starts with nothing to undo.}
@defproc[(text-view? [v any/c]) boolean?]{Whether @racket[v] is a text view.}
@defidform[text-view-style-names]{For @racket[element-style]'s @racket[#:for] (@secref["style-names"]): the parts @racket[selection],
@racket[scroll-bar], @racket[table-line], whose border is the colour of the lines in a table, @racket[table-guide], whose border is that of the faint lines
where a table has none, and @racket[page] and @racket[desk], a sheet of paper and
what it lies on.}
@deftogether[(@defproc[(text-view-document [view text-view?]) editor-state?]
              @defproc[(text-view-selection [view text-view?]) (values exact-nonnegative-integer? exact-nonnegative-integer?)]
              @defproc[(text-view-state-of [view text-view?]) text-view-state?])]{What the view shows now. The selection
is its fixed end and its caret, equal when nothing is selected; of several (@secref["text-selections"]) it is the main one.}
@defproc[(text-view-select! [view text-view?] [anchor exact-nonnegative-integer?] [caret exact-nonnegative-integer?]) any]{
Selects from @racket[anchor] to @racket[caret] and shows the caret.}
@defproc[(text-view-scroll-to! [view text-view?] [position exact-nonnegative-integer?]) any]{
Shows the row that holds @racket[position] at the top, or the last page when the text ends sooner. The caret stays
where it is, in sight or not. It works before the view is first shown as well.

To bring a view back as it was, keep the last position given to @racket[on-scroll], which is called with where the top
row starts each time the view scrolls to another row, and pass it here after @racket[text-view-select!], which scrolls
to the caret. A position is a place in the text, so it holds in a window of another width. An edit made in another
view of the same text moves the place without a call: when saving, read
@racket[(text-view-state-top (text-view-state-of view))].

@examples[#:eval ev #:label #f
(define kept 0)
(define long-text (apply string-append (for/list ([i 100]) (format "line ~a\n" i))))
(define before (text-view (text-document long-text) #:on-scroll (lambda (position) (set! kept position))))
(define before-window (make-headless before #:width 200 #:height 80 #:theme light-theme))
(text-view-scroll-to! before 400)
kept
(define after (text-view (text-document long-text)))
(text-view-scroll-to! after kept)
(define after-window (make-headless after #:width 200 #:height 80 #:theme light-theme))
(text-view-state-top (text-view-state-of after))]}
@defproc[(text-view-run! [view text-view?] [command (or/c symbol? procedure?)]) boolean?]{Runs a command, a name from
@racket[text-commands] or a procedure, as its key would. The result is @racket[#f] when the command had nothing to do
here.}
@defproc[(text-view-styles [view text-view?]) (listof symbol?)]{The styles, such as @racket['bold], that all of what is selected
has, or with nothing selected those of what is typed next. A toolbar asks again after @racket[on-selection], which is also called
when a command switches a style at the caret, and after @racket[on-change].}
@defproc[(text-view-refusal [view text-view?] [command symbol?]) (or/c #f off-because?)]{Why the command of that name is off in the
document, for the @racket[#:enabled?] of its button, or @racket[#f]: the reason in @racket[rich-text-extension] for @racket['merge-cells].}
@defproc[(text-view-dispatch! [view text-view?] [tr transaction?]) any]{Applies a transaction made from
@racket[(text-view-document view)], as an edit of this view's. When it sets a selection, the caret goes there and is
scrolled into sight. When it sets none, as an edit by a program should not, the caret and the scroll stay with the
characters they were at, and so they do when that edit is undone.}

@include-subsection["text-overlay.scrbl"]
@include-subsection["text-completion.scrbl"]
@include-subsection["text-selections.scrbl"]
@include-subsection["text-pages.scrbl"]
@include-subsection["text-floating.scrbl"]

@subsection[#:tag "text-decorations"]{Decorating a text}
@declare-exporting[rally/editor]

A @deftech{decoration} says how a place in a text looks or what is shown there. The text itself is not changed, so what
is copied, saved and read aloud stays what was written. Decorations go to a view in a @racket[decoration-set], which
moves with every edit, or as a source: a procedure of the text and two positions that returns the decorations between
them, asked only about the stretches of text around the lines laid out.

@examples[#:eval ev #:label "A fold, an inlay hint and line numbers:"
(define program
  (text-view (text-document "def f(x):\n  y = x\n  return y\nf(1)")
             #:decorations (list (decoration-set (list (style-range 0 3 'keyword)
                                                       (virtual-text 7 ": int" #:style 'hint)
                                                       (replace-range 9 30 " \u2026" #:style 'dim)))
                                 (line-number-source))
             #:gutter '((numbers . 3))))
(define program-window (make-headless program #:width 240 #:height 60 #:theme light-theme))
(headless-paint-all! program-window)
(window-picture program-window)]

@defproc[(style-range [from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [style (or/c symbol? text-style?)]
                      [#:priority priority real? 0]) decoration?]{Gives a range a style, by its name in the theme or as a
value. Where several cover a character they are merged, a higher @racket[priority] winning attribute by attribute.}
@defproc[(hide-range [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]) decoration?]{Does not show a
range. When it holds line breaks, the lines it joins are one row: a fold.}
@defproc[(replace-range [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]
                        [content (or/c string? inline-image? inline-view?)]
                        [#:style style (or/c #f symbol? text-style?) #f]) decoration?]{Shows @racket[content], a text, an
image or an element, in a range's place. The caret passes it in one step.}
@defproc[(virtual-text [pos exact-nonnegative-integer?] [content (or/c string? inline-image? inline-view?)] [#:style style (or/c #f symbol? text-style?) #f]
                       [#:joins joins (or/c 'before 'after) 'before]) decoration?]{Shows something that is not in the
document. @racket[joins] says which neighbour it stays with when something is typed at @racket[pos].}
@deftogether[(@defproc[(inline-image [picture picture?] [#:width width (or/c #f (>/c 0)) #f]
                                     [#:height height (or/c #f (>/c 0)) #f]
                                     [#:description description (or/c #f string?) #f]) inline-image?]
              @defproc[(inline-image? [v any/c]) boolean?]
              @defproc[(inline-image-picture [i inline-image?]) picture?]
              @defproc[(inline-image-width [i inline-image?]) (>/c 0)]
              @defproc[(inline-image-height [i inline-image?]) (>/c 0)]
              @defproc[(inline-image-description [i inline-image?]) (or/c #f string?)])]{A picture in a line of text, standing on the
line. Given one of @racket[width] and @racket[height], the other keeps the picture's proportions. One wider than the
text is made to fit. @racket[description] says what is in it, for a screen reader; give @racket[""] for a picture that
only decorates.}
@defstruct*[inline-view ([inputs (and/c inputs? inputs-key)])]{An element in a line of text, centred on it. It is given
as @tech{inputs} with a key that no other in the view has, because a source makes its decorations again each time it is
asked. The element is made when its row first comes into view and is a child of the view while it is there. Scrolled
away, it is kept with its state, up to some hundreds of them. Keys go to it while it has the focus, and Tab reaches it.

@examples[#:eval ev #:label "A picture in place of a range, and a field in the text:"
(define dot (render-picture 24 24 (lambda (g) (fill-rounded-rect! g "teal" 0 0 24 24 12))))
(define letter
  (text-view (text-document "A [dot] and your name: .")
             #:decorations (decoration-set
                            (list (replace-range 2 7 (inline-image dot #:description "a dot"))
                                  (virtual-text 23 (inline-view (inputs text-field-type #:key 'name #:width 80 "Marie")))))))
(define letter-window (make-headless letter #:width 300 #:height 50 #:theme light-theme))
(headless-paint-all! letter-window)
(window-picture letter-window)]}
@defproc[(line-decoration [pos exact-nonnegative-integer?] [#:prefix prefix (or/c string? (>=/c 0)) 0]
                          [#:wrap-prefix wrap-prefix (or/c string? (>=/c 0) wrap-under?) 0] [#:gutter gutter (listof gutter-mark?) '()]
                          [#:style style (or/c #f symbol? text-style?) #f]
                          [#:align align (or/c 'start 'center 'end 'justify) 'start]
                          [#:space-before space-before (>=/c 0) 0] [#:space-after space-after (>=/c 0) 0]
                          [#:indent-start indent-start (>=/c 0) 0] [#:indent-end indent-end (>=/c 0) 0]
                          [#:line-spacing line-spacing (or/c #f (>=/c 1)) #f] [#:tab-stops tab-stops list? '()]
                          [#:borders borders (or/c #f list?) #f] [#:background background (or/c #f symbol? color/c) #f]
                          [#:prefix-style prefix-style (or/c symbol? text-style?) 'dim]) decoration?]{For the
line that holds @racket[pos]: what stands before its first row and before the others, a text or a width, its marks in the
gutter, and a style, whose background fills the row, but not the space around the line. Give the line's start as
@racket[pos]: in a line of more than about 1,000 characters, a decoration elsewhere in it may not reach all of its rows.

@racket[align] says where each row of the line stands in the width its indent leaves. @racket['start] is the side the line is
read from: the left, or the right for a line whose first letter is Hebrew or Arabic. Text that does not wrap has no width
to be aligned in, and stays at its start. With @racket['justify] the spaces of each row are made wider until it
fills the width, but not those of the line's last row, those a row starts with, or those before a tab. A row with no space
inside it stays at its start. In Chinese and Japanese the characters move apart.

@racket[indent-start] is left free beside all rows of the line at the side it is read from, with the prefixes inside it, and
@racket[indent-end] at the other side. Where @racket[prefix] is a text and @racket[wrap-prefix] a width, the first row's text
starts no sooner than the others', so a list's bullet can hang out. Where the marks of a list are part of the text, as in Markdown,
@racket[wrap-prefix] is a @racket[wrap-under], and the other rows start under the item's first word.

@racket[space-before] is left free above the line's first row and @racket[space-after] below its last, each rounded up to a
whole pixel. The space between two lines is the sum of theirs. A click in it is a click in the line it belongs to.}
@examples[#:eval ev #:label "A heading in the middle, and a line at the end:"
(define notice
  (text-view (text-document "Notice\nThe library is closed on Friday.\nThe librarian")
             #:decorations (decoration-set
                            (list (line-decoration 0 #:align 'center #:space-after 8)
                                  (line-decoration 40 #:align 'end #:space-before 8)))))
(define notice-window (make-headless notice #:width 300 #:height 90 #:theme light-theme))
(window-picture notice-window)]
@defstruct*[wrap-under ([count exact-nonnegative-integer?])]{A place in a line, for @racket[line-decoration]'s @racket[#:wrap-prefix]:
@racket[count] characters after the line's start. The rows after the first start there: after the prefix, and as far in as those characters
are wide as they are shown, with their styles, what stands in the place of some of them, and the line's tabs. In a narrow view that is no more than half of the width.}
@examples[#:eval ev #:label "The rows of an item start under its first word:"
(define item
  (text-view (text-document "10. Bring the tent, the stove and enough water for two days.")
             #:decorations (decoration-set (list (line-decoration 0 #:wrap-prefix (wrap-under 4))))))
(define item-window (make-headless item #:width 220 #:height 80 #:theme light-theme))
(window-picture item-window)]
@racket[line-spacing] is how many times the height that its letters need each row has, in place of the view's. @racket[tab-stops] are as the attribute
@racket['tab-stops] of a paragraph has them in the manual of @racketmodname[rally-text/main], under rich text. @racket[borders] is a list for the top, the end,
the bottom and the start, each @racket[#f], a width or a width with a color, and @racket[background] fills the box in them; lines next to each
other with the same of both and the same indents are in one box. @racket[prefix-style] is how the text before the line looks.

@deftogether[(@defproc[(gutter-mark [column symbol?] [text string?] [#:style style (or/c #f symbol? text-style?) #f]) gutter-mark?]
              @defproc[(gutter-mark? [v any/c]) boolean?])]{What a line shows in one column of the gutter.}
@defproc[(line-number-source [#:column column symbol? 'numbers] [#:style style (or/c symbol? text-style?) 'line-number])
         decoration-source/c]{Numbers the lines in a column of the gutter.}
@defproc[(paragraph-source [properties property-set?] [#:zoom zoom (>/c 0) 1]) decoration-source/c]{A source that shows the attributes of a rich text's
paragraphs, as a text view does by itself, with their lengths times @racket[zoom].}
@defproc[(styled-text-source [properties property-set?]) decoration-source/c]{A source that shows the text properties of styled
text, such as @racket['bold] and @racket['link], in the theme's styles and under other decorations. A text view has one for its
document already; this is for the properties of a text shown elsewhere.}
@defproc[(search-source [search text-search?] [#:style style (or/c symbol? text-style?) 'match] [#:priority priority real? 1])
         decoration-source/c]{Marks every match of a @racket[text-search] that is in view. The searching itself, with
@racket[search-next], @racket[search-count] and @racket[search-replacements], is in the text package.}
@examples[#:eval ev
(define fish (text-document "one fish, two fish"))
(define a-search (text-search "fish"))
(define found (text-view fish #:decorations (search-source a-search)))
(define next (search-next a-search (editor-state-text fish) 5))
(text-view-select! found (car next) (cdr next))
(define found-window (make-headless found #:width 200 #:height 40 #:theme light-theme))
(window-picture found-window)]
@defthing[decoration-source/c contract?]{A @racket[decoration-set?] or a procedure of a text and two positions that
returns a list of decorations. The procedure is asked about the lines that are laid out, again after each edit. While a view is given the same
procedure, what it said of a line that did not change is taken to hold for the scroll bar; one that would say something else gives the view another procedure.}
@deftogether[(@defstruct*[styled ([style (or/c symbol? text-style?)] [priority real?])]
              @defstruct*[shown-as ([content (or/c string? inline-image? inline-view?)] [style (or/c #f symbol? text-style?)])]
              @defstruct*[line-look ([prefix (or/c string? (>=/c 0))] [wrap-prefix (or/c string? (>=/c 0) wrap-under?)]
                                     [gutter (listof gutter-mark?)] [style (or/c #f symbol? text-style?)]
                                     [align (or/c 'start 'center 'end 'justify)] [space-before (>=/c 0)] [space-after (>=/c 0)]
                                     [indent-start (>=/c 0)] [indent-end (>=/c 0)]
                                     [line-spacing (or/c #f (>=/c 1))] [tab-stops list?] [borders (or/c #f list?)]
                                     [background (or/c #f symbol? color/c)] [prefix-style (or/c symbol? text-style?)])]
              @defproc[(gutter-mark-column [mark gutter-mark?]) symbol?]
              @defproc[(gutter-mark-text [mark gutter-mark?]) string?]
              @defproc[(gutter-mark-style [mark gutter-mark?]) (or/c #f symbol? text-style?)])]{What the
decorations above carry, for code that reads them.}

@subsection{Named text styles}
@declare-exporting[rally/editor]

A text style holds only the attributes it cares about. A theme names them, so an extension says @racket['comment] and
never a colour. Every theme has @racket[strong], @racket[emphasis], @racket[code], @racket[heading], @racket[link],
@racket[keyword], @racket[string], @racket[comment], @racket[dim], @racket[hint], @racket[line-number], @racket[match],
@racket[error] and @racket[composition]; @racket[make-theme]'s @racket[#:text-styles], a hash, replaces some or adds more.

@examples[#:eval ev #:label "Two styles over one word:"
(define both (merge-text-styles (text-style #:weight 'bold #:color 'accent) (text-style #:color 'danger)))
(text-style-weight both)
(text-style-color both)]

@defproc[(text-style [#:color color (or/c #f symbol? color/c) #f] [#:background background (or/c #f symbol? color/c) #f]
                     [#:weight weight (or/c #f symbol? (integer-in 100 1000)) #f] [#:slant slant (or/c #f 'normal 'slant 'italic) #f]
                     [#:underline underline (or/c #f 'none 'line 'wavy 'dotted) #f] [#:underline-color underline-color (or/c #f symbol? color/c) #f]
                     [#:strike strike (or/c #f 'none 'line) #f]
                     [#:family family (or/c #f 'code string?) #f] [#:size size (or/c #f (>/c 0)) #f]) text-style?]{A
style. A symbol for a colour is one of the theme's roles; @racket[size] is a factor of the text's own. @racket[underline-color] is that of the line
under the text, which otherwise has the text's: the theme's style @racket[error] is a wave in its colour @racket[error] under text that keeps its own (rally #519).}
@deftogether[(@defproc[(text-style? [v any/c]) boolean?]
              @defproc[(text-style-color [style text-style?]) (or/c #f symbol? color/c)]
              @defproc[(text-style-background [style text-style?]) (or/c #f symbol? color/c)]
              @defproc[(text-style-weight [style text-style?]) (or/c #f symbol? (integer-in 100 1000))]
              @defproc[(text-style-slant [style text-style?]) (or/c #f 'normal 'slant 'italic)]
              @defproc[(text-style-underline [style text-style?]) (or/c #f 'none 'line 'wavy 'dotted)]
              @defproc[(text-style-underline-color [style text-style?]) (or/c #f symbol? color/c)]
              @defproc[(text-style-strike [style text-style?]) (or/c #f 'none 'line)]
              @defproc[(text-style-family [style text-style?]) (or/c #f 'code string?)]
              @defproc[(text-style-size [style text-style?]) (or/c #f (>/c 0))])]{The attributes, @racket[#f] where the
style leaves one as it is.}
@defthing[plain-text-style text-style?]{The style that changes nothing.}
@defproc[(merge-text-styles [under text-style?] [over text-style?]) text-style?]{@racket[over]'s attributes, and
@racket[under]'s where it has none. The colour of a line goes with the line: where @racket[over] has an underline, its colour is @racket[over]'s too.}
@defproc[(text-style-font [base font?] [style text-style?]) font?]{The font a style makes of another.}

@subsection{Keys and commands of a text view}
@declare-exporting[rally/editor]

What a key does is a value: a @deftech{keymap} is an immutable hash from keys to commands, and a command is a function
from where the view is to what comes next. A key is a character or a symbol, or a list that ends in one and begins with
its modifiers, or a sequence of these (@racket[shortcut/c]), written as an element's @racket[#:keys] are. Shift with a key that is not bound with it runs the key's
command and extends the selection. A view that is given no keymap has that of the key profile in use, its system's own unless the program sets another, and follows a change.
@racket[(default-text-keymap)] is the one of the moment.

A menu's editing command (@racket[action]'s @racket[#:edit]) is the view's while its keymap has a command of that name.
An application with an undo of its own takes @racket['undo] and @racket['redo] out of the keymap, and its menu then runs
its own.

@examples[#:eval ev #:label "Tab indents, which no text view does by itself, so that Tab can leave it:"
(define (indent c) (view-replace c "  "))
(define code
  (text-view (text-document "x = 1") #:keymap (hash-set (default-text-keymap) 'tab indent)))
(define code-window (make-headless code #:theme light-theme))
(root-focus! (headless-root code-window) code)
(void (headless-key! code-window 'tab))
(editor-state-string (text-view-document code))]

@defthing[text-keymap/c contract?]{A keymap: an immutable hash from keys to names in @racket[text-commands] or commands.}
@defthing[text-commands (hash/c symbol? procedure?)]{The commands by name: @racket['left], @racket['right],
@racket['up], @racket['down], @racket['page-up], @racket['page-down], @racket['word-back], @racket['word-forward],
@racket['row-start], @racket['row-end], @racket['text-start], @racket['text-end], @racket['select-all],
@racket['select-sentence], which takes the caret's sentence, or those of what is selected, and has no key of its own,
@racket['delete-back], @racket['delete-forward], @racket['delete-word-back], @racket['delete-word-forward],
@racket['delete-to-row-start], @racket['new-line], @racket['undo], @racket['redo], @racket['copy], @racket['cut],
@racket['paste], @racket['paste-plain], for the Emacs profile (@secref["key-profiles"]) @racket['set-mark], @racket['swap-ends], @racket['cancel], @racket['cut-to-line-end],
@racket['cut-word-forward], @racket['cut-word-back] and @racket['paste-earlier], then @racket['complete], @racket['bold], @racket['italic], @racket['underline], @racket['strike],
@racket['code], and those of @secref["text-selections"]: @racket['caret-above],
@racket['caret-below], @racket['select-next-match], @racket['select-all-matches] and @racket['one-selection]. In a table there are @racket['next-cell], @racket['previous-cell] and
@racket['paragraph-above-table], which puts an empty paragraph above the table the caret is in, @racket['merge-cells], for cells that are
selected whole, @racket['split-cell], and @racket['dont-link] and @racket['link-again], for a name that the text recognized (@secref["recognized-text"]). The @racket['paste] command returns @racket['paste]: the view then inserts the clipboard's text,
when the clipboard gives it. The @racket['complete] command returns @racket['complete]: the view then asks
its @racket[#:completions] (@secref["text-completion"]). No key is bound to it. The @racket['page-break] command, on Command-Return or Control-Enter,
returns @racket['page-break]: a view with pages then starts a new one at the caret (@secref["text-pages"]), and in any other the key goes on. The style commands
give @racket[#f] in a view that is not @racket[styled?], so their keys are free for the program there.}
@defstruct*[view-context ([document editor-state?] [state text-view-state?] [flow text-flow?] [page exact-positive-integer?]
                          [extend? boolean?] [time real?] [styled? boolean?] [typed list?]
                          [words (or/c 'unicode 'programmer (-> char? any/c))])
                          #:omit-constructor]{What a command is given: the document, the view's state, the
text as laid out, the rows in a page, whether to extend the selection, the event's time, whether the view is @racket[styled?], its @racket[#:typed-properties], for a command that puts in text of its own, and its @racket[#:words], for one that
asks @racket[word-range]. A command returns a
@racket[text-view-state] (the caret moved), a transaction (the text changed), @racket[#t] (done, nothing to change), or
@racket[#f] (not for this command, so the key goes on).}
@defproc[(view-replace [c view-context?] [text (or/c string? styled-text?)] [#:from from exact-nonnegative-integer? _selection-start]
                       [#:to to exact-nonnegative-integer? _selection-end] [#:event event symbol? 'typing]) transaction?]{
The edit that puts @racket[text] in place of a range, and the caret after it. When none is given, it goes in place of each
range of the selection, with a caret after each.}
@defproc[(view-drop [c view-context?] [text (or/c string? styled-text?)] [pos exact-nonnegative-integer?]
                    [#:moved moved (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)) #f]) transaction?]{
The edit that puts @racket[text] in at @racket[pos] and selects it. When it was dragged from this same text, @racket[moved] is
the range it came from, which goes in the same edit; @racket[pos] is not inside it.}
@defproc[(styled-text->clip [st styled-text?]) clip?]{What Copy puts on the clipboard for @racket[st]: HTML, RTF and plain
text, or the plain text alone when nothing in it has a style.}
@defproc[(view-move [state text-view-state?] [pos exact-nonnegative-integer?] [affinity affinity/c 'after]
                    [#:extend? extend? any/c #f] [#:goal-x goal-x (or/c #f real?) #f]) text-view-state?]{The state with
the main caret at @racket[pos], its selection's other end left behind when @racket[extend?], and no other range.}
@defproc[(view-context-styles [c view-context?]) (listof symbol?)]{What @racket[text-view-styles] gives for the view, for a command of a
program's own.}
@defproc[(key->command [keymap text-keymap/c] [key key/c] [mods (listof symbol?)])
         (values (or/c #f procedure?) boolean?)]{The command a key runs, and whether it extends the selection.}
@defproc[(word-range [text rope?] [pos exact-nonnegative-integer?] [words (or/c 'unicode 'programmer (-> char? any/c)) 'unicode])
         (values exact-nonnegative-integer? exact-nonnegative-integer?)]{
The word at a position, or the run of spaces or other signs there. @racket[words] is as a @racket[text-view]'s.}
@defproc[(sentence-range [text rope?] [pos exact-nonnegative-integer?]) (values exact-nonnegative-integer? exact-nonnegative-integer?)]{
The sentence at a position with the spaces after it, within its line. The rules are Unicode's and know no abbreviations: one ends after
@litchar{Dr. }.}
@deftogether[(@defstruct*[text-view-state ([top exact-nonnegative-integer?] [offset real?] [part any/c] [scroll-x (>=/c 0)]
                                           [selection selection?] [affinity affinity/c] [goal-x (or/c #f real?)]
                                           [others (hash/c exact-nonnegative-integer? (cons/c affinity/c (or/c #f real?)))]
                                           [preedit (or/c #f preedit?)] [switched (listof symbol?)]
                                           [corners any/c] [doing any/c])
                             #:omit-constructor]
              @defproc[(text-view-state-anchor [state text-view-state?]) exact-nonnegative-integer?]
              @defproc[(text-view-state-caret [state text-view-state?]) exact-nonnegative-integer?]
              @defstruct*[preedit ([text string?] [start exact-nonnegative-integer?] [length exact-nonnegative-integer?])]
              @defthing[initial-text-view-state text-view-state?])]{Where one view is: the row at its top, by a
position in it and the distance scrolled past its start; on pages, which of the pages that a table's row goes over it is at; how far it is scrolled sideways; the selection; the side
of its position the main caret is drawn on, and the x that Up and Down keep it to; the same two for the other carets, by position;
an input method's composition; the styles that a command switched for what is typed next; the corners of a selection of whole cells; and what the last command leaves for the next one, such as
@racket['marking] after @racket['set-mark]. The anchor and the caret are the main range's.}
@deftogether[(@defproc[(view-selection-from [state text-view-state?]) exact-nonnegative-integer?]
              @defproc[(view-selection-to [state text-view-state?]) exact-nonnegative-integer?])]{The main range's ends in
the text's order.}
@defproc[(view-map [state text-view-state?] [c changes?]) text-view-state?]{The state after the text changed under it.}
@deftogether[(@defproc[(view-scroll [state text-view-state?] [flow text-flow?] [dy real?] [height (>=/c 0)]) text-view-state?]
              @defproc[(view-reveal [state text-view-state?] [flow text-flow?] [height (>=/c 0)] [width (or/c #f (>=/c 0))])
                       text-view-state?])]{The state scrolled by @racket[dy], not past either end of the text; and
scrolled as little as shows the caret in a view of that size.}
@deftogether[(@defproc[(view-rows [flow text-flow?] [row-length (or/c #f (>/c 0))]) (>/c 0)]
              @defproc[(view-scroll-fraction [state text-view-state?] [flow text-flow?] [row-length (or/c #f (>/c 0))]
                                             [visible (>/c 0)]) (real-in 0 1)]
              @defproc[(view-scroll-to-fraction [state text-view-state?] [flow text-flow?] [fraction (real-in 0 1)]
                                                [row-length (or/c #f (>/c 0))] [visible (>/c 0)] [height (>=/c 0)])
                       text-view-state?])]{What a scroll bar shows and does. The height of a long text is not known, so its
rows are reckoned, for a program that has a flow and no view: one for each line, and one more for each @racket[row-length] characters, or none more when it is
@racket[#f]. The space around a line is not reckoned. The bar of a @racket[text-view] itself goes by the heights of what is laid out. @racket[visible] is how many rows the view shows. The fraction is 0 at the start and 1 at the end.}

@section[#:tag "module-rally-draw"]{Drawing: @racketidfont{rally/draw}}
@defmodule[rally/draw]

What a canvas paints: the drawing layer, colours, icons, geometry and paragraphs of text.

@subsection[#:tag "drawing"]{Drawing}
@declare-exporting[rally/element rally/draw]

This section is for authors of elements and of themes. An element's @racket[#:paint] hook is given a surface and draws on
it with the functions here. Coordinates are in logical pixels from the element's top left corner, and a window's scale is
applied underneath.

@subsection{Geometry}
@declare-exporting[rally/element rally/draw]
@stable[rect rect? rect-x rect-y rect-w rect-h]

@deftogether[(@defstruct*[size ([w real?] [h real?]) #:transparent]
              @defstruct*[rect ([x real?] [y real?] [w real?] [h real?]) #:transparent])]{A size and a rectangle.}
@deftogether[(@defproc[(rect-right [r rect?]) real?]
              @defproc[(rect-bottom [r rect?]) real?]
              @defproc[(rect-empty? [r rect?]) boolean?]
              @defproc[(rect-contains? [r rect?] [x real?] [y real?]) boolean?])]{The far edges, whether there is nothing
inside, and whether a point is. The left and top edges are inside a rectangle, and the right and bottom ones are not.}
@deftogether[(@defproc[(rect-translate [r rect?] [dx real?] [dy real?]) rect?]
              @defproc[(rect-intersect [a rect?] [b rect?]) rect?]
              @defproc[(rect-union [a rect?] [b rect?]) rect?])]{The rectangle moved, what two share, and the smallest that
holds both. Two that share nothing give an empty one.}
@defstruct*[constraints ([min-w real?] [max-w real?] [min-h real?] [max-h real?]) #:transparent]{Box constraints: the sizes a
parent lets a child have. A maximum may be @racket[+inf.0]. An element type's @racket[#:layout] hook is given one and
returns a @racket[size] inside it.}
@deftogether[(@defproc[(tight [w real?] [h real?]) constraints?] @defproc[(loose [w real?] [h real?]) constraints?] @defthing[unbounded constraints?])]{Just
that size, any size up to it, and any size at all.}
@deftogether[(@defproc[(constraints-clamp [c constraints?] [s size?]) size?]
              @defproc[(constraints-deflate [c constraints?] [dw real?] [dh real?]) constraints?]
              @defproc[(constraints-with-max [c constraints?] [#:w w (or/c #f real?) #f] [#:h h (or/c #f real?) #f]) constraints?])]{The size nearest
@racket[s] that @racket[c] allows; @racket[c] with room taken off for a padding or a border; and @racket[c] with other
maxima.}
@deftogether[(@defproc[(constraints-tight? [c constraints?]) boolean?] @defproc[(constraints-bounded-w? [c constraints?]) boolean?]
              @defproc[(constraints-bounded-h? [c constraints?]) boolean?])]{Whether only one size will do, and whether there is a greatest
width or height.}
@deftogether[(@defproc[(round-edge [v real?] [scale (and/c real? positive?)]) real?]
              @defproc[(place-rect [x real?] [y real?] [w real?] [h real?] [scale (and/c real? positive?)]) rect?])]{A place
moved to the nearest device pixel, and a rectangle with each of its edges moved so. Two neighbours that share an edge then
still share it at a scale such as 1.25.}
@defproc[(popup-position [anchor rect?] [w real?] [h real?] [window rect?]
                         [#:placement placement (or/c 'below 'right 'pointer) 'below]
                         [#:direction direction (or/c 'ltr 'rtl) 'ltr]) (values real? real?)]{Where something @racket[w]
by @racket[h] goes beside @racket[anchor]. It goes to the other side when its own lacks room and the other has more, and
stays inside @racket[window].}
@deftogether[(@defproc[(merge-damage [rs (listof rect?)]) (listof rect?)] @defthing[max-damage exact-positive-integer?])]{The
same area, and maybe some more, as at most @racket[max-damage] rectangles.}

@examples[#:eval ev
(rect-intersect (rect 0 0 10 10) (rect 6 4 10 10))
(constraints-clamp (loose 100 20) (size 300 12))
(code:comment "no room below, so above")
(popup-position (rect 10 90 60 20) 80 50 (rect 0 0 200 120))]

@subsection{Gradients and shadows}
@declare-exporting[rally/draw]

A shape is filled, or outlined, with a @deftech{paint}: a colour or a gradient. What an element throws on what is behind it is
a shadow, or a list of them, the nearest first. All are immutable values. In a theme and in an element style their colours
may be roles, so that one gradient serves light and dark; a drawing surface takes them with the roles resolved, which
@racket[theme-value] does.
@defproc[(linear-gradient [stops stops/c] [#:from from (or/c side/c (cons/c rational? rational?)) 'top]
                          [#:to to (or/c #f (cons/c rational? rational?)) #f]
                          [#:length length (or/c #f (>/c 0)) #f]
                          [#:units units (or/c 'shape 'surface) 'shape]
                          [#:spread spread (or/c 'pad 'repeat 'reflect) 'pad]
                          [#:mix mix (or/c 'rgb 'oklab) 'rgb]) linear-gradient?]{A gradient along a line. It runs
from a side or a corner of the shape to the other side, or over @racket[length] pixels whatever the shape's size, after which the
last colour goes on: so an outline can be stronger near one edge.

Or it runs from one point to another, @racket[from] and @racket[to] (rally #658), each a pair of x and y. They are fractions of the shape's width
and height, or with @racket['surface] places of the surface that it is drawn on, whatever the shape: the same as those that a shape is drawn at.

Past the last stop its colour goes on (@racket['pad]), or the stops begin again (@racket['repeat]), or they go back and come again
(@racket['reflect]), and so before the first.

@racket[mix] says what is between two stops. With @racket['rgb] it is what is between the numbers of their colours, as in most programs. With @racket['oklab] it is
what looks as far from the one as from the other, so that the middle of red and green is not a dull brown (rally #774). A PDF and a printed page have the same.}
@defproc[(radial-gradient [stops stops/c] [#:center center (cons/c rational? rational?) (cons 1/2 1/2)]
                          [#:radius radius (or/c (>/c 0) (cons/c (>/c 0) (>/c 0))) 1/2]
                          [#:focus focus (or/c #f (cons/c rational? rational?)) #f]
                          [#:rotate degrees rational? 0]
                          [#:units units (or/c 'shape 'surface) 'shape]
                          [#:spread spread (or/c 'pad 'repeat 'reflect) 'pad]
                          [#:mix mix (or/c 'rgb 'oklab) 'rgb]) radial-gradient?]{A gradient outwards from a point. @racket[center]
is in fractions of the shape's width and height, and @racket[radius] is a fraction of its longer side.

A pair of radii makes an oval of it, across and down, in fractions of the width and of the height, which is turned by @racket[degrees] about its center.
The colours start at @racket[focus] in place of the center and still end at the same circle or oval; a focus outside that is moved to just inside its edge.
@racket[units], @racket[spread] and @racket[mix] are as in @racket[linear-gradient] (rally #658).}
@defproc[(sweep-gradient [stops stops/c] [#:center center (cons/c rational? rational?) (cons 1/2 1/2)]
                         [#:rotate degrees rational? 0]
                         [#:units units (or/c 'shape 'surface) 'shape]
                         [#:mix mix (or/c 'rgb 'oklab) 'rgb]) gradient?]{A gradient that goes round a point, once and with the clock, from straight up or
@racket[degrees] past it: a colour wheel, a dial, the ring of a gauge (rally #774). For one without an edge where it ends, let the last colour be the first. @racket[units] and @racket[mix] are as in
@racket[linear-gradient].}

@examples[#:eval ev #:label "Between two points, there and back, and an oval that is lit from one side:"
(define blues '((0 . "white") (1 . "steelblue")))
(render-picture 200 60 #:scale 2
  (lambda (g)
    (fill-rect! g (linear-gradient blues #:from '(0 . 0) #:to '(1 . 1)) 0 0 60 60)
    (fill-rect! g (linear-gradient blues #:from '(70 . 0) #:to '(80 . 10) #:units 'surface #:spread 'reflect) 70 0 60 60)
    (fill-rect! g (radial-gradient blues #:radius '(1/2 . 1/3) #:rotate 30 #:focus '(1/3 . 1/3)) 140 0 60 60)))]

@examples[#:eval ev #:label "Red to green, mixed plainly and as it looks, and a gauge:"
(define red-green '((0 . "red") (1 . "lime")))
(render-picture 200 60 #:scale 2
  (lambda (g)
    (gfx-set-smoothing! g 'smoothed)
    (fill-rect! g (linear-gradient red-green #:from 'left) 0 4 124 24)
    (fill-rect! g (linear-gradient red-green #:from 'left #:mix 'oklab) 0 32 124 24)
    (stroke-path! g (sweep-gradient '((0.2 . "gold") (0.8 . "crimson")) #:rotate 180) 10
                  (path '((move 150 46) (curve 126 22 143 5 165 5) (curve 187 5 204 22 180 46))) 0 0 #:cap 'round)))]
@deftogether[(@defthing[stops/c flat-contract?] @defthing[side/c flat-contract?])]{The colours of a gradient, a list of
pairs of a place, from 0 to 1 and never falling, and a colour or a role; and where one starts: @racket['top],
@racket['bottom], @racket['left], @racket['right], @racket['top-left], @racket['top-right], @racket['bottom-left] or
@racket['bottom-right].}
@defproc[(shadow [#:x x rational? 0] [#:y y rational? 0] [#:blur blur (>=/c 0) 0] [#:spread spread rational? 0]
                 [#:color color (or/c symbol? color/c) 'shadow]) shadow?]{A shadow moved by @racket[x] and @racket[y], as in
CSS: @racket[spread] makes it larger than what throws it, and @racket[blur] is twice the deviation of its blur.}
@deftogether[(@defproc[(gradient? [v any/c]) boolean?]
              @defproc[(linear-gradient? [v any/c]) boolean?]
              @defproc[(radial-gradient? [v any/c]) boolean?]
              @defproc[(shadow? [v any/c]) boolean?]
              @defproc[(gradient-stops [g gradient?]) stops/c]
              @defproc[(gradient-units [g gradient?]) (or/c 'shape 'surface)]
              @defproc[(gradient-spread [g gradient?]) (or/c 'pad 'repeat 'reflect)]
              @defproc[(linear-gradient-from [g linear-gradient?]) (or/c side/c (cons/c rational? rational?))]
              @defproc[(linear-gradient-to [g linear-gradient?]) (or/c #f (cons/c rational? rational?))]
              @defproc[(linear-gradient-length [g linear-gradient?]) (or/c #f (>/c 0))]
              @defproc[(radial-gradient-center [g radial-gradient?]) (cons/c rational? rational?)]
              @defproc[(radial-gradient-radius [g radial-gradient?]) (or/c (>/c 0) (cons/c (>/c 0) (>/c 0)))]
              @defproc[(radial-gradient-focus [g radial-gradient?]) (or/c #f (cons/c rational? rational?))]
              @defproc[(radial-gradient-rotation [g radial-gradient?]) rational?]
              @defproc[(shadow-x [s shadow?]) rational?]
              @defproc[(shadow-y [s shadow?]) rational?]
              @defproc[(shadow-blur [s shadow?]) (>=/c 0)]
              @defproc[(shadow-spread [s shadow?]) rational?]
              @defproc[(shadow-color [s shadow?]) (or/c symbol? color/c)])]{What a value is, and what it was made from. A
colour that is not a role comes back as an @racket[rgba].}
@deftogether[(@defthing[paint/c flat-contract?] @defthing[shadows/c flat-contract?])]{What a drawing surface takes: a colour or
a gradient, and a list of shadows, whose colours are colours and not roles.}
What is between two of these values is @racket[interpolate]'s to say, and a @tech{transition} may cover them.

@examples[#:eval ev
(shadow-y (interpolate (shadow #:y 2 #:color "black") (shadow #:y 8 #:color "black") 1/2))
(gradient-stops (theme-value light-theme (linear-gradient '((0 . accent) (1 . "white")))))]

@include-subsection["effects.scrbl"]

@subsection{The drawing surface}
@declare-exporting[rally/draw]
@stable[fill-rect! fill-rounded-rect! fill-path! stroke-rect! stroke-rounded-rect! stroke-line! draw-image! call-with-clip
        call-with-translation]

Every call names its colour and its line's width, so none depends on what an earlier one left behind. A colour is a
@racket[color/c]; a theme's role becomes one with @racket[theme-color]. A shape takes a @tech{paint}, which may be a
gradient too, laid over the shape's box. Text is drawn by
@racket[draw-text-layout!].
@defproc[(gfx? [v any/c]) boolean?]{A surface. A painter is given
its surface; @racket[render-picture] makes one to draw a picture on.}
@defproc[(draw-image! [g gfx?] [picture picture?] [x real?] [y real?]
                      [#:part part (or/c #f (list/c real? real? (>=/c 0) (>=/c 0))) #f]
                      [#:size size (or/c #f (cons/c (>=/c 0) (>=/c 0))) #f]) void?]{Draws a @tech{picture} with its top
left corner at @racket[x], @racket[y]. @racket[part] is the piece of it to draw, as left, top, width and height, and
@racket[size] is the width and height to scale to.}
@defproc[(draw-image-scaled! [g gfx?] [picture picture?] [x real?] [y real?] [w (>=/c 0)] [h (>=/c 0)]) void?]{The
whole picture in a box of that size, smoothed as it is scaled.}
@deftogether[(@defproc[(fill-rect! [g gfx?] [paint paint/c] [x real?] [y real?] [w real?] [h real?]) void?]
              @defproc[(fill-rounded-rect! [g gfx?] [paint paint/c] [x real?] [y real?] [w real?] [h real?] [radius real?]) void?]
              @defproc[(stroke-rect! [g gfx?] [paint paint/c] [width (>=/c 0)] [x real?] [y real?] [w real?] [h real?]) void?]
              @defproc[(stroke-rounded-rect! [g gfx?] [paint paint/c] [width (>=/c 0)] [x real?] [y real?] [w real?] [h real?]
                                             [radius real?]) void?]
              @defproc[(stroke-line! [g gfx?] [color color/c] [width (>=/c 0)] [x0 real?] [y0 real?] [x1 real?] [y1 real?]
                                     [#:cap cap (or/c 'butt 'round 'square) 'butt]
                                     [#:dash dash (or/c #f (listof (>=/c 0))) #f] [#:dash-offset dash-offset rational? 0])
                       void?])]{Filled shapes, and outlines and a line @racket[width] wide. An outline is centred on the
shape's edge. @racket[stroke-path!] says what the line's end and its dashes are.}
@defproc[(fill-path! [g gfx?] [paint paint/c] [p drawing-path?] [dx real?] [dy real?]) void?]{Any other shape: a
@tech{path}, filled moved by @racket[dx] and @racket[dy].}
@defproc[(stroke-path! [g gfx?] [paint paint/c] [width (>=/c 0)] [p drawing-path?] [dx real?] [dy real?]
                       [#:cap cap (or/c 'butt 'round 'square) 'butt]
                       [#:join join (or/c 'miter 'round 'bevel) 'miter] [#:miter-limit miter-limit (>=/c 1) 4]
                       [#:dash dash (or/c #f (listof (>=/c 0))) #f] [#:dash-offset dash-offset rational? 0]) void?]{The outline of
@racket[p], stroked @racket[width] wide, moved by @racket[dx] and @racket[dy] (rally #491).

An end is cut off where the path ends (@racket['butt]), or goes on by half the width, round or square. A corner is drawn to its point, round,
or cut off; a point that is more than @racket[miter-limit] times the width long is cut off too.

@racket[dash] has the lengths of dashes and of the gaps between them, in turn, in units; one of them is more than 0, and an odd number of them
is gone through twice. The path starts @racket[dash-offset] into them. Each dash has the ends that @racket[cap] says, so round ones reach into the
gaps, and dashes of no length with round ends are dots. A line that would have more than a million dashes is drawn whole.

@examples[#:eval ev #:label "Dashes, dots, and a round corner:"
(render-picture 120 40 #:scale 2
  (lambda (g)
    (gfx-set-smoothing! g 'smoothed)
    (stroke-line! g "black" 1 5 6 115 6 #:dash '(6 3))
    (stroke-line! g "black" 3 5 14 115 14 #:dash '(0 6) #:cap 'round)
    (stroke-path! g "black" 5 (path '((move 8 34) (line 60 23) (line 112 34))) 0 0 #:cap 'round #:join 'round)))]}
@deftogether[(@defproc[(call-with-clip [g gfx?] [x real?] [y real?] [w real?] [h real?] [draw (-> any)]) any]
              @defproc[(call-with-clip-path [g gfx?] [p drawing-path?] [dx real?] [dy real?] [draw (-> any)]) any]
              @defproc[(call-with-translation [g gfx?] [dx real?] [dy real?] [draw (-> any)]) any]
              @defproc[(call-with-transform [g gfx?] [x real?] [y real?] [draw (-> any)] [#:rotate degrees real? 0] [#:scale scale (or/c real? (cons/c real? real?)) 1]) any])]{What @racket[draw] draws
is cut at a rectangle or at a path, moved, or turned by @racket[degrees] and scaled about @racket[x], @racket[y]. A pair for @racket[scale] scales x and y apart (rally #491).}
@defproc[(draw-shadow! [g gfx?] [shadows shadows/c] [x real?] [y real?] [w real?] [h real?] [radius (>=/c 0)]) void?]{What a
box with corners of @racket[radius] throws, for the box to be drawn over. An element has a @racket[#:shadow] instead, which is
repainted where it shows.}
@defproc[(call-with-opacity [g gfx?] [alpha (real-in 0 1)] [x real?] [y real?] [w real?] [h real?] [draw (-> any)]) any]{What
@racket[draw] draws in that box, laid on the surface as one picture at @racket[alpha], so shapes in it that overlap do not show
through one another. It is drawn on an image of its own first: keep the box small.}
@defproc[(call-with-mask [g gfx?] [draw-mask (-> any)] [x real?] [y real?] [w real?] [h real?] [draw (-> any)]
                         [#:by by (or/c 'alpha 'lightness) 'alpha]) any]{What @racket[draw] draws in that box, as one picture that shows
through a mask (rally #658). @racket[draw-mask] draws the mask on the same surface: at each place the picture shows as much as the mask is opaque there, whatever
its colours. By @racket['lightness] it shows as much as the mask is light and opaque: all of it under white, none under black or where there is no mask.
Nothing shows outside the box. Like @racket[call-with-opacity] it needs an image of the box's size.

On a page of a PDF or a printer text that is masked is text still. A mask by lightness is a picture there, with 300 dots to the inch.

@examples[#:eval ev #:label "Stripes that fade out:"
(render-picture 120 40 #:scale 2
  (lambda (g)
    (call-with-mask g (lambda () (fill-rect! g (linear-gradient '((0 . "white") (1 . "black")) #:from 'left) 0 0 120 40)) 0 0 120 40
      (lambda () (for ([y '(4 16 28)]) (fill-rect! g "steelblue" 0 y 120 8)))
      #:by 'lightness)))]}
@defproc[(call-with-blend [g gfx?] [mode (or/c 'multiply 'screen 'overlay 'darken 'lighten 'color-dodge 'color-burn 'hard-light 'soft-light
                                               'difference 'exclusion 'hue 'saturation 'color 'luminosity)]
                          [x real?] [y real?] [w real?] [h real?] [draw (-> any)]) any]{What @racket[draw] draws in that box, as one picture whose colours meet
those that are under it (rally #774). The modes are those of CSS's @tt{mix-blend-mode}: with @racket['multiply] a marker's yellow leaves the black letters under it black,
with @racket['screen] light adds to light. Like @racket[call-with-opacity] it needs an image of the box's size.

A PDF has the same modes. A page that is printed on Windows has none, and what is drawn covers what is under it there.}
@defproc[(call-with-corners [g gfx?] [x real?] [y real?] [w (and/c real? positive?)] [h (and/c real? positive?)]
                            [top-left (cons/c rational? rational?)] [top-right (cons/c rational? rational?)]
                            [bottom-right (cons/c rational? rational?)] [bottom-left (cons/c rational? rational?)] [draw (-> any)]) any]{What @racket[draw] draws in
the box, as a flat picture of it looks that is turned away from the person: the box's corners go to the four places, each a pair of x and y, and what is between them
is smaller where it is further away (rally #774). A card that turns over, a page on a table, a photo put into another. Outside the box nothing shows, nor at all where the places make no
such picture, as four on a line do.

@examples[#:eval ev #:label "A page that is turned away, and a marker over text:"
(render-picture 200 60 #:scale 2
  (lambda (g)
    (gfx-set-smoothing! g 'smoothed)
    (call-with-corners g 0 0 80 60 '(4 . 2) '(70 . 12) '(70 . 48) '(4 . 58)
      (lambda ()
        (fill-rect! g "lightsteelblue" 0 0 80 60)
        (for ([y '(10 22 34 46)]) (fill-rect! g "white" 8 y 64 5))))
    (draw-text-layout! g (lay-out-text (list (styled-run "Marked" (font #:size 24) "black"))) 100 14)
    (call-with-blend g 'multiply 96 18 90 24 (lambda () (fill-rect! g "yellow" 96 18 90 24)))))]}
@defproc[(draw-points! [g gfx?] [color color/c] [size (>=/c 0)] [places flvector?] [#:shape shape (or/c 'round 'square) 'round]) void?]{A dot @racket[size]
wide in one colour round each place: a scatter plot, places on a map (rally #774). @racket[places] has x and y of each in turn, and is copied. A hundred thousand of them are one call, and take a fifth of the time that
a call for each does: 70 ms for 377 on one Linux machine, for dots 5 wide.}
@defproc[(draw-triangles! [g gfx?] [places flvector?] [colors (vectorof color/c)]
                          [order (or/c #f (vectorof exact-nonnegative-integer?)) #f]) void?]{Triangles, each filled with the colours of its corners and what is between them: a
surface, a heat map between measured places (rally #774). @racket[places] has x and y of each corner in turn, and @racket[colors] a colour for each. @racket[order] says which corners make a triangle, three
numbers for each, from 0 on, so that triangles that touch can share corners. Without it each three are one. Their edges are not smoothed. On a page they are a picture, with 300 dots to the inch.

@examples[#:eval ev #:label "Two hundred dots, and a square of two triangles:"
(render-picture 200 60 #:scale 2
  (lambda (g)
    (gfx-set-smoothing! g 'smoothed)
    (draw-points! g "steelblue" 4
      (for*/flvector ([i 200] [v (list (* 0.6 i) (+ 30 (* 24 (sin (/ i 9.0)) (cos (/ i 31.0)))))]) (exact->inexact v)))
    (draw-triangles! g (flvector 140.0 0.0 200.0 0.0 200.0 60.0 140.0 60.0) (vector "gold" "crimson" "indigo" "steelblue")
                     (vector 0 1 2 0 2 3))))]}
@defproc[(gfx-set-smoothing! [g gfx?] [mode (or/c 'aligned 'smoothed 'unsmoothed)]) void?]{Whether edges go to whole device
pixels, as lines and boxes should, or are smoothed between them, as curves should. A surface starts
@racket['aligned]. A picture that is drawn turned has its edge smoothed in both of the first two. A mode lasts until it is set again, or until the @racket[call-with-clip] or
@racket[call-with-translation] it was set in ends.}
@deftogether[(@defproc[(gfx-size [g gfx?]) (values real? real?)]
              @defproc[(gfx-backing-scale [g gfx?]) (and/c real? positive?)])]{A surface's size in logical pixels, and how
many device pixels each is.}

@examples[#:eval ev #:label "A badge:"
(render-picture 60 24
  (lambda (g)
    (gfx-set-smoothing! g 'smoothed)
    (fill-rounded-rect! g "steelblue" 0 0 60 24 12)
    (stroke-line! g "white" 2 16 12 44 12)))]

@examples[#:eval ev #:label "A card with a gradient, and its shadow:"
(render-picture 100 60
  (lambda (g)
    (draw-shadow! g (list (shadow #:y 4 #:blur 8 #:color "#60000000")) 12 8 76 40 6)
    (fill-rounded-rect! g (linear-gradient '((0 . "white") (1 . "lightsteelblue"))) 12 8 76 40 6)))]

@subsection{Paths}
@declare-exporting[rally/draw]
@stable[path]

@defproc[(path [steps list?] [#:rule rule (or/c 'nonzero 'evenodd) 'nonzero]) drawing-path?]{A @deftech{path}: an outline to fill, as a value. Each step is a list:
@itemlist[
 @item{@racket['(move x y)] starts a part of the outline. Every part starts with one.}
 @item{@racket['(line x y)] is a straight line.}
 @item{@racket['(curve x1 y1 x2 y2 x y)] is a cubic curve that ends at @racket[x], @racket[y].}
 @item{@racket['(close)] is a line back to where the part started.}]
What two parts both go round, in the same direction, is filled. With the rule @racket['evenodd] it is a hole, whatever the directions: what is filled is
where a line from outside has crossed the outline an odd number of times (rally #658). @racket[call-with-clip-path] goes by the rule too.}
@deftogether[(@defproc[(drawing-path? [v any/c]) boolean?]
              @defproc[(path-steps [p drawing-path?]) list?]
              @defproc[(path-rule [p drawing-path?]) (or/c 'nonzero 'evenodd)])]{Whether @racket[v] is one (@racket[path?] is about files), and
the steps and the rule it was made of.}
@defproc[(path-scale [p drawing-path?] [sx rational?] [sy rational?]) drawing-path?]{The path with each x and y multiplied.}

@examples[#:eval ev #:label "A flag:"
(define flag (path '((move 6 3) (line 12 6) (line 6 9) (close))))
(render-picture 36 36 (lambda (g) (gfx-set-smoothing! g 'smoothed) (fill-path! g "crimson" (path-scale flag 3 3) 0 0)))]
@deftogether[(@defproc[(path-union [p drawing-path?] [q drawing-path?] ...) drawing-path?]
              @defproc[(path-intersect [p drawing-path?] [q drawing-path?] ...) drawing-path?]
              @defproc[(path-subtract [p drawing-path?] [q drawing-path?] ...) drawing-path?])]{What is inside any of the paths, inside all of them, or inside the first and none of the
others, as a new path (rally #774). It may have the rule @racket['evenodd], and curves in it may be cut in several.}
@defproc[(path-contains? [p drawing-path?] [x rational?] [y rational?]) boolean?]{Whether a place is inside the path, by its rule: whether the pointer is on a shape. A part without
@racket['(close)] counts as closed.}
@deftogether[(@defproc[(path-length [p drawing-path?]) (>=/c 0)]
              @defproc[(path-point [p drawing-path?] [distance rational?]) (values rational? rational? rational?)])]{How long the outline is, all its parts one after the
other, and the place that far along it: x, y, and the way the outline goes there in degrees, as @racket[call-with-transform] turns, 0 to the right and 90 down. Before the start it is the start, and past
the end the end. For an arrow at the end of a curve, or a label along it.

@examples[#:eval ev #:label "A moon, whether a place is on it, and an arrow halfway along a curve:"
(define (disc x y r)
  (define k (* r 0.5523))
  (path `((move ,(- x r) ,y) (curve ,(- x r) ,(- y k) ,(- x k) ,(- y r) ,x ,(- y r)) (curve ,(+ x k) ,(- y r) ,(+ x r) ,(- y k) ,(+ x r) ,y)
          (curve ,(+ x r) ,(+ y k) ,(+ x k) ,(+ y r) ,x ,(+ y r)) (curve ,(- x k) ,(+ y r) ,(- x r) ,(+ y k) ,(- x r) ,y) (close))))
(define moon (path-subtract (disc 30 30 26) (disc 42 24 22)))
(list (path-contains? moon 10 30) (path-contains? moon 42 24))
(define curve (path '((move 80 50) (curve 100 -10 140 70 180 10))))
(render-picture 200 60 #:scale 2
  (lambda (g)
    (gfx-set-smoothing! g 'smoothed)
    (fill-path! g "goldenrod" moon 0 0)
    (stroke-path! g "steelblue" 2 curve 0 0)
    (define-values (x y degrees) (path-point curve (/ (path-length curve) 2)))
    (call-with-transform g x y #:rotate degrees
      (lambda () (fill-path! g "crimson" (path '((move -6 -6) (line 8 0) (line -6 6) (close))) x y)))))]}

@subsection{Pictures}
@declare-exporting[rally/draw]
@stable[picture? render-picture read-picture write-picture picture-size]

A @deftech{picture} is pixels and their size: a photograph, a thumbnail, something pasted. It cannot change, and two with the
same pixels are @racket[equal?]. An icon is not a picture: a program names it, and it is sharp at every size.
@deftogether[(@defproc[(picture? [v any/c]) boolean?]
              @defproc[(picture-size [p picture?]) (values (>/c 0) (>/c 0))]
              @defproc[(picture-scale [p picture?]) (>/c 0)])]{Its width and height in logical pixels, and how many of its
own pixels go to one of those.}
@defproc[(read-picture [from (or/c path-string? input-port? bytes?)] [#:scale scale (or/c (and/c real? positive?) 'file) 1]
                       [#:too-large too-large (-> exact-positive-integer? exact-positive-integer? any/c) (lambda (wide high) #f)])
         any/c]{The picture in a file, a port or bytes, in PNG, JPEG, GIF or BMP, or @racket[#f] when it is
none of these. For a picture with more pixels than @racket[current-picture-limit] the result is what @racket[too-large] gives for its width and
height in pixels, as a person sees it: a photograph that its file says to turn is turned. A file's colour
profile is followed, and the picture is in sRGB. Of a moving picture this is the first.

With @racket['file] as @racket[scale] the picture has the scale that its file says: 2 for one of 144 or 192 pixels to the inch, as a screenshot of a sharp
screen is, 3 for one of 216 or 288, and else 1. Another number is a scanner's or a printer's and says nothing of a screen. A picture from the clipboard or a drag has the scale
that its bytes say.

@examples[#:eval ev #:label "Told apart from a file that holds no picture:"
(define wide-one (write-picture (render-picture 300 200 void)))
(parameterize ([current-picture-limit 10000])
  (list (read-picture wide-one #:too-large (lambda (wide high) (format "Too large: ~a x ~a" wide high)))
        (read-picture #"something else")))]}
@defparam[current-picture-limit pixels (or/c #f exact-positive-integer?) #:value 100000000]{How many pixels a picture may have that Rally reads, its
width times its height, or @racket[#f] for any number. The size is read first, and no room is made for the pixels of one that has more. A small file can say that it
has billions, and each takes four bytes; 100 million, which are about 400 megabytes, are more than most cameras make.

It holds for a picture from the clipboard or a drag as well. One that is too large is left out there as one that cannot be read
is, and the log says so. Rally reads those later, on the interface thread, so call the parameter with the new limit before the first window opens:
@racket[parameterize] around a request for the clipboard does not reach them on every system.}
@defproc[(write-picture [p picture?] [format (or/c 'png 'jpeg) 'png]) bytes?]{What a file of the picture holds. The file says how
many pixels it has to the inch when the picture's scale is not 1, so that other programs show it at the same size.}
@defproc[(render-picture [w exact-positive-integer?] [h exact-positive-integer?] [draw (-> gfx? any)]
                         [#:scale scale (and/c real? positive?) 1]) picture?]{What @racket[draw] draws on a surface
of that size, transparent to begin with.}
@defproc[(write-pdf [width (and/c real? positive?)] [height (and/c real? positive?)] [#:title title string? ""] [#:author author string? ""] [#:subject subject string? ""]
                     [#:language language string? ""] [#:created created (or/c #f date?) #f] [#:modified modified (or/c #f date?) #f]
                    [draw (-> gfx? any)] ...)
         bytes?]{What a PDF file holds that has a page for each @racket[draw]. The page's size is in points, 72 to the inch, and a
surface's unit is one point. The text in it is text and not outlines, and its fonts are in the file. What a screen reader needs beyond that is
in a PDF that @racket[pages->pdf] makes of pages from @racket[paginate].

@examples[#:eval ev #:label "Two pages of A4:"
(define (page title)
  (lambda (g) (draw-text-layout! g (lay-out-text (list (styled-run title (font #:size 24) "black"))) 72 72)))
(define report (write-pdf 595 842 #:title "Report" (page "Summary") (page "Details")))
(subbytes report 0 5)]}
@deftogether[(@defproc[(pixels->picture [w exact-positive-integer?] [h exact-positive-integer?] [pixels bytes?]
                                        [#:scale scale (>/c 0) 1] [#:stored? stored? any/c #f]) picture?]
              @defproc[(picture-pixels [p picture?]) (values exact-positive-integer? exact-positive-integer? bytes?)])]{From
and to pixels: how many there are in a row, how many rows, and red, green, blue and alpha for each, a byte apiece. A colour that
is partly transparent may come back a little different.

With @racket[stored?] the pixels are as a picture keeps them: blue, green, red and alpha, each colour already multiplied by the
alpha and so never more than it. Nothing is worked out then, and immutable bytes are kept as they are, without a copy.}

@subsection{What draws}

Skia draws everything. Its library is a package of its own, already built, that installing Rally brings for your computer: macOS, Linux with glibc 2.35 or
later, or Windows, each on Intel, AMD or ARM. One that @exec{cargo build --release} makes in Rally's folder
@filepath{native/rally-skia} goes before it, and @envvar{RALLY_SKIA_LIB} can name one that is elsewhere. Without it Rally does not start, and the error says why. A description (@racketmodname[rally/description]) needs none.

On macOS Skia draws windows on the GPU when it can, and the log, at the level @racket['info], says so or why not. With the environment
variable @envvar{RALLY_GPU} set to @tt{off} it draws on the processor. When a GPU stops working, windows go on in memory.

@subsection{Memory}

Rally sets how Racket collects garbage in a program that requires @racketmodname[rally]. While the program starts only what is new is collected, every
32 MB, since nearly all of a start is code, which stays. That goes on until its window has been left alone, or for the first 4 GB, or until 512 MB are in use. A second after the first window has opened, when nobody is typing or using the pointer, everything is collected
once, which takes about 50 ms, and what is empty goes back to the system. A program that turns the loop itself, with @racket[run-host-step!],
does that with @racket[collect-garbage] when it has the time.

@subsection[#:tag "startup"]{A faster start}
@defmodule[rally/startup]

Most of a start is Racket reading the program's modules, and it reads all of them before any of them runs, Rally's too. @racketmodname[rally/startup] gives no names. It has
the collector work as above from the moment it runs, and it is small, so let it run before the rest is read. Racket runs a program's submodule
@racketid[configure-runtime] first:

@codeblock|{
#lang racket/base
(module configure-runtime racket/base
  (require rally/startup))
(require rally)
}|

A program in @seclink["language"]{the language} has it without saying so.

A program whose code is all in its @racketid[main] submodule can require it in the module around that, which requires nothing else then. On one Linux machine a small window came
so after 436 ms, and without it after 519 (2026-12-29).

@subsection[#:tag "font-values"]{Fonts as values}
@declare-exporting[rally/draw]
@stable[font font?]

@defproc[(font [#:family family (or/c string? symbol? (listof (or/c string? symbol?))) 'system] [#:size size (>/c 0) 14]
               [#:weight weight (or/c (integer-in 100 1000) symbol?) 'normal] [#:slant slant (or/c 'normal 'slant 'italic) 'normal]
               [#:features features (hash/c string? exact-nonnegative-integer? #:immutable #t) (hash)]) font?]{What text asks for,
as a value: two that say the same are @racket[equal?].

A family is a name, or @racket['system], @racket['monospace], @racket['serif] or @racket['sans-serif]. Of a list, the first that the
system has is taken, and a character it lacks is looked for in the others or in the system's fonts. The size is in logical pixels.
A weight is a number or @racket['thin], @racket['ultralight], @racket['light], @racket['semilight], @racket['book],
@racket['normal], @racket['medium], @racket['semibold], @racket['bold], @racket['ultrabold], @racket['heavy] or
@racket['ultraheavy]. @racket[features] are OpenType's, by their tags.}
@defproc[(font-names) (listof string?)]{The family names text can be drawn in, in the order the drawing backend gives them (rally #522).}
@defproc[(register-font-file! [path path-string?] [family string?]) boolean?]{Makes the font in a file usable in this program by the name
@racket[family], and says whether it could. Do it before any text is laid out in them.}
@defproc[(font-with [f font?] [#:family family (or/c string? symbol? (listof (or/c string? symbol?))) (font-families f)]
                    [#:size size (>/c 0) (font-size f)] [#:weight weight (or/c (integer-in 100 1000) symbol?) (font-weight f)]
                    [#:slant slant (or/c 'normal 'slant 'italic) (font-slant f)]
                    [#:features features hash? (font-features f)]) font?]{The font, but for what is given.}
@deftogether[(@defproc[(font? [v any/c]) boolean?]
              @defproc[(font-families [f font?]) (listof (or/c string? symbol?))]
              @defproc[(font-size [f font?]) (>/c 0)]
              @defproc[(font-weight [f font?]) (integer-in 100 1000)]
              @defproc[(font-slant [f font?]) (or/c 'normal 'slant 'italic)]
              @defproc[(font-features [f font?]) hash?])]{What it says. A weight given by name comes back as its number.}

@examples[#:eval ev
(font-with (theme-font light-theme) #:weight 'bold)
(font #:family '("JetBrains Mono" monospace) #:size 13)]

@subsection{Colours}
@declare-exporting[rally/draw]

@defproc[(rgba [red byte?] [green byte?] [blue byte?] [alpha (real-in 0 1) 1.0]) rgba?]{A colour, as a value. With an
@racket[alpha] below 1 it lets what is behind it through.}
@deftogether[(@defproc[(rgba? [v any/c]) boolean?] @defproc[(rgba-red [c rgba?]) byte?] @defproc[(rgba-green [c rgba?]) byte?]
              @defproc[(rgba-blue [c rgba?]) byte?] @defproc[(rgba-alpha [c rgba?]) (real-in 0 1)])]{Its parts.}
@defthing[color/c flat-contract? #:value (or/c string? rgba?)]{A colour as every call takes it: @racket["#RRGGBB"],
@racket["#AARRGGBB"] with the opacity first, a name, or an @racket[rgba]. The names are those of
@racketmodname[racket/draw], in any case and with or without spaces.}
@deftogether[(@defproc[(parse-color [c color/c]) rgba?]
              @defproc[(color->hex [c color/c]) string?])]{A colour as an @racket[rgba], and as a string. A string that names
no colour is an error.}
@deftogether[(@defproc[(color-over [fg color/c] [bg color/c]) rgba?]
              @defproc[(color-shade [c color/c] [change real?]) rgba?]
              @defproc[(color-with-alpha [c color/c] [alpha (real-in 0 1)]) rgba?])]{A translucent colour as it looks on another,
a colour made lighter or, by a negative change between @racket[-1] and @racket[1], darker, and a colour that covers as much as
@racket[alpha] says.}
@deftogether[(@defproc[(relative-luminance [c color/c]) (real-in 0 1)]
              @defproc[(contrast-ratio [a color/c] [b color/c]) (>=/c 1)])]{WCAG's measures. Text needs a contrast of at least
4.5 with what is behind it, and large text 3.}

@examples[#:eval ev
(color->hex (color-over "#80000000" "white"))
(color->hex (color-shade "steelblue" -0.2))
(contrast-ratio "#767676" "white")]

@subsection{Icons}
@declare-exporting[rally/draw]

Rally carries a subset of Microsoft's Fluent UI System Icons, as outlines, so they are sharp at every size.
@deftogether[(@defproc[(icon-names) (listof symbol?)]
              @defproc[(icon-name? [v any/c]) boolean?])]{The icons there are, in alphabetical order, and whether @racket[v]
names one.}
@defproc[(draw-icon! [g gfx?] [name icon-name?] [x real?] [y real?] [size (and/c real? positive?)]
                     [color color/c] [#:direction direction (or/c 'ltr 'rtl) 'ltr]) any]{Draws an icon in a square. To show
one in a view, use @racket[image].}
@defproc[(icon-mirrors? [name icon-name?]) boolean?]{Whether the icon looks different when the direction is
@racket['rtl]: one that points along the text, as an arrow back does, is mirrored, and @racket['text-number-list] and
@racket['text-bullet-list] have their numbers and dots at the right.}

@examples[#:eval ev
(length (icon-names))
(render-picture 48 24 (lambda (g) (draw-icon! g 'search 2 2 20 "steelblue") (draw-icon! g 'add 26 2 20 "steelblue")))]

@subsection[#:tag "text-layout"]{Text layout}
@declare-exporting[rally/draw]
@stable[draw-text-layout! lay-out-text styled-run text-layout-width text-layout-height]

This section is for authors of elements that draw text a person can point at or edit. An application uses
@racket[text] and @racket[text-field], which need none of it. Every control draws its text as a text
layout, so letters are joined and ordered as their script asks in a button, a list row or a menu as they are in a
text field, and text that is too wide is cut between whole characters.

A @deftech{text layout} is one paragraph placed in lines. It says where each character the reader sees is, in any
script and in either direction, so that a caret, a click and a selection agree with what is drawn. It is a value: to
show another text, make another layout. What draws for Rally
also shapes its text.

A position counts characters from the start of the paragraph, in reading order. Where left-to-right and right-to-left
text meet, and where a line wraps, one position has two places on the screen. The @deftech{affinity} says which:
@racket['after] is beside the character after the position, @racket['before] beside the one before it. Keep the
affinity that @racket[text-layout-hit] and @racket[text-layout-move] return together with the caret's position.

@examples[#:eval ev #:label "Two words, the second in Hebrew:"
(define shalom
  (lay-out-text (list (styled-run "say \u05E9\u05DC\u05D5\u05DD" (font #:size 14) "black"))))
(text-layout-rtl? shalom)
(define (caret-x pos) (rect-x (text-layout-caret shalom pos)))
(code:comment "in the Hebrew word a later position is further left")
(> (caret-x 5) (caret-x 6) (caret-x 7))
(code:comment "so Right goes from 6 back to 5")
(text-layout-move shalom 6 'after 'right)
(code:comment "y, the space and the first Hebrew letter: two pieces, for that letter is at the right")
(length (text-layout-selection shalom 2 5))]

@defproc[(lay-out-text [runs (non-empty-listof styled-run?)]
                       [#:width width (or/c #f (>=/c 0)) #f]
                       [#:direction direction (or/c 'auto 'ltr 'rtl) 'auto]
                       [#:indent indent real? 0]
                       [#:justify? justify? boolean? #f]) text-layout?]{
Lays out the paragraph that @racket[runs] make up together, wrapped to @racket[width], or in one line when it is
@racket[#f]. With @racket['auto] the first letter with a direction decides the paragraph's. The first
line is set in by @racket[indent], or the others are when it is negative. With @racket[justify?] each line but the last fills
@racket[width], as @racket[line-decoration] says of @racket['justify]; it wraps where it would without.}
@deftogether[(@defproc[(styled-run [text string?] [font font?] [ink color/c] [#:underline? underline? boolean? #f]
                                   [#:underline underline (or/c #f 'line 'wavy) (and underline? 'line)] [#:underline-ink underline-ink (or/c #f color/c) #f]
                                   [#:strike? strike? boolean? #f] [#:baseline baseline (or/c 'normal 'raised 'lowered rational?) 'normal]) styled-run?]
              @defproc[(styled-run? [v any/c]) boolean?] @defproc[(styled-run-text [r styled-run?]) string?]
              @defproc[(styled-run-font [r styled-run?]) font?] @defproc[(styled-run-ink [r styled-run?]) color/c]
              @defproc[(styled-run-underline? [r styled-run?]) boolean?] @defproc[(styled-run-underline [r styled-run?]) (or/c #f 'line 'wavy)]
              @defproc[(styled-run-underline-ink [r styled-run?]) (or/c #f color/c)] @defproc[(styled-run-strike? [r styled-run?]) boolean?]
              @defproc[(styled-run-baseline [r styled-run?]) (or/c 'normal 'raised 'lowered rational?)])]{A piece of a paragraph. The text holds
no line break. Runs that differ only in @racket[ink] are shaped as one, so a colour can change inside a joined word.

The line under a run is straight or a wave, in @racket[underline-ink] or else in the run's own ink. @racket[#:underline? #t] is short for
@racket[#:underline 'line]. @racket[strike?] draws a line through it.

A run that is @racket['raised] or @racket['lowered], as in x² or H₂O, is drawn at five eighths of its font's size, above or below the baseline. The line under the text goes on
under it. A raised one makes the line of text no higher in most fonts, a lowered one a little. A number is how far above the baseline the run stands, in units, or below it when
negative, at its font's size, and the line of text gets the room for it (rally #492).

@examples[#:eval ev #:label "Raised, lowered and struck:"
(define (piece s #:baseline [b 'normal] #:strike? [strike? #f])
  (styled-run s (font #:size 14) "black" #:baseline b #:strike? strike?))
(define line
  (lay-out-text (list (piece "x") (piece "2" #:baseline 'raised) (piece ", H") (piece "2" #:baseline 'lowered) (piece "O, ")
                      (piece "40" #:strike? #t) (piece " 30"))))
(render-picture 110 24 #:scale 2 (lambda (g) (draw-text-layout! g line 4 3)))]

A sign that is both text and emoji, such as ♦ or ☎, is drawn as text in @racket[ink]. U+FE0F after it asks for the emoji in its colours, and U+FE0E after an emoji for its text form, where the
system has a font with one.}
@deftogether[(@defproc[(make-box-run [font font?] [ink color/c] [width (>=/c 0)] [ascent real?] [descent real?]) box-run?]
              @defproc[(box-run? [v any/c]) boolean?] @defproc[(box-run-width [r box-run?]) (>=/c 0)]
              @defproc[(box-run-ascent [r box-run?]) real?] @defproc[(box-run-descent [r box-run?]) real?])]{A
@racket[styled-run] that is only room, for something that the caller draws there. It is one character of the text, U+FFFC,
@racket[width] wide, and goes @racket[ascent] over the baseline and @racket[descent] under it.}
@defproc[(draw-text-layout! [g gfx?] [layout text-layout?] [x real?] [y real?]) void?]{Draws the layout with its top
left corner at @racket[x], @racket[y].

@examples[#:eval ev #:label "A line of text as a picture:"
(render-picture 80 24 #:scale 2
  (lambda (g)
    (draw-text-layout! g (lay-out-text (list (styled-run "A note" (font #:size 14) "black"))) 4 3)))]}
@defproc[(draw-text-layout-line! [g gfx?] [layout text-layout?] [line exact-nonnegative-integer?] [x real?] [y real?]) void?]{
Draws one line, counted from 0, with its top at @racket[y].}
@deftogether[(@defproc[(text-layout? [v any/c]) boolean?]
              @defproc[(text-layout-text [layout text-layout?]) string?]
              @defproc[(text-layout-lines [layout text-layout?]) (listof layout-line?)]
              @defproc[(text-layout-rtl? [layout text-layout?]) boolean?]
              @defproc[(text-layout-width [layout text-layout?]) (>=/c 0)]
              @defproc[(text-layout-height [layout text-layout?]) (>=/c 0)])]{The parts of a layout. The width is that
of its widest line, and @racket[text-layout-rtl?] says whether the paragraph reads from right to left.}
@defproc[(text-layout-caret [layout text-layout?] [pos exact-nonnegative-integer?] [affinity affinity/c 'after]) rect?]{
Where the caret goes: a rectangle of width 0, as tall as its line. A position inside a character is taken to its start.}
@defproc[(text-layout-hit [layout text-layout?] [x real?] [y real?])
         (values exact-nonnegative-integer? affinity/c)]{The position nearest a point, and its affinity.}
@defproc[(text-layout-selection [layout text-layout?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])
         (listof rect?)]{The rectangles that cover the characters between two positions. In mixed text one line can
need more than one.}
@defproc[(text-layout-move [layout text-layout?] [pos exact-nonnegative-integer?] [affinity affinity/c]
                           [direction (or/c 'left 'right)]) (values exact-nonnegative-integer? affinity/c)]{One step
past the character drawn on that side of the caret, going on to the next line in reading order. At the paragraph's end
the position stays.}
@defproc[(text-layout-step [layout text-layout?] [pos exact-nonnegative-integer?] [affinity affinity/c]
                           [direction (or/c 'left 'right)] [good? (-> exact-nonnegative-integer? affinity/c any/c)])
         (values exact-nonnegative-integer? affinity/c)]{The first of the steps that way whose place is @racket[good?], or
where the caret was when none is.}
@defthing[affinity/c flat-contract?]{@racket['before] or @racket['after].}
@defparam[current-caret-order order (or/c 'visual 'logical)]{What the arrow keys follow: what is drawn, as on macOS and
GNOME, or the reading order, as on Windows. The default is the system's.}
@defproc[(text-layout-ink [layout text-layout?]) (or/c #f rgba?)]{The colour all its runs have, or @racket[#f]
when they differ.}
@defproc[(text-layout-in-ink [layout (and/c text-layout? text-layout-ink)] [ink color/c]) text-layout?]{The same layout
drawn in another colour. Nothing is laid out again. All the runs of @racket[layout] must have one ink.}
@deftogether[(@defproc[(layout-line? [v any/c]) boolean?]
              @defproc[(layout-line-from [line layout-line?]) exact-nonnegative-integer?]
              @defproc[(layout-line-to [line layout-line?]) exact-nonnegative-integer?]
              @defproc[(layout-line-x [line layout-line?]) real?]
              @defproc[(layout-line-top [line layout-line?]) real?]
              @defproc[(layout-line-width [line layout-line?]) (>=/c 0)]
              @defproc[(layout-line-height [line layout-line?]) (>=/c 0)]
              @defproc[(layout-line-baseline [line layout-line?]) real?]
              @defproc[(layout-line-clusters [line layout-line?]) (vectorof cluster?)])]{One line: the positions it holds,
its place in the layout, and its @racket[cluster]s from left to right as drawn, a
ligature shared out among its characters and an accent one with its letter. They are read when they are asked for, a structure for each character: for a
caret, a click or a selection ask @racket[text-layout-caret], @racket[text-layout-hit] or @racket[text-layout-selection], which read none of them.}
@defstruct*[cluster ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [x real?] [w (>=/c 0)]
                     [rtl? boolean?])]{One character as the reader sees it, which may be several in the string.}

@subsection{The shared look: the public part}
@declare-exporting[rally/draw]
@stable[draw-label! text-size]

@deftogether[(@defproc[(text-size [s string?] [font font? (theme-font (current-theme))]) (values real? real?)]
              @defproc[(fit-text [s string?] [width real?] [font font? (theme-font (current-theme))]) string?]
              @defproc[(draw-label! [g gfx?] [s string?] [x real?] [y real?] [font font?]
                                    [color color/c]) void?])]{One line of text: its width and the height of a line, as much
of it as fits in @racket[width] with an ellipsis where it is cut, and drawing it with its top left corner at @racket[x],
@racket[y]. The text is shaped as in a text field, whatever its script.}

@deftogether[(@defproc[(ink [role symbol?]) any/c])]{The theme's colour for a role, and the same for
text, which is @racket['text-disabled] when the state is not enabled.}

@section[#:tag "module-rally-objects"]{Names linked to things: @racketidfont{rally/objects}}
@defmodule[rally/objects]

A program shows the name of a client or a file in a table, a sentence and a drawing. With this module each stays linked to the thing it stands for: a right click offers
what can be done with it, and a command that needs one lights up every one in sight, so that the person points at it.

Rally carries the things and never looks into them. Which of them count is a test of the program's, a procedure of one value.

@bold{Saying what is shown.} A cell has its thing by the @racket[#:presents] of @racket[grid-source], a row by that of @racket[list-source], and any element, such as a
label, by its own @racket[#:presents]. A text or a canvas shows several, so every element also takes @racket[#:objects]: a procedure of the element that gives a list of
@racket[object-mark]s, those that are in view. It is asked again when the element's look or accessibility is @racket[invalidate!]d; a canvas whose things changed without that says so itself.
In a text, keep a number or a name that finds the thing as a text property, and not its place: it moves with the text as it is edited.

@bold{Text that recognizes things.} In a text that a person writes, nobody marks the names. Give any element @racket[#:recognizers], a list of @racket[recognizer]s, and every @racket[text-view] and @racket[text-area] in it finds them
by itself: a name that the program knows, or a number that it can look up, becomes its thing, wherever it was typed, pasted or read from a file. See @secref["recognized-text"].

@bold{The menu.} @racket[#:object-menu], on any element, is a procedure of a thing that gives a list of actions, or @racket[#f]. A right click, or the keyboard's key for a
menu, on a thing in the element shows them first in the context menu, with the entries of the element's own @racket[#:context-menu] under them. The nearest one counts, so one on
the window's content serves all of it. The procedure only says what can be done: it may be called at any time, also when no menu opens, so it is quick and changes nothing.

@bold{Commands, declared once.} A @racket[command] says what it is called, what it takes and what it does. Give a list of them to any element as its @racket[#:commands], and each is there
for all that is shown in the element: in the menu of the things that it works on, above what @racket[#:object-menu] gives; on its keys, for the thing that the keyboard is on; and on a click, when it says so with @racket[#:press].
A command goes wherever an @racket[action] goes too: in a menu bar, a toolbar, a button, a palette. There it works on the thing that the keyboard is on, and asks for one where none fits. The commands of a panel come before those of what it is in. Plain actions go on working as they do.

What a command still needs, the person points at. The first thing it takes is the one it was reached from.

@bold{One thing for another.} A @racket[conversion] says how to get from one kind of thing to another, as from an invoice to its client. Where a command asks for a client, the invoices light up too, and the command gets the client.

@bold{Saying what a click does.} A @racket[hint-line] shows, for what is under the pointer or has the focus, what a click and the keys will do there. It reads the declared commands. A screen reader hears the same words after the name of what
gets the focus, with or without the line.

@bold{Dragging and copying.} Both have what they need already. A @racket[drag-data] takes the thing as its @racket[#:value]; @racket[shown-object-at] says which one was pressed in a
canvas. A @racket[clip] takes the name as text, and what finds the thing again as a form of the program's own (@racket[as-own]).

@bold{Things change.} What was pointed at is the thing as it was drawn. Look it up again before a command changes it, and say so when it is gone.

@bold{Extensions.} Code that runs under an @tech{owner} can't list what a window shows. It may ask the person, but only with a test that the program let it use, since a test
of its own would be handed everything in sight. It gets what the person chose and nothing else. So with a command that it declares: its tests and conversions are ones that the program let it use, and of a conversion it is told only what that led to. A screen reader and a @racketmodname[rally/door] are told names and places, never a thing.

@examples[#:eval objects-ev #:label "The gallery's page \"Linked names\" shows all of it. A question, answered by a click:"
(struct person (name))
(define ada (person "Ada"))
(define ben (person "Ben"))
(define asked (signal "Nobody"))
(define desk
  (column (text "Ada, in charge" #:presents ada)
          (canvas (lambda (g w h look) (fill-rect! g "teal" 0 0 60 20)) #:name "Desks" #:height 20
                  #:objects (lambda (el) (list (object-mark ben "Ben" (rect 0 0 60 20)))))
          (text asked)))
(define window (make-headless desk #:theme test-theme))
(ask-for-object! desk person? #:prompt "Who gets it?"
                 #:on-answer (lambda (p) (when p (signal-set! asked (person-name p)))))
(headless-frame! window)
(map shown-object-name (shown-objects desk person?))
(let ([b (shown-object-bounds (cadr (shown-objects desk)))])
  (headless-click! window (+ 5 (rect-x b)) (+ 5 (rect-y b))))
(signal-ref asked)]

@examples[#:eval objects-ev #:label "A command that works on a file and asks for a person, reached from a menu bar or a palette with nothing chosen:"
(struct file (name owner))
(define plan (file "Plan" ada))
(define shared "nothing yet")
(define share
  (command 'share "Share…" #:keys '((meta shift #\s))
           #:takes (list (need file? "Share which file?")
                         (need person? (lambda (f) (format "Share ~a with whom?" (file-name f)))
                               #:conversions (list (conversion "its owner" file? file-owner))))
           #:run (lambda (f p) (set! shared (list (file-name f) (person-name p))))))
(define files (column #:commands (list share) (text "Plan" #:presents plan) (text "Ben" #:presents ben) (hint-line)))
(define desktop (make-headless files #:theme test-theme))
(define (point-at! v)
  (define b (shown-object-bounds (car (shown-objects files (lambda (x) (eq? x v))))))
  (headless-click! desktop (+ 5 (rect-x b)) (+ 5 (rect-y b)))
  (headless-frame! desktop))
((command-action share files))
(point-at! plan)
(point-at! ben)
shared]

In what follows, @racket[place] is a window, a root or an element, which stands for the window it is in, and @racket[accepts?] takes everything unless it is given.

@defstruct*[object-mark ([value (not/c #f)] [name string?] [bounds rect?])]{A thing that an element shows, for @racket[#:objects]: the thing, what a person calls it, and its place in the element's coordinates.
A thing whose name goes over two lines has two.}
@deftogether[(@defproc[(recognizer [where (or/c regexp? (listof (and/c string? (not/c ""))) (-> string? (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))))]
                                   [thing (or/c (-> string? any/c) kind?)] [#:name name (or/c #f (-> any/c string?)) #f]
                                   [#:key key (or/c #f (-> string? (or/c #f key-data?))) #f]) recognizer?]
              @defproc[(recognizer? [v any/c]) boolean?])]{What @racket[#:recognizers] takes: where names may be in a text, and what one stands for. @secref["recognized-text"] has an example.

@racket[where] is a list of names, a pattern, or a procedure that is given some text and gives the places in it, each a pair of where it starts and where it ends. A name from a list counts as a whole word with its letters as given, and the longest
counts: @racket["Ada Birch"] before @racket["Ada"]. A list may have many thousands. @racket[thing] is given the letters that were found, and gives the thing or @racket[#f] when they stand for none. @racket[name] says what a person calls
the thing, for a screen reader and the hint line. Without it that is the letters.

Instead of a procedure, @racket[thing] can be a @racket[kind] that has keys. Then @racket[key] is given the letters, and gives the key they stand for or @racket[#f]. Without it the letters are the key themselves. The kind finds the thing and says what it is called, so
@racket[name] is refused, as @racket[key] is without a kind. The kind's @racket[#:find] is called on the interface thread, with the text's element as the place, for each name that comes into sight, so it should be quick.

@racket[thing] as a procedure, @racket[name], @racket[key] and a procedure as @racket[where] run in a thread of their own, a moment after the text was written, and may be called again at any time. They may take their time, and they change nothing. Of values that change, give them a copy, and new recognizers when it changed.}
@defproc[(shown-objects [place (or/c window? root? element?)] [accepts? (-> any/c any/c) (const #t)]) (listof shown-object?)]{The things in sight in the window that @racket[accepts?] takes, in reading order, one for
each place where one shows. What is in a dialog or a menu is not among them.}
@defproc[(shown-object-at [place (or/c window? root? element?)] [x real?] [y real?] [accepts? (-> any/c any/c) (const #t)]) (or/c #f shown-object?)]{The innermost one at a point of the window.}
@defproc[(focused-object [place (or/c window? root? element?)] [accepts? (-> any/c any/c) (const #t)]) (or/c #f shown-object?)]{The one that the keyboard is on: the selected row or cell of the element with the focus, or the element's own.}
@deftogether[(@defproc[(shown-object? [v any/c]) boolean?] @defproc[(shown-object-value [s shown-object?]) any/c]
              @defproc[(shown-object-name [s shown-object?]) string?] @defproc[(shown-object-bounds [s shown-object?]) rect?])]{One of them. The bounds are in the window's coordinates.}
@defproc[(ask-for-object! [place (or/c window? root? element?)] [accepts? (-> any/c any/c)] [#:prompt prompt string?] [#:on-answer on-answer (-> any/c any)]
                          [#:conversions conversions (listof conversion?) '()]
                          [#:more more (or/c #f action?) #f]) void?]{Dims the window but for the things that @racket[accepts?] takes, and shows @racket[prompt]. The person clicks one, or goes to one by the arrow keys or the first letters
of its name and presses Return; a screen reader has them as a list. @racket[on-answer] then gets the thing, or @racket[#f] after Escape or Cancel. It returns at once.

The window scrolls and goes on changing meanwhile, and what goes away can no longer be chosen. Only what is in sight can be pointed at, so give @racket[more] where there may be others: an action
that stands as a button beside the question, such as one that opens the program's own list. It ends the question, and @racket[on-answer] is not called.

What one of the @racket[conversions] leads from can be pointed at too, when it leads to something that @racket[accepts?] takes. @racket[on-answer] gets what it led to. Where it leads to several different things, a menu asks which.
All of them are tried on everything in sight, so they are quick and change nothing. A second question in a window takes the place of the first, which gets no answer.}
@defproc[(asking-for-object? [place (or/c window? root? element?)]) boolean?]{Whether a question is open in the window.}
@defproc[(allow-asking-for! [owner owner?] [accepts? (-> any/c any/c)] [#:conversions conversions (listof conversion?) '()]) void?]{Lets code that runs under @racket[owner] ask with @racket[accepts?], and use these @racket[conversions]. They are the very same
values that it then has to give, so hand it those.}
@defproc[(command [id symbol?] [title string?] [#:run run procedure?] [#:takes takes (listof need?) '()] [#:keys keys (listof shortcut/c) '()]
                  [#:press press (or/c #f 'click 'double-click list?) #f] [#:enabled? enabled? (or/c boolean? off-because? signal? (-> any/c (or/c boolean? off-because?))) #t] [#:icon icon (or/c #f icon-name?) #f]
                  [#:help help string? ""] [#:gives gives (or/c #f kind?) #f] [#:recorded? recorded? boolean? #t]) command?]{A command, for @racket[#:commands] and for every place that takes an @racket[action]. The title, the keys, the icon and
whether it can run now are as in an @racket[action]. A procedure for @racket[enabled?] is asked about the first thing that the command takes, since one invoice is sent and another is not:
@racket[(lambda (i) (if (invoice-sent? i) (off-because "This invoice is already sent") #t))]. It is called whenever a menu or a hint may show the command, so it is quick and changes nothing. @racket[takes] says what it needs, in order: @racket[run] is called with that many things, once the person has pointed at those that were not known. When the person gives up, it is not called.

A thing of a @racket[kind] with keys is looked up again before @racket[enabled?] and @racket[run] get it, since what was shown may be an old copy. When it is gone, the command says so and does not run. @racket[(current-place)] tells both where the command was run from.

@racket[help] says in a sentence what the command does, for a script's @tt{(help)} and a model's tool. @racket[gives] is the kind of the thing that @racket[run] gives, or of the things in its list: a script and a door's client then get it by its key and label
(@secref["command-data"]). With @racket[recorded?] @racket[#f] nothing that the command was given is kept, and no script can do it again (@racketmodname[rally/scripts]): for one that takes a password, or that means nothing later.

A key runs the command on the thing that the keyboard is on. Where there is none that fits, a shortcut, a key with modifiers, asks for one, and a key alone such as @racket['delete] is left to whatever else hears it. A command that takes nothing is on its keys and in
no menu of a thing.

@racket[press] is a click that runs the command on the thing under it: @racket['click], @racket['double-click], or modifiers and then one of these, as @racket['(meta click)]. What shows the thing then does not hear that click, but it hears the press before it, so
a row is still selected. A double click is preceded by a click, so give one thing a command for only one of the two.}
@defproc[(need [accepts? (or/c kind? (-> any/c any/c))] [prompt (or/c string? procedure?)] [#:conversions conversions (listof conversion?) '()] [#:more more (or/c #f action?) #f]
               [#:name name symbol? _none]) need?]{One thing that a command takes: which will do, by a test or a @racket[kind], and what the person is asked. A procedure for
@racket[prompt] is called with the things that the command has so far. @racket[name] is what a script and a door's client call it, the kind's name unless given. The others are as for @racket[ask-for-object!].}
@defproc[(conversion [title (or/c string? (-> any/c string?))] [from? (-> any/c any/c)] [to (-> any/c any/c)]) conversion?]{Leads from a thing that @racket[from?] takes to the one that @racket[to] gives, or nowhere when that is @racket[#f]. @racket[title] says what it leads to, such as
@racket["its client"], or is a procedure of what it led to that says so. The program makes them; an @tech{owner}'s code is refused, as its procedures would be handed what is in sight.}
@defproc[(command-action [command command?] [place (or/c window? root? element?)]) action?]{For a command that is to run at another place than where it is put: an action that runs @racket[command] on the thing that the keyboard is on in the window, and asks for one where there is none that fits. One that an @tech{owner}'s code makes
always asks, since that code could run it with nobody choosing.}
@defproc[(command-run-on [command command?] [place any/c] [things list?]) any]{Runs @racket[command] on @racket[things], one for each that it takes, for code that found
them without a person. Gives what the command's procedure gives, or an @racket[off-because] when it can't run now or a thing is gone. Raises when it does not take one of them. No conversion is used, for that is a person's choice. @racket[place] is where it is run from: a
window, an element, or a value of the program's own.}
@defproc[(call-as-command [command command?] [things list?] [thunk (-> any)]) any]{Calls @racket[thunk], and has what it changes in a @racket[work] count as done by @racket[command] with @racket[things]. The command does not run. It is for a change that the program makes by itself and that a command
would make too, such as typing in a field, so that a script can do it again. Changes with one @racket[#:group] come to the last one.}
@defproc[(current-place) any/c]{Where the command that is being run or asked about was run from: an element, a window, a root, or what the program gave as the place. A command that is declared once finds by it which of several documents it is to change. @racket[#f] at any other time.}
@deftogether[(@defproc[(command? [v any/c]) boolean?] @defproc[(command-id [c command?]) symbol?] @defproc[(command-title [c command?]) string?]
              @defproc[(command-help [c command?]) string?] @defproc[(command-takes [c command?]) (listof need?)] @defproc[(command-gives [c command?]) (or/c #f kind?)]
              @defproc[(command-press [c command?]) (or/c #f 'click 'double-click list?)]
              @defproc[(need? [v any/c]) boolean?] @defproc[(need-kind [n need?]) (or/c #f kind?)] @defproc[(need-prompt [n need?]) (or/c string? procedure?)]
              @defproc[(conversion? [v any/c]) boolean?])]{A command, its parts, and what it is made of. A command is an @racket[action] as well, so @racket[action-keys], @racket[action-icon] and @racket[action-off-because] read the rest. @racket[need-kind] is @racket[#f] for a need with a test alone.}

@subsection[#:tag "kinds"]{Kinds of things}

A kind says once what Rally has to know of the program's invoices, matters or people: how to tell one, what to call it, and how to write one down as plain data and find it again. A @racket[need] takes one. The things stay the program's; Rally keeps none
and looks for a thing anew each time.

@examples[#:eval ev
(struct invoice (number client))
(define invoices (list (invoice 1042 "Okafor") (invoice 1043 "Voss")))
(define invoice-kind
  (kind 'invoice invoice? #:label (lambda (i) (format "Invoice ~a" (invoice-number i))) #:key invoice-number
        #:find (lambda (number place) (findf (lambda (i) (eqv? (invoice-number i) number)) invoices))))
(kind-key invoice-kind (first invoices))
(kind-label invoice-kind (kind-find invoice-kind 1043 #f))
(kind-find invoice-kind 9 #f)]

@defproc[(kind [name symbol?] [test (-> any/c any/c)] [#:label label (-> any/c string?) (lambda (v) (format "~a" v))] [#:key key (-> any/c key-data?) _none] [#:find find (-> key-data? any/c any/c) _none] [#:key-help key-help string? _none]) kind?]{
A kind of thing. @racket[test] knows one, and @racket[label] is what a person reads for it. @racket[key] gives what tells it from the others, and @racket[find] the thing for a key, or @racket[#f] when there is none any more. Give both or neither: without them a thing
is known on the screen alone. @racket[find] is also given the place that it is asked from, an element, a window or a value of the program's own, for a program that has several documents open. It is called on the interface thread, so it should be quick.
@racket[key-help] tells who writes a key without having seen one, as an assistant does, what it looks like. It is in @racket[command-schema].}
@defproc[(kind-of? [k kind?] [v any/c]) boolean?]{Whether @racket[v] is of the kind.}
@defproc[(kind-label [k kind?] [thing any/c]) string?]{What it is called.}
@deftogether[(@defproc[(kind-key [k kind?] [thing any/c]) key-data?]
              @defproc[(kind-find [k kind?] [key key-data?] [place any/c]) any/c])]{A thing's key, and the thing for one, or @racket[#f]. Both raise for a kind without them, and when a procedure of the kind gives something it should not.}
@deftogether[(@defproc[(kind? [v any/c]) boolean?] @defproc[(kind-name [k kind?]) symbol?] @defproc[(kind-keyed? [k kind?]) boolean?])]{A kind, what it is called in code, and whether its things have keys.}
@defproc[(key-data? [v any/c]) boolean?]{Whether @racket[v] can be a key: a string, a symbol, a boolean, a number that is no infinity and not @racket[+nan.0], or a list of these.}

@subsection[#:tag "command-data"]{Commands by keys and values}

A script, a recording and a request at a door have no thing to point at. They say it by its key, and give the parts of a record, or a value, by name. @racketmodname[rally-kit/scripting] and @racket[door-operation] do that for the commands they are given, by the procedures here,
which are for a program that has another such way in.

@examples[#:eval ev
(define sent '())
(define send
  (command 'send "Send" #:help "Sends an invoice to its client."
           #:takes (list (need invoice-kind "Which invoice?")
                         (value-need 'days "To be paid in how many days?" (number-value #:min 1) #:default (lambda () 30)))
           #:gives invoice-kind
           #:run (lambda (i days) (set! sent (cons (list (invoice-client i) days) sent)) i)))
(map command-input-name (command-inputs send))
(define gave (command-gave send (command-run-with send #f (hash 'invoice 1042))))
(list (command-thing-key gave) (command-thing-label gave))
sent
(off-because-why (command-run-with send #f (hash 'invoice 9)))
(eval:error (command-run-with send #f (hash 'invoice 1042 'days 0)))]

@defproc[(command-inputs [c command?]) (listof command-input?)]{What the command takes, as names: a need's @racket[#:name], and each part of a record. Raises for a command that takes a thing by a test alone, since nobody could say which is meant, so a program hears
of it when it starts.}
@deftogether[(@defproc[(command-input? [v any/c]) boolean?] @defproc[(command-input-name [i command-input?]) symbol?] @defproc[(command-input-label [i command-input?]) string?]
              @defproc[(command-input-optional? [i command-input?]) boolean?] @defproc[(command-input-kind [i command-input?]) (or/c #f kind?)])]{One of them: its name, what a person is asked or the part's label, whether it may be left out, and the kind of the thing, where it is one.}
@defproc[(command-schema [c command?]) hash?]{The same as a JSON schema of an object, in the words that a @racket[door-tool] takes.}
@defproc[(command-run-with [c command?] [place any/c] [inputs (hash/c symbol? any/c)]) any]{Runs @racket[c] from @racket[place] with @racket[inputs], by name: for a thing its key, or the thing itself, and for a choice its label. Gives what @racket[command-run-on] gives.
What is wrong with @racket[inputs] is raised as an @racket[exn:fail:command-input], in words that who sent them can use. What the program raises is raised too, for the caller to tell.}
@defproc[(command-gave [c command?] [v any/c]) any/c]{What @racket[c] gave, for who can't look into a thing: with a @racket[command-thing] in the place of each thing of the kind that it @racket[#:gives], and as it is otherwise.}
@deftogether[(@defproc[(command-thing? [v any/c]) boolean?] @defproc[(command-thing-value [t command-thing?]) any/c] @defproc[(command-thing-kind [t command-thing?]) kind?]
              @defproc[(command-thing-key [t command-thing?]) key-data?] @defproc[(command-thing-label [t command-thing?]) string?])]{A thing, with its kind, its key and its label.}
@defstruct*[(exn:fail:command-input exn:fail) ()]{What was sent for a command does not fit it.}

@constructor-entry[(rally/private/elements/hint-line hint-line) () element?]{One line of text that says what a click and the keys will do on what is under the pointer, or on what the keyboard is on once that was used, from the declared commands. Where there are none it is empty, and keeps its height. It takes the
keywords of every element. Give it a width, or room to grow, so that what it says fits. An @tech{owner}'s code can't make one.}

@subsection[#:tag "recognized-text"]{Text that recognizes things}

@racket[#:recognizers], on any element, is a list of @racket[recognizer]s for all the texts in it. The nearest one counts, so one on the window's content serves all of it, and @racket['()] on a part keeps them out of that part.

@examples[#:eval objects-ev #:label "The names that the program knows:"
(define clients (signal (list ada ben)))
(define (client-named people)
  (recognizer (map person-name people)
              (lambda (letters) (findf (lambda (p) (string=? (person-name p) letters)) people))))
(define letter
  (column #:recognizers (signal-map (lambda (people) (list (client-named people))) clients)
          #:commands (list (command 'call "Call" #:takes (list (need person? "Call whom?")) #:run void))
          (text-area "Ada is out, ask Ben." #:name "Letter")))
(define paper (make-headless letter #:theme test-theme))
(define (names-found)
  (headless-frame! paper)
  (map shown-object-name (shown-objects letter)))
(names-found)
(code:comment "nothing yet: they are looked for once the person pauses")
(let wait () (when (null? (names-found)) (sleep 0.05) (wait)))
(names-found)]

Start with the names that the program already has, as here: the person writes as they always do, and what is found is always right. A pattern suits numbers with a form of their own, such as @racket[(recognizer #rx"#[0-9]+" matter-of)], where
@racketidfont{matter-of} gives @racket[#f] for a number that no matter has. Patterns that guess at what a person means are often wrong, and each wrong one is something to put right.

Where the program has a @racket[kind] for its things (@secref["kinds"]), give the recognizer that. It says already what a thing is called and how it is found, and only the way from the letters to a key is left to say:

@examples[#:eval objects-ev
(struct matter (number title))
(define matters (list (matter 21 "Lease renewal") (matter 22 "License audit")))
(define matter-kind
  (kind 'matter matter? #:label matter-title #:key matter-number
        #:find (lambda (number place) (findf (lambda (m) (eqv? (matter-number m) number)) matters))))
(define by-number
  (recognizer #rx"#[0-9]+" matter-kind #:key (lambda (letters) (string->number (substring letters 1)))))]

A command that takes a @racketidfont{matter-kind} then works on a number in a text, and looks the matter up again when it runs, so it never has an old copy.

@bold{When.} Typing never waits for it. A moment after the last key, what is in sight is looked at, in a thread of its own, and what is scrolled into sight after that. Another list of recognizers, as from the signal above, has all of it looked at again. A name whose letters change is a
thing no more.

@bold{What a person sees.} A line of quiet dots under the name, the style @racket['recognized] of the theme, which a theme may make a plain one to show nothing. The thing's commands are in the menu of a right click, or of the keyboard's key for a menu, and on their shortcuts while the caret is on the name.
The text stays a text: in one that can be edited, a click, a double click or a key without Command, Control or Option never runs a command. In one that is only read they do, as for everything else that is shown. The menu also has "Don't Link", for a name that means somebody
else, which holds for as long as the view is there, and "Link" to take that back. A program's own menu has the same from the text commands @racket['dont-link] and @racket['link-again]. A screen reader says the name and "linked" when the caret comes onto one.

@bold{What is kept.} Nothing. What is found is no part of the document: it isn't saved, copied, undone or reported as a change. So nobody who gets the file learns what the program knew. To keep a link, set a text property of your own.

@bold{Text from others.} A pasted text may have been written by anyone. All that it can do is name a thing that the program has, and nothing happens until the person chooses a command. Let @racket[_thing] look in what the program holds and send the letters nowhere,
since they may be private.

@bold{To be sure.} Where the person should say which one is meant, let them pick it: @racket[#:completions] (@secref["text-completion"]) offers names as they are typed, and a text property keeps the choice with the text, which @racket[#:objects] then shows.

@bold{Two of one name.} When two clients are called Smith, @racket[_thing] can give a value of the program's own that stands for both. Let @racket[#:object-menu] give an entry for each of them.

@bold{Extensions.} The recognizers of the program look into no text that an @tech{owner}'s code made, and those of an owner into none but its own.

@section[#:tag "module-rally-diagram"]{Diagrams: @racketidfont{rally/diagram}}
@defmodule[rally/diagram]

A diagram shows a program's things as parts, and a line from each to what it leads to: who reports to whom, the parts of an agreement, the steps of some work. What it stands for is the program's.
The diagram finds places for the parts, and a person chooses one, opens its menu and moves it.

@bold{What it shows} is a @racket[diagram-source]: the things, and a procedure that gives what each leads to. The first thing alone will do when all others are reached from it. A thing that is reached twice is one part, by its
@racket[#:key]. Lines may run in a circle. Give another source, or a signal of one, when the things have changed.

@bold{Places.} The parts stand in layers the way that @racket[#:flow] says, and the same things always get the same places. A part that a person moves stays where it was put, and moves no other. @racket[#:places] has the places of those parts only,
a hash from a key to the middle of the part, as @racket[(cons x y)] in the diagram's own units, and @racket[#:on-move] gets the new hash. It is data, to be written and read. An empty hash puts all parts back. Undo is the program's, which has the old hash.

@bold{Parts are linked to their things} (@secref["module-rally-objects"]). So @racket[#:object-menu], @racket[#:commands] and @racket[ask-for-object!] work on them with nothing more. To let a person join two parts, declare a command that
takes two things: it is in the menu of the first, and the person points at the second.

@bold{Keys.} An arrow chooses the nearest part that way, Home and End the first and the last, and a letter the next one whose label starts with it. Shift with an arrow moves the chosen part. Return is @racket[#:on-activate], as a double click is. The
shortcut key with @litchar{+}, @litchar{-} and @litchar{0} zooms, as a pinch and the wheel with that key do. Escape puts a part that is being dragged back.

@bold{How large.} Up to 500 parts and lines the places are found within a frame, which takes about 20 ms for 200 parts. For more the window goes on while they are found, for 3,000 parts from a quarter of a second to several, the most
where many lines cross. The diagram before it stays meanwhile, or an empty ground at first. Moving a part doesn't lay out again: a frame of it takes 4 to 13 ms.

@bold{A screen reader} hears a part's label, its detail, and what it leads to and what leads to it, with the labels of the lines.

@bold{On paper}, a diagram with @racket[#:zoom 'fit] is as wide as the page: give it to @racket[paginate].

@examples[#:eval diagram-ev #:label "The gallery's page \"Diagrams\" shows three. One of four people, of whom one is moved by a key:"
(define reports (hash "Ada" '("Ben" "Clara") "Clara" '("Dev")))
(define people (diagram-source '("Ada") (lambda (name) (hash-ref reports name '()))))
(define d (diagram #:source people #:name "Who reports to whom"
                   #:on-move (lambda (places) (printf "moved: ~s\n" (hash-keys places)))))
(define h (make-headless d #:width 400 #:height 300))
(headless-frame! h)
(diagram-select! d "Clara")
(root-focus! (headless-root h) d)
(headless-key! h 'right #:mods '(shift))
(property d 'selected)]

@constructor-entry[(rally/private/elements/diagram diagram) () element?]{Shows the things of @racket[#:source]. @racket[#:zoom] is a number, or @racket['fit] for as large as shows all of it and never larger than its own size; @racket[#:on-zoom] hears
what the person zooms to. @racket[#:lines] are curves, or @racket['square] with right angles, as in a chart of an organization. With @racket[#:movable? #f] nobody moves a part. With a @racket[#:drag] of the program's own, the pointer drags what that gives, and only the keys move a part.
@racket[#:selected] is a part's key, and @racket[#:empty] is what it says when it has no parts. A finger scrolls the diagram and doesn't move a part.

Its style has the parts @racket['part], with the ground, border and text of a part, @racket['hover] and @racket['selected], whose border it has then, @racket['detail], @racket['line], whose border is the line's ink and whose foreground is its label's, and @racket['scroll-bar].}
@defproc[(diagram-source [things list?] [joined (-> any/c list?)]
                         [#:label label (-> any/c string?) ~a] [#:key key (-> any/c any/c) values]
                         [#:detail detail (-> any/c (or/c #f string?)) (lambda (_) #f)]
                         [#:icon icon (-> any/c (or/c #f icon-name?)) (lambda (_) #f)]
                         [#:shape shape (-> any/c (or/c 'box 'round 'ellipse 'diamond)) (lambda (_) 'box)]
                         [#:color color (-> any/c (or/c #f color/c)) (lambda (_) #f)]
                         [#:presents presents (-> any/c any/c) values])
         diagram-source?]{The parts are @racket[things] and all that is reached from them. @racket[joined] gives what a thing leads to: a list of things, or of @racket[diagram-link]s. A thing on a part of
some @racket[color] is written in black or white, whichever can be read. @racket[presents] is what a part stands for, for menus and commands.}
@defproc[(diagram-link [thing any/c] [#:label label (or/c #f string?) #f] [#:dashed? dashed? boolean? #f] [#:arrow? arrow? boolean? #t]) diagram-link?]{A line to @racket[thing] that says something, is dashed, or has no arrow.}
@deftogether[(@defproc[(diagram-source? [v any/c]) boolean?] @defproc[(diagram-link? [v any/c]) boolean?] @defproc[(diagram? [v any/c]) boolean?])]{}
@defproc[(diagram-select! [d diagram?] [key any/c]) boolean?]{Chooses the part with that key, as a click does, and brings it into view. The result says whether there is one. A part of a large diagram that has no place yet comes into view when it has one.}
@defproc[(diagram-part-rect [d diagram?] [key any/c]) (or/c #f rect?)]{Where that part is, in the element's coordinates, also when it is out of view. For a part that isn't there, or has no place yet, it is @racket[#f].}
@defthing[diagram-type element-type?]{The diagram's element type, as @secref["module-rally-element"] uses them.}
@defidform[diagram-style-names]{The names of the diagram's style, for a theme's @racket[element-style].}

@section[#:tag "module-rally-pictures"]{Pictures from strangers: @racketidfont{rally/pictures}}
@defmodule[rally/pictures]

A picture's file is read by a large library, and one made to harm can use a fault in it to take over the program that reads it. So a program that shows
pictures from anywhere, such as attachments, downloads or what is pasted, can have them decoded in another program, which the
system holds in a sandbox (@racket[launch-sandboxed-worker]): it reads its own files and nothing of the person's, and it reaches no
network. What comes back is a size and pixels, and is checked.

@codeblock|{
(define apart (picture-worker))
(define problem (picture-worker-problem apart))
(if problem
    (log-warning "Pictures are decoded in this program: ~a" problem)
    (current-picture-worker apart))}|

Rally does not do this by itself. It takes a second Racket, with some tens of megabytes while it runs; the first picture waits for it to start, a third of a second or more; not
every system has the sandbox; and on Windows the access lists of the files that the worker reads are changed, as @racket[launch-sandboxed-worker] says.

@defproc[(picture-worker [#:program program (or/c #f path-string?) #f] [#:arguments arguments (listof string?) '()] [#:read read (or/c #f (listof path-string?)) #f]
                         [#:seconds seconds (>/c 0) 10] [#:memory-limit megabytes (or/c #f exact-positive-integer?) 2048]) picture-worker?]{
A program that decodes pictures. It starts when the first one comes, decodes one after the other, and ends when none came for half a minute. One that crashes, that takes longer than
@racket[seconds] for a picture, or whose answer cannot be right is ended: that picture is one that cannot be read, the log says why, and the next one starts the program again.

The same program decodes many pictures, since starting it takes longer than most of them do. So a picture that takes it over can change those that come after it, until it ends. Programs that need
more than that make a worker for each source.

With no @racket[program] it is the Racket that runs this one, which may then read Racket's own folders and a few of Rally's, and @racket[read] adds to them. An application made with
@exec{raco rally-bundle} starts itself once more to be this program, and its maker does nothing for it; it is then asked to decode pictures by the argument @tt{--rally-picture-worker}. One made with @exec{raco exe} alone has
no Racket: make a second executable, of a module that calls @racket[run-picture-worker], hand both to @exec{raco distribute}, and give the second one's path as @racket[program]. It may read
the folder it is in, or in its place what @racket[read] lists, which then has to be the whole folder that @exec{raco distribute} made.}
@defproc[(run-picture-worker) void?]{Decodes pictures for the program that started this one, until that ends. It is all that the second executable of an application made with @exec{raco exe} does:
@codeblock|{
#lang racket/base
(require rally/pictures)
(module+ main (run-picture-worker))}|}
@defproc[(picture-worker? [v any/c]) boolean?]{Whether @racket[v] is one.}
@defproc[(picture-worker-problem [worker picture-worker?]) (or/c #f string?)]{Why @racket[worker] can't decode anything here, or @racket[#f]: the system has no sandbox
(@racket[sandbox-problem]), or there is no program to start. A worker with a problem never decodes in this program instead: its pictures cannot be read. So ask before relying on it.}
@defparam[current-picture-worker worker (or/c #f picture-worker?) #:value #f]{The worker for pictures that are pasted or dropped. With @racket[#f] they are decoded in
this program. Set it before the first window opens. A pasted picture is then answered later, without holding up the window; a dropped one is waited for.

@racket[read-picture] goes on to decode in this program, for its own pictures. On macOS a TIFF is turned into a PNG by the system in this program first, also with a worker.}
@defproc[(request-picture [from (or/c path-string? input-port? bytes?)] [on-picture (-> (or/c #f picture?) any)] [#:scale scale (or/c (and/c rational? (>/c 0)) 'file) 1]
                          [#:worker worker (or/c #f picture-worker?) #f]) void?]{Decodes the picture in a file, a port or bytes in @racket[worker], otherwise in the current one, otherwise in one that all such
requests share. It returns at once, and @racket[on-picture] gets the picture on the interface thread, once a window is open, or @racket[#f] when it cannot be read or has more pixels than
@racket[current-picture-limit]. A file that is not there raises at once.}

@examples[#:eval ev #:label "A picture's file, read apart from the program:"
(require rally/pictures)
(define worker (picture-worker #:seconds 5))
(list (picture-worker? worker) (current-picture-worker))
(define (show-attachment file shown)
  (request-picture file (lambda (p) (signal-set! shown p)) #:worker worker))]

@section[#:tag "module-rally-element"]{New kinds of element: @racketidfont{rally/element}}
@defmodule[rally/element]

For someone who makes a new kind of element: @racket[define-element], layout, events, semantics and styles.

@subsection{The invoker}
@declare-exporting[rally/test rally/element]

Rally calls an application's code in one way: through the @deftech{invoker}. Actions, callbacks such
as @racket[#:on-change], signal observers, timers and the answers of dialogs all pass through it.
Procedures that compute a value for Rally, such as a @racket[computed] thunk, do not; what they raise
reaches whoever asked for the value.

@defparam[current-invoker invoke invoker/c]{Given a thunk, a default and an @racket[invocation?], runs the thunk and answers
its result, or answers the default. An application sets its own to report by @tech{owner}, or to run callbacks with limits of its own. It
runs as the program's code, whoever's code the thunk calls. The default is @racket[guarded-invoker].}
@defthing[invoker/c contract?]{@racket[(-> (-> any) any/c invocation? any)]}
@defproc[(guarded-invoker [thunk (-> any)] [default any/c] [what invocation?]) any]{Catches whatever @racket[thunk]
raises, logs it to the @racketidfont{rally} topic as an error that says what was called, and answers @racket[default].}
@defproc[(direct-invoker [thunk (-> any)] [default any/c] [what invocation?]) any]{Calls @racket[thunk] and lets a raise
out, for a test that wants the error.}
@defproc[(invoke-callback [proc procedure?] [arg any/c] ... [#:default default any/c (void)] [#:kind kind invocation-kind/c 'callback]
                          [#:name name (or/c #f symbol?) #f] [#:element element any/c #f]
                          [#:owner owner (or/c #f owner?) (if element (element-owner element) (current-owner))]) any]{
Calls @racket[proc] through @racket[current-invoker], as code of @racket[owner]. Of an owner that is closed it calls nothing, and answers
@racket[default].}

@examples[#:eval ev
(define (loud thunk default what)
  (printf "calling ~a\n" (invocation->string what))
  (guarded-invoker thunk default what))
(parameterize ([current-invoker loud])
  (invoke-callback + 1 2 #:name 'sum))
(eval:error (parameterize ([current-invoker direct-invoker])
              (invoke-callback (lambda () (error "no")))))]

@subsubsection[#:style 'unnumbered]{What an invoker is told, from @racketmodname[rally], @racketmodname[rally/element] and @racketmodname[rally/test]}
@declare-exporting[rally/test rally/element rally/owners]

@deftogether[(@defproc[(invocation? [v any/c]) boolean?]
              @defproc[(invocation-kind [i invocation?]) invocation-kind/c]
              @defproc[(invocation-name [i invocation?]) (or/c #f symbol?)]
              @defproc[(invocation-owner [i invocation?]) (or/c #f owner?)]
              @defproc[(invocation-element [i invocation?]) any/c])]{A call of code that is not Rally's: for what, the property or hook by
name, whose code it is, and the element it belongs to. Each but the kind is @racket[#f] where there is none to tell, as for the element of a
signal's observer.}
@defthing[invocation-kind/c flat-contract? #:value (or/c 'callback 'observer 'timer 'layout 'paint 'semantics 'event)]{The last four are
hooks of an element type (@racket[define-element]) that is not Rally's, or whose element has an @tech{owner}. When one raises, Rally goes on
with what it had: the last layout, the last painting, no name for a screen reader, an event that nobody took.}
@defproc[(invocation->string [i invocation?]) string?]{For a report, such as @racket["on-change of text-field at notes.rkt:14:2, owner Notes"]:
what was called, where in the program the element was made, and whose code it is. A signal's observer is told by its procedure.}
@defproc[(fault-owner [raised any/c] [i invocation?]) (or/c #f owner?)]{Whose code was at fault when @racket[raised] was raised in the call
@racket[i], as far as that can be told: an owner, or @racket[#f] for the program itself. It can be another than @racket[invocation-owner],
whose code was called:

@itemlist[
@item{A value that broke the contract of @racket[value-for-owner] or @racket[value-from-owner] is the fault of the side that broke it.}
@item{A value that a control refuses, from a @tech{signal}, is the fault of the code that set the signal. What another thread posted counts as the program's.}
@item{Anything else is the fault of the code that was called.}]}

@subsubsection{Failures that a person can do something about}
@declare-exporting[rally/element]

An invoker that keeps what failed, so that it can be shown and run again (rally #656). @racketidfont{rally-kit/failure-bar} shows it.

@defproc[(make-failure-log [#:otherwise otherwise invoker/c guarded-invoker]) failure-log?]{Keeps failures. What @racket[otherwise] does with one is done as well: the windows go on at once, with the call's default.}
@defproc[(failure-log? [v any/c]) boolean?]{Whether @racket[v] is one.}
@defproc[(failure-log-invoker [log failure-log?]) invoker/c]{For @racket[current-invoker].}
@defproc[(failure-log-failures [log failure-log?]) signal?]{A signal of the failures that nobody has dealt with, the oldest first. A hook that fails in each frame is one failure.}
@defproc[(call-retryable [thunk (-> any)]) any]{Runs @racket[thunk], and says that it may be run again from its start if something in it raises. What it did before that was done, so only its author can say so.}
@defproc[(failure? [v any/c]) boolean?]{Whether @racket[v] is a failure.}
@defproc[(failure-raised [failure failure?]) any/c]{What was raised: an exception, or another value.}
@defproc[(failure-invocation [failure failure?]) invocation?]{Whose code was called, and for what.}
@defproc[(failure-fault [failure failure?]) (or/c #f owner?)]{Whose code was at fault: @racket[fault-owner] of the two before.}
@defproc[(failure-retryable? [failure failure?]) boolean?]{Whether it can be run again: what @racket[call-retryable] ran, or an element's own layout or drawing. Not once its owner is closed.}
@defproc[(failure-retry! [log failure-log?] [failure failure?]) void?]{Runs it again. If it fails again, that is a new failure.}
@defproc[(failure-skip! [log failure-log?] [failure failure?]) void?]{Leaves it. An element's hook that was skipped is not offered again.}

@subsection[#:tag "common-properties"]{Elements and their properties}
@declare-exporting[rally/element rally]
@stable[element?]

Every element is made by a constructor that takes its @deftech{properties} as keyword arguments,
checked by each property's contract, and its children as positional arguments; @racket[#f]
children are dropped. An unknown keyword is an error that names the closest property.

A property's value comes from one of three sources, in order: the argument given to the
constructor, the theme's @deftech{element style} for the element, then the property's default.
A few properties (@racket[theme], @racket[direction], @racket[scale]) are inherited from the
element's context when none of the three gives one.

Most properties accept a signal in place of a value; the element then shows the signal's value as
it changes. It follows the signal while it is in a @tech{root}: an element that is in none, because it is
not shown yet or has left the tree, keeps the value it had and takes the signal's as it joins one.

Every element accepts these properties:
@itemlist[
@item{Size: @racket[#:width], @racket[#:height], @racket[#:min-width], @racket[#:max-width],
      @racket[#:min-height], @racket[#:max-height], @racket[#:grow], @racket[#:align-self].}
@item{Grid placement: @racket[#:grid-row], @racket[#:grid-column], @racket[#:row-span],
      @racket[#:column-span].}
@item{On paper: @racket[#:page-break-before?], with which @racket[paginate] starts a page at the element.}
@item{State: @racket[#:enabled?], @racket[#:visible?].}
@item{Look: @racket[#:style] (the element style's name), @racket[#:style-class],
      @racket[#:theme], @racket[#:direction], @racket[#:look-from]. A style or a class that the theme has no rules for
      changes nothing but the look, and is logged once to the @racketidfont{rally} topic as an error, with the names there are.}
@item{Effects: @racket[#:opacity], from 0 to 1, of the element and all that is in it, drawn as one picture; at 0 it still
      takes the pointer and the focus, and @racket[#:visible?] is what takes it away. @racket[#:shadow], what the element
      throws on what is behind it: a @racket[shadow], a list of them, or the name of one of the theme's effects. The
      shadow follows the box the element draws, with corners of @racket[#:shadow-radius], or of its own radius. It
      shows outside the element's bounds and takes no room there; a container that clips cuts it. @racket[#:effects], filters
      on the element and all that is in it, drawn as one picture: a list of them, or the theme's name for one
      (@secref["filters"]).}
@item{@racket[#:cursor], the pointer's shape over the element and what is in it, a @racket[cursor/c]; or a procedure
      of a position in the element that gives one, for an element whose parts differ. With @racket[#f], as it is at
      first, the element's type decides (an I-beam over text that can be selected), or else its container.}
@item{Meaning: @racket[#:name], @racket[#:role], @racket[#:presents] (the value the element stands
      for), @racket[#:objects], @racket[#:object-menu], @racket[#:commands] and @racket[#:recognizers] (@secref["module-rally-objects"]), @racket[#:labelled-by] and @racket[#:described-by] (lists of elements or their
      @racket[#:key]s), @racket[#:live] (@racket['polite] or @racket['assertive], to have its changes
      announced).}
@item{Actions: @racket[#:keys], a hash from a key (a character or a symbol such as
      @racket['enter], or a list of modifiers then the key) to an @tech{action} or a thunk, run when the element or one
      of its descendants has the focus and nothing nearer takes the key. The modifiers are @racket['shift],
      @racket['control], @racket['alt] and @racket['meta], in any order; @racket['meta] is the system's shortcut key,
      Command on macOS and Control elsewhere, so @racket['(meta #\s)] is the same binding on each
      (@racketmodname[rally]). A sign is written without the Shift that makes it, @racket['(meta #\+)], and Shift with a
      digit or sign means the Shift key and that key (@racket['(meta shift #\7)]). A key written any other way is refused;
      @racket[#:context-menu], a list of actions, or a procedure that returns one, a menu or @racket[#f], and that takes
      nothing or the element; a text field and a text view have one of their own (@racket[edit-menu]);
      @racket[#:tooltip].}
@item{Drag and drop: @racket[#:drag], a procedure of a position in the element that gives what a press there drags, and
      @racket[#:drop], a @racket[drop-target] (@secref["drag"]).}
@item{@racket[#:key], a value that identifies the element among its siblings.}]

@bold{Every element's keywords.} What each takes, and what it is when nothing sets it. Each takes a @tech{signal} of such a
value too. The entries for elements and controls below list the keywords of their own, with their contracts, and these come
with them; @racket[value-contract] of a constructor gives them all.

@constructor-keywords[(rally/private/mechanisms/layout column) #:common]

@bold{Keywords for the look.} Elements that draw (@racket[text], @racket[image], @racket[canvas], @racket[button],
@racket[text-field], @racket[text-view], @racket[list-view], @racket[grid-view], @racket[split-pane], @racket[scroll-area],
@racket[dock]), and controls built on them, also take these. The theme's @tech{element style} gives them, so an application seldom does. A colour is
a theme's role or a colour, a background or a border may be a gradient (@racketmodname[rally/draw]), and a measure is one of a theme's metrics or a number. A font is a type role of the theme
(@racket['title]), @racket['bold], a font, or a @racket[text-style] laid over the theme's font, which gives its size, weight,
slant and family and may give nothing else. A signal of a style is how an application zooms a text:
@racketblock[(text-view document #:font (signal-map (lambda (percent) (text-style #:size (/ percent 100))) zoom))]

@constructor-keywords[(rally/private/elements/button button) #:style]

@defproc[(element? [v any/c]) boolean?]{Whether @racket[v] is an element.}

@subsection{Defining an element}
@declare-exporting[rally/element]

An application composes the elements this manual lists. A new kind of element, with its own painting,
layout or input, is defined with @racket[define-element]; do that when no composition can do the job.

@defform[(define-element name option ...)
         #:grammar ([option (code:line #:properties properties-expr) (code:line #:content property-name)
                            (code:line #:intrinsic (el . -> . size)) (code:line #:layout (el constraints . -> . size))
                            (code:line #:min-content (el . -> . (or/c #f width)))
                            (code:line #:paint (el g w h . -> . any)) (code:line #:hit (el x y . -> . boolean))
                            (code:line #:on-event (el event . -> . boolean))
                            (code:line #:focusable? boolean-or-proc) (code:line #:states (el . -> . symbols))
                            (code:line #:role symbol) (code:line #:semantics (el . -> . semantics))
                            (code:line #:rows (el . -> . vnodes)) (code:line #:row-texts (el which . -> . row-texts))
                            (code:line #:active-row (el . -> . key-or-focus-in))
                            (code:line #:merge-children? #t) (code:line #:exclude-children? #t)
                            (code:line #:out-of-flow? #t)
                            (code:line #:relayout-boundary? #t) (code:line #:repaint-boundary? #t)
                            (code:line #:child-boundaries? #t)
                            (code:line #:damage-differences? #t)
                            (code:line #:edits (lambda (el) edits))
                            (code:line #:cursor (lambda (el x y) shape))
                            (code:line #:drag (lambda (el x y) drag)) (code:line #:drop (lambda (el) target))
                            (code:line #:paint-over (el g w h . -> . any))
                            (code:line #:outline (lambda (el w h) rect))
                            (code:line #:overflow (lambda (el) distance))
                            (code:line #:pans (lambda (el) axes))
                            (code:line #:style-names (declared ...))])]{
Defines the constructor @racket[name], the predicate @racketidfont{name?} and the descriptor
@racketidfont{name-type}. An element that shows text or rows must give @racket[#:semantics].

@racket[#:merge-children?] folds the children into this element for assistive technology, as a
button's label is part of the button. @racket[#:exclude-children?] leaves them out, as decoration.
@racket[#:out-of-flow?] gives the element no room in its panel, as for a popup.
@racket[#:active-row] is the key of the row that has the focus when the element has it, or @racket[#f]; a @racket[focus-in]
names another element instead, whose active row it is.
@defstruct*[focus-in ([element element?])]{For @racket[#:active-row]: the keys move a row of @racket[element], as those of a
field do in the list of its suggestions.}

@racket[#:row-texts] is for an element that shows only some of its rows at a time: the texts of all of them (@racket[which] is
@racket['all]) or of those selected (@racket['chosen]), as a @racket[row-texts], or @racket[#f]. @racket[root->text] reads them.
@defstruct*[row-texts ([count exact-nonnegative-integer?] [key (-> exact-nonnegative-integer? any/c)]
                       [cells (-> exact-nonnegative-integer? (listof string?))])]{What an element's @racket[#:row-texts] gives (rally #466): how many rows
there are, and for each, by its number, its key and the texts of its cells. They are made when they are asked for, and hold until the rows change.}
@deftogether[(@defproc[(element-row-texts [el element?] [which (or/c 'all 'chosen)]) (or/c #f row-texts?)]
              @defproc[(row-texts-line [t row-texts?] [i exact-nonnegative-integer?]) string?]
              @defproc[(row-texts->string [t row-texts?]) string?])]{The texts of @racket[el]'s rows, or @racket[#f] when it has none; a row as a
line, with tabs between its cells; and all rows, a line for each.
@examples[#:eval ev
(define books (list-view #:source (list-source '("SICP" "HtDP")) #:selected "HtDP"))
(row-texts->string (element-row-texts books 'all))]}

Rally keeps what a @racket[#:paint] procedure drew and draws that again for as long as the element is
unchanged, so the procedure does not run each time the element's part of the window is repainted. It runs
again after one of the element's properties that affects @racket[paint] is set, after a state or its
style changes, after its layout runs, after @racket[(invalidate! el '(paint))], and after the painter of
an element above it runs. A painter may therefore draw from its element's properties, states and style
and from those of the elements above it. When it draws from anything else (a child's state, a value kept
outside the tree), the code that changes that must call @racket[invalidate!] on the element.

@racket[#:min-content] is for an element that can be narrower than its natural width, as a text that wraps is: the
narrowest it can be without cutting anything, or @racket[#f]. A panel passes its children's up. See
@racket[min-content-width].

@racket[#:pans] gives the ways in which a finger scrolls the element now, a list of @racket['x] and @racket['y]. The scroll
comes as @racket[wheel-event]s with a phase, as a touchpad's does. A finger that moves another way is a press, and its moves go
to what is under it.

@racket[#:cursor] gives the pointer's shape at a point, a @racket[cursor/c], or @racket[#f] to leave it to the container.
While the element is pressed it is asked wherever the pointer has got to.

@racket[#:paint-over] draws above the element's children, where @racket[#:paint] draws below them: for a mark that they may
not cover, such as the line where a list would take a drop. It runs whenever @racket[#:paint] does, and what it drew is kept and
drawn again in the same way.

@racket[#:outline] gives the box that the element's look draws, inside its bounds of @racket[w] by @racket[h], when that is
not all of them, as in a button that is taller than its box. The element's shadow follows it.

@racket[#:overflow] says how far outside its bounds the painter draws, on every side, as for a ring round what has the focus.
It is @racket[0] unless given, and may depend on the element's properties, states and style. Rally then repaints that far out. The
element takes no more room and no more of the pointer for it, and past the edge of a container that clips
it shows only on the sides where the element's own bounds end inside that container.

@racket[#:drag] and @racket[#:drop] are for a type that drags or takes something by itself, as a dock's tabs do
(@secref["drag"]). They give a @racket[drag] and a @racket[drop-target], or @racket[#f]. The keywords of the same names, which every
element has, come first. An element that follows a held pointer in its own @racket[#:on-event] calls @racket[claim-press!].

@racket[#:style-names] declares what an element style for the type may name besides what every style may, as
@racket[define-style-names] does: @racket[(#:parts (knob track) #:states (open) #:properties (needle))]. A misspelt one in
@racket[(element-style #:for @#,racketvarfont{name} ...)] is then a syntax error. It defines
@racketidfont{name-style-names}, which a module provides beside @racket[name].

@racket[#:edits] is for an element that edits text: the standard editing commands it takes, as an @racket[edits/c], by
which menus show Copy, Undo and the like as enabled or grey. Its @racket[#:on-event] gets an @racket[edit-event] for each
it is asked to do.

@racket[#:damage-differences?] is for a painter that draws many parts, such as the rows of a text. When the
element is marked for paint, Rally runs the painter, compares what it draws with what it drew last, and repaints
only where the two differ. Draw each part inside a clip of its own (@racket[call-with-clip]), since a part that
holds text counts as all of the clip it is in. An image is compared by identity, so draw a new image and do not
draw into one that was shown.

@racket[#:relayout-boundary?], @racket[#:repaint-boundary?] and @racket[#:child-boundaries?] declare a boundary (@secref["boundaries"]). @racket[#:relayout-boundary?] says the
element's size does not follow its content; a procedure says so for one element, as it is laid out. @racket[#:repaint-boundary?] says that what it draws and its
children end at its bounds, whatever its @racket[#:clip-children?] says; give it to an element that shows part of its
content, such as the rows in view of a long list, since nothing repaints what an element drew outside its bounds. @racket[#:child-boundaries?] says it clips
each child to that child's bounds. Most types declare nothing: an element laid out under tight
constraints is a relayout boundary, and one whose @racket[#:clip-children?] is true is a repaint
boundary.}

@defform[(properties [name default affect ... option ...] ...)
         #:grammar ([affect measure arrange paint accessibility style]
                    [option #:inherits (code:line #:contract flat-contract-expr) #:incomparable #:undescribed
                            (code:line #:event value) (code:line #:event (value property))])]{
A list of properties, for @racket[#:properties]. The affects say what a change calls for.
@racket[#:incomparable] marks a property whose values cannot be compared, such as a painter: see
@secref["rebuilding"].

The rest says what a property is in a view described as data (@racketmodname[rally/description]; rally #466), beside the property and in no other list. One with plain
data is described as it is. @racket[#:event] is for a callback: it comes back as an event with the plain data that @racket[value] makes,
a procedure of the element and the callback's arguments. With @racket[_property] the event is also the news that the person changed that
property, as @racket[#:on-change] is of a field's text. @racket[#:undescribed] keeps a property out of descriptions.}

@defform[(define-properties id [name default affect ... option ...] ...)]{Defines @racket[id] as the list that
@racket[properties] makes, for more than one element or control. Its names are known while a module compiles, so that a constructor whose
@racket[#:properties] are @racket[(append id (properties ...))] still says at once which option is misspelt.}

@examples[#:eval ev
(define-element meter
  #:properties (properties [value 0 paint accessibility #:contract (real-in 0 1)])
  #:content 'value
  #:intrinsic (lambda (el) (size 100 8))
  #:paint (lambda (el g w h) (fill-rect! g "seagreen" 0 0 (* w (property el 'value)) h))
  #:semantics (lambda (el) (semantics #:role 'progress #:value (property el 'value))))
(define level (signal 1/4))
(define m (meter #:value level #:name "Disk"))
(define h (make-headless m #:theme light-theme))
(signal-set! level 1/2)
(accessibility-tree m)
(eval:error (meter #:value 2))]

@defproc[(property-source [el element?] [name symbol?])
         (values any/c (or/c 'argument 'style 'context 'default))]{Its value and where it came from.}

@defproc[(clear-property! [el element?] [name symbol?]) any]{}
@defproc[(set-uncontrolled! [el element?] [name symbol?] [v any/c]) any]{Sets the property unless the
caller gave it a signal, in which case the caller decides.}
@defproc[(element-binding [el element?] [name symbol?]) (or/c #f signal?)]{The signal a property follows.}

@defproc[(run-callback! [el element?] [name symbol?] [arg any/c] ...) void?]{Calls what a callback
property holds, if anything, through the @tech{invoker}.}

@deftogether[(@defproc[(has-state? [el element?] [state symbol?]) boolean?]
              @defproc[(add-state! [el element?] [state symbol?]) any]
              @defproc[(remove-state! [el element?] [state symbol?]) any]
              @defproc[(set-state! [el element?] [state symbol?] [on? any/c]) any])]{States, such as
@racket['hover], choose the rules of an @tech{element style}.}
@defproc[(claim-press! [el element?]) void?]{Called when a @racket['pointer-down] comes, by an element that will follow the pointer
itself while it is held, as a text does for its selection: the press starts no drag (@secref["drag"]), of the element or of what it
is in.}

@deftogether[(@defproc[(element-id [el element?]) exact-positive-integer?]
              @defproc[(element-key [el element?]) any/c]
              @defproc[(element-data [el element?]) hash?]
              @defproc[(element-owner [el element?]) (or/c #f owner?)]
              @defproc[(element-control [el element?]) (or/c #f symbol?)]
              @defproc[(element-visible? [el element?]) boolean?]
              @defproc[(element-enabled? [el element?]) boolean?]
              @defproc[(element-off-because [el element?]) (or/c #f off-because?)]
              @defproc[(element-focusable? [el element?]) any/c])]{@racket[element-data] is a mutable
hash for the element's own state, made when it is first asked for. @racket[element-owner] is the @tech{owner} whose code made it, or
@racket[#f] for the program. @racket[element-control] is the name of the control that it was made as, such as @racket['tabs], whatever it is composed of and
whatever its style, or @racket[#f] when no control made it. @racket[element-off-because] is why the element is off (@secref["why-off"]), its own reason or that of the outermost element around it that is off,
and @racket[#f] when that gives none or the element is on.}


@deftogether[(@defproc[(element-parent [el element?]) (or/c #f element?)]
              @defproc[(element-children [el element?]) (listof element?)]
              @defproc[(element-ancestors [el element?]) (listof element?)]
              @defproc[(element-descendants [el element?]) (listof element?)]
              @defproc[(element-root [el element?]) element?])]{The tree. For the code of an @tech{owner} it ends at the edge of the view
that the owner made.}

@deftogether[(@defproc[(element-size [el element?]) size?]
              @defproc[(element-bounds [el element?]) rect?]
              @defproc[(element-absolute-bounds [el element?]) rect?])]{After layout, in the parent's
coordinates and in the window's.}

@deftogether[(
              @defproc[(element-type? [v any/c]) boolean?]
              @defproc[(element-type [el element?]) element-type?]
              @defproc[(element-type-name [t element-type?]) symbol?]
              @defproc[(element-type-properties [t element-type?]) (listof symbol?)]
              @defproc[(element-type-has-semantics? [t element-type?]) boolean?]
              @defproc[(element-type-has-rows? [t element-type?]) boolean?])]{What a tool can ask. A
type is registered by its name and the module that defines it.}

@deftogether[(@defproc[(constructor? [v any/c]) boolean?]
              @defproc[(constructor-properties [c constructor?]) (listof property-spec?)]
              @defproc[(constructor-own-properties [c constructor?]) (listof property-spec?)])]{The procedure that
@racket[define-element], @racket[define-control] or @racket[control-procedure] makes, the properties it takes as keywords, and those of them that are
its own and not every element's. It carries a contract made from them, which @racket[value-contract] gives; the entries for elements
and controls in this manual are made from them too.}

@examples[#:eval ev
(map property-spec-name (constructor-own-properties row))
(contract? (value-contract row))
(eval:error (row #:gap 'wide))]

@defform[(takes/c (-> argument ... result))]{A contract for a property that is a procedure.
A property's contract is flat, so all that @racket[takes/c] checks of a procedure is how many arguments it takes. What they
are is for the reader of an error or of a manual: @racket[(or/c #f (takes/c (-> string? any)))].}

@subsubsection[#:style 'unnumbered]{Defining an element, from @racketmodname[rally] and @racketmodname[rally/element]}
@declare-exporting[rally/element rally]

@defproc[(property [el element?] [name symbol?]) any/c]{A property's value now.}

@defproc[(set-property! [el element?] [name symbol?] [v any/c]) any]{The element's own change to its
property. A caller changes the signal it passed instead. A value that the property's contract does not accept raises
@racket[exn:fail:contract], as it does when the element is made.}

@defproc[(invalidate! [el element?] [what (listof (or/c 'measure 'arrange 'paint 'accessibility 'style))]) any]{
Says what changed; the next frame does that much work. @racket['measure] marks the element's
ancestors up to the nearest relayout boundary, @racket['arrange] lays @racket[el] alone out again when it is such a
boundary, for a change inside it that leaves its size as it is, and @racket['paint] damages the element's bounds as far
as the repaint boundaries around it show them (@secref["boundaries"]).}

@deftogether[(@defproc[(append-child! [el element?] [child element?]) any]
              @defproc[(insert-child! [el element?] [child element?] [i exact-nonnegative-integer?]) any]
              @defproc[(remove-child! [el element?] [child element?]) any]
              @defproc[(set-children! [el element?] [children (listof element?)]) any])]{Change the
tree. An element is in one container: to put one that has a parent into another is an error that names both,
as it is in a constructor, so take it out first with @racket[remove-child!]. (An element given among
@tech{inputs} moves by itself when the new inputs of the same view put it elsewhere.) @racket[append-child!] takes constant time, and
@racket[set-children!] takes one pass over the old and the new children: those that leave are let go, those
that arrive are marked to be styled, laid out and painted, and those that stay keep their layout wherever
they now stand, so reordering a long list lays out only its parent. An element given twice is an error.}

@subsection[#:tag "lifetimes"]{What lives as long as a view}
@declare-exporting[rally/element rally]
@stable[while-attached!]

@defproc[(while-attached! [el element?] [start (-> any)]) element?]{Ties an application's work to @racket[el]
and returns @racket[el], so a function that makes a view can wrap what it returns. @racket[start] runs each
time @racket[el] joins a @tech{root}, once the frame's layout is done. When @racket[el] leaves, or its window
closes, the work ends: if @racket[start] returned a procedure, it is called, and then every thread, port
and timer that @racket[start] made is shut down, since each run has a custodian of its own, under the one
that was current when @racket[while-attached!] was called. An element that only moves within a frame
keeps its work running. One kept for later, such as a pane behind another tab, starts it again when it is
back. Both procedures are called through the @tech{invoker}.

@racket[signal-observe!] returns what stops it, so an observer needs only be the last thing in
@racket[start].}

@examples[#:eval ev
(define clock (signal 0))
(define (ticking-label)
  (while-attached! (text (signal-map number->string clock))
                   (lambda ()
                     (printf "started\n")
                     (thread (lambda () (let loop () (sleep 60) (signal-post! clock 1) (loop))))
                     (lambda () (printf "stopped\n")))))
(define label (ticking-label))
(define window-content (column label))
(define h (make-headless window-content #:theme light-theme))
(remove-child! window-content label)
(void (headless-frame! h))]

@subsection[#:tag "rebuilding"]{Rebuilding without redoing}
@declare-exporting[rally/element]

A view that runs again mostly asks for what is already there. @deftech{Inputs} are what an element would
be made from, as a value, so Rally can compare them with the last ones and do no work for an element,
or anything under it, whose inputs are the same. An element made from inputs belongs to the @tech{owner} whose code made the inputs, whoever
shows it.

@defproc[(same-inputs? [a inputs?] [b inputs?]) boolean?]{Whether both have the same type and equal keys,
arguments and children, and were made by the code of one @tech{owner} or of none. Signals and procedures are equal only to themselves, so give an @tech{action}
where a fresh @racket[lambda] would differ each time. An argument for a property marked
@racket[#:incomparable] is never the same.}
@defproc[(inputs->element [i inputs?] [within (or/c #f element?) #f]) element?]{A new element. It may take over children of
@racket[within], the element whose update it is part of.}
@defproc[(update-element! [el element?] [i inputs?] [within element? el]) element?]{Gives @racket[el] new inputs and returns it.
Only the arguments that differ are set; one no longer given goes back to its style or default. A child
with a key continues the child that had it, and the others continue in order. When the type, the key or the
owner differs, or a constructor made @racket[el], the result is a new element for the caller to put in its place.}
@deftogether[(@defproc[(inputs? [v any/c]) boolean?]
              @defproc[(inputs-type [i inputs?]) element-type?]
              @defproc[(inputs-key [i inputs?]) any/c]
              @defproc[(inputs-arguments [i inputs?]) hash?]
              @defproc[(inputs-children [i inputs?]) list?]
              @defproc[(element-inputs [el element?]) (or/c #f inputs?)])]{@racket[element-inputs] is what
@racket[el] was last given, or @racket[#f] when a constructor made it.}
@defproc[(inputs-with-key [i inputs?] [key any/c]) inputs?]{The same inputs under another key, for code that is given inputs and shows them in a place that
needs one: a list that names each of its items, or a text that shows each as an @racket[inline-view].}

@examples[#:eval ev
(define (person name age)
  (inputs stack-type (inputs text-type name) (inputs text-type (number->string age))))
(define ada (inputs->element (person "Ada" 36)))
(define age (cadr (element-children ada)))
(eq? ada (update-element! ada (person "Ada" 37)))
(property age 'text)
(eq? age (cadr (element-children ada)))]

@subsubsection[#:style 'unnumbered]{Rebuilding without redoing, from @racketmodname[rally] and @racketmodname[rally/element]}
@declare-exporting[rally/element rally]
@stable[inputs]

@defproc[(inputs [type element-type?] [arg any/c] ...) inputs?]{Takes the keywords, the content and the
children that @racket[type]'s constructor takes, and checks them the same way, but makes nothing. A
child is inputs or an element. Two children with one @racket[#:key] are an error.}

@subsection{What an element means}
@declare-exporting[rally/test rally/element]

@deftech{Semantics} say what an element is, apart from how it looks. Assistive technology, Copy, Find
and tests all read the same value.

@defproc[(semantics [#:role role role/c] [#:name name (or/c #f string?) #f]
                    [#:value value (or/c #f string? real?) #f] [#:states states (listof state/c) '()]
                    [#:actions actions semantic-actions/c (hasheq)] [#:presents presents any/c #f]
                    [#:text text semantic-text/c #f] [#:relations relations hash? (hasheq)]
                    [#:live live live/c #f] [#:text-runs text-runs (or/c #f (-> text-content?)) #f]
                    [#:text-bounds text-bounds (or/c #f (-> exact-nonnegative-integer? exact-nonnegative-integer? (listof rect?))) #f]
                    [#:extras extras (listof (cons/c symbol? any/c)) '()]) semantics?]{
@itemlist[
@item{@racket[states] are symbols such as @racket['selected], @racket['checked], @racket['expanded] and
      @racket['collapsed]. @racket['has-popup] says that activating the element opens a menu: a submenu's row, a
      menu button, a menu bar's title. With it, @racket['expanded] says the menu is open now and
      @racket['collapsed] that it is not.}
@item{@racket[role] is one of a list: @racket[role/c]. Without a @racket[name], Rally uses the
      element's @racket[#:name], what labels it, or its text.}
@item{@racket[actions] is a hash from an @racket[action-name/c], such as @racket['press], to a procedure of one argument, or a
      list of @tech{actions}, which may have ids of the program's own. No screen reader is told of those; a script at a
      @tech{door} can run them.}
@item{@racket[presents] is the value the element stands for. Rally carries it and never looks at it.}
@item{@racket[text] may be a thunk; it runs only when something asks for the text.}
@item{@racket[relations] maps @racket['labelled-by], @racket['described-by], @racket['controls],
@racket['details], @racket['flows-to], @racket['member-of] or @racket['error-message] to a list of elements or their @racket[#:key]s.}
@item{@racket[live] has a change of the name or value announced.}
@item{@racket[text-runs] gives text a person can move through, with its selection.}
@item{@racket[text-bounds] gives the rectangles, in the element's coordinates, where a range of that text is drawn, as far
as it is in view. For two equal positions it gives the caret's place, of no width.}]}
@deftogether[(@defproc[(semantics? [v any/c]) boolean?]
              @defproc[(semantics-role [s semantics?]) symbol?]
              @defproc[(semantics-name [s semantics?]) (or/c #f string?)]
              @defproc[(semantics-value [s semantics?]) (or/c #f string? real?)]
              @defproc[(semantics-states [s semantics?]) (listof symbol?)]
              @defproc[(semantics-actions [s semantics?]) hash?]
              @defproc[(semantics-presents [s semantics?]) any/c]
              @defproc[(semantics-text [s semantics?]) (or/c #f string?)]
              @defproc[(semantics-text-source [s semantics?]) semantic-text/c]
              @defproc[(semantics-relations [s semantics?]) hash?]
              @defproc[(semantics-live [s semantics?]) live/c]
              @defproc[(semantics-text-runs [s semantics?]) (or/c #f (-> any))]
              @defproc[(semantics-text-bounds [s semantics?]) (or/c #f procedure?)]
              @defproc[(semantics-extras [s semantics?]) (listof pair?)])]{@racket[semantics-text] runs
a thunk; @racket[semantics-text-source] gives the thunk.}
@defstruct*[text-run ([start exact-nonnegative-integer?] [text string?] [bounds (or/c #f rect?)]) #:transparent]{
A line of text, or a part of one: where it starts in the whole text, and its rectangle.}
@defstruct*[text-content ([runs (listof text-run?)] [anchor exact-nonnegative-integer?]
                          [caret exact-nonnegative-integer?] [length exact-nonnegative-integer?]) #:transparent]{Text and its selection.
@racket[length] is the whole text's, of which the runs may be only the part in view.
The runs are of the text alone. What an element shows in it besides, such as a hint or a picture, is a node under the
element's own with a @racket[text-range].}
@deftogether[(@defthing[semantic-actions/c flat-contract?]
              @defthing[semantic-text/c flat-contract?] @defthing[live/c flat-contract?])]{
@racket[live/c] is @racket[#f], @racket['polite] or @racket['assertive].}
@deftogether[(@defthing[role/c flat-contract?] @defthing[state/c flat-contract?] @defthing[action-name/c flat-contract?])]{The words that the tree may use. Each is
in one list, and what a window tells macOS, AccessKit and a door is made from it, so a word outside it is an error where it is written.

Roles: @racket['window], @racket['group], @racket['generic-container], @racket['form], @racket['dialog], @racket['tooltip],
@racket['scroll-area], @racket['toolbar], @racket['separator], @racket['splitter], @racket['label], @racket['link],
@racket['image], @racket['progress], @racket['slider], @racket['button], @racket['toggle-button], @racket['checkbox],
@racket['switch], @racket['radio-group], @racket['radio-button], @racket['combo-box], @racket['editable-combo-box],
@racket['text-input], @racket['spin-button], @racket['list], @racket['list-item], @racket['list-box],
@racket['list-box-option], @racket['tree], @racket['tree-item], @racket['tab-list], @racket['tab], @racket['tab-panel],
@racket['menu-bar], @racket['menu], @racket['menu-item], @racket['menu-item-checkbox], @racket['grid], @racket['row],
@racket['cell], @racket['column-header], @racket['row-header].

States: @racket['focused], @racket['pressed], @racket['disabled], @racket['busy], @racket['invalid], @racket['checked],
@racket['checkbox-role], @racket['selected], @racket['multiselectable], @racket['expanded], @racket['collapsed],
@racket['has-popup], @racket['read-only], @racket['multiline], @racket['protected], @racket['horizontal],
@racket['vertical], @racket['sorted-ascending], @racket['sorted-descending].

Actions: @racket['press], @racket['toggle], @racket['focus], @racket['select], @racket['expand], @racket['collapse],
@racket['show-menu], @racket['close], @racket['submit], @racket['increment], @racket['decrement], @racket['set-value],
@racket['set-selection], @racket['replace-selection].}
@defproc[(normalize-actions [actions semantic-actions/c]) hash?]{As a hash from name to procedure.}
@defproc[(read-text [text semantic-text/c]) (or/c #f string?)]{The text, running a thunk.}

@subsection{Reading the tree}
@declare-exporting[rally/test rally/element]

@defproc[(element-semantics [el element?]) semantics?]{The element's semantics, with its own
@racket[#:name], @racket[#:role], @racket[#:presents], @racket[#:live] and labels.}
@deftogether[(@defproc[(accessibility-tree [el element?]) list?]
              @defproc[(accessibility-tree* [el element?]) list?])]{The tree as lists, for tests: role,
name, value, states and children; and with actions and extras.}
@bold{A window as one text.} For a search over a window, a command that copies all of a dialog, a test, or a model that reads the
screen (rally #446).
@defproc[(root->text [r root?] [#:rows rows (or/c 'shown 'all) 'shown] [#:limit limit exact-nonnegative-integer? 1000000])
         root-text?]{What the window @racket[r] says, as the last frame laid it out: what a screen reader would read, in its order, a line for
each thing. A field is its name and its text, @litchar{Name: Ada}; a check box has @litchar{[x]} or @litchar{[ ]} before it; the cells of a
row have tabs between them. Of a password field only the name is there. An open menu or dialog comes last, and is alone when it is modal. A
menu bar that the system draws is not in it.

Of a list, a tree or a grid the rows in view are read, or with @racket['all] every row, which reads them all from the source: @racket[limit] is the most
characters, and @racket[root-text-cut?] says that it ended there.

@examples[#:eval ev
(define form-window
  (make-headless (column (text "Your order" #:style-class 'title)
                         (text-field "Ada" #:name "Name")
                         (checkbox "Gift" #:checked? #t)
                         (list-view #:name "Books" #:height 60 #:source (list-source '("SICP" "HtDP"))))
                 #:width 300 #:height 240 #:theme light-theme))
(define said-there (root->text (headless-root form-window)))
(display (root-text-string said-there))
(map text-place-role (root-text-at said-there 17))]}
@defstruct*[root-text ([string string?] [places (listof text-place?)] [cut? boolean?])]{The text, and where each thing is in it, in reading
order, a thing before what is in it.}
@defstruct*[text-place ([node (or/c #f exact-positive-integer?)] [key any/c] [role symbol?] [control (or/c #f symbol?)] [name (or/c #f string?)]
                        [states (listof symbol?)] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])]{A thing in the window, and
the characters that are its: from @racket[from] up to but not @racket[to]. @racket[node] is its @racket[accessibility-node-id], by which
@racket[accessibility-element] finds it, or @racket[#f] for a row that is out of view, which @racket[key] names.}
@deftogether[(@defproc[(root-text-at [t root-text?] [position exact-nonnegative-integer?]) (listof text-place?)]
              @defproc[(root-text-range [t root-text?] [node exact-positive-integer?]) (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))])]{The
things that a character is in, the outermost first, and the characters of a thing.}

@defproc[(vnode [key any/c] [role role/c] [name (or/c #f string?)]
                [#:value value (or/c #f string? real?) #f] [#:states states (listof state/c) '()]
                [#:bounds bounds rect? (rect 0 0 0 0)] [#:actions actions semantic-actions/c (hasheq)]
                [#:presents presents any/c #f] [#:text text semantic-text/c #f]
                [#:level level (or/c #f exact-nonnegative-integer?) #f]
                [#:position position (or/c #f exact-nonnegative-integer?) #f]
                [#:set-size set-size (or/c #f exact-nonnegative-integer?) #f]
                [#:shortcut shortcut (or/c #f string?) #f]
                [#:row-index row-index (or/c #f exact-nonnegative-integer?) #f]
                [#:column-index column-index (or/c #f exact-nonnegative-integer?) #f]
                [#:row-span row-span (or/c #f exact-positive-integer?) #f]
                [#:column-span column-span (or/c #f exact-positive-integer?) #f]
                [#:description description (or/c #f string?) #f]
                [#:text-range text-range (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)) #f]
                [#:live live live/c #f]
                [#:children children (listof vnode?) '()]
                [#:element element (or/c #f element?) #f]) vnode?]{A row that is not an element, for a
@racket[#:rows] hook. When a row's meaning changes for a reason that is not the element's own, call @racket[invalidate!] on the element with
@racket['accessibility]: what is told is read again only where something was invalidated. The same is true of a @racket[#:semantics].
@racket[text-range] is for something shown in a text that is not in it: the range it stands for.
@racket[live] is as an element's @racket[#:live]: its changes are spoken.
@racket[row-span] and @racket[column-span] say how many rows and columns a merged cell of a grid covers. They are in
the tree and are sent to AccessKit on Windows and Linux, whose adapters do not pass them on
to a screen reader yet. So a node that covers more than one cell also has a description, the word @racket['merged-cell].
@racket[element] is a child of the view that shows this row (a list's @racket[#:row]): the row is still one node,
named by the view, and what in the element is more than plain text (a button, a field) is told under it, not beside
the rows.}
@defproc[(set-element-text-range! [el element?] [range (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))])
         any]{The same for an element shown in a text, said by the element that lays it out there. The node has it as its
extra property @racket[text-range].}
@defproc[(element-text-range [el element?]) (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]{Where an
@racket[inline-view] stands in the text that shows it, for the element itself and for all that is in it, such as a button that changes the text
there: the range it is shown in place of, or a place twice for one that is beside the text. @racket[#f] for an element that is in no text, or is out of
view. The view says it when it is laid out, so after an edit it is right from the next layout on.}
@defproc[(vnode? [v any/c]) boolean?]{}
@defstruct*[accessibility-node ([id exact-positive-integer?] [role symbol?] [name (or/c #f string?)]
                                [value any/c] [states (listof symbol?)] [bounds rect?] [actions any/c]
                                [extras (listof pair?)] [children list?] [relations hash?] [live live/c]
                                [presents any/c] [text semantic-text/c] [content any/c] [text-bounds any/c]
                                [control (or/c #f symbol?)])]{
An element or a row as a host's adapter reads it. @racket[control] is what the program made: the control's name, such as @racket['tabs] or
@racket['checkbox], or the element type's where it is no control; @racket[#f] for a row.}
@deftogether[(@defproc[(accessibility-root [el element?]) accessibility-node?]
              @defproc[(accessibility-nodes [el element?]) (listof accessibility-node?)]
              @defproc[(accessibility-node-ids [el element?]) (listof exact-positive-integer?)]
              @defproc[(accessibility-element [el element?] [id exact-positive-integer?]) (or/c #f element?)]
              @defproc[(accessibility-focus-id [el (or/c #f element?)]) (or/c #f exact-positive-integer?)]
              @defproc[(accessibility-node-action-names [n accessibility-node?]) (listof symbol?)]
              @defproc[(accessibility-node-read-text [n accessibility-node?]) string?]
              @defproc[(accessibility-node-read-content [n accessibility-node?]) (or/c #f text-content?)])]{
@racket[accessibility-node-read-text] is a node's text and its children's, as Copy takes it.}

@examples[#:eval ev
(define people (list-view #:source (list-source '(ada grace) #:label symbol->string
                                                #:presents (lambda (p) (list 'person p)))
                          #:name "People"))
(void (make-headless people))
(define row1 (car (accessibility-node-children (accessibility-root people))))
(accessibility-node-name row1)
(accessibility-node-presents row1)]

@subsection[#:tag "styles"]{Element styles}
@declare-exporting[rally/element]

How an element type looks is an ordered list of rules. A rule matches on the element's states, a part
and a style class, and the last match wins.

@defform[(element-style maybe-for clause ...)
         #:grammar ([maybe-for (code:line) (code:line #:for name)]
                    [clause [match ... property value ...]]
                    [match (code:line #:states (state ...)) (code:line #:part part) (code:line #:class class)])]{
A list of rules. States, parts and properties are checked when the module is compiled. Every style may name the states
@racket[hover], @racket[pressed], @racket[focused], @racket[focus-visible], @racket[disabled], @racket[drop-target] and
@racket[menu] (its context menu is open), the part @racket[focus-ring], the properties of a @tech{look} and
@racket[transition] (@secref["motion"]). For the whole element it may name @racket[opacity], @racket[shadow],
@racket[shadow-radius] and @racket[backdrop] too, and for a part @racket[draw] (@secref["part-drawers"]). With @racket[#:for] it may also name the parts, states and properties that the element
type or the control @racket[name] declares (@secref["style-names"]).

A quoted @racket[value] is a name of the theme's: a colour role, a metric, a type role or an effect. The theme checks it when
it is given the rules, by @racket[make-theme], @racket[theme-refine] or @racket[theme-set-control].}
@defform[(define-element-style id maybe-for clause ...)]{Defines @racket[id] as
@racket[(element-style maybe-for clause ...)].}
@defform[(define-style-names name maybe-from declared ...)
         #:grammar ([maybe-from (code:line) (code:line #:from other)]
                    [declared (code:line #:parts (part ...)) (code:line #:states (state ...))
                              (code:line #:properties (property ...))])]{
Declares what a style for @racket[name] may name besides what every style may, and all that one for @racket[other] may. It is for
a control that gives its primitive an element style of its own, with @racket[#:style '@#,racketvarfont{name}]; an element type
declares its names in @racket[define-element]. It defines @racketidfont{name-style-names}, which a module provides beside
the control, for @racket[#:for] to find.}
@defproc[(style-rule [#:states states (listof symbol?) '()] [#:part part (or/c #f symbol?) #f]
                [#:class class (or/c #f symbol?) #f] [property-and-value any/c] ...) style-rule?]{One rule,
for a style known only when the program runs. Its states, part and properties are not checked.}
@deftogether[(@defproc[(style-rule? [v any/c]) boolean?]
              @defproc[(style-rule-states [rule style-rule?]) (listof symbol?)]
              @defproc[(style-rule-part [rule style-rule?]) (or/c #f symbol?)]
              @defproc[(style-rule-class [rule style-rule?]) (or/c #f symbol?)]
              @defproc[(style-rule-values [rule style-rule?]) hash?])]{What a rule was made from, its values by property.}
@defproc[(resolve-look [t theme?] [type-name symbol?] [part (or/c #f symbol?)] [states (listof symbol?)]
                       [style-class (or/c #f symbol?)]) (values hash? hash?)]{What the application's
rules set, and what the theme's do.}
@defproc[(apply-style! [el element?] [t theme?]) any]{}
@defproc[(clear-style-cache!) any]{}

@examples[#:eval ev
(define-element-style danger-style
  [#:class danger background 'error foreground 'on-accent]
  [#:class danger #:states (hover) background 'accent-hover])
(define my-theme (theme-refine light-theme 'button danger-style))
(define-values (own theirs) (resolve-look my-theme 'button #f '(hover) 'danger))
(hash-ref own 'background)
(eval:error (element-style [backgruond 'error]))
(eval:error (element-style #:for slider [#:part knob background 'error]))
(eval:error (theme-refine light-theme 'button (element-style [background 'eror])))]

@subsection[#:tag "part-drawers"]{Drawing a part from a theme}
@declare-exporting[rally]

Where a colour and a radius are not enough, a style gives a part a procedure that draws it, as @racket[draw]:
@racket[(lambda (g x y w h look) ...)]. It is called in place of the control's own drawing of that part, with the surface, the
rectangle of the part and its @tech{look}. The control keeps its size, its text and icons, where a press lands, its keys and what
a screen reader is told. Every part that is a shape can be drawn so. The others, which are text or an icon
(@racket[placeholder], @racket[detail], @racket[expander]), have no use for it. @racket[#f] is the control's own drawing.

A drawer is told nothing else, so what depends on the control's state is said by the rules, one for each state.
The rectangle of @racket[focus-ring] is that of what has the focus, and there is room outside it for what the metrics
@racket['focus-width] and @racket['focus-gap] come to. The drawer finds them in its look, under the same names.

@examples[#:eval ev
(define (draw-diamond! g x y w h look)
  (define-values (cx cy) (values (/ w 2) (/ h 2)))
  (fill-path! g (look-ref look 'foreground)
              (path `((move ,cx 0) (line ,w ,cy) (line ,cx ,h) (line 0 ,cy) (close))) x y))
(define diamonds
  (theme-refine light-theme 'slider (element-style #:for slider [#:part thumb draw draw-diamond!])))
(define h (make-headless (slider #:name "Zoom" #:value 40) #:width 160 #:height 24 #:theme diamonds))
(window-picture h)]

To draw a whole control, give its style no @racket[background] and no @racket[border], and a @racket[backdrop]:
@racket[(lambda (el g w h) ...)], called with the element before it draws the rest. An element that was made with a
@racket[#:backdrop] of its own, as a toolbar is, keeps that one.

Two themes are the same to @racket[same-theme?] when their drawers are the same procedures, so define a drawer once, and not
inside the procedure that makes the theme.

@subsection[#:tag "style-names"]{What a style may name in Rally's controls}
@declare-exporting[rally]

Give the control's name to @racket[element-style] as @racket[#:for], as in @racket[(element-style #:for slider [#:part thumb
foreground 'success])]. These are the names that it finds, one for each element style that has parts or states of its own. A
module that writes a style requires them with the control. Those of a text view are in @racketmodname[rally/editor].

@defidform[button-style-names]{The state @racket[checked], of a button that is a toggle.}
@defidform[icon-button-style-names]{As a button's.}
@deftogether[(@defidform[checkbox-style-names] @defidform[switch-style-names] @defidform[radio-button-style-names])]{The part
@racket[box] and the part @racket[mark], the check, the knob or the dot in it, and a button's state @racket[checked]. The mark
has the look of the box but for its own rules.}
@defidform[slider-style-names]{The parts @racket[track], @racket[fill], which is the track up to the thumb, and @racket[thumb].}
@defidform[progress-style-names]{The parts @racket[track] and @racket[fill].}
@defidform[text-field-style-names]{The parts @racket[selection] and @racket[placeholder], and the state @racket[invalid].}
@defidform[stepper-style-names]{Four parts for one half of a stepper: @racket[half], @racket[over] with the pointer on it,
@racket[held] and @racket[disabled].}
@deftogether[(@defidform[list-view-style-names] @defidform[menu-style-names] @defidform[popup-list-style-names]
              @defidform[tab-list-style-names])]{A list, a menu, the list that a choice or a combo box opens, and a strip of tabs. The
parts of a row are @racket[hover], @racket[selected], @racket[selected-hover], @racket[selected-view], which is a selected row that
@racket[#:row] made an element for, @racket[disabled], @racket[detail], which is its
second text or its shortcut, @racket[indicator], the mark on the selected one, and @racket[expander], a branch's arrow. The part
@racket[scroll-bar] is the thumb.}
@defidform[scroll-area-style-names]{The part @racket[scroll-bar], which is the thumb.}
@defidform[menu-strip-style-names]{A menu bar drawn in the window. Its parts are @racket[open], the title whose menu is open, and
@racket[hover].}
@defidform[dialog-layer-style-names]{The parts @racket[scrim], what dims the window behind a dialog, and @racket[box].}
@defidform[toolbar-style-names]{The part @racket[band], what lies behind the controls.}

@subsubsection[#:style 'unnumbered]{In a grid, from @racketmodname[rally/grid]}
@declare-exporting[rally/grid]

@defidform[grid-view-style-names]{The parts @racket[gridline], @racket[heading], @racket[heading-selected], @racket[header],
@racket[row-header], @racket[section], @racket[selected], @racket[active], @racket[editor], @racket[editor-selection] and
@racket[scroll-bar], which is the thumb.}

@subsubsection[#:style 'unnumbered]{In a dock, from @racketmodname[rally/dock]}
@declare-exporting[rally/dock]

@defidform[dock-tab-style-names]{The parts @racket[hover], @racket[selected], @racket[close-hover] and @racket[indicator].}

@subsection{Moving an element's own parts}
@declare-exporting[rally/element]

For authors of elements. A painter that reads its look with @racket[element-look] has done all that a style's transitions ask. These
are for what no style's property says, such as where a knob is. Call them in a @racket[#:paint] or @racket[#:layout] hook. They
answer for the time of the frame, and while something is still on its way they have the element drawn again in the next.
@defproc[(motion-value [el element?] [name symbol?] [v any/c] [#:part part (or/c #f symbol?) #f] [#:draws draws element? el]
                       [#:affects affects (listof (or/c 'measure 'arrange 'paint)) '(paint)]) any/c]{@racket[v], on the way from what it was in
the last frame. The transition is the one in @racket[el]'s style, or in its @racket[part]'s, that covers @racket[name]; without one it is
@racket[v] at once. @racket[draws] is the element to draw again, when @racket[el] is not the one that draws, and
@racket[affects] what to do with it: a layout that uses the value gives @racket['(measure)].}
@defproc[(motion-phase [el element?] [name symbol?] [#:part part (or/c #f symbol?) #f] [#:draws draws element? el]) (or/c #f real?)]{For
what goes round for as long as it shows: from 0 to 1 in the transition's time, and again. It is @racket[#f] when
nothing may move, and the painter draws a picture that stands still.}
@defproc[(moving-look [el element?] [part (or/c #f symbol?)] [look (and/c hash? immutable?)] [#:draws draws element? el])
         (and/c hash? immutable?)]{A @tech{look} on its way there, by its @racket['transition]. @racket[element-look] calls it.}

@examples[#:eval ev #:label "A lamp whose light grows:"
(define-element lamp
  #:properties (append look-properties (properties [lit? #f paint]))
  #:intrinsic (lambda (el) (size 60 20))
  #:paint (lambda (el g w h)
            (define lit (motion-value el 'light (if (property el 'lit?) 1 0)))
            (fill-rect! g (look-ref (element-look el) 'background) 0 0 (* w lit) h)))
(define-element-style lamp-style
  [background 'accent transition (transition 100 #:easing 'linear)])
(define now 0)
(define a-lamp (lamp))
(define lamp-window
  (make-headless (row a-lamp) #:width 60 #:height 20 #:theme (theme-refine light-theme 'lamp lamp-style)
                 #:clock (lambda () now)))
(set-property! a-lamp 'lit? #t)
(void (headless-frame! lamp-window))
(set! now 50)
(void (headless-frame! lamp-window))
(window-picture lamp-window)]

@subsection{Laying out an element's children}
@declare-exporting[rally/element]

An element type that has children must place them, in its @racket[#:layout] hook. Without one they get no room: nothing of them is drawn, and there is
no error, though a test still finds them. For an element that only holds others, use a @racket[column] or a @racket[stack]. The hook is given the element and the
constraints its parent sets, gives each child constraints of its own, places it, and returns its own size. An element's size
goes up and constraints come down, in one pass.

@defproc[(layout-child! [child element?] [c constraints?]) size?]{Lays out @racket[child] and what is in it, and returns the size it
takes, which is within @racket[c]. It costs nothing when nothing in the child has changed and @racket[c] is what it was. Lay
out every child in each run of the hook, also one that gets no room.}
@defproc[(place-child! [child element?] [x real?] [y real?]) any]{Puts @racket[child], once it is laid out, in the
element's own coordinates. Its edges are moved to whole device pixels.}
@defproc[(in-flow-children [el element?]) (listof element?)]{The children that take room: not a popup.}
@defproc[(intrinsic-size [el element?]) size?]{The size @racket[el] would have with all the room it wants. It is what a type's
@racket[#:intrinsic] hook gives, within the element's own @racket[#:width], @racket[#:height] and least sizes, and is kept
until something in @racket[el] changes.}
@defproc[(min-content-width [el element?]) (or/c #f (>=/c 0))]{How narrow @racket[el] can be without cutting anything,
when that is less than its natural width: a text that wraps, or a panel that holds one. @racket[#f] when @racket[el]
is as narrow as it gets, or was given a @racket[#:width]. A row whose children do not fit, and a grid's
@racket[auto] columns, take width back from the children that have one, in proportion to what each can give up; a
scroll area that scrolls both ways lays its content out at its own width, or at this minimum when that is more. An
element answers how tall it is for a width where it always has, in @racket[layout-child!] under that width.}
@defproc[(relayout! [el element?]) boolean?]{For a host: lays out a @tech{relayout boundary} where it stands, under the
constraints it had. The result is whether it kept its size; if not, its parent must be laid out.}

@examples[#:eval ev #:label "Children along a diagonal:"
(define-element staircase
  #:properties (properties [step 10 measure #:contract (>=/c 0)])
  #:intrinsic (lambda (el)
                (for/fold ([s (size 0 0)]) ([k (in-flow-children el)] [i (in-naturals)])
                  (define at (* i (property el 'step)))
                  (define natural (intrinsic-size k))
                  (size (max (size-w s) (+ at (size-w natural))) (+ (size-h s) (size-h natural)))))
  #:layout (lambda (el c)
             (for/fold ([y 0] #:result (size (constraints-max-w c) y)) ([k (in-flow-children el)] [i (in-naturals)])
               (define x (* i (property el 'step)))
               (define s (layout-child! k (loose (max 0 (- (constraints-max-w c) x)) +inf.0)))
               (place-child! k x y)
               (+ y (size-h s)))))
(define stairs (staircase #:step 16 (text "one" #:height 20) (text "two" #:height 20) (text "three" #:height 20)))
(define h (make-headless stairs #:width 200 #:height 100 #:theme light-theme))
(for/list ([k (element-children stairs)]) (list (rect-x (element-bounds k)) (rect-y (element-bounds k))))]

@subsection[#:tag "boundaries"]{How far a change spreads}
@declare-exporting[rally/element]

Two kinds of element stop a change from spreading, so that a keystroke in one pane neither lays out nor
damages anything outside it. An application does not set them; they follow from the layout.

A @deftech{relayout boundary} is an element whose size cannot follow its content: one laid out under
tight constraints (a pane of a @racket[split-pane] or a @racket[dock], a grid cell, a child that
stretches across a column and has a @racket[#:grow], the window's content), one given both
@racket[#:width] and @racket[#:height], or one whose type declares it. When a size changes below a
boundary, the next frame lays out from the boundary down, and nothing above it. Two cases go on past it:
a parent that asked for the boundary's natural size (a grid's @racket[auto] track) is laid out again,
and so is the parent of a declared boundary whose own size did change.

A @deftech{repaint boundary} is an element that clips its children to its bounds: a
@racket[scroll-area], a pane of a @racket[split-pane] or a @racket[dock], and any element given
@racket[#:clip-children?]. A paint change inside it damages only what its bounds show, so what is
scrolled out of view damages nothing. An overlay (a popup, a menu, a tooltip) is a tree of its own and
damages only itself.

@subsection{Item sources}
@declare-exporting[rally/element]

An @deftech{item source} says what the items are, how they nest and what a row says of each; the view
keeps which are open. The data itself is any @tech{items}: a list, a vector, a treelist, a
@racket[mutable-items] that the rows follow as it changes, or a struct of the application's.

@defproc[(rows-arriving? [rows rows?]) boolean?]{Whether more may come to the data under @racket[rows], as
@racket[items-arriving] says; in a tree, to any open branch.}
@defproc[(rows-changes! [rows rows?]) (or/c 'reset (listof items-change?))]{For the author of a view over
an item source: what happened to the data since @racket[rows] were made by @racket[source-rows], or
since this was last asked. @racket['()] when nothing did. Otherwise the changes, oldest first, after
which @racket[rows] are as the data is now. They are about rows: a folder that moves in a tree takes
the rows open under it along, and one that gets its first file is updated. @racket['reset] when the
rows are to be made again, since more happened than can be told.}
@defproc[(rows-watch [rows rows?]) (listof signal?)]{The signals that change when the data under
@racket[rows] does, for a view to observe while it is shown. Empty for data that never
changes. In a tree each open branch may have one, so after @racket[rows-changes!] tells of changes there
may be others: while the list is @racket[eq?] to the one before, there are not. The signals of @racket[items-arriving] are among them.}

@subsubsection{Reading a source}
For an element that shows an item source.
@deftogether[(@defproc[(source-rows [src item-source?] [expanded (and/c hash? immutable?)]) rows?]
              @defproc[(rows-count [rs rows?]) exact-nonnegative-integer?]
              @defproc[(rows-ref [rs rows?] [i exact-nonnegative-integer?]) source-row?]
              @defproc[(rows-index [rs rows?] [key any/c]) (or/c #f exact-nonnegative-integer?)]
              @defproc[(rows-parent-index [rs rows?] [i exact-nonnegative-integer?]) (or/c #f exact-nonnegative-integer?)])]{The rows that show when the items whose
keys are in @racket[expanded] are open; a row by its place; the place of the row with a key; and the place of the row that
row @racket[i] is under.}
@defstruct*[source-row ([item any/c] [key any/c] [depth exact-nonnegative-integer?] [kind (or/c 'leaf 'collapsed 'expanded)])
            #:transparent]{A row: its item and key, how deep it is, and whether it has children and shows them.}
@deftogether[(@defproc[(source-roots [src item-source?]) list?]
              @defproc[(source-children [src item-source?] [item any/c]) list?]
              @defproc[(source-has-children? [src item-source?] [item any/c]) boolean?]
              @defproc[(source-tree? [src item-source?]) boolean?]
              @defproc[(source-has-separators? [src item-source?]) boolean?])]{The items at the top, those under another, and
what kind of source it is.}
@deftogether[(@defproc[(source-key [src item-source?] [item any/c]) any/c]
              @defproc[(source-label [src item-source?] [item any/c]) any/c]
              @defproc[(source-icon [src item-source?] [item any/c]) any/c]
              @defproc[(source-detail [src item-source?] [item any/c]) (or/c #f string?)]
              @defproc[(source-cells [src item-source?] [item any/c]) (listof string?)]
              @defproc[(source-checked [src item-source?] [item any/c]) (or/c #f 'off 'on)]
              @defproc[(source-popup [src item-source?] [item any/c]) (or/c #f 'closed 'open)]
              @defproc[(source-mnemonic [src item-source?] [item any/c]) (or/c #f exact-nonnegative-integer?)]
              @defproc[(source-enabled? [src item-source?] [item any/c]) boolean?]
              @defproc[(source-dimmed? [src item-source?] [item any/c]) boolean?]
              @defproc[(source-separator? [src item-source?] [item any/c]) boolean?]
              @defproc[(source-presents [src item-source?] [item any/c]) any/c]
              @defproc[(source-text [src item-source?] [item any/c]) string?])]{What the source says of an item: what each
keyword of @racket[list-source] gave.}

@examples[#:eval ev
(define folders (tree-source '("src" "docs") (lambda (f) (if (equal? f "src") '("main.rkt" "view.rkt") '()))))
(define rs (source-rows folders (hash "src" #t)))
(for/list ([i (rows-count rs)]) (list (source-row-key (rows-ref rs i)) (source-row-depth (rows-ref rs i))))
(rows-parent-index rs 2)]

@subsubsection[#:style 'unnumbered]{Item sources, from @racketmodname[rally]}
@declare-exporting[rally]
@stable[list-source]

@defproc[(list-source [items (or/c list? items?)]
                      [#:label label (-> any/c any/c) ~a]
                      [#:icon icon (-> any/c any/c) (const #f)]
                      [#:key key (-> any/c any/c) values]
                      [#:enabled? enabled? (-> any/c any/c) (const #t)]
                      [#:detail detail (-> any/c any/c) (const #f)]
                      [#:separator? separator? (or/c #f (-> any/c any/c)) #f]
                      [#:cells cells (-> any/c (listof string?)) (const '())]
                      [#:dimmed? dimmed? (-> any/c any/c) (const #f)]
                      [#:checked? checked? (-> any/c (or/c #f 'off 'on)) (const #f)]
                      [#:popup popup (-> any/c (or/c #f 'closed 'open)) (const #f)]
                      [#:mnemonic mnemonic (-> any/c (or/c #f exact-nonnegative-integer?)) (const #f)]
                      [#:presents presents (-> any/c any/c) (lambda (item) item)]
                      [#:text text (or/c #f (-> any/c string?)) #f])
         item-source?]{A flat source. An @racket[off-because] from @racket[enabled?] says why the row is off (@secref["why-off"]). @racket[checked?] makes an item a check item: a menu draws
its mark when @racket['on], and assistive technology hears a checkable menu item. @racket[popup] says
that an item opens a menu (a submenu's row) and whether it is open, which assistive technology hears as
@racket['has-popup] with @racket['collapsed] or @racket['expanded]. @racket[mnemonic] is the place in the label of the
letter that runs the item, which a menu underlines while it is used from the keyboard.
@racket[cells] are the texts of the columns after the label, and a @racket[dimmed?] item is drawn as a disabled one is but
can still be chosen. @racket[presents] gives the value a row stands for, and @racket[text] its text when that is more
than its label. @racket[items] is read where it is, a row at a time, and never copied (but a list,
once), so a source over a hundred thousand items costs nothing until rows show.

@examples[#:eval ev
(define inbox (mutable-items '("Hello" "Lunch?")))
(define mail (list-view #:source (list-source inbox)))
(define hl (make-headless mail #:width 200 #:height 120 #:theme light-theme))
(items-insert! inbox 0 "Re: Hello")
(void (headless-frame! hl))
(map cadr (list-ref (accessibility-tree mail) 4))]}

@defproc[(tree-source [roots (or/c list? items?)] [children (-> any/c (or/c list? items?))]
                      [#:label label (-> any/c any/c) ~a]
                      [#:icon icon (-> any/c any/c) (const #f)]
                      [#:key key (-> any/c any/c) values]
                      [#:leaf? leaf? (or/c #f (-> any/c any/c)) #f]
                      [#:enabled? enabled? (-> any/c any/c) (const #t)]
                      [#:detail detail (-> any/c any/c) (const #f)]
                      [#:separator? separator? (or/c #f (-> any/c any/c)) #f]
                      [#:cells cells (-> any/c (listof string?)) (const '())]
                      [#:dimmed? dimmed? (-> any/c any/c) (const #f)]
                      [#:checked? checked? (-> any/c (or/c #f 'off 'on)) (const #f)]
                      [#:popup popup (-> any/c (or/c #f 'closed 'open)) (const #f)]
                      [#:mnemonic mnemonic (-> any/c (or/c #f exact-nonnegative-integer?)) (const #f)]
                      [#:presents presents (-> any/c any/c) (lambda (item) item)]
                      [#:text text (or/c #f (-> any/c string?)) #f])
         item-source?]{A hierarchy. @racket[children] is asked only for open items, or, without
@racket[leaf?], to learn whether an item has any. Where the roots, or an open item's children, are
items that change, the tree follows them.}

@defproc[(item-source? [v any/c]) boolean?]{}

@deftogether[(@defproc[(rows? [v any/c]) boolean?])]{See @racket[source-rows].}

@subsection{Making a control}
@declare-exporting[rally/element]

A control of an application's own is a function that returns elements, and needs nothing from here. These are for one that
should take every keyword of the element it is built on, and for painters.

@defform[(define-control id type own option ... build)]{Defines @racket[id] as a control's constructor: what
@racket[(control-procedure 'id type own option ... build)] makes. An option that it does not take is an error while the module that
calls it compiles, as for an element's constructor. @racket[own] is a @racket[properties] form, a list from
@racket[define-properties], or @racket['()], and @racket[type] an element type from @racket[define-element]. When their names cannot be read from the
code, this is a syntax error; use @racket[control-procedure].}
@defproc[(control-procedure [name symbol?] [type element-type?] [own (listof property-spec?)] [build procedure?]
                            [#:wraps? wraps? boolean? #f] [#:without without (listof symbol?) '()]) constructor?]{A
constructor that takes the control's @racket[own] keywords, those of @racket[type], and any positional arguments. The own
ones are written with @racket[properties], as an element's are, and a value given for one is checked by its contract. It calls
@racket[(build options pass argument ...)]. @racket[options] is a hash from each keyword in @racket[own] to
its value, the default where the caller gave none. @racket[pass] is called as @racket[(pass constructor argument ...)], and calls the constructor with the caller's
other keywords as well; a keyword given to @racket[pass] is a default, so the caller's own wins.

With @racket[wraps?], for a control that is a panel around the element, it calls @racket[(build options pass place argument ...)].
@racket[place] is a second procedure like @racket[pass], for the panel. It hands on the caller's keywords that place the control
among its siblings or hold for all that is in it, such as @racket[#:grow] and @racket[#:visible?], and @racket[pass] the others.

@racket[without] names the properties of @racket[type] that the control does not take, because it sets them itself.}

@examples[#:eval ev #:label "A button that asks to be pressed twice:"
(define-control confirm-button button-type
  (properties [on-confirm void #:contract (takes/c (-> any))])
  (lambda (options pass label)
    (define armed? (signal #f))
    (define (press)
      (when (signal-ref armed?) ((hash-ref options '#:on-confirm)))
      (signal-update! armed? not))
    (pass button #:action press #:min-width 120
          (signal-map (lambda (a?) (if a? "Really?" label)) armed?))))
(define b (confirm-button "Delete" #:on-confirm (lambda () (printf "deleted\n")) #:tooltip "Cannot be undone"))
(define h (make-headless (column b) #:theme light-theme))
(void (headless-click! h 20 10))
(button-text b)
(void (headless-click! h 20 10))]

@defthing[look-properties (listof property-spec?)]{The properties that an element style sets and a painter reads:
@racket[background], @racket[border], @racket[foreground], @racket[focus] and @racket[focus-inner], the colours of the focus ring and of
the line inside it, @racket[radius], @racket[border-width],
@racket[font], @racket[control-height] and @racket[padding-x]. Give them, with an element's own, to @racket[#:properties].}
@defproc[(element-look [el element?] [part (or/c #f symbol?) #f] [#:draws draws element? el]) (and/c hash? immutable?)]{The @deftech{look} of an element
now, or of one of its parts, such as a list's @racket['selected] rows: a hash from the names above to values. The names of a
theme's colours, metrics and fonts are already replaced by what they stand for. A theme need have no rule for a type or a
part. The look of an element has every name all the same: a @racket['background] or a @racket['border] of
@racket[#f] is not drawn, as @racket[draw-box!] knows. The look of a part may have no @racket['foreground], so give
@racket[look-ref] the one to use instead. In a painter, what the style has a
@tech{transition} for is on its way (@secref["motion"]), and @racket[draws] is the element that is drawn again for it.}
@defproc[(draw-part! [g gfx?] [el element?] [part symbol?] [x real?] [y real?] [w real?] [h real?]
                     [drawer (-> gfx? real? real? real? real? (and/c hash? immutable?) any) draw-box!]) any]{Draws a part of
@racket[el] in this rectangle: with the drawer that the theme gives the part (@secref["part-drawers"]), or with @racket[drawer].
Either gets the part's @tech{look}. A painter that draws each of its parts so is one that a theme can redraw piece by piece.
The part @racket['focus-ring], which every element has, is drawn with @racket[draw-focus-ring!], in the look of the element with
the part's rules over it.}
@defproc[(look-ref [look (and/c hash? immutable?)] [name symbol?] [default any/c #f]) any/c]{A value of a look.}
@deftogether[(@defproc[(draw-box! [g gfx?] [x real?] [y real?] [w real?] [h real?] [look (and/c hash? immutable?)]) any]
              @defproc[(draw-focus-ring! [g gfx?] [x real?] [y real?] [w real?] [h real?] [look (and/c hash? immutable?)]) any]
              @defproc[(draw-text-in! [g gfx?] [s string?] [x real?] [y real?] [w real?] [h real?]
                                     [look (and/c hash? immutable?)] [#:center? center? any/c #f] [#:end? end? any/c #f]) any])]{Draws a box,
the ring outside one, and a line of text in one, cut with an ellipsis when it is too long. The text is at the left, in the
middle, or with @racket[end?] at the right, where a right-to-left text starts.}
@defproc[(focused? [el element?]) boolean?]{Whether to draw @racket[el]'s focus ring: it has the focus, the
person last used the keyboard and not the pointer, and it is enabled. A press gives the focus without a ring, and the next
key shows it. What marks where typing goes, such as a caret or a field's edge, goes by the state @racket['focused] instead, which
an element with the focus has either way.}
@defproc[(ring-overflow [el element?]) real?]{The @racket[#:overflow] of a @racket[define-element] whose painter draws the ring
round the element's whole box: the theme's metrics @racket['focus-width] and @racket['focus-gap] together while @racket[focused?], and else @racket[0]. A control's size is its box's,
without room for the ring, so that boxes, labels and headings in a column share an edge.}

@examples[#:eval ev
(define-element tag
  #:properties (append look-properties (properties [label "" measure paint accessibility]))
  #:content 'label
  #:intrinsic (lambda (el)
                (define-values (w h) (text-size (property el 'label) (look-ref (element-look el) 'font)))
                (size (+ w 16) (+ h 6)))
  #:paint (lambda (el g w h)
            (define look (element-look el))
            (draw-box! g 0 0 w h look)
            (draw-text-in! g (property el 'label) 8 0 (- w 16) h look #:center? #t))
  #:semantics (lambda (el) (semantics #:role 'label #:name (property el 'label))))
(define-element-style tag-style
  [background 'accent foreground 'on-accent radius 'radius-md])
(define h (make-headless (row #:padding 6 (tag "Draft")) #:width 80 #:height 34
                         #:theme (theme-refine light-theme 'tag tag-style)))
(window-picture h)]

@subsection{The pointer's shape}
@declare-exporting[rally/element]

@defthing[cursor/c flat-contract? #:value (or/c 'default 'text 'pointer 'col-resize 'row-resize 'crosshair 'grab 'grabbing 'not-allowed 'none)]{
The shapes, by their CSS names: the arrow, the I-beam, the hand over a link, the two for dragging an edge sideways or up
and down, a cross, an open and a closed hand, and one for what cannot be done. Each system shows its own picture for
it. An element's @racket[#:cursor] takes one.

@racket['none] shows no pointer, as over a film or a full-screen show. The pointer is back as soon as it leaves the element or
the window, and while a menu or a modal window is open above the element. A program that hides a pointer at rest
changes the element's @racket[#:cursor] once nothing has moved for a while.}

@subsection{Events}
@declare-exporting[rally/test rally/element]

A canvas's actions and an element's @racket[#:on-event] receive events as structs. An event may get more fields in a
later release, so match one by field, with @racket[struct*], and make one with the function of its kind, which takes
keywords. A pattern or a call that goes by position does not compile, and the error names the fields.
@examples[#:eval ev
(require rally/element racket/match)
(define (where e)
  (match e
    [(struct* pointer-event ([type 'click] [x x] [y y])) (list x y)]
    [_ #f]))
(where (make-pointer-event 'click #:x 12 #:y 30))
(eval:error (match (make-pointer-event 'click) [(pointer-event 'click x y) x]))]
@defstruct*[pointer-event ([type symbol?] [x real?] [y real?] [button (or/c #f symbol?)]
                           [clicks exact-nonnegative-integer?] [mods (listof symbol?)]
                           [time real?] [device device/c] [id exact-nonnegative-integer?] [pressure pressure/c])
            #:transparent #:omit-constructor]{What the pointer did: @racket['pointer-down], @racket['pointer-up],
@racket['pointer-move], @racket['pointer-leave], @racket['click] or @racket['context-menu], at a place in the element's own
coordinates. @racket[id] tells apart the fingers, or pens, that are down at once; a mouse's is 0. Fingers and pens are told
on Linux; elsewhere a window may say @racket['mouse], 0 and @racket[#f] for the last three, whatever points. A touch that the
system takes for itself ends with a @racket['pointer-up] outside the window, so it clicks nothing.}
@deftogether[(@defthing[device/c flat-contract? #:value (or/c 'mouse 'touch 'pen)]
              @defthing[pressure/c flat-contract? #:value (or/c #f (real-in 0 1))])]{What pointed, a trackpad being a
@racket['mouse], and how hard it pressed: from 0 to 1, or @racket[#f] from a device that does not measure it.}
@defstruct*[wheel-event ([x real?] [y real?] [dx real?] [dy real?] [mods (listof symbol?)]
                         [time real?] [phase wheel-phase/c])
            #:transparent #:omit-constructor]{A wheel turned, or fingers moved over a trackpad. The amounts are in steps of
@racket[wheel-step] pixels, and may be parts of one: scroll by @racket[(* wheel-step (wheel-event-dy e))].}
@defthing[wheel-phase/c flat-contract? #:value (or/c #f 'began 'changed 'ended 'momentum 'momentum-ended)]{Where in a scroll a
@racket[wheel-event] is: the fingers began, moved on or let go. What they started may run on without them: then
@racket['momentum] events follow @racket['ended], and the last is @racket['momentum-ended]. At @racket['ended] nobody knows
yet whether any will, so what waits for the scroll to be over starts there, and gives way to a @racket['momentum]. An event
that begins or ends something may scroll by 0. The phase is @racket[#f] for a wheel with notches, and today for every wheel
and trackpad on Linux and Windows.}
@defstruct*[gesture-event ([type gesture-type/c] [x real?] [y real?] [phase gesture-phase/c]
                           [scale (and/c real? positive?)] [angle real?] [direction swipe-direction/c]
                           [mods (listof symbol?)] [time real?])
            #:transparent #:omit-constructor]{The system recognised a gesture on a trackpad, over this place in the element. Each
event tells what changed since the one before it: @racket[scale] is what to multiply by in a @racket['pinch], over 1 as the
fingers part, and @racket[angle] is the turn in a @racket['rotate], in degrees, clockwise. A @racket['swipe] is one event, and
@racket[direction] is where the fingers went. What a gesture has no use for is 1, 0 or @racket[#f]. Only macOS sends them today.
@racketblock[
(match e
  [(struct* gesture-event ([type 'pinch] [scale s])) (zoom-by! el s) #t]
  [_ #f])]}
@deftogether[(@defthing[gesture-type/c flat-contract? #:value (or/c 'pinch 'rotate 'swipe)]
              @defthing[gesture-phase/c flat-contract? #:value (or/c #f 'began 'changed 'ended)]
              @defthing[swipe-direction/c flat-contract? #:value (or/c #f 'left 'right 'up 'down)])]{The kinds of gesture; where in
one an event is, with @racket['ended] also for one that was given up, and @racket[#f] for a swipe; and where a swipe went.}
@deftogether[(@defthing[wheel-step (and/c real? positive?)]
              @defthing[wheel-notch (and/c real? positive?)])]{How many pixels a step of the wheel scrolls, and how many steps a
notch of a wheel is. A host turns what its system reports into steps with these: notches times @racket[wheel-notch], a
trackpad's pixels over @racket[wheel-step].
@examples[#:eval ev
(require rally/element)
(* wheel-notch wheel-step)]}
@defstruct*[key-event ([type symbol?] [key key/c] [mods (listof symbol?)]
                       [time real?]) #:transparent #:omit-constructor]{A key went down (@racket['key-down]) or up
(@racket['key-up]).}
@defstruct*[edit-event ([type edit/c] [time real?]) #:transparent #:omit-constructor]{An editing command chosen from a menu (@racket[action]'s
@racket[#:edit]), for the element with the focus and up from it. An element that edits text does it and answers
@racket[#t].}
@defstruct*[focus-event ([type (or/c 'focus 'blur)]) #:transparent #:omit-constructor]{The element got the focus, or lost it. The event goes to
that element and then up through what holds it, so an element around a field hears with its @racket[#:on-event] when the field is left.}
@defstruct*[text-event ([type (or/c 'compose 'commit)] [text string?] [start exact-nonnegative-integer?] [length exact-nonnegative-integer?] [time real?])
            #:transparent #:omit-constructor]{Text from an
input method. @racket['compose] is what is being written now, to show at the caret and not yet to insert, with the part from
@racket[start] of that @racket[length] selected; an empty text ends it. @racket['commit] is text to insert.}
@deftogether[(@defproc[(make-pointer-event [type symbol?] [#:x x real? 0] [#:y y real? 0] [#:button button (or/c #f symbol?) #f]
                                           [#:clicks clicks exact-nonnegative-integer? 1] [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                                           [#:time time real? (current-inexact-milliseconds)]
                                           [#:device device device/c 'mouse] [#:id id exact-nonnegative-integer? 0]
                                           [#:pressure pressure pressure/c #f]) pointer-event?]
              @defproc[(make-wheel-event [#:x x real? 0] [#:y y real? 0] [#:dx dx real? 0] [#:dy dy real? 0]
                                         [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                                         [#:time time real? (current-inexact-milliseconds)]
                                         [#:phase phase wheel-phase/c #f]) wheel-event?]
              @defproc[(make-gesture-event [type gesture-type/c] [#:x x real? 0] [#:y y real? 0] [#:phase phase gesture-phase/c #f]
                                           [#:scale scale (and/c real? positive?) 1] [#:angle angle real? 0]
                                           [#:direction direction swipe-direction/c #f]
                                           [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                                           [#:time time real? (current-inexact-milliseconds)]) gesture-event?]
              @defproc[(make-key-event [type symbol?] [key key/c] [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                                       [#:time time real? (current-inexact-milliseconds)]) key-event?]
              @defproc[(make-focus-event [type (or/c 'focus 'blur)]) focus-event?]
              @defproc[(make-text-event [type (or/c 'compose 'commit)] [text string?] [#:start start exact-nonnegative-integer? 0]
                                        [#:length length exact-nonnegative-integer? 0]
                                        [#:time time real? (current-inexact-milliseconds)]) text-event?]
              @defproc[(make-edit-event [type symbol?] [#:time time real? (current-inexact-milliseconds)]) edit-event?])]{An
event of each kind, for a test, or for @racket[fire!].}
@defproc[(event? [v any/c]) boolean?]{Whether @racket[v] is any of these.}
@defproc[(event-type [e event?]) symbol?]{}
@deftogether[(@defproc[(event-mods [e event?]) (listof symbol?)] @defproc[(event-time [e event?]) real?]
              @defproc[(event-x [e event?]) real?] @defproc[(event-y [e event?]) real?])]{A part of any event. One that an event
does not have is @racket['()], the time now, or 0.}
@defproc[(event-at [e event?] [x real?] [y real?]) event?]{The event with its position moved.}
@defproc[(mod? [e event?] [m symbol?]) boolean?]{Whether modifier @racket[m] was held.}
@deftogether[(@defthing[shortcut-mod symbol?] @defproc[(shortcut? [e event?]) boolean?])]{This system's modifier for
shortcuts, @racket['meta] on macOS and @racket['control] elsewhere, and whether it was held.}
An element copies with @racket[set-clipboard-text!] or @racket[set-clipboard!] and pastes with
@racket[request-clipboard-text] or @racket[request-clipboard], of @racketmodname[rally]: see @secref["clipboard"].

@subsection{Roots}
@declare-exporting[rally/test rally/element]

A @deftech{root} owns one element tree in one surface: it runs frames, paints damage and routes
input. A host makes one per window.
@defproc[(make-root [el element?] [#:width width real? 400] [#:height height real? 300]
                    [#:scale scale real? 1] [#:theme theme (or/c #f theme/c) #f]
                    [#:request-frame request-frame (-> any) void]
                    [#:clock clock (or/c #f (-> real?)) current-inexact-milliseconds])
         root?]{@racket[el] may not be in a container or another root. @racket[request-frame] is called when something waits for
@racket[root-frame!]. @racket[clock] gives the time in milliseconds, by which transitions run; with
@racket[#f] every change shows at once.}

@defproc[(root-close! [r root?]) void?]{For a host whose window has closed: the tree and its popups leave the
root, so their elements follow no signal and the work tied to them ends (@racket[while-attached!]). The
tree can then go into another root.}
@defproc[(element-after-layout! [el element?] [proc (-> any)]) void?]{Calls @racket[proc] once, when the layout
of this frame is done. An element whose @racket[#:layout] finds that the focus must move, or that
application code must hear of something, does it there: a change made to an element while it is being laid
out is lost. When @racket[el] is in no root, nothing is called.}
@defproc[(element-keep-keys! [el element?] [keys (listof key-spec/c)]) void?]{Keeps @racket[keys] from everything inside @racket[el]: while the
focus is in there, such a key goes to @racket[el] first, with its @racket[#:keys], and on to what it is in, as if @racket[el] had the focus. It is for an
element that holds something not to be trusted with them. Of several that keep a key, the outermost gets it. A second call replaces the first.}
@defproc[(root-scale [r root?]) (and/c real? positive?)]{How many device pixels a logical pixel is.}
@defproc[(root-frame! [r root?]) (listof rect?)]{Restyles, lays out and finds what changed;
returns the damaged rectangles.}
@defproc[(root-set-theme! [r root?] [theme (or/c #f theme/c)]) void?]{Shows the tree in @racket[theme] from the next frame.}

@defproc[(root-add-key-hook! [r root?] [hook (-> symbol? key/c (listof symbol?) any/c)])
         void?]{@racket[hook] sees every key before the focused element, newest hook first, and
takes it by answering true: a drawn menu bar's shortcuts and Alt.}
@defproc[(root-remove-key-hook! [r root?] [hook procedure?]) void?]{}
@defproc[(element-wake! [el element?] [ms (>=/c 0)] [proc (or/c #f (-> real? any))]
                        [#:from from real? (current-inexact-milliseconds)]) void?]{Calls @racket[proc] once, @racket[ms]
milliseconds after @racket[from], with the time it is then, unless @racket[el] has left the tree. It is for what goes on
while a button is held. An element has one call to come: a later one takes its place, and @racket[#f] takes it back. A
@racket[proc] that wants another call asks again, from the time it was given.}

@defproc[(element-frame-time [el element?]) (or/c #f real?)]{The time of the frame that is being laid out or painted, in
milliseconds: one for all that is in it. It is @racket[#f] outside a frame, and in a root with no clock.}
@defproc[(element-animate! [el element?] [kinds (listof (or/c 'measure 'arrange 'paint))]) void?]{@racket[el] shows something
that is not there yet: asks for another frame, and marks @racket[el] in it. Call it in every frame until it is there; when no
element does, no frame follows. @racketmodname[rally/element] does this for a value that changes.}

@deftogether[(@defproc[(element-root-of [el element?]) (or/c #f root?)]
              @defproc[(element-theme [el element?]) any/c])]{The root that @racket[el] is in, and the theme it is drawn with: its
own or the nearest above it, or else @racket[current-theme].}
@defproc[(fire! [el element?] [e event?]) any]{Sends @racket[el] an event as if it had been input: to it, and then up from it
until a handler takes it.}
@defproc[(root-theme-changed! [r root?]) void?]{Styles, lays out and paints everything again, for a theme given as a procedure
that now gives another.}

@subsubsection{Driving a root}
What a host calls. Coordinates are logical pixels in the window. An application has no use for these, and a test uses the
headless host's.
@deftogether[(@defproc[(root-element [r root?]) element?] @defproc[(root-width [r root?]) (>=/c 0)]
              @defproc[(root-height [r root?]) (>=/c 0)])]{The tree and the size it is shown at.}
@defproc[(root-natural-size [r root?] [width (or/c #f (>=/c 0)) #f]) (values real? real?)]{The size the tree takes when nothing
holds it: its natural width, or @racket[width], and its height at that width, so text that wraps counts with all its lines.}
@defproc[(root-resize! [r root?] [width (>=/c 0)] [height (>=/c 0)] [scale (and/c real? positive?) (root-scale r)]) void?]{}
@deftogether[(@defproc[(root-needs-frame? [r root?]) boolean?]
              @defproc[(root-paint! [r root?] [frame frame?] [damage (or/c #f (listof rect?)) #f]) boolean?])]{Whether anything waits for
@racket[root-frame!], and painting the tree on a frame: inside the rectangles that @racket[root-frame!] gave, or all of it.
Painting gives @racket[#f] when what the frame was on is lost, as a GPU's memory can be. Paint all of the tree on another then.}
@defproc[(root-pointer! [r root?] [type (or/c 'pointer-down 'pointer-up 'pointer-move 'pointer-leave 'wheel)]
                        [x real?] [y real?] [#:button button (or/c 'left 'right 'middle) 'left]
                        [#:clicks clicks exact-positive-integer? 1] [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                        [#:dx dx real? 0] [#:dy dy real? 0] [#:device device device/c 'mouse]
                        [#:id id exact-nonnegative-integer? 0] [#:pressure pressure pressure/c #f]
                        [#:phase phase wheel-phase/c #f]) any]{The pointer did something. A move and a release go to the
element that was pressed for as long as the button is held.}
@defproc[(root-gesture! [r root?] [type gesture-type/c] [x real?] [y real?] [#:phase phase gesture-phase/c #f]
                        [#:scale scale (and/c real? positive?) 1] [#:angle angle real? 0]
                        [#:direction direction swipe-direction/c #f]
                        [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]) any]{A gesture at a place, to the element there
and up from it, as a @racket[gesture-event].}
@defproc[(root-key! [r root?] [type (or/c 'key-down 'key-up 'char)] [key key/c] [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                    [#:unshifted unshifted (or/c #f char?) #f]) any]{A
key, to the key hooks, then to the element with the focus and up from it. What nothing takes may still move the focus (Tab),
close a popup (Escape) or open a context menu. The result is true when the key was used. @racket[unshifted] is what
the key types without Shift, which a shortcut written with Shift and a digit or sign is also heard by.}
@deftogether[(@defproc[(root-text-input! [r root?] [type (or/c 'compose 'commit)] [text string?] [#:start start exact-nonnegative-integer? 0]
                                         [#:length length exact-nonnegative-integer? 0]) any]
              @defproc[(root-caret-rect [r root?]) (or/c #f rect?)])]{Text from an input method, for the element with the focus
(@racket[text-event]), and where its caret is, to put the method's window beside.}
@deftogether[(@defproc[(root-drag-over! [r root?] [x real?] [y real?] [data drag-data?]
                                         [#:actions actions (non-empty-listof drop-action/c) '(move copy)]
                                         [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]) (or/c #f drop-action/c)]
              @defproc[(root-drop! [r root?] [x real?] [y real?] [data drag-data?]
                                   [#:actions actions (non-empty-listof drop-action/c) '(move copy)]
                                   [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]) (or/c #f drop-action/c)]
              @defproc[(root-drag-leave! [r root?]) void?]
              @defproc[(root-dragged [r root?]) (or/c #f drag-data?)])]{A drag from elsewhere is over the window, is dropped, or has left
it; and what is being dragged. The first two give what a drop there would do, or did.}
@deftogether[(
              @defproc[(root-drag-ended! [r root?] [action (or/c #f drop-action/c)]) void?])]{@racket[take] is offered a drag that began in
the window as the pointer leaves it. When it returns a true value the system has the drag, and the host calls
@racket[root-drag-ended!] when it is over.}
@deftogether[(@defproc[(root-drag-preview [r root?]) (or/c #f element?)]
              @defproc[(root-paint-element! [r root?] [el element?] [frame frame?]) boolean?])]{The preview that goes with a drag now, or
@racket[#f]; and painting one element, with what is in it, at the top left of a frame. A host makes the system's picture of a drag with
the two.}
@deftogether[(@defproc[(root-next-deadline [r root?]) (or/c #f real?)]
              @defproc[(root-tick! [r root?] [now real?]) any])]{When the root next has something to do that no input brings, such
as a tooltip, in the milliseconds of @racket[current-inexact-milliseconds], and doing what is due.}
@deftogether[(@defproc[(root-perform! [r root?] [action procedure?] [#:from from (or/c #f element?) #f]) any]
              @defproc[(root-edits [r root?] [#:from from (or/c #f element?) #f]) (hash/c edit/c boolean?)])]{Runs what a menu
item holds. A standard editing command goes first to the element with the focus, or to @racket[from], and up from it.
@racket[root-edits] gives the commands that would be taken there, each with whether there is anything for it to do.}
@deftogether[(@defproc[(root-add-frame-hook! [r root?] [hook (-> root? any)]) void?]
              @defproc[(root-remove-frame-hook! [r root?] [hook procedure?]) void?])]{@racket[hook] is called at the end of each
frame, when everything has its place.}
@deftogether[(
              @defproc[(root-accessibility-changed! [r root?]) any])]{Whether what assistive technology reads may have changed
since a frame hook last said that it has not; and marking it changed, with a frame to follow.}

@subsubsection{Finding elements}
@deftogether[(@defproc[(root-hit [r root?] [x real?] [y real?]) (or/c #f element?)]
              @defproc[(root-hovered [r root?]) (or/c #f element?)]
              @defproc[(focus-order [r root?]) (listof element?)])]{The element that a press at a point would go to, the one under
the pointer, and those that Tab stops at, in order.}
@defproc[(root-cursor [r root?]) cursor/c]{The shape the pointer has now: what the element under it asks for, or the nearest
around that which asks, and the arrow when none does or the element is
disabled. While a button is held it is the pressed element's.}

@subsubsection{Overlays}
An overlay is a tree of its own above the window's. @racket[popup], context menus and tooltips are made of them; an application
uses those.
@defproc[(root-open-overlay! [r root?] [el element?]
                             [#:anchor anchor (or/c rect? (-> rect?))] [#:placement placement (or/c 'below 'right 'pointer) 'below]
                             [#:kind kind overlay-kind/c 'menu] [#:focus focus (or/c #f element?) #f]
                             [#:on-dismiss on-dismiss (-> any) void] [#:from from (or/c #f element?) #f]
                             [#:pass-through pass-through (or/c #f element?) #f]) any]{Shows @racket[el] beside
@racket[anchor], in the window's coordinates, as @racket[popup-position] places it. A procedure is asked in each frame, so what it
shows follows what it is beside. The @racket[kind] is as for @racket[popup]. When a press outside, Escape or the focus going
elsewhere closes it, @racket[on-dismiss] is called.
It has the theme and the direction of @racket[from], the element it opens for. While it is open the element
@racket[pass-through], where it shows, still hears the pointer's moves over it, as a menu bar does to change menus.}
@defthing[overlay-kind/c flat-contract?]{@racket['menu], @racket['suggestions], @racket['tooltip] or @racket['modal].}
@defproc[(root-modal [r root?]) (or/c #f element?)]{The topmost overlay of the kind @racket['modal], which holds the input, if there is one.}
@defproc[(root-dismiss-overlay! [r root?] [el element?]) any]{Closes one of any kind as a press outside does, and calls its
@racket[on-dismiss].}
@defproc[(root-dismiss-overlays! [r root?]) void?]{Closes every menu, list of suggestions and tooltip so, as when the person turns
to another window.}
@defstruct*[popup-host ([room (-> (values real? real?))]
                        [place! (-> element? rect? real? real? symbol? (or/c 'ltr 'rtl)
                                    (list/c exact-nonnegative-integer? exact-nonnegative-integer?
                                            exact-nonnegative-integer? exact-nonnegative-integer?)
                                    (values real? real?))]
                        [close! (-> element? any)])]{What a window host gives a root so that overlays may reach past the window's
edge, on native windows of their own. @racket[room] is the largest that one may be. @racket[place!] is called in each frame for an
overlay that has one, with its anchor, its size, its placement, its direction and its margins, which are how far its shadow
reaches on the left, above, on the right and below; it opens the native window, larger by those, the first time, and
answers where the overlay is, in the window's coordinates. An overlay gets one when it does not fit in the window on its own side
of its anchor, or is above another that has one, and keeps it until it closes. It stays an overlay of the root, so the pointer
over it is reported as the window's, at places outside the window.}
@deftogether[(@defproc[(root-set-popup-host! [r root?] [host (or/c #f popup-host?)]) void?]
              @defproc[(root-popup-damage [r root?]) (listof (cons/c element? (listof rect?)))]
              @defproc[(root-paint-popup! [r root?] [el element?] [frame frame?] [damage (listof rect?)]) boolean?])]{Gives a root its popup
host; what the last @racket[root-frame!] found changed in the overlays that are on a native window; and painting one of them, on
a frame that has the overlay and its margins. @racket[root-paint!] leaves those out.}
@deftogether[(@defproc[(root-close-overlay! [r root?] [el element?]) any]
              @defproc[(root-overlays [r root?]) (listof element?)])]{Closes one, which gives the focus back if it had it, and does
not call its @racket[on-dismiss]; and those that are open.}
@defproc[(root-focus! [r root?] [el (or/c #f element?)]) any]{Gives @racket[el] the focus, or takes it from
every element. @racket[el] may be an element that the next frame adds, such as a view a signal was just
set to: it gets the keys from now on, and loses the focus if that frame does not add it.}
@deftogether[(@defproc[(root-tooltip [r root?]) (or/c #f element?)] @defthing[tooltip-delay real?])]{The tooltip that shows, and
how many milliseconds the pointer rests before one does.}

@examples[#:eval ev
(define field (text-field "name"))
(define r (make-root (column field (button "OK")) #:width 200 #:height 80 #:theme light-theme))
(define damage (root-frame! r))
(root-key! r 'key-down 'tab)
(eq? (root-focused r) field)
(root-edits r)
(map element? (focus-order r))
(root-close! r)]

@subsubsection[#:style 'unnumbered]{Roots, from @racketmodname[rally] and @racketmodname[rally/element] and @racketmodname[rally/test]}
@declare-exporting[rally/test rally/element rally]

@defproc[(root? [v any/c]) boolean?]{}

@defproc[(root-focused [r root?]) (or/c #f element?)]{The element with the focus. One that leaves the tree
loses it.}


@subsection[#:tag "behaviors"]{Behaviours for elements of your own}
@declare-exporting[rally/element]

Element types do not inherit from each other. What many of them do with an event is a procedure that a type's
@racket[#:on-event] calls. Each one takes the element and the event, and answers whether it used the event. It draws nothing;
a painter reads the element's states @racket['hover], @racket['pressed], @racket['focused] and
@racket['focus-visible] (@racket[focused?]). The children of a panel need none
of these for the arrow keys: give the panel @racket[#:roving].

@defproc[(press-behavior [el element?] [e event?] [press! (-> any)] [#:return? return? any/c #t]) boolean?]{A click, Space or
Return presses the element. A key sends it a @racket['click], so a handler further up hears one kind of event. Leave out Return
with @racket[return?] for what is switched on and off, so that Return reaches a dialog's default button.}
@defproc[(hold-behavior [el element?] [e event?] [act! (-> any)] [#:delay delay (>=/c 0) 400] [#:interval interval (>/c 0) 60])
         boolean?]{A press runs @racket[act!] at once, then after @racket[delay] milliseconds again and again while the button
is held and the pointer is over the element.}
@defproc[(roving-behavior [el element?] [e event?] [#:count count exact-nonnegative-integer?]
                          [#:current current (or/c #f exact-nonnegative-integer?)] [#:select! select! (-> exact-nonnegative-integer? any)]
                          [#:axis axis (or/c 'vertical 'horizontal 'both) 'vertical] [#:enabled? enabled? (-> exact-nonnegative-integer? any/c) (lambda (i) #t)]
                          [#:wrap? wrap? any/c #f] [#:page page (or/c #f exact-nonnegative-integer?) #f]) boolean?]{The arrow keys
along @racket[axis], Home and End choose among items that the element draws itself, and Page Up and Page Down go
@racket[page] of them. An item that is not @racket[enabled?] is passed over. Right to left, the left arrow goes on.}
@defproc[(roving-step [count exact-nonnegative-integer?] [from (or/c #f exact-nonnegative-integer?)] [by exact-integer?]
                      [#:enabled? enabled? (-> exact-nonnegative-integer? any/c) (lambda (i) #t)] [#:wrap? wrap? any/c #f])
         (or/c #f exact-nonnegative-integer?)]{The item so many steps from another, for keys of a program's own.}
@defproc[(type-ahead-behavior [el element?] [e event?] [#:count count exact-nonnegative-integer?] [#:label label (-> exact-nonnegative-integer? string?)]
                              [#:current current (or/c #f exact-nonnegative-integer?)] [#:select! select! (-> exact-nonnegative-integer? any)]
                              [#:enabled? enabled? (-> exact-nonnegative-integer? any/c) (lambda (i) #t)]) boolean?]{A letter or digit
chooses the next item whose label starts with it. Those typed within a second of each other are one word.}
@defproc[(zoom-behavior [el element?] [e event?] [zoom! (-> (and/c real? positive?) any)]) boolean?]{A pinch on a trackpad, and
the wheel with Command held (Ctrl on Windows and Linux), run @racket[zoom!] with what to multiply the scale by. The program
keeps the scale and its limits.}

@examples[#:eval ev #:label "A row of colours, chosen with the arrow keys, by name, or by a press:"
(define colours '("red" "green" "blue"))
(define-element swatches
  #:properties (properties [chosen 0 paint #:contract exact-nonnegative-integer?])
  #:intrinsic (lambda (el) (size 60 20))
  #:paint (lambda (el g w h)
            (for ([c colours] [i (in-naturals)])
              (fill-rect! g c (* i 20) 0 20 (if (= i (property el 'chosen)) 20 10))))
  #:focusable? #t
  #:role 'list-box
  #:semantics (lambda (el) (semantics #:role 'list-box #:value (list-ref colours (property el 'chosen))))
  #:on-event (lambda (el e)
               (define (choose! i) (set-property! el 'chosen i))
               (or (roving-behavior el e #:count 3 #:current (property el 'chosen) #:select! choose! #:axis 'horizontal)
                   (type-ahead-behavior el e #:count 3 #:current (property el 'chosen) #:select! choose!
                                        #:label (lambda (i) (list-ref colours i)))
                   (press-behavior el e (lambda () (printf "chose ~a\n" (list-ref colours (property el 'chosen))))))))
(define s (swatches))
(define h (make-headless (column s) #:theme light-theme))
(root-focus! (headless-root h) s)
(for ([k (list 'right #\b 'enter)]) (headless-key! h k))]

@subsection[#:tag "element-types"]{Element types}
@declare-exporting[rally/element rally rally/grid rally/dock rally/owners]

An element type names a kind of element where no element is made yet: @racket[inputs] takes one, so a list whose
@racket[#:row] gives inputs writes @racket[(inputs button-type (inputs text-type "Go"))]. A theme's rules name a type by its symbol instead,
@racket['button], which is @racket[element-type-name] of the type.

@defthing[stack-type element-type?]{The type of a @racket[row] and a @racket[column], for a theme's rules or
@racket[inputs].}

@deftogether[(@defthing[grid-type element-type?]{} @defthing[wrap-row-type element-type?]{})]{The types of a @racket[grid] and a @racket[wrap-row].}

@defthing[text-type element-type?]{See @racket[text?].}

@defthing[image-type element-type?]{See @racket[image?].}

@defthing[canvas-type element-type?]{See @racket[image?].}

@defthing[button-type element-type?]{See @racket[button?].}

@defthing[text-field-type element-type?]{See @racket[text-field?].}

@defthing[stepper-type element-type?]{}

@defthing[scroll-area-type element-type?]{}

@defthing[slider-type element-type?]{See @racket[slider?].}

@defthing[progress-type element-type?]{See @racket[progress?].}

@defthing[reveal-type element-type?]{See @racket[reveal?].}

@defthing[split-pane-type element-type?]{See @racket[split-pane?].}

@defthing[popup-type element-type?]{}

@defthing[list-view-type element-type?]{}

@defthing[grid-view-type element-type?]{}

@defthing[signal-view-type element-type?]{}

@defthing[owned-view-type element-type?]{See @racket[owned-view?].}

@deftogether[(@defthing[dock-type element-type?] @defthing[dock-tab-type element-type?])]{The element types,
for @racket[inputs].}

@subsubsection[#:style 'unnumbered]{Element types, from @racketmodname[rally/editor] and @racketmodname[rally/element]}
@declare-exporting[rally/element rally/editor]

@defthing[text-view-type element-type?]{}

@section[#:tag "module-rally-test"]{Tests: @racketidfont{rally/test}}
@defmodule[rally/test]

Tests: the headless host, handles by role and name, and the accessibility tree.

@subsection{Testing an application's windows}
@declare-exporting[rally/test]
@stable[headless-close-box! current-choice-answer current-file-choice]

With @envvar{RALLY_HOST} set to @tt{headless} before the first use of a window, an application's own windows run with
no screen. Nothing happens until @racket[run-host-step!] or @racket[wait-for-windows] runs, and the clipboard is in
memory. The functions here whose names begin with @tt{headless} need that host. To test one tree without a window,
use @racketmodname[rally/test].
@defproc[(headless-window-key! [window window?] [key key/c]
                               [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                               [#:unshifted unshifted (or/c #f char?) #f]) void?]{A key pressed and released in the
window. @racket[unshifted] is what it types without Shift.}
@defproc[(headless-window-type! [window window?] [text string?]) void?]{Text typed in the window.}
@defproc[(headless-close-box! [window window?]) void?]{The person closes the window.}
@defproc[(headless-activate! [window window?] [on? boolean?]) void?]{The keyboard starts or stops going to the window.}
@defproc[(headless-control) procedure?]{The test host's control, for what the functions above do not cover. The comment
at the top of @filepath{host/native/test-backend.rkt} lists the messages it takes.}
@defparam[current-choice-answer answer (-> string? (listof string?) (or/c #f exact-nonnegative-integer? 'waiting))]{How the
headless host answers @racket[ask-choice]: from the message and the buttons. At first every alert is dismissed. With @racket['waiting] nobody answers, and
the alert stands until its @racket[#:until] ends it.}
@defparam[current-file-choice answer (-> symbol? any/c any/c any/c any/c any/c (or/c #f (listof path-string?)))]{How the
headless host answers @racket[choose-file]: from the mode, title, directory, name, filters and whether several files
may be chosen. It may answer with strings; the program gets paths. At first every dialog is cancelled.

As a person does, the test answers a dialog while the loop turns: set these two around @racket[run-host-step!],
@racket[wait-until] or @racket[wait-for-answer], wherever the window was opened.}

@deftogether[(@defparam[current-paths-backend backend (or/c #f any/c)]{}
              @defproc[(make-test-paths-backend [folder path-string?]) any/c]{})]{Where settings and copies of unsaved documents are
kept: with @racket[(make-test-paths-backend folder)] in that folder, and with @racket[#f], the default, where the system has them.}
@deftogether[(@defparam[current-locale-backend backend (or/c #f any/c)]{}
              @defproc[(make-test-locale-backend [#:formats formats string? "en-US"] [#:language language (or/c #f string?) #f]
                                                 [#:decimal decimal (or/c #f string?) #f] [#:group group (or/c #f string?) #f]
                                                 [#:date-patterns patterns hash? (hash)] [#:first-day day (or/c #f (integer-in 0 6)) #f])
                       any/c]{})]{How numbers are written: with a test's backend, as in the locale @racket[formats], such as @racket["de-DE"],
and with @racket[#f], the default, as the person's system says.}

@examples[#:eval win-ev
(current-host)
(define (turns) (for ([_ 3]) (run-host-step!)))
(define field (text-field "draft"))
(define (ask-first)
  (ask-choice w "Close without saving?" '("Close" "Cancel")
              (lambda (i) (when (eqv? i 0) (window-close! w))))
  #f)
(define w (open-window (column field) #:title "Notes" #:theme light-theme #:can-close? ask-first))
(void (focus! field))
(headless-window-type! w " two")
(turns)
(text-field-value field)
(headless-close-box! w)
(turns)
(code:line (window-closed? w) (code:comment "the alert was dismissed"))
(current-choice-answer (lambda (message buttons) 0))
(headless-close-box! w)
(turns)
(window-closed? w)
(wait-for-answer (lambda (done) (call-after 10 (lambda () (done 'later)))))]

@subsection{Tests that find by role and name}
@declare-exporting[rally/test]
@stable[find find-all click! press! type! wait-until]

A test names what it acts on as a screen reader does, by role and name, and acts on it as a person does. So it does not break when
a button moves, and it fails when a person could not reach the button.

A @deftech{test target} is a headless host, or a window that @racket[open-window] made when @envvar{RALLY_HOST} is
@tt{headless}. A @deftech{handle} is a node of a target's accessibility tree: an element, or a row or a cell that has no element of
its own. It is good for as long as the node is there, whatever changes about it. Each function here first lays out what the test
has changed, and runs the frames its own act asks for before it returns.

@defproc[(target? [v any/c]) boolean?]{}
@defproc[(handle? [v any/c]) boolean?]{}
@deftogether[(@defproc[(find [in (or/c target? handle?)] [#:role role (or/c #f symbol?) #f] [#:name name (or/c #f string? regexp?) #f]
                             [#:value value (or/c #f string? real? regexp?) #f] [#:states states (listof symbol?) '()]
                             [#:without without (listof symbol?) '()]) handle?]
              @defproc[(find-all [in (or/c target? handle?)] [#:role role (or/c #f symbol?) #f] [#:name name (or/c #f string? regexp?) #f]
                                 [#:value value (or/c #f string? real? regexp?) #f] [#:states states (listof symbol?) '()]
                                 [#:without without (listof symbol?) '()]) (listof handle?)])]{The node that has all that is asked
for, and every such node, in the whole target or inside a handle. A string must be the whole name; a regular expression may match a
part of it. All of @racket[states] must hold, and none of @racket[without]. When no node matches, or several do, @racket[find]
raises an error that shows what there is. The roles are those of @racket[role/c]; @racket[semantics-snapshot] shows which one a control has.}
@deftogether[(@defproc[(handle-node [h handle?]) accessibility-node?]
              @defproc[(handle-element [h handle?]) element?])]{What a handle stands for now, and its element, which for a row is the
one that shows it. When the node is gone, these and all that take a handle raise an error.}

@defproc[(click! [h handle?] [#:button button (or/c 'left 'right 'middle) 'left] [#:clicks clicks exact-positive-integer? 1]
                 [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]) void?]{Moves the pointer to the middle of what shows
of @racket[h], and presses and releases the button. It is an error when nothing of it is in view, or something else is in front.}
@deftogether[(@defproc[(press! [to (or/c target? handle?)] [key shortcut/c]) void?]
              @defproc[(type! [to (or/c target? handle?)] [text string?]) void?])]{Presses a key, and types a text, a character at a
time. Given a handle, the focus goes there first; given a target, it stays where it is. A key is written as in an element's
@racket[#:keys], so @racket['(meta #\s)] is Command-S on macOS and Control-S elsewhere. The keys of a sequence are pressed one after the other.}
@defproc[(act! [h handle?] [action symbol?] [arg any/c #f]) void?]{Runs an action of the node, as assistive technology asks for it.
It needs nothing to be in view.}

@deftogether[(@defproc[(drag! [from handle?] [to handle?] [#:at at (list/c (real-in 0 1) (real-in 0 1)) '(1/2 1/2)]
                              [#:mods mods (listof symbol?) '()] [#:drop? drop? any/c #t]) void?]
              @defproc[(drop! [to handle?] [data drag-data?] [#:at at (list/c (real-in 0 1) (real-in 0 1)) '(1/2 1/2)]
                              [#:actions actions (non-empty-listof drop-action/c) '(move copy)]
                              [#:mods mods (listof symbol?) '()]) (or/c #f drop-action/c)])]{@racket[drag!] presses in the middle of
@racket[from], moves to @racket[to] and lets go, or still holds it when @racket[drop?] is @racket[#f]. @racket[at] is where in what
shows of @racket[to], as fractions of its width and height. @racket[drop!] drops @racket[data] as another application would, and gives
what was done (@secref["drag"]).}
@defproc[(wait-until [t target?] [ok? (-> any/c)] [#:what what string? "what the test waits for"]
                     [#:timeout timeout (>/c 0) 10] [#:on evt evt? never-evt]) any/c]{Runs frames, as things happen, until
@racket[ok?] returns a true value, which is the result. Between its looks it sleeps, until another thread posts to a signal, a timer
of the interface is due, the window host has an event, or @racket[evt] is ready. Give an @racket[evt] for what no signal tells, such
as a file that changes. The timeout, in seconds, is only a guard: when it runs out, the error says what was awaited and what there
is.}
@defproc[(test-theme) theme?]{A light theme for a test's @racket[#:theme], whose sizes are the same on every system: the bundled Inter
font, one system's measures, and no motion.}

@defproc[(semantics-snapshot [in (or/c target? handle?)]) list?]{The tree, as a list to read: a node is
@racket[(_role _name #:value _value #:states (_state ...) _child ...)], without the parts that it does not have.}
@defform[(check-semantics-snapshot in expected)]{A check, of @racketmodname[rackunit], that the snapshot of @racket[in] is
@racket[expected].}

@examples[#:eval test-ev
(define agreed (signal #f))
(define t (make-headless (column (text-field "" #:name "Your name")
                                 (checkbox "I agree" #:checked? agreed #:on-change (lambda (v) (signal-set! agreed v)))
                                 (button "Join" #:enabled? agreed #:action (lambda () (printf "welcome\n"))))
                         #:theme light-theme))
(click! (find t #:role 'checkbox))
(type! (find t #:name "Your name") "Ann")
(semantics-snapshot t)
(click! (find t #:role 'button #:name "Join"))
(eval:error (find t #:name "Leave"))
(define answer (signal "asking"))
(define t2 (make-headless (column (text answer)) #:theme test-theme))
(void (thread (lambda () (signal-post! answer "found it"))))
(find t2 #:role 'label #:name (wait-until t2 (lambda () (and (pair? (find-all t2 #:name "found it")) "found it"))))]

@subsection{The headless host}
@declare-exporting[rally/test]
@stable[make-headless headless-frame! window-picture]

Runs a tree with no window, for tests.
@defproc[(make-headless [el element?] [#:width width real? 400] [#:height height real? 300]
                        [#:scale scale real? 1] [#:theme theme (or/c #f theme/c) #f]
                        [#:clock clock (or/c #f (-> real?)) #f])
         headless?]{With no @racket[clock] every change shows at once. To test a transition, give one that the test
sets, and run a frame at each time to look at.}
@defproc[(headless? [v any/c]) boolean?]{}
@defproc[(headless-root [h headless?]) root?]{}
@defproc[(window-picture [h (or/c headless? window?)]) picture?]{What the window would show now. It takes an open window too, of a program
that runs with @envvar{RALLY_HOST} set to @tt{headless}; @racket[write-picture] gives what a file of it holds.}
@defproc[(headless-frame! [h headless?]) (listof rect?)]{One frame, after a change that no input made: styles and lays
out what changed and paints it. Returns what was painted, so an empty list says that nothing needed it.}
@defproc[(headless-frames [h headless?]) exact-nonnegative-integer?]{How many frames have run.}
@defproc[(headless-paint-all! [h headless?]) void?]{A frame that paints everything.}
@deftogether[(@defproc[(headless-click! [h headless?] [x real?] [y real?]
                       [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]) (listof rect?)]
              @defproc[(headless-right-click! [h headless?] [x real?] [y real?]
                       [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]) (listof rect?)]
              @defproc[(headless-move! [h headless?] [x real?] [y real?]
                       [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                       [#:device device (or/c 'mouse 'touch 'pen) 'mouse]
                       [#:id id exact-nonnegative-integer? 0]) (listof rect?)]
              @defproc[(headless-down! [h headless?] [x real?] [y real?]
                       [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                       [#:device device (or/c 'mouse 'touch 'pen) 'mouse]
                       [#:id id exact-nonnegative-integer? 0]) (listof rect?)]
              @defproc[(headless-up! [h headless?] [x real?] [y real?]
                       [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                       [#:device device (or/c 'mouse 'touch 'pen) 'mouse]
                       [#:id id exact-nonnegative-integer? 0]) (listof rect?)])]{The pointer at @racket[x],
@racket[y], and then a frame. A click is a move, a press and a release. @racket[mods] are the keys held meanwhile, such as
@racket['(shift)]. A finger is a @racket[device] of @racket['touch], and each one that is down has an @racket[id] of its own.}
@defproc[(headless-key! [h headless?] [key key/c]
                        [#:mods mods (listof symbol?) '()])
         any]{A key pressed and released, and then a frame.}
@defproc[(headless-tick! [h headless?] [ms real?]) (listof rect?)]{Time passes: what is due @racket[ms] milliseconds
after the last input runs, such as a tooltip, and then a frame.}
@defproc[(headless-resize! [h headless?] [width real?] [height real?]
                           [scale (and/c real? positive?) (root-scale (headless-root h))]) (listof rect?)]{Gives the window another size, at the same scale unless one is given, and runs a frame.}

@examples[#:eval ev
(define on (signal #f))
(define box (checkbox "Wrap lines" #:checked? on #:on-change (lambda (v) (signal-set! on v))))
(define h (make-headless (column #:padding 8 box) #:theme light-theme))
(void (headless-click! h 20 16))
(signal-ref on)]

@section[#:tag "speed-suite"]{Speed and resources}

Those who work on Rally measure speed and memory with one suite, so a later run can be set beside an earlier one.
It opens no window. @envvar{RALLY_HOST} is @tt{headless}, and @envvar{RALLY_ON_SCREEN} and @envvar{RALLY_HIDDEN} stay unset.

@verbatim|{
racket rally-tools/speed-suite.rkt
racket rally-tools/speed-suite.rkt --compare rally-tools/speed-suite.rktd
}|

The suite uses @filepath{rally-tools/start-bench.rkt} for the start and @filepath{rally-tools/component-bench.rkt} for each
control and each gallery page. It writes @filepath{rally-tools/speed-suite.rktd}, with the date, the commit, the machine and
the Racket version. A later run reads that file, or the one @tt{--compare} names, and prints how each figure moved.
Times change with the machine and with what else it does: compare those of one quiet machine only.

@itemlist[
@item{@bold{Start allocation}: megabytes allocated from the launch until the first frame, in a process of its own.}
@item{@bold{Rest memory}: megabytes that Racket holds once that window is at rest, after collections.}
@item{@bold{A control's time}: milliseconds for one change and the frame after it, the median of the runs.}
@item{@bold{A control's allocation}: kilobytes allocated by that change and its frame.}
@item{@bold{A control's held memory}: kilobytes that Racket holds for one copy once it has been shown. What Skia holds is not in it.}
@item{@bold{A gallery page's time}: milliseconds for one step of the page's exercise, the median.}
@item{@bold{A gallery page's allocation}: kilobytes that one such step allocates.}]

The suite fails a check only against a saved budget, not against a noisy one-off number. The start's budgets are those of
@filepath{rally-tests/rally-start-budget-test.rkt}: allocated megabytes, modules loaded, and rest memory. A control is held to
the figures in @filepath{rally-tools/component-bench.rktd} and a quarter more, in what is counted and not in time, on the kind
of machine those figures are of; on another machine only the elements are counted, as
@filepath{rally-tests/rally-component-budget-test.rkt} does. A time is written and compared, and does not fail the suite.
Pages have no saved budget yet: their figures are written for the next run to compare.

@filepath{docs/BENCHMARKS.md} has what was measured, and how the benches themselves are run.

@section[#:tag "module-rally-description"]{Interfaces as data: @racketidfont{rally/description}}
@defmodule[rally/description]

An interface sent as data, and the views that show it.

@subsection[#:tag "views-as-data"]{Views as data}
@declare-exporting[rally/description]

A view can also be a @deftech{description}: a tree of immutable values that says what to show, with no
element and no procedure in it. Code that must not hold the application's elements shows a view this
way, such as an extension that runs in a place of its own.

The vocabulary is closed: row, column, text, button, field, list, table, form, editor and grid. Where an element
takes a callback, a description gives a symbol, and what happens comes back as a @racket[view-event]
with that symbol as its @racket[id].

@subsection{Describing a view}
@defmodule[rally/describe #:no-declare]
@declare-exporting[rally/description rally/describe]

The constructors are also in @racketmodname[rally/describe], which loads no element and no drawing library: a place that
only describes a view starts faster with that one.

Each constructor takes the keywords of the element it describes, with the same values, when those are
@tech{plain data}. The painters, the theme and the look keywords are not among them: a description
says what is shown, and @racket[#:style-class] picks one of the theme's looks. @racket[#:keys] maps a
key to a symbol. A child given as @racket[#f] is left out. Values are checked where the view is drawn.

@deftogether[(@defproc[(row/data [#:key key plain-data? #f] [child (or/c #f description?)] ...) description?]
              @defproc[(column/data [#:key key plain-data? #f] [child (or/c #f description?)] ...) description?])]{
Children side by side, or one above the other; also @racket[#:gap], @racket[#:padding] and
@racket[#:align], as for @racket[row] and @racket[column].}
@defproc[(text/data [text string?] [#:key key plain-data? #f]) description?]{A run of text.}
@defproc[(button/data [label (or/c #f string?)] [#:key key plain-data? #f] [#:icon icon (or/c #f symbol?) #f]
                      [#:action action (or/c #f symbol?) #f] [#:toggle? toggle? boolean? #f]
                      [#:checked? checked? boolean? #f] [#:on-change on-change (or/c #f symbol?) #f])
         description?]{A @racket[button]. The event of a toggle has the new state as its value.}
@defproc[(field/data [value plain-data?] [#:key key plain-data? #f]
                     [#:kind kind (or/c 'text 'number 'check 'choice) 'text]
                     [#:label label (or/c #f string?) #f]
                     [#:choices choices (listof (cons/c plain-data? string?)) '()]
                     [#:placeholder placeholder string? ""]
                     [#:on-change on-change (or/c #f symbol?) #f]
                     [#:on-enter on-enter (or/c #f symbol?) #f])
         description?]{A value a person can change: a string, a number, a boolean, or one of the values in
@racket[choices], each paired with the text to show for it. A number field reports only what reads as
a whole number or a decimal. In a form, @racket[label] stands beside the field; it is also the name
assistive technology reads.}
@deftogether[(@defproc[(list/data [items (listof item?)] [#:key key plain-data? #f]
                                  [#:selected selected plain-data? #f]
                                  [#:on-select on-select (or/c #f symbol?) #f]
                                  [#:selection selection (or/c 'one 'many) 'one]
                                  [#:selected-keys selected-keys (listof plain-data?) '()]
                                  [#:on-select-keys on-select-keys (or/c #f symbol?) #f]
                                  [#:on-activate on-activate (or/c #f symbol?) #f]
                                  [#:expanded expanded any/c]
                                  [#:on-expand on-expand (or/c #f symbol?) #f]
                                  [#:actions actions (listof action-data?) '()]) description?]
              @defproc[(table/data [items (listof item?)] [#:key key plain-data? #f]
                                   [#:columns columns (listof (or/c string? column/c))]
                                   [#:selected selected plain-data? #f]
                                   [#:on-select on-select (or/c #f symbol?) #f]
                                   [#:selection selection (or/c 'one 'many) 'one]
                                   [#:selected-keys selected-keys (listof plain-data?) '()]
                                   [#:on-select-keys on-select-keys (or/c #f symbol?) #f]
                                   [#:on-activate on-activate (or/c #f symbol?) #f]
                                   [#:sorted sorted (or/c #f (cons/c exact-nonnegative-integer? (or/c 'ascending 'descending))) #f]
                                   [#:on-sort on-sort (or/c #f symbol?) #f]
                                   [#:actions actions (listof action-data?) '()]) description?])]{
A @racket[list-view] of @racket[items]; a tree when an item has children. A table shows each item's
label and cells under @racket[columns], each a title, or a title, a width and how it is aligned, as @racket[column/c] has them. Items are named by their
keys: @racket[selected] is one, and so is the value of an event. @racket[actions] are the context menu,
and their shortcuts work while the list has the focus.

With @racket[on-sort] a table can be sorted by a press on a heading. The event's value is a pair of the column's index and
@racket['ascending] or @racket['descending]. The table does not sort: sort the items, and describe the table again with
them and with that pair as @racket[sorted], which puts the mark after the heading.

With @racket['many] for @racket[selection] several rows can be chosen, as in a @racket[list-view]. @racket[selected-keys]
is a list of their keys, and so is the value of an @racket[on-select-keys] event; the order means nothing. The value of an
event from @racket[actions] or @racket[#:keys] is then such a list too, in place of the one selected row's key.}
@defproc[(form/data [#:key key plain-data? #f] [field description?] ...) description?]{Fields, one below the
other, with their labels in a column of their own.}

@defproc[(editor/data [text string? ""] [#:key key plain-data? #f]
                      [#:version version (or/c #f exact-nonnegative-integer?) #f]
                      [#:edit edit exact-nonnegative-integer? 0]
                      [#:styles styles (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? symbol?)) '()]
                      [#:read-only? read-only? boolean? #f] [#:wrap? wrap? boolean? #t]
                      [#:line-numbers? line-numbers? boolean? #f] [#:lines lines (or/c #f exact-positive-integer?) #f]
                      [#:on-change on-change (or/c #f symbol?) #f]
                      [#:on-select on-select (or/c #f symbol?) #f]
                      [#:properties properties (or/c #f (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? symbol? plain-data?))) #f]
                      [#:styled? styled? boolean? #f]
                      [#:on-undo on-undo (or/c #f symbol?) #f] [#:can-undo? can-undo? boolean? #t] [#:can-redo? can-redo? boolean? #t])
         description?]{A text of several lines. @racket[styles] gives ranges, from and to, the names of the theme's text styles. The text can be
typed in when there are an @racket[on-change] and a @racket[version], a number that goes up with each new text; with the version it had, a text is taken to be
the same. What is typed shows at once and comes back as a @racket[text-edited], not as the whole text. @racket[edit] is the number of the last of
those that @racket[text] holds. The view lays the later ones over it, so nothing typed is lost, however late a description comes. A @racket[shared-text] does all this.

The value of an @racket[on-select] event is a @racket[text-selected].

@bold{A text with properties.} With @racket[properties], a list of ranges with a key and its value, the text is a rich one: what @racket[text-view] shows of a
document's properties it shows here, links, bold words, headings, paragraphs and tables, and any other key is the author's own and stays with its
characters. With @racket[styled?] the person can style it too. An edit is then a @racket[rich-text-edited], which says what became of the properties as well. Give
@racket['()] for a rich text that has none yet. @racket[shared-text-properties] is what to give, and the value of a known key is checked.

@bold{Undo.} It is the view's, and what the author changes is no step of it. With @racket[on-undo] it is the author's, for a program that keeps one history of this text
and other things: the event's value is @racket['undo] or @racket['redo], it comes after every edit made before it, and the author describes the
text as it is then. @racket[can-undo?] and @racket[can-redo?] say whether there is anything to undo or redo.}
@defproc[(grid/data [cells (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? (listof (listof (or/c string? cell-data?))))) '()]
                    [#:key key plain-data? #f]
                    [#:rows rows exact-nonnegative-integer? 0] [#:columns columns exact-nonnegative-integer? 0]
                    [#:column-names column-names (listof string?) '()]
                    [#:column-widths column-widths hash? (hash)]
                    [#:version version exact-nonnegative-integer? 0] [#:edit edit exact-nonnegative-integer? 0]
                    [#:selection selection (or/c #f list?) #f]
                    [#:on-need on-need (or/c #f symbol?) #f] [#:on-edit on-edit (or/c #f symbol?) #f]
                    [#:on-select on-select (or/c #f symbol?) #f] [#:on-column-resize on-column-resize (or/c #f symbol?) #f]
                    [#:sorted sorted (or/c #f (cons/c exact-nonnegative-integer? (or/c 'ascending 'descending))) #f] [#:on-sort on-sort (or/c #f symbol?) #f]
                    [#:merges merges (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer?)) '()]
                    [#:new-rows? new-rows? boolean? #f] [#:on-column-move on-column-move (or/c #f symbol?) #f]
                    [#:drag-cells drag-cells (or/c #f row-drag-description?) #f] [#:drop-cells drop-cells (or/c #f drop-description?) #f])
         description?]{A @racket[grid-view] of up to 1,000,000 rows and 16,384 columns. @racket[cells] is a list of blocks, each its top row, its left column
and its rows of cells. Cells that were sent stay, so a description has only those that are new or changed. An @racket[on-need] event asks
for the cells about the view that are not there, once: its value is a list of the top row, the left column, the bottom row and the right column. Until they come they are
empty and cannot be edited. The grid keeps about 200,000 cells, those near the view, and asks again for the others. With another @racket[version]
every cell sent before is forgotten: give one when rows or columns are put in or taken out.

An edit shows at once and comes back as a @racket[cells-edited]. It stays until a description says with @racket[edit] that the author holds it.
Then the cell is what was typed, or what that description sends for it. A selection is a list of its row, column, end row and end column, for @racket[selection] and
in an @racket[on-select] event; the value of @racket[on-column-resize] is a pair of the column and its width, and that of
@racket[on-sort] a pair of the column and the direction, as @racket[#:sorted] takes it.

@racket[merges] are the merged ranges, up to 2,000, each a list of its top, left, bottom and right; all of them are in each description. An edit's range may have cells that a merged one
covers: put no text in those.

With @racket[new-rows?] there is a line after the last row for a new one. What is typed there is an edit of the row after the last, in a @racket[cells-edited] like any
other, and the grid shows the row at once. The author adds it, and gives one more for @racket[rows] with the number of that edit; no new version is needed, since every other cell is where it was. An
author that holds the edit and has no more rows has refused the row. For rows that the author adds itself, give a new version.

With @racket[on-column-move] columns selected whole can be dragged by a heading to between two others. The event's value is a @racket[columns-moved], and nothing moves until the author
describes the columns in their new order, with a new version and that event's number for @racket[edit]. The selection then goes with them. Without a new version they stay.

With @racket[drag-cells] the selected cells, rows or columns can be dragged by their edge or heading. The value dragged is a list of the
@racket[row-drag-description]'s tag, the version, @racket['cells], @racket['rows] or @racket['columns], and the range. Their text goes along when all of it has come. @racket[drop-cells] says what can be dropped: of its
places, @racket['on] is a cell and either of the others a line between two rows or columns. The event's value is a @racket[cells-dropped]. The grid moves nothing itself.

Copy takes the selected cells when all of them have come. Otherwise it leaves the clipboard as it is and asks for them.}
@defproc[(cell-data [text string?] [#:kind kind (or/c 'plain 'header 'row-header 'section) 'plain]
                    [#:align align (or/c 'start 'center 'end) 'start]
                    [#:style style (or/c #f cell-style? hash?) #f] [#:editable? editable? boolean? #t])
         cell-data?]{A cell that is more than its text. @racket[style] is a @racket[cell-style], or what it becomes: an immutable hash with any of the
keys @racket['color], @racket['background], @racket['weight], @racket['slant], @racket['underline], @racket['underline-color], @racket['strike], @racket['family], @racket['size],
@racket['fill], @racket['wrap?], @racket['vertical-align], @racket['overflow?], @racket['border], @racket['indent], @racket['whole?] and @racket['mark]. A place that writes the hash itself loads no more than @racketmodname[rally/describe].}
@deftogether[(@defproc[(cell-data? [v any/c]) boolean?]
              @defproc[(cell-data-text [c cell-data?]) any/c]
              @defproc[(cell-data-kind [c cell-data?]) any/c]
              @defproc[(cell-data-align [c cell-data?]) any/c]
              @defproc[(cell-data-style [c cell-data?]) any/c]
              @defproc[(cell-data-editable? [c cell-data?]) any/c])]{What the cell was given; the style as a hash.}

@defstruct*[text-edited ([version exact-nonnegative-integer?] [number exact-positive-integer?] [replacements (listof list?)]) #:prefab]{An edit in
an editor: the version of the author's text it was made on, with the person's edits before this one; its number, one more than the
last one's; and the replacements, each a list of from, to and the new string, all for the text before the edit.
There may be none: when the author has sent a hundred versions and nothing was typed, the view says in this way which one it has.}
@defstruct*[rich-text-edited ([version exact-nonnegative-integer?] [number exact-positive-integer?] [replacements (listof list?)] [steps (listof list?)]) #:prefab]{An edit
in an editor with @racket[#:properties]. Each of @racket[steps] is for the text that the replacements give: a list of from, to, a key and its value where a property is set, and
of from, to and a key where it is taken off. Text that was put in has the properties of a range it is inside of, and no others but by a step.}
@defstruct*[text-selected ([version exact-nonnegative-integer?] [number exact-nonnegative-integer?]
                           [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]) #:prefab]{What is selected, in the text of that
version, 0 when the editor was given none, with the person's edits up to that number.}
@defstruct*[cells-edited ([version exact-nonnegative-integer?] [number exact-positive-integer?] [edits (listof (list/c list? string?))]) #:prefab]{Edits
in a grid, in order: each a range, as a list of top, left, bottom and right, and the text for every cell in it. An empty text empties them. A range
may be the whole grid.}
@defstruct*[columns-moved ([version exact-nonnegative-integer?] [number exact-positive-integer?] [first exact-nonnegative-integer?] [last exact-nonnegative-integer?]
                           [before exact-nonnegative-integer?]) #:prefab]{Columns @racket[first] to @racket[last] of a grid were dragged to before column @racket[before], which may be one past
the last. All three are places in the order of that version. The number is one of those that edits have.}
@defstruct*[cells-dropped ([version exact-nonnegative-integer?] [number exact-nonnegative-integer?] [form (or/c 'text 'html 'rtf 'files 'value)] [value plain-data?]
                           [action (or/c 'move 'copy)] [place list?]) #:prefab]{Something was dropped in a grid of that version, with the edits up to that number. The place is
@racket['(cell _row _column)], @racket['(before-row _row)] or @racket['(before-column _column)]. The rest is as in @racket[dropped].}

@deftogether[(@defproc[(shared-text [text string? ""] [#:properties properties (listof list?) '()]) shared-text?]
              @defproc[(shared-text? [v any/c]) boolean?]
              @defproc[(shared-text-string [t shared-text?]) string?]
              @defproc[(shared-text-properties [t shared-text?]) (listof list?)]
              @defproc[(shared-text-version [t shared-text?]) exact-nonnegative-integer?]
              @defproc[(shared-text-held [t shared-text?]) exact-nonnegative-integer?]
              @defproc[(shared-text-take [t shared-text?] [edit (or/c text-edited? rich-text-edited?)]) shared-text?]
              @defproc[(shared-text-change [t shared-text?] [text string?] [#:properties properties (or/c #f (listof list?)) #f]) shared-text?])]{The author's side of an editor's text: a value with
the text, its version and the last edit that it holds. @racket[shared-text-take] gives one with the person's edit, moved past what the author changed
since the version it was made on; an edit taken before changes nothing. It remembers the author's last 1,000 changes
that the view may not have seen; an edit made before those puts what was typed in near its place, and takes nothing out. @racket[shared-text-change] gives one with a text of the author's own;
without @racket[properties] those there are stay with their characters. Where the person and the author set one property of the same characters, the author's stands.}

@examples[#:eval data-ev
(define (notes t)
  (editor/data (shared-text-string t) #:key 'notes #:on-change 'typed
               #:version (shared-text-version t) #:edit (shared-text-held t)))
(define t0 (shared-text "Milk"))
(code:comment "the person types an s while the author puts a line above")
(define t1 (shared-text-change t0 "To buy:\nMilk"))
(define t2 (shared-text-take t1 (text-edited 0 1 '((4 4 "s")))))
(shared-text-string t2)
(hash-ref (description-properties (notes t2)) 'edit)]

@bold{An author that has stopped answering.} Typing goes on, and the view keeps all of it. Of an editor's edits, or a grid's, 100 are sent without an answer; those
after them are joined, and arrive as one event when an answer comes or the view is closed. Until then what the person typed is only in the view.
The program that shows the view should say so: when an answer to a @racket[view-event] is long in coming, put a line beside the view such as
@italic{Not saved: the extension is not answering}, offer to wait or to stop it, and before it stops the author let the person copy the text.
It is the program that has to know, since a description that comes may come from an author that ignores the edits: compare the @racket[#:edit] of what
comes with the number of the last edit sent.

@bold{Limits.} One description, all its parts together, holds at most 1,000,000 characters in editors and grids, 20,000 styled ranges, 100,000
cells in 1,000 blocks, and 1,000 different cell styles. One with more is refused whole, as a malformed one is. An edit that would make an editor's text longer than the limit
does nothing.

@defproc[(item [key plain-data?] [label string?] [#:cells cells (listof string?) '()]
               [#:detail detail (or/c #f string?) #f] [#:icon icon (or/c #f symbol?) #f]
               [#:enabled? enabled? (or/c boolean? off-because?) #t] [#:presents presents plain-data? #f]
               [#:text text (or/c #f string?) #f] [#:children children (listof item?) '()])
         item?]{A row of a list or a table. No two items of one list have the same key. @racket[text] is what
copying the row gives; without it, the label. An @racket[off-because] for @racket[enabled?] is one without an offer, since a description holds no procedures.}
@deftogether[(@defproc[(item? [v any/c]) boolean?]
              @defproc[(item-key [i item?]) any/c]
              @defproc[(item-label [i item?]) any/c]
              @defproc[(item-cells [i item?]) any/c]
              @defproc[(item-detail [i item?]) any/c]
              @defproc[(item-icon [i item?]) any/c]
              @defproc[(item-enabled? [i item?]) any/c]
              @defproc[(item-presents [i item?]) any/c]
              @defproc[(item-text [i item?]) any/c]
              @defproc[(item-children [i item?]) any/c])]{What the item was given.}
@defproc[(action-data [id symbol?] [title string?] [#:keys keys list? '()] [#:enabled? enabled? (or/c boolean? off-because?) #t]
                      [#:checked? checked? (or/c 'none boolean?) 'none] [#:icon icon (or/c #f icon-name?) #f])
         action-data?]{Something to do with the selected row. Its event's value is that row's key, or a list of keys where
several rows can be chosen. With a boolean
for @racket[checked?] it is a check item in the row's menu, on or off: the description says which, and a new
description changes it. @racket[icon] is shown before its title.}
@deftogether[(@defproc[(action-data? [v any/c]) boolean?]
              @defproc[(action-data-id [a action-data?]) any/c]
              @defproc[(action-data-title [a action-data?]) any/c]
              @defproc[(action-data-keys [a action-data?]) any/c]
              @defproc[(action-data-enabled? [a action-data?]) any/c]
              @defproc[(action-data-checked? [a action-data?]) any/c]
              @defproc[(action-data-icon [a action-data?]) any/c])]{What the action was given.}

@defproc[(drag-description [#:text text (or/c #f string?) #f] [#:html html (or/c #f string?) #f]
                           [#:files files (listof path-string?) '()] [#:value value plain-data? #f]
                           [#:actions actions (non-empty-listof (or/c 'move 'copy)) '(move copy)]
                           [#:on-end on-end (or/c #f symbol?) #f])
         drag-description?]{What a part of a described view drags: the value of its @racket[#:drag], which every kind has.
Another application can take the text, the HTML and the files; @racket[value] is for a part of this application. At least one of the
four is given. With @racket[on-end], the end of the drag is an event whose value is the action done, or @racket[#f] when nothing took it.}
@defproc[(row-drag-description [tag symbol?] [#:actions actions (non-empty-listof (or/c 'move 'copy)) '(move copy)]
                               [#:on-end on-end (or/c #f symbol?) #f])
         row-drag-description?]{What the rows of a described list or table drag: the value of its @racket[#:drag-row]. It is the row
pressed, or every chosen row when that is one of them. The value dragged is a list of @racket[tag] and the rows' keys, and another
application gets the rows' text, one below the other. @racket[on-end] is as for @racket[drag-description].}
@defproc[(drop-description [id symbol?]
                           [takes (non-empty-listof (or/c 'text 'html 'rtf 'files 'value (list/c 'value symbol?)))]
                           [#:actions actions (non-empty-listof (or/c 'move 'copy)) '(move copy)]
                           [#:places places (non-empty-listof (or/c 'before 'on 'after)) '(before after)])
         drop-description?]{What may be dropped on a part of a described view: the value of its @racket[#:drop], which every kind has,
or among the rows of a list or table, the value of its @racket[#:drop-row]. @racket[takes] says the forms it takes, the one it would
rather have first; @racket['value] is any @tech{plain data} dragged in this application, and @racket[(list 'value _tag)] only a list
that begins with @racket[_tag]. A drop is an event @racket[id] whose value is a @racket[dropped].

@racket[places] is for @racket[#:drop-row]: before or after a row, or on it. The description is not asked while the drag goes on,
so a drop that makes no sense, such as a folder in itself, arrives too, and its author ignores it.

@racketblock[
(list/data (list (item 1 "Milk") (item 2 "Bread")) #:key 'shopping
           #:drag-row (row-drag-description 'thing #:actions '(move))
           #:drop-row (drop-description 'moved '((value thing)) #:actions '(move)))
(code:comment "Milk dropped after Bread:")
(view-event 'moved 'shopping (dropped 'value '(thing 1) 'move 2 'after))]}
@deftogether[(@defproc[(drag-description? [v any/c]) boolean?]
              @defproc[(row-drag-description? [v any/c]) boolean?]
              @defproc[(drop-description? [v any/c]) boolean?])]{Whether @racket[v] is one of these.}
@defstruct*[dropped ([form (or/c 'text 'html 'rtf 'files 'value)] [value plain-data?] [action (or/c 'move 'copy)]
                     [row plain-data?] [place (or/c #f 'before 'on 'after)]) #:prefab]{What was dropped, and as what: a string, a
list of complete paths for @racket['files], or the value dragged. @racket[row] is the key of the row it was dropped at and
@racket[place] where; in an empty list they are @racket[#f] and @racket['on], and outside a list both are @racket[#f].}

@defstruct*[view-event ([id symbol?] [key plain-data?] [value plain-data?]) #:prefab]{Something happened in a
described view: @racket[id] is the symbol the description gave, @racket[key] the key of the part it
happened in, and @racket[value] what is new, or @racket[#f].}
@defproc[(plain-data? [v any/c]) boolean?]{Whether @racket[v] is @deftech{plain data}: numbers, strings, symbols,
booleans and the like, and immutable lists, vectors, hashes and prefab structs of them.}
@defidform[description]{The structure's name, for @racket[match]. It is a prefab structure, so it can be sent to another place.
Outside a pattern it is no expression: a description is made with the constructors above.}
@deftogether[(@defproc[(description? [v any/c]) boolean?]
              @defproc[(description-kind [v description?]) symbol?]
              @defproc[(description-key [v description?]) plain-data?]
              @defproc[(description-properties [v description?]) hash?]
              @defproc[(description-children [v description?]) (listof description?)])]{The parts of a description.}

@examples[#:eval data-ev
(define (boxes n)
  (column/data #:gap 8
    (list/data (list (item 'inbox "Inbox" #:detail (number->string n)) (item 'sent "Sent"))
               #:key 'boxes #:on-select 'show)
    (button/data "New message" #:key 'new #:action 'compose)))
(define b (cadr (description-children (boxes 3))))
(description-kind b)
(description-key b)
(description-properties b)
(item-detail (item 'inbox "Inbox" #:detail "3"))
(action-data-title (action-data 'delete "Delete" #:keys '(delete)))
(plain-data? (boxes 3))
(plain-data? (list 'save (lambda () 'saved)))]

@subsection{Showing a description}
@declare-exporting[rally/description]

@constructor-entry[(rally/private/description/description-view description-view) ([description (or/c description? signal?)])
                   signal-view?]{Draws @racket[description], or the one the signal holds, and calls @racket[on-event]
with what happens in it. When the signal changes, the elements made for the last description are
updated, matched by key and then by order, so the focus, a caret and a scroll position stay. A part
that is @racket[equal?] to what it was is not touched.

A description that is not well formed is reported to the @tech{invoker} and changes nothing.

What a person changes shows at once. It stays until a description asks for a value that is new: one
that only gives back what was reported earlier, late, does not undo what was typed since. Accepts
@seclink["common-properties"]{every common property}.

@racket[#:kept-keys] is a list of keys, as in @racket[#:keys], that the program keeps for itself: nothing in the view gets one, whatever the
description binds, and its author is not told. Such a key goes to the view, with the view's own @racket[#:keys], and on to what it is in.

Each description with an editor or a grid is taken, also when several come before a frame. When more than 20 do, or very large ones, the rest are
joined into one, with all the cells they have as far as one description may hold them.}
@defproc[(render-view [v description?] [#:on-event on-event (-> view-event? any) void]) element?]{The element that shows
@racket[v], for a view that does not change. One that is not well formed is an error.}

@examples[#:eval data-ev
(define described (signal (boxes 3)))
(define view (description-view described #:on-event (lambda (e) (println e))))
(define h (make-headless view #:theme light-theme))
(define new-message (cadr (element-children (signal-view-child view))))
(perform (property new-message 'action))
(void (signal-set! described (boxes 4)))
(eq? new-message (cadr (element-children (signal-view-child view))))
(eval:error (render-view (text/data 7)))]

A table that is sorted by its headings:

@examples[#:eval data-ev
(define (people by)
  (define rows '(("Ada" 36) ("Bob" 7) ("Cy" 52)))
  (define sorted
    (match by
      [#f rows]
      [(cons 0 _) (sort rows string<? #:key car)]
      [(cons 1 _) (sort rows < #:key cadr)]))
  (table/data (for/list ([r (if (and by (eq? (cdr by) 'descending)) (reverse sorted) sorted)])
                (item (car r) (car r) #:cells (list (number->string (cadr r)))))
              #:columns '("Name" ("Age" 60 end)) #:row-height 20
              #:sorted by #:on-sort 'sort))
(define by (signal #f))
(define table
  (description-view (signal-map people by)
             #:on-event (lambda (e) (match e [(view-event 'sort _ value) (signal-set! by value)]))))
(define table-window (make-headless table #:width 200 #:height 100 #:theme light-theme))
(code:comment "a click on the second heading")
(void (headless-click! table-window 170 10))
(signal-peek by)
(map item-key (hash-ref (description-properties (people (signal-peek by))) 'items))]

@subsection{Showing a view from another place}
@declare-exporting[rally/description]

@constructor-entry[(rally/private/description/place-view place-view) ([channel place-channel?])
                   signal-view?]{Shows the last @tech{description} put on the other
end of @racket[channel], and puts each @racket[view-event] on it. Neither side waits for the other. When
descriptions arrive faster than they are drawn, only the last is drawn. Each one is checked: one that is malformed is
reported through @racket[current-invoker] and changes nothing, whatever arrives with it.
The channel is read while the view is in a @tech{root}; out of one, what arrives waits on the channel.
The author keeps its end of the channel for as long as the view is shown: Racket may drop what is unread when the other end is gone.
Accepts @racket[#:kept-keys], as @racket[description-view] does, and @seclink["common-properties"]{every common property}.

Show one view of a channel at a time. A new view on the same channel begins with the text that the author last sent.}

The other place needs only @racketmodname[rally/description]. Here both ends are in one place:

@examples[#:eval data-ev
(define-values (ours theirs) (place-channel))
(define remote (place-view ours))
(define h2 (make-headless remote #:theme light-theme))
(place-channel-put theirs (button/data "Pressed 0 times" #:key 'counter #:action 'press))]

It is drawn at the next frame:
@(data-ev '(sleep 0.2))
@examples[#:eval data-ev #:label #f
(void (headless-tick! h2 0))
(perform (property (signal-view-child remote) 'action))
(place-channel-get theirs)]

@include-section["door.scrbl"]
@include-section["extensions.scrbl"]

@section[#:tag "not-public"]{Modules that are not public}

What follows is required by path within the @racket[rally] collection: by Rally itself, by a window backend, or by a tool. None of it is in the public modules, and any of it may change.

@subsection{Property tables}
@defmodule[rally/private/tree/property]

@racket[properties] gives a list of these, and @racket[#:properties] takes one, so a table can also be made, or
examined, as data.
@defstruct*[property-spec ([name symbol?] [default any/c] [inherits? boolean?]
                           [affects (listof (or/c 'measure 'arrange 'paint 'accessibility 'style))]
                           [contract flat-contract?] [comparable? boolean?] [required? boolean?]
                           [default-source any/c] [described (or/c 'data 'no event-form?)]) #:transparent]{A property: its value when nothing
gives it one, whether the elements below take theirs from it, what a change to it calls for, and which values it accepts.
One that is not @racket[comparable?], such as a painter, counts as changed whenever it is set. A constructor must be given one that is @racket[required?]; write
@racket[#:required] in @racket[properties] for it. The @racket[default-source] is the expression @racket[properties] was given
for the default, as a datum, which this manual shows. @racket[described] is what it is in a view described as data: @racket['data], @racket['no], or an
event.}
@defstruct*[event-form ([value (or/c #t procedure?)] [of (or/c #f symbol?)]) #:transparent]{What @racket[#:event] in @racket[properties] makes:
the procedure that gives what an event carries, from the element and the callback's arguments, and the property that the person changed
with it. With @racket[#t] the kind of view makes the value itself.}
@defproc[(make-property-spec [name symbol?] [default any/c] [#:inherits? inherits? boolean? #f]
                             [#:affects affects (listof (or/c 'measure 'arrange 'paint 'accessibility 'style)) '(paint)]
                             [#:contract contract flat-contract? any/c] [#:comparable? comparable? boolean? #t]
                             [#:required? required? boolean? #f] [#:default-source source any/c #f]
                             [#:described described (or/c 'data 'no event-form?) 'data])
         property-spec?]{}
@deftogether[(@defproc[(property-accepts? [p property-spec?] [v any/c]) boolean?]
              @defproc[(property-same? [p property-spec?] [a any/c] [b any/c]) boolean?]
              @defproc[(property-spec-affects-layout? [p property-spec?]) boolean?])]{Whether @racket[v] meets the
property's contract, whether going from @racket[a] to @racket[b] is no change, and whether a change can move or resize
anything.}

@examples[#:eval ev
(define table (properties [value 0 paint accessibility #:contract (real-in 0 1)] [draw #f paint #:incomparable]))
(map property-spec-name table)
(property-accepts? (car table) 2)
(property-same? (cadr table) void void)]

@subsection{Fonts}
@defmodule[rally/private/drawing/fonts]

Rally's themes use Inter where they can. Its files come with Rally, and are registered for the running program only:
nothing is installed.
@defproc[(ensure-inter!) (or/c #f string?)]{Registers Inter the first time. The result is the name to make a font with, or
@racket[#f] when the system does not take the files and has no Inter of its own.}
@defthing[inter-files (listof path?)]{The files.}

@subsection{The shared look}
@defmodule[rally/private/drawing/look]

What the painters of Rally's elements have in common, for a drawing that should look like them. These functions draw with
@racket[current-theme], on a @racket[gfx?]. A painter that is given a look uses the functions of
@racketmodname[rally/element] instead, which draw with that.

@deftogether[(@defproc[(label-layout [s string?] [font font?] [color color/c]) text-layout?]
              @defproc[(label-layouts-made) exact-nonnegative-integer?])]{The @racket[text-layout?] that @racket[draw-label!]
draws, which is kept and used again, and how many have been made, for a benchmark to count.}

@defproc[(draw-label-mark! [g gfx?] [s string?] [i exact-nonnegative-integer?] [x real?] [y real?] [font font?] [color color/c])
         void?]{Draws the line under the letter at place @racket[i] of @racket[s], where @racket[draw-label!] drew @racket[s] with the
same @racket[x], @racket[y], @racket[font] and @racket[color]: the letter that chooses a row of a menu.}

@deftogether[(@defthing[box-pad-x real?] @defthing[text-pad-y real?])]{Measures that no theme changes: the room beside a control's
text and the least room below it.}

@defproc[(text-width [s string?] [width real?] [font font? (theme-font (current-theme))]) real?]{The width of @racket[s] on one line where it is at most
@racket[width], and otherwise some number over @racket[width]: of a long text no more is laid out than it takes to tell.}

@defproc[(box-top [h real?] [inner real?]) real?]{Where a box @racket[inner] high starts in a height of @racket[h] to be in its
middle: a whole number, and @racket[0] when the box is up to half a unit higher than @racket[h], as an element made for it can be
at a scale such as 1.75.}

@examples[#:eval ev
(define-values (w h) (text-size "Quarterly report"))
(fit-text "Quarterly report" (* 2/3 w))
(call-with-theme light-theme
  (lambda ()
    (render-picture 120 34
      (lambda (g)
        (fill-rect! g (ink 'window) 0 0 120 34)
        (draw-label! g "Focused" 14 8 (theme-font (current-theme)) (ink 'text))))))]

@subsection{The model of a text field}
@defmodule[rally/private/mechanisms/line-editing]

Editing one line, with no element: each function takes a state and returns the next one. A state is an editor state of
@racketmodname[rally-text/main]. A position is a number of characters, and the caret stops only between characters as a
reader sees them, so an accented letter or a joined emoji is one step.

@defproc[(make-field-state [s string? ""] [#:line-breaks line-breaks (or/c 'space 'keep) 'space]) editor-state?]{A field that
holds @racket[s], with the caret at its end and nothing to undo. Line breaks and tabs become spaces unless they are kept.}
@deftogether[(@defproc[(field-text [st editor-state?]) string?]
              @defproc[(field-caret [st editor-state?]) exact-nonnegative-integer?]
              @defproc[(field-anchor [st editor-state?]) exact-nonnegative-integer?]
              @defproc[(field-range [st editor-state?]) (values exact-nonnegative-integer? exact-nonnegative-integer?)]
              @defproc[(field-selected-text [st editor-state?]) string?])]{The text, the end of the selection that moves and the
one that stays, the selection from its start to its end, and what is in it.}
@defproc[(field-insert [st editor-state?] [s string?] [#:event event symbol? 'typing] [#:time time (or/c #f real?) #f]
                       [#:line-breaks line-breaks (or/c 'space 'keep) 'space]) editor-state?]{Puts @racket[s] in place of the
selection. Edits less than half a second apart by their @racket[time], in milliseconds, are undone together.}
@defproc[(field-drop [st editor-state?] [s string?] [position exact-nonnegative-integer?]
                     [#:moved moved (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)) #f]
                     [#:line-breaks line-breaks (or/c 'space 'keep) 'space]) editor-state?]{Puts @racket[s] in at @racket[position]
and selects it. When it was dragged from this same text, @racket[moved] is the range it came from, which goes in the same
edit; @racket[position] is in the text as it was, and not inside that range.}
@defproc[(field-delete [st editor-state?] [what (or/c 'back 'forward 'word-back 'word-forward 'to-start)]
                       [#:time time (or/c #f real?) #f]) editor-state?]{Deletes the selection, or @racket[what] when there is
none.}
@deftogether[(@defproc[(field-move [st editor-state?] [to (or/c 'left 'right 'word-left 'word-right 'start 'end)]
                                   [#:extend? extend? any/c #f]) editor-state?]
              @defproc[(field-place [st editor-state?] [position exact-integer?] [#:extend? extend? any/c #f]) editor-state?]
              @defproc[(field-select-all [st editor-state?]) editor-state?])]{Moves the caret, or with @racket[extend?] the end of
the selection. @racket['left] is back in the text, whatever its direction on screen; @racket[text-input-arrow] is what an arrow
key does.}
@deftogether[(@defproc[(field-undo [st editor-state?]) editor-state?]
              @defproc[(field-redo [st editor-state?]) editor-state?]
              @defproc[(field-edits [st editor-state?]) (hash/c symbol? boolean?)])]{Undo and redo, which leave the state as it is
when there is nothing to do, and which editing commands have something to do now.}
@defproc[(field-key [st editor-state?] [e key-event?] [#:affinity affinity affinity/c 'after]
                    [#:layout layout (or/c #f (-> text-layout?)) #f] [#:obscured? obscured? any/c #f]
                    [#:words words (or/c 'unicode 'programmer (-> char? any/c)) 'unicode])
         (values (or/c editor-state? #t 'paste #f) affinity/c)]{What a key does: the next state, @racket[#t] when it was used with no change of
state, @racket['paste] when the clipboard's text is asked for, or @racket[#f] when it is not a line's; and the caret's @tech{affinity}. It is the
same as in a text view. @racket[layout] gives the text as it is laid out, a character for each of the state's, for the arrows to follow; without it they
go in reading order. @racket[text-input-arrow] and @racket[text-input-key] are made of this.}
@defproc[(field-command [st editor-state?] [name symbol?] [#:extend? extend? any/c #f] [#:time time (or/c #f real?) #f]
                        [#:affinity affinity affinity/c 'after] [#:layout layout (or/c #f (-> text-layout?)) #f] [#:obscured? obscured? any/c #f]
                        [#:words words (or/c 'unicode 'programmer (-> char? any/c)) 'unicode])
         (values (or/c editor-state? #t 'paste #f) affinity/c)]{The same for a command of @racket[text-commands] by its name; @racket[#f] for one
that a line does not have, as @racket['caret-below].}
@defproc[(field-composed [st editor-state?] [composition preedit?])
         (values string? exact-nonnegative-integer? (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]{The text with an input
method's composition in place of the selection, as it is drawn; and in that text the caret, and where the composition starts and ends.}

@examples[#:eval ev
(define st (field-insert (field-move (make-field-state "budget report") 'word-left) "annual "))
(field-text st)
(field-text (field-delete st 'word-back))
(field-text (field-undo st))
(hash-ref (field-edits st) 'copy)]

@subsection{A text in rows}
@defmodule[rally/private/mechanisms/text-flow]

This section is for authors of elements that show long texts in ways the text view does not. A text flow is a text with
its decorations and a width, and answers where things are. It lays out only the rows it is asked about.

@examples[#:eval ev #:label "Rows of a text 80 wide:"
(define flow
  (make-text-flow (string->rope "some words that wrap\nand a line")
                  #:theme light-theme #:font (font #:size 12) #:ink "black"
                  #:width 80))
(let loop ([row (flow-row-at flow 0)])
  (if row
      (cons (cons (flow-row-start row) (flow-row-end row)) (loop (flow-row-after flow row)))
      '()))]

@defproc[(make-text-flow [text rope?] [#:theme theme theme?] [#:font font font?]
                         [#:ink ink color/c]
                         [#:width width (or/c #f (>=/c 0) (vectorof (cons/c exact-nonnegative-integer? (>=/c 0)))) #f]
                         [#:sources sources (listof decoration-source/c) '()] [#:spacing spacing (>=/c 1) 1.25]
                         [#:cache cache flow-cache? (make-flow-cache)]
                         [#:view-size view-size (-> inline-view? (values (>=/c 0) (>=/c 0))) (lambda (v) (values 16 16))]
                         [#:properties properties property-set? empty-property-set] [#:zoom zoom (>/c 0) 1]
                         [#:larger-space? larger-space? any/c #f]
                         [#:line-after-table? line-after-table? any/c #t]
                         [#:floats floats any/c #f]
                         [#:after after (or/c #f (cons/c text-flow? changes?)) #f])
         text-flow?]{A text to be shown, wrapped to
@racket[width] or not at all. A vector says how wide it is from each position on, the first one 0 and each the start of a paragraph. The paragraph attributes and the tables in @racket[properties] are laid out. @racket[zoom] multiplies the widths
of a table's columns and what a paragraph's box leaves free round its letters; the font, the spaces and the indents come larger in @racket[font] and from
@racket[paragraph-source]. @racket[view-size] says how wide and high an element shown in it is. Flows made one after another with the same @racket[cache] lay out only what changed. With
@racket[larger-space?] the larger of the spaces that two paragraphs ask for between them is there, and otherwise both. Without
@racket[line-after-table?] the empty line after a table that ends the text has no height, and the caret has no place in it.
@racket[floats] are what stands beside the text, as @racket[make-floats] gives them.
@racket[after] is the flow before this one, with the changes from its text to this one: the lines that are as they were are taken over from it and not laid out again.}
@deftogether[(@defproc[(text-flow? [v any/c]) boolean?] @defproc[(text-flow-text [flow text-flow?]) rope?]
              @defproc[(make-flow-cache) flow-cache?] @defproc[(flow-cache? [v any/c]) boolean?])]{A flow's text, and
the store it shares with the next ones.}
@deftogether[(@defproc[(flow-row-at [flow text-flow?] [pos exact-nonnegative-integer?] [affinity affinity/c 'after]) flow-row?]
              @defproc[(flow-top-row [flow text-flow?] [pos exact-nonnegative-integer?]) flow-row?]
              @defproc[(flow-row-after [flow text-flow?] [row flow-row?]) (or/c #f flow-row?)]
              @defproc[(flow-row-before [flow text-flow?] [row flow-row?]) (or/c #f flow-row?)])]{The row that shows a
position, its neighbours, and the first of the rows that start where that row does: a row that holds only hints starts
where the next one does.}
@deftogether[(@defproc[(flow-row? [v any/c]) boolean?]
              @defproc[(flow-row-start [row flow-row?]) exact-nonnegative-integer?]
              @defproc[(flow-row-end [row flow-row?]) exact-nonnegative-integer?]
              @defproc[(flow-row-left [row flow-row?]) real?] @defproc[(flow-row-width [row flow-row?]) (>=/c 0)]
              @defproc[(flow-row-height [row flow-row?]) (>=/c 0)] @defproc[(flow-row-line-height [row flow-row?]) (>=/c 0)]
              @defproc[(flow-row-space-before [row flow-row?]) (>=/c 0)] @defproc[(flow-row-space-after [row flow-row?]) (>=/c 0)]
              @defproc[(flow-row-baseline [row flow-row?]) real?]
              @defproc[(flow-row-first? [row flow-row?]) boolean?] @defproc[(flow-row-last? [row flow-row?]) boolean?]
              @defproc[(flow-row-rtl? [row flow-row?]) boolean?] @defproc[(flow-row-look [row flow-row?]) row-look?]
              @defstruct*[row-look ([style text-style?] [gutter (listof gutter-mark?)])])]{The parts of a row:
the positions it holds, where its letters start on the left and end on the right, how high it is, how far down its letters
stand, whether it is the first or the last of its line, whether its line reads from right to left, and what its line's
decorations say of it. The next row starts @racket[flow-row-height] below this one. That includes the space above the line,
in its first row, and below it, in its last; a caret and a selection are @racket[flow-row-line-height] high and start
@racket[flow-row-space-before] below the row's top. A view in pages leaves the space out at the top of a page.}

A row of a table is one row of the flow, and has a line for each line of its cells. Outside a table a row is its own line.
What is said above of a row's letters, and what is drawn of them, is of a line, so in a table those procedures take one of its lines.

@deftogether[(@defproc[(flow-line? [v any/c]) boolean?]
              @defproc[(flow-row-index [row flow-row?]) exact-nonnegative-integer?]
              @defproc[(flow-row-table [row flow-row?]) (or/c #f text-table?)]
              @defproc[(flow-row-right [row flow-row?]) real?])]{Whether @racket[v] is a line; which row of its table a row is, or of its line outside
one; the table it is in; and how far right it reaches.}
@deftogether[(@defproc[(flow-row-places [flow text-flow?] [row flow-row?]) (listof flow-place?)]
              @defproc[(flow-place-at [flow text-flow?] [pos exact-nonnegative-integer?] [affinity affinity/c 'after]) flow-place?]
              @defproc[(flow-place-in [flow text-flow?] [row flow-row?] [x real?] [y real?]) flow-place?]
              @defproc[(flow-place-beside [flow text-flow?] [place flow-place?] [x real?] [direction (or/c 'up 'down)]) (or/c #f flow-place?)])]{
Where lines are: all of a row's, the one that shows a position, the one nearest a point in a row, and the one above or below another
at @racket[x], which is @racket[#f] at the start and the end of the text.}
@deftogether[(@defproc[(flow-place? [v any/c]) boolean?]
              @defproc[(flow-place-row [place flow-place?]) flow-row?] @defproc[(flow-place-line [place flow-place?]) flow-line?]
              @defproc[(flow-place-x [place flow-place?]) real?] @defproc[(flow-place-y [place flow-place?]) real?]
              @defproc[(flow-place-cell [place flow-place?]) (or/c #f text-table-cell?)])]{A line, the row it is in, its place from the
row's top left corner, and the cell it is in, @racket[#f] outside a table.}
@deftogether[(@defproc[(flow-table-at [flow text-flow?] [pos exact-nonnegative-integer?]) (or/c #f text-table?)]
              @defproc[(flow-cell-range [flow text-flow?] [pos exact-nonnegative-integer?]) (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]
              @defproc[(flow-stop [flow text-flow?] [pos exact-nonnegative-integer?] [direction (or/c 'back 'forward)]) exact-nonnegative-integer?])]{The
table at a position, where the text of the cell there starts and ends, and the nearest position in a direction where a caret can stand: the
line breaks that end a table's rows and the table are no such place.}
@deftogether[(@defproc[(flow-row-cells [row flow-row?]) (listof flow-cell?)]
              @defstruct*[flow-cell ([cell text-table-cell?] [bounds rect?])])]{The cells in a row, each with its part of the row, from the row's
top left corner. A cell merged over several rows is in each of them.}
@deftogether[(@defproc[(flow-block-at [flow text-flow?] [pos exact-nonnegative-integer?]) flow-block?]
              @defproc[(flow-block-after [flow text-flow?] [block flow-block?]) (or/c #f flow-block?)]
              @defstruct*[flow-block ([start exact-nonnegative-integer?] [end exact-positive-integer?] [rows exact-positive-integer?] [height (>=/c 0)]
                                      [joined? boolean?] [shape (or/c #f flow-shape?)] [sized (listof (cons/c inline-view? size?))]
                                      [boxed? boolean?] [reached list?])]
              @defproc[(flow-row-in-block [flow text-flow?] [row flow-row?]) (values exact-nonnegative-integer? (>=/c 0))]
              @defproc[(flow-block-row [flow text-flow?] [start exact-nonnegative-integer?] [y (>=/c 0)]) (values flow-row? (>=/c 0))])]{A
flow is laid out a block at a time: a line, a piece of a very long line, or a table's row. These give the block with a position and the one
after it: where it starts, where the next one does (for the last block, one past the text's end), how many rows it has and how high they
are, whether the next block goes on from it, what elements in it were taken to measure, and whether it is in a paragraph's box, so that its
height goes by the paragraphs beside it too. The last two say where a row is in its block, and
which row is so far below a block's start. A block's height stays as it is for as long as the text, the decorations and the properties of
its line do, which is what an index of heights can be made of.}
@deftogether[(@defproc[(flow-table-row-at [flow text-flow?] [pos exact-nonnegative-integer?]) (or/c #f flow-table-row?)]
              @defstruct*[flow-table-row ([start exact-nonnegative-integer?] [end exact-positive-integer?] [shape flow-shape?])]
              @defstruct*[flow-shape ([columns (vectorof real?)] [last? boolean?] [above? boolean?] [below? boolean?])])]{What the height of a
table's row goes by besides its own text, without laying it out: where the columns are, whether it is the table's last row, and whether a
merged cell comes into it from the row above or goes on below it.}
@deftogether[(@defproc[(flow-measures-as? [a text-flow?] [b text-flow?]) boolean?]
              @defproc[(flow-guess [flow text-flow?] [lines exact-nonnegative-integer?] [characters exact-nonnegative-integer?]) (>=/c 0)]
              @defproc[(flow-view-size [flow text-flow?] [view inline-view?]) size?]
              @defproc[(flow-afresh [flow text-flow?]) text-flow?]
              @defproc[(text-flow-theme [flow text-flow?]) theme?]
              @defproc[(text-flow-sources [flow text-flow?]) (listof decoration-source/c)]
              @defproc[(text-flow-properties [flow text-flow?]) property-set?])]{For measuring all of a long text: whether two flows give the
same line the same height, by their theme, font, width and spacing; how high so many lines and characters may be; the size that an element in
the text is taken to have; the same flow with nothing laid out yet, so that what is laid out only to be measured is not kept; and what a
flow was made with.}
@deftogether[(@defproc[(flow-row-shown [row flow-row?]) (listof flow-shown?)]
              @defstruct*[flow-shown ([content (or/c string? inline-image? inline-view?)] [from exact-nonnegative-integer?]
                                      [to exact-nonnegative-integer?] [bounds rect?])])]{What a row shows that is not in
the text, in its order: the range it stands for, empty for virtual content, and its place from the row's top and the
text's left edge. @racket[draw-flow-row!] draws the strings and the images.}
@deftogether[(@defproc[(flow-width-at [flow text-flow?] [pos exact-nonnegative-integer?]) (or/c #f (>=/c 0))]
              @defproc[(flow-widths-otherwise [a text-flow?] [b text-flow?] [c changes?])
                       (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))])]{For a text whose sections have paper of
different widths: how wide the rows at @racket[pos] may be, or @racket[#f] where they are as long as their lines; and where in the text of @racket[b] the
rows are of another width than in @racket[a], as pairs of a start and an end. @racket[c] is what changed between the two texts.}
@deftogether[(@defproc[(flow-caret-x [flow text-flow?] [row flow-row?] [pos exact-nonnegative-integer?] [affinity affinity/c 'after]) real?]
              @defproc[(flow-x-at [flow text-flow?] [pos exact-nonnegative-integer?] [affinity affinity/c 'after]) real?]
              @defproc[(flow-hit [flow text-flow?] [row flow-row?] [x real?]) (values exact-nonnegative-integer? affinity/c)]
              @defproc[(flow-spans [flow text-flow?] [row flow-row?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])
                       (listof (cons/c real? (>=/c 0)))])]{Where the caret goes in a row, the position nearest an x, and
the pieces of the row a range covers, each an x and a width.}
@deftogether[(@defproc[(flow-move [flow text-flow?] [pos exact-nonnegative-integer?] [affinity affinity/c] [direction (or/c 'left 'right)])
                       (values exact-nonnegative-integer? affinity/c)]
              @defproc[(flow-step [flow text-flow?] [pos exact-nonnegative-integer?] [direction (or/c 'back 'forward)])
                       exact-nonnegative-integer?])]{One step of the caret, as drawn and in reading order. What is hidden
is passed over, and what is replaced is one step.}
@defproc[(flow-hidden-range [flow text-flow?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])
         (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]{The first range in reach that is
hidden or replaced, whole.}
@deftogether[(@defproc[(flow-style-font [flow text-flow?] [style (or/c #f symbol? text-style?)]) font?]
              @defproc[(flow-style-ink [flow text-flow?] [style (or/c #f symbol? text-style?)]) color/c]
              @defproc[(flow-color [flow text-flow?] [color (or/c symbol? color/c)]) color/c])]{What a style and a
colour's role are in this flow's theme.}
@deftogether[(@defproc[(flow-row-prefix [row flow-line?]) (or/c #f string?)]
              @defproc[(flow-row-prefix-bounds [flow text-flow?] [row flow-line?]) rect?])]{The text that stands before a row and is not in the
document, such as an item's number, and where it is, from the row's left end and top.}
@deftogether[(@defproc[(flow-row-boxed? [row flow-line?]) boolean?]
              @defproc[(flow-row-room-above [row flow-line?]) (>=/c 0)]
              @defproc[(flow-row-box-below [row flow-line?]) (>=/c 0)])]{Whether the row's paragraph has borders or a background
(@racket[draw-flow-box!] draws them), how much of the space before the row is above the box, and how far the box goes on below the row's letters.}
@deftogether[(@defstruct*[float ([at exact-nonnegative-integer?] [from exact-nonnegative-integer?] [name any/c] [what floating?] [x real?] [y real?] [w (>=/c 0)] [h (>=/c 0)])]
              @defproc[(make-floats [all (listof float?)] [#:most most (or/c #f (>/c 0)) #f] [#:starts-page? starts-page? (or/c #f (-> exact-nonnegative-integer? any/c)) #f] [#:key key any/c #f]) any/c]
              @defproc[(text-flow-floats [flow text-flow?]) any/c]
              @defproc[(floats-all [floats any/c]) (listof float?)])]{What stands beside, over or under a text (@racket[floating]) in a flow of it: the place of its character, where that one's paragraph starts, its name, and
how far right of the text's edge and below the paragraph's or the line's top it is, with its size. @racket[most] is how high a page is, @racket[starts-page?] whether a page is started at a paragraph, and
@racket[key] what these two go by, compared with @racket[equal?].}
@deftogether[(@defproc[(flow-row-clear-top [row flow-line?]) real?] @defproc[(flow-row-beside? [row flow-line?]) boolean?]
              @defproc[(flow-reached [flow text-flow?] [start exact-nonnegative-integer?]) list?]
              @defproc[(flow-floats-otherwise [a text-flow?] [b text-flow?] [c changes?]) (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))])]{How far below a row's top its line would be if
nothing stood beside it; whether something does that belongs to a row above; what reaches from above into the block that starts at a place, which is @racket[flow-block-reached] of one that was laid out;
and where in the text of @racket[b] something else takes room than in @racket[a].}

@subsection{Drawing a text in rows}
@defmodule[rally/private/paint-kit/text-flow]

What draws the rows of a text flow.

@defproc[(draw-flow-row! [g gfx?] [flow text-flow?] [row flow-row?] [x real?] [y real?] [#:under under (-> any) void]) void?]{
Draws a row with its top left corner at @racket[x], @racket[y]. @racket[under] is called after the backgrounds and before
the letters, to draw a selection.}
@defproc[(draw-flow-box! [g gfx?] [flow text-flow?] [row flow-line?] [x real?] [y real?]
                         [#:zoom zoom (and/c rational? positive?) 1]) void?]{Draws what of the row's paragraph's borders and
background is behind the row, with its top left corner at @racket[x], @racket[y]. That goes under everything that is drawn of any row.
@racket[zoom] is how much larger the surface is drawn, by a transform for one: a line is then a whole number of units wide as it is seen, one at least.}
@defproc[(draw-flow-cells! [g gfx?] [flow text-flow?] [row flow-row?] [x real?] [y real?] [#:line line (or/c #f color/c)]
                           [#:guide guide (or/c #f color/c) #f] [#:closed closed (cons/c (or/c #f real?) (or/c #f real?)) '(#f . #f)]
                           [#:zoom zoom (and/c rational? positive?) 1]
                           [#:over over (-> text-table-cell? rect? any) void]) void?]{Draws the grounds of a table's row, with its top left corner at
@racket[x], @racket[y], then what @racket[over] draws in each cell, such as a selection, and then the lines round the cells. The letters are drawn
a line at a time, with @racket[draw-flow-row!]. @racket[line] is the color of the lines that say none, and @racket[guide] that of a faint line where the table has none. @racket[closed] is
how far below the row's top a page starts and ends that the table goes over: a line closes it there. @racket[zoom] is as for @racket[draw-flow-box!].}
@defproc[(draw-flow-text! [g gfx?] [flow text-flow?] [text string?] [style (or/c #f symbol? text-style?)] [x real?]
                          [baseline real?] [#:right? right? boolean?]) void?]{Draws a short text of the view's own, such
as a line number, on a baseline. With @racket[right?], @racket[x] is where it ends.}

@subsection{Keyed children}
@defmodule[rally/private/runtime/view]

@defproc[(keyed-children! [parent element?] [items signal?] [#:key key (-> any/c any/c) values]
                          [#:make make (-> any/c (or/c element? inputs?))]) any]{What @racket[keyed-view] is built on:
makes the children of any panel follow @racket[items], while the panel is in a @tech{root}.}

@subsection{The drawn menu bar}
@defmodule[rally/private/elements/menu-strip]

On Windows and Linux Rally draws the menu bar: @racketmodname[rally] puts every window's
tree below a menu-bar frame, and @racket[set-menu-bar!] updates its strip in place. Each title
opens a @racket[menu] in a @racket[popup]. Alt pressed and released alone, or F10, puts the focus
on the bar with the mnemonics underlined; Alt+letter opens a menu; Left, Right, Down, Return and
Escape move, open and leave; in an open menu Left and Right open its neighbours. Commands'
shortcuts run before the focused element sees the key (@racket[root-add-key-hook!]). To assistive
technology the strip is a menu bar whose titles are menu items.
@defproc[(menu-bar-frame [content element?] [#:bar bar (or/c #f menu-bar*?) #f]
                         [#:os os (or/c 'macosx 'windows 'unix) (system-type 'os)])
         element?]{The bar above @racket[content]; @racket[os] picks how shortcuts are written.
Titles that the window has no room for go on in a line below, as with a large text size or in a narrow window.}
@defproc[(menu-bar-frame-set-bar! [f menu-bar-frame?] [bar (or/c #f menu-bar*?)]) void?]{New data;
an open menu takes its new entries in place.}
@defproc[(menu-bar-frame-strip [f menu-bar-frame?]) menu-strip?]{}
@defproc[(menu-bar-frame-content [f menu-bar-frame?]) element?]{}
@deftogether[(@defproc[(menu-bar-frame? [v any/c]) boolean?] @defproc[(menu-strip? [v any/c]) boolean?])]{}
@defproc[(menu-strip-open-index [s menu-strip?]) (or/c #f exact-nonnegative-integer?)]{The title
whose menu is open.}
@defproc[(menu-strip-active-index [s menu-strip?]) (or/c #f exact-nonnegative-integer?)]{The title
the keyboard is on, or @racket[#f] when the bar is not in use.}
@defproc[(menu-strip-open-menu [s menu-strip?]) (or/c #f element?)]{}
@defproc[(menu-strip-title-rect [s menu-strip?] [i exact-nonnegative-integer?]) rect?]{}
@deftogether[(@defthing[menu-bar-frame-type element-type?] @defthing[menu-strip-type element-type?])]{}

@examples[#:eval ev
(define saved 0)
(define f (menu-bar-frame (column (text "document"))
                          #:bar (menu-bar (bar-menu "&File" (menu-command "&Save" (lambda () (set! saved (add1 saved)))
                                                                          #:shortcut '(meta #\s))))
                          #:os 'unix))
(define h (make-headless f #:width 300 #:height 120 #:theme light-theme))
(void (headless-key! h #\s #:mods '(control)))
saved
(void (headless-key! h #\f #:mods '(alt)))
(menu-strip-open-index (menu-bar-frame-strip f))
(void (headless-key! h #\s))
saved]

@subsection[#:tag "backends"]{Window backends}

For whoever brings Rally to another window system, or embeds it in a program with a loop of its own. An application uses
@racketmodname[rally].

A @deftech{backend} is what one operating system gives Rally, as a structure of procedures. The @deftech{driver} does the rest
once for all of them: the root, the frame it is drawn on, when to draw, where input goes, and accessibility. A backend never sees an
element, and the driver makes no system call. Rally's are in @filepath{host/cocoa}, @filepath{host/gtk} and
@filepath{host/win32}, and @racket[make-test-backend] makes one with no system under it.

@subsection{The backend interface}
@defmodule[rally/private/host/native/backend]

A system calls a backend from its own event loop, often in atomic mode, so a backend only translates what happened into an
event and queues it. The driver waits for @racket[event-evt], and then takes the events with @racket[pump!]. Sizes and
positions are in points, which are logical pixels. A @racket[_window] is whatever @racket[open-window] gave. The checks in
@filepath{rally-tests/host-contract.rkt} run against any backend.

@defstruct*[backend ([name symbol?]
                     [frame-kinds (listof symbol?)]
                     [start! (-> any)]
                     [event-evt (-> evt?)]
                     [pump! (-> (listof host-event?))]
                     [open-window (-> window-options? any/c)]
                     [window-pixels! (or/c #f (-> any/c exact-positive-integer? exact-positive-integer? (or/c #f (cons/c cpointer? exact-positive-integer?))))]
                     [window-present! (-> any/c frame? (listof rect?) any)]
                     [window-size (-> any/c (values real? real?))]
                     [window-scale (-> any/c (and/c real? positive?))]
                     [window-set-title! (-> any/c string? any)]
                     [window-close! (-> any/c any)]
                     [window-request-frame! (-> any/c any)]
                     [window-set-input-rect! (-> any/c (or/c #f rect?) any)]
                     [window-set-input-enabled! (-> any/c boolean? any)]
                     [window-set-menu-bar! (-> any/c (or/c #f list?) any)]
                     [window-attach-accessibility! (-> any/c (-> accessibility-update?)
                                                       (or/c #f (-> accessibility-update? any)))]
                     [appearance (-> system-look?)]
                     [choose-file! (-> any/c (or/c 'open 'save 'folder) (or/c #f string?) (or/c #f string?) (or/c #f string?)
                                       (listof (list/c string? (listof string?))) boolean? any/c any)]
                     [ask-choice! (-> any/c string? (or/c #f string?) (listof string?) (or/c #f exact-nonnegative-integer?)
                                      (or/c #f string?) any/c any)]
                     [screens (-> (listof host-screen?))]
                     [window-set-fullscreen! (-> any/c (or/c #f exact-nonnegative-integer?) any)]
                     [window-set-cursor! (-> any/c cursor/c any)]
                     [window-placement (-> any/c placement?)]
                     [window-to-front! (-> any/c any)]
                     [window-begin-drag! (-> any/c drag-data? (non-empty-listof drop-action/c) (or/c #f picture?) boolean?)]
                     [window-answer-drag! (-> any/c (or/c #f drop-action/c) any)]
                     [popups (or/c #f popup-surfaces?)]
                     [window-set-edited! (or/c #f (-> any/c boolean? any))]
                     [window-set-file! (or/c #f (-> any/c (or/c #f string?) any))]
                     [window-set-dark! (-> any/c boolean? any)]
                     [window-resize! (-> any/c (and/c rational? positive?) (and/c rational? positive?) any)]
                     [window-set-secure-input! (or/c #f (-> any/c boolean? any))]
                     [services list?]
                     [capabilities host-capabilities?])]{
The fields, in order:
@itemlist[
@item{@racket[frame-kinds] names what the backend can show besides a frame of pixels in memory, the best first. It may be
empty.}
@item{@racket[start!] connects to the system; @racket[event-evt] is ready when there may be events; @racket[pump!] runs what the
system's loop has ready, and returns the queued events, the oldest first.}
@item{@racket[open-window] is given what the window is to be, a @racket[window-options].}
@item{@racket[window-present!] is given a frame, at the window's scale, and the rectangles that changed. A frame that
is not on memory of the backend's own it copies before it returns, since the driver draws on the same frame again.}
@item{@racket[window-pixels!] gives such memory for a frame of as many pixels, wide and high: a pointer, and how many bytes there
are from one row to the next. The backend shows the frame from there, without a copy. The memory takes the place of what the window had before, and stays until the first @racket[pump!] after the window is closed.
@racket[#f], as the answer or as the field: the driver takes memory of its own.}
@item{@racket[window-request-frame!] is answered by one @racket[host-frame] event at the display's next refresh.}
@item{@racket[window-set-input-enabled!] says whether an element that takes text has the focus, so that keys go through the
input method, and @racket[window-set-input-rect!] where its caret is.}
@item{@racket[window-set-menu-bar!] is given the data of @racketmodname[rally], or @racket[#f] for none.}
@item{@racket[window-attach-accessibility!] is given a procedure that makes an update of the whole tree. It returns the procedure
that takes each later update, or @racket[#f] when the system has no bridge.}
@item{@racket[choose-file!] and @racket[ask-choice!] open a dialog over a window, or over none for @racket[#f], and return at
once. The answer is a @racket[host-file-chosen] or a @racket[host-choice-made] event with the token they were given last. The
first takes a mode, a title, a folder, a file name, filters and whether several files may be chosen; the second a message, a
detail, the buttons' labels, the index of the default one and a title, and gives a procedure that takes the alert away.}
@item{@racket[screens] gives the displays, the main one first, and @racket[window-set-fullscreen!] fills the one with that index,
or leaves full screen for @racket[#f].}
@item{@racket[window-set-cursor!] gives the pointer its shape over the window's content. It is called only when the shape
changes.}
@item{@racket[services] lists what else the system offers, each a value of a struct of its own: the clipboard is a
@racket[clipboard] there, which answers a request without waiting for it, at once or later from a pump.}
@item{@racket[window-placement] says where a window is, so that @racket[open-window] puts another there, and
@racket[window-to-front!] brings one forward, with the keyboard.}
@item{@racket[window-begin-drag!] hands a drag that has left the window to the system, while the button is held: what is dragged,
what may be done with it, and a picture to go with the pointer, or @racket[#f]. It gives @racket[#f] when the system does not take it,
and the drag stays in the window. Otherwise one @racket[host-drag-ended] says when it is over.}
@item{@racket[window-answer-drag!] is called once for each @racket[host-drag-over] and @racket[host-drop], in order, with what a drop would do now,
or with what the drop did. Systems ask that inside the
call that tells of the drag, so a backend may answer them with what it was last told.}
@item{@racket[popups] shows menus and tooltips past a window's edge, or is @racket[#f] where they stay inside.}
@item{@racket[window-set-edited!] shows the system's own mark for unsaved changes, and is @racket[#f] where there is none: the
driver then puts a dot before the title. @racket[window-set-file!] shows the icon of a window's file, or is @racket[#f].}
@item{@racket[window-set-dark!] says whether the window's theme is dark, for the frame and the title that the system draws: before the window's first frame, and when that changes.}
@item{@racket[window-resize!] gives the content of a window that is neither maximized nor full screen another size.}
@item{@racket[window-set-secure-input!] says whether a password field has the focus. While it has, and the window has the
keyboard, no other program should see the keys and no input method learn them, as far as the system allows. The backend stops that by itself as soon as the window or the application
loses the keyboard. It is @racket[#f] where a system has no such thing.}
@item{@racket[capabilities] says which system this backend is, which keyboard rules that system uses, and whether it has a
native menu bar.}]}

@defstruct*[host-capabilities ([os (or/c 'macos 'windows 'linux)]
                               [key-os (or/c 'macosx 'windows 'unix)]
                               [native-menu-bar? boolean?])]{
What a backend is, apart from the procedures it answers. @racket[os] is the system. @racket[key-os] is the keyboard those
rules follow. @racket[native-menu-bar?] is whether the system shows the menu bar itself.}
@defproc[(make-host-capabilities [#:os os (or/c 'macos 'windows 'linux)]
                                 [#:native-menu-bar? native-menu-bar? boolean? (eq? os 'macos)])
         host-capabilities?]{Capabilities for @racket[os]. @racket[key-os] follows from @racket[os]. A native menu bar is the
default only on macOS.}
@defproc[(make-backend [#:name name symbol?]
                       [#:frame-kinds frame-kinds (listof symbol?)]
                       [#:start! start! (-> any)]
                       [#:event-evt event-evt (-> evt?)]
                       [#:pump! pump! (-> (listof host-event?))]
                       [#:open-window open-window (-> window-options? any/c)]
                       [#:window-pixels! window-pixels! (or/c #f (-> any/c exact-positive-integer? exact-positive-integer? (or/c #f (cons/c cpointer? exact-positive-integer?)))) #f]
                       [#:window-present! window-present! (-> any/c frame? (listof rect?) any)]
                       [#:window-size window-size (-> any/c (values real? real?))]
                       [#:window-scale window-scale (-> any/c (and/c real? positive?))]
                       [#:window-set-title! window-set-title! (-> any/c string? any)]
                       [#:window-close! window-close! (-> any/c any)]
                       [#:window-request-frame! window-request-frame! (-> any/c any)]
                       [#:window-set-input-rect! window-set-input-rect! (-> any/c (or/c #f rect?) any)]
                       [#:window-set-input-enabled! window-set-input-enabled! (-> any/c boolean? any)]
                       [#:window-set-menu-bar! window-set-menu-bar! (-> any/c (or/c #f list?) any)]
                       [#:window-attach-accessibility! window-attach-accessibility!
                        (-> any/c (-> accessibility-update?) (or/c #f (-> accessibility-update? any)))]
                       [#:appearance appearance (-> system-look?)]
                       [#:choose-file! choose-file!
                        (-> any/c (or/c 'open 'save 'folder) (or/c #f string?) (or/c #f string?) (or/c #f string?)
                            (listof (list/c string? (listof string?))) boolean? any/c any)]
                       [#:ask-choice! ask-choice!
                        (-> any/c string? (or/c #f string?) (listof string?) (or/c #f exact-nonnegative-integer?)
                            (or/c #f string?) any/c any)]
                       [#:screens screens (-> (listof host-screen?))]
                       [#:window-set-fullscreen! window-set-fullscreen! (-> any/c (or/c #f exact-nonnegative-integer?) any)]
                       [#:window-set-cursor! window-set-cursor! (-> any/c cursor/c any)]
                       [#:window-placement window-placement (-> any/c placement?)]
                       [#:window-to-front! window-to-front! (-> any/c any)]
                       [#:window-begin-drag! window-begin-drag!
                        (-> any/c drag-data? (non-empty-listof drop-action/c) (or/c #f picture?) boolean?)]
                       [#:window-answer-drag! window-answer-drag! (-> any/c (or/c #f drop-action/c) any)]
                       [#:popups popups (or/c #f popup-surfaces?)]
                       [#:window-set-edited! window-set-edited! (or/c #f (-> any/c boolean? any))]
                       [#:window-set-file! window-set-file! (or/c #f (-> any/c (or/c #f string?) any))]
                       [#:window-set-dark! window-set-dark! (-> any/c boolean? any)]
                       [#:window-resize! window-resize! (-> any/c (and/c rational? positive?) (and/c rational? positive?) any)]
                       [#:window-set-secure-input! window-set-secure-input! (or/c #f (-> any/c boolean? any))]
                       [#:services services list?]
                       [#:capabilities capabilities host-capabilities?])
         backend?]{A backend from its fields, each given by the keyword of the same name.}

@defstruct*[popup-surfaces ([room (-> any/c (values real? real?))]
                            [open! (-> any/c rect? real? real? (or/c 'below 'right 'pointer) (or/c 'ltr 'rtl)
                                       (list/c exact-nonnegative-integer? exact-nonnegative-integer?
                                               exact-nonnegative-integer? exact-nonnegative-integer?) any/c)]
                            [place! (-> any/c rect? real? real? (or/c 'below 'right 'pointer) (or/c 'ltr 'rtl)
                                        (list/c exact-nonnegative-integer? exact-nonnegative-integer?
                                                exact-nonnegative-integer? exact-nonnegative-integer?) any)]
                            [position (-> any/c (values real? real?))]
                            [pixels! (or/c #f (-> any/c exact-positive-integer? exact-positive-integer? (or/c #f (cons/c cpointer? exact-positive-integer?))))]
                            [present! (-> any/c frame? (listof rect?) any)]
                            [close! (-> any/c any)])]{Small native windows without a frame, each belonging to a window. They never take the
keyboard. @racket[room] is given a window, and answers the largest that a popup of it may be. @racket[open!] is given a window, an
anchor, a size, a placement and a direction, as @racket[popup-position] takes them, and margins, and answers the popup;
@racket[place!] moves and resizes it. The native window is larger than the popup by the margins, left, top, right and bottom,
which are for its shadow: they count for no place, and the pointer over them is not over the popup. @racket[position] says where it is by now, since on Wayland only the compositor decides. All places are in the
window's points. @racket[pixels!] is as @racket[window-pixels!], and @racket[present!] as @racket[window-present!], with a frame that is transparent at the corners. The pointer
over a popup is reported as the window's, at the place it has there. A window closes its popups, and closing one twice does
nothing.}

@defproc[(make-window-options [title string?] [width (and/c rational? positive?)] [height (and/c rational? positive?)]
                              [#:x x (or/c #f rational?) #f] [#:y y (or/c #f rational?) #f]
                              [#:screen screen (or/c #f exact-nonnegative-integer?) #f] [#:maximized? maximized? boolean? #f]
                              [#:min-width min-width (>=/c 0) 0] [#:min-height min-height (>=/c 0) 0]
                              [#:resizable? resizable? boolean? #t] [#:owner owner any/c #f] [#:modal? modal? boolean? #f]
                              [#:icon icon (or/c #f picture?) #f]) window-options?]{What a backend opens a window from. The names mean what they
do for @racket[open-window] in @racketmodname[rally]; @racket[owner] is a window as the backend knows it.
The driver keeps a modal window's owner from hearing input, and a backend only tells the system, if that has a way.}
@defstruct*[window-options ([title string?] [width (and/c rational? positive?)] [height (and/c rational? positive?)]
                            [x (or/c #f rational?)] [y (or/c #f rational?)] [screen (or/c #f exact-nonnegative-integer?)]
                            [maximized? boolean?] [min-width (>=/c 0)] [min-height (>=/c 0)] [resizable? boolean?]
                            [owner any/c] [modal? boolean?] [icon (or/c #f picture?)])
            #:transparent #:omit-constructor]{Made with @racket[make-window-options].}
@defproc[(window-options-place? [o window-options?]) boolean?]{Whether the program said where: @racket[x], @racket[y] or
@racket[screen]. The system finds a place otherwise.}

@defproc[(host-event? [v any/c]) boolean?]{Whether @racket[v] is one of the events below.}
@deftogether[(@defstruct*[host-pointer ([window any/c] [type (or/c 'pointer-down 'pointer-up 'pointer-move 'pointer-leave)]
                                        [x real?] [y real?] [button (or/c #f 'left 'middle 'right)] [clicks exact-nonnegative-integer?]
                                        [mods (listof (or/c 'shift 'control 'alt 'meta))] [device device/c]
                                        [id exact-nonnegative-integer?] [pressure pressure/c]) #:transparent #:omit-constructor]
              @defproc[(make-host-pointer [window any/c] [type (or/c 'pointer-down 'pointer-up 'pointer-move 'pointer-leave)]
                                          [x real?] [y real?] [#:button button (or/c #f 'left 'middle 'right) #f]
                                          [#:clicks clicks exact-nonnegative-integer? 1] [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                                          [#:device device device/c 'mouse] [#:id id exact-nonnegative-integer? 0]
                                          [#:pressure pressure pressure/c #f]) host-pointer?]
              @defstruct*[host-wheel ([window any/c] [x real?] [y real?] [dx real?] [dy real?] [mods (listof (or/c 'shift 'control 'alt 'meta))]
                                      [phase wheel-phase/c]) #:transparent #:omit-constructor]
              @defproc[(make-host-wheel [window any/c] [x real?] [y real?] [#:dx dx real? 0] [#:dy dy real? 0]
                                        [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]
                                        [#:phase phase wheel-phase/c #f]) host-wheel?]
              @defstruct*[host-gesture ([window any/c] [type gesture-type/c] [x real?] [y real?] [phase gesture-phase/c]
                                        [scale (and/c real? positive?)] [angle real?] [direction swipe-direction/c]
                                        [mods (listof (or/c 'shift 'control 'alt 'meta))]) #:transparent #:omit-constructor]
              @defproc[(make-host-gesture [window any/c] [type gesture-type/c] [x real?] [y real?]
                                          [#:phase phase gesture-phase/c #f] [#:scale scale (and/c real? positive?) 1]
                                          [#:angle angle real? 0] [#:direction direction swipe-direction/c #f]
                                          [#:mods mods (listof (or/c 'shift 'control 'alt 'meta)) '()]) host-gesture?]
              @defstruct*[host-key ([window any/c] [type (or/c 'key-down 'key-up)] [key key/c] [mods (listof (or/c 'shift 'control 'alt 'meta))]
                                    [unshifted (or/c #f char?)])
                          #:transparent]
              @defstruct*[host-text ([window any/c] [type (or/c 'compose 'commit)] [text string?] [start exact-nonnegative-integer?] [length exact-nonnegative-integer?])
                          #:transparent])]{Input. The amounts of a wheel are in steps, as
@racket[wheel-event]'s, a gesture's are as @racket[gesture-event]'s, and a @racket[host-text] is as
@racket[text-event]. A key's @racket[unshifted] is the character it types without Shift, or @racket[#f]. The first three may get more fields, so they are made by keyword and matched by field, as
@racket[pointer-event] is.}
@deftogether[(@defstruct*[host-resize ([window any/c] [w real?] [h real?] [scale (and/c real? positive?)]) #:transparent]
              @defstruct*[host-move ([window any/c]) #:transparent]
              @defstruct*[host-frame ([window any/c]) #:transparent]
              @defstruct*[host-close ([window any/c]) #:transparent]
              @defstruct*[host-focus ([window any/c] [in? boolean?]) #:transparent]
              @defstruct*[host-seen ([window any/c] [seen? boolean?]) #:transparent]
              @defstruct*[host-appearance ([look system-look?]) #:transparent])]{The window has another size or scale; it is
elsewhere, or is maximized or full screen or no longer so, whether or not its size changed; a
frame that was asked for may be drawn; the person wants the window closed, which it is not yet; the keyboard goes to the window
or no longer does; and what the desktop says of looks changed, in any part.}
@deftogether[(@defstruct*[host-menu ([window any/c] [id any/c]) #:transparent]
              @defstruct*[host-accessibility-action ([window any/c] [id exact-integer?] [action symbol?] [arg any/c]) #:transparent]
              @defstruct*[host-file-chosen ([window any/c] [token any/c] [paths (or/c #f (listof string?))]) #:transparent]
              @defstruct*[host-choice-made ([window any/c] [token any/c] [index (or/c #f exact-nonnegative-integer?)]) #:transparent])]{A menu item was
chosen; assistive technology asks an element for an action; and a dialog closed, with @racket[#f] when nothing was chosen.}
@deftogether[(@defstruct*[host-drag-over ([window any/c] [x real?] [y real?] [data (or/c drag-data? 'own)] [actions (non-empty-listof drop-action/c)]
                                          [mods (listof (or/c 'shift 'control 'alt 'meta))]) #:transparent]
              @defstruct*[host-drag-leave ([window any/c]) #:transparent]
              @defstruct*[host-drop ([window any/c] [x real?] [y real?] [data (or/c drag-data? 'own)] [actions (non-empty-listof drop-action/c)]
                                     [mods (listof (or/c 'shift 'control 'alt 'meta))]) #:transparent]
              @defstruct*[host-drag-ended ([window any/c] [action (or/c #f drop-action/c)]) #:transparent])]{A drag the system carries is
over the window, has left it, or was dropped there; and the drag this window handed out is over, with what was done with it. The
@racket[data] is @racket['own] for a drag that a window of this program handed out, whatever window it is over now.}
@deftogether[(@defstruct*[host-popup-moved ([window any/c]) #:transparent]
              @defstruct*[host-popups-dismissed ([window any/c]) #:transparent])]{The system has put a popup of the window elsewhere; and the
person turned to what closes menus, as the window's title bar.}
@defstruct*[host-call ([thunk (-> any)])]{What a service hears from the system unasked, such as a click on a notification: the
driver calls @racket[thunk] on the interface thread.}
@defproc[(backend-service [b backend?] [satisfies? (-> any/c any/c)]) any/c]{The first of the backend's services that
@racket[satisfies?], or @racket[#f].}

@subsection{What a window shows}
@declare-exporting[rally/private/drawing/drawing-backend]

@defstruct*[frame ([backend any/c] [wide exact-positive-integer?] [high exact-positive-integer?]
                   [scale (and/c rational? (>/c 0))] [transparent? boolean?] [kind symbol?]
                   [pointer cpointer?] [stride (or/c #f exact-positive-integer?)] [own any/c])
            #:omit-constructor]{What a root is painted on and @racket[window-present!] puts in a window. It is @racket[wide] by
@racket[high] device pixels, @racket[scale] to a point. A frame of the kind @racket['pixels] has them at @racket[pointer], in rows of
@racket[stride] bytes: four bytes each, blue, green, red and alpha, with the colours multiplied by the alpha. The drawing
backend makes frames, and @racket[own] is for it alone.}

@subsection{Where a window opens}
@defmodule[rally/private/host/native/placement]

This module also provides @racket[placement], @racket[placement->datum] and @racket[datum->placement], which
@racketmodname[rally] describes. It makes no system call: a backend gives the sizes that only it knows.
@defproc[(fit-window [x (or/c #f rational?)] [y (or/c #f rational?)] [width (and/c rational? positive?)]
                     [height (and/c rational? positive?)] [work rect?]
                     [#:frame-width frame-width (>=/c 0) 0] [#:frame-height frame-height (>=/c 0) 0]
                     [#:min-width min-width (>=/c 0) 0] [#:min-height min-height (>=/c 0) 0])
         (values rational? rational? rational? rational?)]{The place and the content's size of a window brought wholly into
@racket[work]. The corner is that of its frame, which adds @racket[frame-width] and @racket[frame-height] to the content.}
@defproc[(placement-screen-index [p placement?] [screens (listof rect?)]) exact-nonnegative-integer?]{Which of the displays'
rectangles is @racket[p]'s: the same one, or else the first.}
@defproc[(centred-in [p placement?] [width (and/c rational? positive?)] [height (and/c rational? positive?)])
         (values (or/c #f rational?) (or/c #f rational?))]{The corner of a window of that size over the middle of the window at
@racket[p], or @racket[#f] twice when that one is maximized, fills its display or has no known place.}

@examples[#:eval host-ev
(define work (rect 0 25 1440 875))
(eval:check (call-with-values (lambda () (fit-window 1400 -50 400 300 work #:frame-height 28)) list) '(1040 25 400 300))]

@subsection{The driver}
@defmodule[rally/private/host/native/driver]

Everything here runs on the @tech{interface thread}, except @racket[native-host-queue!], @racket[native-host-after!], @racket[native-host-call],
@racket[native-host-wait] and @racket[native-host-run!], which any thread may call.
@defproc[(open-native-window [b backend?] [el element?] [#:title title (or/c string? signal?) "Rally"]
                             [#:edited? edited? (or/c boolean? signal?) #f] [#:file file (or/c #f path-string? signal?) #f]
                             [#:width width real? 640]
                             [#:height height real? 480] [#:theme theme (or/c #f theme/c) #f]
                             [#:follow-appearance follow (or/c #f (-> system-look? (or/c #f theme/c))) #f]
                             [#:can-close? can-close? can-close/c (lambda () #t)] [#:on-close on-close (-> any) void]
                             [#:on-activate on-activate (-> boolean? any) void]
                             [#:x x (or/c #f rational?) #f] [#:y y (or/c #f rational?) #f]
                             [#:screen screen (or/c #f exact-nonnegative-integer?) #f]
                             [#:placement placement (or/c #f placement?) #f]
                             [#:min-width min-width (>=/c 0) 0] [#:min-height min-height (>=/c 0) 0]
                             [#:resizable? resizable? boolean? #t]
                             [#:owner owner (or/c #f native-window?) #f] [#:modal? modal? boolean? #f]
                             [#:icon icon (or/c #f picture?) #f]
                             [#:clock clock (or/c #f (-> real?)) current-inexact-milliseconds] [#:by-hand? by-hand? boolean? #f]) native-window?]{Opens a window. The arguments are
those of @racket[open-window] in @racketmodname[rally], and @racket[clock], which @racket[make-root] takes. With @racket[by-hand?] a test turns the window:
the loop does not tell it the time, and its callbacks run in the parameters of whoever turns it.}
@deftogether[(@defproc[(native-window? [v any/c]) boolean?]
              @defproc[(native-window-closed? [w native-window?]) boolean?]
              @defproc[(native-window-root [w native-window?]) root?]
              @defproc[(native-window-handle [w native-window?]) any/c]
              @defproc[(open-windows [b backend?]) (listof native-window?)])]{A window's root, what the backend knows it by, and the
windows of a backend that are open.}
@defthing[can-close/c contract?]{A procedure of no arguments, or of one: @racket[open-window]'s @racket[can-close?].}
@defproc[(native-window-request-close! [w native-window?]) void?]{As @racket[window-request-close!].}
@defproc[(native-window-resize! [w native-window?] [width (or/c #f (and/c rational? positive?))]
                                [height (or/c #f (and/c rational? positive?))]) void?]{As @racket[window-resize!].}
@deftogether[(@defproc[(native-window-close! [w native-window?]) void?]
              @defproc[(native-window-title [w native-window?]) string?]
              @defproc[(native-window-set-title! [w native-window?] [title string?]) void?]
              @defproc[(native-window-render! [w native-window?]) void?])]{Closes a window, without asking @racket[can-close?] or
calling @racket[on-close]; gives its title, and changes it; and draws what changed now, not at the display's next refresh.}
@deftogether[(@defproc[(native-window-placement [w native-window?]) placement?]
              @defproc[(native-window-size [w native-window?]) (values exact-positive-integer? exact-positive-integer?)]
              @defproc[(native-window-active? [w native-window?]) boolean?]
              @defproc[(native-window-to-front! [w native-window?]) void?])]{As @racket[window-placement],
@racket[window-width] with @racket[window-height], @racket[window-active?] and @racket[window-to-front!].}
@defproc[(native-window-frame-times [w native-window?]) (listof real?)]{How many milliseconds each of the last frames took, the
newest first.}
@deftogether[(@defproc[(native-window-backend [w native-window?]) backend?]
              @defproc[(native-window-frame [w native-window?]) (or/c #f frame?)]
              @defproc[(native-window-frames [w native-window?]) exact-nonnegative-integer?]
              @defproc[(native-window-damage [w native-window?]) (listof rect?)]
              @defproc[(native-window-request-frame! [w native-window?]) void?]
              @defproc[(native-window-hear! [w native-window?] [event any/c]) any])]{For the headless host, which is one of these windows: its
backend; what it is drawn on; how many frames it has had, and what the last one drew again; a frame asked for; and an event of the backend's for
@racket[w] taken at once, as a turn of the loop takes it, with what it did as the result.}

@deftogether[(@defproc[(native-host-run! [b backend?] [#:until done? (-> boolean?) (lambda () (null? (open-windows b)))]) void?]
              @defproc[(native-host-step! [b backend?] [#:timeout timeout (or/c #f (>=/c 0)) #f]) void?]
              @defproc[(native-host-wait [b backend?] [start (-> (-> any/c void?) any)]) any/c])]{Runs the loop until
@racket[done?]; runs one turn of it, which waits for something to happen for as many seconds as @racket[timeout], or without end;
and runs it until the procedure that @racket[start] is given is called, whose argument is the result. The last may be used in a
callback, to wait for an answer. Where the loop has a thread of its own, the first and the last wait when another thread calls them.}
@deftogether[(@defproc[(native-host-own-loop! [b backend?]) void?]
              @defproc[(native-host-call [b backend?] [thunk (-> any)]) any])]{Has the loop run on a thread of its own, which starts
when it is first needed; and runs @racket[thunk] on the interface thread, as @racket[call-now].}
@deftogether[(@defproc[(native-host-queue! [b backend?] [thunk (-> any)]) void?]
              @defproc[(native-host-after! [b backend?] [ms (>=/c 0)] [thunk (-> any)]) (-> void?)])]{Has the loop run
@racket[thunk] at its next turn, or @racket[ms] milliseconds from now; the second returns a procedure that cancels it.}
This module also provides @racket[current-event-wrapper], which @racketmodname[rally] describes.
@deftogether[(@defproc[(native-window-choose-file! [w (or/c native-window? backend?)] [mode (or/c 'open 'save 'folder)]
                                                   [on-done (-> (or/c #f (listof string?)) any)]
                                                   [#:title title (or/c #f string?) #f]
                                                   [#:directory directory (or/c #f path-string?) #f]
                                                   [#:name name (or/c #f string?) #f]
                                                   [#:filters filters (listof (list/c string? (listof string?))) '()]
                                                   [#:multiple? multiple? boolean? #f]
                                                   [#:add-ending? add-ending? boolean? #t]) void?]
              @defproc[(native-window-ask-choice! [w (or/c native-window? backend?)] [message string?] [buttons (listof string?)]
                                                  [on-done (-> (or/c #f exact-nonnegative-integer?) any)]
                                                  [#:title title (or/c #f string?) #f] [#:detail detail (or/c #f string?) #f]
                                                  [#:default default (or/c #f exact-nonnegative-integer?) #f]) (-> any)])]{The system's dialogs, over a window,
or over none when a backend is given. @racket[on-done] gets the answer, or @racket[#f] when there is none. The second gives a procedure that takes the alert
away, if nobody has answered it yet.
@racket[add-ending?] is whether the system's own dialog may add an ending to a name that has none.}
@defproc[(native-host-services [b backend?] [start? boolean?]) list?]{The backend's services, once its window system has started;
before that there are none. With @racket[start?] it is started first.}
@defproc[(native-host-callback [proc procedure?]) procedure?]{A procedure that calls @racket[proc] as an event of the program's, in
the parameters of now: what a service does with a procedure it was given.}
@defproc[(native-clipboard [b backend?]) clipboard?]{The system's clipboard, whose answers come on the interface thread.}
@deftogether[(@defproc[(native-set-clipboard-text! [b backend?] [text string?]) void?]
              @defproc[(native-screens [b backend?]) (listof host-screen?)])]{}
@defproc[(native-system-look [b backend?]) system-look?]{What the desktop says of looks, read from a signal, so a
@racket[computed] signal that asks follows it.}
@defproc[(native-request-clipboard-text [b backend?] [on-text (-> (or/c #f string?) any)]) void?]{Asks for the
clipboard's text without waiting for it: @racket[on-text] is called once with the text, or @racket[#f] when the clipboard
holds none, at once or later from the host's loop. A paste uses it.}

@subsection[#:tag "three-backends"]{The backends for macOS, Linux and Windows}

What each system's backend is made with, what it needs, and where it does less than another. Its modules load only on its
own system, when the host is chosen, so they have no entries here: a program gets them through
@racketmodname[rally], and its @racket[current-host] says which one it has.

@tabular[#:style 'boxed #:sep @hspace[2] #:row-properties '(bottom-border ())
(list (list @bold{} @bold{macOS} @bold{Linux} @bold{Windows})
      (list "Host" @racket['cocoa] @racket['gtk] @racket['win32])
      (list "Made with" "AppKit" "GTK 4, on Wayland or X11" "user32 and gdi32")
      (list "Menu bar" "the system's own" "drawn by Rally" "drawn by Rally")
      (list "File dialogs and alerts" "sheets on the window" "GTK's" "Windows' own")
      (list "Input methods" "in the text" "in the text" "in the text")
      (list "Accessibility" "VoiceOver, by Rally's own bridge" "AT-SPI, by AccessKit" "UI Automation, by AccessKit"))]

@bold{macOS.} It needs nothing that is not part of the system.

@bold{Linux.} It needs GTK 4.10 or later. Scales such as 125% are exact from GTK 4.12; before that, the desktop scales a picture
drawn at a whole number. The desktop decides where a window goes: Rally can ask for no position and is told none. GTK does not
say what panels cover, so the @racket[work] area of a @racket[host-screen] is the whole display. Light and dark come from the desktop's
settings portal, and without one the mode is light. GTK 4 cannot share a process with GTK 3, which
@tt{racket/gui} uses.

@bold{Windows.} It is for Windows 10 and 11. A window's scale follows the display it is on.
A window has an icon of its own there, given as @racket[#:icon].

On Linux and Windows a screen reader needs the AccessKit library, which installing Rally brings (@secref["accesskit"]). Without it the program runs as usual, and @racket[accesskit-available?] says
what is missing.

With @envvar{RALLY_NO_ACTIVATE} set to @tt{1}, a program on macOS or Windows opens its windows without taking the keyboard from the
one in front. They still come up over it. It is for tests.

While the edge of a window is dragged or a native menu is open, macOS and Windows run a loop of their own, and Rally keeps
timers and threads running inside it, by a way that Racket does not document. With @envvar{RALLY_NO_TURNS} set to @tt{1} it does
not: they stand still until the person lets go, and the content keeps its last frame. Set it when a program fails in such a moment,
and report that.

On Linux GTK puts Rally's drawn picture into the window with Cairo, since its other ways load OpenGL or Vulkan for that and take more memory. The environment
variable @envvar{GSK_RENDERER}, set before the program starts, chooses another. Without it Rally also tells GTK not to load OpenGL at all.

@subsection{The checks between Rally's own modules}

Every name of a public module is under contract, so a program's call is checked. Rally's own modules call each other without, but where a value goes on to native code or
comes from outside the program. To look for a mistake inside Rally, or to test a change to it, compile Rally with the environment variable @envvar{RALLY_CHECKS} set to @tt{on}, in a copy of
its own: then its modules check each other too. What is compiled does not say which way it was, so a copy is compiled and run the same way each time. Rally's tests run so once for each release.

@subsection{The test backend}
@defmodule[rally/private/host/native/test-backend]

A backend whose windows are only records. It shows that the driver needs nothing more than the interface, and lets a test play
the part of the system. This module also provides @racket[current-file-choice] and @racket[current-choice-answer], which
@racketmodname[rally] describes.
@defproc[(test-backend? [v any/c]) boolean?]{Whether @racket[v] is a backend that @racket[make-test-backend] made.}
@defproc[(test-backend-control [b backend?]) procedure?]{The @racket[_control] that @racket[make-test-backend] gave with @racket[b].}
@defproc[(new-test-backend) (values backend? procedure?)]{As @racket[make-test-backend] without arguments. It has no keywords, so a program that
gets it by @racket[dynamic-require] does not load what expands them.}
@defproc[(make-test-backend [#:scale scale (and/c real? positive?) 1] [#:appearance appearance system-look? (make-system-look)]
                            [#:accessibility? accessibility? boolean? #t]
                            [#:screens screens (listof host-screen?) (list (host-screen 0 0 1440 900 scale (rect 0 0 1440 900)))]
                            [#:popups? popups? boolean? #f]
                            [#:edited-mark? edited-mark? boolean? #f]
                            [#:secure-input! secure-input! (or/c #f (-> any/c boolean? any)) #f]
                            [#:services services list? _in-memory]
                            [#:os os (or/c 'macos 'windows 'linux)]
                            [#:native-menu-bar? native-menu-bar? boolean? #f])
         (values backend? procedure?)]{A backend, and a procedure @racket[_control] for the test. @racket[os] is the system it
stands in for, this machine's by default. @racket[native-menu-bar?] is whether it has a native menu bar; by default it has none,
so a drawn bar is used. The control takes one of these, with a
@racket[_window] as the backend knows it:
@itemlist[
@item{@racket['post!] and an event: queues it.}
@item{@racket['windows]: the open windows, the oldest first.}
@item{@racket['resize!], a window, a width, a height and perhaps a scale: the person resizes it.}
@item{@racket['close!] and a window: the person closes it.}
@item{@racket['appearance!] and a @racket[system-look]: the desktop changes.}
@item{@racket['move!], a window, x, y and perhaps a display's index, and @racket['maximize!], a window and whether it is: the
person does so.}
@item{@racket['front]: the window opened or brought to the front last.}
@item{@racket['options] and a window: the @racket[window-options] it was opened with.}
@item{@racket['edited?] or @racket['file], and a window: whether it shows that it has unsaved changes, when
@racket[edited-mark?] is true; and its file.}
@item{@racket['popups] and a window: its open popups, the oldest first, when @racket[popups?] is true. @racket['popup-place] and one
of them: its x, y, width and height, in the window's points. @racket['presents] takes a popup too.}
@item{@racket['title], @racket['cursor], @racket['presents], @racket['accessibility] or @racket['fullscreen], and a window: its
title; the pointer's shape over it; the last
frames shown, each a list of the frame and the rectangles that changed, the newest first; the last accessibility updates; and the
index of the display it fills, or @racket[#f].}
@item{@racket['dragged-out]: the last drag handed to the system, a list of the window, the data, the actions and the picture, or
@racket[#f]; and @racket['drag-answer] and a window: what a drop over it would do.}]

@racket[services] is what else the system offers, as in a @racket[backend]. By default there is one of each kind that keeps
what it is given in memory.}

@examples[#:eval host-ev
(define-values (b control) (make-test-backend))
(define presses (signal 0))
(define w (open-native-window b (column (button "Press" #:width 80 #:action (lambda () (signal-update! presses add1))))
                              #:width 200 #:height 60 #:theme light-theme))
(define window (car (control 'windows)))
(define (settle) (native-host-step! b #:timeout 0) (native-host-step! b #:timeout 0))
(settle)
(control 'post! (make-host-pointer window 'pointer-down 20 10 #:button 'left))
(control 'post! (make-host-pointer window 'pointer-up 20 10 #:button 'left))
(settle)
(signal-ref presses)
(length (control 'presents window))]

@subsection{Accessibility sessions}
@defmodule[rally/private/runtime/accessibility-bridge]

A bridge to a system's assistive technology is a procedure that takes updates. A session gives it the whole tree first, and after
each frame only what changed.
@deftogether[(@defproc[(attach-accessibility! [r root?] [bridge (-> accessibility-update? any)] [#:start? start? boolean? #t]
                                              [#:later? later? (-> any/c) (lambda () #f)]) accessibility-session?]
              @defproc[(accessibility-session-start! [s accessibility-session?]) void?]
              @defproc[(detach-accessibility! [s accessibility-session?]) void?]
              @defproc[(accessibility-session? [v any/c]) boolean?])]{Starts and ends a session. With
@racket[#:start?] @racket[#f] nothing is made or sent until @racket[accessibility-session-start!], which sends the whole tree, so that a
window that no screen reader asks costs nothing. Called again, it does nothing.

After a frame in which the tree changed, @racket[later?] is asked whether that may be told once the frame is on the screen, so that nobody waits for it to
see what they typed. A frame that moves the focus, or opens or closes a menu or another overlay, tells at once and does not ask. If @racket[later?] says yes, whoever started the session calls @racket[accessibility-session-tell!] then. The next frame tells it otherwise.}
@deftogether[(@defproc[(accessibility-session-owes? [s accessibility-session?]) boolean?]
              @defproc[(accessibility-session-tell! [s accessibility-session?]) void?])]{Whether something waits to be told, as @racket[#:later?]
lets it, and tells it. With nothing to tell it does nothing.}
@defstruct*[accessibility-update ([nodes (listof accessibility-node?)] [removed (listof exact-positive-integer?)]
                                  [focus (or/c #f exact-positive-integer?)] [root exact-positive-integer?]
                                  [announcements (listof (cons/c (or/c 'polite 'assertive 'left) string?))]
                                  [live (-> exact-positive-integer? (or/c #f accessibility-node?))]) #:transparent]{The nodes that
are new or changed, whose children are ids here; the ids of those that are gone; the ids of the node with the focus and of the
window; and what to say aloud, for a system that is told so: in turn, at once, or, with @racket['left], what is wrong with the field that the focus just
left, for a screen reader that doesn't say it by itself. @racket[live] gives a node as it was built, for one that asks for more
than an update has, such as where a character is. It is good until the next update.}
@defproc[(accessibility-node-says [n accessibility-node?]) (or/c #f string?)]{What a node whose changes are announced says: its value or its name.}
@defproc[(window-node [r root?]) accessibility-node?]{The whole tree as it is now, open menus and other overlays included.}
@defproc[(accessibility-session-node [s accessibility-session?] [id exact-positive-integer?]) (or/c #f accessibility-node?)]{The
node as last sent.}
@defproc[(accessibility-action! [s accessibility-session?] [id exact-positive-integer?] [action symbol?] [arg any/c #f])
         boolean?]{Runs an action of a node as input would. The result is @racket[#f] when the node has no such action.}

@examples[#:eval host-ev
(define count (signal 0))
(define r (make-root (column (text (signal-map number->string count))
                             (button "Add" #:action (lambda () (signal-update! count add1))))
                     #:width 200 #:height 80 #:theme light-theme))
(void (root-frame! r))
(define updates '())
(define session (attach-accessibility! r (lambda (u) (set! updates (cons u updates)))))
(define (names u) (map accessibility-node-name (accessibility-update-nodes u)))
(names (car updates))
(define add (accessibility-node-id (findf (lambda (n) (equal? (accessibility-node-name n) "Add"))
                                          (accessibility-update-nodes (car updates)))))
(accessibility-action! session add 'press)
(void (root-frame! r))
(names (car updates))]

@subsection[#:tag "accesskit"]{AccessKit}
@defmodule[rally/private/host/native/accesskit]

The bridge on Linux and Windows. It hands each update to @hyperlink["https://accesskit.dev"]{AccessKit}, through the library in
@filepath{native/rally-accesskit}: the one that @exec{cargo build --release} makes there, else the package that installing Rally
brings, already built. macOS has a bridge of its own.
@defproc[(accesskit-available?) (or/c #t string?)]{@racket[#t], or why it cannot be used, such as that the library is not built.}
@defproc[(make-accesskit-adapter [post-action! (-> exact-integer? symbol? any/c any)] [#:on-asked on-asked (-> any) void]
                                 [#:toolkit toolkit string? "Rally"]
                                 [#:window-name window-name (-> (or/c #f string?)) (lambda () #f)]
                                 [#:hwnd hwnd (or/c #f cpointer?) #f]
                                 [#:wake-message wake-message exact-nonnegative-integer? 0])
         (values procedure? evt? (-> void?) any/c)]{The results are the procedure that takes updates; an event that is ready when
assistive technology asked for something; a procedure that then calls @racket[post-action!] with a node's id, an action and its
argument for each such request; and the adapter, for the two functions below. That third procedure also calls @racket[on-asked] when
assistive technology asks for the tree and no update has come yet: the first update has to be the whole tree. @racket[window-name] names a window whose root
element has no name. On Windows, give the window's handle before the window is shown; the event is never ready there, and AccessKit
posts @racket[wake-message] to the window instead.}
@deftogether[(@defproc[(accesskit-set-window-focused! [adapter any/c] [focused? boolean?]) void?]
              @defproc[(accesskit-close! [adapter any/c]) void?])]{Says whether the window has the keyboard, and frees the adapter.}
@deftogether[(@defproc[(update->json [u accessibility-update?] [full? boolean? #f] [#:window-name window-name (or/c #f string?) #f]
                                    [#:announcer slot (integer-in 0 1) 0]
                                    [#:texts texts texts? (make-texts)]
                                    [#:whole? whole? any/c #t]
                                    [#:sets sets sets? (make-sets)])
                       jsexpr?]
              @defproc[(role->accesskit [role symbol?]) string?]
              @defproc[(action-argument [request jsexpr?] [texts texts?]) any/c])]{The translation, for tests: an
update as AccessKit's; a role's name there, which is @racket["unknown"] for a role it has none for; and the argument in a request.
What was sent of each text is remembered in @racket[texts], from @filepath{host/native/accesskit-text.rkt}, so that a place in one means the
same later. @racket[sets], from @filepath{host/native/accesskit-sets.rkt}, remembers in the same way how many there are of each row's kind,
and which rows of a tree are in which. @racket[whole?] is whether somebody listens: then a text is sent beyond the rows in view.

What live nodes say is told one way on every system: not by marking them live, since AccessKit's
adapters announce only a changed name, but through two nodes of the window's own, of which @racket[slot] says which
speaks. A node's description is its own, or else what the elements that describe it say, since AT-SPI does not follow
that relation.}

@examples[#:eval host-ev
(role->accesskit 'checkbox)
(hash-keys (update->json (car updates)) #t)]

@subsection{Callbacks from the system}
@defmodule[rally/private/host/native/callback]

A system calls a callback on its own stack, which no Racket exception may leave. A backend makes every callback with these: one
that raises is logged, to the @racket['rally] topic, and answers with a default. A callback must not block.
@defstruct*[callback-type ([ctype ctype?] [default any/c])]{A C function type, and the answer when a callback of it raises.}
@defproc[(foreign-callback [proc procedure?] [type callback-type?]) cpointer?]{A pointer to a C function that calls
@racket[proc]. Keep it for as long as the system may call it.}
@defform[(guarded default body ...+)]{The value of the last @racket[body], or @racket[default] when one raises: for callbacks that
are made in another way, such as an Objective-C method.}

@examples[#:eval host-ev
(define int->int (_fun _int -> _int))
(define twice (foreign-callback (lambda (n) (* 2 n)) (callback-type int->int -1)))
((cast twice _fpointer int->int) 21)
(guarded 'default (error "not seen by the system"))]

@subsection{@racketidfont{rally/private/tree/signal}: what is not public}
@defmodule[rally/private/tree/signal]

@defproc[(run-posted-signals!) void?]{Makes the changes @racket[signal-post!] has queued.}

@defthing[signals-posted-evt evt?]{Ready while something is posted, for a loop that waits with @racket[sync].}

@defproc[(set-signal-wake! [wake (-> any)]) void?]{Has @racket[wake] called, on the posting thread,
whenever something is posted.}

@defproc[(keep-reading [thunk (-> any)]) (-> any)]{For a host, inside a @racket[computed] signal's procedure: @racket[thunk], as a
procedure that may run in another parameterization, such as that of the code that opened a window. The signal still follows what it reads.}

@subsection{@racketidfont{rally/private/tree/element-author}: what is not public}
@defmodule[rally/private/tree/element-author]

@defproc[(element-types) (listof element-type?)]{See @racket[element-type?].}

@defproc[(element-type-source [t element-type?]) any/c]{See @racket[element-type?].}

@defparam[check-bound-values? check? any/c]{Whether a bound signal's later values are checked against
the property's contract. A value that fails is reported and the last good one stays.}

@subsection{@racketidfont{rally/private/drawing/system-look}: what is not public}
@defmodule[rally/private/drawing/system-look]

@defthing[usual-text-size real?]{For a backend: how many pixels high ordinary text is at a @racket[text-scale] of 1.}

@defproc[(unit-rgb->hex [red real?] [green real?] [blue real?]) string?]{For a backend: an accent from its parts, each between 0
and 1.}

@subsection{@racketidfont{rally/private/mechanisms/layout}: what is not public}
@defmodule[rally/private/mechanisms/layout]

@defproc[(layouts-run) exact-nonnegative-integer?]{How many elements have been laid out since the program began, for a tool that
counts what a frame does.}
@defproc[(natural-size [el element?]) size?]{@racket[intrinsic-size] as if @racket[el] were visible: for a container that hides
a child it has no room for, and has to know when there is room again.}
@defproc[(size-under [el element?] [constraints constraints?]) (or/c #f size?)]{The size that @racket[layout-child!] would answer, with
nothing laid out or moved for it: for a container that has to know how its content would fit in another room than it is to have. @racket[#f]
when only a layout can tell, since a program's own type has to be asked.}
@defproc[(overflowing-elements [el (or/c #f element?) #f]) list?]{The elements of every tree that have children past
their edge, each in a pair with the list of those children: with @racket[el], only it and what is in it. One whose type always cuts its children off is not among them.}

@subsection{@racketidfont{rally/private/mechanisms/menu-bar}: what is not public}
@defmodule[rally/private/mechanisms/menu-bar]

A bar holds actions, and a host shows commands: what each action is now.

@defproc[(press->string [press any/c] [#:os os (or/c 'macosx 'windows 'unix) (current-key-os)])
         string?]{A click that runs a @racket[command], as its @racket[#:press] has it, in the words that a
@racket[hint-line] uses: @racket['(meta click)] is Ctrl+Click on Windows.}

@defproc[(menu-command [label string?] [action (-> any)]
                       [#:shortcut shortcut (or/c #f pair? (listof pair?)) #f]
                       [#:enabled? enabled? any/c #t] [#:checked? checked? any/c #f]
                       [#:checkable? checkable? any/c #f] [#:icon icon (or/c #f icon-name?) #f])
         menu-command*?]{@racket[shortcut] lists modifiers and a key in Mod terms:
@racket['(meta #\o)] is Command-O on macOS and Control-O elsewhere. A list of these, as
@racket['((meta #\+) (meta #\=))], gives the command several keys: a menu shows the first, and each runs it. A command that is on or off is
@racket[checkable?], so that it is a check item while it is off too; a checked one is checkable. Every menu
shows @racket[icon], also the system's own menu bars on macOS and Windows.}
@defproc[(menu-bar-with-application [bar menu-bar?] [settings (or/c #f action?)] [about (or/c #f action?)] [own-menu? boolean?])
         menu-bar?]{@racket[bar] with the application's Settings and About where the system expects them. With @racket[own-menu?] the
system shows them in a menu of the application's, and @racket[bar] is without them. Otherwise each stays where @racket[bar] has it,
or else Settings ends the first menu and About is in a Help menu at the end.}

@defproc[(menu-command-shortcut [c menu-command*?]) (or/c #f pair?)]{The shortcut a menu shows: the first.}
@defproc[(menu-command-single-key [c menu-command*?]) (or/c #f pair?)]{The first that is one key and no sequence, for a menu bar of the system's that knows none.}
@defproc[(menu-bar-command-for [bar menu-bar*?] [key (or/c char? symbol?)] [mods (listof symbol?)]
                               [#:os os (or/c 'macosx 'windows 'unix) (current-key-os)] [#:hidden? hidden? any/c #f])
         (or/c #f menu-command*? more-keys?)]{The enabled command that a key-down of @racket[key] with @racket[mods] runs. A key that one
command shows is that command's, also where another has it among its further keys. With @racket[hidden?], only a command
whose menu does not show the key, for a host whose own menu bar hears the keys it shows. A character without a modifier is
text, and runs nothing. A value for which @racket[more-keys?] is true says that the key begins a sequence of a command's.}
@deftogether[(@defproc[(shortcut-key [shortcut pair?]) key/c]
              @defproc[(shortcut-mods [shortcut pair?]) (listof symbol?)])]{The key and the modifiers of a shortcut.}

@defproc[(menu-label-mnemonic-index [label string?]) (or/c #f exact-nonnegative-integer?)]{Where the marked letter is in a label as it is shown.}

@defproc[(bar-items-commands [items (listof menu-entry?)]) (listof menu-command*?)]{Every command among
@racket[items], those inside enabled submenus too, in order: how a host finds the command a shortcut runs.}

@defproc[(bar-items-flat [items (listof menu-entry?)]) (listof menu-entry?)]{@racket[items] with each enabled
submenu's own items in its place, between separators, for a host that cannot show a submenu.}

@defproc[(menu-bar-commands [bar menu-bar*?]) menu-bar*?]{The bar with each action as the command it
is now, for a host. Read inside a @racket[computed] signal, it follows the actions'
@racket[enabled?] signals.}

@defproc[(action->command [a action?]) menu-command*?]{}

@deftogether[(@defproc[(menu-command-ready? [c menu-command*?] [edits edits/c]) boolean?]
              @defproc[(menu-bar-ready [bar menu-bar*?] [edits edits/c]) menu-bar*?])]{Whether a command has anything to
do where the elements take @racket[edits], and a bar of commands with each enabled when it has.}

@deftogether[(@defproc[(menu-command-on [c menu-command*?] [edits edits/c]) (or/c boolean? off-because?)]
              @defproc[(menu-command*-enabled? [c menu-command*?]) boolean?]
              @defproc[(submenu*-enabled? [s submenu*?]) boolean?]
              @defproc[(menu-entry-off-because [entry any/c]) (or/c #f off-because?)]
              @defproc[(menu-bar-off-because-for [bar menu-bar*?] [key (or/c char? symbol?)] [mods (listof symbol?)] [#:os os (or/c 'macosx 'unix 'windows) (current-os)]) (or/c #f off-because?)])]{
The first says whether a command is on now, with why not where it says so, as @racket[action-off-because] does. The two after it say only whether an entry is on, and @racket[menu-entry-off-because] only why it is off.
@racket[menu-bar-off-because-for] is for a key that no enabled command took: why the command with that shortcut is off.}

@defproc[(menu-command-check [c menu-command*?]) (or/c #f 'off 'on)]{@racket[#f] for a plain command.}

@deftogether[(@defstruct*[menu-bar* ([menus (listof bar-menu*?)]) #:transparent]
              @defstruct*[bar-menu* ([label string?] [items (listof menu-entry?)]) #:transparent]
              @defstruct*[menu-command* ([label string?] [action (-> any)] [shortcuts (listof pair?)]
                                         [on (or/c boolean? off-because?)] [checked? boolean?] [checkable? boolean?]
                                         [icon (or/c #f icon-name?)]) #:transparent]
              @defstruct*[submenu* ([label string?] [items list?] [on (or/c boolean? off-because?)]) #:transparent])]{What
@racket[menu-bar], @racket[bar-menu] and @racket[menu-command] make, for a host that shows it.}

@defproc[(menu-label-mnemonic [label string?]) (or/c #f char?)]{The marked letter, in lower case.}

@defproc[(assign-mnemonics [labels (listof string?)]) (listof (or/c #f char?))]{One distinct
letter per label: the marked one, else the first letter of a word not yet taken, else any other.}

@subsection{@racketidfont{rally/private/windows/window}: what is not public}
@defmodule[rally/private/windows/window]

@defproc[(root-window-title [r root?]) (or/c #f string?)]{The title of the window whose root is @racket[r], or @racket[#f] when no window has it.}
@deftogether[(@defproc[(all-windows) (listof native-window?)]
              @defproc[(front-window) (or/c #f native-window?)])]{The open windows; and the one the person used last, or the oldest that
is open.}
@defproc[(set-application-actions! [settings (or/c #f action?)] [about (or/c #f action?)]) any]{What the menu bar shows as the
application's Settings and About. @racket[run-application] calls it.}

@defproc[(current-host) (or/c 'cocoa 'gtk 'win32 'headless)]{}

@defparam[current-event-wrapper wrap (-> (-> any) any)]{How each event, timer and @racket[call-soon] thunk runs: as
@racket[(wrap thunk)], where @racket[wrap] must call @racket[thunk]. It lets an application set up what its own code
needs around everything the host calls. As with any parameter, a window has the value from where it was opened.}
@defform[(set-event-wrapper! wrap)]{Gone: a syntax error that names @racket[current-event-wrapper].}

@subsection{@racketidfont{rally/private/tree/drag}: what is not public}
@defmodule[rally/private/tree/drag]

@defproc[(drag-data-clip [d drag-data?]) clip?]{For a host: the @tech{clip} that is at hand, to give to another application.}
@defproc[(arriving-drag-data [#:text text (or/c #f string?)] [#:files files (listof path-string?)] [#:forms forms (listof clip-form/c)]
                             [#:read read (-> (listof clip-form/c) (or/c #f path-string?) (-> (or/c #f clip-form/c) any/c any) any)])
         drag-data?]{For a host: a drag of another application's. The text and the files have been read, @racket[forms] is all it
has, and @racket[read] does what @racket[request-drag-data] says, given the forms wanted, the folder and what to call.}
@defproc[(drop-target-within [t drop-target?] [area (-> real? real? (or/c #f rect?))]) drop-target?]{The same target, which scrolls: a drag
held near the edge of the rectangle that @racket[area] gives for a place, in the element's own coordinates, scrolls the element there. Where
that scrolls nothing, or @racket[area] gives @racket[#f], the element's own edges count, and then those of what is round it.}
@defproc[(drop-target-area [t drop-target?]) procedure?]{The @racket[area] of @racket[drop-target-within].}

@subsection{@racketidfont{rally/private/tree/clipboard}: what is not public}
@defmodule[rally/private/tree/clipboard]

@defproc[(set-system-clipboard! [c clipboard?]) void?]{For a host: what @racket[current-clipboard] is at first uses
@racket[c] from now on. Each host has a @racket[clipboard] for its system as a host service.}

@subsection{@racketidfont{rally/private/drawing/paint}: what is not public}
@defmodule[rally/private/drawing/paint]

@defproc[(resolve-roles [v (or/c gradient? shadow? (listof shadow?))] [role->color (-> symbol? color/c)])
         (or/c gradient? shadow? (listof shadow?))]{The same with each role replaced by what @racket[role->color] gives.}
@defproc[(shadow-reach [shadows (listof shadow?)]) (values (>=/c 0) (>=/c 0) (>=/c 0) (>=/c 0))]{How far they show to the left
of, above, to the right of and below what throws them.}
@defstruct*[pen ([cap cap/c] [join join/c] [miter-limit (>=/c 1)] [dash (or/c #f dash/c)] [offset rational?])]{How a stroke's ends and corners are
drawn, and its dashes, in a recorded operation. @racket[stroke-path!]'s keywords say the same.}
@deftogether[(@defthing[cap/c flat-contract?] @defthing[join/c flat-contract?] @defthing[dash/c flat-contract?])]{What those keywords take.}
@defthing[blend-modes (listof symbol?)]{What @racket[call-with-blend] takes, in the order in which the drawing library has them.}
@deftogether[(@defproc[(sweep-gradient? [v any/c]) boolean?]
              @defproc[(sweep-gradient-center [g sweep-gradient?]) (cons/c rational? rational?)]
              @defproc[(sweep-gradient-rotation [g sweep-gradient?]) rational?]
              @defproc[(gradient-mix [g gradient?]) (or/c 'rgb 'oklab)])]{What a @racket[sweep-gradient] was made from, and how a gradient mixes its colours.}

@subsection{@racketidfont{rally/private/runtime/root}: what is not public}
@defmodule[rally/private/runtime/root]

@defproc[(root-set-drag-out! [r root?] [take (-> drag? any/c)]) void?]{See @racket[root-drag-ended!].}

@defproc[(root-explain! [r root?] [el element?] [why off-because?] [#:anchor anchor (or/c rect? (-> rect?)) (lambda () (element-absolute-bounds el))] [#:placement placement (or/c 'below 'right 'pointer) 'below]
                        [#:focus? focus? any/c #t] [#:before-offer before-offer (-> any) void]) void?]{Says at once why something is off (@secref["why-off"]): as a tooltip, or in a panel with a button when
@racket[why] has an offer. @racket[el] is what it is said of, and @racket[anchor] gives where. The panel takes the focus unless @racket[focus?] is @racket[#f]. @racket[before-offer] is called before the step is taken, as to close a menu.}
@deftogether[(@defproc[(root-explain-element! [r root?] [el element?]) boolean?]
              @defproc[(root-explain-here! [r root?] [why off-because?]) void?]
              @defproc[(root-note-off! [r root?] [el element?] [why (or/c #f off-because?)] [where rect?]) void?])]{
The first says why @racket[el] itself is off, and gives @racket[#f] when it gives no reason. The second is for what is not shown, such as a shortcut's command: it is said at the caret, and the focus stays. The third is told when the keyboard
comes to a part of @racket[el], as a menu's row: a reason shows after the delay of a tooltip, and @racket[#f] takes away what was said.}

@defproc[(root-accessibility-dirty? [r root?]) boolean?]{See @racket[root-accessibility-changed!].}

@defproc[(set-root-accessibility-dirty?! [r root?] [dirty? boolean?]) void?]{See @racket[root-accessibility-changed!].}

@defproc[(all-roots) (listof root?)]{Every root that has not been closed, in no order. For tools that look at a whole program.}

@deftogether[(@defproc[(root-set-menus! [r root?] [menus any/c]) void?]
              @defproc[(root-menus [r root?]) any/c])]{What makes a menu of a list of entries, for @racket[#:context-menu] and for what
opens a menu of its own. A window's root has it, and so have those of @racketmodname[rally/test] and @racketmodname[rally/element].}

@defproc[(element-may-move? [el element?]) boolean?]{Whether @racket[el] is in a root with a clock. Without one nothing moves.}

@defproc[(element-shown-bounds [el element?]) rect?]{Where @racket[el] shows, in the window's coordinates: its bounds, through every
effect that moves it.}
@defproc[(element-sight [el element?]) rect?]{What the ancestors that clip their children, such as a scroll area, leave in sight of @racket[el], in its own coordinates and by the last layout. All of
it while an effect draws @racket[el], or what it is in, elsewhere than there.}
@defproc[(element-watch-sight! [el element?] [proc (or/c #f (-> any))]) void?]{Has @racket[proc] called in each frame that @racket[el] is shown in, after the layout and before the paint, or no longer with
@racket[#f]. It is for a painter that draws only what is in sight: a scroll moves what an element drew without calling its painter, so @racket[proc] compares @racket[(element-sight el)] with what was
drawn, and invalidates @racket[el] when more is needed.}

@defproc[(root-set-backdrops! [r root?] [names (listof symbol?)] [show! (-> list? any)]) void?]{For a host whose system can lay glass
behind a window: the materials it has, and the procedure that is told which show, and where.}

@defproc[(root-current-theme [r root?]) theme?]{The theme the tree is shown in now.}
@deftogether[(@defproc[(set-root-theme-maker! [r root?] [make (or/c #f (-> (or/c #f theme/c)))]) void?]
              @defproc[(root-renew-theme! [r root?] [was theme?]) void?])]{For live reload: @racket[make] gives the root's theme
anew. @racket[root-renew-theme!] asks for it, or for what a procedure given as the theme gives, and shows the tree in it unless
it looks the same as @racket[was].}
@defproc[(root-watch! [r root?] [watcher (or/c #f window-watcher?)]) void?]{Has @racket[watcher] told of what goes on in the
window, for a tool such as @secref["inspector"]. A root has one at a time; @racket[#f] takes it away.}
@defstruct*[window-watcher ([on-event (-> event? (or/c #f element?) (-> any/c any))] [on-frame (-> frame-work? any)]
                            [on-pointer (-> symbol? real? real? any/c)] [paint (-> any/c any)] [on-close (-> any)])]{None of the
procedures may change the tree. @racket[on-event] is called as an event goes to an element, or with @racket[#f] for a key that a
hook took. What it gives is called with the element that took the event, @racket[#t] for the hook, or @racket[#f].
@racket[on-pointer] is given the kind of a pointer event and its place before the window is, which does not get it when the answer is
true. @racket[paint] draws over the finished window, in each part that is drawn. @racket[on-close] is called once the root is closed.}
@defstruct*[frame-work ([ms real?] [layouts exact-nonnegative-integer?] [paints exact-nonnegative-integer?] [damage (listof rect?)])]{A
frame: how long it took to lay out and paint, how many layouts and painters ran in the whole program meanwhile, and where it drew.}
@defproc[(root-damage! [r root?] [where rect?]) void?]{Draws @racket[where], in the window's coordinates, again in the next frame.}
@defproc[(set-root-made-hook! [hook (or/c #f (-> root? any))]) void?]{Calls @racket[hook] with each root that is made from now on.}

