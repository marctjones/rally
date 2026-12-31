;; Rally's public surface (rally #29): the table rally-tools/surface.rkt applies. See that file for the commands.
;;
;; facades   the modules a program requires: (name file what-for)
;; names     every public name, under the module of Rally's own that exports it: (module ((facade ...) name ...) ...). What a module
;;           exports and this does not list is internal (`racket rally-tools/surface.rkt unlisted` prints it), so a new name becomes
;;           public only when it is written here (#460).
;; stable    the names that Rally promises not to break (#699), by area: (area facade name-or-(name option ...) ...). A name that isn't
;;           here may change. docs/DESIGN.md 13.2 has the promise, and how a name comes in or goes out. After a change here run
;;           `racket rally-tools/stable.rkt record`.
;; stable-options   the options that a stable constructor of an element has beside its own.
;; renames   (module name new-name): the name the public modules give it.
;; gone      names a public module no longer has, and what to write instead: (facade name instead). A program that uses
;;           one gets that as its error, until the entry is taken out here.
;; shadows-racket-base   public names that racket/base also has, each allowed here on purpose.
((facades
  (rally "rally/main.rkt" "an application: signals, actions, layout, controls and views, menus, data, windows, themes")
  (rally/grid "rally/grid.rkt" "a program with a grid: cells, their styles and borders, selection, and tables of data")
  (rally/diagram "rally/diagram.rkt" "a program that shows things and what joins them: parts laid out as a graph, which a person can move")
  (rally/dock "rally/dock.rkt" "a program whose panes can be moved, split and hidden")
  (rally/documents "rally/documents.rkt" "a program that opens, saves and recovers files, one or several in a window")
  (rally/app "rally/app.rkt" "a whole application from its parts: its data with undo, where they are kept, its commands and its view, joined by one function")
  (rally/scripts "rally/scripts.rkt" "a program whose commands can be done again: what was done as a script, and what an assistant proposes")
  (rally/work "rally/work.rkt" "a program whose own value has a history: undo, who did what, and taking back one step, for any data")
  (rally/print "rally/print.rkt" "a program that prints, or writes PDF")
  (rally/forms "rally/forms.rkt" "a form of several fields, checked and reset together")
  (rally/records "rally/records.rkt" "what a record holds, declared once: its struct, its checks, and what a form or a request asks for; it loads nothing that draws")
  (rally/transfer "rally/transfer.rkt" "what goes between programs: the clipboard and drags")
  (rally/system "rally/system.rkt" "the system around a program: notifications, the tray, global keys, progress, staying awake, its look")
  (rally/sign-in "rally/sign-in.rkt" "a program whose person signs in at a service on the web, through their own browser")
  (rally/web-page "rally/web-page.rkt" "a program that shows a web page, or a page of its own, in a window of its own")
  (rally/owners "rally/owners.rkt" "a program that shows views from code it did not write: owners, limits, and what stalls")
  (rally/editor "rally/editor.rkt" "an application that edits text: the text view, its styles, decorations and keys, and the text model")
  (rally/text "rally/text.rkt" "a program that works on texts and has no window: the text model, rich text, changes, and undo for any kind of data")
  (rally/draw "rally/draw.rkt" "what a canvas paints: the drawing layer, colours, icons, geometry, paragraphs of text")
  (rally/element "rally/element.rkt" "someone who makes a new kind of element: define-element, layout, events, semantics, styles")
  (rally/objects "rally/objects.rkt" "a program whose names on the screen stay linked to its own things: menus by the thing, and commands that ask for one by pointing")
  (rally/test "rally/test.rkt" "tests: the headless host, handles by role and name, the accessibility tree")
  (rally/description "rally/description.rkt" "an interface sent as data, and the views that show it")
  (rally/describe "rally/describe.rkt" "a place or a module that only describes a view: rally/description's constructors, loaded without an element or the drawing library")
  (rally/dev "rally/dev.rkt" "a program that is being written: its code changed while it runs, and the inspector")
  (rally/prompt "rally/prompt.rkt" "a place to type in beside a program that is being written: expressions evaluated in it while it runs")
  (rally/door "rally/door.rkt" "a program that lets scripts and models read its windows and act in them")
  (rally/pictures "rally/pictures.rkt" "a program that shows pictures made by strangers: a program of their own decodes them, in the system's sandbox")
  (rally/door-tools "rally/door-tools.rkt" "what a program says of its own requests at its door, for the program and for a model's tools; it loads no window")
  (rally/extensions "rally/extensions.rkt" "a program that runs extensions that nobody vouches for: each in the system's sandbox, with views as data and the requests that it is given")
  (rally/extension-program "rally/extension-program.rkt" "such an extension: it shows views, hears events and asks the application; it loads nothing that draws")
  (rally/door-client "rally/door-client.rkt" "a script outside the program: it finds a door, reads the windows and acts in them"))

 (names
  ("rally-text/edits.rkt"   ; edits of a string (#475): new
   ((rally/text)
    apply-edits edit edit-end edit-start edit-text edit? map-position normalize-edits))
  ("rally-text/rich-text.rkt"   ; paragraphs and tables (#363, #413): new
   ((rally/editor rally/text)
    delete-table delete-table-column delete-table-row insert-page-break insert-paragraph-above-table insert-table insert-table-column insert-table-row keep-tables-whole
    merge-table-cells paragraph-attribute? paragraph-keys paste-table-cells property-step property-step-from property-step-key property-step-put?
    property-step-to property-step-value property-step? rich-text rich-text-change rich-text-change-steps rich-text-change-text rich-text-change?
    rich-text-extension rich-text-properties rich-text-rope rich-text-slice rich-text-transaction rich-text? set-paragraph-attributes split-table-cell
    state-merged-cells state-rich-text styled-text->string table-cells-text table-text text-list-marker text-paragraph-attributes text-paragraph-break
    text-paragraph-ends text-paragraph-from text-paragraph-properties text-paragraph-to text-paragraph? text-paragraphs text-table-at text-table-break
    text-table-cell-at text-table-cell-break text-table-cell-column text-table-cell-column-span text-table-cell-from text-table-cell-properties
    text-table-cell-ref text-table-cell-row text-table-cell-row-span text-table-cell-to text-table-cell? text-table-cells-between
    text-table-column-count text-table-column-widths text-table-from text-table-properties text-table-row-break text-table-row-cells
    text-table-row-from text-table-row-index text-table-row-properties text-table-row-to text-table-row? text-table-rows text-table-to text-table?))
  ("rally/private/windows/objects.rkt"   ; what is shown, linked to its thing (#647): new
   ((rally/objects)
    ask-for-object! asking-for-object? command-action command-run-on focused-object shown-object-at shown-objects))
  ("rally/private/controls/ask-object.rkt"   ; #647: new
   ((rally/objects)
    allow-asking-for!))
  ("rally/private/controls/commands.rkt"   ; #653, #654: new
   ((rally/objects)
    call-as-command command command-gives command-help command-id command-press command-takes command-title command? conversion conversion? current-place need need-kind need-prompt need?))
  ("rally/private/tree/kind.rkt"   ; #706: new
   ((rally/objects)
    key-data? kind kind-find kind-key kind-keyed? kind-label kind-name kind-of? kind?))
  ("rally/private/tree/command-data.rkt"   ; #706: new
   ((rally/objects)
    command-gave command-input-kind command-input-label command-input-name command-input-optional? command-input? command-inputs command-run-with command-schema
    command-thing-key command-thing-kind command-thing-label command-thing-value command-thing? exn:fail:command-input exn:fail:command-input?))
  ("rally/private/runtime/shown-objects.rkt"   ; #647: new
   ((rally/objects)
    shown-object-bounds shown-object-name shown-object-value shown-object?))
  ("rally/private/elements/hint-line.rkt"   ; #655: new
   ((rally/objects)
    hint-line))
  ("rally/private/entry/prompt.rkt"   ; the prompt for another place than the terminal (#474): new
   ((rally/prompt)
    make-prompt prompt-enter! prompt-own-window! prompt-whole? prompt-windows prompt?))
  ("rally/live.rkt"
   ((rally/dev)
    run-live))
  ("rally/private/base/cursor.rkt"
   ((rally/element)
    cursor/c))
  ("rally/private/base/door-own.rkt"
   ((rally/door-tools)
    door-inputs/c door-tool door-tool-description door-tool-inputs door-tool-kind door-tool-name door-tool-needs door-tool-schema door-tool-title door-tool?))
  ("rally/private/base/door-link.rkt"
   ((rally/door-client)
    door-act! door-address-file door-address-name door-address-pid door-address-port door-address? door-addresses door-connect door-connection?
    door-directory door-disconnect! door-find door-find-all door-request door-text door-tree door-wait door-watch! door-windows exn:fail:door exn:fail:door-code
    exn:fail:door?))
  ("rally/private/windows/extension.rkt"
   ((rally/extensions)
    extension-commands extension-digest extension-ending extension-name extension-problem extension-state extension-stop! extension-title? extension-view extension?
    shared-kind shared-kind? start-extension))
  ("rally/private/description/extension-program.rkt"
   ((rally/extension-program)
    ask-application exn:fail:refused exn:fail:refused-code exn:fail:refused? extension-command extension-command? extension-requests extension-views run-extension
    set-commands! show-view!))
  ("rally/private/base/geom.rkt"
   ((rally/draw rally/element)
    constraints constraints-bounded-h? constraints-bounded-w? constraints-clamp constraints-deflate constraints-max-h constraints-max-w
    constraints-min-h constraints-min-w constraints-tight? constraints-with-max constraints? loose max-damage merge-damage place-rect popup-position
    rect rect-bottom rect-contains? rect-empty? rect-h rect-intersect rect-right rect-translate rect-union rect-w rect-x rect-y rect? round-edge size
    size-h size-w size? tight unbounded))
  ("rally/private/base/platform-lib.rkt"   ; rally-platform's services, for Rally's own modules
   ((rally)
    current-format-locale date-style? first-day-of-week format-date format-time format-number locale-tag? parse-number plural)
   ((rally/test)
    current-locale-backend current-paths-backend make-test-locale-backend make-test-paths-backend))
  ("rally-text/main.rkt"
   ((rally/editor rally/text)
    add-to-history-annotation author-annotation annotation-type annotation-type? apply-transaction bytes->rope caret change-apply change-compose change-empty?
    change-joins? change-map-selection change-rebase change? changes changes-apply changes-between changes-compose changes-compose* changes-empty
    changes-empty? changes-invert changes-length changes-map-pos changes-new-length changes-rebase changes-replacements changes-sections
    changes-single changes-touches? changes? decoration decoration-from decoration-kind decoration-line decoration-mark decoration-provider
    decoration-provider? decoration-replace decoration-set decoration-set->list decoration-set-add decoration-set-count 
    decoration-set-filter decoration-set-map decoration-set-remove-starting decoration-set? decoration-side
    decoration-spec decoration-to decoration-widget decoration? decorations-in decorations-on-line editor-state-length editor-state-properties
    editor-state-selection editor-state-string editor-state-text editor-state? effect effect-map effect-of? effect-type effect-type? effect-value
    effect? empty-decoration-set empty-history empty-marker-set empty-property-set empty-rangeset empty-rope ent ent-from ent-to ent-value ent?
    gen:change grapheme-floor grapheme-next grapheme-previous group-annotation history-boundary-transaction history-can-redo? history-can-undo?
    history-children history-current history-extension history-field history-limit history-map history-node-count history-node-label
    history-node-author history-node-source history-node-time history-node-undoes history-obstacle history-record history-redo history-redo-step history-undo
    history-undo-step history? label-annotation list->rangeset make-editor-state make-history make-selection make-transaction marker marker-map
    marker-pos marker-set->list marker-set-add marker-set-count marker-set-map marker-set-position marker-set-ref marker-set-remove marker-set?
    marker-side marker? multi-edit multi-insert-transaction multi-transaction property-set->list property-set-at property-set-count property-set-in
    property-set-map property-set-paste property-set-put property-set-remove property-set-slice property-set? range-edit range-edit-from
    range-edit-ins range-edit-select range-edit-to range-edit? rangeset->list rangeset-at rangeset-insert rangeset-map rangeset-overlapping
    rangeset-remove-starting rangeset? redo-transaction remove-property-effect rep rep-del rep-ilen rep-ins rep? rope->bytes rope->string rope-append
    rope-byte-length rope-char-ref rope-delete rope-insert 
    rope-length rope-line->offset rope-line-count rope-line-end rope-line-string rope-lines-in rope-offset->byte rope-offset->line rope-ref-string
    rope-replace rope-shared-ends rope? sel-range sel-range-anchor sel-range-empty? sel-range-from sel-range-head sel-range-to sel-range?
    selection-add selection-count selection-cursor selection-drop selection-length-ok? selection-main selection-main-index selection-map
    selection-range-at selection-ranges selection-select-matches selection-set-main selection-single selection-strings selection-update selection?
    set-property-effect sorted-list->rangeset source-annotation state-decorations state-decorations-in state-dispatch state-dispatch/filtered
    state-field state-field-name state-field-ref state-field? state-filter state-history state-reconfigure string->rope text-find-all time-annotation
    transaction-annotation transaction-changes transaction-doc-changed? transaction-effects transaction-filter transaction-filter?
    transaction-listener transaction-listener? transaction-new-selection transaction-selection transaction-start transaction-with-selection
    transaction? undo-transaction user-event-annotation)
   ((rally/editor rally/text)
    change-depends? change-places changes-depend? history-moment-back history-moment-step history-moment-value history-moment? history-node-relies-on
    history-past history-path history-queues history-steps history-undo-at history-undo-plan html->styled-text keyed-change keyed-change? keyed-remove
    keyed-set list-change list-change? list-changes-between list-splice parts-change parts-change? person-queue relies-on-annotation rtf->styled-text
    search-count search-error search-match? search-matches search-next search-previous search-replacements state-past state-styled-text
    state-undo-plan styled-text styled-text->html styled-text->rtf styled-text-effects styled-text-join styled-text-keys styled-text-plain?
    styled-text-properties styled-text-property? styled-text-split styled-text-string styled-text? text-search text-search-query text-search?
    undo-at-transaction undo-plan-change undo-plan-dependents undo-plan-obstacle undo-plan-steps undo-plan? undo-queue undo-queue-name undo-queue?
    value-change value-change?))
  ("rally/private/base/words.rkt"
   ((rally)
    current-words english-words words/c))
  ("rally/private/controls/choice.rkt"
   ((rally)
    choice choice-open? choice-selected choice?))
  ("rally/private/controls/combo-box.rkt"
   ((rally)
    combo-box combo-box-open? combo-box-text-field combo-box? has-the-words?))
  ("rally/private/controls/data-grid.rkt"
   ((rally/grid)
    data-grid data-grid-cell-bar data-grid-view data-grid?))
  ("rally/private/controls/record-table.rkt"   ; #678: new
   ((rally/grid)
    record-table record-table-current record-table-records record-table-select! record-table?))
  ("rally/private/controls/icon-button.rkt"
   ((rally)
    icon icon-button icon-button-style-names icon-button?))
  ("rally/private/controls/menu.rkt"
   ((rally)
    menu menu-entry? menu-separator menu-set-entries! menu-style-names menu? submenu))
  ("rally/private/controls/number-field.rkt"
   ((rally)
    number->text number-field number-field-text-field number-field? step-number text->number))
  ("rally/private/base/invalid.rkt"
   ((rally rally/records)
    invalid invalid-message invalid? parse-with))
  ("rally/private/base/record.rkt"   ; #595: new
   ((rally/records rally/forms)
    boolean-value choice-value define-record hash->record number-value record->hash record-declaration-name record-declaration? record-problems record-problems-each
    record-problems? text-value value-kind?))
  ("rally/private/controls/ask-record.rkt"   ; #595: new
   ((rally/forms)
    record-need value-need))
  ("rally/private/windows/records.rkt"   ; #595: new
   ((rally/forms)
    ask-for-record!))
  ("rally/private/controls/record-form.rkt"
   ((rally/forms)
    check-entry choice-entry form-entry form-entry-label form-entry-make form-entry? form-field form-field? number-entry record-field record-form
    record-form-check! record-form-control record-form-pending record-form-reset! record-form? text-area-entry text-entry))
  ("rally/private/controls/simple.rkt"
   ((rally)
    button button? checkbox checkbox-style-names checkbox? radio-button-style-names radio-group radio-group-selected radio-group? switch
    switch-style-names switch? text text?)
   ((rally/element)
    draw-check-mark! draw-radio-mark! draw-switch-mark! draw-text!)
   ((rally rally/element)
    text-type))
  ("rally/private/controls/tabs.rkt"
   ((rally)
    tab tab-icon tab-id tab-label tab-page tab? tabs tabs-current-page tabs-strip tabs-value tabs?))
  ("rally/private/controls/task-view.rkt"
   ((rally)
    task-view))
  ("rally/private/controls/text-area.rkt"
   ((rally)
    text-area text-area-text))
  ("rally/private/controls/toolbar.rkt"
   ((rally)
    toolbar toolbar-separator toolbar-style-names toolbar?))
  ("rally/private/controls/tree.rkt"
   ((rally)
    tree tree?))
  ("rally/private/description/describe.rkt"
   ((rally/description rally/describe)
    action-data action-data-checked? action-data-enabled? action-data-icon action-data-id action-data-keys action-data-title action-data? button/data
    cell-data cell-data-align cell-data-editable? cell-data-kind cell-data-style cell-data-text cell-data? cells-dropped cells-dropped-action cells-dropped-form cells-dropped-number
    cells-dropped-place cells-dropped-value cells-dropped-version cells-dropped? cells-edited cells-edited-edits
    cells-edited-number cells-edited-version cells-edited? columns-moved columns-moved-before columns-moved-first columns-moved-last
    columns-moved-number columns-moved-version columns-moved? column/data description description-children description-key description-kind
    description-properties description? drag-description drag-description? drop-description drop-description? dropped dropped-action dropped-form
    dropped-place dropped-row dropped-value dropped? editor/data field/data form/data grid/data item item-cells item-children item-detail
    item-enabled? item-icon item-key item-label item-presents item-text item? list/data plain-data? row-drag-description row-drag-description?
    rich-text-edited rich-text-edited-number rich-text-edited-replacements rich-text-edited-steps rich-text-edited-version rich-text-edited?
    row/data shared-text shared-text-change shared-text-held shared-text-properties shared-text-string shared-text-take shared-text-version shared-text? table/data
    text-edited text-edited-number text-edited-replacements text-edited-version text-edited? text-selected text-selected-from text-selected-number
    text-selected-to text-selected-version text-selected? text/data view-event view-event-id view-event-key view-event-value view-event?))
  ("rally/private/description/description-view.rkt"
   ((rally/description)
    description-view render-view))
  ("rally/private/description/place-view.rkt"
   ((rally/description)
    place-view))
  ("rally/private/drawing/color.rkt"
   ((rally/draw)
    color->hex color-over color-shade color-with-alpha color/c contrast-ratio parse-color relative-luminance rgba rgba-alpha rgba-blue rgba-green
    rgba-red rgba?))
  ("rally/private/drawing/effect.rkt"   ; filters (#358, #263): new
   ((rally/draw)
    blur-filter blur-filter-sigma blur-filter? fade-filter fade-filter-opacity fade-filter? filter-value? rotate-filter rotate-filter-degrees
    rotate-filter-origin rotate-filter? saturate-filter saturate-filter-amount saturate-filter? scale-filter scale-filter-origin scale-filter-x
    scale-filter-y scale-filter? shift-filter shift-filter-x shift-filter-y shift-filter? tint-filter tint-filter-amount tint-filter-color
    tint-filter?))
  ("rally/private/drawing/font.rkt"
   ((rally/draw)
    font font-families font-features font-size font-slant font-weight font-with font?))
  ("rally/private/drawing/fonts.rkt"   ; registering a font file, and the families text can use (#522): new
   ((rally/draw)
    font-names register-font-file!))
  ("rally/private/drawing/gfx.rkt"
   ((rally/draw)
    call-with-clip call-with-clip-path call-with-opacity call-with-transform call-with-translation draw-image! draw-image-scaled! draw-shadow!
    fill-path! fill-rect! fill-rounded-rect! gfx-backing-scale gfx-set-smoothing! gfx-size gfx? read-picture render-picture
    stroke-line! stroke-path! stroke-rect! stroke-rounded-rect! write-picture)
   ((rally/draw)
    call-with-mask current-picture-limit write-pdf))
  ("rally/private/drawing/icon.rkt"
   ((rally/draw)
    draw-icon! icon-mirrors? icon-name? icon-names))
  ("rally/private/drawing/look.rkt"   ; but see names: what a canvas needs to draw a label as a control does
   ((rally/draw)
    draw-label! fit-text ink text-size))
  ("rally/private/drawing/material.rkt"   ; glass (#262): new
   ((rally/draw)
    material material-fallback material-source material? system-materials))
  ("rally/private/drawing/motion.rkt"
   ((rally rally/element)
    cubic-bezier cubic-bezier? easing/c spring transition transition?)
   ((rally/element)
    cubic-bezier-x1 cubic-bezier-x2 cubic-bezier-y1 cubic-bezier-y2 ease interpolate mixable? prop:interpolate transition-duration transition-easing
    transition-for transition-of transition-value/c))
  ("rally/private/drawing/paint.rkt"   ; gradients and shadows (#21, #260): new
   ((rally/draw)
    gradient-spread gradient-stops gradient-units gradient? linear-gradient linear-gradient-from linear-gradient-length linear-gradient-to
    linear-gradient? paint/c radial-gradient radial-gradient-center radial-gradient-focus radial-gradient-radius radial-gradient-rotation
    radial-gradient? shadow shadow-blur shadow-color shadow-spread shadow-x shadow-y shadow? shadows/c
    side/c stops/c))
  ("rally/private/drawing/path.rkt"
   ((rally/draw)
    drawing-path? path path-scale path-steps)
   ((rally/draw)   ; the evenodd rule (#658): new
    path-rule))
  ("rally/private/drawing/picture.rkt"
   ((rally/draw)
    picture-pixels picture-scale picture-size picture? pixels->picture))
  ("rally/private/drawing/print-page.rkt"
   ((rally/print)
    pages->pdf print-page print-page-draw print-page-height print-page-width print-page?))
  ("rally/private/drawing/system-look.rkt"   ; what the desktop says about looks (#39, #41): new
   ((rally/system)
    make-system-look system-look system-look-accent system-look-font-face system-look-high-contrast? system-look-reduced-motion?
    system-look-reduced-transparency? system-look-scheme system-look-text-scale system-look?))
  ("rally/private/drawing/text-layout.rkt"
   ((rally/draw)
    affinity/c box-run-ascent box-run-descent box-run-width box-run? cluster cluster-from cluster-rtl? cluster-to cluster-w cluster-x cluster?
    current-caret-order draw-text-layout! draw-text-layout-line! lay-out-text layout-line-baseline layout-line-clusters layout-line-from
    layout-line-height layout-line-to layout-line-top layout-line-width layout-line-x layout-line? make-box-run styled-run styled-run-baseline
    styled-run-font styled-run-ink styled-run-strike? styled-run-text styled-run-underline styled-run-underline-ink styled-run-underline? styled-run? text-layout-caret text-layout-height text-layout-hit text-layout-in-ink
    text-layout-ink text-layout-lines text-layout-move text-layout-rtl? text-layout-selection text-layout-step text-layout-text text-layout-width
    text-layout?))
  ("rally/private/drawing/text-style.rkt"
   ((rally/editor)
    merge-text-styles plain-text-style text-style text-style-background text-style-color text-style-family text-style-font text-style-size
    text-style-slant text-style-strike text-style-underline text-style-underline-color text-style-weight text-style?))
  ("rally/private/drawing/theme.rkt"
   ((rally rally/element)
    call-with-theme current-theme default-axes default-metrics default-text-styles default-theme make-theme theme-axes theme-axis theme-bold-font
    theme-color theme-colors theme-font theme-metric theme-metrics theme-refine theme-set-control theme-text-style theme-type theme/c theme?)
   ((rally/element)
    has-theme-source? theme-control-rules theme-style-names theme-value)
   ((rally rally/element)
    theme-effects))
  ("rally/private/elements/button.rkt"
   ((rally)
    button-style-names button-text)
   ((rally rally/element)
    button-type))
  ("rally/private/elements/dialog.rkt"   ; a dialog inside the window (#215): new
   ((rally)
    dialog dialog-layer-style-names dialog-shown? dialog?))
  ("rally/private/elements/dock.rkt"
   ((rally/dock)
    dock dock-dividers dock-drag dock-focus-pane! dock-pane-element dock-tab dock-tab-element dock-tab-style-names dock-tab? dock?)
   ((rally/dock rally/element)
    dock-tab-type dock-type))
  ("rally/private/elements/grid-view.rkt"
   ((rally/grid)
    grid-drop grid-drop? grid-place/c grid-view grid-view-active-cell grid-view-begin-edit! grid-view-cancel-edit! grid-view-cell-rect
    grid-view-column-width grid-view-commit! grid-view-draft grid-view-editing? grid-view-left grid-view-scroll-to! grid-view-select!
    grid-view-selected-range grid-view-selection grid-view-set-draft! grid-view-style-names grid-view-top grid-view-visible-rows grid-view?)
   ((rally/grid rally/element)
    grid-view-type))
  ("rally/private/mechanisms/diagram-source.rkt"   ; diagrams (#642): new
   ((rally/diagram)
    diagram-link diagram-link? diagram-source diagram-source?))
  ("rally/private/elements/diagram.rkt"
   ((rally/diagram)
    diagram diagram-part-rect diagram-select! diagram-style-names diagram-type diagram?))
  ("rally/private/elements/image.rkt"
   ((rally)
    canvas canvas? image image?)
   ((rally/element)
    draw-picture!)
   ((rally rally/element)
    canvas-type image-type))
  ("rally/private/elements/line-input.rkt"
   ((rally/element)
    draw-text-input! line-break-symbols text-input-arrow text-input-drag text-input-edit text-input-key text-input-press text-input-scroll))
  ("rally/private/elements/list-view.rkt"
   ((rally)
    column/c list-view list-view-expand! list-view-row-at list-view-row-rect list-view-rows list-view-scroll-to! list-view-select!
    list-view-style-names list-view-top list-view-visible-rows list-view? popup-list-style-names row-drop row-drop?)
   ((rally/element)
    list-view-role)
   ((rally rally/element)
    list-view-type))
  ("rally/private/elements/menu-strip.rkt"
   ((rally)
    menu-strip-style-names))
  ("rally/private/elements/owned-view.rkt"   ; a view that other code makes (#411): new
   ((rally/owners)
    owned-view owned-view-made? owned-view?)
   ((rally/owners rally/element)
    owned-view-type))
  ("rally/private/elements/popup.rkt"
   ((rally)
    popup popup-content popup-shown? popup?)
   ((rally rally/element)
    popup-type))
  ("rally/private/elements/progress.rkt"
   ((rally)
    progress progress-style-names progress?)
   ((rally/element)
    draw-progress!)
   ((rally rally/element)
    progress-type))
  ("rally/private/elements/reveal.rkt"
   ((rally)
    reveal reveal?)
   ((rally rally/element)
    reveal-type))
  ("rally/private/elements/scroll-area.rkt"
   ((rally)
    scroll-area scroll-area-offset scroll-area-offset-x scroll-area-scroll-to! scroll-area-style-names scroll-area?)
   ((rally rally/element)
    scroll-area-type))
  ("rally/private/elements/signal-view.rkt"
   ((rally)
    keyed-view signal-view signal-view-child signal-view?)
   ((rally rally/element)
    signal-view-type))
  ("rally/private/elements/slider.rkt"
   ((rally)
    slider slider-style-names slider-value slider?)
   ((rally/element)
    draw-slider!)
   ((rally rally/element)
    slider-type))
  ("rally/private/elements/split-pane.rkt"
   ((rally)
    split-pane split-pane-position split-pane?))
  ("rally/private/elements/split-view.rkt"
   ((rally)
    split-item split-item? split-view split-view-dividers split-view-focus-divider! split-view-points split-view-value split-view?)
   ((rally/element)
    draw-split-divider!)
   ((rally rally/element)
    split-item-type split-view-type))
  ("rally/private/elements/tab-strip.rkt"
   ((rally)
    strip-tab-style-names tab-item tab-item-closable? tab-item-edited? tab-item-icon tab-item-id tab-item-title tab-item? tab-strip tab-strip-more-button
    tab-strip-style-names tab-strip-tab tab-strip-value tab-strip?)
   ((rally rally/element)
    tab-strip-type))
  ("rally/private/elements/stepper.rkt"
   ((rally)
    stepper stepper-style-names stepper?)
   ((rally rally/element)
    stepper-type))
  ("rally/private/elements/text-field.rkt"
   ((rally)
    set-text-field-value! text-field text-field-check! text-field-enter-value! text-field-pending?
    text-field-problem text-field-reset! text-field-select-all! text-field-style-names text-field-text text-field-value text-field?)
   ((rally rally/element)
    text-field-type))
  ("rally/private/elements/text-view.rkt"
   ((rally/editor)
    text-document text-view text-view-dispatch! text-view-document text-view-run! text-view-scroll-to! text-view-select! text-view-selection
    text-view-state-of text-view-style-names text-view?)
   ((rally/editor)
    text-view-completion-list text-view-completions text-view-position-at text-view-position-rect text-view-range-rects text-view-refusal
    text-view-close-margin! text-view-edit-margin! text-view-margin-view text-view-page-at text-view-page-count text-view-page-info text-view-scroll-to-page! text-view-set-selection! text-view-styles)
   ((rally/editor rally/element)
    text-view-type))
  ("rally/private/tree/changes.rkt"   ; the rest is the inspector's (#643)
   ((rally/dev)
    record-changes!))
  ("rally/private/entry/inspector.rkt"
   ((rally/dev)
    current-source-opener open-inspector))
  ("rally/private/entry/reach.rkt"   ; what leads out of an element, and stops at the edge of a view from other code (#411)
   ((rally rally/element rally/test)
    root-focused)
   ((rally rally/element)
    set-theme-source!)
   ((rally/element)
    element-ancestors element-parent element-root)
   ((rally/element rally/test)
    fire! focus-order root-add-frame-hook! root-add-key-hook! root-caret-rect root-close! root-close-overlay! root-cursor root-dismiss-overlay!
    root-dismiss-overlays! root-drag-ended! root-drag-leave! root-drag-over! root-drag-preview root-dragged root-drop! root-edits root-element
    root-focus! root-frame! root-hit root-hovered root-key! root-modal root-natural-size root-needs-frame? root-next-deadline root-open-overlay!
    root-overlays root-paint! root-paint-element! root-paint-popup! root-perform! root-pointer! root-popup-damage root-remove-frame-hook!
    root-remove-key-hook! root-resize! root-set-popup-host! root-set-theme! root-text-input! root-theme-changed! root-tick! root-tooltip)
   ((rally/element rally/test)
    root-gesture!))
  ("rally/private/entry/test-kit.rkt"
   ((rally/test)
    act! check-semantics-snapshot click! drag! drop! find find-all handle-element handle-node handle? press! semantics-snapshot target? test-theme
    type! wait-until))
  ("rally/private/entry/with-menus.rkt"   ; a root and a headless host that have Rally's menus (#457)
   ((rally/element rally/test)
    make-root)
   ((rally/test)
    make-headless))
  ("rally/private/host/headless.rkt"
   ((rally/test)
    headless-click! headless-down! headless-frame! headless-frames headless-key! headless-move! headless-paint-all! window-picture headless-resize!
    headless-right-click! headless-root headless-tick! headless-up! headless?))
  ("rally/private/host/native/watchdog.rkt"   ; a report of a stuck interface thread (#368): new
   ((rally/owners)
    current-watchdog-action current-watchdog-limit end-stalled-call! report-stall stall-invocation stall-ms stall-overdue? stall-thread stall?))
  ("rally/private/tree/paste-check.rkt"   ; whether an element may take a paste (#503): new
   ((rally/owners rally/element)
    set-paste-check!))
  ("rally/private/mechanisms/accessibility.rkt"
   ((rally/element rally/test)
    accessibility-element accessibility-focus-id accessibility-node accessibility-node-action-names accessibility-node-actions
    accessibility-node-bounds accessibility-node-children accessibility-node-content accessibility-node-extras accessibility-node-id
    accessibility-node-ids accessibility-node-live accessibility-node-name accessibility-node-presents accessibility-node-read-content
    accessibility-node-read-text accessibility-node-relations accessibility-node-role accessibility-node-states accessibility-node-text
    accessibility-node-text-bounds accessibility-node-value accessibility-node? accessibility-nodes accessibility-root accessibility-tree
    accessibility-tree* element-semantics element-text-range set-element-text-range! vnode vnode?)
   ((rally/element rally/test)     ; which control a node is (#462): new
    accessibility-node-control)
   ((rally/door rally/element)     ; in both, so that a program can mark a part and have no door (#527)
    door-read-only))
  ("rally/private/mechanisms/arriving.rkt"   ; rows that are still being fetched (#153): new
   ((rally)
    arriving-items arriving-items-state arriving-items? fetch-while-attached! items-fetch! items-fetch-stop!))
  ("rally/private/mechanisms/dock-layout.rkt"
   ((rally/dock)
    dock-apply dock-close-edit dock-close-edit-pane dock-close-edit? dock-edit? dock-find dock-first-group dock-insert dock-layout dock-layout-center
    dock-layout-sides dock-layout? dock-move-tab-edit dock-move-tab-edit-index dock-move-tab-edit-pane dock-move-tab-edit-path dock-move-tab-edit?
    dock-node-at dock-node? dock-panes dock-path/c dock-resize-edit dock-resize-edit-path dock-resize-edit-weights dock-resize-edit?
    dock-resize-side-edit dock-resize-side-edit-side dock-resize-side-edit-size dock-resize-side-edit? dock-select-edit dock-select-edit-pane
    dock-select-edit? dock-selected? dock-set-side-open dock-side dock-side-content dock-side-of dock-side-open? dock-side-side dock-side-size
    dock-side? dock-split dock-split-axis dock-split-children dock-split-edit dock-split-edit-edge dock-split-edit-pane dock-split-edit-path
    dock-split-edit? dock-split-weights dock-split? dock-tabs dock-tabs-panes dock-tabs-selected dock-tabs?))
  ("rally/private/mechanisms/edit-menu.rkt"
   ((rally)
    edit-commands edit-menu))
  ("rally/private/mechanisms/grid-source.rkt"
   ((rally/grid)
    cell-edit cell-edit-range cell-edit-text cell-edit? cell-selection cell-style cell-style-fill cell-style-text cell-style-vertical-align
    cell-style-wrap? cell-style? column-letters grid-range grid-range-bottom grid-range-cells grid-range-contains? grid-range-count grid-range-left
    grid-range-right grid-range-top grid-range? grid-selection grid-selection-clamp grid-selection-column grid-selection-contains?
    grid-selection-end-column grid-selection-end-row grid-selection-range grid-selection-row grid-selection-single? grid-selection? grid-source
    grid-source-align grid-source-cell grid-source-cell-edit-text grid-source-cell-kind grid-source-cell-style grid-source-column-label
    grid-source-columns grid-source-edit-cells grid-source-editable? grid-source-loading? grid-source-merged-at grid-source-merges grid-source-merges?
    grid-source-presents grid-source-revision grid-source-row-label grid-source-rows grid-source-whole-range grid-source? items-grid-source
    vector-grid-source)
   ((rally/grid)
    cell-border cell-border-bottom cell-border-left cell-border-right cell-border-top cell-border? cell-line cell-line-color
    cell-line-kind cell-line-width cell-line? cell-style-border cell-style-overflow?
    cell-drawing cell-drawing-draw cell-drawing-text? cell-drawing? grid-source-cell-drawing
    cell-mark cell-mark-color cell-mark-text cell-mark? cell-style-indent cell-style-mark cell-style-whole?))
  ("rally/private/mechanisms/input.rkt"
   ((rally/element rally/test)
    edit-event edit-event-time edit-event-type edit-event? event-at event-mods event-time event-type event-x event-y event? focus-event
    focus-event-type focus-event? key-event key-event-key key-event-mods key-event-time key-event-type key-event? make-edit-event make-focus-event
    make-key-event make-pointer-event make-text-event make-wheel-event mod? pointer-event pointer-event-button pointer-event-clicks pointer-event-mods
    pointer-event-time pointer-event-type pointer-event-x pointer-event-y pointer-event? shortcut-mod shortcut? text-event text-event-length
    text-event-start text-event-text text-event-time text-event-type text-event? wheel-event wheel-event-dx wheel-event-dy wheel-event-mods
    wheel-event-time wheel-event-x wheel-event-y wheel-event? wheel-notch wheel-step)
   ((rally/element rally/test)
    device/c gesture-event gesture-event-angle gesture-event-direction gesture-event-mods gesture-event-phase gesture-event-scale gesture-event-time
    gesture-event-type gesture-event-x gesture-event-y gesture-event? gesture-phase/c gesture-type/c make-gesture-event pointer-event-device
    pointer-event-id pointer-event-pressure pressure/c swipe-direction/c wheel-event-phase wheel-phase/c))
  ("rally/private/mechanisms/item-source.rkt"
   ((rally)
    item-source? list-source rows? tree-source)
   ((rally/element)
    rows-arriving? rows-changes! rows-count rows-index rows-parent-index rows-ref rows-watch source-cells source-checked source-children source-detail
    source-dimmed? source-enabled? source-has-children? source-has-separators? source-icon source-key source-label source-mnemonic source-popup
    source-presents source-roots source-row source-row-depth source-row-item source-row-key source-row-kind source-row? source-rows source-separator?
    source-text source-tree?))
  ("rally/private/mechanisms/items.rkt"
   ((rally)
    gen:items items->list items-append! items-change items-change-at items-change-count items-change-kind items-change-to items-change?
    items-changes-since items-count items-insert! items-move! items-ref items-remove! items-reset! items-revision items-set! items-touch! items?
    mutable-items mutable-items-treelist mutable-items?)
   ((rally)
    items-arriving items-filter items-index-after items-map items-sort))
  ("rally/private/mechanisms/layout.rkt"
   ((rally)
    auto column column? fr fr-weight fr? grid grid? px row row? stack stack?)
   ((rally/element)
    in-flow-children intrinsic-size layout-child! min-content-width place-child! relayout!)
   ((rally)
    wrap-row wrap-row?)
   ((rally rally/element)
    grid-type stack-type wrap-row-type))
  ("rally/private/mechanisms/menu-bar.rkt"
   ((rally)
    bar-menu menu-bar menu-separator? shortcut->string)
   ((rally/element)
    shortcut-matches?)
   ((rally/element)
    menu-label-text))
  ("rally/private/mechanisms/notifications.rkt"   ; what the desktop shows of the program (#361): new
   ((rally/system)
    notification notification-action notification-actions notification-body notification-id notification-title notification? notify!
    withdraw-notification!)
   ((rally/test)
    headless-click-notification! headless-notifications))
  ("rally/private/mechanisms/style.rkt"
   ((rally/element)
    apply-style! clear-style-cache! define-element-style define-style-names element-style resolve-look style-rule style-rule-class style-rule-part
    style-rule-states style-rule-values style-rule?))
  ("rally/private/mechanisms/text-view-state.rkt"
   ((rally/editor)
    initial-text-view-state key->command preedit preedit-length preedit-start preedit-text preedit? text-commands text-keymap/c
    text-view-state-affinity text-view-state-anchor text-view-state-caret text-view-state-goal-x text-view-state-offset text-view-state-preedit
    text-view-state-scroll-x text-view-state-selection text-view-state-top text-view-state? view-context-document view-context-extend?
    view-context-flow view-context-page view-context-state view-context-time view-context? view-drop view-map view-move view-replace view-reveal
    view-rows view-scroll view-scroll-fraction view-scroll-to-fraction view-selection-from view-selection-to word-range)
   ((rally/editor)
    at-each-caret completion completion-label completion-text completion? completions completions-choices completions-from completions?
    styled-text->clip text-view-state-others text-view-state-switched view-context-styled? view-context-styles view-context-typed view-paste
    view-ranges word-completions))
  ("rally/private/mechanisms/tray.rkt"   ; the icon of a program with no window (#361): new
   ((rally/system)
    set-tray! tray tray?)
   ((rally/test)
    headless-click-tray! headless-tray-menu))
  ("rally/private/paint-kit/base.rkt"
   ((rally/element)
    control-procedure define-control draw-box! draw-focus-ring! draw-part! draw-text-in! element-look focused? look-properties look-ref ring-overflow))
  ("rally/private/runtime/root-text.rkt"   ; a window as one text (#446): new
   ((rally/element rally/test)
    root->text root-text root-text-at root-text-cut? root-text-places root-text-range root-text-string root-text? text-place text-place-control
    text-place-from text-place-key text-place-name text-place-node text-place-role text-place-states text-place-to text-place?))
  ("rally/private/runtime/behavior.rkt"
   ((rally/element)
    hold-behavior press-behavior roving-behavior roving-step type-ahead-behavior zoom-behavior))
  ("rally/private/runtime/moving.rkt"
   ((rally/element)
    motion-phase motion-value moving-look))
  ("rally/private/runtime/reload.rkt"
   ((rally/dev)
    code-changes current-live-redefinition? define-once element-sources live-require rally-reload! redo-code-change! reloadable reloaded reloaded-files reloaded-problems
    reloaded-types reloaded-views reloaded? undo-code-change! view-state))
  ("rally/private/runtime/root.rkt"
   ((rally rally/element rally/test)
    element-root-of root?)
   ((rally/element rally/test)
    element-after-layout! element-animate! element-frame-time element-keep-keys! element-theme element-wake! overlay-kind/c popup-host
    popup-host-close! popup-host-place! popup-host-room popup-host? root-accessibility-changed! root-height root-scale root-width tooltip-delay))
  ("rally/private/theme/default.rkt"
   ((rally rally/test)
    dark-theme default-control-themes rally-theme high-contrast-theme light-theme motion-durations semantic-roles system-theme type-sizes)
   ((rally rally/test)
    effect-names))
  ("rally/private/theme/families.rkt"
   ((rally rally/test)
    find-theme-family rally-family theme-families theme-family theme-family-id theme-family-name theme-family?))
  ("rally/private/tree/work.rkt"   ; a program's value with its steps (#730): new
   ((rally/work)
    work work->steps-data work-change work-differences work-forget-steps work-history work-pause work-redo work-redo-action work-restart work-step-author work-step-id
    work-step-label work-step-time work-step? work-steps work-take-back work-undo work-undo-action work-value work?))
  ("rally/private/tree/request.rkt"   ; who asked (#700): new
   ((rally)
    author author-kind author-name author? call-as-author current-author))
  ("rally/private/tree/action.rkt"
   ((rally)
    action action-checked? action-edit action-enabled? action-icon action-id action-keys action-keys-now action-title action-with action? edit/c)
   ((rally/element)
    action-check-now action-enabled-now? action-offered? action-ready? edits/c perform)
    ((rally)              ; why something is off (#697): new
     action-off-because off-because off-because-offer off-because-why off-because?))
  ("rally/private/tree/app-progress.rkt"   ; progress on the Dock and taskbar icon (#361): new
   ((rally/system)
    set-app-progress!)
   ((rally/test)
    headless-app-progress))
  ("rally/private/tree/clipboard.rkt"   ; what is copied, in several forms (#43): new
   ((rally/transfer)
    as-files as-html as-own as-picture as-rtf as-text clip clip-first clip-form/c clip-forms clip-ref clip? current-text-limit request-clipboard request-clipboard-forms
    set-clipboard! clipboard clipboard-forms clipboard-read clipboard-write)
   ((rally/transfer rally/test)
    clipboard? current-clipboard memory-clipboard))
  ("rally/private/tree/drag.rkt"
   ((rally/transfer rally/element)
    drag drag-data drag-data-files drag-data-forms drag-data-text drag-data-value drag-data? drag? drop-action/c drop-event drop-event-action
    drop-event-actions drop-event-data drop-event-mods drop-event-x drop-event-y drop-event? drop-target drop-target? request-drag-data)
   ((rally/element)
    drag-actions drag-dragged drag-on-end drag-preview drag-within-window? drop-target-on-drop drop-target-on-leave drop-target-over))
  ("rally/private/tree/element-author.rkt"
   ((rally rally/element)
    append-child! element-children element? inputs insert-child! invalidate! property remove-child! set-children! set-property! while-attached!)
   ((rally/element)
    add-state! claim-press! clear-property! constructor-own-properties constructor-properties constructor? define-element define-properties
    element-absolute-bounds element-binding element-bounds element-data element-descendants element-enabled? element-focusable? element-id
    element-inputs element-key element-size element-type element-type-has-rows? element-type-has-semantics? element-type-name
    element-type-properties element-type? element-visible? focus-in focus-in-element focus-in? has-state? inputs->element inputs-arguments
    inputs-children inputs-key inputs-with-key inputs-type inputs? move-child! properties property-source remove-state! run-callback! same-inputs? set-state!
    set-uncontrolled! takes/c update-element!)
   ((rally/element)
    element-owner)
    ((rally/element)     ; why it is off (#697): new
     element-off-because)
   ((rally/element)     ; which control an element is (#462): new
    element-control))
  ("rally/private/tree/row-texts.rkt"   ; the texts of rows, those out of view too (#466): new
   ((rally/element)
    element-row-texts row-texts row-texts->string row-texts-cells row-texts-count row-texts-key row-texts-line row-texts?))
  ("rally/private/tree/global-keys.rkt"   ; shortcuts that reach the program from others (#361): new
   ((rally/system)
    remove-global-key! set-global-key!)
   ((rally/test)
    headless-global-key!))
  ("rally/private/tree/keep-awake.rkt"   ; the display or the computer kept awake (#494): new
   ((rally/system)
    awake? keep-awake! let-sleep!)
   ((rally/test)
    headless-kept-awake))
  ("rally/private/tree/invoker.rkt"
   ((rally/element rally/test)
    current-invoker direct-invoker guarded-invoker invoke-callback invoker/c)
   ((rally/owners rally/element rally/test)   ; whose code the invoker calls (#461): new
    fault-owner invocation->string invocation-element invocation-kind invocation-kind/c invocation-name invocation-owner invocation?))
  ("rally/private/tree/failures.rkt"   ; what failed, and running it again (#656): new
   ((rally/element)
    call-retryable failure-fault failure-invocation failure-raised failure-retry! failure-retryable? failure-skip! failure? failure-log-failures failure-log-invoker failure-log? make-failure-log))
  ("rally/private/tree/keys.rkt"
   ((rally)
    current-key-os key-spec/c shortcut/c)
   ((rally/element)
    key-chord key-lookup key-mods-on key/c keymap-lookup named-keys pressed-chord sign?)
   ((rally/element)   ; keys in sequence (#691): new
    await-more-keys! more-keys? shortcut-keys shortcut-pressed system-text-keymap))
  ("rally/private/tree/key-profile.rkt"   ; one switch for a program's keys (#691)
   ((rally)
    default-text-keymap)
   ((rally)
    current-key-profile emacs-key-profile find-key-profile key-profile key-profile-id key-profile-name key-profile? key-profiles
    set-key-profile! system-key-profile))
  ("rally/private/tree/owner.rkt"   ; whose code runs (#461, #411): new
   ((rally/owners rally/element)
    call-as-owner close-owner! current-owner make-owner owner-closed? owner-custodian owner-limit owner-name owner?))
  ("rally/private/tree/owned-value.rkt"   ; what passes between the program and an owner's code (#667): new
   ((rally/owners rally/element)
    value-for-owner value-from-owner))
  ("rally/private/tree/semantics.rkt"
   ((rally/objects)     ; a thing that an element shows (#647): new
    object-mark object-mark-bounds object-mark-name object-mark-value object-mark? recognizer recognizer?)
   ((rally/element rally/test)
    live/c normalize-actions read-text semantic-actions/c semantic-text/c semantics semantics-actions semantics-extras semantics-live semantics-name
    semantics-presents semantics-relations semantics-role semantics-states semantics-text semantics-text-bounds semantics-text-runs
    semantics-text-source semantics-value semantics? text-content text-content-anchor text-content-caret text-content-length text-content-runs
    text-content? text-run text-run-bounds text-run-start text-run-text text-run?)
   ((rally/element rally/test)     ; the words of the accessibility tree (#462): new
    action-name/c role/c state/c))
  ("rally/private/tree/service.rkt"   ; host services as values (#38): for a service's own module
   ((rally/system)
    host-offers?))
  ("rally/private/tree/settings.rkt"   ; signals kept on disk (#347): new
   ((rally)
    keep-settings! setting))
  ("rally/private/tree/signal.rkt"
   ((rally)
    call-with-transaction computed signal signal-drop signal-map signal-observe! signal-observe-weakly! signal-peek signal-post! signal-ref
    signal-set! signal-update! signal? with-transaction writable-signal?)
   ((rally/test)
    signal-observer-count))
  ("rally/private/tree/subscribe.rkt"
   ((rally)
    subscribe!))
  ("rally/private/tree/text-decoration.rkt"
   ((rally/editor)
    decoration-source/c gutter-mark gutter-mark-column gutter-mark-style gutter-mark-text gutter-mark? hide-range inline-image
    inline-image-description inline-image-height inline-image-picture inline-image-width inline-image? inline-view inline-view-inputs inline-view?
    line-decoration line-look line-look-align line-look-gutter line-look-prefix line-look-space-after line-look-space-before line-look-style
    line-look-wrap-prefix line-look? line-number-source replace-range search-source shown-as shown-as-content shown-as-style shown-as? style-range
    styled styled-priority styled-style styled? virtual-text)
   ((rally/editor)
    wrap-under wrap-under-count wrap-under? line-look-background line-look-borders line-look-indent-end line-look-indent-start line-look-line-spacing line-look-prefix-style line-look-tab-stops paragraph-source styled-text-source))
  ("rally/private/tree/floating.rkt"   ; pictures and boxes beside, over or under a text (#537): new
   ((rally/editor)
    floating floating-apart floating-content floating-stands floating-x floating-x-from floating-y floating-y-from floating?))
  ("rally/private/tree/text-span.rkt"   ; several styles and links in one label (#345): new
   ((rally)
    text-content-string text-content/c text-link text-span text-span-action text-span-style text-span-text text-span?))
  ("rally/private/windows/picture-worker.rkt"   ; pictures decoded apart (#445): new
   ((rally/pictures)
    current-picture-worker picture-worker picture-worker-problem picture-worker? request-picture run-picture-worker))
  ("rally/private/windows/application.rkt"   ; files from the desktop, one running copy, recent files (#344): new
   ((rally)
    application-id application-name application? current-application forget-recent-files! note-recent-file! quit-application! recent-files
    recent-files-menu run-application)
   ((rally/test)
    headless-open-files!))
  ("rally/private/windows/sign-in.rkt"   ; signing in through the browser (#672): new
   ((rally/sign-in)
    sign-in-address sign-in-answer-code sign-in-answer-redirect sign-in-answer-verifier sign-in-answer? sign-in-cancel! sign-in-failure-message
    sign-in-failure-why sign-in-failure? sign-in-form sign-in? start-sign-in))
  ("rally/private/windows/web-page.rkt"   ; a web page in a window of its own (#673): new
   ((rally/web-page)
    open-web-page open-web-text web-page-close! web-page-front! web-page-go! web-page-problem web-page-state web-page?))
  ("rally/private/windows/app.rkt"   ; a whole application from its parts (#734): new
   ((rally/app)
    app app-open app-opened app-run app? change-command change-command-result find-in-work in-files in-own-file opened-at opened-change! opened-commands
    opened-document opened-value opened-window opened-work opened? store?))
  ("rally/private/windows/scripts.rkt"   ; the recorder (#741): new
   ((rally/scripts)
    command-log command-log-clear! command-log? commands->data data->script done-step-author done-step-command done-step-shown done-step-time done-step-title
    done-step? script->command script->data script-ask script-id script-name script-part-ask? script-part-name script-part-prompt script-part-shown
    script-part? script-parts script-problems script-result script-run script? steps->script steps-done))
  ("rally/private/windows/document-set.rkt"   ; several documents in one window (#392): new
   ((rally/documents)
    document-set document-set-action document-set-close! document-set-front document-set-ids document-set-leave! document-set-menu document-set-new!
    document-set-open! document-set-recover! document-set-ref document-set-tab-title document-set? open-document-set-window))
  ("rally/private/windows/documents.rkt"   ; New, Open, Save, copies of unsaved work (#347): new
   ((rally/documents)
    document document-action document-check! document-close! document-kept document-leave! document-menu document-moved! document-new! document-not-kept
    document-open! document-path document-recover! document-save! document-save-as! document-save-copy! document-stamp document-title document-unsaved document? leave-documents!
    offer-recovery! open-document-window recoveries recovery-discard! recovery-path recovery-time recovery? write-file!))
  ("rally/private/windows/door-operations.rkt"
   ((rally/door rally/extensions)
    command-door-tool door-operation door-operation? door-operation-tool door-caller? door-caller-name door-caller-gone))
  ("rally/private/windows/door.rkt"
   ((rally/door)
    door-clients door-close! door-file door-port door-version door? open-door))
  ("rally/private/mechanisms/page-layout.rkt"   ; the paper of a text in pages (#436): new
   ((rally/editor)
    margin-text margin-text-decorations margin-text-document margin-text-name margin-text-on-change margin-text-on-selection margin-text?
    page-info-number page-info-section page-info-section-count page-info-section-page page-info-setup page-info-sheet page-info?
    page-line page-line-left page-line-middle page-line-right page-line?
    page-setup page-setup-first-number page-setup-foot page-setup-foot-separator page-setup-footer page-setup-footer-distance page-setup-header page-setup-header-distance page-setup-height page-setup-margins
    page-setup-scale page-setup-sections page-setup-width page-setup?))
  ("rally/private/windows/pages.rkt"
   ((rally/print)
    page-setup-dialog paginate)
   ((rally/editor)
    paginate-text))
  ("rally/private/windows/print.rkt"   ; the print dialog, and pages (#283): new
   ((rally/print)
    pages->pdf-soon paginate-text-soon print-pages!)
   ((rally/test)
    current-print-answer))
  ("rally/private/windows/window.rkt"
   ((rally)
    ask-choice call-after call-now call-soon choose-file datum->placement focus! host-screen host-screen-h host-screen-scale host-screen-w
    host-screen-work host-screen-x host-screen-y host-screen? open-window placement placement->datum placement-height placement-screen placement-state
    placement-width placement-x placement-y placement? request-clipboard-text screens set-app-name! set-clipboard-text! set-menu-bar!
    set-window-title! system-appearance wait-for-windows window-active? window-close! window-closed? window-content window-height window-placement
    window-request-close! window-resize! window-root window-set-fullscreen! window-to-front! window-width window?)
   ((rally/test)
    current-choice-answer current-file-choice current-host-loop headless-activate! headless-close-box! headless-control headless-window-key!
    headless-window-type! run-host-step! wait-for-answer window-menu-strip window-run-frame!)))

 ;; every element takes these options (docs/DESIGN.md 13.2)
 (stable-options key name role grow width height min-width min-height max-width max-height visible? enabled? tooltip keys style-class
   align-self grid-row grid-column row-span column-span)

 (stable
  ("Signals" rally
    (signal name equal?) signal? writable-signal? signal-ref signal-peek signal-set! signal-update! signal-post! (computed name equal?)
    (signal-map equal?) signal-observe! with-transaction while-attached!)
  ("Windows and the loop" rally
    (open-window title width height min-width min-height resizable? theme follow-appearance can-close? on-close owner modal? icon) window?
    window-close! window-closed? window-content window-to-front! wait-for-windows call-soon call-now call-after focus!
    (ask-choice title detail default until) (choose-file title directory name filters multiple?) request-clipboard-text set-clipboard-text!)
  ("Layout" rally
    (row gap align padding) (column gap align padding) stack (wrap-row gap line-gap align padding)
    (grid columns rows column-gap row-gap padding) fr (scroll-area scroll) (split-pane position min max orientation on-change)
    (reveal open? gap align padding))
  ("Controls" rally
    element? (text wrap? align font foreground) (button action) (icon-button action) (checkbox checked? on-change)
    (switch checked? on-change) (choice label selected on-change) (radio-group label selected on-change orientation)
    (slider value min max step format on-change orientation) slider-value (progress value)
    (number-field min max step decimals placeholder validate on-change on-enter)
    (text-field placeholder obscured? parse format validate on-change on-enter on-problem) text-field-text text-field-value
    (text-area on-change wrap? read-only? lines) text-area-text (combo-box placeholder format parse validate on-change)
    (tabs value on-change) (tab icon) toolbar (image size) (icon size) (canvas on-pointer on-key))
  ("Lists and data" rally
    (list-source label key icon detail cells enabled? separator?)
    (list-view source row row-height columns selected selection selected-keys on-select on-select-keys on-activate activate-on empty sorted on-sort)
    (tree label item-key icon leaf? selected on-select on-activate expanded on-expand) mutable-items items? items-count items-ref items->list
    items-set! items-insert! items-append! items-remove! items-move! items-reset! items-revision items-filter items-sort signal-view
    (keyed-view key) (task-view done pending failed) inputs)
  ("Look" rally
    light-theme dark-theme high-contrast-theme (system-theme accent density) (rally-theme scheme accent density))
  ("Drawing" rally/draw
    rect rect? rect-x rect-y rect-w rect-h (font family size weight slant) font? path fill-rect! fill-rounded-rect! fill-path! stroke-rect!
    stroke-rounded-rect! (stroke-line! cap dash) draw-label! draw-text-layout! text-size (lay-out-text width direction) styled-run
    text-layout-width text-layout-height (draw-image! part size) call-with-clip call-with-translation picture? (render-picture scale)
    read-picture write-picture picture-size)
  ("Tests" rally/test
    (find role name value states without) (find-all role name value states without) (click! button clicks mods) press! type!
    (wait-until what timeout) (make-headless width height theme) headless-frame! window-picture run-host-step! headless-close-box!
    current-choice-answer current-file-choice))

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
  (rally choice-selection "choice-selected, which is the choice itself")
  (rally radio-group-selection "radio-group-selected, which is the choice itself")
  (rally fluent-theme "rally-theme")
  (rally/test headless-picture "window-picture")
  (rally/test headless-bitmap "window-picture, a picture")
  (rally/editor inline-image-bitmap "inline-image-picture")
  (rally/editor rope-invariant-errors "rally-text, where it is for tests of the text model")
  (rally/editor rope-chunk-min "rally-text, where it is for tests of the text model")
  (rally/editor rope-chunk-max "rally-text, where it is for tests of the text model")
  (rally/editor rope-chunks "rally-text, where it is for tests of the text model")
  (rally/editor rope-leaf-count "rally-text, where it is for tests of the text model")
  (rally/editor rope-depth "rally-text, where it is for tests of the text model")
  (rally/editor decoration-set-depth "rally-text, where it is for tests of the text model")
  (rally/editor decoration-set-invariant-errors "rally-text, where it is for tests of the text model")
  (rally page-break "#:page-break-before? #t, on the element that starts the page")
  (rally page-break? "(property element 'page-break-before?), of rally/element"))

 (shadows-racket-base))
