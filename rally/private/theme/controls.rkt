#lang racket/base
;; The look of each control (layer 5; docs/DESIGN.md §6): one element style per element type, each a definition of its own,
;; and the table of them, which every theme of default.rkt has. Colours, metrics and effects are named by their roles
;; (colors.rkt, default.rkt). It requires the modules of the controls for the names they declare that a style may use.
;;
;;   default-control-themes     type name -> rules
;;
;; The rules of a style apply in their order (the last match wins). Only what goes from one
;; place to another takes time (a switch, with its colours; what opens; progress; a list's selection mark and a wheel's notch);
;; elsewhere hover and press answer at once.
(require "../mechanisms/style.rkt" "../drawing/motion.rkt" (only-in "../drawing/effect.rkt" blur-filter) "../drawing/material.rkt"
         (only-in "../elements/slider.rkt" slider-style-names)
         (only-in "../elements/progress.rkt" progress-style-names)
         (only-in "../elements/text-field.rkt" text-field-style-names)
         (only-in "../elements/stepper.rkt" stepper-style-names)
         (only-in "../elements/text-view.rkt" text-view-style-names)
         (only-in "../elements/menu-strip.rkt" menu-strip-style-names)
         (only-in "../elements/dialog.rkt" dialog-layer-style-names)
         (only-in "../elements/dock.rkt" dock-tab-style-names)
         (only-in "../elements/tab-strip.rkt" strip-tab-style-names tab-strip-style-names)
         (only-in "../elements/grid-view.rkt" grid-view-style-names)
         (only-in "../elements/diagram/style-names.rkt" diagram-style-names)   ; not the diagram: few programs have one
         (only-in "../elements/list-view.rkt" list-view-style-names popup-list-style-names)
         (only-in "../controls/simple.rkt" checkbox-style-names switch-style-names radio-button-style-names)
         (only-in "../controls/menu.rkt" menu-style-names)
         (only-in "../elements/button.rkt" button-style-names)
         (only-in "../controls/icon-button.rkt" icon-button-style-names)
         (only-in "../controls/toolbar.rkt" toolbar-style-names))
(provide default-control-themes high-contrast-rules)

;; ---- texts and pictures ----------------------------------------------------------------------------------

(define text-theme
  (element-style [foreground 'text]
                 [#:class secondary foreground 'text-2]
                 [#:class heading font 'body-strong]
                 [#:class caption font 'caption foreground 'text-2]
                 [#:class subtitle font 'subtitle]
                 [#:class title font 'title]
                 ;; a status that matters: a find bar's count, a field's complaint
                 [#:class accent foreground 'accent-text]
                 [#:class error foreground 'error]
                 [#:states (disabled) foreground 'text-disabled]))

(define image-theme
  (element-style [foreground 'text]
                 [#:states (disabled) foreground 'text-disabled]))

;; ---- what is pressed -------------------------------------------------------------------------------------

(define button-theme
  (element-style #:for button
                 [background 'control border 'control-line foreground 'text radius 'radius-md padding-x 14]
                 [#:states (hover) background 'control-hover]
                 [#:states (pressed) background 'subtle-pressed foreground 'text-2]
                 [#:class accent background 'accent border 'accent foreground 'on-accent]
                 [#:class accent #:states (hover) background 'accent-hover border 'accent-hover]
                 [#:class accent #:states (pressed) background 'accent-pressed border 'accent-pressed]
                 ;; without a box, its colour tells it from a label
                 [#:class subtle background #f border #f foreground 'accent]
                 [#:class subtle #:states (hover) background 'subtle-hover border #f]
                 [#:class subtle #:states (pressed) background 'subtle-pressed border #f foreground 'accent]
                 ;; one that stays on, as a swatch or a day does: without these the chosen one looks like the others
                 [#:states (checked) background 'accent border 'accent foreground 'on-accent]
                 [#:states (checked hover) background 'accent-hover border 'accent-hover]
                 [#:states (checked pressed) background 'accent-pressed border 'accent-pressed foreground 'on-accent]
                 [#:class subtle #:states (checked) background 'selection border 'accent foreground 'on-selection]
                 [#:class subtle #:states (checked hover) background 'selection border 'accent foreground 'on-selection]
                 [#:class subtle #:states (checked pressed) background 'selection border 'accent foreground 'on-selection]
                 [#:states (disabled) background 'control-disabled border 'control-line foreground 'text-disabled]
                 [#:class subtle #:states (disabled) background #f border #f]
                 [#:class accent #:states (disabled) background 'accent-disabled border 'accent-disabled foreground 'on-accent-disabled]))

(define icon-button-theme
  (element-style #:for icon-button
                 [background #f border #f foreground 'text radius 'radius-md padding-x 4]
                 [#:states (hover) background 'subtle-hover]
                 [#:states (pressed) background 'subtle-pressed foreground 'text-2]
                 ;; on, it is tinted: quieter than a window's main button, which is filled
                 [#:states (checked) background 'selection foreground 'accent-on-selection]
                 [#:states (checked hover) background 'selection foreground 'accent-on-selection]
                 [#:states (checked pressed) background 'subtle-pressed foreground 'text]
                 [#:class accent background 'accent border 'accent foreground 'on-accent]
                 [#:states (disabled) background #f foreground 'text-disabled]))

(define checkbox-theme
  (element-style #:for checkbox
                 [foreground 'text radius 'radius-sm padding-x 4]
                 [#:states (disabled) foreground 'text-disabled]
                 [#:part box background 'control border 'stroke-strong foreground 'on-accent
                  radius 'radius-mark control-height 'mark-size]
                 [#:part box #:states (hover) background 'control-hover]
                 [#:part box #:states (pressed) background 'control-pressed]
                 [#:part box #:states (checked) background 'accent border 'accent]
                 [#:part box #:states (checked hover) background 'accent-hover border 'accent-hover]
                 [#:part box #:states (checked pressed) background 'accent-pressed border 'accent-pressed]
                 [#:part box #:states (disabled) background 'control-disabled border 'stroke]
                 [#:part box #:states (checked disabled) background 'text-disabled border 'text-disabled]))

(define switch-theme
  (element-style #:for switch
                 [foreground 'text radius 'radius-sm padding-x 4]
                 [#:states (disabled) foreground 'text-disabled]
                 [#:part box background 'control border 'stroke-strong foreground 'stroke-strong control-height 'mark-size transition (transition 'motion-fast)]
                 [#:part box #:states (hover) background 'control-hover]
                 [#:part box #:states (pressed) background 'control-pressed]
                 [#:part box #:states (checked) background 'accent border 'accent foreground 'on-accent]
                 [#:part box #:states (checked hover) background 'accent-hover border 'accent-hover]
                 [#:part box #:states (checked pressed) background 'accent-pressed border 'accent-pressed]
                 [#:part box #:states (disabled) background 'control-disabled border 'stroke foreground 'text-disabled]
                 [#:part box #:states (checked disabled) background 'text-disabled border 'text-disabled foreground 'on-accent]))

(define radio-button-theme
  (element-style #:for radio-button
                 [foreground 'text radius 'radius-sm padding-x 4]
                 [#:states (disabled) foreground 'text-disabled]
                 [#:part box background 'control border 'stroke-strong foreground 'on-accent control-height 'mark-size]
                 [#:part box #:states (hover) background 'control-hover]
                 [#:part box #:states (pressed) background 'control-pressed]
                 [#:part box #:states (checked) background 'accent border 'accent]
                 [#:part box #:states (checked hover) background 'accent-hover border 'accent-hover]
                 [#:part box #:states (checked pressed) background 'accent-pressed border 'accent-pressed]
                 [#:part box #:states (disabled) background 'control-disabled border 'stroke]
                 [#:part box #:states (checked disabled) background 'text-disabled border 'text-disabled]))

(define toolbar-theme
  (element-style #:for toolbar
                 [#:class status #:part band background 'window border 'divider]))

(define toolbar-separator-theme
  (element-style [border 'divider foreground #f]))   ; decorative: WCAG asks no contrast of it

;; ---- a value ---------------------------------------------------------------------------------------------

(define slider-theme
  (element-style #:for slider
                 [#:part track background 'strip-line]
                 [#:part fill background 'accent]
                 [#:part thumb background 'surface border 'stroke-strong foreground 'accent control-height 'mark-size]
                 [#:part thumb #:states (hover) foreground 'accent-hover]
                 [#:part thumb #:states (pressed) foreground 'accent-pressed]
                 [#:part track #:states (disabled) background 'stroke]
                 [#:part fill #:states (disabled) background 'text-disabled]
                 [#:part thumb #:states (disabled) border 'stroke foreground 'text-disabled]))

(define progress-theme
  (element-style #:for progress
                 [#:part track background 'strip-line]
                 [#:part fill background 'accent
                  transition (list (transition 'motion-fast #:of '(value)) (transition 'motion-loop #:of '(busy) #:easing 'linear))]
                 [#:part fill #:states (disabled) background 'text-disabled]))

(define stepper-theme
  (element-style #:for stepper
                 [background 'control border 'control-line radius 'radius-sm]
                 [#:part half background #f foreground 'text]
                 [#:part over background 'control-hover foreground 'text]
                 [#:part held background 'control-pressed foreground 'text-2]
                 [#:part disabled background #f foreground 'text-disabled]))

;; ---- where text is typed ---------------------------------------------------------------------------------

;; the ring of a text and of a grid's cell says where typing goes, however the focus came: in the accent on every system
(define text-field-theme
  (element-style #:for text-field
                 [background 'surface border 'stroke-strong foreground 'text radius 'radius-sm focus 'typing-ring focus-inner #f]
                 [#:states (hover) border 'text-2]
                 [#:states (focused) border 'stroke-strong]
                 [#:states (invalid) border 'error]
                 [#:states (disabled) background 'control-disabled border 'stroke foreground 'text-disabled]
                 [#:part selection background 'selection foreground 'on-selection]
                 [#:part placeholder foreground 'text-2]))

(define text-view-theme
  (element-style #:for text-view
                 [background 'surface foreground 'text focus 'typing-ring focus-inner #f]
                 [#:states (disabled) foreground 'text-disabled]
                 [#:class field border 'stroke-strong radius 'radius-sm]
                 [#:class field #:states (hover) border 'text-2]
                 [#:class field #:states (focused) border 'stroke-strong]
                 [#:class field #:states (disabled) background 'control-disabled border 'stroke]
                 [#:part selection background 'selection foreground 'on-selection]
                 [#:part table-line border 'stroke-strong]
                 [#:part table-guide border 'strip-line]
                 [#:part desk background 'window]
                 [#:part page background 'surface border 'stroke]
                 [#:part scroll-bar background 'stroke-strong]))

;; ---- choices and menus -----------------------------------------------------------------------------------

(define choice-theme
  (element-style [background 'control border 'control-line foreground 'text radius 'radius-sm padding-x 10]
                 [#:states (hover) background 'control-hover]
                 [#:states (pressed) background 'subtle-pressed]
                 [#:states (disabled) background 'control-disabled foreground 'text-disabled]))

;; a list in a popup (a choice's): a surface with a border
(define popup-list-theme
  (element-style #:for popup-list
                 [background 'surface border 'stroke foreground 'text radius 'radius-overlay padding-x 'list-inset shadow 'shadow-flyout]
                 [#:part hover background 'row-hover foreground 'text radius 'radius-md]
                 [#:part selected background 'selection foreground 'on-selection radius 'radius-md]
                 [#:part selected #:states (focused) background 'row-selection foreground 'on-row-selection radius 'radius-md]
                 [#:part selected-hover background 'selection foreground 'on-selection radius 'radius-md]
                 [#:part selected-hover #:states (focused) background 'row-selection foreground 'on-row-selection radius 'radius-md]
                 [#:part indicator background 'accent]
                 [#:part scroll-bar background 'stroke-strong]
                 [#:part disabled foreground 'text-disabled]))

(define menu-theme
  (element-style #:for menu
                 [background 'surface border 'stroke foreground 'text radius 'radius-overlay padding-x 'list-inset shadow 'shadow-flyout]
                 [#:part selected background 'row-hover foreground 'text radius 'radius-sm]   ; on the surface, as a list's row is
                 [#:part detail foreground 'text-2]
                 [#:part disabled foreground 'text-disabled]))

;; a drawn menu bar (Windows, Linux): the band and its bottom line, a title's highlight
(define menu-strip-theme
  (element-style #:for menu-strip
                 [background #f border 'divider foreground 'text radius 'menu-title-radius control-height 'menu-bar-height]
                 [#:part title control-height 'menu-title-height padding-x 'menu-title-padding]
                 [#:part hover background 'subtle-hover foreground 'text]
                 [#:part open background 'subtle-pressed foreground 'text]))

;; ---- lists, tabs and the data grid -----------------------------------------------------------------------

(define list-view-theme
  (element-style #:for list-view
                 [background 'surface border 'stroke foreground 'text radius 'radius-sm padding-x 'list-inset
                  transition (transition 'motion-fast #:of '(scroll))]
                 [#:states (disabled) foreground 'text-disabled]
                 [#:part hover background 'row-hover foreground 'text]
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
                 [#:part disabled foreground 'text-disabled]))

;; a stack, which draws nothing
(define tabs-theme
  (element-style))

;; the chosen tab has one mark (rally #1016): the strip's line beside it, or, in a theme whose axis 'tab-indicator is 'pill, a ground of its own
(define tab-strip-theme
  (element-style #:for tab-strip
                 [background #f border #f]
                 [#:part indicator background 'accent transition (transition 'motion-fast #:of '(place))]))
(define strip-tab-theme
  (element-style #:for strip-tab
                 [background #f border #f foreground 'text-2 radius 'radius-md]
                 [#:states (disabled) foreground 'text-disabled]
                 [#:part hover background 'subtle-hover foreground 'text]
                 [#:part selected background 'surface foreground 'text font 'body-strong]
                 [#:part close-hover background 'subtle-pressed foreground 'text]))

;; a diagram: parts on the surface, lines between them
(define diagram-theme
  (element-style #:for diagram
                 [background 'surface border 'stroke foreground 'text radius 'radius-sm]
                 [#:states (disabled) foreground 'text-disabled]
                 [#:part part background 'control border 'stroke-strong foreground 'text radius 'radius-md]
                 [#:part part #:states (disabled) foreground 'text-disabled]
                 [#:part hover border 'text-2]
                 [#:part selected border 'text-2]
                 [#:part selected #:states (focused) border 'accent]
                 [#:part detail foreground 'text-2 font 'caption]
                 [#:part line border 'stroke-strong foreground 'text-2]
                 [#:part scroll-bar background 'stroke-strong]))

;; the data grid: cells on the surface, lines between them, letters and numbers in a band
(define grid-view-theme
  (element-style #:for grid-view
                 [background 'surface border 'stroke foreground 'text focus 'typing-ring focus-inner #f
                  transition (transition 'motion-fast #:of '(scroll))]
                 [#:states (disabled) foreground 'text-disabled]
                 [#:part gridline border 'divider]
                 [#:part heading background 'control foreground 'text-2 border 'stroke]
                 [#:part heading-selected background 'subtle-pressed foreground 'text]
                 [#:part header font 'body-strong]
                 [#:part row-header background 'control font 'body-strong]
                 [#:part section background 'subtle-hover font 'body-strong]
                 [#:part selected background 'selection foreground 'on-selection]
                 [#:part active border 'text-2]
                 [#:part editor background 'surface border 'accent foreground 'text radius 0]
                 [#:part editor-selection background 'selection foreground 'on-selection]
                 ; it lies on the headings' ground, where stroke-strong shows too little
                 [#:part scroll-bar background 'text-2]))

;; ---- what holds other elements ---------------------------------------------------------------------------

(define reveal-theme
  (element-style [transition (transition 'motion-normal #:of '(open))]))

(define scroll-area-theme
  (element-style [border 'stroke-strong]))

(define split-divider-theme
  (element-style [background 'divider]
                 [#:states (hover) background 'stroke-strong]
                 [#:states (pressed) background 'accent]
                 [#:states (focused) background 'accent]))

;; for a program's own panel at the side of a window, (column #:style 'sidebar ...): the system's glass, where it has any
(define sidebar-theme
  (element-style [background (material 'sidebar #:fallback 'surface)]))

;; the dock: a strip's tabs are drawn as tabs' are, with a bar and a mark for a drop
(define dock-strip-theme
  (element-style [border #f]))

(define dock-tab-theme
  (element-style #:for dock-tab
                 [foreground 'text-2 radius 'radius-md]
                 [#:states (disabled) foreground 'text-disabled]
                 [#:part hover background 'subtle-hover foreground 'text radius 'radius-md]
                 [#:part selected background 'surface foreground 'text font 'body-strong radius 'radius-md]
                 [#:part close-hover background 'subtle-pressed foreground 'text]
                 [#:part indicator background 'accent]))

(define dock-divider-theme
  (element-style [background 'divider]
                 [#:states (hover) background 'stroke-strong]
                 [#:states (pressed) background 'accent]
                 [#:states (focused) background 'accent]))

(define dock-hint-theme
  (element-style [border 'accent]))

;; ---- above the window ------------------------------------------------------------------------------------

;; the box of a dialog throws the shadow; the layer it is on draws both
(define dialog-theme
  (element-style [shadow 'shadow-flyout shadow-radius 'radius-overlay]))

;; glass over the window, which is still while the dialog is open, and the scrim on it
(define dialog-layer-theme
  (element-style #:for dialog-layer [background (material (list (blur-filter 8)) #:fallback #f)]
                 [#:part scrim background 'smoke]
                 [#:part box background 'window border 'stroke foreground 'text radius 'radius-overlay]))

;; its painter has its own colours (tooltip.rkt); this is its shadow
(define tooltip-theme
  (element-style [shadow 'shadow-card shadow-radius 'radius-md]))
;; ---- the table ------------------------------------------------------------------------------------------

(define default-control-themes
  (hasheq
   'text text-theme
   'image image-theme
   'button button-theme
   'icon-button icon-button-theme
   'checkbox checkbox-theme
   'switch switch-theme
   'radio-button radio-button-theme
   'toolbar toolbar-theme
   'toolbar-separator toolbar-separator-theme
   'slider slider-theme
   'progress progress-theme
   'stepper stepper-theme
   'text-field text-field-theme
   'text-view text-view-theme
   'choice choice-theme
   'popup-list popup-list-theme
   'menu menu-theme
   'menu-strip menu-strip-theme
   'diagram diagram-theme
   'list-view list-view-theme
   'tabs tabs-theme
   'tab-strip tab-strip-theme
   'strip-tab strip-tab-theme
   'grid-view grid-view-theme
   'reveal reveal-theme
   'scroll-area scroll-area-theme
   'split-divider split-divider-theme
   'sidebar sidebar-theme
   'dock-strip dock-strip-theme
   'dock-tab dock-tab-theme
   'dock-divider dock-divider-theme
   'dock-hint dock-hint-theme
   'dialog dialog-theme
   'dialog-layer dialog-layer-theme
   'tooltip tooltip-theme))

;; What high contrast adds. Its grounds are all one colour, so what is told by a fill in light and dark is told there by a line. A button's outline is the effect control-line, which only high contrast has.
(define high-contrast-rules
  (hasheq
   'progress (element-style #:for progress [#:part track background 'control border 'stroke-strong])
   'dock-strip (element-style [border 'strip-line])
   'tab-strip (element-style #:for tab-strip [border 'strip-line])
   'strip-tab (element-style #:for strip-tab [#:part selected border 'stroke-strong])))
