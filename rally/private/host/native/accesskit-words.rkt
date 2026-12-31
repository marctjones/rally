#lang racket/base
;; What AccessKit is told for each word of an accessibility tree (base/accessibility-words.rkt, rally #462), beside what
;; accesskit.rkt makes of the states. Which words are told is base/accessibility-policy.rkt's; this module spells them.
;;
;;   (role->accesskit role)          AccessKit's Role
;;   accesskit-states                the states that are told, as flags or properties
;;   accesskit-actions               an action -> AccessKit's Action
;;   accesskit-passed-over           the states and actions that it is not told of, each with why
(require racket/list "../../base/accessibility-policy.rkt")
(provide accesskit-roles role->accesskit accesskit-states accesskit-actions accesskit-passed-over)

(define accesskit-roles
  (hasheq 'button "button" 'toggle-button "button" 'checkbox "checkBox" 'text-input "textInput"
          'label "label" 'image "image" 'list "list" 'list-box "listBox" 'list-item "listItem" 'list-box-option "listBoxOption"
          'tree "tree" 'tree-item "treeItem" 'row "row" 'menu "menu" 'menu-item "menuItem" 'menu-bar "menuBar"
          'menu-item-checkbox "menuItemCheckBox"
          'tab-list "tabList" 'tab "tab" 'tab-panel "tabPanel" 'toolbar "toolbar" 'separator "splitter" 'splitter "splitter"
          'scroll-area "scrollView" 'form "form" 'combo-box "comboBox" 'editable-combo-box "editableComboBox" 'group "group" 'generic-container "genericContainer"
          'window "window" 'link "link" 'dialog "dialog" 'slider "slider" 'spin-button "spinButton" 'progress "progressIndicator" 'switch "switch"
          'radio-group "radioGroup" 'radio-button "radioButton" 'tooltip "tooltip"
          'grid "grid" 'cell "cell" 'column-header "columnHeader" 'row-header "rowHeader"
          'heading "heading" 'paragraph "paragraph" 'document "document" 'article "article" 'figure "figure" 'caption "caption" 'list-marker "listMarker"
          'table "table" 'main "main" 'navigation "navigation" 'search "search" 'region "region"
          'alert "alert" 'status "status" 'log "log" 'meter "meter" 'scroll-bar "scrollBar"
          'status-bar "status"      ; AccessKit has one word for both, which AT-SPI and UI Automation are told as a status bar
          'date-field "dateInput" 'time-field "timeInput" 'color-well "colorWell" 'application "application" 'canvas "canvas"))
(define (role->accesskit r) (hash-ref accesskit-roles r "unknown"))

(define accesskit-action-spelling
  (hasheq 'press 'click 'toggle 'click 'select 'click 'focus 'focus 'expand 'expand 'collapse 'collapse
          'set-value 'setValue 'show-menu 'showContextMenu 'increment 'increment 'decrement 'decrement
          'set-selection 'setTextSelection 'replace-selection 'replaceSelectedText
          'close 'customAction
          'scroll-into-view 'scrollIntoView 'scroll-up 'scrollUp 'scroll-down 'scrollDown 'scroll-left 'scrollLeft 'scroll-right 'scrollRight
          'set-scroll-offset 'setScrollOffset))

(define accesskit-states (policy-told-states 'accesskit))
(define accesskit-actions
  (for/hasheq ([a (in-list (policy-told-actions 'accesskit))])
    (values a (hash-ref accesskit-action-spelling a))))
(define accesskit-passed-over (policy-passed-over 'accesskit))
