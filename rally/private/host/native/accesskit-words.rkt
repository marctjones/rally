#lang racket/base
;; What AccessKit is told for each word of an accessibility tree (base/accessibility-words.rkt, rally #462), beside what
;; accesskit.rkt makes of the states.
;;
;;   (role->accesskit role)          AccessKit's Role
;;   accesskit-states                the states that are told, as flags or properties
;;   accesskit-actions               an action -> AccessKit's Action
;;   accesskit-passed-over           the states and actions that it is not told of, each with why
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
          'grid "grid" 'cell "cell" 'column-header "columnHeader" 'row-header "rowHeader"))
(define (role->accesskit r) (hash-ref accesskit-roles r "unknown"))

(define accesskit-states
  '(disabled busy invalid checked checkbox-role selected multiselectable expanded collapsed read-only multiline protected
    horizontal vertical sorted-ascending sorted-descending))
(define accesskit-actions
  (hasheq 'press 'click 'toggle 'click 'select 'click 'toggle-selected 'click 'focus 'focus 'expand 'expand 'collapse 'collapse
          'set-value 'setValue 'show-menu 'showContextMenu 'increment 'increment 'decrement 'decrement
          'set-selection 'setTextSelection 'replace-selection 'replaceSelectedText))

(define accesskit-passed-over
  (hasheq 'focused "the update names the node with the focus"
          'pressed "how it looks while the pointer is down"
          'has-popup "AccessKit's adapters pass none on; expanded and collapsed are told"
          'close "AccessKit has no such action; what can be closed has a button in it that does it"
          'submit "AccessKit has no such action; Return does it"))
