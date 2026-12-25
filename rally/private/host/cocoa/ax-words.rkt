#lang racket/base
;; What macOS is told for each word of an accessibility tree (base/accessibility-words.rkt, rally #462). Platform-free, so that a
;; test on any system finds a word that nobody thought of here; accessibility.rkt answers with it.
;;
;;   (ax-role-of role)      the AX role          (ax-subrole-of role)   what the role alone does not say, or #f
;;   ax-states  ax-actions  the states and the actions that a client is told of or can ask for
;;   ax-passed-over         the states and actions that it is not, each with why
(provide ax-roles ax-role-of ax-subrole-of ax-states ax-actions ax-passed-over)

(define ax-roles
  (hasheq 'window "AXGroup"               ; the view stands for it, and the system has the window itself
          'group "AXGroup" 'generic-container "AXGroup" 'form "AXGroup" 'dialog "AXGroup" 'tab-panel "AXGroup" 'separator "AXGroup"
          'tooltip "AXHelpTag" 'scroll-area "AXScrollArea" 'toolbar "AXToolbar" 'splitter "AXSplitter"
          'label "AXStaticText" 'link "AXLink" 'image "AXImage" 'progress "AXProgressIndicator" 'slider "AXSlider"
          'button "AXButton" 'toggle-button "AXCheckBox" 'checkbox "AXCheckBox" 'switch "AXCheckBox"
          'radio-group "AXRadioGroup" 'radio-button "AXRadioButton" 'combo-box "AXPopUpButton" 'editable-combo-box "AXComboBox"
          'text-input "AXTextField" 'spin-button "AXTextField"
          'list "AXList" 'list-box "AXList" 'list-item "AXRow" 'list-box-option "AXRow" 'tree "AXOutline" 'tree-item "AXRow"
          'tab-list "AXTabGroup" 'tab "AXRadioButton"
          'menu-bar "AXMenuBar" 'menu "AXMenu" 'menu-item "AXMenuItem" 'menu-item-checkbox "AXMenuItem"
          'grid "AXTable" 'row "AXRow" 'cell "AXCell" 'column-header "AXCell" 'row-header "AXCell"))
(define (ax-role-of role) (hash-ref ax-roles role "AXGroup"))
(define (ax-subrole-of role) (case role [(switch) "AXSwitch"] [(toggle-button) "AXToggle"] [else #f]))

(define ax-states
  '(disabled checked selected multiselectable expanded has-popup read-only multiline protected horizontal vertical sorted-ascending sorted-descending))
(define ax-actions
  '(press toggle focus select toggle-selected expand show-menu increment decrement set-value set-selection replace-selection))
(define ax-passed-over
  (hasheq 'focused "macOS asks the window which element has the focus"
          'pressed "how it looks while the pointer is down"
          'busy "macOS has it for a web page's areas only"
          'invalid "the description says what is wrong"
          'collapsed "what is not expanded"
          'checkbox-role "a value of 0 says it"
          'collapse "a press does it"
          'close "what can be closed has a button in it that does it, or the system's own"
          'submit "Return does it"))
