#lang racket/base
;; What macOS is told for each word of an accessibility tree (base/accessibility-words.rkt, rally #462). Platform-free, so that a
;; test on any system finds a word that nobody thought of here; accessibility.rkt answers with it.
;; Which words are told is base/accessibility-policy.rkt's; this module spells them for NSAccessibility.
;;
;;   (ax-role-of role)      the AX role          (ax-subrole-of role)   what the role alone does not say, or #f
;;   ax-states  ax-actions  the states and the actions that a client is told of or can ask for
;;   (dialog-entered nodes parents from to)   the id of the dialog that the focus came into, or #f
;;   ax-action-names        an action -> its name, for those that AppKit has a name for and no method
;;   ax-passed-over         the states and actions that it is not, each with why
(require "../../base/accessibility-policy.rkt" "../../mechanisms/accessibility.rkt")
(provide dialog-entered progress-said? ax-roles ax-role-of ax-subrole-of ax-states ax-actions ax-action-names ax-passed-over)

(define ax-roles
  (hasheq 'window "AXGroup"               ; the view stands for it, and the system has the window itself
          'group "AXGroup" 'generic-container "AXGroup" 'form "AXGroup" 'dialog "AXSheet" 'tab-panel "AXGroup" 'separator "AXGroup"
          'tooltip "AXHelpTag" 'scroll-area "AXScrollArea" 'toolbar "AXToolbar" 'splitter "AXSplitter"
          'label "AXStaticText" 'link "AXLink" 'image "AXImage" 'progress "AXProgressIndicator" 'slider "AXSlider"
          'button "AXButton" 'toggle-button "AXCheckBox" 'checkbox "AXCheckBox" 'switch "AXCheckBox"
          'radio-group "AXRadioGroup" 'radio-button "AXRadioButton" 'combo-box "AXPopUpButton" 'editable-combo-box "AXComboBox"
          'text-input "AXTextField" 'spin-button "AXTextField"
          'list "AXList" 'list-box "AXList" 'list-item "AXRow" 'list-box-option "AXRow" 'tree "AXOutline" 'tree-item "AXRow"
          'tab-list "AXTabGroup" 'tab "AXRadioButton"
          'menu-bar "AXMenuBar" 'menu "AXMenu" 'menu-item "AXMenuItem" 'menu-item-checkbox "AXMenuItem"
          'grid "AXTable" 'row "AXRow" 'cell "AXCell" 'column-header "AXCell" 'row-header "AXCell"
          ;; AppKit names some of these and WebKit the others, which VoiceOver knows from web pages
          'heading "AXHeading" 'paragraph "AXStaticText" 'caption "AXStaticText" 'list-marker "AXListMarker"
          'document "AXGroup" 'article "AXGroup" 'figure "AXGroup" 'main "AXGroup" 'navigation "AXGroup" 'search "AXGroup" 'region "AXGroup"
          'alert "AXGroup" 'status "AXGroup" 'log "AXGroup" 'status-bar "AXGroup" 'application "AXGroup"
          'table "AXTable" 'meter "AXLevelIndicator" 'scroll-bar "AXScrollBar"
          'date-field "AXDateField" 'time-field "AXTimeField" 'color-well "AXColorWell" 'canvas "AXImage"))
(define (ax-role-of role) (hash-ref ax-roles role "AXGroup"))
(define ax-subroles
  (hasheq 'switch "AXSwitch" 'toggle-button "AXToggle" 'tree-item "AXOutlineRow" 'tab "AXTabButton"
          'main "AXLandmarkMain" 'navigation "AXLandmarkNavigation" 'search "AXLandmarkSearch" 'region "AXLandmarkRegion"
          'document "AXDocument" 'article "AXDocumentArticle" 'application "AXWebApplication"
          'alert "AXApplicationAlert" 'status "AXApplicationStatus" 'status-bar "AXApplicationStatus" 'log "AXApplicationLog"))
(define (ax-subrole-of role) (hash-ref ax-subroles role #f))

;; The actions that AppKit has only a name for.
(define ax-action-names
  (hasheq 'scroll-into-view "AXScrollToVisible" 'scroll-up "AXScrollUpByPage" 'scroll-down "AXScrollDownByPage"
          'scroll-left "AXScrollLeftByPage" 'scroll-right "AXScrollRightByPage"))
(define ax-states (policy-told-states 'cocoa))
(define ax-actions (policy-told-actions 'cocoa))
(define ax-passed-over (policy-passed-over 'cocoa))

;; Whether VoiceOver is to be told how far work has come: at its end, and else after a step of a tenth or more, five seconds apart. before: what
;; was said last or was there first, (cons percent when), when: in milliseconds. (rally #679)
(define (progress-said? before percent now)
  (define last (car before))
  (and (> percent last) (or (>= percent 100) (and (>= (- percent last) 10) (>= (- now (cdr before)) 5000)))))

;; The id of the dialog that the focus came into, when it has a title, or #f. VoiceOver says a title only of a window, and a dialog of Rally's is a
;; part of one. nodes: id -> node; parents: id -> the id of what it is in; from, to: where the focus was and is, or #f.
(define (dialog-entered nodes parents from to)
  (define (dialog-around id)
    (let loop ([id id])
      (define n (and id (hash-ref nodes id #f)))
      (and n (if (eq? (accessibility-node-role n) 'dialog) n (loop (hash-ref parents id #f))))))
  (define d (dialog-around to))
  (define title (and d (accessibility-node-name d)))
  (define before (and d (dialog-around from)))
  (and title (not (equal? title "")) (not (and before (eqv? (accessibility-node-id before) (accessibility-node-id d))))
       (accessibility-node-id d)))
