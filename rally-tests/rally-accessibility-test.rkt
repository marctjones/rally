#lang racket/base
;; Rally MVP 3 (issue #19): the accessibility foundation, platform-free. Every control reports a
;; role, name, value, states, bounds and actions; a session sends a bridge the tree, then only what
;; changed; a bridge's actions run as input would. Headless.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/accessibility.rkt"
         "../rally/private/runtime/accessibility-bridge.rkt"
         "../rally/private/paint-kit/base.rkt" "../rally/private/controls/simple.rkt" "../rally/private/elements/text-field.rkt"
         "../rally/private/controls/choice.rkt" "../rally/private/controls/menu.rkt" "../rally/private/elements/list-view.rkt"
         "../rally/private/theme/default.rkt" (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless))

(define (form)
  (define clicks 0)
  (define ok (button "OK" #:action (lambda () (set! clicks (add1 clicks)))))
  (define wrap (checkbox "Wrap lines"))
  (define name (text-field "Ada" #:name "Name"))
  (define mode (choice '("System" "Light" "Dark") #:name "Theme"))
  (define tree (list-view #:name "Files"
                           #:source (tree-source '(a b) (lambda (x) (if (eq? x 'a) '(a1 a2) '())))))
  (define top (column #:gap 4 (text "Settings") wrap name mode tree ok))
  (values top ok wrap name mode tree (lambda () clicks)))

(test-case "snapshot: roles, names, values, states, actions, extras"
  (define-values (top ok wrap name mode tree clicks) (form))
  (define hl (make-headless top #:width 300 #:height 400 #:theme light-theme))
  (headless-frame! hl)
  (check-equal?
   (accessibility-tree* top)
   '(group #f #f () () ()
           ((label "Settings" #f () () () ())
            (checkbox "Wrap lines" #f () (focus toggle) () ())
            (text-input "Name" "Ada" () (focus replace-selection set-selection set-value) () ())
            (combo-box "Theme" "System" (collapsed) (collapse expand focus press set-value) () ())
            (tree "Files" #f () (focus select) ((row-count . 2))
                  ((tree-item "a" #f (collapsed) (expand press select) ((level . 1) (position . 1) (set-size . 2) (row-index . 0)) ())
                   (tree-item "b" #f () (press select) ((level . 1) (position . 2) (set-size . 2) (row-index . 1)) ())))
            (button "OK" #f () (focus press) () ())))))

(test-case "bounds: surface coordinates, virtual rows inside their view"
  (define-values (top ok wrap name mode tree clicks) (form))
  (define hl (make-headless top #:width 300 #:height 400 #:theme light-theme))
  (headless-frame! hl)
  (define nodes (accessibility-nodes top))
  (define tnode (findf (lambda (n) (eq? (accessibility-node-role n) 'tree)) nodes))
  (check-equal? (accessibility-node-bounds tnode) (element-absolute-bounds tree))
  (define row-a (first (accessibility-node-children tnode)))
  (check-equal? (rect-y (accessibility-node-bounds row-a)) (+ (rect-y (element-absolute-bounds tree)) (rect-y (list-view-row-rect tree 0))))
  (check-equal? (rect-w (accessibility-node-bounds row-a)) (rect-w (element-absolute-bounds tree))))

(test-case "a session: the whole tree first, then only changes, removals and the focus"
  (define-values (top ok wrap name mode tree clicks) (form))
  (define hl (make-headless top #:width 300 #:height 400 #:theme light-theme))
  (headless-frame! hl)
  (define updates '())
  (define s (attach-accessibility! (headless-root hl) (lambda (u) (set! updates (cons u updates)))))
  (check-equal? (length updates) 1)
  (define first-u (car updates))
  (check-equal? (length (accessibility-update-nodes first-u)) 9 "window, 6 controls and 2 rows")
  (check-false (accessibility-update-focus first-u))
  (check-equal? (accessibility-update-root first-u) (element-id top))
  ;; nothing changed: nothing sent
  (headless-frame! hl)
  (check-equal? (length updates) 1)
  ;; a toggle: only the checkbox
  (headless-click! hl 20 (+ (rect-y (element-absolute-bounds wrap)) 5))
  (define u (car updates))
  (check-equal? (map accessibility-node-role (accessibility-update-nodes u)) '(checkbox))
  (check-equal? (accessibility-node-states (car (accessibility-update-nodes u))) '(checked focused))
  (check-equal? (accessibility-update-focus u) (element-id wrap))
  ;; typing: the field's value
  (root-focus! (headless-root hl) name)
  (headless-key! hl 'end)
  (headless-key! hl #\!)
  (define vals (for*/list ([u (in-list updates)] [n (in-list (accessibility-update-nodes u))]
                           #:when (eq? (accessibility-node-role n) 'text-input))
                 (accessibility-node-value n)))
  (check-equal? (car vals) "Ada!")
  ;; opening a branch: two new rows, the tree item's state
  (list-view-expand! tree 'a #t)
  (headless-frame! hl)
  (define u2 (car updates))
  (check-equal? (sort (map accessibility-node-name (filter (lambda (n) (eq? (accessibility-node-role n) 'tree-item)) (accessibility-update-nodes u2))) string<?)
                '("a" "a1" "a2" "b") "b moved down: its bounds changed")
  ;; closing it: the rows go away
  (list-view-expand! tree 'a #f)
  (headless-frame! hl)
  (check-equal? (length (accessibility-update-removed (car updates))) 2)
  (detach-accessibility! s)
  (define n (length updates))
  (list-view-expand! tree 'a #t)
  (headless-frame! hl)
  (check-equal? (length updates) n "detached: nothing more"))

(test-case "actions from a bridge run as input would"
  (define-values (top ok wrap name mode tree clicks) (form))
  (define hl (make-headless top #:width 300 #:height 400 #:theme light-theme))
  (headless-frame! hl)
  (define r (headless-root hl))
  (define s (attach-accessibility! r void))
  (check-true (accessibility-action! s (element-id ok) 'press))
  (check-equal? (clicks) 1 "press fires the click handler")
  (check-true (accessibility-action! s (element-id wrap) 'toggle))
  (check-true (property wrap 'checked?))
  (check-true (accessibility-action! s (element-id name) 'set-value "Grace"))
  (check-equal? (property name 'value) "Grace")
  (check-true (accessibility-action! s (element-id mode) 'set-value "Dark"))
  (check-equal? (choice-selected mode) "Dark")
  (check-true (accessibility-action! s (element-id ok) 'focus))
  (check-eq? (root-focused r) ok)
  (check-false (accessibility-action! s (element-id ok) 'toggle) "an action the node lacks")
  (check-false (accessibility-action! s 999999 'press) "an unknown node")
  ;; a tree row: expand, then select a child
  (define row-id (lambda (label)
                   (headless-frame! hl)
                   (for/first ([(id n) (in-hash (for/hasheqv ([id (in-list (accessibility-node-ids top))])
                                                  (values id #t)))]
                               #:when (let ([nd (accessibility-session-node s id)]) (and nd (equal? (accessibility-node-name nd) label))))
                     id)))
  (check-true (accessibility-action! s (row-id "a") 'expand))
  (check-equal? (rows-count (list-view-rows tree)) 4)
  (check-true (accessibility-action! s (row-id "a2") 'select))
  (check-equal? (property tree 'selected) 'a2)
  ;; the focus on a tree is its selected row
  (accessibility-action! s (element-id tree) 'focus)
  (headless-frame! hl)
  (check-equal? (accessibility-focus-id tree) (row-id "a2")))

(test-case "a disabled element offers no actions, nor do its rows, and offers them again once enabled (#68)"
  (define presses 0)
  (define b (button "Go" #:action (lambda () (set! presses (add1 presses)))))
  (define-values (top ok wrap name mode tree clicks) (form))
  (define box (column b top))
  (define hl (make-headless box #:width 300 #:height 400 #:theme light-theme))
  (headless-frame! hl)
  (define s (attach-accessibility! (headless-root hl) void))
  (define (actions el) (accessibility-node-actions (accessibility-session-node s (element-id el))))
  (define (row-actions)
    (for/list ([id (in-list (accessibility-node-children (accessibility-session-node s (element-id tree))))])
      (accessibility-node-actions (accessibility-session-node s id))))
  (check-false (andmap null? (row-actions)))
  (set-property! box 'enabled? #f)            ; an ancestor's counts too
  (headless-frame! hl)
  (check-equal? (actions b) '())
  (check-true (andmap null? (row-actions)))
  (check-false (accessibility-action! s (element-id b) 'press))
  (check-equal? presses 0)
  (set-property! box 'enabled? #t)
  (headless-frame! hl)
  (check-true (accessibility-action! s (element-id b) 'press))
  (check-equal? presses 1))

(test-case "menus: items are nodes with shortcuts; pressing one runs it; the overlay is in the window"
  (define ran #f)
  (define target (button "Target" #:context-menu
                         (lambda () (menu (list (menu-item "Copy" (lambda () (set! ran 'copy)) #:shortcut "Ctrl+C")
                                                    menu-separator
                                                    (menu-item "Paste" void #:enabled? #f))))))
  (define hl (make-headless (column target) #:width 300 #:height 200 #:theme light-theme))
  (headless-frame! hl)
  (define r (headless-root hl))
  (define updates '())
  (define s (attach-accessibility! r (lambda (u) (set! updates (cons u updates)))))
  (headless-right-click! hl 20 10)
  (define items (filter (lambda (n) (eq? (accessibility-node-role n) 'menu-item)) (accessibility-update-nodes (car updates))))
  (check-equal? (map (lambda (n) (list (accessibility-node-name n) (accessibility-node-states n) (accessibility-node-actions n) (accessibility-node-extras n))) items)
                '(("Copy" () (press select) ((position . 1) (set-size . 2) (shortcut . "Ctrl+C")))
                  ("Paste" (disabled) () ((position . 2) (set-size . 2)))))
  (check-true (accessibility-action! s (accessibility-node-id (first items)) 'press))
  (check-equal? ran 'copy)
  (headless-frame! hl)
  (check-equal? (length (accessibility-update-removed (car updates))) 3 "the menu and its two items went away"))
