#lang racket/base
;; Rally MVP 3 (issue #19): the accessibility foundation, platform-free. Every control reports a
;; role, name, value, states, bounds and actions; a session sends a bridge the tree, then only what
;; changed; a bridge's actions run as input would. Headless.
(require rackunit racket/list
         "../geom.rkt" "../element.rkt" "../layout.rkt" "../root.rkt" "../items.rkt" "../a11y.rkt"
         "../accessibility.rkt"
         "../controls/base.rkt" "../controls/simple.rkt" "../controls/text-input.rkt"
         "../controls/chooser.rkt" "../controls/menu.rkt" "../controls/items-view.rkt"
         "../theme/default.rkt" "../host/headless.rkt")

(define (form)
  (define clicks 0)
  (define ok (button "OK" #:on-click (lambda (el e) (set! clicks (add1 clicks)))))
  (define wrap (checkbox "Wrap lines"))
  (define name (text-input "Ada" #:name "Name"))
  (define mode (chooser '("System" "Light" "Dark") #:name "Theme"))
  (define tree (items-view #:name "Files"
                           #:source (tree-source '(a b) (lambda (x) (if (eq? x 'a) '(a1 a2) '())))))
  (define top (stack #:gap 4 (label "Settings") wrap name mode tree ok))
  (values top ok wrap name mode tree (lambda () clicks)))

(test-case "snapshot: roles, names, values, states, actions, extras"
  (define-values (top ok wrap name mode tree clicks) (form))
  (define hl (make-headless top #:width 300 #:height 400 #:theme light-theme))
  (headless-frame! hl)
  (check-equal?
   (semantic-tree* top)
   '(group #f #f () () ()
           ((label "Settings" #f () () () ())
            (checkbox "Wrap lines" #f () (focus toggle) () ())
            (text-input "Name" "Ada" () (focus set-value) () ())
            (combo-box "Theme" "System" (collapsed) (collapse expand focus set-value) () ())
            (tree "Files" #f () (focus) ()
                  ((tree-item "a" #f (collapsed) (expand press select) ((level . 1) (position . 1) (set-size . 2)) ())
                   (tree-item "b" #f () (press select) ((level . 1) (position . 2) (set-size . 2)) ())))
            (button "OK" #f () (focus press) () ())))))

(test-case "bounds: surface coordinates, virtual rows inside their view"
  (define-values (top ok wrap name mode tree clicks) (form))
  (define hl (make-headless top #:width 300 #:height 400 #:theme light-theme))
  (headless-frame! hl)
  (define nodes (semantic-nodes top))
  (define tnode (findf (lambda (n) (eq? (a11y-node-role n) 'tree)) nodes))
  (check-equal? (a11y-node-bounds tnode) (element-absolute-bounds tree))
  (define row-a (first (a11y-node-children tnode)))
  (check-equal? (rect-y (a11y-node-bounds row-a)) (rect-y (element-absolute-bounds tree)))
  (check-equal? (rect-w (a11y-node-bounds row-a)) (rect-w (element-absolute-bounds tree))))

(test-case "a session: the whole tree first, then only changes, removals and the focus"
  (define-values (top ok wrap name mode tree clicks) (form))
  (define hl (make-headless top #:width 300 #:height 400 #:theme light-theme))
  (headless-frame! hl)
  (define updates '())
  (define s (attach-accessibility! (headless-root hl) (lambda (u) (set! updates (cons u updates)))))
  (check-equal? (length updates) 1)
  (define first-u (car updates))
  (check-equal? (length (a11y-update-nodes first-u)) 9 "window, 6 controls and 2 rows")
  (check-false (a11y-update-focus first-u))
  (check-equal? (a11y-update-root first-u) (element-id top))
  ;; nothing changed: nothing sent
  (headless-frame! hl)
  (check-equal? (length updates) 1)
  ;; a toggle: only the checkbox
  (headless-click! hl 20 (+ (rect-y (element-absolute-bounds wrap)) 5))
  (define u (car updates))
  (check-equal? (map a11y-node-role (a11y-update-nodes u)) '(checkbox))
  (check-equal? (a11y-node-states (car (a11y-update-nodes u))) '(checked focused))
  (check-equal? (a11y-update-focus u) (element-id wrap))
  ;; typing: the field's value
  (root-focus! (headless-root hl) name)
  (headless-key! hl 'end)
  (headless-key! hl #\!)
  (define vals (for*/list ([u (in-list updates)] [n (in-list (a11y-update-nodes u))]
                           #:when (eq? (a11y-node-role n) 'text-input))
                 (a11y-node-value n)))
  (check-equal? (car vals) "Ada!")
  ;; opening a branch: two new rows, the tree item's state
  (items-view-expand! tree 'a #t)
  (headless-frame! hl)
  (define u2 (car updates))
  (check-equal? (sort (map a11y-node-name (filter (lambda (n) (eq? (a11y-node-role n) 'tree-item)) (a11y-update-nodes u2))) string<?)
                '("a" "a1" "a2" "b") "b moved down: its bounds changed")
  ;; closing it: the rows go away
  (items-view-expand! tree 'a #f)
  (headless-frame! hl)
  (check-equal? (length (a11y-update-removed (car updates))) 2)
  (detach-accessibility! s)
  (define n (length updates))
  (items-view-expand! tree 'a #t)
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
  (check-true (prop-ref wrap 'checked?))
  (check-true (accessibility-action! s (element-id name) 'set-value "Grace"))
  (check-equal? (prop-ref name 'value) "Grace")
  (check-true (accessibility-action! s (element-id mode) 'set-value "Dark"))
  (check-equal? (prop-ref mode 'selection) 2)
  (check-true (accessibility-action! s (element-id ok) 'focus))
  (check-eq? (root-focused r) ok)
  (check-false (accessibility-action! s (element-id ok) 'toggle) "an action the node lacks")
  (check-false (accessibility-action! s 999999 'press) "an unknown node")
  ;; a tree row: expand, then select a child
  (define row-id (lambda (label)
                   (headless-frame! hl)
                   (for/first ([(id n) (in-hash (for/hasheqv ([id (in-list (semantic-node-ids top))])
                                                  (values id #t)))]
                               #:when (let ([nd (accessibility-node s id)]) (and nd (equal? (a11y-node-name nd) label))))
                     id)))
  (check-true (accessibility-action! s (row-id "a") 'expand))
  (check-equal? (rows-count (items-view-rows tree)) 4)
  (check-true (accessibility-action! s (row-id "a2") 'select))
  (check-equal? (prop-ref tree 'selected) 'a2)
  ;; the focus on a tree is its selected row
  (accessibility-action! s (element-id tree) 'focus)
  (headless-frame! hl)
  (check-equal? (semantic-focus-id tree) (row-id "a2")))

(test-case "menus: items are nodes with shortcuts; pressing one runs it; the overlay is in the window"
  (define ran #f)
  (define target (button "Target" #:context-menu
                         (lambda (el e) (menu (list (menu-item "Copy" (lambda () (set! ran 'copy)) #:shortcut "Ctrl+C")
                                                    menu-separator
                                                    (menu-item "Paste" void #:enabled? #f))))))
  (define hl (make-headless (stack target) #:width 300 #:height 200 #:theme light-theme))
  (headless-frame! hl)
  (define r (headless-root hl))
  (define updates '())
  (define s (attach-accessibility! r (lambda (u) (set! updates (cons u updates)))))
  (headless-right-click! hl 20 10)
  (define items (filter (lambda (n) (eq? (a11y-node-role n) 'menu-item)) (a11y-update-nodes (car updates))))
  (check-equal? (map (lambda (n) (list (a11y-node-name n) (a11y-node-states n) (a11y-node-actions n) (a11y-node-extras n))) items)
                '(("Copy" () (press) ((position . 1) (set-size . 2) (shortcut . "Ctrl+C")))
                  ("Paste" (disabled) () ((position . 2) (set-size . 2)))))
  (check-true (accessibility-action! s (a11y-node-id (first items)) 'press))
  (check-equal? ran 'copy)
  (headless-frame! hl)
  (check-equal? (length (a11y-update-removed (car updates))) 3 "the menu and its two items went away"))
