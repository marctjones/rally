#lang racket/base
;; Rally MVP 3 (issue #19): the accessibility foundation, platform-free. Every control reports a
;; role, name, value, states, bounds and actions; a session sends a bridge the tree, then only what
;; changed; a bridge's actions run as input would. Headless.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/accessibility.rkt"
         "../rally/private/runtime/accessibility-bridge.rkt"
         "../rally/private/paint-kit/base.rkt" "../rally/private/controls/simple.rkt" "../rally/private/elements/text-field.rkt"
         "../rally/private/controls/choice.rkt" "../rally/private/controls/menu.rkt" "../rally/private/elements/list-view.rkt"
         (only-in "../rally/private/elements/image.rkt" canvas) (only-in "../rally/private/elements/progress.rkt" progress) (only-in "../rally/private/elements/scroll-area.rkt" scroll-area scroll-area-scroll-to!)
         (only-in "../rally/private/tree/signal.rkt" signal signal-set!) (only-in "../rally/private/controls/tabs.rkt" tab)
         "../rally/private/controls/number-field.rkt" "../rally/private/controls/combo-box.rkt" "../rally/private/controls/record-form.rkt" "../rally/private/base/record.rkt" (only-in "../rally/private/elements/dialog.rkt" dialog)
         "../rally/private/tree/text-span.rkt" "../rally/private/runtime/root-text.rkt" (only-in "../rally/private/tree/semantics.rkt" semantics-states)
         "../rally-kit/pager.rkt" "../rally-kit/wizard.rkt" "../rally-kit/breadcrumb.rkt"
         "../rally-kit/notice-area.rkt" "../rally-kit/info-bar.rkt" "../rally-kit/failure-bar.rkt" "../rally-kit/console.rkt" "../rally-kit/nav-sidebar.rkt" "../rally-kit/calendar.rkt" "../rally-kit/time-picker.rkt" "../rally-kit/color-picker.rkt"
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
            (tree "Files" #f () (focus realize-row select) ((row-count . 2))
                  ((tree-item "a" #f (collapsed) (expand press scroll-into-view select) ((level . 1) (position . 1) (set-size . 2) (row-index . 0)) ())
                   (tree-item "b" #f () (press scroll-into-view select) ((level . 1) (position . 2) (set-size . 2) (row-index . 1)) ())))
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

;; ---- the roles of a page (P3-1) ---------------------------------------------------------------------

;; el in a window: every node of it, as the window has them
(define (nodes-in el #:width [w 400] #:height [h 300])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (headless-frame! hl)
  (let all ([n (window-node (headless-root hl))]) (cons n (append-map all (accessibility-node-children n)))))
(define (roles-in el . size) (map accessibility-node-role (keyword-apply nodes-in '() '() el size)))
(define (of-role ns role) (or (findf (lambda (n) (eq? (accessibility-node-role n) role)) ns) (error 'of-role "none is ~a, of ~a" role (map accessibility-node-role ns))))
(define (extra n k) (let ([x (assq k (accessibility-node-extras n))]) (and x (cdr x))))

(test-case "a heading says its level, and without one it is of the second"
  (define ns (nodes-in (column (text "Report" #:role 'heading #:level 1) (text "Costs" #:role 'heading) (text "plain"))))
  (check-equal? (for/list ([n (in-list ns)] #:when (eq? (accessibility-node-role n) 'heading)) (cons (accessibility-node-name n) (extra n 'level)))
                '(("Report" . 1) ("Costs" . 2)))
  (check-false (extra (of-role ns 'label) 'level))
  (check-exn exn:fail:contract? (lambda () (text "a" #:level 7))))

(test-case "what the elements are is said in the new words"
  (check-not-false (of-role (nodes-in (canvas void #:name "A chart")) 'canvas))
  (check-not-false (of-role (nodes-in (progress #:value 1/2 #:role 'meter)) 'meter))
  (check-not-false (of-role (nodes-in (info-bar "Read-only")) 'status))
  (check-not-false (of-role (nodes-in (console (make-transcript #:prompt #f))) 'log))
  (check-not-false (of-role (nodes-in (date-picker #:name "Due")) 'date-field))
  (check-not-false (of-role (nodes-in (time-picker #:name "Starts")) 'time-field))
  (check-not-false (of-role (nodes-in (color-picker)) 'color-well))
  (define side (of-role (nodes-in (nav-sidebar (list (tab "One" (text "1"))))) 'navigation))
  (check-equal? (map accessibility-node-role (accessibility-node-children side)) '(list) "the landmark is round the list, and the page is outside it"))

(test-case "a notice is a status, and of an error an alert that is said at once"
  (define said (signal #f))
  (define el (notice-area said (text "The page")))
  (define hl (make-headless el #:width 400 #:height 300 #:theme light-theme))
  (define (show! n)
    (signal-set! said n) (headless-frame! hl)
    (for/first ([n (in-list (let all ([n (window-node (headless-root hl))]) (cons n (append-map all (accessibility-node-children n)))))]
                #:when (memq (accessibility-node-role n) '(status alert)))
      (cons (accessibility-node-role n) (accessibility-node-live n))))
  (check-equal? (show! (notice "Deleted")) '(status . polite))
  (check-equal? (show! (notice "It could not be sent" #:kind 'error)) '(alert . assertive)))

(test-case "a scroll area has its bars after what it holds, each with how far along it is"
  (define area (scroll-area (column (for/list ([i (in-range 40)]) (text (number->string i))))))
  (define hl (make-headless area #:width 200 #:height 100 #:theme light-theme))
  (headless-frame! hl)
  (define (bar) (last (accessibility-node-children (accessibility-root area))))
  (check-equal? (list (accessibility-node-role (bar)) (accessibility-node-value (bar)) (accessibility-node-states (bar)) (extra (bar) 'max)) '(scroll-bar 0 (vertical) 100))
  (define id (accessibility-node-id (bar)))
  (scroll-area-scroll-to! area 100000) (headless-frame! hl)
  (check-equal? (accessibility-node-value (bar)) 100)
  (check-equal? (accessibility-node-id (bar)) id)
  (check-false (memq 'scroll-bar (roles-in (scroll-area (text "short"))))))

(test-case "a window is one whatever its content says that it is"
  (define ns (nodes-in (column #:role 'document #:name "Letter" (text "Dear Ada"))))
  (check-equal? (map accessibility-node-role ns) '(window document label))
  (check-equal? (map accessibility-node-role (nodes-in (column (text "plain")))) '(group label) "a container stands for the window"))

;; ---- the states of a page (P3-2) --------------------------------------------------------------------

(define-record server
  [name "Name" (text-value)]
  [port "Port" (number-value #:min 1 #:max 65535)]
  [secure? "Encrypt" (boolean-value)]
  [host "Host" (text-value #:validate (lambda (s) (and (string=? s "") "A server has a host")))]
  [kind "Kind" (choice-value '("a" "b"))])
(define (states-of ns role) (accessibility-node-states (of-role ns role)))

(test-case "a check box that is neither on nor off is mixed, and a press turns it on"
  (define changes '())
  (define box (checkbox "All" #:checked? 'mixed #:on-change (lambda (v) (set! changes (cons v changes)))))
  (define hl (make-headless box #:width 200 #:height 60 #:theme light-theme))
  (headless-frame! hl)
  (define s (attach-accessibility! (headless-root hl) void))
  (check-equal? (semantics-states (element-semantics box)) '(mixed))
  (accessibility-action! s (element-id box) 'toggle)
  (check-equal? changes '(#t))
  (check-equal? (semantics-states (element-semantics box)) '(checked))
  (define rows (nodes-in (list-view (list-source '(a b c) #:label symbol->string #:checked? (lambda (x) (case x [(a) 'mixed] [(b) 'on] [else 'off])) #:current? (lambda (x) (eq? x 'b))))))
  (check-equal? (map accessibility-node-states (filter (lambda (n) (eq? (accessibility-node-role n) 'list-item)) rows)) '((mixed) (checked current) (checkbox-role))))

(test-case "a field that has to be filled in says so: by its own word, or by a record's"
  (for ([f (in-list (list (text-field "" #:name "A" #:required? #t) (choice '("a") #:name "B" #:required? #t)))])
    (check-not-false (memq 'required (semantics-states (element-semantics f)))))
  (check-not-false (memq 'required (states-of (nodes-in (number-field 1 #:name "C" #:required? #t)) 'spin-button)))
  (check-not-false (memq 'required (states-of (nodes-in (combo-box "" '("x") #:name "D" #:required? #t)) 'editable-combo-box)))
  (define ns (nodes-in (record-form server-record (server "" 80 #f "mine" "a"))))
  (check-equal? (for/list ([n (in-list ns)] #:when (memq 'required (accessibility-node-states n))) (accessibility-node-name n)) '("Port" "Host" "Kind")))

(test-case "a link that was followed is visited, also when the program makes its list again"
  (define content (signal (list "See " (text-link "the plan" void) " and " (text-link "the plan" void))))
  (define el (text content))
  (define hl (make-headless el #:width 400 #:height 60 #:theme light-theme))
  (headless-frame! hl)
  (define s (attach-accessibility! (headless-root hl) void))
  (define (visited) (map (lambda (l) (semantics-states (element-semantics l))) (element-children el)))
  (check-equal? (visited) '(() ()))
  (accessibility-action! s (element-id (second (element-children el))) 'press)
  (check-equal? (visited) '(() (visited)))
  (signal-set! content '("nothing")) (headless-frame! hl)
  (signal-set! content (list (text-link "the plan" void) (text-link "the plan" void))) (headless-frame! hl)
  (check-equal? (visited) '(() (visited))))

(test-case "a dialog is modal"
  (check-not-false (memq 'modal (states-of (nodes-in (column (dialog #:title "Sure?" #:open? #t #:on-dismiss void (text "Really")))) 'dialog))))

(test-case "of several, the one that the person is at is current"
  (define (currents el)
    (for/list ([n (in-list (nodes-in el))] #:when (memq 'current (accessibility-node-states n))) (accessibility-node-name n)))
  (check-equal? (currents (pager (list (text "a") (text "b")) #:selection 1)) '("2 of 2"))
  (check-equal? (currents (wizard (list (wizard-step "Name" (lambda () (text "a")))))) '("Step 1 of 1: Name"))
  (check-equal? (currents (breadcrumb '("Home" "Letters"))) '("Letters"))
  (check-equal? (currents (nav-sidebar (list (tab "One" (text "1")) (tab "Two" (text "2"))) #:selection 1)) '("Two"))
  (check-equal? (length (currents (calendar))) 1 "today"))

(test-case "what is hidden names another and is not read"
  (define hint (text "At least eight" #:key 'hint #:states '(hidden)))
  (define el (column hint (text-field "" #:name "Password" #:described-by '(hint))))
  (define hl (make-headless el #:width 400 #:height 100 #:theme light-theme))
  (headless-frame! hl)
  (define ns (accessibility-node-children (window-node (headless-root hl))))
  (check-equal? (accessibility-node-states (of-role ns 'label)) '(hidden))
  (check-equal? (extra (of-role ns 'text-input) 'description) "At least eight")
  (check-false (regexp-match? #rx"eight" (root-text-string (root->text (headless-root hl))))))
