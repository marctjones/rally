#lang racket/base
;; Actions (docs/DESIGN.md §11, rally #121): one list of actions makes a menu bar, a toolbar and a
;; context menu, and the three agree on titles, shortcuts and what is enabled. Headless.
(require rackunit racket/list
         "../rally/private/tree/element-author.rkt" (except-in "../rally/private/tree/action.rkt" action) (only-in (submod "../rally/private/tree/action.rkt" checked) action) "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/menu-bar.rkt"
         "../rally/private/mechanisms/accessibility.rkt" "../rally/private/base/geom.rkt" (only-in "../rally/private/tree/clipboard.rkt" current-clipboard memory-clipboard request-clipboard)
         "../rally/private/elements/text-field.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/elements/grid-view.rkt" "../rally/private/mechanisms/grid-source.rkt"
         (only-in "../rally-text/state.rkt" editor-state-string) (only-in "../rally/private/tree/key-profile.rkt" default-text-keymap)
         "../rally/private/elements/button.rkt" "../rally/private/elements/menu-strip.rkt" "../rally/private/controls/toolbar.rkt" "../rally/private/controls/menu.rkt"
         "../rally/private/controls/icon-button.rkt" "../rally/private/theme/default.rkt" (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless))

;; what a paste would get: these clipboards answer at once
(define (clip) (define got 'none) (request-clipboard '(text) (lambda (form s) (set! got s))) got)
(define ran '())
(define (note id) (lambda () (set! ran (cons id ran))))
(define dirty? (signal #f))
(define save (action 'save "&Save" #:keys '((meta #\s)) #:enabled? dirty? #:run (note 'save)))
(define close (action 'close "Close" #:keys '((meta #\w)) #:run (note 'close)))
(define commands (list save menu-separator close))

(define (window)
  (define bar (apply toolbar commands))
  (define body (column #:grow 1 #:context-menu commands bar (button "Elsewhere")))
  (define f (menu-bar-frame body #:bar (menu-bar (bar-menu "File" commands)) #:os 'unix))
  (values f bar body (make-headless f #:width 400 #:height 300 #:theme light-theme)))
(define (center el) (let ([b (element-absolute-bounds el)]) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2)))))

(test-case "the menu bar, a toolbar and a context menu from one list"
  (define-values (f bar body hl) (window))
  (define r (headless-root hl))
  (define strip (menu-bar-frame-strip f))
  ;; the toolbar: a button each, named by the title without its mark, and a divider
  (define buttons (filter button? (element-children bar)))
  (check-equal? (map (lambda (b) (second (accessibility-tree b))) buttons) '("Save" "Close"))
  (check-equal? (map element-enabled? buttons) '(#f #t))
  (check-equal? (length (element-children bar)) 3)
  ;; the menu bar's menu
  (headless-key! hl #\f #:mods '(alt))
  (define (shown m) (for/list ([e (in-list (menu-entries m))])
                      (if (menu-item? e) (list (menu-item-label e) (menu-item-enabled? e)) e)))
  (check-equal? (shown (menu-strip-open-menu strip)) '(("&Save" #f) separator ("Close" #t)))
  (check-equal? (menu-item-shortcut (first (menu-entries (menu-strip-open-menu strip)))) "Ctrl+S")
  (headless-key! hl 'escape) (headless-key! hl 'escape)
  ;; the context menu, from the list itself
  (define-values (x y) (center body))
  (headless-right-click! hl x y)
  (define ctx (first (root-overlays r)))
  (check-equal? (shown ctx) '(("&Save" #f) separator ("Close" #t)))
  (menu-activate! ctx 2)
  (check-equal? ran '(close))
  ;; enabling the action reaches all three, and its key in the bar
  (check-false (headless-key! hl #\s #:mods '(control)))
  (signal-set! dirty? #t)
  (headless-frame! hl)
  (check-equal? (map element-enabled? buttons) '(#t #t))
  (check-true (headless-key! hl #\s #:mods '(control)))
  (check-equal? ran '(save close))
  (headless-right-click! hl x y)
  (check-equal? (shown (first (root-overlays r))) '(("&Save" #t) separator ("Close" #t)))
  (menu-activate! (first (root-overlays r)) 0)
  (define-values (bx by) (center (first buttons)))
  (headless-click! hl bx by)
  (check-equal? ran '(save save save close)))

(test-case "an icon button takes its name from its action"
  (define b (icon-button 'save #:action save))
  (check-equal? (second (accessibility-tree b)) "Save")
  (check-equal? (property b 'tooltip) "Save"))

(test-case "a thunk may give the list, or #f for no menu"
  (define which (box commands))
  (define b (button "B" #:context-menu (lambda () (unbox which))))
  (define hl (make-headless (column #:align 'start b) #:theme light-theme))
  (define-values (x y) (center b))
  (headless-right-click! hl x y)
  (check-equal? (length (root-overlays (headless-root hl))) 1)
  (headless-key! hl 'escape)
  (set-box! which #f)
  (headless-right-click! hl x y)
  (check-equal? (root-overlays (headless-root hl)) '()))

(test-case "contracts"
  (check-exn exn:fail:contract? (lambda () (action 'a "A" #:keys '((hyper #\s)) #:run void)))
  (check-exn exn:fail:contract? (lambda () (action "a" "A" #:run void))))

;; ---- checked actions and icons (rally #156, #85) ---------------------------------------------------------

(test-case "one list, one action checked and some with icons: the menu bar, a context menu and a toolbar agree"
  (define shown? (signal #f))
  (define toggles 0)
  (define show (action 'show "Show &Toolbar" #:checked? shown? #:run (lambda () (set! toggles (add1 toggles)) (signal-set! shown? (not (signal-ref shown?))))))
  (define wrap (action 'wrap "Wrap Lines" #:checked? shown? #:icon 'eye #:run void))
  (define find (action 'find "Find" #:icon 'search #:run void))
  (define plain (action 'plain "Plain" #:run void))
  (define commands (list show wrap menu-separator find plain))
  (define bar (toolbar commands))
  (define body (column #:grow 1 #:context-menu commands bar (button "Elsewhere")))
  (define f (menu-bar-frame body #:bar (menu-bar (bar-menu "View" commands)) #:os 'unix))
  (define hl (make-headless f #:width 400 #:height 300 #:theme light-theme))
  (define r (headless-root hl))
  (define strip (menu-bar-frame-strip f))
  (headless-frame! hl)
  (define (checks m) (for/list ([e (in-list (menu-entries m))] #:when (menu-item? e)) (menu-item-check e)))
  (define (icons m) (for/list ([e (in-list (menu-entries m))] #:when (menu-item? e)) (menu-item-icon e)))
  (define (roles m) (for/list ([row (in-list (list-ref (accessibility-tree m) 4))] #:unless (eq? (car row) 'separator))
                      (list (car row) (and (memq 'checked (list-ref row 3)) #t))))
  (define buttons (filter button? (element-children bar)))
  (define (toolbar-state) (for/list ([b (in-list buttons)]) (list (property b 'toggle?) (property b 'checked?))))
  (define-values (x y) (center (last (element-children body))))
  (define (in-bar-menu proc)
    (headless-key! hl #\v #:mods '(alt)) (headless-frame! hl)
    (begin0 (proc (menu-strip-open-menu strip)) (headless-key! hl 'escape) (headless-key! hl 'escape) (headless-frame! hl)))
  (define (in-context-menu proc)
    (headless-right-click! hl x y) (headless-frame! hl)
    (begin0 (proc (first (root-overlays r))) (headless-key! hl 'escape) (headless-frame! hl)))
  ;; off: an unchecked toggle is still a check item, in both menus and to assistive technology (#85)
  (check-equal? (in-bar-menu checks) '(off off #f #f))
  (check-equal? (in-context-menu checks) '(off off #f #f))
  (check-equal? (in-bar-menu roles) '((menu-item-checkbox #f) (menu-item-checkbox #f) (menu-item #f) (menu-item #f)))
  (check-equal? (in-context-menu roles) (in-bar-menu roles))
  (check-equal? (toolbar-state) '((#t #f) (#t #f) (#f #f) (#f #f)))
  ;; icons: in the menus, and the toolbar's buttons show them and are named by the titles
  (check-equal? (in-bar-menu icons) '(#f eye search #f))
  (check-equal? (in-context-menu icons) '(#f eye search #f))
  (check-equal? (map icon-button? buttons) '(#f #t #t #f))
  (check-equal? (map (lambda (b) (second (accessibility-tree b))) buttons) '("Show Toolbar" "Wrap Lines" "Find" "Plain"))
  (check-equal? (map (lambda (b) (first (accessibility-tree b))) buttons) '(toggle-button toggle-button button button))
  ;; pressing the toolbar's toggle runs the action, and the state it sets shows in all three
  (define-values (bx by) (center (first buttons)))
  (headless-click! hl bx by) (headless-frame! hl)
  (check-equal? toggles 1)
  (check-equal? (toolbar-state) '((#t #t) (#t #t) (#f #f) (#f #f)))
  (check-equal? (in-bar-menu checks) '(on on #f #f))
  (check-equal? (in-context-menu checks) '(on on #f #f))
  (check-equal? (first (in-bar-menu roles)) '(menu-item-checkbox #t))
  ;; and from the menu: the action runs once, and the toolbar follows
  (headless-key! hl #\v #:mods '(alt)) (headless-frame! hl)
  (menu-activate! (menu-strip-open-menu strip) 0) (headless-frame! hl)
  (check-equal? toggles 2)
  (check-equal? (toolbar-state) '((#t #f) (#t #f) (#f #f) (#f #f)))
  (check-equal? (in-context-menu checks) '(off off #f #f)))

(test-case "a toolbar toggle shows the action's state, not its own: a press that changes nothing leaves it as it was"
  (define stuck (action 'stuck "Stuck" #:checked? #f #:run void))
  (define bar (toolbar stuck))
  (define hl (make-headless (column bar) #:width 300 #:height 100 #:theme light-theme))
  (headless-frame! hl)
  (define b (first (element-children bar)))
  (define-values (x y) (center b))
  (headless-click! hl x y) (headless-frame! hl)
  (check-false (property b 'checked?)))

(test-case "an icon that is no icon is refused where the action is written"
  (check-exn #rx"icon" (lambda () (action 'a "A" #:icon 'no-such-icon #:run void))))

(test-case "a command made by hand says it is checkable"
  (check-equal? (menu-command-check (menu-command "Wrap" void)) #f)
  (check-equal? (menu-command-check (menu-command "Wrap" void #:checkable? #t)) 'off)
  (check-equal? (menu-command-check (menu-command "Wrap" void #:checked? #t)) 'on)
  (define shown? (signal #t))
  (define c (action->command (action 'show "Show" #:checked? shown? #:icon 'search #:run void)))
  (check-equal? (menu-command-check c) 'on)
  (check-equal? (menu-command*-icon c) 'search))

(test-case "a host's bar follows the signal: the commands, computed, go from off to on (the macOS menu bar's path)"
  (define shown? (signal #f))
  (define show (action 'show "Show Toolbar" #:checked? shown? #:run void))
  (define mb (menu-bar (bar-menu "View" show)))
  (define now (computed (lambda () (menu-command-check (car (bar-menu*-items (car (menu-bar*-menus (menu-bar-commands mb)))))))))
  (check-equal? (signal-ref now) 'off)
  (signal-set! shown? #t)
  (check-equal? (signal-ref now) 'on))

;; ---- editing commands (#83) -------------------------------------------------------------------------

(define (edit-actions #:enabled? [on? #t])
  (for/list ([id '(copy cut paste select-all undo redo)] [title '("Copy" "Cut" "Paste" "Select All" "Undo" "Redo")]
             [key '((meta #\c) (meta #\x) (meta #\v) (meta #\a) (meta #\z) (meta shift #\z))])
    (action id title #:keys (list key) #:edit id #:enabled? on? #:run (note id))))
(define (call-with-clipboard proc)
  (parameterize ([current-clipboard (memory-clipboard "")]) (proc)))

(test-case "a menu's editing command goes to the focused element, by click and by shortcut, else to the application"
  (call-with-clipboard
   (lambda ()
     (set! ran '())
     (define field (text-field "word")) (define other (button "Other"))
     (define f (menu-bar-frame (column field other) #:os 'unix #:bar (menu-bar (bar-menu "Edit" (edit-actions #:enabled? #f)))))
     (define hl (make-headless f #:width 400 #:height 300 #:theme light-theme))
     (define r (headless-root hl))
     (define (choose! i)          ; from the drawn menu, with the keyboard
       (headless-key! hl 'f10) (headless-key! hl 'down) (headless-frame! hl)
       (menu-activate! (car (root-overlays r)) i) (headless-frame! hl))
     (root-focus! r field) (headless-frame! hl)
     (choose! 3)
     (headless-key! hl #\x #:mods '(control))
     (check-equal? (text-field-value field) "" "chosen, or by its shortcut, though the application's own is not enabled")
     (check-equal? (clip) "word")
     (choose! 2)
     (check-equal? (text-field-value field) "word")
     (choose! 4)
     (check-equal? (text-field-value field) "")
     (choose! 5)
     (check-equal? (text-field-value field) "word")
     (check-equal? ran '() "the application's commands did not run")
     (root-focus! r other)
     (for ([a (edit-actions)]) (root-perform! r a))
     (check-equal? (reverse ran) '(copy cut paste select-all undo redo) "a button has no use for them")
     (set! ran '())
     (root-focus! r field)
     (root-perform! r (action 'copy "Copy Path" #:run (note 'path)))
     (check-equal? ran '(path) "an action with no edit is the application's"))))

(test-case "a text view takes the editing commands its keymap has"
  (call-with-clipboard
   (lambda ()
     (set! ran '())
     (define own-undo (for/hash ([(k v) (in-hash (default-text-keymap))] #:unless (memq v '(undo redo))) (values k v)))
     (define tv (text-view (text-document "some text") #:keymap own-undo))
     (define hl (make-headless tv #:width 300 #:height 100 #:theme light-theme))
     (define r (headless-root hl))
     (root-focus! r tv) (headless-frame! hl)
     (for ([a (edit-actions)] #:unless (eq? (action-id a) 'cut)) (root-perform! r a))
     (check-equal? (clip) "")
     (check-equal? (reverse ran) '(undo redo))
     (for ([a (edit-actions)] #:when (memq (action-id a) '(select-all))) (root-perform! r a))
     (for ([a (edit-actions)] #:when (memq (action-id a) '(cut))) (root-perform! r a))
     (check-equal? (clip) "some text")
     (check-equal? (editor-state-string (text-view-document tv)) ""))))

(test-case "a grid edits its cell with them; its data is the application's"
  (call-with-clipboard
   (lambda ()
     (set! ran '())
     (define gv (grid-view #:source (grid-source #:rows (lambda () 2) #:columns (lambda () 2) #:cell (lambda (r c) (format "~a~a" r c)))
                           #:on-edit void))
     (define hl (make-headless gv #:width 300 #:height 100 #:theme light-theme))
     (define r (headless-root hl))
     (root-focus! r gv) (headless-frame! hl)
     (define (edit! id) (root-perform! r (findf (lambda (a) (eq? (action-id a) id)) (edit-actions))))
     (edit! 'copy) (edit! 'select-all)
     (check-equal? ran '(copy))
     (check-equal? (grid-view-selection gv) (grid-selection 0 0 1 1))
     (headless-key! hl 'enter) (edit! 'select-all) (edit! 'cut)
     (check-equal? (list (grid-view-draft gv) (clip)) '("" "00"))
     (check-equal? ran '(copy)))))

(test-case "a context menu's editing command is for the element it opened at"
  (call-with-clipboard
   (lambda ()
     (set! ran '())
     (define field (text-field "word"))
     (define label (column #:height 40 #:context-menu (edit-actions)))
     (define hl (make-headless (column field label) #:width 300 #:height 200 #:theme light-theme))
     (define r (headless-root hl))
     (root-focus! r field) (text-field-select-all! field) (headless-frame! hl)
     (define-values (x y) (center label))
     (root-pointer! r 'pointer-down x y #:button 'right) (headless-frame! hl)
     (menu-activate! (car (root-overlays r)) 0)
     (check-equal? ran '(copy) "not the focused field's, which is elsewhere")
     (check-equal? (clip) ""))))

(test-case "Cut with nothing selected changes nothing"
  (define field (text-field "word"))
  (define hl (make-headless field #:width 300 #:height 100 #:theme light-theme))
  (define r (headless-root hl))
  (root-focus! r field)
  (root-perform! r (action 'cut "Cut" #:edit 'cut #:run void))
  (check-equal? (text-field-value field) "word"))

;; ---- which editing commands have something to do (#193) ----------------------------------------------

(define (enabled-in entries) (for/list ([e (in-list entries)] #:when (and (menu-item? e) (menu-item-enabled? e))) (menu-item-label e)))

(test-case "a drawn menu shows the editing commands that the focused element has something to do for"
  (define field (text-field "word")) (define other (button "Other"))
  (define f (menu-bar-frame (column field other) #:os 'unix
                            #:bar (menu-bar (bar-menu "File" save) (bar-menu "Edit" (edit-actions #:enabled? #f)))))
  (define hl (make-headless f #:width 400 #:height 300 #:theme light-theme))
  (define r (headless-root hl))
  (define strip (menu-bar-frame-strip f))
  (define (shown)       ; opened with the keyboard, from the menu beside it, then closed
    (headless-key! hl 'f10) (headless-key! hl 'down) (headless-key! hl 'right) (headless-frame! hl)
    (begin0 (enabled-in (menu-entries (menu-strip-open-menu strip)))
            (headless-key! hl 'escape) (headless-key! hl 'escape) (headless-frame! hl)))
  (root-focus! r field) (headless-frame! hl)
  (check-equal? (shown) '("Paste" "Select All") "nothing is selected and nothing was typed")
  (check-eq? (root-focused r) field)
  (text-field-select-all! field)
  (check-equal? (shown) '("Copy" "Cut" "Paste" "Select All"))
  (headless-key! hl #\a) (headless-frame! hl)
  (check-equal? (shown) '("Paste" "Select All" "Undo"))
  ;; with the pointer, the focus still in the field
  (text-field-select-all! field) (headless-frame! hl)
  (define a (element-absolute-bounds strip)) (define t (menu-strip-title-rect strip 1))
  (headless-click! hl (+ (rect-x a) (rect-x t) 4) (+ (rect-y a) (rect-y t) 4)) (headless-frame! hl)
  (check-equal? (enabled-in (menu-entries (menu-strip-open-menu strip))) '("Copy" "Cut" "Paste" "Select All" "Undo"))
  (headless-key! hl 'escape) (headless-frame! hl)
  (root-focus! r other) (headless-frame! hl)
  (check-equal? (shown) '() "no element takes them, and the application's own are not enabled"))

(test-case "a context menu does, for the element it opened at; a read-only text is only copied"
  (define tv (text-view (text-document "some text") #:read-only? #t #:height 60 #:context-menu (edit-actions)))
  (define hl (make-headless (column tv) #:width 300 #:height 100 #:theme light-theme))
  (define r (headless-root hl))
  (define (shown)
    (define-values (x y) (center tv))
    (root-pointer! r 'pointer-down x y #:button 'right) (headless-frame! hl)
    (begin0 (enabled-in (menu-entries (car (root-overlays r))))
            (headless-key! hl 'escape) (headless-frame! hl)))
  (headless-frame! hl)
  (text-view-select! tv 0 0)
  (check-equal? (shown) '("Select All"))
  (text-view-select! tv 0 4)
  (check-true (hash-ref (root-edits r #:from tv) 'copy)))

(test-case "a grid takes Select All, and the rest while it edits a cell"
  (define gv (grid-view #:source (grid-source #:rows (lambda () 2) #:columns (lambda () 2) #:cell (lambda (r c) (format "~a~a" r c)))
                        #:on-edit void))
  (define hl (make-headless gv #:width 300 #:height 100 #:theme light-theme))
  (define r (headless-root hl))
  (root-focus! r gv) (headless-frame! hl)
  (check-equal? (root-edits r) (hasheq 'select-all #t 'copy #f))
  (headless-key! hl 'enter)
  (check-equal? (hash-ref (root-edits r) 'paste) #t)
  (check-equal? (hash-ref (root-edits r) 'copy) #f))

(test-case "a toolbar's Copy copies from the focused field, which keeps the focus"
  (call-with-clipboard
   (lambda ()
     (set! ran '())
     (define field (text-field "word"))
     (define bar (toolbar (take (edit-actions #:enabled? #f) 1) (button "Plain")))
     (define hl (make-headless (column field bar) #:width 300 #:height 100 #:theme light-theme))
     (define r (headless-root hl))
     (root-focus! r field) (text-field-select-all! field) (headless-frame! hl)
     (define-values (x y) (center (first (element-children bar))))
     (headless-click! hl x y) (headless-frame! hl)
     (check-equal? (list (clip) ran) '("word" ()))
     (check-eq? (root-focused r) field)
     (define-values (x2 y2) (center (second (element-children bar))))
     (headless-click! hl x2 y2)
     (check-eq? (root-focused r) (second (element-children bar)) "a button of the program's own takes it, as anywhere"))))

(test-case "a toolbar's editing command is dimmed while neither the focused element nor the application has a use for it"
  (define can-undo? (signal #f))
  (define field (text-field "word"))
  (define bar (toolbar (list (action 'copy "Copy" #:edit 'copy) (action 'undo "Undo" #:edit 'undo #:enabled? can-undo? #:run void))))
  (define hl (make-headless (column field bar) #:width 300 #:height 100 #:theme light-theme))
  (define r (headless-root hl))
  (define (enabled) (headless-frame! hl) (map element-enabled? (element-children bar)))
  (check-equal? (enabled) '(#f #f) "nothing has the focus")
  (signal-set! can-undo? #t)
  (check-equal? (enabled) '(#f #t))
  (root-focus! r field) (text-field-select-all! field)
  (check-equal? (enabled) '(#t #f) "the field has a selection, and nothing of its own to undo"))
