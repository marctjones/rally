#lang racket/base
;; The drawn menu bar (rally #37): the strip Rally draws on Windows and Linux from set-menu-bar!'s
;; data, its menus in popups, the keyboard (Alt, F10, mnemonics, arrows), shortcuts in Mod terms,
;; updates in place, and its accessibility nodes. Headless.
(require rackunit "pixels.rkt" racket/list racket/class racket/math (only-in "../rally/private/drawing/color.rkt" parse-color rgba-red rgba-green rgba-blue) (only-in "../rally/private/drawing/theme.rkt" theme-refine) (only-in "../rally/private/mechanisms/style.rkt" element-style)
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/accessibility.rkt"
         "../rally/private/mechanisms/menu-bar.rkt" "../rally/private/controls/simple.rkt" "../rally/private/controls/menu.rkt" "../rally/private/elements/text-field.rkt"
         "../rally/private/elements/menu-strip.rkt" "../rally/private/theme/default.rkt" (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless) (only-in "../rally/private/runtime/display-list.rkt" element-display-list)
         (only-in "../rally/private/tree/action.rkt" action? action-title) "../rally/private/mechanisms/edit-menu.rkt" (only-in "../rally/private/base/words.rkt" current-words))

(define log '())
(define (did! what) (lambda () (set! log (cons what log))))

(define (bar #:wrap? [wrap? #f] #:save-on? [save-on? #t] #:extra [extra '()])
  (menu-bar (apply bar-menu "&File"
                   (menu-command "&Open…" (did! 'open) #:shortcut '(meta #\o))
                   (menu-command "&Save" (did! 'save) #:shortcut '(meta #\s) #:enabled? save-on?)
                   menu-separator
                   (menu-command "&Quit" (did! 'quit) #:shortcut '(meta #\q))
                   extra)
            (bar-menu "Edit"
                      (menu-command "Undo" (did! 'undo) #:shortcut '(meta #\z))
                      (menu-command "Redo" (did! 'redo) #:shortcut '(meta shift #\z)))
            (bar-menu "View"
                      (menu-command "Wrap Lines" (did! 'wrap) #:checked? wrap?))))

;; A window: the frame over a text field that has the focus, as an editor would.
(define (setup #:bar [mb (bar)] #:theme [theme light-theme])
  (set! log '())
  (define field (text-field "body"))
  (define frame (menu-bar-frame (column #:padding 8 field) #:bar mb #:os 'unix))
  (define hl (make-headless frame #:width 480 #:height 240 #:theme theme))
  (define r (headless-root hl))
  (root-focus! r field)
  (headless-frame! hl)
  (values hl r frame (menu-bar-frame-strip frame) field))

(define (title-center s i)
  (define a (element-absolute-bounds s)) (define t (menu-strip-title-rect s i))
  (values (+ (rect-x a) (rect-x t) (/ (rect-w t) 2)) (+ (rect-y a) (rect-y t) (/ (rect-h t) 2))))
(define (key! hl k #:mods [mods '()]) (headless-key! hl k #:mods mods) (headless-frame! hl))
(define (key-down! hl k) (root-key! (headless-root hl) 'key-down k) (headless-frame! hl))
(define (key-up! hl k) (root-key! (headless-root hl) 'key-up k #:mods '(alt)) (headless-frame! hl))

(test-case "the strip sits above the content and shows each menu's title"
  (define-values (hl r frame s field) (setup))
  (define sb (element-bounds s)) (define cb (element-bounds (menu-bar-frame-content frame)))
  (check-equal? (rect-y sb) 0)
  (check-true (> (rect-h sb) 20) "a bar's height")
  (check-equal? (rect-y cb) (rect-h sb) "the content starts below the bar")
  (check-equal? (+ (rect-h sb) (rect-h cb)) 240)
  (define r0 (menu-strip-title-rect s 0)) (define r1 (menu-strip-title-rect s 1))
  (check-true (<= (rect-right r0) (rect-x r1)) "titles left to right, not overlapping")
  (check-false (menu-strip-open-index s))
  (check-false (element-focusable? s) "not a Tab stop while unused"))

(test-case "no data, no bar: the content has the whole window"
  (define-values (hl r frame s field) (setup #:bar #f))
  (check-equal? (rect-h (element-bounds s)) 0)
  (check-equal? (rect-h (element-bounds (menu-bar-frame-content frame))) 240))

(test-case "a click opens a title's menu in a popup; a click on an item runs it and closes the menu"
  (define-values (hl r frame s field) (setup))
  (define-values (x y) (title-center s 0))
  (headless-click! hl x y)
  (check-eqv? (menu-strip-open-index s) 0)
  (define m (menu-strip-open-menu s))
  (check-true (menu? m))
  (check-not-false (memq m (root-overlays r)) "the menu is an overlay")
  (check-equal? (map (lambda (e) (if (menu-item? e) (menu-item-shortcut e) e)) (menu-entries m))
                '("Ctrl+O" "Ctrl+S" separator "Ctrl+Q") "shortcuts shown in Ctrl terms on Linux and Windows")
  (check-true (>= (rect-y (element-bounds m)) (rect-bottom (menu-strip-title-rect s 0))) "below its title")
  (check-eq? (root-focused r) m "the open menu has the focus")
  ;; the first item
  (define mb (element-absolute-bounds m))
  (headless-click! hl (+ (rect-x mb) 30) (+ (rect-y mb) 14))
  (check-equal? log '(open))
  (check-false (menu-strip-open-index s))
  (check-false (memq m (root-overlays r)))
  (check-eq? (root-focused r) field "the focus is back in the editor"))

(test-case "a second click on the open title closes it; moving onto another title switches menus"
  (define-values (hl r frame s field) (setup))
  (define-values (x0 y0) (title-center s 0)) (define-values (x1 y1) (title-center s 1))
  (headless-click! hl x0 y0)
  (check-eqv? (menu-strip-open-index s) 0)
  (headless-move! hl x1 y1)
  (check-eqv? (menu-strip-open-index s) 1 "hovering another title while a menu is open opens it")
  (check-equal? (length (root-overlays r)) 1 "one menu at a time")
  (headless-click! hl x1 y1)
  (check-false (menu-strip-open-index s))
  (check-equal? (root-overlays r) '()))

(test-case "a frame nested in a column switches menus on hover too, and its keys go with it (#86)"
  (set! log '())
  (define frame (menu-bar-frame (text-field "body") #:bar (bar) #:os 'unix))
  (define outer (column #:padding 20 (text "above") frame))
  (define hl (make-headless outer #:width 480 #:height 240 #:theme light-theme))
  (define r (headless-root hl)) (define s (menu-bar-frame-strip frame))
  (headless-frame! hl)
  (define-values (x0 y0) (title-center s 0)) (define-values (x1 y1) (title-center s 1))
  (check-true (> (rect-y (element-absolute-bounds s)) 20) "not at the window's top")
  (headless-click! hl x0 y0)
  (check-eqv? (menu-strip-open-index s) 0)
  (headless-move! hl x1 y1)
  (check-eqv? (menu-strip-open-index s) 1)
  (check-equal? (length (root-overlays r)) 1 "one menu at a time")
  (headless-move! hl 2 2)
  (check-eqv? (menu-strip-open-index s) 1 "a move that is not over a title changes nothing")
  (key! hl 'escape)
  (key! hl #\s #:mods '(control))
  (check-equal? log '(save))
  (remove-child! outer frame)
  (headless-frame! hl)
  (key! hl #\s #:mods '(control))
  (check-equal? log '(save) "a bar that has left the window takes no keys"))

(test-case "Alt pressed and released alone enters the bar; again leaves it, focus back"
  (define-values (hl r frame s field) (setup))
  (key-down! hl 'alt) (key-up! hl 'alt)
  (check-eqv? (menu-strip-active-index s) 0)
  (check-eq? (root-focused r) s)
  (check-false (menu-strip-open-index s) "entering does not open a menu")
  (key! hl 'right)
  (check-eqv? (menu-strip-active-index s) 1)
  (key! hl 'right) (key! hl 'right)
  (check-eqv? (menu-strip-active-index s) 0 "wraps")
  (key! hl 'left)
  (check-eqv? (menu-strip-active-index s) 2)
  (key-down! hl 'alt) (key-up! hl 'alt)
  (check-false (menu-strip-active-index s))
  (check-eq? (root-focused r) field))

(test-case "Alt with another key is not a tap"
  (define-values (hl r frame s field) (setup))
  (key-down! hl 'alt) (key! hl 'left #:mods '(alt)) (key-up! hl 'alt)
  (check-false (menu-strip-active-index s))
  (check-eq? (root-focused r) field))

(test-case "F10 enters; Down opens with the first command highlighted; Escape steps back out"
  (define-values (hl r frame s field) (setup))
  (key! hl 'f10)
  (check-eqv? (menu-strip-active-index s) 0)
  (key! hl 'down)
  (check-eqv? (menu-strip-open-index s) 0)
  (define m (menu-strip-open-menu s))
  (check-eqv? (menu-highlight m) 0)
  (key! hl 'down)
  (check-eqv? (menu-highlight m) 1)
  (key! hl 'escape)
  (check-false (menu-strip-open-index s) "Escape closes the menu")
  (check-eqv? (menu-strip-active-index s) 0 "back on its title")
  (check-eq? (root-focused r) s)
  (key! hl 'escape)
  (check-false (menu-strip-active-index s))
  (check-eq? (root-focused r) field "the focus goes back"))

(test-case "Left and Right in an open menu open the neighbouring menus"
  (define-values (hl r frame s field) (setup))
  (key! hl 'f10) (key! hl 'enter)
  (check-eqv? (menu-strip-open-index s) 0)
  (key! hl 'right)
  (check-eqv? (menu-strip-open-index s) 1)
  (check-eqv? (menu-strip-active-index s) 1)
  (key! hl 'left) (key! hl 'left)
  (check-eqv? (menu-strip-open-index s) 2 "wraps")
  (check-equal? (length (root-overlays r)) 1)
  (key! hl 'enter)
  (check-equal? log '(wrap) "Return runs the highlighted command")
  (check-false (menu-strip-active-index s))
  (check-eq? (root-focused r) field))

(test-case "mnemonics: Alt+letter opens a menu; a marked letter in a menu runs its item"
  (define-values (hl r frame s field) (setup))
  (key! hl #\e #:mods '(alt))
  (check-eqv? (menu-strip-open-index s) 1 "Edit's mnemonic is chosen: e")
  (key! hl #\f #:mods '(alt))
  (check-eqv? (menu-strip-open-index s) 0 "&File")
  (key! hl #\s)
  (check-equal? log '(save) "&Save")
  (check-false (menu-strip-open-index s))
  (key! hl 'f10) (key! hl #\v)
  (check-eqv? (menu-strip-open-index s) 2 "a letter on the bar opens by mnemonic")
  (check-false (shortcut-matches? #f #\x '())))

(test-case "a menu opened from the keyboard underlines the letters that run its items (#84)"
  (define-values (hl r frame s field) (setup))
  (define (lines) ; the thin lines as wide as a letter in the open menu, by their left end
    (let walk ([ops (element-display-list (menu-strip-open-menu s))])
      (append-map (lambda (op)
                    (cond [(and (eq? (car op) 'fill-rect) (= (list-ref op 5) 1) (< (list-ref op 4) 20))
                           (list (list-ref op 2))]
                          [(eq? (car op) 'clip) (walk (list-ref op 5))]
                          [else '()]))
                  ops)))
  (define-values (x y) (title-center s 0))
  (headless-click! hl x y)
  (check-equal? (lines) '() "opened with the pointer: none")
  (key! hl 'escape)
  (key! hl #\f #:mods '(alt))
  (check-equal? (length (lines)) 3 "Open, Save and Quit")
  (check-equal? (length (remove-duplicates (lines))) 1 "each under the first letter"))

(test-case "an Alt+letter that is no mnemonic, or plain typing, is left to the editor"
  (define-values (hl r frame s field) (setup))
  (key! hl #\k #:mods '(alt))
  (check-false (menu-strip-open-index s))
  (key! hl #\o)
  (check-equal? log '() "a plain letter is text, never a shortcut"))

(test-case "shortcuts run their command before the focused element sees the key"
  (define-values (hl r frame s field) (setup))
  (key! hl #\o #:mods '(control))
  (key! hl #\z #:mods '(control shift))
  (key! hl #\z #:mods '(control))
  (check-equal? (reverse log) '(open redo undo))
  (set! log '())
  (key! hl #\s #:mods '(control))
  (check-equal? log '(save))
  (check-false (menu-strip-open-index s)))

(test-case "a command's second key runs it from the drawn bar, and its menu shows the first (#296)"
  (define ran 0)
  (define field (text-field "abc"))
  (define frame (menu-bar-frame field #:os 'unix #:bar (menu-bar (bar-menu "View" (menu-command "Zoom In" (lambda () (set! ran (add1 ran)))
                                                                                    #:shortcut '((meta #\+) (meta #\=)))))))
  (define hl (make-headless frame #:width 400 #:height 200 #:theme light-theme))
  (key! hl #\= #:mods '(control))
  (key! hl #\+ #:mods '(control shift))
  (check-equal? ran 2)
  (key! hl #\v #:mods '(alt))
  (check-equal? (menu-item-shortcut (car (menu-entries (menu-strip-open-menu (menu-bar-frame-strip frame))))) "Ctrl++"))

(test-case "a disabled command's shortcut is not taken, and its item does not run"
  (define-values (hl r frame s field) (setup #:bar (bar #:save-on? #f)))
  (key! hl #\s #:mods '(control))
  (check-equal? log '())
  (key! hl #\f #:mods '(alt))
  (key! hl #\s)
  (check-equal? log '())
  (check-eqv? (menu-strip-open-index s) 0 "the menu stays open"))

(test-case "new data updates the open menu in place: the same element, the highlight kept"
  (define-values (hl r frame s field) (setup))
  (key! hl 'f10) (key! hl 'right) (key! hl 'right) (key! hl 'down)
  (define m (menu-strip-open-menu s))
  (check-equal? (menu-item-check (car (menu-entries m))) #f)
  (menu-bar-frame-set-bar! frame (bar #:wrap? #t))
  (headless-frame! hl)
  (check-eq? (menu-strip-open-menu s) m "not rebuilt")
  (check-eq? (menu-item-check (car (menu-entries m))) 'on "the check shows")
  (check-eqv? (menu-highlight m) 0)
  ;; a menu that goes away closes
  (menu-bar-frame-set-bar! frame (menu-bar (bar-menu "File" (menu-command "Quit" void))))
  (headless-frame! hl)
  (check-false (menu-strip-open-index s))
  (check-equal? (root-overlays r) '()))

(test-case "a longer File menu grows while open, the extra command runs"
  (define-values (hl r frame s field) (setup))
  (key! hl #\f #:mods '(alt))
  (menu-bar-frame-set-bar! frame (bar #:extra (list (menu-command "Save &All" (did! 'save-all)))))
  (headless-frame! hl)
  (check-equal? (length (menu-entries (menu-strip-open-menu s))) 5)
  (key! hl #\a)
  (check-equal? log '(save-all)))

(test-case "accessibility: a menu bar of menu items, expanded while open, with press"
  (define-values (hl r frame s field) (setup))
  (define (strip-node) (findf (lambda (n) (eq? (car n) 'menu-bar)) (cadddr (cdr (accessibility-tree frame)))))
  (define node (strip-node))
  (check-not-false node)
  (check-equal? (map cadr (list-ref node 4)) '("File" "Edit" "View"))
  (check-equal? (map car (list-ref node 4)) '(menu-item menu-item menu-item))
  (check-not-false (memq 'collapsed (list-ref (car (list-ref node 4)) 3)))
  ;; an assistive technology presses Edit
  (define edit-id (list-ref (accessibility-node-ids s) 2))
  (define nodes (accessibility-nodes s))
  (define edit (findf (lambda (n) (equal? (accessibility-node-id n) edit-id))
                      (accessibility-node-children (car nodes))))
  (check-not-false edit)
  ((hash-ref (accessibility-node-actions edit) 'press) #f)
  (headless-frame! hl)
  (check-eqv? (menu-strip-open-index s) 1)
  (check-not-false (memq 'expanded (list-ref (cadr (list-ref (strip-node) 4)) 3))))

(test-case "an unchecked toggle is a check item to assistive technology too, not checked (rally #85)"
  (define mb (menu-bar (bar-menu "View" (menu-command "Wrap Lines" void #:checkable? #t) (menu-command "Zoom In" void))))
  (define-values (hl r frame s field) (setup #:bar mb))
  (key! hl #\v #:mods '(alt))
  (define rows (list-ref (accessibility-tree (menu-strip-open-menu s)) 4))
  (check-equal? (car (car rows)) 'menu-item-checkbox)
  (check-false (memq 'checked (list-ref (car rows) 3)))
  (check-equal? (car (cadr rows)) 'menu-item))

(test-case "a checked command is a check item to assistive technology"
  (define-values (hl r frame s field) (setup #:bar (bar #:wrap? #t)))
  (key! hl #\v #:mods '(alt))
  (define m (menu-strip-open-menu s))
  (define rows (list-ref (accessibility-tree m) 4))
  (check-equal? (car (car rows)) 'menu-item-checkbox)
  (check-not-false (memq 'checked (list-ref (car rows) 3))))

(test-case "with nothing focused, keys go to the application's own tree, as where the system shows the bar, and then to the bar"
  (set! log '())
  (define frame (menu-bar-frame (column #:keys (hash #\5 (did! 'five)) (text "5")) #:bar (bar) #:os 'unix))
  (define hl (make-headless frame #:width 200 #:height 100 #:theme light-theme))
  (key! hl #\5)
  (key! hl #\s #:mods '(control))
  (check-equal? log '(save five)))

(test-case "a title shows a focus ring for the keyboard, and none after a press (#325)"
  ;; a colour that nothing else has: on Windows the ring's own is that of the text
  (define ring (parse-color "#ff00ff"))
  (define-values (hl r frame s field) (setup #:theme (theme-refine light-theme 'menu-strip (element-style [focus ring focus-inner #f]))))
  (define (ring?)
    (define bm (window-picture hl))
    (define a (element-absolute-bounds s)) (define k (/ (image-width bm) 480))
    (define-values (w h) (values (exact-ceiling (* k (rect-w a))) (exact-ceiling (* k (rect-h a)))))
    (define px (make-bytes (* 4 w h)))
    (get-argb-pixels bm 0 0 w h px)
    (for/or ([at (in-range 0 (bytes-length px) 4)])
      (equal? (subbytes px (+ at 1) (+ at 4)) (bytes (rgba-red ring) (rgba-green ring) (rgba-blue ring)))))
  (key! hl 'f10)
  (check-true (ring?) "F10")
  (define-values (x y) (title-center s 1))
  (headless-click! hl x y) (headless-frame! hl)
  (headless-click! hl x y) (headless-frame! hl)     ; opened and closed: the bar is still in use
  (check-eqv? (menu-strip-active-index s) 1)
  (check-false (menu-strip-open-index s))
  (check-false (ring?) "a press")
  (key! hl 'right)
  (check-true (ring?) "and a key again"))

(define (shown-title e) (cond [(action? e) (action-title e)] [(menu-separator? e) '-] [(submenu*? e) (submenu*-label e)] [else (menu-command*-label e)]))
(define (bar-shape mb) (for/list ([m (in-list (menu-bar*-menus mb))]) (cons (bar-menu*-label m) (map shown-title (bar-menu*-items m)))))
(define usual '("Undo" "Redo" - "Cut" "Copy" "Paste" - "Select All"))

(test-case "edit-menu gives a menu of the bar, and edit-entries what is in it (#786)"
  (define one (menu-command "One" void))
  (check-equal? (bar-shape (menu-bar (bar-menu "&File" one) (edit-menu))) `(("&File" "One") ("&Edit" ,@usual)))
  (check-equal? (bar-shape (menu-bar (edit-menu #:title "&Text" #:commands '(copy)))) '(("&Text" "Copy")))
  (parameterize ([current-words (hasheq 'edit-menu "&Bearbeiten" 'copy "Kopieren")])
    (check-equal? (bar-shape (menu-bar (edit-menu #:commands '(copy)))) '(("&Bearbeiten" "Kopieren"))))
  (check-equal? (map shown-title (edit-entries)) usual))
(test-case "a list of entries is spliced in, wherever one entry may be, and a list of menus into a bar (#786)"
  (define one (menu-command "One" void)) (define two (menu-command "Two" void))
  (check-equal? (bar-shape (menu-bar (bar-menu "&Edit" (edit-entries) menu-separator one))) `(("&Edit" ,@usual - "One")))
  (check-equal? (bar-shape (menu-bar (list (bar-menu "A" one) (bar-menu "B" two)) (bar-menu "C" '()))) '(("A" "One") ("B" "Two") ("C")))
  (check-equal? (map shown-title (submenu*-items (submenu "S" (list one two) menu-separator one))) '("One" "Two" - "One"))
  (define m (menu (list one (list two menu-separator) (submenu "S" (list one two)))))
  (check-equal? (length (menu-entries m)) 4)
  (menu-set-entries! m (list (list one two)))
  (check-equal? (length (menu-entries m)) 2))
