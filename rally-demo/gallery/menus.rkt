#lang racket/base
;; The gallery's pages of what opens over a window: menus with submenus, and popups.
(require racket/contract/base racket/list
         "page.rkt" "../../rally/main.rkt" (only-in "../../rally/test.rkt" headless-click! headless-frame! headless-key! headless-move! headless-right-click! headless-root headless-tick! light-theme make-headless root-element root-focus! root-focused root-overlays) "../../rally/draw.rkt" "../../rally/element.rkt" "../../rally/private/elements/menu-strip.rkt" (only-in "../../rally/private/controls/menu.rkt" menu-highlight))
(provide (contract-out [menu-pages (listof page?)]))

(define (open-menus hl) (filter menu? (root-overlays (headless-root hl))))

;; ---- menus ------------------------------------------------------------------------------------------

(define (menus-view)
  (define last-run (signal "Nothing yet"))
  (define grid? (signal #t))
  (define size (signal "Medium"))
  (define (did what) (lambda () (signal-set! last-run what)))
  (define cut (action 'cut-note "Cu&t" #:run (did "Cut")))
  (define copy (action 'copy-note "&Copy" #:icon 'copy #:run (did "Copy")))
  (define paste (action 'paste-note "&Paste" #:enabled? #f #:run (did "Paste")))
  (define show-grid (action 'show-grid "Show &grid" #:checked? grid? #:run (lambda () (signal-update! grid? not) (signal-set! last-run "Show grid"))))
  (define sizes (for/list ([s '("Small" "Medium" "Large")])
                  (action (string->symbol s) s #:checked? (signal-map (lambda (v) (equal? v s)) size)
                          #:run (lambda () (signal-set! size s) (signal-set! last-run s)))))
  (define more (submenu "&More" (submenu "&Size" sizes) (action 'about-note "&About" #:run (did "About"))))
  ;; Its keys show whole beside its long title, and beside a row with a submenu
  (define export (action 'export-note "&Export as Portable Document" #:keys '((meta shift #\e)) #:run (did "Export")))
  (define entries (list cut copy paste menu-separator show-grid export more))
  (define open? (signal #f))
  ;; Drawn on every system. While the page shows, F10 and Alt go to this bar and not to the window's.
  (define barred
    (menu-bar-frame (column #:padding 8 #:min-width 420 (text-field "" #:name "Note" #:key 'note #:placeholder "A note under a menu bar of its own"))
                    #:os 'windows #:bar (menu-bar (bar-menu "&Note" cut copy paste) (bar-menu "&Size" sizes) (edit-menu))))
    (column #:gap 12 #:padding 4 #:grow 1 #:align 'start
            (row #:gap 8 #:align 'center
                 (button "Menu" #:key 'opener #:action (lambda () (signal-set! open? #t)) #:expanded? open?
                         (popup #:open? open? #:on-dismiss (lambda () (signal-set! open? #f))
                                (menu entries #:on-close (lambda () (signal-set! open? #f)))))
                 (text "Last command:") (text last-run #:key 'last))
            (column #:key 'area #:padding 16 #:min-width 420 #:min-height 120 #:context-menu entries
                    (text "Click here with the right button, or hold Control and click." #:style-class 'secondary)
                    (text (signal-map (lambda (g s) (format "Grid ~a, size ~a" (if g "on" "off") s)) grid? size) #:key 'state))
            barred))

(define (strip-in el) (findf menu-strip? (element-descendants el)))
;; The middle of title i of a drawn bar, in the window.
(define (title-middle s i)
  (define b (element-absolute-bounds s)) (define t (menu-strip-title-rect s i))
  (values (+ (rect-x b) (rect-x t) (/ (rect-w t) 2)) (+ (rect-y b) (rect-y t) (/ (rect-h t) 2))))

(define (right-click! hl el) (define-values (x y) (middle el)) (headless-right-click! hl x y) (headless-frame! hl))
;; A window with a drawn menu bar, as on Windows and Linux: the bar is of the window, not of a page. ran is a box.
(define (barred-window ran)
  (define (cmd title) (action 'ran title #:run (lambda () (set-box! ran title))))
  (define field (text-field "" #:name "Text"))
  (define hl (make-headless (menu-bar-frame (column field) #:os 'windows
                                            #:bar (menu-bar (bar-menu "&Edit" (cmd "Cu&t") (cmd "&Copy")) (bar-menu "&View" (cmd "&Grid"))))
                            #:width 400 #:height 300 #:theme light-theme))
  (focus-on! hl field)
  (values hl (strip-in (root-element (headless-root hl))) field))

(define menus
  (page 'menus "Menus" #:icon 'more-horizontal #:about "A menu under a button and a context menu, with submenus inside submenus, and a menu bar inside the page. The application's own are in its menu bar."
        #:view menus-view
        #:exercise (exercise "Move the highlight in an open menu"
                             (lambda (el r)
                               (define b (part el 'opener))
                               (root-focus! r b)
                               (press! r 'enter)
                               (lambda (i) (press! r 'down))))
        #:checks
        (list
         (check "the keyboard goes into a submenu of a submenu and runs its command"
                (lambda (hl el)
                  (focus-on! hl (part el 'opener)) (headless-key! hl 'enter)
                  (expect "open" (length (open-menus hl)) 1)
                  (headless-key! hl 'end) (headless-key! hl 'right) (headless-key! hl 'right)
                  (expect "three menus" (length (open-menus hl)) 3)
                  (headless-key! hl 'end) (headless-key! hl 'enter)
                  (expect "ran" (said el 'last) "Large")
                  (expect "all closed" (open-menus hl) '())))
         (check "Left and Escape come back out"
                (lambda (hl el)
                  (focus-on! hl (part el 'opener)) (headless-key! hl 'enter)
                  (headless-key! hl 'end) (headless-key! hl 'right) (headless-key! hl 'left)
                  (headless-key! hl 'escape)
                  (expect "closed" (open-menus hl) '())
                  (expect "nothing ran" (said el 'last) "Nothing yet")
                  (expect "the focus is back" (root-focused (headless-root hl)) (part el 'opener))))
         (check "a right click opens the menu there, and an unavailable command is passed over"
                (lambda (hl el)
                  (right-click! hl (part el 'area))
                  (expect "open" (length (open-menus hl)) 1)
                  (define m (car (open-menus hl)))
                  (headless-key! hl 'home) (headless-key! hl 'down) (headless-key! hl 'down)
                  (expect "past Paste" (menu-highlight m) 4)
                  (headless-key! hl 'enter)
                  (expect "the check changed" (said el 'state) "Grid off, size Medium")))
         (check "a click on a drawn bar, as on Windows and Linux, opens its menu, and moving along opens the next"
                (lambda (_hl _el)
                  (define-values (hl s _) (barred-window (box #f)))
                  (define-values (x0 y0) (title-middle s 0)) (define-values (x1 y1) (title-middle s 1))
                  (headless-click! hl x0 y0) (expect "Edit" (menu-strip-open-index s) 0)
                  (headless-move! hl x1 y1) (expect "View" (menu-strip-open-index s) 1)
                  (headless-key! hl 'escape) (expect "closed" (menu-strip-open-menu s) #f)))
         (check "a menu bar inside the page opens its menus, and the next one as the pointer moves along"
                (lambda (hl el)
                  (define s (strip-in el))
                  (define-values (x0 y0) (title-middle s 0)) (define-values (x1 y1) (title-middle s 1))
                  (headless-click! hl x0 y0) (expect "Note" (menu-strip-open-index s) 0)
                  (headless-move! hl x1 y1) (expect "Size" (menu-strip-open-index s) 1)
                  (headless-key! hl 'home) (headless-key! hl 'enter)
                  (expect "ran" (said el 'last) "Small")
                  (expect "closed" (menu-strip-open-menu s) #f)))
         (check "the Edit menu runs its commands on the text that has the keyboard"
                (lambda (hl el)
                  (define note (part el 'note))
                  (focus-on! hl note) (type! hl "abc")
                  (headless-key! hl 'f10) (headless-key! hl 'left) (headless-key! hl 'down) (headless-key! hl 'end)
                  (headless-key! hl 'enter)
                  (type! hl "d")
                  (expect "all of it was selected, and typed over" (text-field-value note) "d")))
         (check "F10 goes to a drawn bar, and a menu's letter runs a command"
                (lambda (_hl _el)
                  (define ran (box #f))
                  (define-values (hl s field) (barred-window ran))
                  (headless-key! hl 'f10)
                  (expect "on the bar" (menu-strip-active-index s) 0)
                  (type! hl "e") (type! hl "c")
                  (expect "ran" (unbox ran) "&Copy")
                  (expect "the focus is back" (root-focused (headless-root hl)) field))))))

;; ---- popups -----------------------------------------------------------------------------------------

;; for the field with suggestions
(define cities '("Amsterdam" "Athens" "Barcelona" "Berlin" "Copenhagen" "Lisbon" "London" "Lyon" "Madrid" "New Delhi" "New York" "Oslo" "Paris" "York"))
(define (whole-number s) (define n (string->number s)) (and (exact-positive-integer? n) n))

(define flavours (for/list ([i (in-range 1 13)]) (format "Choice ~a" i)))

(define (popups-view)
  ;; a button and what it opens
  (define (opener label key content #:placement [placement 'below] #:match-width? [match? #f])
    (define open? (signal #f))
    (button label #:key key #:action (lambda () (signal-update! open? not)) #:expanded? open?
            (popup #:key (list key 'popup) #:open? open? #:on-dismiss (lambda () (signal-set! open? #f)) #:placement placement #:match-width? match?
                   (content (lambda () (signal-set! open? #f))))))
  (define name (signal ""))
  (define picked (signal "nothing"))
  (define city (signal "")) (define font-size (signal 12))
  (define ((choices tag) close!)
    (list-view #:key (list tag 'list) #:name "Choices" #:style 'popup-list #:source (list-source flavours)
               #:on-activate (lambda (v) (signal-set! picked v) (close!))))
  (column #:gap 12 #:padding 4 #:grow 1
          (row #:gap 8 #:align 'center
               (opener "A list below" 'below (choices 'below) #:match-width? #t)
               (opener "To the right" 'right (choices 'right) #:placement 'right)
               (opener "A small form" 'form
                       (lambda (close!)
                         (column #:gap 8 #:padding 12 #:key 'form-content #:style 'menu
                                 (text "Your name")
                                 (text-field name #:key 'name #:name "Your name" #:width 200 #:on-change (lambda (v) (signal-set! name v)) #:on-enter (lambda (v) (close!)))
                                 (button "Done" #:key 'done #:style-class 'accent #:action close!))))
               (button "Rest the pointer here" #:key 'tip #:tooltip "A tooltip, which takes neither the focus nor the pointer"))
          (row #:gap 8 (text (signal-map (lambda (p n) (format "Chosen: ~a. Name: ~a" p (if (string=? n "") "none" n))) picked name) #:key 'said))
          (row #:gap 8 #:align 'center
               (text "A search with suggestions")
               (combo-box city cities #:key 'city #:name "City" #:button? #f #:placeholder "Type a city" #:width 200 #:on-change (lambda (v) (signal-set! city v)))
               (text "Any size, or one of these")
               (combo-box font-size '(9 10 11 12 14 18 24 36 48) #:key 'size #:name "Size" #:width 90 #:matches? #f
                          #:format number->string #:parse (parse-with whole-number "A whole number") #:on-change (lambda (v) (signal-set! font-size v))))
          (text (signal-map (lambda (c s) (format "City: ~a. Size: ~a" (if (string=? c "") "none" c) s)) city font-size) #:key 'said-typed)
          (column #:grow 1)
          (row #:gap 8 (opener "No room below" 'bottom (choices 'bottom)))))

(define (overlay-rects hl) (map element-absolute-bounds (root-overlays (headless-root hl))))

(define popups
  (page 'popups "Popups" #:icon 'open #:about "What opens over the window stays inside it, closes on Escape or a press outside, and gives the focus back."
        #:view popups-view
        #:exercise (exercise "Open or close a list"
                             (lambda (el r)
                               (define b (part el 'below))
                               (root-focus! r b)
                               (lambda (i) (press! r (if (even? i) 'enter 'escape)))))
        #:checks
        (list
         (check "a list opens as wide as its button, takes the focus, and Return chooses"
                (lambda (hl el)
                  (define b (part el 'below))
                  (click! hl b)
                  (expect "one is open" (length (overlay-rects hl)) 1)
                  (expect "wide enough" (>= (+ 8 (rect-w (car (overlay-rects hl)))) (rect-w (element-bounds b))) #t)
                  (headless-key! hl 'home) (headless-key! hl 'down) (headless-key! hl 'enter)
                  (expect "chosen" (said el 'said) "Chosen: Choice 2. Name: none")
                  (expect "closed" (overlay-rects hl) '())
                  (expect "the focus is back" (root-focused (headless-root hl)) b)))
         (check "Escape and a press outside close it and choose nothing"
                (lambda (hl el)
                  (click! hl (part el 'below)) (headless-key! hl 'escape)
                  (expect "Escape" (overlay-rects hl) '())
                  (click! hl (part el 'below)) (headless-click! hl 770 200)
                  (expect "a press outside" (overlay-rects hl) '())
                  (expect "nothing chosen" (said el 'said) "Chosen: nothing. Name: none")))
         (check "with no room below it opens above, all of it in the window"
                (lambda (hl el)
                  (define b (part el 'bottom))
                  (click! hl b)
                  (define o (car (overlay-rects hl)))
                  (expect "above" (<= (+ (rect-y o) (rect-h o)) (+ 1 (rect-y (element-absolute-bounds b)))) #t)
                  (expect "inside" (>= (rect-y o) 0) #t)))
         (check "a form in a popup keeps what was typed when it opens again"
                (lambda (hl el)
                  (click! hl (part el 'form)) (type! hl "Ada") (headless-key! hl 'enter)
                  (expect "closed" (overlay-rects hl) '())
                  (expect "the name" (said el 'said) "Chosen: nothing. Name: Ada")
                  (click! hl (part el 'form))
                  (expect "still there" (text-field-value (root-focused (headless-root hl))) "Ada")))
         (check "suggestions open as you type, the focus stays in the field, and Down and Return choose"
                (lambda (hl el)
                  (define field (combo-box-text-field (part el 'city)))
                  (focus-on! hl field) (type! hl "new y")
                  (expect "open" (length (overlay-rects hl)) 1)
                  (expect "the focus" (root-focused (headless-root hl)) field)
                  (headless-key! hl 'down) (headless-key! hl 'enter)
                  (expect "chosen" (said el 'said-typed) "City: New York. Size: 12")
                  (expect "closed" (overlay-rects hl) '())))
         (check "a press elsewhere closes the suggestions and still does what it does"
                (lambda (hl el)
                  (focus-on! hl (combo-box-text-field (part el 'city))) (type! hl "l")
                  (click! hl (part el 'form))
                  (expect "one is open" (length (overlay-rects hl)) 1)
                  (expect "the focus is in the form" (property (root-focused (headless-root hl)) 'name) "Your name")
                  (expect "what was typed" (said el 'said-typed) "City: l. Size: 12")))
         (check "a combo box takes a size that is not in its list, and its button shows them all"
                (lambda (hl el)
                  (define c (part el 'size)) (define field (combo-box-text-field c))
                  (focus-on! hl field) (text-field-select-all! field) (type! hl "13") (headless-key! hl 'enter)
                  (expect "typed" (said el 'said-typed) "City: none. Size: 13")
                  (click! hl (findf button? (element-descendants c)))
                  (expect "open" (combo-box-open? c) #t)
                  (headless-key! hl 'down) (headless-key! hl 'enter)
                  (expect "chosen" (said el 'said-typed) "City: none. Size: 9")))
         (check "a tooltip comes after a rest, and goes with a press"
                (lambda (hl el)
                  (define-values (x y) (middle (part el 'tip)))
                  (headless-move! hl x y) (headless-tick! hl 700)
                  (expect "there" (length (overlay-rects hl)) 1)
                  (headless-click! hl x y)
                  (expect "gone" (overlay-rects hl) '()))))))

(define menu-pages (list menus popups))
