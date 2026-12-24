#lang racket/base
;; The Cocoa host's checks (macOS, RALLY_HOST=cocoa, a process of its own: tests/rally-cocoa-host-test.rkt
;; runs this). Input is synthesized as NSEvents sent to the window and its view, as AppKit sends them;
;; the input method and VoiceOver are driven through the very methods they call on the view. What a
;; person must still check by hand (2x on a Retina display, VoiceOver speaking,
;; typing Japanese with the system's input method) is listed in the findings for rally #52.
(require rackunit racket/class racket/list (only-in racket/math exact-round) ffi/unsafe ffi/unsafe/objc
         "../../geom.rkt" "../../private/element-author.rkt" "../../signal.rkt" "../../layout.rkt" "../../root.rkt" "../../action.rkt" "../../menu-bar.rkt"
         "../../controls/simple.rkt" "../../controls/toolbar.rkt" "../../controls/choice.rkt" "../../drag.rkt" "../../system-look.rkt" (only-in "../../theme.rkt" theme-axis) "../../elements/popup.rkt" "../../elements/text.rkt" "../../elements/text-field.rkt" "../../elements/slider.rkt" "../../elements/progress.rkt" "../../elements/text-view.rkt" (only-in "../../text-lib.rkt" editor-state-string decoration-set) (only-in "../../text-decoration.rkt" virtual-text) "../../theme/default.rkt"
         "../../host/headless.rkt" "../../host/window.rkt"
         (only-in "../../host/native/driver.rkt" native-window-ask-choice! native-window-handle native-window-frame-times open-windows)
         "../on-screen.rkt" "../host-contract.rkt" "../pixels.rkt" "../../host/native/backend.rkt" "support.rkt")

(import-class NSApplication NSAppearance NSNotificationCenter NSWorkspace)

(unless (on-screen? "the Cocoa host's checks") (exit 0))
(check-eq? (current-host) 'cocoa "RALLY_HOST=cocoa selects the Cocoa host")

(define turns? (not (equal? (getenv "RALLY_NO_TURNS") "1")))   ; whether timers and threads run while AppKit loops
(define _NSPoint (from "ffi.rkt" '_NSPoint))
(define make-NSPoint (from "ffi.rkt" 'make-NSPoint))
(define NSPoint-x (from "ffi.rkt" 'NSPoint-x)) (define NSPoint-y (from "ffi.rkt" 'NSPoint-y))
(define _NSRect (from "ffi.rkt" '_NSRect)) (define _NSRange (from "ffi.rkt" '_NSRange))
(define make-NSRange (from "ffi.rkt" 'make-NSRange))
(define NSRect-origin (from "ffi.rkt" 'NSRect-origin)) (define NSRect-size (from "ffi.rkt" 'NSRect-size))
(define NSSize-width (from "ffi.rkt" 'NSSize-width)) (define _NSSize (from "ffi.rkt" '_NSSize))
(define _NSString (from "ffi.rkt" '_NSString))
(define ns->string (from "ffi.rkt" 'ns->string))
(define view-of (from "backend.rkt" 'window-ns-view))
(define nswin-of (from "backend.rkt" 'window-ns-window))
(define presented-argb (from "backend.rkt" 'window-presented-argb))
(define present-path (from "backend.rkt" 'window-present-path))
(define composition-of (from "backend.rkt" 'window-composition))
(define popups-of (from "backend.rkt" 'window-popups))
(define popup-panel (from "backend.rkt" 'popup-ns-panel)) (define popup-view (from "backend.rkt" 'popup-ns-view))
(define popup-margins (from "backend.rkt" 'popup-margins))
(define popup-argb (from "backend.rkt" 'popup-presented-argb))
(define menu-bar-items (from "menu.rkt" 'menu-bar-items))
(define menu-item-state (from "menu.rkt" 'menu-item-state))
(define menu-item-icon (from "menu.rkt" 'menu-item-icon))
(define perform-menu-command! (from "menu.rkt" 'perform-menu-command!))
(define NSEvent (objc_lookUpClass "NSEvent"))
(define _NSUInteger _ulong) (define _NSInteger _long)

((from "backend.rkt" 'use-private-pasteboard!))   ; the person's clipboard is left alone
;; Nor is a panel with the person's files ever opened here: what stands in for it notes what was asked, and over which
;; window, newest first, and answers. The real one is in visible-checks.rkt (#309).
(define panels-asked '())
(define panel-answers '())
((from "panels.rkt" 'use-stand-in-panel!)
 (lambda (req over done)
   (set! panels-asked (cons (list req over) panels-asked))
   (define answer (if (pair? panel-answers) (car panel-answers) #f))
   (when (pair? panel-answers) (set! panel-answers (cdr panel-answers)))
   (done answer)))

;; the backend meets the host contract, with a clipboard of the checks' own
(check-host-contract (from "backend.rkt" 'cocoa-backend) #:clipboard? #t)

;; ---- the window ------------------------------------------------------------------------------------

(define clicks 0)
(define ok (button "OK" #:action (lambda () (set! clicks (add1 clicks)))))
(define name (text-field #:value "ab"))
;; the window's tree, and (tree ok* name*) a twin of it for the headless host: an element belongs
;; to one tree, so the twin needs elements of its own
(define (tree [ok ok] [name name]) (column #:padding 10 #:gap 6 #:align 'start ok name))
(set-app-name! "Rally Checks")
(define w (open-window (tree) #:title "Rally on Cocoa" #:width 320 #:height 160 #:theme light-theme))
(define h (native-window-handle w))
(define view (view-of h))
(define nswin (nswin-of h))
(tellv nswin makeKeyWindow)
(settle)
(define r (window-root w))
(define scale (tell #:type _double nswin backingScaleFactor))
(printf "cocoa host: backing scale ~a, presenting through ~a\n" scale (present-path h))

(test-case "no racket/gui in the process"
  (check-false (module-declared? 'racket/gui/base #f))
  (check-false (module-declared? 'mred #f)))

(test-case "the window shows Rally's tree: the presented pixels are the headless host's"
  (check-true (> (rect-w (element-bounds ok)) 0))
  (check-true (pair? (native-window-frame-times w)) "frames ran")
  (define hl (make-headless (tree (button "OK") (text-field #:value "ab")) #:width 320 #:height 160 #:scale scale #:theme light-theme))
  (define bm (headless-picture hl))
  (define px (make-bytes 4))
  (for ([p (in-list (list (list 3 3) (list 40 20) (list 60 52) (list 300 150)))])
    (define-values (x y) (values (inexact->exact (floor (* scale (car p)))) (inexact->exact (floor (* scale (cadr p))))))
    (get-argb-pixels bm x y 1 1 px #:unscaled? #t)
    (check-equal? (presented-argb h x y) (bytes->list px) (format "pixel ~a" p))))

;; ---- input -------------------------------------------------------------------------------------------

;; a point in the view (y down) as the window's (y up)
(define (window-point x y)
  (tell #:type _NSPoint view convertPoint: #:type _NSPoint (make-NSPoint (exact->inexact x) (exact->inexact y)) toView: #f))
(define (mouse-event type x y)
  (tell NSEvent mouseEventWithType: #:type _NSUInteger type location: #:type _NSPoint (window-point x y)
        modifierFlags: #:type _NSUInteger 0 timestamp: #:type _double 0.0
        windowNumber: #:type _NSInteger (tell #:type _NSInteger nswin windowNumber) context: #f
        eventNumber: #:type _NSInteger 0 clickCount: #:type _NSInteger 1 pressure: #:type _float 1.0))
;; to the view, as NSWindow's sendEvent: hands them on (an accessory application in CI, never
;; active, need not get its window's clicks routed by AppKit)
(define (click! x y)
  (tellv view mouseDown: (mouse-event 1 x y))    ; NSEventTypeLeftMouseDown
  (tellv view mouseUp: (mouse-event 2 x y))      ; NSEventTypeLeftMouseUp
  (settle))
(define (key-event chars code #:flags [flags 0])
  (tell NSEvent keyEventWithType: #:type _NSUInteger 10 location: #:type _NSPoint (make-NSPoint 0.0 0.0)
        modifierFlags: #:type _NSUInteger flags timestamp: #:type _double 0.0
        windowNumber: #:type _NSInteger (tell #:type _NSInteger nswin windowNumber) context: #f
        characters: #:type _NSString chars charactersIgnoringModifiers: #:type _NSString chars
        isARepeat: #:type _BOOL #f keyCode: #:type _ushort code))
(define (type! chars code #:flags [flags 0]) (tellv view keyDown: (key-event chars code #:flags flags)) (settle))

(test-case "a click reaches the button; keys reach the focused field"
  (define b (element-absolute-bounds ok))
  (click! (+ (rect-x b) 8) (+ (rect-y b) 8))
  (check-equal? clicks 1)
  (type! "\t" 48)                                   ; Tab: the field
  (check-eq? (root-focused r) name)
  (type! "\uF703" 124)                              ; Right arrow: to the end
  (type! "c" 8)
  (check-equal? (text-field-value name) "abc" "a typing key comes through the input method as text")
  (type! "\u7F" 51)                                 ; Backspace
  (check-equal? (text-field-value name) "ab")
  (type! "z" 6 #:flags (arithmetic-shift 1 20))     ; Command-Z
  (check-equal? (text-field-value name) "abc" "a Command shortcut reaches the field"))

;; Posted to the process (as CGEventPostToPid does) while the application is not active: no key window
(test-case "a key posted to the application reaches the frontmost window's focused field"
  (define NSApp (tell (objc_lookUpClass "NSApplication") sharedApplication))
  (check-false (tell NSApp keyWindow) "RALLY_NO_ACTIVATE: the window was ordered in without becoming key")
  (define before (text-field-value name))
  (define e (tell NSEvent keyEventWithType: #:type _NSUInteger 10 location: #:type _NSPoint (make-NSPoint 0.0 0.0)
                  modifierFlags: #:type _NSUInteger 0 timestamp: #:type _double 0.0
                  windowNumber: #:type _NSInteger 0 context: #f
                  characters: #:type _NSString "d" charactersIgnoringModifiers: #:type _NSString "d"
                  isARepeat: #:type _BOOL #f keyCode: #:type _ushort 2))
  (tellv NSApp postEvent: e atStart: #:type _BOOL #f)
  (settle)
  (check-equal? (string-length (text-field-value name)) (add1 (string-length before)))
  (check-true (regexp-match? #rx"d" (text-field-value name))))

(test-case "the application's name is the program's (menu bar, Dock)"
  (check-equal? (ns->string (tell (tell (objc_lookUpClass "NSProcessInfo") processInfo) processName)) "Rally Checks")
  (define info (tell (tell (objc_lookUpClass "NSBundle") mainBundle) infoDictionary))
  (check-equal? (ns->string (tell info objectForKey: #:type _NSString "CFBundleName")) "Rally Checks"))

;; ---- the input method ---------------------------------------------------------------------------------

(test-case "inline composition through the view's own NSTextInputClient, no class swapping"
  (check-true (tell #:type _BOOL view conformsToProtocol: (objc_getProtocol "NSTextInputClient")))
  (define base (text-field-value name))
  (tellv view setMarkedText: #:type _NSString "にほ" selectedRange: #:type _NSRange (make-NSRange 2 0)
         replacementRange: #:type _NSRange (make-NSRange (sub1 (arithmetic-shift 1 63)) 0))
  (settle)
  (check-true (tell #:type _BOOL view hasMarkedText))
  (check-equal? (composition-of h) (vector "にほ" 2 0))
  (check-equal? (text-field-value name) base "a composition is shown, not inserted")
  ;; the candidate window goes at the caret, on screen, inside the window
  (define fr (tell #:type _NSRect view firstRectForCharacterRange: #:type _NSRange (make-NSRange 0 2) actualRange: #f))
  (define wf (tell #:type _NSRect nswin frame))
  (check-true (< (NSPoint-x (NSRect-origin wf)) (NSPoint-x (NSRect-origin fr)) (+ (NSPoint-x (NSRect-origin wf)) (NSSize-width (NSRect-size wf))))
              "the caret rectangle is inside the window, on screen")
  (tellv view insertText: #:type _NSString "日本" replacementRange: #:type _NSRange (make-NSRange (sub1 (arithmetic-shift 1 63)) 0))
  (settle)
  (check-false (tell #:type _BOOL view hasMarkedText))
  (check-equal? (text-field-value name) (string-append base "日本")))

;; ---- accessibility --------------------------------------------------------------------------------

(define (children o) (let ([a (tell o accessibilityChildren)])
                       (for/list ([i (in-range (tell #:type _NSUInteger a count))]) (tell a objectAtIndex: #:type _NSUInteger i))))
(define (role o) (tell #:type _NSString o accessibilityRole))
(define (ax-label o) (tell #:type _NSString o accessibilityLabel))
(define (ax-walk o) (cons o (apply append (map ax-walk (children o)))))

(test-case "VoiceOver's questions are answered by the view: roles, names, values, focus, press"
  (define all (apply append (map ax-walk (children view))))
  (check-true (pair? all) "the view has accessibility children")
  (define ok-proxy (for/first ([o (in-list all)] #:when (and (equal? (role o) "AXButton") (equal? (ax-label o) "OK"))) o))
  (check-not-false ok-proxy "the OK button is an AXButton named OK")
  (define field (for/first ([o (in-list all)] #:when (equal? (role o) "AXTextField")) o))
  (check-not-false field)
  (check-equal? (ns->string (tell field accessibilityValue)) (text-field-value name))
  (check-true (ptr-equal? (tell view accessibilityFocusedUIElement) field) "the focus is the field")
  (check-true (ptr-equal? (tell field accessibilityParent) view))
  ;; the same proxy for the same node, frame after frame
  (check-true (ptr-equal? ok-proxy (for/first ([o (in-list (apply append (map ax-walk (children view))))]
                                               #:when (equal? (ax-label o) "OK")) o)))
  (define before clicks)
  (check-true (tell #:type _BOOL ok-proxy accessibilityPerformPress))
  (settle)
  (check-equal? clicks (add1 before) "press runs the button's action")
  (define f (tell #:type _NSRect ok-proxy accessibilityFrame))
  (check-true (> (NSSize-width (NSRect-size f)) 0) "a frame on screen"))

(test-case "what opens a menu says so: a menu button, expanded while its menu is open, and show-menu opens it (#196)"
  (define bar (toolbar (list (submenu "View" (menu-command "Zoom" void) (submenu "More" (menu-command "Deep" void))))))
  (define w4 (open-window (column bar) #:width 240 #:height 160 #:theme light-theme))
  (settle)
  (define v4 (view-of (native-window-handle w4)))
  (define (find r name) (for/first ([o (in-list (apply append (map ax-walk (children v4))))]
                                    #:when (and (equal? (role o) r) (equal? (ax-label o) name))) o))
  (define view-button (find "AXMenuButton" "View"))
  (check-not-false view-button "a button with a popup is an AXMenuButton")
  (check-false (tell #:type _BOOL view-button isAccessibilityExpanded))
  (check-true (tell #:type _BOOL view-button accessibilityPerformShowMenu))
  (settle)
  (check-true (tell #:type _BOOL (find "AXMenuButton" "View") isAccessibilityExpanded) "its menu is open")
  (define more (find "AXMenuItem" "More"))
  (check-not-false more "the open menu's rows are menu items")
  (check-false (tell #:type _BOOL more isAccessibilityExpanded))
  (check-true (tell #:type _BOOL more accessibilityPerformShowMenu) "a submenu's row shows its menu")
  (settle)
  (check-true (tell #:type _BOOL (find "AXMenuItem" "More") isAccessibilityExpanded))
  (check-not-false (find "AXMenuItem" "Deep"))
  (check-false (tell #:type _BOOL (find "AXMenuItem" "Zoom") accessibilityPerformShowMenu) "a plain command has no menu to show")
  (window-close! w4) (settle))

;; ---- frames ----------------------------------------------------------------------------------------

(test-case "frames keep to the display's refresh while they are asked for, and the display link stops when they are not (#74)"
  (define b (from "backend.rkt" 'cocoa-backend))
  (define refresh-of (from "backend.rkt" 'window-refresh))
  (define w ((backend-open-window b) (make-window-options "Rally frames" 200 100)))
  ;; the frames w gets in ms when each asks for the next, after `wait`; the driver's own window has its events taken too
  (define (frames ms)
    (define until (+ (current-inexact-monotonic-milliseconds) ms))
    ((backend-window-request-frame! b) w)
    (let loop ([n 0])
      (define left (- until (current-inexact-monotonic-milliseconds)))
      (cond [(<= left 0) n]
            [else (sync/timeout (/ left 1000.0) ((backend-event-evt b)))
                  (define here (count (lambda (e) (and (host-frame? e) (eq? (host-frame-window e) w))) ((backend-pump! b))))
                  (when (positive? here) ((backend-window-request-frame! b) w))
                  (loop (+ n here))])))
  (frames 100)
  (define fastest (tell #:type _NSInteger (tell (nswin-of w) screen) maximumFramesPerSecond))
  (define n (frames 1000))
  (printf "cocoa host: ~a frames in a second, on a display of ~a\n" n fastest)
  (check-true (<= 8 n (+ fastest 3)) (format "~a frames, on a display of ~a" n fastest))
  (define (rest) (sleep 0.3) ((backend-pump! b)))
  (rest)
  (check-equal? (refresh-of w) 'paused)
  (check-equal? (count host-frame? (rest)) 0)
  ((backend-window-close! b) w)
  ((backend-window-request-frame! b) w)
  (check-equal? (count host-frame? (rest)) 0 "a closed window gets none"))

;; ---- the menu bar --------------------------------------------------------------------------------

(test-case "the menu bar is updated in place: no item is allocated after the first"
  (define ran 0)
  (define (bar n)
    (menu-bar (bar-menu "File" (menu-command (format "Open ~a" n) (lambda () (set! ran (add1 ran))) #:shortcut '(meta #\o))
                        menu-separator
                        (menu-command "Save" void #:enabled? (even? n) #:checked? (odd? n) #:shortcut '(meta #\s)))
              (bar-menu "Edit" (menu-command "Undo" void #:shortcut '(meta #\z)))))
  (set-menu-bar! (bar 0))
  (define before (menu-bar-items))
  (for ([n (in-range 1 1001)]) (set-menu-bar! (bar n)))
  (define after (menu-bar-items))
  (check-equal? (length after) (length before))
  (check-true (andmap ptr-equal? before after) "1,000 updates, the same NSMenuItems")
  (check-equal? (menu-item-state "Save") (list #t #f "s") "the last update's state: enabled, unchecked")
  (perform-menu-command! "Open 1000")
  (settle)
  (check-equal? ran 1 "a command's action runs on the driver's thread"))

(test-case "AppKit runs a command whose key is a sign when the sign is typed with Shift, and a view hears it too (#288)"
  (define ran 0)
  (set-menu-bar! (menu-bar (bar-menu "View" (menu-command "Zoom In" (lambda () (set! ran (add1 ran))) #:shortcut '(meta #\+)))))
  (define NSApp (tell (objc_lookUpClass "NSApplication") sharedApplication))
  (define-values (command shift) (values (arithmetic-shift 1 20) (arithmetic-shift 1 17)))
  (define (menu-takes? e) (begin0 (tell #:type _BOOL (tell NSApp mainMenu) performKeyEquivalent: e) (settle)))
  (check-true (menu-takes? (key-event "+" 24 #:flags (+ command shift))) "the main keyboard")
  (check-true (menu-takes? (key-event "+" 69 #:flags command)) "the number pad")
  (check-equal? ran 2)
  (check-false (menu-takes? (key-event "=" 24 #:flags command)) "the same key without Shift is another sign")
  (define heard 0)
  (set-property! (car (element-ancestors name)) 'keys (hash #\* (lambda () (set! heard (add1 heard)))))
  (root-focus! r ok)
  (type! "*" 28 #:flags shift)
  (check-equal? heard 1))

(test-case "a command's second key, which its menu does not show, runs it before the focused element hears it (#296)"
  (define ran 0)
  (set-menu-bar! (menu-bar (bar-menu "View" (menu-command "Zoom In" (lambda () (set! ran (add1 ran))) #:shortcut '((meta #\+) (meta #\=))))))
  (define before (text-field-value name))
  (root-focus! r name)
  (type! "=" 24 #:flags (arithmetic-shift 1 20))
  (settle)
  (check-equal? ran 1)
  (check-equal? (text-field-value name) before)
  (set-menu-bar! (menu-bar (bar-menu "View" (menu-command "Zoom In" (lambda () (set! ran (add1 ran))) #:enabled? #f
                                                          #:shortcut '((meta #\+) (meta #\=))))))
  (type! "=" 24 #:flags (arithmetic-shift 1 20))
  (settle)
  (check-equal? ran 1 "one that is off is not run"))

(test-case "a command's icon is in the menu bar, one image for each name, and goes when the command has none (#189)"
  (define (bar . icons)
    (menu-bar (bar-menu "File" (for/list ([i icons] [n (in-naturals)]) (menu-command (format "Item ~a" n) void #:icon i)))))
  (define (item n) (list-ref (menu-bar-items) (add1 n)))
  (define (width) (NSSize-width (tell #:type _NSSize (tell (item 0) menu) size)))
  (set-menu-bar! (bar #f #f #f))
  (define plain-width (width))
  (set-menu-bar! (bar 'search 'add 'search))
  (check-equal? (map menu-item-icon '("Item 0" "Item 1" "Item 2")) '(search add search))
  (define image (tell (item 0) image))
  (check-true (ptr-equal? image (tell (item 2) image)))
  (check-true (tell #:type _BOOL image isTemplate) "drawn in the menu's colours")
  (check-equal? (NSSize-width (tell #:type _NSSize image size)) 16.0)
  (check-true (> (width) plain-width) "the menu makes room for it")
  (set-menu-bar! (bar #f 'search 'add))
  (check-equal? (map menu-item-icon '("Item 0" "Item 1" "Item 2")) '(#f search add)))

(test-case "submenus: nested to any depth, updated in place, commands inside run; one that is off disables its commands"
  (define ran '())
  (define (did what) (lambda () (set! ran (cons what ran))))
  (define (bar n)
    (menu-bar (bar-menu "File"
                        (menu-command "New Thing" (did 'new))
                        (submenu "Open Recent"
                                     (menu-command (format "recent ~a" n) (did 'recent) #:shortcut '(meta #\1))
                                     (submenu "Older" (menu-command "oldest" (did 'oldest)))
                                     menu-separator
                                     (menu-command "Clear Recent" (did 'clear) #:enabled? (even? n)))
                        (submenu "Off" #:enabled? #f (menu-command "inside off" (did 'off) #:shortcut '(meta #\9))))
              (bar-menu "Edit" (menu-command "Undo" (did 'undo) #:shortcut '(meta #\z)))))
  (set-menu-bar! (bar 0))
  (define before (menu-bar-items))
  ;; File, New, Open Recent (recent, Older (oldest), separator, Clear), Off (inside off), Edit, Undo
  (check-equal? (length before) 12)
  (for ([n (in-range 1 201)]) (set-menu-bar! (bar n)))
  (define after (menu-bar-items))
  (check-true (and (= (length before) (length after)) (andmap ptr-equal? before after)) "200 updates, the same NSMenuItems")
  (check-equal? (menu-item-state "recent 200") (list #t #f "1"))
  (check-equal? (menu-item-state "Clear Recent") (list #t #f ""))
  (check-equal? (car (menu-item-state "inside off")) #f "disabled with its submenu, so its key equivalent does not run")
  (perform-menu-command! "oldest") (perform-menu-command! "recent 200") (perform-menu-command! "Undo")
  (settle)
  (check-equal? ran '(undo recent oldest) "each command its own, at every depth")
  ;; a position that changes kind: the submenu becomes a command, and back
  (set-menu-bar! (menu-bar (bar-menu "File" (menu-command "New Thing" (did 'new)) (menu-command "Open Recent" (did 'flat)))
                           (bar-menu "Edit" (menu-command "Undo" (did 'undo)))))
  (check-equal? (length (menu-bar-items)) 5)
  (perform-menu-command! "Open Recent") (settle)
  (check-equal? (car ran) 'flat)
  (set-menu-bar! (bar 2))
  (check-equal? (length (menu-bar-items)) 12)
  (perform-menu-command! "Clear Recent") (settle)
  (check-equal? (car ran) 'clear))

(test-case "a menu command edits the front window's focused field, and works after the window the bar was set for closed (#83)"
  (define ran '())
  (define edit (for/list ([id '(select-all cut)] [key '(#\a #\x)])
                 (action id (symbol->string id) #:keys `((meta ,key)) #:edit id #:enabled? #f #:run (lambda () (set! ran (cons id ran))))))
  (define plain (action 'plain "Plain" #:run (lambda () (set! ran (cons 'plain ran)))))
  (set-menu-bar! (menu-bar (bar-menu "Edit" edit plain)))
  (define other (text-field "second"))
  (define w3 (open-window (column other) #:width 200 #:height 80 #:theme light-theme))
  ;; A command is for the window with the keyboard, and for the one in front only while none has it: somebody clicked
  ;; on a window of the checks, say, so this program is active (#276)
  (when (tell (tell (objc_lookUpClass "NSApplication") sharedApplication) keyWindow) (tellv (nswin-of (native-window-handle w3)) makeKeyWindow))
  (root-focus! (window-root w3) other) (settle)
  (define (state t open?) (car (menu-item-state t #:open? open?)))
  (check-true (state "cut" #f) "its key is taken, though the application's own is not enabled")
  (check-false (state "cut" #t) "with nothing selected it is grey in the open menu (#193)")
  (check-true (state "select-all" #t))
  (text-field-select-all! other) (settle)
  (check-true (state "cut" #t))
  (root-focus! (window-root w3) #f) (settle)
  (check-false (state "cut" #t) "no element takes it")
  (check-true (state "Plain" #t))
  (root-focus! (window-root w3) other) (settle)
  (define before (text-field-value name))
  (perform-menu-command! "select-all") (perform-menu-command! "cut") (settle)
  (check-equal? (list (text-field-value other) (text-field-value name) ran) (list "" before '()))
  (check-equal? (wait-for-answer request-clipboard-text) "second")
  (window-close! w3) (settle)
  (perform-menu-command! "Plain") (settle)
  (check-equal? ran '(plain)))

(test-case "the pointer's shape reaches the view, which has a cursor rectangle of it (#64)"
  (define shape (from "backend.rkt" 'window-cursor))
  (define (move-to! el)
    (define b (element-absolute-bounds el))
    (tellv view mouseMoved: (mouse-event 5 (+ (rect-x b) 20) (+ (rect-y b) (/ (rect-h b) 2)))) (settle))
  (move-to! name)
  (check-eq? (shape h) 'text)
  (tellv nswin resetCursorRects)
  (move-to! ok)
  (check-eq? (shape h) 'default))

;; ---- host services: the work queue, timers, the clipboard, the appearance, the file panels ----------

(test-case "call-soon and call-after run on the driver's thread; a cancelled timer never runs"
  (define log '())
  (call-soon (lambda () (set! log (cons 'soon log))))
  (define cancel (call-after 10 (lambda () (set! log (cons 'cancelled log)))))
  (cancel)
  (call-after 20 (lambda () (set! log (cons 'after log))))
  (for ([_ (in-range 50)] #:break (memq 'after log)) (run-host-step! #:timeout 0.02))
  (check-equal? (reverse log) '(soon after)))

(test-case "the clipboard is NSPasteboard's; the appearance is NSApp's"
  (set-clipboard-text! "rally on cocoa")
  (check-equal? (wait-for-answer request-clipboard-text) "rally on cocoa")
  ;; and it is what a field copies to and pastes from (#184)
  (define held (text-field-value name))
  (define (command! s code) (type! s code #:flags (arithmetic-shift 1 20)))
  (root-focus! r name)
  (command! "a" 0) (command! "v" 9)
  (check-equal? (text-field-value name) "rally on cocoa")
  (type! "!" 18) (command! "a" 0) (command! "c" 8)
  (check-equal? (wait-for-answer request-clipboard-text) "rally on cocoa!")
  (set-text-field-value! name held)
  (check-regexp-match #px"^#[0-9A-F]{6}$" (system-look-accent (system-appearance)) "the accent NSColor answers"))

(test-case "a window that follows the desktop is told of NSApp's appearance as it changes, and of nothing when nothing did"
  (define looks '())       ; what it was told, newest first
  (define w2 (open-window (column (text "follows")) #:width 200 #:height 100
                          #:follow-appearance (lambda (look) (set! looks (cons look looks)) (system-theme look))))
  (define (scheme) (theme-axis (element-theme (root-element (window-root w2))) 'scheme))
  (define (appear! name)
    (tellv (tell NSApplication sharedApplication) setAppearance:
           (and name (tell NSAppearance appearanceNamed: #:type _NSString name)))
    (for ([_ (in-range 5)]) (run-host-step! #:timeout 0.02))
    (list (system-look-scheme (system-appearance)) (scheme)))
  (unless (system-look-high-contrast? (system-appearance))
    (check-equal? (appear! "NSAppearanceNameDarkAqua") '(dark dark))
    (check-equal? (appear! "NSAppearanceNameAqua") '(light light))
    ;; an unchanged look is no event
    (set! looks '())
    (tellv (tell NSNotificationCenter defaultCenter) postNotificationName: #:type _NSString "NSSystemColorsDidChangeNotification" object: #f)
    (tellv (tell (tell NSWorkspace sharedWorkspace) notificationCenter)
           postNotificationName: #:type _NSString "NSWorkspaceAccessibilityDisplayOptionsDidChangeNotification" object: #f)
    (for ([_ (in-range 5)]) (run-host-step! #:timeout 0.02))
    (check-equal? looks '()))
  (appear! #f)
  (window-close! w2))

(test-case "a file panel is asked for over the window, and its answer comes back (what is asked: tests/rally-file-panel-test.rkt)"
  (define (choose mode answer)
    (define got 'none)
    (set! panel-answers (list answer))
    (choose-file w mode (lambda (paths) (set! got paths)) #:name "new.md" #:filters '(("Markdown" ("*.md"))))
    (check-eq? got 'none "the answer is the loop's to give")
    (settle)
    got)
  (check-equal? (choose 'open '("/notes/a.md" "/notes/b.md")) (map string->path '("/notes/a.md" "/notes/b.md")))
  (check-equal? (cadr (car panels-asked)) nswin)
  (check-false (choose 'open #f) "cancelled")
  (check-equal? (choose 'save '("/notes/new.md")) (list (string->path "/notes/new.md")))
  (check-equal? (length panels-asked) 3))

(test-case "an alert is a sheet on the window; wait-for-answer gets the button chosen"
  (call-after 50 (lambda ()
                   (define sheet (tell nswin attachedSheet))
                   ;; the second button, as a click on it would end the sheet
                   (when sheet (tellv nswin endSheet: sheet returnCode: #:type _NSInteger 1001))))
  (check-equal? (wait-for-answer
                 (lambda (done) (ask-choice w "Save changes?" '("Save" "Don't Save" "Cancel") done
                                            #:detail "Your changes will be lost." #:default 0)))
                1))

(import-class NSButton)
(define (press-alert-button! alert-window title)
  (let look ([v (tell alert-window contentView)])
    (define kids (tell v subviews))
    (for/or ([i (in-range (tell #:type _long kids count))])
      (define k (tell kids objectAtIndex: #:type _long i))
      (cond [(and (tell #:type _bool k isKindOfClass: (tell NSButton class)) (equal? (ns->string (tell k title)) title))
             (tellv k performClick: #f) #t]
            [else (look k)]))))
(define (windows-on-screen)
  (define ws (tell (tell NSApplication sharedApplication) windows))
  (for*/list ([i (in-range (tell #:type _long ws count))] [x (in-value (tell ws objectAtIndex: #:type _long i))]
              #:when (tell #:type _bool x isVisible))
    x))

(test-case "an alert over no window stands alone, and the loop goes on meanwhile (#75)"
  (define got 'none)
  (define ticks 0)
  (define before (windows-on-screen))
  (native-window-ask-choice! (from "backend.rkt" 'cocoa-backend) "Cannot open the file" '("Try Again" "Cancel")
                             (lambda (i) (set! got i)) #:detail "It is not there." #:default 0)
  (define (alone) (for/first ([x (in-list (windows-on-screen))] #:unless (member x before)) x))
  (call-after 20 (lambda () (set! ticks (add1 ticks))))
  (for ([_ (in-range 50)] #:break (and (alone) (= ticks 1))) (run-host-step! #:timeout 0.02))
  (check-equal? ticks 1 "a timer runs while the alert is up")
  (check-eq? got 'none)
  (define a (alone))
  (check-true (and a (press-alert-button! a "Cancel")))
  (for ([_ (in-range 50)] #:break (not (eq? got 'none))) (run-host-step! #:timeout 0.02))
  (check-equal? got 1)
  (check-false (alone) "it is gone once answered"))

;; ---- resize and close ------------------------------------------------------------------------------

(test-case "a resize lays out at the new size; the close box closes"
  (tellv nswin setContentSize: #:type (from "ffi.rkt" '_NSSize) ((from "ffi.rkt" 'make-NSSize) 400.0 200.0))
  (settle)
  (check-= (root-width r) 400 0)
  (check-= (root-height r) 200 0)
  (tellv nswin performClose: #f)
  (settle)
  (check-true (window-closed? w))
  (printf "cocoa host: ~a frames, median ~a ms\n" (length (native-window-frame-times w))
          (let ([l (sort (native-window-frame-times w) <)]) (if (null? l) 0 (list-ref l (quotient (length l) 2))))))

(test-case "AppKit is told what a window is allowed, and which window it belongs to (#252)"
  (define owner (open-window (column (text "owner")) #:title "Rally owner" #:width 400 #:height 300 #:x 400 #:y 90 #:theme light-theme))
  (define find (open-window (column (text "find")) #:title "Rally owned" #:width 200 #:height 100 #:theme light-theme
                            #:owner owner #:min-width 150 #:min-height 80 #:resizable? #f))
  (define (ns w) (nswin-of (native-window-handle w)))
  (define least (tell #:type (from "ffi.rkt" '_NSSize) (ns find) contentMinSize))
  (settle)
  (check-equal? (NSSize-width least) 150.0)
  (check-true (ptr-equal? (tell (ns find) parentWindow) (ns owner)))
  (check-equal? (bitwise-and 14 (tell #:type _NSUInteger (ns find) styleMask)) 2 "a close box, and neither of the others")
  (check-equal? (placement-state (window-placement find)) 'normal)
  ;; over its owner's middle, and it goes along when the owner is moved
  (define-values (o f) (values (window-placement owner) (window-placement find)))
  (check-= (- (placement-x f) (placement-x o)) 100 1)
  (tellv (ns owner) setFrameOrigin: #:type _NSPoint (make-NSPoint 300.0 300.0))
  (settle)
  (define-values (o1 f1) (values (window-placement owner) (window-placement find)))
  (check-false (= (placement-x o1) (placement-x o)))
  (check-= (- (placement-x f1) (placement-x o1)) (- (placement-x f) (placement-x o)) 1)
  (check-= (- (placement-y f1) (placement-y o1)) (- (placement-y f) (placement-y o)) 1)
  (window-close! owner)
  (check-true (window-closed? find)))

(test-case "a window opens at the size of its content, and gets no smaller (#323)"
  (define w2 (open-window (column #:align 'start (column #:width 260 #:height 90)) #:title "Rally content" #:theme light-theme
                          #:width 'content #:height 'content #:min-width 'content #:min-height 'content))
  (settle)
  (define r (window-root w2))
  (define (now) (settle) (map exact-round (list (root-width r) (root-height r))))
  (check-equal? (now) '(260 90))
  (window-resize! w2 100 40)
  (check-equal? (now) '(260 90))
  (window-close! w2) (settle))

(test-case "a window gets another size, its corner staying, and a zoomed one when it goes back (#300)"
  (define w2 (open-window (column #:align 'start (column #:width 260 #:height 90)) #:title "Rally size" #:width 300 #:height 200
                          #:x 400 #:y 120 #:theme light-theme))
  (settle)
  (define r (window-root w2))
  (define (now) (settle) (list (root-width r) (root-height r)))
  (define before (window-placement w2))
  (window-resize! w2 360 240)
  (check-equal? (map exact-round (now)) '(360 240))
  (check-= (placement-x (window-placement w2)) (placement-x before) 1)
  (check-= (placement-y (window-placement w2)) (placement-y before) 1)
  (window-resize! w2 #f #f)
  (check-equal? (map exact-round (now)) '(260 90))
  (define n (nswin-of (native-window-handle w2)))
  (tellv n zoom: #f) (settle)
  (check-equal? (placement-state (window-placement w2)) 'maximized)
  (window-resize! w2 380 250) (settle)
  (check-equal? (placement-state (window-placement w2)) 'maximized)
  (tellv n zoom: #f)
  (check-equal? (map exact-round (now)) '(380 250))
  (window-close! w2) (settle))

(test-case "the close box has the dot for unsaved changes, and the title the file's icon (#281)"
  (define unsaved? (signal #f))
  (define here (path->complete-path (find-system-path 'run-file)))
  (define w2 (open-window (column (text "x")) #:title "Notes" #:edited? unsaved? #:file here #:theme light-theme))
  (define n (nswin-of (native-window-handle w2)))
  (check-false (tell #:type _BOOL n isDocumentEdited))
  (signal-set! unsaved? #t)
  (check-true (tell #:type _BOOL n isDocumentEdited))
  (check-equal? (ns->string (tell n title)) "Notes")
  (check-equal? (ns->string (tell (tell n representedURL) path)) (path->string here))
  (window-close! w2) (settle))

(test-case "a choice in a small window opens in a panel past its edge, and is used there (#253)"
  (define chosen #f)
  (define c (choice (for/list ([i (in-range 14)]) (format "Item ~a" i)) #:on-change (lambda (i) (set! chosen i))))
  (define at (car (screens)))
  (define w2 (open-window (column #:padding 8 #:align 'start c) #:title "Small" #:width 200 #:height 60 #:theme light-theme
                          #:x (floor (/ (host-screen-w at) 3)) #:y 120))
  (define h2 (native-window-handle w2))
  (settle)
  (define key-before (tell (tell (objc_lookUpClass "NSApplication") sharedApplication) keyWindow))
  (root-focus! (window-root w2) c) (root-key! (window-root w2) 'key-down #\space)
  (settle)
  (check-equal? (length (popups-of h2)) 1)
  (define p (car (popups-of h2)))
  (define panel (popup-panel p)) (define v (popup-view p))
  (define list-el (car (root-overlays (window-root w2))))
  (define b (element-absolute-bounds list-el))
  (check-true (> (rect-bottom b) 200) "past the window's bottom")
  (check-true (tell #:type _BOOL panel isVisible))
  (check-equal? (tell panel parentWindow) (nswin-of h2))
  (check-false (tell #:type _BOOL panel canBecomeKeyWindow) "the window keeps the keyboard")
  (check-equal? (tell (tell (objc_lookUpClass "NSApplication") sharedApplication) keyWindow) key-before)
  ;; on the screen, it is where the root thinks it is; around it the panel has room for its shadow (#330)
  (define-values (left top) (let ([margins (popup-margins p)]) (values (car margins) (cadr margins))))
  (define (screen-corner win view x y)
    (tell #:type _NSPoint win convertPointToScreen: #:type _NSPoint
          (tell #:type _NSPoint view convertPoint: #:type _NSPoint (make-NSPoint (exact->inexact x) (exact->inexact y)) toView: #f)))
  (define-values (here there) (values (screen-corner panel v left top) (screen-corner (nswin-of h2) (view-of h2) (rect-x b) (rect-y b))))
  (check-= (NSPoint-x here) (NSPoint-x there) 1)
  (check-= (NSPoint-y here) (NSPoint-y there) 1)
  (define s (tell #:type _double panel backingScaleFactor))
  (define (px x) (inexact->exact (floor (* s x))))
  (check-equal? (car (popup-argb p (px (+ left (/ (rect-w b) 2))) (px (+ top (/ (rect-h b) 2))))) 255)
  (check-true (< (car (popup-argb p (px left) (px top))) 255) "its round corner shows what is behind")
  ;; a click on its last row, in the panel's own coordinates, as AppKit sends it
  (define (panel-event type x y)
    (tell NSEvent mouseEventWithType: #:type _NSUInteger type
          location: #:type _NSPoint (tell #:type _NSPoint v convertPoint: #:type _NSPoint (make-NSPoint (exact->inexact x) (exact->inexact y)) toView: #f)
          modifierFlags: #:type _NSUInteger 0 timestamp: #:type _double 0.0
          windowNumber: #:type _NSInteger (tell #:type _NSInteger panel windowNumber) context: #f
          eventNumber: #:type _NSInteger 0 clickCount: #:type _NSInteger 1 pressure: #:type _float 1.0))
  (define-values (row-x row-y) (values (+ left 20) (+ top (rect-h b) -12)))
  (tellv v mouseMoved: (panel-event 5 row-x row-y))
  (settle)
  (check-equal? (root-hovered (window-root w2)) list-el)
  (tellv v mouseDown: (panel-event 1 row-x row-y))
  (tellv v mouseUp: (panel-event 2 row-x row-y))
  (settle)
  (check-equal? chosen 13)
  (check-equal? (popups-of h2) '())
  (window-close! w2) (settle))

(test-case "a press on the title bar closes menus, and the window closes with one open (#253)"
  (define dismissed 0)
  (define (open-one)
    (begin0 (open-window (column #:align 'start (button "Menu" (popup #:open? #t #:on-dismiss (lambda () (set! dismissed (add1 dismissed)))
                                                                       (column #:width 150 #:height 200 (text "x")))))
                         #:title "Menu" #:width 200 #:height 60 #:theme light-theme)
            (settle)))
  (define w2 (open-one))
  (define h2 (native-window-handle w2))
  (check-equal? (length (popups-of h2)) 1)
  (tellv (nswin-of h2) windowWillMove: #f)
  (settle)
  (check-equal? (popups-of h2) '())
  (check-equal? dismissed 1)
  (window-close! w2) (settle)
  (define w3 (open-one))
  (define panel (popup-panel (car (popups-of (native-window-handle w3)))))
  (tellv panel retain)
  (window-close! w3) (settle)
  (check-false (tell #:type _BOOL panel isVisible))
  (tellv panel release))

(test-case "a window that is zoomed keeps the place it goes back to, and goes back there (#252)"
  (define w (open-window (column (text "zoom")) #:title "Rally zoom" #:width 400 #:height 300 #:x 400 #:y 90 #:theme light-theme))
  (settle)
  (define before (window-placement w))
  (define ns (nswin-of (native-window-handle w)))
  (tellv ns zoom: #f)
  (settle)
  (check-equal? (window-placement w) (struct-copy placement before [state 'maximized]))
  (tellv ns zoom: #f)
  (settle)
  (check-equal? (window-placement w) before)
  (window-close! w)
  ;; opened zoomed, it goes back to that place too
  (define again (open-window (column (text "zoom")) #:title "Rally zoom" #:theme light-theme
                             #:placement (struct-copy placement before [state 'maximized])))
  (settle)
  (check-equal? (placement-state (window-placement again)) 'maximized)
  (tellv (nswin-of (native-window-handle again)) zoom: #f)
  (settle)
  (check-equal? (window-placement again) before)
  (window-close! again))

(define in-atomic-mode? (dynamic-require 'ffi/unsafe/atomic 'in-atomic-mode?))
;; Without turns nothing here runs until AppKit's loop is over, so what ends the loop is in the queue before it begins.
(unless turns?
  (test-case "RALLY_NO_TURNS: a window's edge is dragged, and then the content has its last size and the loop goes on"
    (define w2 (open-window (column (text "a")) #:title "Rally live resize" #:width 300 #:height 200 #:theme light-theme))
    (define win2 (nswin-of (native-window-handle w2)))
    (settle)
    (define ticks 0)
    (for ([i 5]) (call-after (* 10 i) (lambda () (set! ticks (add1 ticks)))))
    (post-mouse! win2 1 299 1)
    (for ([i 20]) (post-mouse! win2 6 (+ 299 (* 3 i)) 1))
    (post-mouse! win2 2 356 1)
    (step-until (lambda () (and (= ticks 5) (= (window-width w2) 357) (not (tell #:type _BOOL win2 inLiveResize)))) 5000)
    (settle)
    (check-equal? ticks 5)
    (check-= (root-width (window-root w2)) 357 1)
    (window-close! w2) (settle)))
;; Before #155 this never ended: the loop's timers post the events that end the drag.
;; A drag that goes on until what is counted during it is enough, however slow the machine is (#276), and at most for this long,
;; so that what stands still during the drag fails. A step is (move! i) every ms, at least 20 of them; then (release!).
(define longest-drag 10000)   ; ms
(define (drag-until enough? #:after after #:every ms move! release!)
  (define limit (+ (current-inexact-monotonic-milliseconds) longest-drag))
  (define (step! i)
    (cond [(or (and (>= i 20) (enough?)) (> (current-inexact-monotonic-milliseconds) limit)) (release!)]
          [else (move! (modulo i 20))
                (call-after ms (lambda () (step! (add1 i))))]))
  (call-after after (lambda () (step! 0))))
(when turns?
 (test-case "while a window's edge is dragged, timers and threads run, and the content is drawn at each size (#155)"
  (define painted '())   ; whether each paint of it was in atomic mode
  (define seen (signal 0))
  (define words (text (computed (lambda () (set! painted (cons (in-atomic-mode?) painted)) (format "~a" (signal-ref seen))))))
  (define w2 (open-window (column #:grow 1 words) #:title "Rally live resize" #:width 300 #:height 200 #:theme light-theme))
  (define win2 (nswin-of (native-window-handle w2)))
  (settle)
  (define (live?) (tell #:type _BOOL win2 inLiveResize))
  (define-values (ticks turns widths over?) (values 0 0 '() #f))
  (define other (thread (lambda () (let loop () (sleep 0.01) (when (live?) (set! turns (add1 turns))) (loop)))))
  (define (tick!)
    (when (live?)
      (set! ticks (add1 ticks))
      (signal-set! seen ticks)
      (set! widths (cons (root-width (window-root w2)) widths)))
    (unless over? (call-after 10 tick!)))
  (set! painted '())
  (tick!)
  (post-mouse! win2 1 299 1)
  (define (followed) (remove-duplicates widths))
  (drag-until #:after 60 #:every 15 (lambda () (and (> ticks 10) (> turns 10) (> (length (followed)) 5)))
              (lambda (i) (post-mouse! win2 6 (+ 299 (* 3 i)) 1))
              (lambda () (post-mouse! win2 2 356 1) (set! over? #t)))
  (step-until (lambda () (and over? (not (live?)))) (+ longest-drag 5000))
  (kill-thread other)
  (settle)
  (check-true (> ticks 10) (format "~a timers during the drag" ticks))
  (check-true (> turns 10) (format "~a turns of another thread" turns))
  (check-true (> (length (followed)) 5) (format "the content followed: ~a" (reverse (followed))))
  (check-= (root-width (window-root w2)) 357 1)
  (check-true (and (pair? painted) (not (ormap values painted))) "no signal was computed in atomic mode")
  (window-close! w2) (settle)))

;; While a native menu is open: visible-checks.rkt, apart, because a menu shows on the screen (#309).

;; ---- nothing on the screen (#309) ---------------------------------------------------------------------

;; Under RALLY_HIDDEN=1 a window has all that one on the screen has, but shows nothing.
(when (equal? (getenv "RALLY_HIDDEN") "1")
  (test-case "RALLY_HIDDEN: windows, popups and sheets are on the display, transparent, and get frames (#309)"
    (define c (choice '("One" "Two" "Three" "Four" "Five" "Six" "Seven" "Eight") #:name "Pick"))
    (define w2 (open-window (column #:padding 8 #:align 'start c (progress #:name "Busy" #:value #f)) #:title "Rally hidden"
                            #:width 200 #:height 60 #:theme light-theme))
    (define win2 (nswin-of (native-window-handle w2)))
    (define NSApp (tell (objc_lookUpClass "NSApplication") sharedApplication))
    (define (shown)
      (define all (tell NSApp windows))
      (for*/list ([i (in-range (tell #:type _NSUInteger all count))]
                  [n (in-value (tell all objectAtIndex: #:type _NSUInteger i))]
                  #:when (tell #:type _BOOL n isVisible))
        n))
    (define (check-hidden what)
      (for ([n (in-list (shown))])
        (check-true (< 0 (tell #:type _double n alphaValue) 0.01) (format "~a: ~a" what (ns->string (tell n className))))
        (check-true (tell #:type _BOOL n ignoresMouseEvents) what)))
    (settle)
    (check-hidden "a window")
    (check-not-false (tell win2 screen) "it is on a display")
    (check-true (bitwise-bit-set? (tell #:type _NSUInteger win2 occlusionState) 1) "AppKit counts it as visible")
    (define before (length (native-window-frame-times w2)))
    (settle 60)
    (check-true (> (length (native-window-frame-times w2)) (+ before 10)) "what moves goes on")
    (root-focus! (window-root w2) c) (root-key! (window-root w2) 'key-down #\space) (settle)
    (check-equal? (length (popups-of (native-window-handle w2))) 1)
    (check-hidden "a popup")
    (root-key! (window-root w2) 'key-down 'escape) (settle)
    (ask-choice w2 "Hidden?" '("OK") void)
    (settle 20)
    (check-not-false (tell win2 attachedSheet))
    (check-hidden "a sheet")
    (tellv win2 endSheet: (tell win2 attachedSheet)) (settle 20)
    (window-close! w2) (settle)))

;; ---- the text view (#123) ----------------------------------------------------------------------------

(test-case "a text view takes AppKit's own keys and a composition"
  (define tv (text-view (text-document "one\ntwo") #:grow 1 #:name "Text"))
  (define w2 (open-window (column #:grow 1 tv) #:title "Rally text view" #:width 320 #:height 160 #:theme light-theme))
  (define v2 (view-of (native-window-handle w2)))
  (define win2 (nswin-of (native-window-handle w2)))
  (settle)
  (root-focus! (window-root w2) tv) (settle)
  (define (now) (editor-state-string (text-view-document tv)))
  (define (key2! chars code [flags 0])
    (tellv v2 keyDown:
           (tell NSEvent keyEventWithType: #:type _NSUInteger 10 location: #:type _NSPoint (make-NSPoint 0.0 0.0)
                 modifierFlags: #:type _NSUInteger flags timestamp: #:type _double 0.0
                 windowNumber: #:type _NSInteger (tell #:type _NSInteger win2 windowNumber) context: #f
                 characters: #:type _NSString chars charactersIgnoringModifiers: #:type _NSString chars
                 isARepeat: #:type _BOOL #f keyCode: #:type _ushort code))
    (settle))
  (define fn #x800000)   ; an arrow's event has the function flag
  (key2! "a" 0) (key2! "b" 11)
  (check-equal? (now) "abone\ntwo")
  (key2! "\uF701" 125 fn) (key2! "c" 8)   ; Down
  (check-equal? (now) "abone\ntwco")
  (key2! "\r" 36)
  (check-equal? (now) "abone\ntwc\no")
  (key2! "\u007F" 51)
  (check-equal? (now) "abone\ntwco")
  (define none (make-NSRange (sub1 (arithmetic-shift 1 63)) 0))
  (tellv v2 setMarkedText: #:type _NSString "に" selectedRange: #:type _NSRange (make-NSRange 1 0) replacementRange: #:type _NSRange none)
  (settle)
  (check-equal? (now) "abone\ntwco" "a composition is shown, not inserted")
  (tellv v2 insertText: #:type _NSString "日" replacementRange: #:type _NSRange none)
  (settle)
  (check-equal? (now) "abone\ntwc日o")
  (check-true (pair? (native-window-frame-times w2)))
  (window-close! w2) (settle))

(test-case "a selection held below the window goes on by the loop's own clock, with no event (#175)"
  (define tv (text-view (text-document (apply string-append (for/list ([_ 200]) "a line\n"))) #:grow 1 #:name "Text"))
  (define w2 (open-window (column #:grow 1 tv) #:title "Rally held selection" #:width 320 #:height 160 #:theme light-theme))
  (settle)
  (define r (window-root w2))
  (define (caret) (let-values ([(_a c) (text-view-selection tv)]) c))
  (root-pointer! r 'pointer-down 40 20) (root-pointer! r 'pointer-move 40 200)
  (define held (caret))
  (define until (+ (current-inexact-milliseconds) 600))
  (let loop () (when (< (current-inexact-milliseconds) until) (run-host-step! #:timeout 0.7) (loop)))
  (check-true (> (caret) (+ held 14)))
  (root-pointer! r 'pointer-up 40 200)
  (window-close! w2) (settle))

;; ---- values and ranges for VoiceOver (#208 to #213) ---------------------------------------------

(test-case "VoiceOver reads and moves a slider, and knows a switch, a radio button and a password"
  (define s (slider #:name "Volume" #:value 20 #:step 5 #:format (lambda (v) (format "~a percent" v))))
  (define g (radio-group '("Small" "Large") #:name "Size"))
  (define w2 (open-window (column s (progress #:name "Copying" #:value 0.5) (switch "Dark" #:checked? #t) g
                                  (text-field "abc" #:name "Password" #:obscured? #t))
                          #:title "Rally values for VoiceOver" #:width 240 #:height 260 #:theme light-theme))
  (settle)
  (define all (children (view-of (native-window-handle w2))))
  (define (named n) (for/first ([c all] #:when (equal? (ax-label c) n)) c))
  (define (number id) (tell #:type _double id doubleValue))
  (define p (named "Volume"))
  (check-equal? (role p) "AXSlider")
  (check-equal? (map number (list (tell p accessibilityMinValue) (tell p accessibilityValue) (tell p accessibilityMaxValue))) '(0.0 20.0 100.0))
  (check-equal? (ns->string (tell p accessibilityValueDescription)) "20 percent")
  (check-equal? (tell #:type _NSInteger p accessibilityOrientation) 2 "horizontal")
  (check-true (tell #:type _BOOL p accessibilityPerformIncrement)) (settle) (check-equal? (slider-value s) 25)
  (check-true (tell #:type _BOOL p accessibilityPerformDecrement)) (settle) (check-equal? (slider-value s) 20)
  (tellv p setAccessibilityValue: (tell (objc_lookUpClass "NSNumber") numberWithDouble: #:type _double 61.0)) (settle)
  (check-equal? (slider-value s) 60)
  (check-equal? (list (role (named "Copying")) (number (tell (named "Copying") accessibilityValue))) '("AXProgressIndicator" 50.0))
  (define (subrole o) (ns->string (tell o accessibilitySubrole)))
  (check-equal? (list (role (named "Dark")) (subrole (named "Dark")) (number (tell (named "Dark") accessibilityValue))) '("AXCheckBox" "AXSwitch" 1.0))
  (check-equal? (role (named "Size")) "AXRadioGroup")
  (check-equal? (for/list ([c (children (named "Size"))]) (list (role c) (ax-label c) (number (tell c accessibilityValue))))
                '(("AXRadioButton" "Small" 1.0) ("AXRadioButton" "Large" 0.0)))
  (check-equal? (list (subrole (named "Password")) (ns->string (tell (named "Password") accessibilityValue))) '("AXSecureTextField" "\u2022\u2022\u2022"))
  (window-close! w2) (settle))

;; ---- text for VoiceOver (#180) -----------------------------------------------------------------------

(test-case "VoiceOver reads a text view's lines, finds its caret, and moves it"
  (define NSRange-location (from "ffi.rkt" 'NSRange-location)) (define NSRange-length (from "ffi.rkt" 'NSRange-length))
  (define (pair r) (cons (NSRange-location r) (NSRange-length r)))
  (define words "a line that is long enough to be wrapped in two")
  (define doc (string-append "one \U0001F600 x\n" words "\nlast"))
  (define tv (text-view (text-document doc) #:grow 1 #:name "Text"
                        #:decorations (decoration-set (list (virtual-text 3 ": hint")))))
  (define w2 (open-window (column #:grow 1 tv) #:title "Rally text for VoiceOver" #:width 220 #:height 200 #:theme light-theme))
  (define v2 (view-of (native-window-handle w2)))
  (settle)
  (root-focus! (window-root w2) tv) (settle)
  (define p (tell v2 accessibilityFocusedUIElement))
  (check-equal? (role p) "AXTextArea") (check-equal? (ax-label p) "Text")
  (check-equal? (tell #:type _NSString p accessibilityValue) doc)
  (check-equal? (tell #:type _NSInteger p accessibilityNumberOfCharacters) (add1 (string-length doc)) "an emoji is two units")
  (define (line-range k) (tell #:type _NSRange p accessibilityRangeForLine: #:type _NSInteger k))
  (define (string-for r) (tell #:type _NSString p accessibilityStringForRange: #:type _NSRange r))
  (define (line k) (string-for (line-range k)))
  (define (select! at len) (tellv p setAccessibilitySelectedTextRange: #:type _NSRange (make-NSRange at len)) (settle))
  (define (selected) (pair (tell #:type _NSRange p accessibilitySelectedTextRange)))
  (define (caret-line) (tell #:type _NSInteger p accessibilityInsertionPointLineNumber))
  (check-equal? (line 0) "one \U0001F600 x\n")
  (check-true (regexp-match? #rx"^a line that" (line 1)) (line 1))
  (check-equal? (string-append (line 1) (line 2)) (string-append words "\n") "a wrapped line is two lines")
  (check-equal? (line 3) "last")
  (check-equal? (pair (line-range 9)) (cons (from "ffi.rkt" 'NSNotFound) 0))
  ;; moving the caret by the selected range, in units, moves Rally's in characters
  (select! 7 0)
  (check-equal? (call-with-values (lambda () (text-view-selection tv)) cons) '(6 . 6))
  (check-equal? (selected) '(7 . 0)) (check-equal? (caret-line) 0)
  (select! 4 2)
  (check-equal? (tell #:type _NSString p accessibilitySelectedText) "\U0001F600")
  (select! (car (pair (line-range 2))) 0)
  (check-equal? (caret-line) 2)
  ;; where a range is on the screen, and what is at a place there
  (define (frame at len) (tell #:type _NSRect p accessibilityFrameForRange: #:type _NSRange (make-NSRange at len)))
  (define (corner f) (cons (NSPoint-x (NSRect-origin f)) (NSPoint-y (NSRect-origin f))))
  (define f0 (frame 0 1)) (define f1 (frame 1 1)) (define last-frame (frame (- (add1 (string-length doc)) 4) 1))
  (check-true (< (car (corner f0)) (car (corner f1)))) (check-true (> (cdr (corner f0)) (cdr (corner last-frame))) "y goes up")
  (check-true (< 2 (NSSize-width (NSRect-size f0)) 30))
  (check-equal? (pair (tell #:type _NSRange p accessibilityRangeForPosition:
                            #:type _NSPoint (make-NSPoint (+ (car (corner f1)) 2.0) (+ (cdr (corner f1)) 4.0)))) '(1 . 1))
  (check-equal? (pair (tell #:type _NSRange p accessibilityRangeForIndex: #:type _NSInteger 5)) '(4 . 2))
  (check-equal? (ns->string (tell p accessibilityAttributedStringForRange: #:type _NSRange (make-NSRange 0 3))) "one")
  ;; an edit is there at once, by the keyboard and by a client
  (select! 0 0)
  (tellv p setAccessibilitySelectedText: #:type _NSString "Now ") (settle)
  (check-equal? (line 0) "Now one \U0001F600 x\n") (check-equal? (selected) '(4 . 0))
  (check-equal? (map ax-label (children p)) '(": hint") "a hint is a child, not in the text (#179)")
  (check-true (tell #:type _BOOL p isAccessibilitySelectorAllowed: #:type _SEL (selector setAccessibilityValue:)))
  (window-close! w2) (settle))

(test-case "a one-line field has its text and caret too"
  (define fd (text-field #:value "ab \U0001F600 c"))
  (define w2 (open-window (column fd (button "Go")) #:title "Rally field for VoiceOver" #:width 220 #:height 100 #:theme light-theme))
  (define v2 (view-of (native-window-handle w2)))
  (settle)
  (root-focus! (window-root w2) fd) (settle)
  (define p (tell v2 accessibilityFocusedUIElement))
  (check-equal? (role p) "AXTextField")
  (check-equal? (tell #:type _NSInteger p accessibilityNumberOfCharacters) 7)
  (tellv p setAccessibilitySelectedTextRange: #:type _NSRange (make-NSRange 5 2)) (settle)
  (check-equal? (tell #:type _NSString p accessibilitySelectedText) " c")
  (define f (tell #:type _NSRect p accessibilityFrameForRange: #:type _NSRange (make-NSRange 0 1)))
  (check-true (< 2 (NSSize-width (NSRect-size f)) 20))
  (window-close! w2) (settle))

;; The same through AXUIElement, the interface VoiceOver itself uses, which AppKit answers from the methods above. It may
;; be asked about one's own process. Only the window's own children that are Rally's are read.
(test-case "through the accessibility API: a text view offers lines, caret and selection, and a button does not"
  (define hi (ffi-lib "/System/Library/Frameworks/ApplicationServices.framework/ApplicationServices"))
  (define-syntax-rule (define-ax id name type) (define id (get-ffi-obj name hi type)))
  (define-ax trusted? "AXIsProcessTrusted" (_fun -> _stdbool))
  ;; These calls run the views' accessibility methods, where a collection may happen: what they write to must not move (#207).
  (define-ax app-of "AXUIElementCreateApplication" (_fun _int -> _pointer))
  (define-ax value-of "AXUIElementCopyAttributeValue" (_fun _pointer _NSString (v : (_ptr o _id atomic-interior)) -> (e : _int) -> (and (zero? e) v)))
  (define-ax answer-of "AXUIElementCopyParameterizedAttributeValue" (_fun _pointer _NSString _id (v : (_ptr o _id atomic-interior)) -> (e : _int) -> (and (zero? e) v)))
  (define-ax questions-of "AXUIElementCopyParameterizedAttributeNames" (_fun _pointer (v : (_ptr o _id atomic-interior)) -> (e : _int) -> (and (zero? e) v)))
  (define (items a) (if a (for/list ([i (in-range (tell #:type _NSUInteger a count))]) (tell a objectAtIndex: #:type _NSUInteger i)) '()))
  (define tv (text-view (text-document "one\ntwo words\nthree") #:grow 1 #:name "Text"))
  (define w2 (open-window (column #:grow 1 tv (button "Go")) #:title "Rally AX" #:width 260 #:height 160 #:theme light-theme))
  (settle)
  (root-focus! (window-root w2) tv) (text-view-select! tv 6 6) (settle)
  (cond
    [(not (trusted?)) (printf "cocoa host: the accessibility API was not asked: this process has no permission for it\n")]
    [else
     (define app (app-of ((get-ffi-obj "getpid" #f (_fun -> _int)))))
     (define win (for/first ([x (in-list (items (value-of app "AXWindows")))] #:when (equal? (ns->string (value-of x "AXTitle")) "Rally AX")) x))
     (check-not-false win)
     (define-values (text go) (apply values (for/list ([x (in-list (items (value-of win "AXChildren")))] [_ 2]) x)))
     (check-equal? (list (ns->string (value-of text "AXRole")) (ns->string (value-of go "AXRole"))) '("AXTextArea" "AXButton"))
     (define asks (map ns->string (items (questions-of text))))
     (for ([a '("AXLineForIndex" "AXRangeForLine" "AXStringForRange" "AXBoundsForRange" "AXRangeForPosition")]) (check-not-false (member a asks) a))
     (check-false (member "AXLineForIndex" (map ns->string (items (questions-of go)))))
     (define line (value-of text "AXInsertionPointLineNumber"))
     (check-equal? (tell #:type _NSInteger line integerValue) 1)
     (check-equal? (ns->string (answer-of text "AXStringForRange" (answer-of text "AXRangeForLine" line))) "two words\n" "the caret's line")])
  (window-close! w2) (settle))

(test-case "a client is told of an edit, and not of a scroll, as a changed text"
  (define changed? (from "accessibility.rkt" 'text-changed?))
  (define-values (text-run text-content) (values (dynamic-require (build-path cocoa 'up 'up "semantics.rkt") 'text-run) (dynamic-require (build-path cocoa 'up 'up "semantics.rkt") 'text-content)))
  (define (content from strings) (text-content (let loop ([a from] [ss strings]) (if (null? ss) '() (cons (text-run a (car ss) #f) (loop (+ a (string-length (car ss))) (cdr ss))))) 0 0 30))
  (check-false (changed? (content 0 '("one\n" "two\n")) (content 4 '("two\n" "three\n"))) "scrolled")
  (check-false (changed? (content 0 '("one two\n")) (content 0 '("one " "two\n"))) "wrapped anew")
  (check-true (changed? (content 0 '("one\n" "two\n")) (content 4 '("twa\n" "three\n")))))

;; ---- drag and drop (#16) -----------------------------------------------------------------------------------
;; What AppKit gives a view under a drag is an object with these methods, so one of our own stands for it, with a
;; pasteboard of its own: the person's clipboard and pointer are left alone. A person must still drag by hand between
;; Rally and another application, and between two Rally windows.
(import-class NSObject)
(define-objc-class RallyCheckDrag NSObject
  [source pasteboard at operations]
  [-a _pointer (draggingSource) source]
  [-a _id (draggingPasteboard) pasteboard]
  [-a _NSPoint (draggingLocation) at]
  [-a _NSUInteger (draggingSourceOperationMask) operations])

(test-case "a dragging pasteboard holds text and files, as Rally writes and reads them"
  (define-values (drag-items pasteboard-data) (values (from "drag.rkt" 'drag-items) (from "drag.rkt" 'pasteboard-data)))
  (define (there-and-back data)
    (define pb (tell (objc_lookUpClass "NSPasteboard") pasteboardWithUniqueName))
    (tellv pb clearContents)
    (define items (drag-items data))
    (tellv pb writeObjects: (tell (objc_lookUpClass "NSArray") arrayWithObjects: #:type (_list i _id) items count: #:type _NSUInteger (length items)))
    (begin0 (pasteboard-data pb) (tellv pb releaseGlobally)))
  ;; the file system's own spelling of a letter with an accent comes back
  (define (spelled d) (list (drag-data-text d) (map string-normalize-nfc (drag-data-files d))))
  (for ([d (list (drag-data #:text "naïve ✓\nline two") (drag-data #:files '("/tmp/a b.txt" "/tmp/dïr/#100% ?.txt"))
                 (drag-data #:text "both" #:files '("/tmp/c")))])
    (check-equal? (spelled (there-and-back d)) (spelled d)))
  (check-false (there-and-back (drag-data #:value 'mine)) "a value stays in the process"))

(test-case "what may be done with a drag, as AppKit's masks"
  (define-values (mask->actions actions->mask) (values (from "drag.rkt" 'mask->actions) (from "drag.rkt" 'actions->mask)))
  (for ([as '((copy) (move) (move copy))]) (check-equal? (mask->actions (actions->mask as)) as))
  (check-equal? (mask->actions 0) '())
  (check-equal? (mask->actions 2) '() "only a link")
  (check-equal? (mask->actions 32) '(move) "the Trash took it"))

(define (drag-window #:source [source #f] #:over [over drop-event-action] title heard)
  (define a (text "from" #:height 40 #:drag source))
  (define b (text "to" #:height 40
                  #:drop (drop-target #:over over #:on-leave (lambda () (heard 'left))
                                      #:on-drop (lambda (e action) (heard action (drag-data-text (drop-event-data e)))))))
  (define w2 (open-window (column #:align 'stretch a b) #:title title #:width 200 #:height 80 #:theme light-theme))
  (settle)
  (values w2 (native-window-handle w2)))

(test-case "a drag from another application is answered as the driver last said, and dropped"
  (define log '()) (define (heard . v) (set! log (append log (list v))))
  (define asked 0)   ; how often the target has said what a drop would do
  (define-values (w2 h2) (drag-window "Rally drop" heard #:over (lambda (e) (set! asked (add1 asked)) (drop-event-action e))))
  (define v2 (view-of h2))
  (define pb (tell (objc_lookUpClass "NSPasteboard") pasteboardWithUniqueName))
  (tellv pb retain)
  (tellv pb clearContents)
  (void (tell #:type _bool pb setString: #:type _NSString "plum" forType: #:type _NSString "public.utf8-plain-text"))
  (define info (tell (tell RallyCheckDrag alloc) init))
  ;; source is left unset, which reads as #f: Racket 9.3 reads a variable whose first value is #f from a bad address
  (set-ivar! info pasteboard pb) (set-ivar! info operations 17)   ; move or copy
  (define (at! y) (set-ivar! info at (make-NSPoint 100.0 (exact->inexact y))))               ; y up from the window's bottom
  (define (over!) (begin0 (tell #:type _NSUInteger v2 draggingUpdated: info) (settle 2)))
  (at! 20)
  (check-equal? (tell #:type _NSUInteger v2 draggingEntered: info) 0 "nothing is known yet")
  (settle 2)
  (check-equal? (over!) 1 "a copy: the other application keeps its own")
  (at! 60) (over!)
  (check-equal? (over!) 0 "nothing takes it there")
  (check-false (tell #:type _bool v2 performDragOperation: info))
  (settle)
  (check-equal? log '((left)))
  (check-equal? (tell #:type _NSUInteger v2 draggingEntered: info) 0)
  (at! 20) (over!)
  (check-equal? (over!) 1)
  (check-true (tell #:type _bool v2 performDragOperation: info))
  (settle)
  (check-equal? log '((left) (left) (copy "plum")))
  (check-false (root-dragged (window-root w2)))
  ;; AppKit tells of another application's drag inside its wait for events, so once more from the run loop. It drops only where
  ;; the last answer was that a drop does something, so each step waits for the answer to the one before (#276)
  (define (soon! ms method) (tellv v2 performSelector: #:type _SEL method withObject: info afterDelay: #:type _double (/ ms 1000.0)))
  (set! log '())
  (for ([method (in-list (list (selector draggingEntered:) (selector draggingUpdated:)))])
    (define before asked)
    (soon! 30 method)
    (step-until (lambda () (> asked before)) 5000)
    (check-true (> asked before) "the driver heard of it"))
  (soon! 30 (selector performDragOperation:))
  (step-until (lambda () (pair? (cdr (append log '(1))))) 3000)
  (check-equal? log '((left) (copy "plum")) "a drag that comes while the program is idle")
  (tellv pb releaseGlobally)
  (window-close! w2) (settle))

(test-case "a drag that leaves goes to AppKit only while the button is held"
  (define ended '())
  (define-values (w2 h2) (drag-window "Rally not held" void
                                      #:source (lambda (x y) (drag (drag-data #:text "a") #:on-end (lambda (a) (set! ended (cons a ended)))))))
  (define win2 (nswin-of h2))
  (post-mouse! win2 1 100 60) (settle 2)
  (post-mouse! win2 6 110 60) (settle 2)
  (post-mouse! win2 6 -20 60) (settle 2)
  (check-true (drag-data? (root-dragged (window-root w2))) "no button is really down here, so it is still the window's own")
  (post-mouse! win2 2 -20 60) (settle)
  (check-equal? ended '(#f))
  (window-close! w2) (settle))

;; AppKit runs a drag from inside its wait for events. The session is begun as the backend does, only with no button
;; held; it ends with the mouse-up posted here.
;; DIAGNOSIS ONLY, never merged: what ends a dragging session that nobody releases?
(define (try-session! name moves? release-at)
  (define-values (w2 h2) (drag-window "Rally session" void))
  (define win2 (nswin-of h2))
  (define e (tell NSEvent mouseEventWithType: #:type _NSUInteger 6 location: #:type _NSPoint (make-NSPoint 100.0 60.0)
                  modifierFlags: #:type _NSUInteger 0 timestamp: #:type _double (/ (current-inexact-monotonic-milliseconds) 1000.0)
                  windowNumber: #:type _NSInteger (tell #:type _NSInteger win2 windowNumber) context: #f
                  eventNumber: #:type _NSInteger 0 clickCount: #:type _NSInteger 1 pressure: #:type _float 1.0))
  (define-values (ticks turns released posted over?) (values 0 0 #f 0 #f))
  (define session? (from "backend.rkt" 'session?))
  (define began (current-inexact-monotonic-milliseconds))
  (define (now) (exact-round (- (current-inexact-monotonic-milliseconds) began)))
  (define (tick!) (when (session?) (set! ticks (add1 ticks))) (unless over? (call-after 10 tick!)))
  (define other (thread (lambda () (let loop () (sleep 0.01) (when (session?) (set! turns (add1 turns))) (loop)))))
  (tick!)
  ((from "backend.rkt" 'start-session!) h2 e (drag-data #:text "a") '(copy move) (image-picture (make-image 40 20 #:scale 2)))
  (define (step! i)
    (unless over?
      (cond [(> (now) release-at) (set! released (now)) (post-mouse! win2 2 100 40)]
            [else (when moves? (set! posted (add1 posted)) (post-mouse! win2 6 100 (- 60 (modulo i 20))))
                  (call-after 20 (lambda () (step! (add1 i))))])))
  (call-after 100 (lambda () (step! 0)))
  (step-until (lambda () (not (session?))) (+ release-at 5000))
  (eprintf "DIAG ~a: ended ~a at ~a ms, release posted at ~a, moves ~a, ticks ~a, turns ~a, buttons ~a\n"
           name (not (session?)) (now) released posted ticks turns (tell #:type _NSUInteger NSEvent pressedMouseButtons))
  (set! over? #t) (kill-thread other)
  (window-close! w2) (settle))
(for ([_ 6]) (try-session! "moves, release at 3000" #t 3000))
(for ([_ 6]) (try-session! "no moves, release at 3000" #f 3000))
(test-case "while AppKit has a drag, timers and threads run, and the driver hears of its end"
  (define-values (w2 h2) (drag-window "Rally session" void))
  (define win2 (nswin-of h2))
  (define e (tell NSEvent mouseEventWithType: #:type _NSUInteger 6 location: #:type _NSPoint (make-NSPoint 100.0 60.0)
                  modifierFlags: #:type _NSUInteger 0 timestamp: #:type _double (/ (current-inexact-monotonic-milliseconds) 1000.0)
                  windowNumber: #:type _NSInteger (tell #:type _NSInteger win2 windowNumber) context: #f
                  eventNumber: #:type _NSInteger 0 clickCount: #:type _NSInteger 1 pressure: #:type _float 1.0))
  (define-values (ticks turns over?) (values 0 0 #f))
  (define session? (from "backend.rkt" 'session?))
  (define (tick!) (when (session?) (set! ticks (add1 ticks))) (unless over? (call-after 10 tick!)))
  (define other (thread (lambda () (let loop () (sleep 0.01) (when (session?) (set! turns (add1 turns))) (loop)))))
  (tick!)
  (define (post-moves! i) (post-mouse! win2 6 100 (- 60 i)))
  (define (release!) (post-mouse! win2 2 100 40))
  ((from "backend.rkt" 'start-session!) h2 e (drag-data #:text "a") '(copy move) (image-picture (make-image 40 20 #:scale 2)))
  (check-true (session?))
  (cond [turns? (drag-until #:after 100 #:every 20 (lambda () (and (> ticks 15) (> turns 15))) post-moves! release!)]
        ;; no timer may run before it is over, so all is in the queue before it begins
        [else (for ([i (in-range 20)]) (post-moves! i)) (release!)])
  (define began (current-inexact-monotonic-milliseconds))
  (step-until (lambda () (not (session?))) (+ longest-drag 5000))
  (define lasted (exact-round (- (current-inexact-monotonic-milliseconds) began)))
  (set! over? #t)
  (kill-thread other)
  (check-false (session?) "it ended")
  (eprintf "DIAG the check itself: ~a ms, ticks ~a, turns ~a\n" lasted ticks turns)
  (when turns?
    (check-true (> ticks 15) (format "~a timers during the drag, of ~a ms" ticks lasted))
    (check-true (> turns 15) (format "~a turns of another thread, in ~a ms" turns lasted)))
  (window-close! w2) (settle))
