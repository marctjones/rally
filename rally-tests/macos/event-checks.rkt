#lang racket/base
;; The Cocoa host's events: the pointer, keys and the input method, in a window's controls and in a text view. What cocoa.rkt
;; says holds for this; passwords and a trackpad are in input-checks.rkt.
(require rackunit ffi/unsafe ffi/unsafe/objc
         "../../rally/private/base/geom.rkt" "../../rally/private/tree/element-author.rkt" "../../rally/private/mechanisms/layout.rkt" "../../rally/private/runtime/root.rkt"
         "../../rally/private/elements/text-field.rkt" "../../rally/private/elements/text-view.rkt" (only-in "../../rally/private/base/text-lib.rkt" editor-state-string) "../../rally/private/theme/default.rkt"
         "../../rally/private/windows/window.rkt" (only-in "../../rally/private/host/native/driver.rkt" native-window-handle native-window-frame-times)
         "first-window.rkt")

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

(test-case "the pointer's shape reaches the view, which has a cursor rectangle of it (#64)"
  (define shape (from "backend.rkt" 'window-cursor))
  (define (move-to! el)
    (define b (element-absolute-bounds el))
    (tellv view mouseMoved: (mouse-event 5 (+ (rect-x b) 20) (+ (rect-y b) (/ (rect-h b) 2)))) (settle))
  (move-to! name)
  (check-eq? (shape h) 'text)
  (tellv nswin resetCursorRects)
  (move-to! ok)
  (check-eq? (shape h) 'default)
  ;; one that hides it: the view's rectangle has a cursor of no colour (#493)
  (set-property! ok 'cursor 'none) (settle)
  (check-eq? (shape h) 'none)
  (tellv nswin resetCursorRects)
  (set-property! ok 'cursor #f) (settle)
  (check-eq? (shape h) 'default))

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
  ;; two lines on. A loop that did not wake by itself would be at most one further when the first step ends
  (define until (+ (current-inexact-milliseconds) 30000))
  (define (on?) (> (caret) (+ held 14)))
  (let loop () (unless (or (on?) (>= (current-inexact-milliseconds) until)) (run-host-step! #:timeout 30) (loop)))
  (check-true (on?))
  (root-pointer! r 'pointer-up 40 200)
  (window-close! w2) (settle))
