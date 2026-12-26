#lang racket/base
;; What the Cocoa host answers VoiceOver: roles, names, values, menus, and a text's lines and caret. What cocoa.rkt says
;; holds for this.
(require rackunit ffi/unsafe ffi/unsafe/objc
         "../../rally/private/mechanisms/layout.rkt" "../../rally/private/runtime/root.rkt" "../../rally/private/mechanisms/menu-bar.rkt" "../../rally/private/controls/simple.rkt" "../../rally/private/controls/toolbar.rkt"
         "../../rally/private/elements/text-field.rkt" "../../rally/private/elements/slider.rkt" "../../rally/private/elements/progress.rkt" "../../rally/private/elements/text-view.rkt"
         (only-in "../../rally/private/base/text-lib.rkt" decoration-set) (only-in "../../rally/private/tree/text-decoration.rkt" virtual-text) "../../rally/private/theme/default.rkt"
         "../../rally/private/windows/window.rkt" (only-in "../../rally/private/host/native/driver.rkt" native-window-handle)
         "first-window.rkt")

(test-case "VoiceOver's questions are answered by the view: roles, names, values, focus, press"
  (root-focus! r name) (settle)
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
  (define-values (text-run text-content) (values (dynamic-require (build-path cocoa 'up 'up "tree" "semantics.rkt") 'text-run) (dynamic-require (build-path cocoa 'up 'up "tree" "semantics.rkt") 'text-content)))
  (define (content from strings) (text-content (let loop ([a from] [ss strings]) (if (null? ss) '() (cons (text-run a (car ss) #f) (loop (+ a (string-length (car ss))) (cdr ss))))) 0 0 30))
  (check-false (changed? (content 0 '("one\n" "two\n")) (content 4 '("two\n" "three\n"))) "scrolled")
  (check-false (changed? (content 0 '("one two\n")) (content 0 '("one " "two\n"))) "wrapped anew")
  (check-true (changed? (content 0 '("one\n" "two\n")) (content 4 '("twa\n" "three\n")))))
