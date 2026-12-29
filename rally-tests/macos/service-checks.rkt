#lang racket/base
;; What the Cocoa host does beside its windows: queued work and timers, the clipboard, the desktop's appearance, the file
;; panels and alerts. What cocoa.rkt says holds for this.
(require rackunit racket/port racket/system ffi/unsafe ffi/unsafe/objc (only-in "../../rally/private/tree/keep-awake.rkt" keep-awake! let-sleep!)
         "../../rally/private/tree/element-author.rkt" "../../rally/private/mechanisms/layout.rkt" "../../rally/private/runtime/root.rkt" "../../rally/private/drawing/system-look.rkt" (only-in "../../rally/private/drawing/theme.rkt" theme-axis)
         "../../rally/private/elements/text.rkt" "../../rally/private/elements/text-field.rkt" "../../rally/private/theme/default.rkt" "../../rally/private/windows/window.rkt"
         (only-in "../../rally/private/host/native/driver.rkt" native-window-ask-choice!)
         (only-in "../../rally/private/host/cocoa/file-panel.rkt" panel-request-types) "first-window.rkt")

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

(test-case "a file panel is asked for over the window, and its answer comes back (what is asked: rally-tests/rally-file-panel-test.rkt)"
  (define (choose mode answer #:add-ending? [add-ending? #t])
    (define got 'none)
    (answer-panels! (list answer))
    (choose-file w mode (lambda (paths) (set! got paths)) #:name "new.md" #:filters '(("Markdown" ("*.md"))) #:add-ending? add-ending?)
    (check-eq? got 'none "the answer is the loop's to give")
    (settle)
    got)
  (check-equal? (choose 'open '("/notes/a.md" "/notes/b.md")) (map string->path '("/notes/a.md" "/notes/b.md")))
  (check-equal? (cadr (car panels-asked)) nswin)
  (check-false (choose 'open #f) "cancelled")
  (check-equal? (choose 'save '("/notes/new.md")) (list (string->path "/notes/new.md")))
  (check-equal? (length panels-asked) 3)
  ;; a save panel that knows the types would add an ending itself (#646)
  (check-equal? (choose 'save '("/notes/Makefile") #:add-ending? #f) (list (string->path "/notes/Makefile")))
  (check-equal? (panel-request-types (car (car panels-asked))) '())
  (check-equal? (panel-request-types (car (cadr panels-asked))) '("md")))

(test-case "an alert is a sheet on the window; wait-for-answer gets the button chosen"
  (let look ()
    (call-after 50 (lambda ()
                     (define sheet (tell nswin attachedSheet))
                     ;; the second button, as a click on it would end the sheet
                     (if sheet (tellv nswin endSheet: sheet returnCode: #:type _NSInteger 1001) (look)))))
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
  (step-until (lambda () (and (alone) (= ticks 1))) 30000)
  (check-equal? ticks 1 "a timer runs while the alert is up")
  (check-eq? got 'none)
  (define a (alone))
  (check-true (and a (press-alert-button! a "Cancel")))
  (step-until (lambda () (not (eq? got 'none))) 30000)
  (check-equal? got 1)
  (check-false (alone) "it is gone once answered"))

(test-case "the display, or the Mac alone, is kept awake for a reason that pmset lists, until it may sleep (#494)"
  (define (held reason) (regexp-match* (string-append "Prevent[A-Za-z]*Sleep named: \"" reason) (with-output-to-string (lambda () (system* "/usr/bin/pmset" "-g" "assertions")))))
  (define show (keep-awake! #:reason "Rally checks slides"))
  (define export (keep-awake! #:reason "Rally checks export" #:display? #f))
  (check-regexp-match #rx"Display" (apply string-append (held "Rally checks slides")))
  (define for-export (apply string-append (held "Rally checks export")))
  (check-regexp-match #rx"System" for-export)
  (check-false (regexp-match? #rx"Display" for-export))
  (let-sleep! show)
  (check-equal? (held "Rally checks slides") '())
  (check-not-equal? (held "Rally checks export") '())
  (let-sleep! export)
  (check-equal? (held "Rally checks export") '()))
