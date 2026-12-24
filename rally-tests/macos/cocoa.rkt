#lang racket/base
;; What the Cocoa host's checks share. They are in files by subject: contract-, window-, event-, menu-, service-,
;; accessibility- and drag-checks.rkt, and live-drag-checks.rkt for the loops that are AppKit's own.
;; rally-tests/rally-cocoa-host-test.rkt runs each in a process of its own, with RALLY_HOST=cocoa. Input is synthesized as NSEvents
;; sent to the window and its view, as AppKit sends them; the input method and VoiceOver are driven through the very methods
;; they call on the view. What a person must still check by hand (2x on a Retina display, VoiceOver speaking,
;; typing Japanese with the system's input method) is listed in the findings for rally #52.
;;
;; Here are the host's own bindings by name, stand-ins for the person's clipboard and files, and what an accessibility
;; object is asked. The window that several of the files use is in first-window.rkt.
(require rackunit ffi/unsafe ffi/unsafe/objc "../../rally/private/windows/window.rkt" "../on-screen.rkt" "support.rkt")
(provide (all-defined-out) cocoa from settle step-until post-mouse!)

(import-class NSApplication NSAppearance NSNotificationCenter NSWorkspace)

(unless (on-screen? "the Cocoa host's checks") (exit 0))
(check-eq? (current-host) 'cocoa "RALLY_HOST=cocoa selects the Cocoa host")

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
(define (answer-panels! answers) (set! panel-answers answers))   ; for the panels to come, in order; #f: cancelled
((from "panels.rkt" 'use-stand-in-panel!)
 (lambda (req over done)
   (set! panels-asked (cons (list req over) panels-asked))
   (define answer (if (pair? panel-answers) (car panel-answers) #f))
   (when (pair? panel-answers) (set! panel-answers (cdr panel-answers)))
   (done answer)))

;; What VoiceOver asks of an accessibility object
(define (children o) (let ([a (tell o accessibilityChildren)])
                       (for/list ([i (in-range (tell #:type _NSUInteger a count))]) (tell a objectAtIndex: #:type _NSUInteger i))))
(define (role o) (tell #:type _NSString o accessibilityRole))
(define (ax-label o) (tell #:type _NSString o accessibilityLabel))
(define (ax-walk o) (cons o (apply append (map ax-walk (children o)))))
