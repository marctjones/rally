#lang racket/base
;; Drag and drop on the Cocoa host, by its answers to the calls that AppKit makes: no drag of AppKit's own begins here
;; (live-drag-checks.rkt has one). What cocoa.rkt says holds for this.
(require rackunit ffi/unsafe ffi/unsafe/objc
         "../../rally/private/mechanisms/layout.rkt" "../../rally/private/runtime/root.rkt" "../../rally/private/tree/drag.rkt" "../../rally/private/elements/text.rkt" "../../rally/private/theme/default.rkt"
         "../../rally/private/windows/window.rkt" (only-in "../../rally/private/host/native/driver.rkt" native-window-handle)
         (only-in "../../rally/private/drawing/gfx.rkt" render-picture write-picture fill-rect!) (only-in "../../rally/private/drawing/picture.rkt" picture-size)
         "cocoa.rkt")

;; What a screenshot leaves is a TIFF that says how many pixels it has to the inch: here one made by the system from a PNG
(test-case "a TIFF of 144 pixels to the inch comes at scale 2 (#614)"
  (define pasteboard-ref (from "pasteboard.rkt" 'pasteboard-ref))
  (define sharp (render-picture 6 4 #:scale 2 (lambda (g) (fill-rect! g "red" 0 0 6 4))))
  (define file (write-picture sharp))
  (define pb (tell (objc_lookUpClass "NSPasteboard") pasteboardWithUniqueName))
  (define data (tell (objc_lookUpClass "NSData") dataWithBytes: #:type _bytes file length: #:type _NSUInteger (bytes-length file)))
  (define rep (tell (objc_lookUpClass "NSBitmapImageRep") imageRepWithData: data))
  (tellv pb clearContents)
  (void (tell #:type _BOOL pb setData: (tell rep TIFFRepresentation) forType: #:type _NSString "public.tiff"))
  (define p (pasteboard-ref (lambda () pb) 'picture))
  (tellv pb releaseGlobally)
  (check-equal? (and p (call-with-values (lambda () (picture-size p)) list)) '(6 4)))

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
