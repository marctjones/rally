#lang racket/base
;; The Cocoa backend's application and event loop (layer 3, macOS only), with no racket/gui.
;;
;; AppKit wants its events pulled on the main OS thread; every Racket thread of the main place runs
;; there. The pump is a Racket thread of its own: it waits until AppKit has an event (a poller over
;; nextEventMatchingMask: without dequeuing) and sends the ready ones to their windows (sendEvent:), whose
;; callbacks queue host events. The driver's thread (host/native/driver.rkt) syncs on event-evt, ready
;; when one is queued, and takes them with pump!. When no Racket thread can run, Racket's scheduler sleeps
;; inside AppKit (sleep-until-event, installed with unsafe-set-sleep-in-thread!), so the process
;; waits for either an OS event or a Racket wakeup: the scheduler writes to a pipe, and a CFSocket on
;; its other end posts an application-defined event that ends AppKit's wait. This is racket/gui's
;; own scheme (mred/private/wx/cocoa/queue.rkt) without its eventspaces.
;;
;; Objective-C callbacks (a view's mouseDown:, the input method's setMarkedText:) run inside
;; sendEvent:, in atomic mode: they translate the event and queue it (queue-event!), never run Rally
;; code. AppKit can stay inside a sendEvent: for as long as a mouse button is down (a window's edge
;; dragged, a menu open): a run-loop timer then gives Racket's other threads turns (native/turns.rkt),
;; so the driver, timers and the network go on. That needs the pump to be a thread that does nothing
;; else: it is the one that waits under AppKit.
;;
;;   (start!)  (event-evt) -> evt  (pump!) -> host events, oldest first  (queue-event! e)
;;   (call-on-pump! thunk #:while going?)   thunk on the pump's thread, as if AppKit had sent an event; then the pump fetches
;;       events itself for as long as (going?): AppKit runs a drag from inside the fetch, for as long as the button is held,
;;       and a fetch of the scheduler's, or of its sleep, could give no turns
;;   (promote-to-gui!)   a regular application: a Dock icon, the menu bar, in front
;;   (show! w)  (show-child! w parent)  (show-panel! asker w parent handler)   the only ways a window comes on the screen
;;   (application-events-evt) -> evt  (take-application-events!)   what the desktop asks of the application and of no window,
;;       oldest first: (list 'open paths links), 'reopen, 'quit, 'launched when the files it was started with have come, or (list
;;       'command c), a command of its menu. They wait here from the start, so none is lost before the first window
;;   (note-recent-document! path)
;;   app  no-activate?  (add-quit-hook! thunk)   Quit (Command-Q) runs the hooks
;;   (add-active-hook! h)   (h on?) now, and at once, in atomic mode, when the application becomes the active one or stops being it
(require ffi/unsafe ffi/unsafe/schedule ffi/unsafe/atomic "ffi.rkt" "../native/callback.rkt" "../native/event-queue.rkt" "../native/turns.rkt"
         (only-in "../../base/interface-thread.rkt" host-custodian))
(provide hidden? set-app-name! app start! event-evt pump! queue-event! call-on-pump! promote-to-gui! post-dummy-event no-activate? frontmost-window
         show! show-child! show-panel! use!)

(import-class NSObject NSApplication NSEvent NSDate NSUserDefaults NSDictionary NSArray NSRunLoop
              NSAutoreleasePool NSThread NSProcessInfo NSMenu NSMenuItem)

(unless (tell #:type _BOOL NSThread isMainThread)
  (error 'rally/host/cocoa "the Cocoa host runs only in the main place"))

;; AppKit would take the command line's arguments for files to open
(with-autorelease
  (tellv (tell NSUserDefaults standardUserDefaults)
         registerDefaults: (tell NSDictionary dictionaryWithObject: #:type _NSString "NO"
                                 forKey: #:type _NSString "NSTreatUnknownArgumentsAsOpen")))

(define app (tell NSApplication sharedApplication))

;; ---- the wake-up event ------------------------------------------------------------------------------

(define NSApplicationDefined 15)
(define wake-evt
  (retain (tell NSEvent otherEventWithType: #:type _NSUInteger NSApplicationDefined
                location: #:type _NSPoint (make-NSPoint 0.0 0.0)
                modifierFlags: #:type _NSUInteger 0 timestamp: #:type _double 0.0
                windowNumber: #:type _NSInteger 0 context: #:type _pointer #f
                subtype: #:type _short 0 data1: #:type _NSInteger 0 data2: #:type _NSInteger 0)))
(define (post-dummy-event) (tellv app postEvent: wake-evt atStart: #:type _BOOL #t))

;; ---- the application -----------------------------------------------------------------------------

(define NSApplicationActivationPolicyRegular 0)
(define NSApplicationActivationPolicyAccessory 1)

;; RALLY_NO_ACTIVATE=1 (tests, benchmarks): never take the focus from the person at the machine: an
;; accessory application (no Dock icon, no menu bar of its own), windows ordered in without becoming key, which they
;; cannot (backend.rkt), and beside the windows of the program in front: Stage Manager would put that one's away for them.
;; They do come up over what is there. Behind it they would get no frames.
(define no-activate? (or (equal? (getenv "RALLY_NO_ACTIVATE") "1") (equal? (getenv "RALLY_HIDDEN") "1")))
;; RALLY_HIDDEN=1 (the same, and more): nothing shows. Each window is where it would be, on its display, so it has
;; that display's link, scale and work area; but it is as good as transparent, lets the pointer through, and is left
;; out of Mission Control. A native menu shows all the same: AppKit makes its window. A file panel may: another process makes it. So does a window made full
;; screen, for which the display changes to another space (#309).
(define hidden? (equal? (getenv "RALLY_HIDDEN") "1"))

;; ---- windows on the screen -----------------------------------------------------------------------------

;; Every window of the host comes on the screen by one of these three (rally-tests/rally-layering-test.rkt).
(define (conceal! nswin)
  (when no-activate?
    (tellv nswin setCollectionBehavior: #:type _NSUInteger (bitwise-ior (tell #:type _NSUInteger nswin collectionBehavior)
                                                                        NSWindowCollectionBehaviorCanJoinAllApplications)))
  (when hidden?
    (tellv nswin setAlphaValue: #:type _CGFloat (/ 1.0 255.0))   ; not 0: that is a window nobody can see, which gets no frames
    (tellv nswin setHasShadow: #:type _BOOL #f)
    (tellv nswin setIgnoresMouseEvents: #:type _BOOL #t)
    (tellv nswin setCollectionBehavior: #:type _NSUInteger (bitwise-ior NSWindowCollectionBehaviorCanJoinAllApplications
                                                                        NSWindowCollectionBehaviorTransient
                                                                        NSWindowCollectionBehaviorIgnoresCycle))))
(define NSWindowCollectionBehaviorTransient (arithmetic-shift 1 3))
(define NSWindowCollectionBehaviorIgnoresCycle (arithmetic-shift 1 6))
(define NSWindowCollectionBehaviorCanJoinAllApplications (arithmetic-shift 1 18))   ; macOS 13; nothing before
(define (show! nswin)
  (conceal! nswin)
  (if no-activate? (tellv nswin orderFrontRegardless) (tellv nswin makeKeyAndOrderFront: #f)))
;; One that shows already comes to the front and has the keyboard
(define (use! nswin) (tellv nswin makeKeyAndOrderFront: #f))
(define NSWindowAbove 1)
(define (show-child! nswin parent)
  (conceal! nswin)
  (tellv parent addChildWindow: nswin ordered: #:type _NSInteger NSWindowAbove))
;; asker is a file panel or an alert, whose window is nswin; a sheet of parent, or a file panel by itself without one
(define (show-panel! asker nswin parent handler)
  (conceal! nswin)
  (if parent
      (tellv asker beginSheetModalForWindow: parent completionHandler: #:type _pointer handler)
      (tellv asker beginWithCompletionHandler: #:type _pointer handler)))

(define-callback-class RallyAppDelegate NSObject
  []
  [-a _NSUInteger (applicationShouldTerminate: [_id a])
      ;; Quit from the menu: close the windows the ordinary way, and let the program end
      (guarded 0
        (for ([h (in-list quit-hooks)]) (h))
        (post-application-event! 'quit)
        0)] ; NSTerminateCancel: the program ends when its windows are closed
  [-a _void (applicationDidBecomeActive: [_id n]) (guarded (void) (for ([h (in-list active-hooks)]) (h #t)))]
  [-a _void (applicationDidResignActive: [_id n]) (guarded (void) (for ([h (in-list active-hooks)]) (h #f)))]
  [-a _void (application: [_id a] openURLs: [_id urls])
      (guarded (void)
        (define all (for/list ([i (in-range (tell #:type _NSUInteger urls count))])
                      (define u (tell urls objectAtIndex: #:type _NSUInteger i))
                      (if (tell #:type _BOOL u isFileURL) (string->path (tell #:type _NSString u path)) (tell #:type _NSString u absoluteString))))
        (post-application-event! (list 'open (filter path? all) (filter string? all))))]
  [-a _void (applicationDidFinishLaunching: [_id n]) (guarded (void) (post-application-event! 'launched))]
  [-a _BOOL (applicationShouldHandleReopen: [_id a] hasVisibleWindows: [_BOOL visible?])
      (guarded #f (unless visible? (post-application-event! 'reopen)) visible?)])
(define application-events '())           ; newest first; changed in atomic mode only
(define application-sema (make-semaphore 0))
(define (post-application-event! e)
  (start-atomic)
  (set! application-events (cons e application-events))
  (end-atomic)
  (semaphore-post application-sema))
(define (application-events-evt) (semaphore-peek-evt application-sema))
(define (take-application-events!)
  (start-atomic)
  (define l (reverse application-events))
  (set! application-events '())
  (let loop () (when (semaphore-try-wait? application-sema) (loop)))
  (end-atomic)
  l)
(provide application-events-evt take-application-events! post-application-event! note-recent-document!)
(import-class NSDocumentController NSURL)
(define (note-recent-document! path)
  (with-autorelease
    (tellv (tell NSDocumentController sharedDocumentController)
           noteNewRecentDocumentURL: (tell NSURL fileURLWithPath: #:type _NSString (path->string path)))))
(define quit-hooks '())
(provide add-quit-hook!)
(define (add-quit-hook! h) (set! quit-hooks (cons h quit-hooks)))
(define active-hooks '())
(provide add-active-hook!)
(define (add-active-hook! h)
  (set! active-hooks (cons h active-hooks))
  (h (tell #:type _BOOL app isActive)))

(tellv app setDelegate: (tell (tell RallyAppDelegate alloc) init))
(tellv app setActivationPolicy: #:type _NSInteger NSApplicationActivationPolicyAccessory)

;; The application's name: AppKit takes the menu bar's title and the Dock's label from the main
;; bundle's CFBundleName, or the process's name when there is none, as it finishes launching (start!),
;; so a program names itself before its first window.
(import-class NSBundle)
(define (set-app-name! name)
  (with-autorelease
    (tellv (tell NSProcessInfo processInfo) setProcessName: #:type _NSString name)
    (define info (tell (tell NSBundle mainBundle) infoDictionary))
    (when (and info (tell #:type _BOOL info respondsToSelector: #:type _SEL (selector setObject:forKey:)))
      (tellv info setObject: #:type _NSString name forKey: #:type _NSString "CFBundleName"))))

(define promoted? #f)
(define (promote-to-gui!)
  (unless (or promoted? no-activate?)
    (set! promoted? #t)
    (tellv app activateIgnoringOtherApps: #:type _BOOL #t)))

;; ---- the pipe that wakes AppKit when Racket's scheduler has work ---------------------------------------

(define c-pipe (get-ffi-obj 'pipe #f (_fun _pointer -> _int)))
(define c-read (get-ffi-obj 'read #f (_fun _int _pointer _long -> _long)))
(define read-buf (make-bytes 1))
(define-values (ready-fd write-fd)
  (let ([s (malloc 'raw 2 _int)])
    (unless (zero? (c-pipe s)) (error 'rally/host/cocoa "pipe failed"))
    (define ends (ptr-ref s (_array _int 2)))
    (begin0 (values (array-ref ends 0) (array-ref ends 1)) (free s))))

;; The socket's source is on the main run loop only, so AppKit calls this on the main OS thread, while it
;; waits in sleep-until-event. That wait is a blocking foreign call, in which Racket has given up its hold
;; on the thread; #:async-apply is what makes a callback take it back. postEvent:atStart: is one of the
;; few AppKit methods any thread may call, so it would be safe from another thread too.
(define socket-callback
  (foreign-callback (lambda (_socket _kind _address _data _info) (c-read ready-fd read-buf 1) (post-dummy-event))
                    (callback-type (c-type "CFSocketCallBack" (_fun #:atomic? #t #:async-apply (lambda (f) (f)) _pointer _ulong _pointer _pointer _pointer -> _void)) (void))))
(define _CFIndex _long)
(define-cf CFAllocatorGetDefault (_fun -> _pointer))
(define-cf CFSocketCreateWithNative (_fun _pointer _int _ulong _fpointer _pointer -> _pointer))
(define-cf CFSocketCreateRunLoopSource (_fun _pointer _pointer _CFIndex -> _pointer))
(define-cf CFRunLoopAddSource (_fun _pointer _pointer _pointer -> _void))
(define-cf CFRunLoopGetMain (_fun -> _pointer))
(define-cf kCFRunLoopCommonModes _pointer)
(define kCFSocketReadCallBack 1)
(let* ([cfs (CFSocketCreateWithNative (CFAllocatorGetDefault) ready-fd kCFSocketReadCallBack socket-callback #f)]
       [src (CFSocketCreateRunLoopSource (CFAllocatorGetDefault) cfs 0)])
  (CFRunLoopAddSource (CFRunLoopGetMain) src kCFRunLoopCommonModes))

;; ---- pulling events ---------------------------------------------------------------------------------

(define-foundation NSDefaultRunLoopMode _id)
(define distant-future (retain (tell NSDate distantFuture)))
(define NSAnyEventMask (sub1 (arithmetic-shift 1 64)))

;; The next event, or #f: dequeued when dequeue?, and waiting for one when wait?. Atomic mode.
(define (next-event wait? dequeue?)
  (with-blocking-tell
    (tell app nextEventMatchingMask: #:type _NSUInteger NSAnyEventMask
          untilDate: (if wait? distant-future #f)
          inMode: NSDefaultRunLoopMode
          dequeue: #:type _BOOL dequeue?)))

;; Ready when AppKit has an event; polled by the scheduler, in atomic mode.
(struct appkit-ready ()
  #:property prop:evt
  (unsafe-poller (lambda (self wakeups)
                   (if (with-autorelease (next-event #f #f))
                       (values (list self) #f)
                       (values #f self)))))
(define appkit-evt (appkit-ready))

;; Racket's scheduler, with no thread to run, waits here for an AppKit event or its own wakeup.
(define waiting? #f)   ; changed in atomic mode only, as the scheduler sleeps in it
(define (sleep-until-event)
  (set! waiting? #t)
  (with-autorelease (next-event #t #f))
  (set! waiting? #f))
;; Ends that wait, when AppKit called Rally from within it and no event follows: VoiceOver's questions and wishes come so.
(define (wake-if-waiting!) (when waiting? (post-dummy-event)))

;; A timer on the main run loop, in the common modes, so it fires in the loops AppKit runs to track the
;; mouse too. It is set only while an event is being sent: an idle program does not wake for it.
(define _CFTimeInterval _double)
(define-cf CFAbsoluteTimeGetCurrent (_fun -> _CFTimeInterval))
(define-cf CFRunLoopTimerCreate (_fun _pointer _CFTimeInterval _CFTimeInterval _ulong _CFIndex _fpointer _pointer -> _pointer))
(define-cf CFRunLoopAddTimer (_fun _pointer _pointer _pointer -> _void))
(define-cf CFRunLoopTimerSetNextFireDate (_fun _pointer _CFTimeInterval -> _void))
(define turn-interval 0.008)
(define never 1e11)   ; seconds after 2001
;; #:async-apply as above: in a turn during a drag the scheduler may wait in sleep-until-event, and the timer fires
;; there too. give-turns does nothing then.
(define turn-callback
  (foreign-callback (lambda (timer info) (give-turns))
                    (callback-type (c-type "CFRunLoopTimerCallBack" (_fun #:atomic? #t #:async-apply (lambda (f) (f)) _pointer _pointer -> _void)) (void))))
(define turn-timer (CFRunLoopTimerCreate #f never turn-interval 0 0 turn-callback #f))
(CFRunLoopAddTimer (CFRunLoopGetMain) turn-timer kCFRunLoopCommonModes)

;; One dispatch of AppKit's, with turns while it lasts.
(define (with-turns thunk)
  (CFRunLoopTimerSetNextFireDate turn-timer (+ (CFAbsoluteTimeGetCurrent) turn-interval))
  (begin0 (call-dispatching thunk)
          (CFRunLoopTimerSetNextFireDate turn-timer never)))

;; Sends every ready event to its window; each sendEvent: is a foreign call whose callbacks only queue.
(define (dispatch-ready!)
  (let loop ()
    (define more?
      (with-autorelease
        (define e (next-event #f #t))
        (when e
          (with-turns (lambda () (send-event! e))))
        (and e #t)))
    (when more? (loop))))

;; What the pump was asked to do: (cons thunk going?), oldest first; changed in atomic mode only.
(define asked '())
(define asked-sema (make-semaphore 0))
(define (call-on-pump! thunk #:while [going? (lambda () #f)])
  (start-atomic)
  (set! asked (append asked (list (cons thunk going?))))
  (end-atomic)
  (semaphore-post asked-sema))
(define (do-asked!)
  (start-atomic)
  (define next (car asked))
  (set! asked (cdr asked))
  (end-atomic)
  (with-autorelease (with-turns (car next)))
  (let loop ()
    (when ((cdr next))
      (with-autorelease
        (define e (with-turns fetch-soon))
        (when e (with-turns (lambda () (send-event! e)))))
      (sleep 0)
      (loop))))
;; The next event, dequeued, or #f when none came in one turn's time. Not a blocking call: callbacks come under it.
(define (fetch-soon)
  (tell app nextEventMatchingMask: #:type _NSUInteger NSAnyEventMask
        untilDate: (tell NSDate dateWithTimeIntervalSinceNow: #:type _double turn-interval)
        inMode: NSDefaultRunLoopMode
        dequeue: #:type _BOOL #t))

;; A key event reaches the key window. When the application is not active it has none, and AppKit
;; would drop a key posted to this process (CGEventPostToPid: tests, automation, accessibility
;; tools): the menu bar's key equivalents get it first, then the frontmost of the application's
;; windows, as if it were key.
(define NSEventTypeKeyDown 10)
(define NSEventTypeKeyUp 11)
(define (send-event! e)
  (define type (tell #:type _NSUInteger e type))
  (define target
    (and (memv type (list NSEventTypeKeyDown NSEventTypeKeyUp))
         (not (tell app keyWindow))
         (frontmost-window)))
  (cond
    [(not target) (tellv app sendEvent: e)]
    [(and (= type NSEventTypeKeyDown) (tell app mainMenu)
          (tell #:type _BOOL (tell app mainMenu) performKeyEquivalent: e))
     (void)]
    [else (tellv target sendEvent: e)]))
;; By main and not by key: with RALLY_NO_ACTIVATE no window can become key. A popup's panel can become neither.
(define (frontmost-window)
  (define ws (tell app orderedWindows))
  (for/first ([i (in-range (tell #:type _NSUInteger ws count))]
              #:when (let ([w (tell ws objectAtIndex: #:type _NSUInteger i)])
                       (and (tell #:type _BOOL w isVisible) (tell #:type _BOOL w canBecomeMainWindow))))
    (tell ws objectAtIndex: #:type _NSUInteger i)))

;; ---- the queue of host events ----------------------------------------------------------------------

(define queued (make-event-queue))
(define (queue-event! e)
  (event-post! queued e)
  (wake-if-waiting!))
(define (event-evt) (event-queue-evt queued))
(define (pump!) (event-take! queued))

;; The pump's thread lives as long as the process: no program's custodian ends it.
(define (start-pump!)
  (parameterize ([current-custodian host-custodian])
    (thread (lambda () (let loop () (if (eq? (sync appkit-evt asked-sema) asked-sema) (do-asked!) (dispatch-ready!)) (loop))))))

(define started? #f)
(define (start!)
  (unless started?
    (set! started? #t)
    ;; A regular application (Dock icon, menu bar) from launch: switching from accessory to regular
    ;; after finishLaunching leaves AppKit's menu bar showing only the application menu, and its
    ;; other menus inert, until the application is deactivated and activated again.
    (unless no-activate?
      (tellv app setActivationPolicy: #:type _NSInteger NSApplicationActivationPolicyRegular))
    (tellv app finishLaunching)
    (post-dummy-event) ; nextEventMatchingMask: can hang on its first call without one (racket/gui's note)
    (unsafe-set-sleep-in-thread! sleep-until-event write-fd)
    (start-pump!)))
