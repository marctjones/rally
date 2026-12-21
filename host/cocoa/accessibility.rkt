#lang racket/base
;; VoiceOver for a Rally window (layer 3, macOS only): the platform half of accessibility-bridge.rkt.
;; The driver's session pushes tree updates (changed nodes, removed ids, the focus) after each frame;
;; this keeps the latest node per id and one NSAccessibilityElement proxy per id, stable for the
;; node's life, which macOS's accessibility clients pull from: the window's view answers
;; accessibilityChildren, accessibilityFocusedUIElement and accessibilityHitTest: from here, and
;; each proxy answers its role, label, value, frame, parent, children, states and press. Changes
;; are announced with NSAccessibilityPostNotification (focus, value, layout), and what a live node now
;; says with an announcement VoiceOver speaks. An action a client asks
;; for is handed to on-action, which queues it for the driver, which runs it as input would.
;;
;; AccessKit (design §9: the optional rally-accessibility package, one adapter per OS) would sit at
;; the same seam: its macOS adapter is driven by the same three view methods and the same updates.
;; This bridge is plain AppKit, so the spike needs no binary package.
;;
;;   (make-ax-bridge view on-action) -> bridge   on-action: (id action arg -> any), atomic mode
;;   (ax-update! b update)   an accessibility-update from the session    (ax-detach! b)
;;   (ax-children b) (ax-focused b) (ax-hit b screen-point)   for the view's methods (atomic mode)
;;   (ax-node b id) (ax-proxy b id) (ax-root-id b) (ax-focus-id b)   for tests
;;   (ax-role-of role) -> the AX role string for a Rally role
(require ffi/unsafe "ffi.rkt" "../../geom.rkt" "../../accessibility.rkt" "../../accessibility-bridge.rkt")
(provide make-ax-bridge ax-update! ax-detach! ax-children ax-focused ax-hit ax-node ax-proxy ax-root-id ax-focus-id
         ax-role-of ax-press!)

(import-class NSAccessibilityElement NSMutableArray NSArray NSNumber NSMutableDictionary)

(define-appkit NSAccessibilityPostNotification (_fun _id _id -> _void))
(define-appkit NSAccessibilityFocusedUIElementChangedNotification _id)
(define-appkit NSAccessibilityValueChangedNotification _id)
(define-appkit NSAccessibilityLayoutChangedNotification _id)
(define-appkit NSAccessibilityTitleChangedNotification _id)
(define-appkit NSAccessibilityPostNotificationWithUserInfo (_fun _id _id _id -> _void))
(define-appkit NSAccessibilityAnnouncementRequestedNotification _id)
(define-appkit NSAccessibilityAnnouncementKey _id)
(define-appkit NSAccessibilityPriorityKey _id)
(define NSAccessibilityPriorityMedium 50)
(define NSAccessibilityPriorityHigh 90)

;; Speaks text: 'polite waits for what is being said, 'assertive interrupts it.
(define (announce! view live text)
  (define info (tell (tell NSMutableDictionary alloc) init))
  (tellv info setObject: #:type _NSString text forKey: NSAccessibilityAnnouncementKey)
  (tellv info setObject: (tell NSNumber numberWithInteger: #:type _NSInteger
                               (if (eq? live 'assertive) NSAccessibilityPriorityHigh NSAccessibilityPriorityMedium))
         forKey: NSAccessibilityPriorityKey)
  (NSAccessibilityPostNotificationWithUserInfo (or (tell view window) view)
                                               NSAccessibilityAnnouncementRequestedNotification info)
  (tellv info release))

;; ---- roles ------------------------------------------------------------------------------------------

(define roles
  (hasheq 'button "AXButton" 'checkbox "AXCheckBox" 'radio-button "AXRadioButton" 'combo-box "AXPopUpButton"
          'text-input "AXTextField" 'label "AXStaticText" 'image "AXImage" 'list "AXList" 'list-box "AXList"
          'list-item "AXRow" 'row "AXRow" 'menu "AXMenu" 'menu-item "AXMenuItem" 'menu-bar "AXMenuBar"
          'menu-item-checkbox "AXMenuItem" 'tab-list "AXTabGroup"
          'tab "AXRadioButton" 'tree "AXOutline" 'tree-item "AXRow" 'scroll-area "AXScrollArea"
          'splitter "AXSplitter" 'toolbar "AXToolbar" 'tooltip "AXHelpTag" 'slider "AXSlider"
          'grid "AXTable" 'cell "AXCell" 'column-header "AXCell" 'row-header "AXCell"))
(define (ax-role-of role) (hash-ref roles role "AXGroup"))

;; ---- the bridge -----------------------------------------------------------------------------------

;; nodes: id -> accessibility-node (children as ids); parents: id -> parent id; proxies: id -> proxy
(struct bridge (view on-action nodes parents proxies [root-id #:mutable] [focus-id #:mutable]))

(define (make-ax-bridge view on-action)
  (bridge view on-action (make-hasheqv) (make-hasheqv) (make-hasheqv) #f #f))

(define (ax-update! b u) (apply-update! b u))

(define (ax-detach! b)
  (for ([p (in-hash-values (bridge-proxies b))]) (set-ivar! p bridge #f) (release p))
  (hash-clear! (bridge-proxies b)))

(define (ax-node b id) (hash-ref (bridge-nodes b) id #f))
(define (ax-root-id b) (bridge-root-id b))
(define (ax-focus-id b) (bridge-focus-id b))

;; An update from the session (UI thread): nodes first, then the notifications, which may call back.
(define (apply-update! b u)
  (define nodes (bridge-nodes b))
  (define old-values
    (for/list ([n (in-list (accessibility-update-nodes u))])
      (define o (hash-ref nodes (accessibility-node-id n) #f))
      (and o (cons (accessibility-node-id n)
                   (not (and (equal? (accessibility-node-value o) (accessibility-node-value n))
                             (equal? (accessibility-node-states o) (accessibility-node-states n))))))))
  (define structure? (or (pair? (accessibility-update-removed u))
                         (for/or ([n (in-list (accessibility-update-nodes u))])
                           (define o (hash-ref nodes (accessibility-node-id n) #f))
                           (not (and o (equal? (accessibility-node-children o) (accessibility-node-children n))
                                     (equal? (accessibility-node-bounds o) (accessibility-node-bounds n)))))))
  (for ([n (in-list (accessibility-update-nodes u))])
    (hash-set! nodes (accessibility-node-id n) n)
    (for ([k (in-list (accessibility-node-children n))]) (hash-set! (bridge-parents b) k (accessibility-node-id n))))
  (for ([id (in-list (accessibility-update-removed u))])
    (hash-remove! nodes id)
    (hash-remove! (bridge-parents b) id)
    (define p (hash-ref (bridge-proxies b) id #f))
    (when p (set-ivar! p bridge #f) (hash-remove! (bridge-proxies b) id) (release p)))
  (set-bridge-root-id! b (accessibility-update-root u))
  (define focus-changed? (not (equal? (accessibility-update-focus u) (bridge-focus-id b))))
  (set-bridge-focus-id! b (accessibility-update-focus u))
  (with-autorelease
    (for ([c (in-list old-values)] #:when (and c (cdr c)))
      (NSAccessibilityPostNotification (ax-proxy b (car c)) NSAccessibilityValueChangedNotification))
    (when structure? (NSAccessibilityPostNotification (bridge-view b) NSAccessibilityLayoutChangedNotification))
    (when (and focus-changed? (bridge-focus-id b) (ax-node b (bridge-focus-id b)))
      (NSAccessibilityPostNotification (ax-proxy b (bridge-focus-id b)) NSAccessibilityFocusedUIElementChangedNotification))
    (for ([a (in-list (accessibility-update-announcements u))]) (announce! (bridge-view b) (car a) (cdr a)))))

;; The proxy for a node id, made the first time it is asked for.
(define (ax-proxy b id)
  (or (hash-ref (bridge-proxies b) id #f)
      (let ([p (tell (tell RallyAXElement alloc) init)])
        (set-ivar! p bridge b)
        (set-ivar! p node-id id)
        (hash-set! (bridge-proxies b) id p)
        p)))

(define (proxies b ids)
  (define arr (tell NSMutableArray array))
  (for ([id (in-list ids)] #:when (ax-node b id)) (tellv arr addObject: (ax-proxy b id)))
  arr)

(define (ax-children b)
  (define top (and (bridge-root-id b) (ax-node b (bridge-root-id b))))
  ;; the window node stands for the view itself: its children are the view's
  (if top (proxies b (accessibility-node-children top)) (tell NSArray array)))

(define (ax-focused b)
  (define f (bridge-focus-id b))
  (and f (ax-node b f) (ax-proxy b f)))

;; surface rect (view points, y down) -> screen rect (y up)
(define (screen-rect b r)
  (define view (bridge-view b))
  (define in-win (tell #:type _NSRect view convertRect: #:type _NSRect
                       (make-NSRect (make-NSPoint (exact->inexact (rect-x r)) (exact->inexact (rect-y r)))
                                    (make-NSSize (exact->inexact (rect-w r)) (exact->inexact (rect-h r))))
                       toView: #f))
  (define win (tell view window))
  (if win (tell #:type _NSRect win convertRectToScreen: #:type _NSRect in-win) in-win))

;; The deepest node whose frame holds the screen point p.
(define (ax-hit b p)
  (define (inside? id)
    (define r (screen-rect b (accessibility-node-bounds (ax-node b id))))
    (define o (NSRect-origin r)) (define s (NSRect-size r))
    (and (<= (NSPoint-x o) (NSPoint-x p) (+ (NSPoint-x o) (NSSize-width s)))
         (<= (NSPoint-y o) (NSPoint-y p) (+ (NSPoint-y o) (NSSize-height s)))))
  (define found
    (let loop ([ids (let ([t (and (bridge-root-id b) (ax-node b (bridge-root-id b)))]) (if t (accessibility-node-children t) '()))])
      (for/or ([id (in-list (reverse ids))] #:when (and (ax-node b id) (inside? id)))
        (or (loop (accessibility-node-children (ax-node b id))) id))))
  (and found (ax-proxy b found)))

;; An action a client asks for, handed to the driver.
(define (ax-press! b id action) (when b ((bridge-on-action b) id action #f)))

;; ---- the proxy ------------------------------------------------------------------------------------

(define (node-of self) (let ([b (get-ivar self bridge)]) (and b (ax-node b (get-ivar self node-id)))))
(define (has? n s) (and n (memq s (accessibility-node-states n)) #t))
(define-callback-class RallyAXElement NSAccessibilityElement
  [bridge node-id]
  [-a _NSString (accessibilityRole)
      (guarded "AXGroup" (let ([n (node-of self)]) (if n (ax-role-of (accessibility-node-role n)) "AXGroup")))]
  [-a _NSString (accessibilityLabel)
      (guarded "" (let ([n (node-of self)]) (or (and n (accessibility-node-name n)) "")))]
  [-a _id (accessibilityValue)
      (guarded #f
        (define n (node-of self))
        (define v (and n (accessibility-node-value n)))
        (cond
          [(and n (memq (accessibility-node-role n) '(checkbox radio-button tab)))
           (tell NSNumber numberWithInt: #:type _int (if (or (has? n 'checked) (has? n 'selected)) 1 0))]
          [(string? v) (let ([s (tell (tell (objc_lookUpClass "NSString") alloc) initWithUTF8String: #:type _string/utf-8 v)])
                         (tellv s autorelease) s)]
          [(real? v) (tell NSNumber numberWithDouble: #:type _double (exact->inexact v))]
          [else #f]))]
  [-a _BOOL (isAccessibilityElement) #t]
  [-a _BOOL (isAccessibilityEnabled) (guarded #t (not (has? (node-of self) 'disabled)))]
  [-a _BOOL (isAccessibilityFocused)
      (guarded #f (let ([b (get-ivar self bridge)]) (and b (equal? (bridge-focus-id b) (get-ivar self node-id)))))]
  [-a _BOOL (isAccessibilitySelected) (guarded #f (has? (node-of self) 'selected))]
  [-a _NSRect (accessibilityFrame)
      (guarded (make-NSRect (make-NSPoint 0.0 0.0) (make-NSSize 0.0 0.0))
        (define n (node-of self))
        (if n (screen-rect (get-ivar self bridge) (accessibility-node-bounds n))
            (make-NSRect (make-NSPoint 0.0 0.0) (make-NSSize 0.0 0.0))))]
  [-a _id (accessibilityParent)
      (guarded #f
        (define b (get-ivar self bridge))
        (define p (and b (hash-ref (bridge-parents b) (get-ivar self node-id) #f)))
        (cond [(not b) #f]
              [(or (not p) (equal? p (bridge-root-id b))) (bridge-view b)]
              [else (ax-proxy b p)]))]
  [-a _id (accessibilityChildren)
      (guarded #f
        (define n (node-of self))
        (if n (proxies (get-ivar self bridge) (accessibility-node-children n)) (tell NSArray array)))]
  [-a _id (accessibilityWindow) (guarded #f (let ([b (get-ivar self bridge)]) (and b (tell (bridge-view b) window))))]
  [-a _id (accessibilityTopLevelUIElement) (guarded #f (let ([b (get-ivar self bridge)]) (and b (tell (bridge-view b) window))))]
  [-a _BOOL (accessibilityPerformPress)
      (guarded #f
        (define n (node-of self))
        (define acts (if n (accessibility-node-actions n) '()))
        (define a (cond [(memq 'press acts) 'press] [(memq 'toggle acts) 'toggle] [else #f]))
        (and a (begin (ax-press! (get-ivar self bridge) (get-ivar self node-id) a) #t)))]
  [-a _void (setAccessibilityFocused: [_BOOL on?])
      (guarded (void) (when on? (ax-press! (get-ivar self bridge) (get-ivar self node-id) 'focus)))])
