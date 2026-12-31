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
;; A node with text a person can move through (text-runs) is a proxy of a class of its own, which also answers for its
;; characters, lines, caret, selection and where a range is on the screen (rally #180). Its whole text is read from the
;; session when a client asks, never for a frame, and kept until the next update. Clients count UTF-16 units: ax-text.rkt.
;;
;; AccessKit (design §9: the optional rally-accessibility package, one adapter per OS) would sit at
;; the same seam: its macOS adapter is driven by the same three view methods and the same updates.
;; This bridge is plain AppKit, so the spike needs no binary package.
;;
;;   (make-ax-bridge view on-action start!) -> bridge   on-action: (id action arg -> any), atomic mode
;;       start!: called once, in atomic mode, when a client first asks the view: the updates begin before it returns, with the
;;       whole tree. A window that nobody asks makes no tree (#399)
;;   (ax-update! b update)   an accessibility-update from the session    (ax-detach! b)
;;   (ax-children b) (ax-focused b) (ax-hit b screen-point)   for the view's methods (atomic mode)
;;   (ax-node b id) (ax-proxy b id) (ax-root-id b) (ax-focus-id b)   for tests
;;   (ax-role-of role) -> the AX role string for a Rally role
;;   (text-changed? old new)   whether two text-contents are of different texts, for tests
(require ffi/unsafe racket/list (only-in racket/string string-join) "ffi.rkt" "ax-text.rkt" "ax-words.rkt" "../../base/geom.rkt" (only-in "../../base/words.rkt" word) "../../tree/semantics.rkt" "../../mechanisms/accessibility.rkt" "../../runtime/accessibility-bridge.rkt")
(provide make-ax-bridge ax-update! ax-detach! ax-children ax-focused ax-hit ax-node ax-proxy ax-root-id ax-focus-id
         ax-role-of text-changed?)

(import-class NSObject NSAccessibilityElement NSMutableArray NSArray NSNumber NSMutableDictionary NSAttributedString NSValue)

(define-appkit NSAccessibilityPostNotification (_fun _id _id -> _void))
(define-appkit NSAccessibilityFocusedUIElementChangedNotification _id)
(define-appkit NSAccessibilityValueChangedNotification _id)
(define-appkit NSAccessibilitySelectedTextChangedNotification _id)
(define-appkit NSAccessibilityLayoutChangedNotification _id)
(define-appkit NSAccessibilityTitleChangedNotification _id)
(define-appkit NSAccessibilityRowExpandedNotification _id)
(define-appkit NSAccessibilitySelectedRowsChangedNotification _id)
(define-appkit NSAccessibilityRowCollapsedNotification _id)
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

;; What a role alone does not say: a switch is a kind of check box, a password's field a kind of text field.
(define (subrole-of n)
  (case (accessibility-node-role n)
    [(text-input) (and (memq 'protected (accessibility-node-states n)) "AXSecureTextField")]
    [else (ax-subrole-of (accessibility-node-role n))]))
(define (role-of n)
  (define states (accessibility-node-states n))
  (cond [(and (eq? (accessibility-node-role n) 'text-input) (memq 'multiline states)) "AXTextArea"]
        [(and (eq? (accessibility-node-role n) 'log) (accessibility-node-content n)) "AXTextArea"]      ; its subrole says that it is a log
        ;; a button that opens a menu
        [(and (eq? (accessibility-node-role n) 'button) (memq 'has-popup states)) "AXMenuButton"]
        [else (ax-role-of (accessibility-node-role n))]))

;; ---- the bridge -----------------------------------------------------------------------------------

;; nodes: id -> accessibility-node (children as ids); parents: id -> parent id; proxies: id -> proxy; live: the last
;; update's; texts: id -> (cons live-node ax-text), what clients asked about
(struct bridge (view on-action nodes parents proxies [root-id #:mutable] [focus-id #:mutable] [live #:mutable] texts progress [start! #:mutable]
                [waiting #:mutable] [moved-at #:mutable]))   ; what is to be said once VoiceOver has read the caret's line or the new focus, and when either moved

(define (make-ax-bridge view on-action start!)
  (bridge view on-action (make-hasheqv) (make-hasheqv) (make-hasheqv) #f #f (lambda (id) #f) (make-hasheqv) (make-hasheqv) start! '() -inf.0))
(define (asked! b)
  (define start! (bridge-start! b))
  (when start!
    (set-bridge-start!! b #f)
    (start!)))

(define (ax-update! b u) (apply-update! b u))

(define (ax-detach! b)
  (set-bridge-start!! b #f)
  (for ([p (in-hash-values (bridge-proxies b))]) (set-ivar! p bridge #f) (release p))
  (hash-clear! (bridge-proxies b)))

(define (ax-node b id) (hash-ref (bridge-nodes b) id #f))
(define (ax-root-id b) (bridge-root-id b))
(define (ax-focus-id b) (bridge-focus-id b))

;; An update from the session (UI thread): nodes first, then the notifications, which may call back.
(define (apply-update! b u)
  (define first? (not (bridge-root-id b)))   ; it answers a client that is asking: there is nothing to notify of
  (define nodes (bridge-nodes b))
  (define old-values
    (for/list ([n (in-list (accessibility-update-nodes u))])
      (define o (hash-ref nodes (accessibility-node-id n) #f))
      (and o (cons (accessibility-node-id n)
                   (not (and (equal? (accessibility-node-value o) (accessibility-node-value n))
                             (equal? (accessibility-node-states o) (accessibility-node-states n))))))))
  ;; the branches that opened or closed: (cons id open?)
  (define turned
    (for*/list ([n (in-list (accessibility-update-nodes u))] #:when (eq? (accessibility-node-role n) 'tree-item)
                [o (in-value (hash-ref nodes (accessibility-node-id n) #f))]
                [open? (in-value (has? n 'expanded))] #:when (and o (if open? (has? o 'collapsed) (and (has? n 'collapsed) (has? o 'expanded)))))
      (cons (accessibility-node-id n) open?)))
  ;; the rows that were chosen or are no more, and the ones that came into view so
  (define rechosen
    (for*/list ([n (in-list (accessibility-update-nodes u))] #:when (memq (accessibility-node-role n) '(list-item tree-item list-box-option))
                [o (in-value (hash-ref nodes (accessibility-node-id n) #f))] #:unless (eq? (has? o 'selected) (has? n 'selected)))
      (accessibility-node-id n)))
  ;; what happened to the texts: (list id changed? moved?)
  (define texts
    (for*/list ([n (in-list (accessibility-update-nodes u))]
                [new (in-value (accessibility-node-content n))] #:when new
                [o (in-value (hash-ref nodes (accessibility-node-id n) #f))]
                [old (in-value (and o (accessibility-node-content o)))] #:when old)
      (list (accessibility-node-id n) (text-changed? old new)
            (not (and (= (text-content-anchor old) (text-content-anchor new)) (= (text-content-caret old) (text-content-caret new))
                      (equal? (text-content-ranges old) (text-content-ranges new)))))))
  (define renamed    ; the focus's own id, when what has it stays and has another name
    (for*/first ([n (in-list (accessibility-update-nodes u))] #:when (and (eqv? (accessibility-node-id n) (bridge-focus-id b)) (eqv? (accessibility-node-id n) (accessibility-update-focus u)))
                 [o (in-value (hash-ref nodes (accessibility-node-id n) #f))] #:unless (or (not o) (equal? (accessibility-node-name o) (accessibility-node-name n))))
      (accessibility-node-id n)))
  (set-bridge-live! b (accessibility-update-live u))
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
    (hash-remove! (bridge-texts b) id)
    (hash-remove! (bridge-progress b) id)
    (define p (hash-ref (bridge-proxies b) id #f))
    (when p (set-ivar! p bridge #f) (hash-remove! (bridge-proxies b) id) (release p)))
  (set-bridge-root-id! b (accessibility-update-root u))
  (define focus-changed? (not (equal? (accessibility-update-focus u) (bridge-focus-id b))))
  (define entered (and focus-changed? (dialog-entered nodes (bridge-parents b) (bridge-focus-id b) (accessibility-update-focus u))))
  (set-bridge-focus-id! b (accessibility-update-focus u))
  (unless first?
    (with-autorelease
      (for ([c (in-list old-values)] #:when (and c (cdr c)))
        (NSAccessibilityPostNotification (ax-proxy b (car c)) NSAccessibilityValueChangedNotification))
      (for ([t (in-list turned)])
        (NSAccessibilityPostNotification (ax-proxy b (car t)) (if (cdr t) NSAccessibilityRowExpandedNotification NSAccessibilityRowCollapsedNotification)))
      (for ([t (in-list texts)])
        (define p (ax-proxy b (first t)))
        (when (and (second t) (not (assv (first t) (filter (lambda (c) (and c (cdr c))) old-values))))
          (NSAccessibilityPostNotification p NSAccessibilityValueChangedNotification))
        (when (or (second t) (third t)) (NSAccessibilityPostNotification p NSAccessibilitySelectedTextChangedNotification)))
      ;; without it VoiceOver takes the choice in a table back to the row that it last knew of (#13)
      (for ([id (in-list (remove-duplicates (filter values (map (lambda (id) (hash-ref (bridge-parents b) id #f)) rechosen))))])
        (NSAccessibilityPostNotification (ax-proxy b id) NSAccessibilitySelectedRowsChangedNotification))
      (when structure? (NSAccessibilityPostNotification (bridge-view b) NSAccessibilityLayoutChangedNotification))
      (when (and focus-changed? (bridge-focus-id b) (ax-node b (bridge-focus-id b)))
        (NSAccessibilityPostNotification (ax-proxy b (bridge-focus-id b)) NSAccessibilityFocusedUIElementChangedNotification))
      (when entered   ; VoiceOver drops what is announced while it goes to the new focus
        (tellv (ax-proxy b entered) performSelector: #:type _SEL (selector sayTitle:) withObject: #f afterDelay: #:type _double 0.6))
      (when renamed (NSAccessibilityPostNotification (ax-proxy b renamed) NSAccessibilityTitleChangedNotification))
      (say! b u (or focus-changed? renamed (ormap third texts)) renamed)))
  (say-progress! b u))
;; Says what is announced. VoiceOver leaves out what it was to read, the line that the caret came to or the new focus, when something is announced
;; as either moves, and may leave out what is announced. So then it waits until the reading has begun, and what is no longer so by then is not said:
;; a table's cell that the caret has left. moved?: whether the caret or the focus did, or the focus's name changed. renamed: the focus's id, when its
;; name did, or #f: VoiceOver is told so by a notification too, and says nothing of it (rally #716).
(define say-after 0.6)     ; seconds
(define (say! b u moved? renamed)
  (define now (current-inexact-milliseconds))
  (when moved? (set-bridge-moved-at! b now))
  (define changed (accessibility-update-nodes u)) (define removed (accessibility-update-removed u))
  (define (still-so? w) (not (and (car w) (or (memv (car w) removed) (for/or ([n (in-list changed)]) (eqv? (accessibility-node-id n) (car w)))))))
  (define (id-of text) (for/first ([n (in-list changed)] #:when (and (accessibility-node-live n) (equal? (accessibility-node-says n) text))) (accessibility-node-id n)))
  (define waits? (< (- now (bridge-moved-at b)) (* 1000 say-after)))
  (define-values (later at-once) (partition (lambda (a) (and waits? (not (eq? (car a) 'assertive)))) (accessibility-update-announcements u)))
  (define name (and renamed (for/first ([n (in-list changed)] #:when (eqv? (accessibility-node-id n) renamed)) (accessibility-node-name n))))
  (define new-name (if (and name (not (string=? name ""))) (list (cons renamed name)) '()))
  (set-bridge-waiting! b (append (filter still-so? (bridge-waiting b)) new-name (for/list ([a (in-list later)]) (cons (and (not (eq? (car a) 'left)) (id-of (cdr a))) (cdr a)))))
  (for ([a (in-list at-once)]) (announce! (bridge-view b) (if (eq? (car a) 'left) 'polite (car a)) (cdr a)))
  (when (or (pair? later) (pair? new-name))
    (define root (ax-proxy b (bridge-root-id b)))
    (tellv NSObject cancelPreviousPerformRequestsWithTarget: root selector: #:type _SEL (selector sayWaiting:) object: #f)
    (tellv root performSelector: #:type _SEL (selector sayWaiting:) withObject: #f afterDelay: #:type _double say-after)))

;; VoiceOver says a progress bar's value only while it is on the bar. The first update, too, comes here: it has where each bar starts.
(define (say-progress! b u)
  (define now (current-inexact-milliseconds))
  (for ([n (in-list (accessibility-update-nodes u))] #:when (eq? (accessibility-node-role n) 'progress))
    (define id (accessibility-node-id n)) (define percent (accessibility-node-value n))
    (define before (hash-ref (bridge-progress b) id #f))
    (cond
      [(not (real? percent)) (hash-remove! (bridge-progress b) id)]
      [(or (not before) (< percent (car before))) (hash-set! (bridge-progress b) id (cons percent -inf.0))]
      [(progress-said? before percent now)
       (hash-set! (bridge-progress b) id (cons percent now))
       (when (tell #:type _BOOL (tell (bridge-view b) window) isKeyWindow)
         (define words (cond [(assq 'value-text (accessibility-node-extras n)) => cdr] [else (format "~a" percent)]))
         (announce! (bridge-view b) 'polite (if (accessibility-node-name n) (string-append (accessibility-node-name n) ", " words) words)))])))

;; The proxy for a node id, made the first time it is asked for.
(define (ax-proxy b id)
  (or (hash-ref (bridge-proxies b) id #f)
      (let ([p (tell (tell (if (text-node? (ax-node b id)) RallyAXText RallyAXElement) alloc) init)])
        (set-ivar! p bridge b)
        (set-ivar! p node-id id)
        (hash-set! (bridge-proxies b) id p)
        p)))

(define (proxies b ids)
  (define arr (tell NSMutableArray array))
  (for ([id (in-list ids)] #:when (read? (ax-node b id))) (tellv arr addObject: (ax-proxy b id)))
  arr)

;; One that is hidden is only there to name or describe another
(define (read? n) (and n (not (has? n 'hidden))))

(define (ax-children b)
  (asked! b)
  (define top (and (bridge-root-id b) (ax-node b (bridge-root-id b))))
  ;; the window node stands for the view itself: its children are the view's
  (if top (proxies b (accessibility-node-children top)) (tell NSArray array)))

(define (ax-focused b)
  (asked! b)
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
  (asked! b)
  (define (inside? id)
    (define r (screen-rect b (accessibility-node-bounds (ax-node b id))))
    (define o (NSRect-origin r)) (define s (NSRect-size r))
    (and (<= (NSPoint-x o) (NSPoint-x p) (+ (NSPoint-x o) (NSSize-width s)))
         (<= (NSPoint-y o) (NSPoint-y p) (+ (NSPoint-y o) (NSSize-height s)))))
  (define found
    (let loop ([ids (let ([t (and (bridge-root-id b) (ax-node b (bridge-root-id b)))]) (if t (accessibility-node-children t) '()))])
      (for/or ([id (in-list (reverse ids))] #:when (and (read? (ax-node b id)) (inside? id)))
        (or (loop (accessibility-node-children (ax-node b id))) id))))
  (and found (ax-proxy b found)))

(define (ax-ask! b id action [arg #f]) (when b ((bridge-on-action b) id action arg)))

;; ---- text -----------------------------------------------------------------------------------------

(define (text-node? n) (and n (accessibility-node-content n) #t))

;; Whether the text itself changed, not only which part of it is in view: its length, or a character that both show.
(define (text-changed? old new)
  (define (runs c) (sort (text-content-runs c) < #:key text-run-start))
  (or (not (= (text-content-length old) (text-content-length new)))
      (for*/or ([a (in-list (runs old))] [b (in-list (runs new))])
        (define a0 (text-run-start a)) (define b0 (text-run-start b))
        (define from (max a0 b0))
        (define to (min (+ a0 (string-length (text-run-text a))) (+ b0 (string-length (text-run-text b)))))
        (and (< from to)
             (not (string=? (substring (text-run-text a) (- from a0) (- to a0)) (substring (text-run-text b) (- from b0) (- to b0))))))))

;; What a proxy's node says of its text now: an ax-text, its content and its live node, or #f #f #f.
(define (text-of self)
  (define b (get-ivar self bridge)) (define id (get-ivar self node-id))
  (define n (and b ((bridge-live b) id)))
  (define c (and n (accessibility-node-read-content n)))
  (define kept (and c (hash-ref (bridge-texts b) id #f)))
  (cond [(not c) (values #f #f #f)]
        [(and kept (eq? (car kept) n)) (values (cdr kept) c n)]
        [else (define t (make-ax-text (accessibility-node-read-text n) (text-content-runs c)))
              (hash-set! (bridge-texts b) id (cons n t))
              (values t c n)]))

(define no-range (make-NSRange NSNotFound 0))
(define (range t from to) (let ([a (char->unit t from)]) (make-NSRange a (- (char->unit t to) a))))
;; -> a range's ends as characters
(define (range-ends t r)
  (define at (NSRange-location r))
  (define a (unit->char t at))
  (values a (max a (unit->char t (+ at (NSRange-length r))))))
(define (selected c) (values (min (text-content-anchor c) (text-content-caret c)) (max (text-content-anchor c) (text-content-caret c))))
(define (string-in t from to) (substring (ax-text-string t) from to))
(define (visible c)
  (define rs (text-content-runs c))
  (if (null? rs) (values 0 0)
      (values (apply min (map text-run-start rs)) (apply max (map (lambda (r) (+ (text-run-start r) (string-length (text-run-text r)))) rs)))))

;; The rectangle on the screen that holds [from, to) of n's text, or #f when none of it is in view.
(define (range-frame b n from to)
  (define f (accessibility-node-text-bounds n))
  (define rs (if f (f from to) '()))
  (and (pair? rs)
       (let* ([x (apply min (map rect-x rs))] [y (apply min (map rect-y rs))]
              [right (apply max (map (lambda (r) (+ (rect-x r) (rect-w r))) rs))]
              [bottom (apply max (map (lambda (r) (+ (rect-y r) (rect-h r))) rs))])
         (screen-rect b (rect x y (max 1 (- right x)) (- bottom y))))))

;; The character drawn at a point on the screen: in the row at its height, the one whose place holds it, else the
;; row's last.
(define (char-at b n c p)
  (define view (bridge-view b))
  (define win (tell view window))
  (define q (tell #:type _NSPoint view convertPoint: #:type _NSPoint
                  (if win (tell #:type _NSPoint win convertPointFromScreen: #:type _NSPoint p) p) fromView: #f))
  (define-values (x y) (values (NSPoint-x q) (NSPoint-y q)))
  (define f (accessibility-node-text-bounds n))
  (define top (rect-y (accessibility-node-bounds n)))
  (define row (for/first ([r (in-list (text-content-runs c))]
                          #:when (let ([b (text-run-bounds r)]) (and b (<= (+ top (rect-y b)) y) (< y (+ top (rect-y b) (rect-h b))))))
                r))
  (and row f
       (let* ([from (text-run-start row)] [to (+ from (string-length (text-run-text row)))])
         (or (for/first ([i (in-range from to)]
                         #:when (for/or ([r (in-list (f i (add1 i)))])
                                  (and (<= (rect-y r) y) (< y (+ (rect-y r) (rect-h r)))
                                       (<= (rect-x r) x) (< x (+ (rect-x r) (rect-w r))))))
               i)
             (max from (sub1 to))))))

;; ---- the proxy ------------------------------------------------------------------------------------

(define (node-of self) (let ([b (get-ivar self bridge)]) (and b (ax-node b (get-ivar self node-id)))))
(define (has? n s) (and n (memq s (accessibility-node-states n)) #t))
(define (ns-string s)
  (define a (tell (tell (objc_lookUpClass "NSString") alloc) initWithUTF8String: #:type _string/utf-8 s))
  (tellv a autorelease)
  a)
(define (extra-of n k) (let ([x (and n (assq k (accessibility-node-extras n)))]) (and x (cdr x))))
(define (number-extra n k) (let ([v (extra-of n k)]) (and v (tell NSNumber numberWithDouble: #:type _double (exact->inexact v)))))
(define (ask-if-offered! self action)
  (define n (node-of self))
  (and n (memq action (accessibility-node-actions n))
       (begin (ax-ask! (get-ivar self bridge) (get-ivar self node-id) action) #t)))
(define row-roles '(list-item tree-item row list-box-option))
;; What a list's row shows in its further columns. VoiceOver says a help text late or never, so it is a part of the row's label.
(define (row-description n) (and n (memq (accessibility-node-role n) '(list-item tree-item)) (extra-of n 'description)))
(define column-roles '(column-header))
(define cell-roles '(cell column-header row-header))
(define (child-nodes b n)
  (filter values (map (lambda (id) (ax-node b id)) (accessibility-node-children n))))
(define (nodes-under b n)
  (append-map (lambda (c) (cons c (nodes-under b c))) (child-nodes b n)))
;; What a table or a list has as its rows: a grid's row of headings is none.
(define (rows-under b n)
  (filter (lambda (r) (or (not (eq? (accessibility-node-role r) 'row)) (extra-of r 'row-index))) (of-roles (child-nodes b n) row-roles)))
(define (in-view ns) (filter-not accessibility-node-out-of-view? ns))
(define (bar-of self way)
  (define b (get-ivar self bridge)) (define n (node-of self))
  (define bar (and b n (findf (lambda (c) (has? c way)) (of-roles (child-nodes b n) '(scroll-bar)))))
  (and bar (ax-proxy b (accessibility-node-id bar))))
(define (of-roles ns roles) (filter (lambda (c) (memq (accessibility-node-role c) roles)) ns))
(define (selected-of ns) (filter (lambda (c) (has? c 'selected)) ns))
(define (proxies-of b ns) (proxies b (map accessibility-node-id ns)))
(define (ns-items a)
  (if a (for/list ([i (in-range (tell #:type _NSUInteger a count))]) (tell a objectAtIndex: #:type _NSUInteger i)) '()))
;; Of a table, the rows or the columns in view; of a cell or a row, those it covers.
(define (index-range n start-key count-key own-key span-key fallback)
  (define start (extra-of n start-key))
  (define count (extra-of n count-key))
  (define own (extra-of n own-key))
  (cond [(and start count) (make-NSRange start count)]
        [own (make-NSRange own (or (extra-of n span-key) 1))]
        [else fallback]))
(define (choose-id! b id on?)
  (define n (and b (ax-node b id)))
  (when (and n (memq 'select (accessibility-node-actions n)) (not (eq? (has? n 'selected) (and on? #t))))
    (ax-ask! b id 'select)))
(define (set-chosen! self wanted)
  (define b (get-ivar self bridge))
  (define n (node-of self))
  (when (and b n)
    (define rows (rows-under b n))
    (define want (for/list ([p (in-list wanted)]) (get-ivar p node-id)))
    ;; 'select chooses a row alone where only one can be chosen, so there nothing is to be taken back
    (define back? (has? n 'multiselectable))
    (for ([r (in-list rows)])
      (define on? (and (member (accessibility-node-id r) want) #t))
      (when (or on? back?) (choose-id! b (accessibility-node-id r) on?)))))
(define-callback-class RallyAXElement NSAccessibilityElement
  [bridge node-id]
  ;; of the window's node: what was announced while the caret or the focus moved, in one, as VoiceOver may drop all but the last of several
  [-a _void (sayWaiting: [_id nothing])
      (guarded (void)
        (define b (get-ivar self bridge))
        (when (and b (pair? (bridge-waiting b)))
          (define words (string-join (map cdr (bridge-waiting b)) ". "))
          (set-bridge-waiting! b '())
          (announce! (bridge-view b) 'polite words)))]
  ;; of a dialog, a moment after the focus came into it: its title, when the focus is still there
  [-a _void (sayTitle: [_id nothing])
      (guarded (void)
        (define b (get-ivar self bridge)) (define n (node-of self))
        (when (and n (eqv? (accessibility-node-id n) (dialog-entered (bridge-nodes b) (bridge-parents b) #f (bridge-focus-id b))))
          (announce! (bridge-view b) 'polite (accessibility-node-name n))))]
  [-a _NSString (accessibilityRole)
      ;; a list with headings over its columns is a table: in a list VoiceOver counts the headings as rows
      (guarded "AXGroup" (let ([n (node-of self)] [b (get-ivar self bridge)])
                           (cond [(not n) "AXGroup"]
                                 [(and (eq? (accessibility-node-role n) 'list) (pair? (of-roles (child-nodes b n) column-roles))) "AXTable"]
                                 [else (role-of n)])))]
  [-a _NSString (accessibilityLabel)
      (guarded "" (let* ([n (node-of self)] [name (or (and n (accessibility-node-name n)) "")])
                    (define more (row-description n))
                    (define all (if more (string-append name ", " more) name))
                    (if (has? n 'current) (word 'current all) all)))]
  [-a _NSString (accessibilityHelp)   ; what is wrong with a field
      (guarded "" (let ([n (node-of self)]) (or (and (not (row-description n)) (extra-of n 'description)) "")))]
  [-a _id (accessibilityValue)
      (guarded #f
        (define n (node-of self))
        (define v (and n (accessibility-node-value n)))
        (cond
          [(and n (memq (accessibility-node-role n) '(checkbox switch toggle-button radio-button tab)))
           (tell NSNumber numberWithInt: #:type _int (cond [(has? n 'mixed) 2] [(or (has? n 'checked) (has? n 'selected)) 1] [else 0]))]
          [(string? v) (ns-string v)]
          [(and n (eq? (accessibility-node-role n) 'heading)) (tell NSNumber numberWithInt: #:type _int (or (extra-of n 'level) 2))]
          ;; a scroller's goes from 0 to 1
          [(and n (eq? (accessibility-node-role n) 'scroll-bar) (real? v) (extra-of n 'max))
           (define-values (least most) (values (or (extra-of n 'min) 0) (extra-of n 'max)))
           (tell NSNumber numberWithDouble: #:type _double (exact->inexact (/ (- v least) (max 1 (- most least)))))]
          [(real? v) (tell NSNumber numberWithDouble: #:type _double (exact->inexact v))]
          [else #f]))]
  [-a _id (accessibilitySubrole)
      (guarded #f (let* ([n (node-of self)] [s (and n (subrole-of n))]) (and s (ns-string s))))]
  ;; AppKit has no attribute for a link that was followed: VoiceOver says what kind of thing it is, so that says it
  [-a _id (accessibilityRoleDescription)
      (guarded #f (if (has? (node-of self) 'visited) (ns-string (word 'visited-link)) (super-tell accessibilityRoleDescription)))]
  [-a _BOOL (isAccessibilityRequired) (guarded #f (has? (node-of self) 'required))]
  [-a _BOOL (isAccessibilityModal) (guarded #f (has? (node-of self) 'modal))]
  [-a _BOOL (isAccessibilityHidden) (guarded #f (has? (node-of self) 'hidden))]
  ;; a slider's or a progress bar's range, its value in words, and which way it lies
  [-a _id (accessibilityMinValue) (guarded #f (number-extra (node-of self) 'min))]
  [-a _id (accessibilityMaxValue) (guarded #f (number-extra (node-of self) 'max))]
  [-a _id (accessibilityValueDescription) (guarded #f (let ([s (extra-of (node-of self) 'value-text)]) (and s (ns-string s))))]
  [-a _NSInteger (accessibilitySortDirection)   ; NSAccessibilitySortDirection
      (guarded 0 (let ([n (node-of self)]) (cond [(has? n 'sorted-ascending) 1] [(has? n 'sorted-descending) 2] [else 0])))]
  [-a _NSInteger (accessibilityOrientation)
      (guarded 0 (let ([n (node-of self)]) (cond [(has? n 'vertical) 1] [(has? n 'horizontal) 2] [else 0])))]
  [-a _void (setAccessibilityValue: [_id v])
      (guarded (void)
        (define n (node-of self))
        (when (and v n (real? (accessibility-node-value n)) (memq 'set-value (accessibility-node-actions n)))
          (define to (tell #:type _double v doubleValue))
          (define most (and (eq? (accessibility-node-role n) 'scroll-bar) (extra-of n 'max)))      ; a scroller's goes from 0 to 1
          (ax-ask! (get-ivar self bridge) (get-ivar self node-id) 'set-value (if most (* most to) to))))]
  ;; AppKit has methods for some actions, and names for all of them: those of scrolling have names only, as WebKit answers them too
  [-a _id (accessibilityActionNames)
      (guarded (tell NSArray array)
        (define n (node-of self))
        (define all (tell NSMutableArray array))
        (define its (super-tell accessibilityActionNames))
        (when its (tellv all addObjectsFromArray: its))
        (for ([a (in-list (if n (accessibility-node-actions n) '()))])
          (define name (hash-ref ax-action-names a #f))
          (when name (tellv all addObject: (ns-string name))))
        all)]
  [-a _void (accessibilityPerformAction: [_id name])
      (guarded (void)
        (define asked (ns->string name))
        (define action (for/first ([(a its-name) (in-hash ax-action-names)] #:when (equal? its-name asked)) a))
        (if action (ask-if-offered! self action) (super-tell #:type _void accessibilityPerformAction: name))
        (void))]
  [-a _BOOL (accessibilityPerformIncrement) (guarded #f (ask-if-offered! self 'increment))]
  [-a _BOOL (accessibilityPerformDecrement) (guarded #f (ask-if-offered! self 'decrement))]
  [-a _BOOL (isAccessibilityElement) #t]
  [-a _BOOL (isAccessibilityEnabled) (guarded #t (not (has? (node-of self) 'disabled)))]
  [-a _BOOL (isAccessibilityFocused)
      (guarded #f (let ([b (get-ivar self bridge)]) (and b (equal? (bridge-focus-id b) (get-ivar self node-id)))))]
  [-a _BOOL (isAccessibilitySelected) (guarded #f (has? (node-of self) 'selected))]
  [-a _BOOL (isAccessibilityMultiSelectable) (guarded #f (has? (node-of self) 'multiselectable))]
  [-a _void (setAccessibilitySelected: [_BOOL on?])
      (guarded (void) (choose-id! (get-ivar self bridge) (get-ivar self node-id) on?))]
  [-a _id (accessibilitySelectedRows)
      (guarded (tell NSArray array)
        (define b (get-ivar self bridge)) (define n (node-of self))
        (if (and b n) (proxies-of b (selected-of (rows-under b n))) (tell NSArray array)))]
  [-a _void (setAccessibilitySelectedRows: [_id rows])
      (guarded (void) (set-chosen! self (ns-items rows)))]
  [-a _NSInteger (accessibilityRowCount)
      (guarded 0 (let ([n (node-of self)] [b (get-ivar self bridge)])
                   (or (extra-of n 'row-count)
                       (let ([rows (if (and b n) (rows-under b n) '())])   ; a list's rows say how many they all are
                         (and (pair? rows) (or (extra-of (car rows) 'set-size) (length rows))))
                       0)))]
  [-a _NSInteger (accessibilityColumnCount)
      (guarded 0 (let ([n (node-of self)] [b (get-ivar self bridge)])
                   (or (extra-of n 'column-count)
                       (and b n (length (of-roles (nodes-under b n) column-roles)))
                       0)))]
  [-a _id (accessibilityRows)
      (guarded (tell NSArray array)
        (define b (get-ivar self bridge)) (define n (node-of self))
        (if (and b n) (proxies-of b (rows-under b n)) (tell NSArray array)))]
  [-a _id (accessibilityVisibleRows)
      (guarded (tell NSArray array)
        (define b (get-ivar self bridge)) (define n (node-of self))
        (if (and b n) (proxies-of b (in-view (rows-under b n))) (tell NSArray array)))]
  [-a _id (accessibilityVerticalScrollBar) (guarded #f (bar-of self 'vertical))]
  [-a _id (accessibilityHorizontalScrollBar) (guarded #f (bar-of self 'horizontal))]
  [-a _id (accessibilityColumns)
      (guarded (tell NSArray array)
        (define b (get-ivar self bridge)) (define n (node-of self))
        (if (and b n) (proxies-of b (of-roles (nodes-under b n) column-roles)) (tell NSArray array)))]
  [-a _id (accessibilitySelectedCells)
      (guarded (tell NSArray array)
        (define b (get-ivar self bridge)) (define n (node-of self))
        (if (and b n) (proxies-of b (selected-of (of-roles (nodes-under b n) cell-roles))) (tell NSArray array)))]
  [-a _NSRange (accessibilityRowIndexRange)
      (guarded (make-NSRange 0 0)
        (define n (node-of self)) (define b (get-ivar self bridge))
        (index-range n 'visible-row-index 'visible-row-count 'row-index 'row-span
                     (let ([rows (and b n (in-view (rows-under b n)))])
                       (if (pair? rows)
                           (let ([ix (filter values (map (lambda (r) (extra-of r 'row-index)) rows))])
                             (if (pair? ix) (make-NSRange (apply min ix) (length ix)) (make-NSRange 0 (length rows))))
                           (make-NSRange 0 0)))))]
  [-a _NSRange (accessibilityColumnIndexRange)
      (guarded (make-NSRange 0 0)
        (define n (node-of self)) (define b (get-ivar self bridge))
        (index-range n 'visible-column-index 'visible-column-count 'column-index 'column-span
                     (let ([cols (and b n (of-roles (nodes-under b n) column-roles))])
                       (if (pair? cols)
                           (let ([ix (filter values (map (lambda (c) (extra-of c 'column-index)) cols))])
                             (if (pair? ix) (make-NSRange (apply min ix) (length ix)) (make-NSRange 0 (length cols))))
                           (make-NSRange 0 0)))))]
  [-a _NSInteger (accessibilityIndex)
      (guarded 0 (let ([n (node-of self)]) (or (extra-of n 'row-index) (sub1 (or (extra-of n 'position) 1)))))]
  ;; a tree's row, and what opens a menu: whether it is open
  [-a _BOOL (isAccessibilityExpanded) (guarded #f (has? (node-of self) 'expanded))]
  [-a _BOOL (isAccessibilityDisclosed) (guarded #f (has? (node-of self) 'expanded))]
  [-a _NSInteger (accessibilityDisclosureLevel) (guarded 0 (max 0 (sub1 (or (extra-of (node-of self) 'level) 1))))]
  ;; only what can be opened has that attribute: VoiceOver calls all that has it and is not open "collapsed", a plain button too (#13)
  [-a _BOOL (isAccessibilitySelectorAllowed: [_SEL sel])
      (guarded #t
        (define n (node-of self))
        (cond [(ptr-equal? sel (selector isAccessibilityExpanded)) (or (has? n 'expanded) (has? n 'collapsed) (has? n 'has-popup))]
              [(ptr-equal? sel (selector isAccessibilityDisclosed)) (and (eq? (accessibility-node-role n) 'tree-item) (or (has? n 'expanded) (has? n 'collapsed)))]
              [(ptr-equal? sel (selector isAccessibilityRequired)) (has? n 'required)]
              [(ptr-equal? sel (selector isAccessibilityModal)) (has? n 'modal)]
              [(ptr-equal? sel (selector accessibilityDisclosureLevel)) (eq? (accessibility-node-role n) 'tree-item)]
              [else (super-tell #:type _BOOL isAccessibilitySelectorAllowed: #:type _SEL sel)]))]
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
        (define a (cond [(memq 'press acts) 'press] [(memq 'toggle acts) 'toggle] [(memq 'close acts) 'close] [else #f]))
        (and a (begin (ax-ask! (get-ivar self bridge) (get-ivar self node-id) a) #t)))]
  ;; what has a popup shows its menu: the node's own 'show-menu or 'expand, else a press
  [-a _BOOL (accessibilityPerformShowMenu)
      (guarded #f
        (define n (node-of self))
        (define acts (if n (accessibility-node-actions n) '()))
        (define a (and (has? n 'has-popup)
                       (cond [(memq 'show-menu acts) 'show-menu] [(memq 'expand acts) 'expand] [(memq 'press acts) 'press] [else #f])))
        (and a (begin (ax-ask! (get-ivar self bridge) (get-ivar self node-id) a) #t)))]
  [-a _void (setAccessibilityFocused: [_BOOL on?])
      (guarded (void) (when on? (ax-ask! (get-ivar self bridge) (get-ivar self node-id) 'focus)))])

;; A proxy's answers about its text. Ranges are in UTF-16 units of the whole text.
(define-syntax-rule (with-text self default (t c n) body ...)
  (let-values ([(t c n) (text-of self)]) (if t (let () body ...) default)))
(define zero-rect (make-NSRect (make-NSPoint 0.0 0.0) (make-NSSize 0.0 0.0)))
(define-callback-class RallyAXText RallyAXElement
  []
  [-a _NSString (accessibilityValue) (guarded #f (with-text self #f (t c n) (ax-text-string t)))]
  [-a _NSInteger (accessibilityNumberOfCharacters)
      (guarded 0 (with-text self 0 (t c n) (char->unit t (string-length (ax-text-string t)))))]
  [-a _NSRange (accessibilityVisibleCharacterRange)
      (guarded no-range (with-text self no-range (t c n) (define-values (from to) (visible c)) (range t from to)))]
  [-a _NSString (accessibilitySelectedText)
      (guarded "" (with-text self "" (t c n) (define-values (from to) (selected c)) (string-in t from to)))]
  [-a _NSRange (accessibilitySelectedTextRange)
      (guarded no-range (with-text self no-range (t c n) (define-values (from to) (selected c)) (range t from to)))]
  [-a _id (accessibilitySelectedTextRanges)
      (guarded (tell NSArray array) (with-text self (tell NSArray array) (t c n)
        (define rs (tell NSMutableArray array))
        (for ([r (in-list (text-content-ranges c))]) (tellv rs addObject: (tell NSValue valueWithRange: #:type _NSRange (range t (car r) (cdr r)))))
        rs))]
  [-a _NSInteger (accessibilityInsertionPointLineNumber) (guarded 0 (with-text self 0 (t c n) (line-at t (text-content-caret c))))]
  [-a _NSInteger (accessibilityLineForIndex: [_NSInteger i])
      (guarded 0 (with-text self 0 (t c n) (line-at t (unit->char t (max 0 i)))))]
  [-a _NSRange (accessibilityRangeForLine: [_NSInteger k])
      (guarded no-range (with-text self no-range (t c n)
        (define-values (from to) (if (>= k 0) (line-range t k) (values #f #f)))
        (if from (range t from to) no-range)))]
  [-a _NSRange (accessibilityRangeForIndex: [_NSInteger i])
      (guarded no-range (with-text self no-range (t c n) (define-values (from to) (cluster-range t (unit->char t (max 0 i)))) (range t from to)))]
  [-a _NSRange (accessibilityStyleRangeForIndex: [_NSInteger i])
      (guarded no-range (with-text self no-range (t c n) (range t 0 (string-length (ax-text-string t)))))]
  [-a _NSRange (accessibilityRangeForPosition: [_NSPoint p])
      (guarded no-range (with-text self no-range (t c n)
        (define i (char-at (get-ivar self bridge) n c p))
        (cond [i (define-values (from to) (cluster-range t i)) (range t from to)] [else no-range])))]
  [-a _NSString (accessibilityStringForRange: [_NSRange r])
      (guarded #f (with-text self #f (t c n) (define-values (from to) (range-ends t r)) (string-in t from to)))]
  [-a _id (accessibilityAttributedStringForRange: [_NSRange r])
      (guarded #f (with-text self #f (t c n)
        (define-values (from to) (range-ends t r))
        (define a (tell (tell NSAttributedString alloc) initWithString: #:type _NSString (string-in t from to)))
        (tellv a autorelease) a))]
  [-a _NSRect (accessibilityFrameForRange: [_NSRange r])
      (guarded zero-rect (with-text self zero-rect (t c n)
        (define-values (from to) (range-ends t r))
        (or (range-frame (get-ivar self bridge) n from to) zero-rect)))]
  ;; what a client changes, which the driver does as an edit or a move of the caret
  [-a _void (setAccessibilitySelectedTextRange: [_NSRange r])
      (guarded (void) (with-text self (void) (t c n)
        (define-values (from to) (range-ends t r))
        (ax-ask! (get-ivar self bridge) (get-ivar self node-id) 'set-selection (cons from to))))]
  [-a _void (setAccessibilitySelectedText: [_id s])
      (guarded (void) (ax-ask! (get-ivar self bridge) (get-ivar self node-id) 'replace-selection (or (ns->string s) "")))]
  [-a _void (setAccessibilityValue: [_id s])
      (guarded (void) (ax-ask! (get-ivar self bridge) (get-ivar self node-id) 'set-value (or (ns->string s) "")))]
  [-a _BOOL (isAccessibilitySelectorAllowed: [_SEL sel])
      (guarded #t
        (if (or (ptr-equal? sel (selector setAccessibilityValue:)) (ptr-equal? sel (selector setAccessibilitySelectedText:)))
            (not (or (has? (node-of self) 'read-only) (has? (node-of self) 'disabled)))
            (super-tell #:type _BOOL isAccessibilitySelectorAllowed: #:type _SEL sel)))])
