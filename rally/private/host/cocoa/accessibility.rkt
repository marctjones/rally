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
(require ffi/unsafe racket/list "ffi.rkt" "ax-text.rkt" "ax-words.rkt" "../../base/geom.rkt" "../../tree/semantics.rkt" "../../mechanisms/accessibility.rkt" "../../runtime/accessibility-bridge.rkt")
(provide make-ax-bridge ax-update! ax-detach! ax-children ax-focused ax-hit ax-node ax-proxy ax-root-id ax-focus-id
         ax-role-of text-changed?)

(import-class NSAccessibilityElement NSMutableArray NSArray NSNumber NSMutableDictionary NSAttributedString)

(define-appkit NSAccessibilityPostNotification (_fun _id _id -> _void))
(define-appkit NSAccessibilityFocusedUIElementChangedNotification _id)
(define-appkit NSAccessibilityValueChangedNotification _id)
(define-appkit NSAccessibilitySelectedTextChangedNotification _id)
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

;; What a role alone does not say: a switch is a kind of check box, a password's field a kind of text field.
(define (subrole-of n)
  (case (accessibility-node-role n)
    [(text-input) (and (memq 'protected (accessibility-node-states n)) "AXSecureTextField")]
    [else (ax-subrole-of (accessibility-node-role n))]))
(define (role-of n)
  (define states (accessibility-node-states n))
  (cond [(and (eq? (accessibility-node-role n) 'text-input) (memq 'multiline states)) "AXTextArea"]
        ;; a button that opens a menu
        [(and (eq? (accessibility-node-role n) 'button) (memq 'has-popup states)) "AXMenuButton"]
        [else (ax-role-of (accessibility-node-role n))]))

;; ---- the bridge -----------------------------------------------------------------------------------

;; nodes: id -> accessibility-node (children as ids); parents: id -> parent id; proxies: id -> proxy; live: the last
;; update's; columns: a grid's id -> column -> proxy, since a column is no node; texts: id -> (cons live-node ax-text), what clients asked about
(struct bridge (view on-action nodes parents proxies columns [root-id #:mutable] [focus-id #:mutable] [live #:mutable] texts [start! #:mutable]))

(define (make-ax-bridge view on-action start!)
  (bridge view on-action (make-hasheqv) (make-hasheqv) (make-hasheqv) (make-hasheqv) #f #f (lambda (id) #f) (make-hasheqv) start!))
(define (asked! b)
  (define start! (bridge-start! b))
  (when start!
    (set-bridge-start!! b #f)
    (start!)))

(define (ax-update! b u) (apply-update! b u))

(define (ax-detach! b)
  (set-bridge-start!! b #f)
  (for ([p (in-hash-values (bridge-proxies b))]) (set-ivar! p bridge #f) (release p))
  (hash-clear! (bridge-proxies b))
  (for ([id (in-list (hash-keys (bridge-columns b)))]) (forget-columns! b id)))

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
  ;; what happened to the texts: (list id changed? moved?)
  (define texts
    (for*/list ([n (in-list (accessibility-update-nodes u))]
                [new (in-value (accessibility-node-content n))] #:when new
                [o (in-value (hash-ref nodes (accessibility-node-id n) #f))]
                [old (in-value (and o (accessibility-node-content o)))] #:when old)
      (list (accessibility-node-id n) (text-changed? old new)
            (not (and (= (text-content-anchor old) (text-content-anchor new)) (= (text-content-caret old) (text-content-caret new)))))))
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
    (forget-columns! b id)
    (define p (hash-ref (bridge-proxies b) id #f))
    (when p (set-ivar! p bridge #f) (hash-remove! (bridge-proxies b) id) (release p)))
  (set-bridge-root-id! b (accessibility-update-root u))
  (define focus-changed? (not (equal? (accessibility-update-focus u) (bridge-focus-id b))))
  (set-bridge-focus-id! b (accessibility-update-focus u))
  (unless first?
    (with-autorelease
      (for ([c (in-list old-values)] #:when (and c (cdr c)))
        (NSAccessibilityPostNotification (ax-proxy b (car c)) NSAccessibilityValueChangedNotification))
      (for ([t (in-list texts)])
        (define p (ax-proxy b (first t)))
        (when (and (second t) (not (assv (first t) (filter (lambda (c) (and c (cdr c))) old-values))))
          (NSAccessibilityPostNotification p NSAccessibilityValueChangedNotification))
        (when (or (second t) (third t)) (NSAccessibilityPostNotification p NSAccessibilitySelectedTextChangedNotification)))
      (when structure? (NSAccessibilityPostNotification (bridge-view b) NSAccessibilityLayoutChangedNotification))
      (when (and focus-changed? (bridge-focus-id b) (ax-node b (bridge-focus-id b)))
        (NSAccessibilityPostNotification (ax-proxy b (bridge-focus-id b)) NSAccessibilityFocusedUIElementChangedNotification))
      (for ([a (in-list (accessibility-update-announcements u))]) (announce! (bridge-view b) (car a) (cdr a))))))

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
  (for ([id (in-list ids)] #:when (ax-node b id)) (tellv arr addObject: (ax-proxy b id)))
  arr)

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
      (for/or ([id (in-list (reverse ids))] #:when (and (ax-node b id) (inside? id)))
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

(define zero-rect (make-NSRect (make-NSPoint 0.0 0.0) (make-NSSize 0.0 0.0)))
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

;; ---- rows, cells and columns (#299, #108) -------------------------------------------------------------
;; The rows of a list, a tree and a grid are nodes only while they are in view, so how many there are and which one each is come from
;; what the nodes say, and never from counting them.

(define (children-of b n) (filter values (for/list ([id (in-list (accessibility-node-children n))]) (ax-node b id))))
(define (ids ns) (map accessibility-node-id ns))
(define (role? n . roles) (and (memq (accessibility-node-role n) roles) #t))
(define (grid-node? n) (role? n 'grid))
(define (rows-node? n) (role? n 'grid 'list 'list-box 'tree))
;; The rows in view, without a grid's line of headings, which is no row of its data.
(define (rows-in b n)
  (filter (if (grid-node? n) (lambda (k) (and (role? k 'row) (extra-of k 'row-index))) (lambda (k) (role? k 'list-item 'list-box-option 'tree-item)))
          (children-of b n)))
(define (headings-in b n) (append* (for/list ([k (in-list (children-of b n))] #:when (and (role? k 'row) (not (extra-of k 'row-index)))) (children-of b k))))
(define (cells-in b n)
  (append* (for/list ([r (in-list (rows-in b n))]) (filter (lambda (c) (extra-of c 'column-index)) (children-of b r)))))
(define (row-headers-in b n)
  (append* (for/list ([r (in-list (rows-in b n))]) (filter (lambda (c) (not (extra-of c 'column-index))) (children-of b r)))))
(define (columns-in b n) (sort (remove-duplicates (map (lambda (c) (extra-of c 'column-index)) (append (headings-in b n) (cells-in b n)))) <))
(define (row-count-of b n)
  (or (extra-of n 'row-count)
      (let ([rows (rows-in b n)]) (or (and (pair? rows) (not (role? n 'tree)) (extra-of (first rows) 'set-size)) (length rows)))))
;; The node of kind that id is in, or #f.
(define (inside b id kind)
  (let loop ([id (hash-ref (bridge-parents b) id #f)])
    (define n (and id (ax-node b id)))
    (cond [(not n) #f] [(kind n) n] [else (loop (hash-ref (bridge-parents b) id #f))])))
(define (selected-in ns) (filter (lambda (n) (has? n 'selected)) ns))
(define (offers? n action) (and (memq action (accessibility-node-actions n)) #t))

;; Makes exactly these rows, of those in view, the chosen ones: the first as a click does, which lets go of every other, and the others joined to it.
(define (choose-rows! b n wanted)
  (define rows (rows-in b n))
  (define these (filter (lambda (r) (memv (accessibility-node-id r) wanted)) rows))
  (define (ask! r action) (when (offers? r action) (ax-ask! b (accessibility-node-id r) action)))
  (cond [(pair? these) (ask! (first these) 'select) (for ([r (in-list (rest these))]) (ask! r 'toggle-selected))]
        [else (for ([r (in-list (selected-in rows))]) (ask! r 'toggle-selected))]))
;; The ids of the proxies in an array that a client gives.
(define (proxy-ids b array)
  (for*/list ([i (in-range (if array (tell #:type _NSUInteger array count) 0))]
              [p (in-value (tell array objectAtIndex: #:type _NSUInteger i))]
              [id (in-value (for/first ([(id q) (in-hash (bridge-proxies b))] #:when (ptr-equal? p q)) id))] #:when id)
    id))

(define (column-proxy b id column)
  (hash-ref! (hash-ref! (bridge-columns b) id make-hasheqv) column
             (lambda ()
               (define p (tell (tell RallyAXColumn alloc) init))
               (set-ivar! p bridge b) (set-ivar! p node-id id) (set-ivar! p column column)
               p)))
(define (forget-columns! b id)
  (for ([p (in-hash-values (hash-ref (bridge-columns b) id (hasheqv)))]) (set-ivar! p bridge #f) (release p))
  (hash-remove! (bridge-columns b) id))
(define (column-proxies b n)
  (define arr (tell NSMutableArray array))
  (for ([c (in-list (columns-in b n))]) (tellv arr addObject: (column-proxy b (accessibility-node-id n) c)))
  arr)
(define (heading-of b n column) (findf (lambda (h) (eqv? (extra-of h 'column-index) column)) (headings-in b n)))
;; A merged cell is in each of its columns, and in each of its rows.
(define (covers? n index span at) (let ([from (extra-of n index)]) (and from (<= from at (+ from (or (extra-of n span) 1) -1)))))
(define (cells-of-column b n column) (filter (lambda (c) (covers? c 'column-index 'column-span column)) (cells-in b n)))
(define (index-range n index span) (let ([from (extra-of n index)]) (if from (make-NSRange from (or (extra-of n span) 1)) no-range)))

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
;; body, where self's node has rows or is a grid; else #f.
(define-syntax-rule (with-kind kind? self (b n) body ...)
  (let ([b (get-ivar self bridge)] [n (node-of self)]) (and n (kind? n) (let () body ...))))
(define-syntax-rule (with-rows self (b n) body ...) (with-kind rows-node? self (b n) body ...))
(define-syntax-rule (with-grid self (b n) body ...) (with-kind grid-node? self (b n) body ...))
(define-callback-class RallyAXElement NSAccessibilityElement
  [bridge node-id]
  [-a _NSString (accessibilityRole)
      (guarded "AXGroup" (let ([n (node-of self)]) (if n (role-of n) "AXGroup")))]
  [-a _NSString (accessibilityLabel)
      (guarded "" (let ([n (node-of self)]) (or (and n (accessibility-node-name n)) "")))]
  [-a _NSString (accessibilityHelp)   ; what is wrong with a field
      (guarded "" (let* ([n (node-of self)] [d (and n (assq 'description (accessibility-node-extras n)))]) (if d (cdr d) "")))]
  [-a _id (accessibilityValue)
      (guarded #f
        (define n (node-of self))
        (define v (and n (accessibility-node-value n)))
        (cond
          [(and n (memq (accessibility-node-role n) '(checkbox switch toggle-button radio-button tab)))
           (tell NSNumber numberWithInt: #:type _int (if (or (has? n 'checked) (has? n 'selected)) 1 0))]
          [(string? v) (ns-string v)]
          [(real? v) (tell NSNumber numberWithDouble: #:type _double (exact->inexact v))]
          [else #f]))]
  [-a _id (accessibilitySubrole)
      (guarded #f (let* ([n (node-of self)] [s (and n (subrole-of n))]) (and s (ns-string s))))]
  ;; a slider's or a progress bar's range, its value in words, and which way it lies
  [-a _id (accessibilityMinValue) (guarded #f (number-extra (node-of self) 'min))]
  [-a _id (accessibilityMaxValue) (guarded #f (number-extra (node-of self) 'max))]
  [-a _id (accessibilityValueDescription) (guarded #f (let ([s (extra-of (node-of self) 'value-text)]) (and s (ns-string s))))]
  ;; a list, a tree and a grid: the rows, how many there are in all, and those chosen, which a client may set
  [-a _id (accessibilityRows) (guarded #f (with-rows self (b n) (proxies b (ids (rows-in b n)))))]
  [-a _id (accessibilityVisibleRows) (guarded #f (with-rows self (b n) (proxies b (ids (rows-in b n)))))]
  [-a _id (accessibilitySelectedRows) (guarded #f (with-rows self (b n) (proxies b (ids (selected-in (rows-in b n))))))]
  [-a _void (setAccessibilitySelectedRows: [_id rows])
      (guarded (void) (with-rows self (b n) (choose-rows! b n (proxy-ids b rows))))]
  [-a _NSInteger (accessibilityRowCount) (guarded 0 (or (with-rows self (b n) (row-count-of b n)) 0))]
  [-a _NSInteger (accessibilityIndex)
      (guarded 0 (let ([n (node-of self)]) (or (extra-of n 'row-index) (let ([p (extra-of n 'position)]) (and p (sub1 p))) 0)))]
  ;; a grid: its columns, its cells and its headings
  [-a _NSInteger (accessibilityColumnCount) (guarded 0 (or (with-grid self (b n) (or (extra-of n 'column-count) (length (columns-in b n)))) 0))]
  [-a _id (accessibilityColumns) (guarded #f (with-grid self (b n) (column-proxies b n)))]
  [-a _id (accessibilityVisibleColumns) (guarded #f (with-grid self (b n) (column-proxies b n)))]
  [-a _id (accessibilityVisibleCells) (guarded #f (with-grid self (b n) (proxies b (ids (cells-in b n)))))]
  [-a _id (accessibilitySelectedCells) (guarded #f (with-grid self (b n) (proxies b (ids (selected-in (cells-in b n))))))]
  [-a _id (accessibilityCellForColumn: [_NSInteger column] row: [_NSInteger row])
      (guarded #f (with-grid self (b n)
        (define cell (findf (lambda (c) (covers? c 'row-index 'row-span row)) (cells-of-column b n column)))
        (and cell (ax-proxy b (accessibility-node-id cell)))))]
  ;; and of a cell the headings of its own column and row
  [-a _id (accessibilityColumnHeaderUIElements)
      (guarded #f
        (define b (get-ivar self bridge)) (define n (node-of self))
        (define grid (and n (if (grid-node? n) n (inside b (accessibility-node-id n) grid-node?))))
        (define column (and grid (not (eq? grid n)) (extra-of n 'column-index)))
        (and grid (proxies b (ids (if column (filter values (list (heading-of b grid column))) (headings-in b grid))))))]
  [-a _id (accessibilityRowHeaderUIElements)
      (guarded #f
        (define b (get-ivar self bridge)) (define n (node-of self))
        (define grid (and n (if (grid-node? n) n (inside b (accessibility-node-id n) grid-node?))))
        (define row (and grid (not (eq? grid n)) (extra-of n 'row-index)))
        (and grid (proxies b (ids (filter (lambda (h) (or (not row) (eqv? (extra-of h 'row-index) row))) (row-headers-in b grid))))))]
  [-a _NSRange (accessibilityRowIndexRange) (guarded no-range (index-range (node-of self) 'row-index 'row-span))]
  [-a _NSRange (accessibilityColumnIndexRange) (guarded no-range (index-range (node-of self) 'column-index 'column-span))]
  [-a _BOOL (isAccessibilitySelectorAllowed: [_SEL sel])
      (guarded #t
        (cond [(ptr-equal? sel (selector setAccessibilitySelectedRows:))
               (and (with-rows self (b n) (ormap (lambda (r) (offers? r 'select)) (rows-in b n))) #t)]
              [else (super-tell #:type _BOOL isAccessibilitySelectorAllowed: #:type _SEL sel)]))]
  [-a _NSInteger (accessibilitySortDirection)   ; NSAccessibilitySortDirection
      (guarded 0 (let ([n (node-of self)]) (cond [(has? n 'sorted-ascending) 1] [(has? n 'sorted-descending) 2] [else 0])))]
  [-a _NSInteger (accessibilityOrientation)
      (guarded 0 (let ([n (node-of self)]) (cond [(has? n 'vertical) 1] [(has? n 'horizontal) 2] [else 0])))]
  [-a _void (setAccessibilityValue: [_id v])
      (guarded (void)
        (define n (node-of self))
        (when (and v n (real? (accessibility-node-value n)) (memq 'set-value (accessibility-node-actions n)))
          (ax-ask! (get-ivar self bridge) (get-ivar self node-id) 'set-value (tell #:type _double v doubleValue))))]
  [-a _BOOL (accessibilityPerformIncrement) (guarded #f (ask-if-offered! self 'increment))]
  [-a _BOOL (accessibilityPerformDecrement) (guarded #f (ask-if-offered! self 'decrement))]
  [-a _BOOL (isAccessibilityElement) #t]
  [-a _BOOL (isAccessibilityEnabled) (guarded #t (not (has? (node-of self) 'disabled)))]
  [-a _BOOL (isAccessibilityFocused)
      (guarded #f (let ([b (get-ivar self bridge)]) (and b (equal? (bridge-focus-id b) (get-ivar self node-id)))))]
  [-a _BOOL (isAccessibilitySelected) (guarded #f (has? (node-of self) 'selected))]
  ;; a tree's row, and what opens a menu: whether it is open
  [-a _BOOL (isAccessibilityExpanded) (guarded #f (has? (node-of self) 'expanded))]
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

;; A column of a grid. macOS has one as an element, though nothing in Rally's tree is one: it answers from the cells in view.
(define-syntax-rule (with-column self default (b n column) body ...)
  (let* ([b (get-ivar self bridge)] [n (and b (ax-node b (get-ivar self node-id)))] [column (get-ivar self column)])
    (if n (let () body ...) default)))
(define-callback-class RallyAXColumn NSAccessibilityElement
  [bridge node-id column]
  [-a _NSString (accessibilityRole) (guarded "AXColumn" "AXColumn")]
  [-a _BOOL (isAccessibilityElement) #t]
  [-a _NSString (accessibilityLabel)
      (guarded "" (with-column self "" (b n column) (let ([h (heading-of b n column)]) (or (and h (accessibility-node-name h)) ""))))]
  [-a _NSInteger (accessibilityIndex) (guarded 0 (get-ivar self column))]
  [-a _id (accessibilityHeader)
      (guarded #f (with-column self #f (b n column) (let ([h (heading-of b n column)]) (and h (ax-proxy b (accessibility-node-id h))))))]
  [-a _id (accessibilityRows) (guarded #f (with-column self #f (b n column) (proxies b (ids (cells-of-column b n column)))))]
  [-a _id (accessibilityVisibleRows) (guarded #f (with-column self #f (b n column) (proxies b (ids (cells-of-column b n column)))))]
  [-a _id (accessibilityParent) (guarded #f (with-column self #f (b n column) (ax-proxy b (accessibility-node-id n))))]
  [-a _id (accessibilityWindow) (guarded #f (with-column self #f (b n column) (tell (bridge-view b) window)))]
  [-a _id (accessibilityTopLevelUIElement) (guarded #f (with-column self #f (b n column) (tell (bridge-view b) window)))]
  [-a _NSRect (accessibilityFrame)
      (guarded zero-rect
        (with-column self zero-rect (b n column)
          (define shown (map accessibility-node-bounds (append (let ([h (heading-of b n column)]) (if h (list h) '())) (cells-of-column b n column))))
          (if (pair? shown) (screen-rect b (for/fold ([all (car shown)]) ([r (in-list (cdr shown))]) (rect-union all r))) zero-rect)))])

;; A proxy's answers about its text. Ranges are in UTF-16 units of the whole text.
(define-syntax-rule (with-text self default (t c n) body ...)
  (let-values ([(t c n) (text-of self)]) (if t (let () body ...) default)))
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
