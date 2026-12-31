#lang racket/base
;; The AccessKit bridge (layer 3; design §9): Rally's accessibility updates (accessibility-bridge.rkt)
;; as AccessKit TreeUpdates, handed to AccessKit's platform adapter through librally_accesskit
;; (native/rally-accesskit, a small Rust library: AT-SPI on Linux, UI Automation on Windows). AccessKit's JSON form is
;; its own serde schema, so the library keeps no schema of its own; this module is the one
;; translation from Rally's roles, states and actions to AccessKit's.
;;
;;   (accesskit-available?)  #t, or a string saying why not (library not built, no session bus)
;;   (make-accesskit-adapter post-action! #:on-asked thunk #:toolkit name #:window-name thunk #:hwnd h #:wake-message m)
;;       -> (values adapter evt pump! a)
;;       the window node is named by its own name, else by (thunk) (the window's title)
;;       adapter: (accessibility-update -> void), what the driver's session calls
;;       evt: ready when an assistive technology asked for an action; pump! then calls
;;       (post-action! id action arg) for each, with Rally's action names ('press, 'focus, ...)
;;       on-asked: called by pump! when an assistive technology asks and no update has come yet. Till the first update, which
;;       is the whole tree, AccessKit gives it an empty window (#403)
;;       Windows: h is the window's HWND, not yet shown (AccessKit subclasses it and answers
;;       WM_GETOBJECT itself); evt is never ready: AccessKit posts message m to the window, whose
;;       window procedure calls pump!
;;   (accesskit-close! a)   frees the adapter (on Windows, takes its subclass off the window)
;;   (update->json u [full? #f] #:announcer slot #:texts texts #:whole? #t)   the TreeUpdate as a jsexpr (for tests)
;;   (action-argument js texts)   an ActionRequest's argument for the element's action (for tests)
;;   (accesskit-set-window-focused! a on?)
;;
;; Relations name nodes by id. An element with text-runs (a text input) gets its text as child nodes (accesskit-text.rkt) and
;; a textSelection from anchor to caret.
;; Selecting a row by its key ('select on a list, tree or grid) has no AccessKit action: the rows' own do.
;;
;; AccessKit takes a label's text from its value, not its label: a label node with no value of its own
;; gives its name as the value, or assistive technology hears nothing (and a live one announces nothing).
;;
;; The window node: the root's node becomes AccessKit's window; its bounds are in surface
;; coordinates (points), which AccessKit takes as the window's client coordinates.
(require (for-syntax racket/base "../../../platform/private/native-set.rkt") "../../../platform/private/native-set.rkt" "../../../platform/private/built-file.rkt" racket/contract/base racket/list racket/match racket/string racket/runtime-path json
         (rename-in ffi/unsafe [-> f:->]) ffi/unsafe/port
         "../../base/geom.rkt" "../../tree/semantics.rkt" "../../mechanisms/accessibility.rkt" "../../runtime/accessibility-bridge.rkt" "accesskit-text.rkt" "accesskit-words.rkt" "accesskit-sets.rkt")
(provide
 (contract-out
  [accesskit-available? (-> (or/c #t string?))]
  [make-accesskit-adapter (->* ((-> exact-integer? symbol? any/c any))
                               (#:on-asked (-> any) #:toolkit string? #:window-name (-> (or/c #f string?))
                                #:hwnd (or/c #f cpointer?) #:wake-message exact-nonnegative-integer?)
                               (values procedure? evt? (-> void?) any/c))]
  [accesskit-close! (-> any/c void?)]
  [accesskit-set-window-focused! (-> any/c boolean? void?)]
  [update->json (->* (accessibility-update?)
                     (boolean? #:window-name (or/c #f string?) #:announcer (integer-in 0 1) #:texts texts? #:sets sets? #:whole? any/c) jsexpr?)]
  [action-argument (-> jsexpr? texts? any/c)]
  [role->accesskit (-> symbol? string?)]))

;; ---- the library ------------------------------------------------------------------------------------
;; The library cargo builds (it never is for the Cocoa host, which does not use it; rally #169); raco exe and raco distribute carry it.
;; The second is what a package for this platform installs among Racket's libraries (rally #338), under the name of its set
;; (rally/platform/private/native-set.rktd). What was built here comes first, so that whoever changes the library runs the changed one.
(define-built-file built-lib
  (string-append "../../../../native/rally-accesskit/target/release/"
                 ;; cargo names a Windows DLL without the lib prefix
                 (if (eq? (system-type 'os) 'windows) "" "lib") "rally_accesskit"
                 (bytes->string/utf-8 (system-type 'so-suffix))))
(module+ built (provide (rename-out [built-lib built])))   ; for rally-tests/rally-carried-files-test.rkt
(define-runtime-path installed-lib
  (list 'so (string-append (if (eq? (system-type 'os) 'windows) "" "lib") "rally_accesskit-" (native-set set))))
(define lib
  (let ([given (getenv "RALLY_ACCESSKIT_LIB")])
    (for/or ([l (in-list (if given (list given) (filter (lambda (p) (and p (complete-path? p))) (list built-lib installed-lib))))])
      (ffi-lib l #:fail (lambda () #f)))))
(define (fn name type) (and lib (get-ffi-obj name lib type (lambda () #f))))
(define ak-new (fn "rally_ak_new" (_fun _string _string f:-> _pointer)))
(define ak-update (fn "rally_ak_update" (_fun _pointer _string/utf-8 f:-> _int)))
(define ak-focused (fn "rally_ak_set_window_focused" (_fun _pointer _int f:-> _void)))
(define ak-active (fn "rally_ak_is_active" (_fun _pointer f:-> _int)))
(define ak-fd (fn "rally_ak_action_fd" (_fun _pointer f:-> _int)))
(define ak-take (fn "rally_ak_take_action" (_fun _pointer f:-> _pointer)))
(define ak-free-string (fn "rally_ak_free_string" (_fun _pointer f:-> _void)))
(define ak-new-window (fn "rally_ak_new_window" (_fun _string _string _pointer _uint32 f:-> _pointer)))
(define ak-free (fn "rally_ak_free" (_fun _pointer f:-> _void)))

;; The number of the interface these definitions are for; a library without one is older than the numbers
(define interface (native-set accesskit-interface))
(define its-interface (let ([f (fn "rally_ak_interface" (_fun f:-> _int))]) (and f (f))))

(define (accesskit-available?)
  (cond [(not lib) "librally_accesskit is neither installed nor built (cargo build --release in native/rally-accesskit)"]
        [(not (eqv? its-interface interface))
         (format "librally_accesskit is another version, with interface ~a and not ~a; build native/rally-accesskit again" (or its-interface 0) interface)]
        [(eq? (system-type 'os) 'windows) #t]
        [(not (getenv "DBUS_SESSION_BUS_ADDRESS")) "no D-Bus session bus, so no AT-SPI"]
        [else #t]))

;; ---- Rally -> AccessKit ---------------------------------------------------------------------------
;; AccessKit's Action enum, in order: an action's bit is 1 << its position.
(define ak-actions '(click focus blur collapse expand customAction decrement increment hideTooltip
                     showTooltip replaceSelectedText scrollDown scrollLeft scrollRight scrollUp
                     scrollIntoView scrollToPoint setScrollOffset setTextSelection
                     setSequentialFocusNavigationStartingPoint setValue showContextMenu))
(define (action-bits names)
  (for/fold ([b 0]) ([n (in-list names)])
    (define a (hash-ref accesskit-actions n #f))
    (define i (and a (index-of ak-actions a)))
    (if i (bitwise-ior b (arithmetic-shift 1 i)) b)))
;; AccessKit's Flag enum: Hidden is bit 0, Multiselectable 1, Required 2, Visited 3, Busy 4, Modal 6, ReadOnly 8, Disabled 9.
(define (flag-bits states)
  (for/fold ([b 0]) ([s (in-list states)])
    (bitwise-ior b (case s [(disabled) 512] [(busy) 16] [(read-only) 256] [(multiselectable) 2]
                         [(hidden) 1] [(required) 4] [(visited) 8] [(modal) 64] [else 0]))))

(define keyed-views '(list list-box tree table grid menu))   ; their 'select takes a row's key

(define (rect->json b)
  (hasheq 'x0 (exact->inexact (rect-x b)) 'y0 (exact->inexact (rect-y b))
          'x1 (exact->inexact (+ (rect-x b) (rect-w b))) 'y1 (exact->inexact (+ (rect-y b) (rect-h b)))))

;; Rally's relations as AccessKit's properties; some there are one node.
(define relations
  (hasheq 'labelled-by '(labelledBy) 'described-by '(describedBy) 'controls '(controls) 'details '(details)
          'flows-to '(flowTo) 'member-of '(memberOf one) 'error-message '(errorMessage one)))
(define (relation-props n)
  (for*/list ([(rel ids) (in-hash (accessibility-node-relations n))]
              [to (in-value (hash-ref relations rel #f))] #:when (and to (pair? ids)))
    (cons (car to) (if (null? (cdr to)) ids (car ids)))))

(define (node->json n window? window-name pieces children set-size)
  (define states (accessibility-node-states n))
  (define b (accessibility-node-bounds n))
  (define extras (accessibility-node-extras n))
  (define (extra k) (let ([x (assq k extras)]) (and x (cdr x))))
  ;; rows are counted in a table; a list's have their position in it
  (define table? (memq (accessibility-node-role n) '(table grid row cell column-header row-header)))
  (define v (accessibility-node-value n))
  (define (number-extra k) (let ([n (extra k)]) (and n (exact->inexact n))))
  (define name (or (accessibility-node-name n) (and window? window-name)))
  (define text-label? (and (not window?) (eq? (accessibility-node-role n) 'label)))
  (define props
    (for/fold ([h (hasheq 'children (append children (map piece-id pieces)))])
              ([kv (in-list
                    (list* (cons 'label (and (not text-label?) name))
                          ;; a cell's name is what is in it, and is not said twice
                          (cons 'value (cond [(and (string? v) (not (and (equal? v name) (memq (accessibility-node-role n) '(cell column-header row-header))))) v] [(assq 'value-text extras) => cdr] [else (and text-label? name)]))
                          (cons 'numericValue (if (real? v) (exact->inexact v) (number-extra 'number)))
                          (cons 'minNumericValue (number-extra 'min)) (cons 'maxNumericValue (number-extra 'max)) (cons 'numericValueStep (number-extra 'step))
                          (cons 'orientation (cond [(not (real? v)) #f] [(memq 'vertical states) "vertical"] [(memq 'horizontal states) "horizontal"] [else #f]))
                          (cons 'toggled (cond [(memq 'checked states) "true"] [(memq 'mixed states) "mixed"]
                                               [(memq 'checkbox-role states) "false"] [else #f]))
                          ;; a row or a tab that can be chosen and is not says so, or no adapter offers to choose it (#299)
                          (cons 'selected (cond [(memq 'selected states) #t]
                                                [(and (memq (accessibility-node-role n) '(list-item list-box-option tree-item tab row))
                                                      (memq 'select (accessibility-node-actions n)))
                                                 'false]
                                                [else #f]))
                          (cons 'expanded (cond [(memq 'expanded states) #t] [(memq 'collapsed states) 'false] [else #f]))
                          (cons 'ariaCurrent (and (memq 'current states) "true"))
                          (cons 'scrollX (number-extra 'scroll-x)) (cons 'scrollXMin (and (extra 'scroll-x) 0.0)) (cons 'scrollXMax (number-extra 'scroll-x-max))
                          (cons 'scrollY (number-extra 'scroll-y)) (cons 'scrollYMin (and (extra 'scroll-y) 0.0)) (cons 'scrollYMax (number-extra 'scroll-y-max))
                          (cons 'invalid (and (memq 'invalid states) "true"))
                          (cons 'description (extra 'description))
                          ;; both are counted from 0, and how many there are is what holds the rows asked (accesskit-sets.rkt)
                          (cons 'level (let ([l (extra 'level)]) (and l (max 0 (sub1 l)))))
                          (cons 'positionInSet (let ([p (extra 'position)]) (and p (max 0 (sub1 p)))))
                          (cons 'sizeOfSet set-size)
                          (cons 'keyboardShortcut (extra 'shortcut))
                          (cons 'rowCount (and table? (extra 'row-count)))
                          (cons 'columnCount (extra 'column-count))
                          (cons 'rowIndex (and table? (extra 'row-index)))
                          (cons 'columnIndex (extra 'column-index))
                          (cons 'rowSpan (extra 'row-span))
                          (cons 'columnSpan (extra 'column-span))
                          (cons 'description (let ([x (assq 'description extras)]) (and x (cdr x))))
                          (cons 'sortDirection (cond [(memq 'sorted-ascending states) "ascending"]
                                                     [(memq 'sorted-descending states) "descending"]
                                                     [else #f]))
                          (cons 'customActions (and (memq 'close (accessibility-node-actions n))
                                                    (list (hasheq 'id 0 'description "Close"))))
                          (cons 'textSelection
                                (and (pair? pieces)
                                     (let ([c (accessibility-node-content n)])
                                       (selection->json pieces (text-content-anchor c) (text-content-caret c)))))
                          (cons 'bounds (and (or (extra 'out-of-view) (not (rect-empty? b))) (rect->json b)))      ; AT-SPI scrolls to what has bounds
                          (relation-props n)))]
                    #:when (cdr kv))
      (hash-set h (car kv) (if (eq? (cdr kv) 'false) #f (cdr kv)))))
  (define role
    (cond [window? "window"]
          [(and (eq? (accessibility-node-role n) 'text-input) (memq 'multiline states)) "multilineTextInput"]
          [(and (eq? (accessibility-node-role n) 'text-input) (memq 'protected states)) "passwordInput"]
          ;; AccessKit lets a terminal's text be read, and not a log's
          [(and (eq? (accessibility-node-role n) 'log) (accessibility-node-content n)) "terminal"]
          ;; a list whose rows can be chosen: AccessKit has a selection for a list box and none for a list, which is for reading (#299)
          [(and (memq (accessibility-node-role n) '(list list-item)) (memq 'select (accessibility-node-actions n)))
           (if (eq? (accessibility-node-role n) 'list) "listBox" "listBoxOption")]
          ;; and one for a grid, and none for a table
          [(and (eq? (accessibility-node-role n) 'table) (memq 'select (accessibility-node-actions n))) "grid"]
          [else (role->accesskit (accessibility-node-role n))]))
  ;; a check box with no 'checked state is unchecked, not "no toggle"
  ;; so is a switch and a radio button; and a button that says so is what AccessKit tells as a toggle button
  (define props* (if (and (memq (accessibility-node-role n) '(checkbox switch radio-button toggle-button menu-item-checkbox)) (not (hash-ref props 'toggled #f))) (hash-set props 'toggled "false") props))
  (list (accessibility-node-id n)
        (hasheq 'role role 'childActions 0
                'actions (action-bits (if (memq (accessibility-node-role n) keyed-views)
                                          (remq 'select (accessibility-node-actions n))
                                          (accessibility-node-actions n)))
                'flags (flag-bits states) 'properties props*)))

(define (update->json u [full? #f] #:window-name [window-name #f] #:announcer [slot 0] #:texts [texts (make-texts)] #:sets [sets (make-sets)] #:whole? [whole? #t])
  (define root (accessibility-update-root u))
  (define said (announced u))
  (hasheq 'nodes (append
                  (append*
                   (for/list ([n (in-list (sets-update! sets u))])
                     (define window? (= (accessibility-node-id n) root))
                     (define-values (pieces changed)
                       (if (accessibility-node-content n)
                           (take-text! texts n ((accessibility-update-live u) (accessibility-node-id n)) whole?)
                           (values '() '())))
                     (define json (node->json n window? window-name pieces (sets-children sets n) (sets-size sets n)))
                     (define chosen (and value-children? (value-child n)))
                     (append (list (cond [window? (with-children json announcer-ids)] [chosen (with-children json (list (car chosen)))] [else json]))
                             (if chosen (list chosen) '())
                             (map piece->json changed))))
                  (if (or full? (pair? said)) (announcer-nodes said slot) '()))
          'tree (and full? (hasheq 'root root 'toolkitName "Rally" 'toolkitVersion 'null))
          'treeId "00000000-0000-0000-0000-000000000000"
          'focus (or (accessibility-update-focus u) root)))

;; What live nodes say is told one way on every system, Rally's (accessibility-update-announcements):
;; AccessKit's adapters announce a live node only when its name changes, so a changed value would be
;; silent (#168). The window has two nodes of its own for it; each announcement goes to the other one,
;; so the same words said twice are two announcements. No node of Rally's tree is marked live.
;; Orca says by itself what is wrong with a field that was left (#679).
(define (announced u) (if value-children? (filter-not (lambda (a) (eq? (car a) 'left)) (accessibility-update-announcements u)) (accessibility-update-announcements u)))
(define announcer-ids (list (- first-piece-id 2) (- first-piece-id 1)))
(define (with-children node ids)
  (define json (cadr node))
  (define props (hash-ref json 'properties))
  (list (car node) (hash-set json 'properties (hash-set props 'children (append (hash-ref props 'children) ids)))))
(define (announcer-nodes said slot)
  (define words (string-join (map cdr said) "; "))
  (define level (if (assq 'assertive said) "assertive" "polite"))
  (for/list ([id (in-list announcer-ids)] [i (in-naturals)])
    (define speaks? (and (pair? said) (= i slot)))
    (list id (hasheq 'role "label" 'childActions 0 'actions 0 'flags 0
                     'properties (if speaks?
                                     (hasheq 'children '() 'value words 'live level)
                                     (hasheq 'children '()))))))

;; AT-SPI has no value that is a text, so a choice, which can't be typed in, has a chosen row under it there, as GTK's has: that is where Orca
;; looks for what is chosen (rally #13). UI Automation has such a value, and no row.
(define value-children? (eq? (system-type 'os) 'unix))
(define (value-child n)
  (define v (accessibility-node-value n))
  (and (eq? (accessibility-node-role n) 'combo-box) (string? v)
       (list (+ (quotient first-piece-id 2) (accessibility-node-id n))
             (hasheq 'role "listBoxOption" 'childActions 0 'actions 0 'flags 0 'properties (hasheq 'children '() 'label v 'selected #t)))))

;; An action's argument as Rally's actions take it: a string, a number, or for set-selection a pair of
;; the anchor and the caret, in the element's own text.
(define (action-argument js texts)
  (match (hash-ref js 'data #f)
    [(hash-table ['setTextSelection (hash-table ['anchor a] ['focus f])])
     (define from (place-of texts a)) (define to (place-of texts f))
     (and from to (cons from to))]
    [(hash-table ['setScrollOffset (hash-table ['x x] ['y y])]) (cons x y)]
    [(hash-table ['value v]) v]
    [(hash-table ['numericValue v]) v]
    [_ #f]))

;; ---- the adapter ------------------------------------------------------------------------------------
(struct ak ([ptr #:mutable]))

(define (make-accesskit-adapter post-action! #:on-asked [on-asked void] #:toolkit [toolkit "Rally"] #:window-name [window-name (lambda () #f)]
                                #:hwnd [hwnd #f] #:wake-message [wake-message 0])
  (define p (if hwnd (ak-new-window toolkit "0.25" hwnd wake-message) (ak-new toolkit "0.25")))
  (unless p (error 'make-accesskit-adapter "AccessKit made no adapter"))
  (define a (ak p))
  (define first? #t)
  (define texts (make-texts))
  (define sets (make-sets))
  (define last-update #f)
  (define told (make-hasheqv))     ; id -> the node as last sent, so that an action finds what it can do
  (define text-nodes (make-hasheqv))   ; id -> the node, as it came last, of each that has a text
  (define slot 0)                  ; the announcer node that speaks next
  (define (adapter u)
    (when (ak-ptr a) (adapter* u)))
  (define (adapter* u)
    (set! last-update u)
    (for ([id (in-list (accessibility-update-removed u))]) (forget-text! texts id) (hash-remove! text-nodes id) (hash-remove! told id))
    (for ([n (in-list (accessibility-update-nodes u))])
      (hash-set! told (accessibility-node-id n) n)
      (when (accessibility-node-content n) (hash-set! text-nodes (accessibility-node-id n) n)))
    (define js (update->json u first? #:window-name (window-name) #:announcer slot #:texts texts #:sets sets #:whole? (not (zero? (ak-active p)))))
    (when (pair? (announced u)) (set! slot (- 1 slot)))
    (set! first? #f)
    (define status (ak-update p (jsexpr->string (if (hash-ref js 'tree #f) js (hash-remove js 'tree)) #:null 'null)))
    (unless (zero? status) (log-error "rally: AccessKit refused a tree update (~a); assistive technology sees the last one" status)))
  ;; an assistive technology has come: the tree, or, when there is one, the texts again, whole
  (define (asked!)
    (if last-update
        (adapter* (struct-copy accessibility-update last-update [nodes (hash-values text-nodes)] [removed '()] [announcements '()]))
        (on-asked)))
  (define fd (ak-fd p))
  (define evt (if (>= fd 0) (unsafe-fd->evt fd 'read) never-evt))
  (define (pump!)
    (let loop ()
      (define s (and (ak-ptr a) (ak-take p)))
      (when s
        (define js (string->jsexpr (cast s _pointer _string/utf-8)))
        (ak-free-string s)
        (define action (string->symbol (hash-ref js 'action)))
        (cond
          ;; Assistive technology coming asks for the tree. That message names no node.
          [(eq? action 'activated) (asked!)]
          [else
           (define target (hash-ref js 'targetNode #f))
           (when target
             (define n (or (hash-ref told target #f) (and last-update ((accessibility-update-live last-update) target))))
             (define acts (if n (accessibility-node-actions n) '()))
             (define rally (case action
                             [(click)
                              (cond [(and n (memq (accessibility-node-role n) '(list-item tree-item row cell list-box-option menu-item))
                                          (memq 'select acts))
                                     'select]
                                    [(memq 'press acts) 'press]
                                    [(memq 'toggle acts) 'toggle]
                                    [(memq 'select acts) 'select]
                                    [else 'press])]
                             [(customAction) (and (memq 'close acts) 'close)]
                             [(focus) 'focus] [(expand) 'expand] [(collapse) 'collapse]
                             [(setValue) 'set-value] [(showContextMenu) 'show-menu]
                             [(increment) 'increment] [(decrement) 'decrement]
                             [(scrollIntoView) 'scroll-into-view] [(setScrollOffset) 'set-scroll-offset]
                             [(scrollUp) 'scroll-up] [(scrollDown) 'scroll-down] [(scrollLeft) 'scroll-left] [(scrollRight) 'scroll-right]
                             [(setTextSelection) 'set-selection] [(replaceSelectedText) 'replace-selection] [else #f]))
             (when rally (post-action! target rally (action-argument js texts))))])
        (loop))))
  (values adapter evt pump! a))

(define (accesskit-set-window-focused! a on?) (when (and (ak? a) (ak-ptr a)) (ak-focused (ak-ptr a) (if on? 1 0))) (void))
(define (accesskit-close! a)
  (when (and (ak? a) (ak-ptr a) ak-free)
    (ak-free (ak-ptr a))
    (set-ak-ptr! a #f))
  (void))
