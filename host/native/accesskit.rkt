#lang racket/base
;; The AccessKit bridge (layer 3; design §9): Rally's accessibility updates (accessibility-bridge.rkt)
;; as AccessKit TreeUpdates, handed to AccessKit's platform adapter through librally_accesskit
;; (native/rally-accesskit, a small Rust library: AT-SPI on Linux, UI Automation on Windows). AccessKit's JSON form is
;; its own serde schema, so the library keeps no schema of its own; this module is the one
;; translation from Rally's roles, states and actions to AccessKit's.
;;
;;   (accesskit-available?)  #t, or a string saying why not (library not built, no session bus)
;;   (make-accesskit-adapter post-action! #:toolkit name #:window-name thunk #:hwnd h #:wake-message m)
;;       -> (values adapter evt pump! a)
;;       the window node is named by its own name, else by (thunk) (the window's title)
;;       adapter: (accessibility-update -> void), what the driver's session calls
;;       evt: ready when an assistive technology asked for an action; pump! then calls
;;       (post-action! id action arg) for each, with Rally's action names ('press, 'focus, ...)
;;       Windows: h is the window's HWND, not yet shown (AccessKit subclasses it and answers
;;       WM_GETOBJECT itself); evt is never ready: AccessKit posts message m to the window, whose
;;       window procedure calls pump!
;;   (accesskit-close! a)   frees the adapter (on Windows, takes its subclass off the window)
;;   (update->json u [full? #f] #:announcer slot)   the TreeUpdate as a jsexpr (for tests)
;;   (action-argument js starts)   an ActionRequest's argument for the element's action (for tests)
;;   (accesskit-set-window-focused! a on?)
;;
;; Relations name nodes by id. An element with text-runs (a text input) gets its text as AccessKit has
;; it: child nodes of the role textRun, each with its characters' lengths in UTF-8 bytes and where its words
;; start, and a textSelection from anchor to caret. A run's id is made from its element's, so it is the
;; same from one update to the next. AccessKit counts characters in a byte, so a long run is several.
;; Selecting a row by its key ('select on a list, tree or grid) has no AccessKit action: the rows' own do.
;;
;; AccessKit takes a label's text from its value, not its label: a label node with no value of its own
;; gives its name as the value, or assistive technology hears nothing (and a live one announces nothing).
;;
;; The window node: the root's node becomes AccessKit's window; its bounds are in surface
;; coordinates (points), which AccessKit takes as the window's client coordinates.
(require (for-syntax racket/base) racket/contract/base racket/list racket/match racket/string racket/runtime-path json
         (rename-in ffi/unsafe [-> f:->]) ffi/unsafe/port
         "../../geom.rkt" "../../semantics.rkt" "../../accessibility.rkt" "../../accessibility-bridge.rkt")
(provide
 (contract-out
  [accesskit-available? (-> (or/c #t string?))]
  [make-accesskit-adapter (->* ((-> exact-integer? symbol? any/c any))
                               (#:toolkit string? #:window-name (-> (or/c #f string?))
                                #:hwnd (or/c #f cpointer?) #:wake-message exact-nonnegative-integer?)
                               (values procedure? evt? (-> void?) any/c))]
  [accesskit-close! (-> any/c void?)]
  [accesskit-set-window-focused! (-> any/c boolean? void?)]
  [update->json (->* (accessibility-update?) (boolean? #:window-name (or/c #f string?) #:announcer (integer-in 0 1)) jsexpr?)]
  [action-argument (-> jsexpr? (or/c #f (listof exact-nonnegative-integer?)) any/c)]
  [role->accesskit (-> symbol? string?)]))

;; ---- the library ------------------------------------------------------------------------------------
;; The library cargo builds, as a runtime path, so raco exe and raco distribute carry it. They copy every
;; path listed while packaging, and fail on one that is not there, so it is listed then only when it has
;; been built (it never is for the Cocoa host, which does not use it; rally #169). A running program always
;; names it: it cannot tell from here where the packaged copy went, and the name is what finds that.
;; The others are what a package for this platform installs among Racket's libraries (rally #338), under the name of its set
;; (tools/native-packages.rkt), and 0.7's. What was built here comes first, so that whoever changes the library runs the changed one.
(define-runtime-path-list lib-files #:runtime?-id running?
  (let ([file (string-append "../../native/rally-accesskit/target/release/"
                             ;; cargo names a Windows DLL without the lib prefix
                             (if (eq? (system-type 'os) 'windows) "" "lib") "rally_accesskit"
                             (bytes->string/utf-8 (system-type 'so-suffix)))])
    (define (built?)
      (define here (variable-reference->module-source (#%variable-reference)))
      ;; a symbol while this module itself is compiled, when nothing is packaged
      (and (path? here)
           (let-values ([(folder name dir?) (split-path here)]) (file-exists? (build-path folder file)))))
    (if (or running? (built?)) (list file) '())))
(define-runtime-path-list installed-libs
  (let ([name (if (eq? (system-type 'os) 'windows) "rally_accesskit" "librally_accesskit")])
    (list (list 'so (string-append name "-8")) (list 'so name))))
(define lib
  (let ([given (getenv "RALLY_ACCESSKIT_LIB")])
    (for/or ([l (in-list (if given (list given) (cons (car lib-files) installed-libs)))])
      (ffi-lib l #:fail (lambda () #f)))))
(define (fn name type) (and lib (get-ffi-obj name lib type (lambda () #f))))
(define ak-new (fn "rally_ak_new" (_fun _string _string f:-> _pointer)))
(define ak-update (fn "rally_ak_update" (_fun _pointer _string/utf-8 f:-> _int)))
(define ak-focused (fn "rally_ak_set_window_focused" (_fun _pointer _int f:-> _void)))
(define ak-fd (fn "rally_ak_action_fd" (_fun _pointer f:-> _int)))
(define ak-take (fn "rally_ak_take_action" (_fun _pointer f:-> _pointer)))
(define ak-free-string (fn "rally_ak_free_string" (_fun _pointer f:-> _void)))
(define ak-new-window (fn "rally_ak_new_window" (_fun _string _string _pointer _uint32 f:-> _pointer)))
(define ak-free (fn "rally_ak_free" (_fun _pointer f:-> _void)))

(define (accesskit-available?)
  (cond [(not lib) "librally_accesskit is neither installed nor built (cargo build --release in native/rally-accesskit)"]
        [(eq? (system-type 'os) 'windows) #t]
        [(not (getenv "DBUS_SESSION_BUS_ADDRESS")) "no D-Bus session bus, so no AT-SPI"]
        [else #t]))

;; ---- Rally -> AccessKit ---------------------------------------------------------------------------
(define roles
  (hasheq 'button "button" 'toggle-button "button" 'checkbox "checkBox" 'text-input "textInput"
          'label "label" 'image "image" 'list "list" 'list-box "listBox" 'list-item "listItem"
          'tree "tree" 'tree-item "treeItem" 'row "row" 'menu "menu" 'menu-item "menuItem" 'menu-bar "menuBar"
          'menu-item-checkbox "menuItemCheckBox"
          'tab-list "tabList" 'tab "tab" 'tab-panel "tabPanel" 'toolbar "toolbar" 'separator "splitter" 'splitter "splitter"
          'scroll-area "scrollView" 'form "form" 'combo-box "comboBox" 'editable-combo-box "editableComboBox" 'group "group" 'generic-container "genericContainer"
          'window "window" 'link "link" 'dialog "dialog" 'slider "slider" 'spin-button "spinButton" 'progress "progressIndicator" 'switch "switch"
          'radio-group "radioGroup" 'radio-button "radioButton" 'tooltip "tooltip"
          'grid "grid" 'cell "cell" 'column-header "columnHeader" 'row-header "rowHeader"))
(define (role->accesskit r) (hash-ref roles r "unknown"))

;; AccessKit's Action enum, in order: an action's bit is 1 << its position.
(define ak-actions '(click focus blur collapse expand customAction decrement increment hideTooltip
                     showTooltip replaceSelectedText scrollDown scrollLeft scrollRight scrollUp
                     scrollIntoView scrollToPoint setScrollOffset setTextSelection
                     setSequentialFocusNavigationStartingPoint setValue showContextMenu))
(define rally->ak (hasheq 'press 'click 'toggle 'click 'focus 'focus 'expand 'expand 'collapse 'collapse
                          'set-value 'setValue 'show-menu 'showContextMenu 'increment 'increment
                          'decrement 'decrement 'select 'click
                          'set-selection 'setTextSelection 'replace-selection 'replaceSelectedText))
(define (action-bits names)
  (for/fold ([b 0]) ([n (in-list names)])
    (define a (hash-ref rally->ak n #f))
    (define i (and a (index-of ak-actions a)))
    (if i (bitwise-ior b (arithmetic-shift 1 i)) b)))
;; AccessKit's Flag enum: Disabled is bit 9, Busy 4, ReadOnly 8, Multiselectable 1.
(define (flag-bits states)
  (for/fold ([b 0]) ([s (in-list states)])
    (bitwise-ior b (case s [(disabled) 512] [(busy) 16] [(read-only) 256] [(multiselectable) 2] [else 0]))))

(define keyed-views '(list list-box tree grid menu))   ; their 'select takes a row's key

;; ---- text ----

;; A text node's runs as AccessKit takes them: (list id start text bounds), at most 200 characters each
;; (AccessKit's word starts are bytes), at least one, so an empty field has a place for its caret.
(define run-length 200)
(define run-id-step (expt 2 40))      ; an element's id is far below, and the sum fits a JSON number
(define (run-id node k) (+ node (* (add1 k) run-id-step)))
(define (run-id->index id) (sub1 (quotient id run-id-step)))
(define (text-pieces n)
  (define c (accessibility-node-content n))
  (define pieces
    (for*/list ([r (in-list (text-content-runs c))]
                [text (in-value (text-run-text r))]
                [at (in-range 0 (max 1 (string-length text)) run-length)])
      (list (+ (text-run-start r) at) (substring text at (min (string-length text) (+ at run-length)))
            (or (text-run-bounds r) (accessibility-node-bounds n)))))
  (for/list ([p (in-list (if (null? pieces) (list (list 0 "" (accessibility-node-bounds n))) pieces))] [k (in-naturals)])
    (cons (run-id (accessibility-node-id n) k) p)))

;; A position in the element's text as AccessKit's: the run that holds it (the later one, between two).
(define (position->json pieces p)
  (define piece (or (for/last ([x (in-list pieces)] #:when (<= (cadr x) p)) x) (car pieces)))
  (hasheq 'node (car piece) 'characterIndex (min (- p (min p (cadr piece))) (string-length (caddr piece)))))

(define (word-starts text)
  (for/list ([i (in-range (string-length text))]
             #:when (and (not (char-whitespace? (string-ref text i)))
                         (or (zero? i) (char-whitespace? (string-ref text (sub1 i))))))
    i))
(define (piece->json p)
  (match-define (list id start text b) p)
  (list id (hasheq 'role "textRun" 'actions 0 'childActions 0 'flags 0
                   'properties (let ([h (hasheq 'value text
                                                'characterLengths (for/list ([c (in-string text)]) (char-utf-8-length c))
                                                'wordStarts (word-starts text))])
                                 (if (rect-empty? b) h (hash-set h 'bounds (rect->json b)))))))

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

(define (node->json n window? [window-name #f] [pieces '()])
  (define states (accessibility-node-states n))
  (define b (accessibility-node-bounds n))
  (define extras (accessibility-node-extras n))
  (define (extra k) (let ([x (assq k extras)]) (and x (cdr x))))
  (define v (accessibility-node-value n))
  (define (number-extra k) (let ([n (extra k)]) (and n (exact->inexact n))))
  (define name (or (accessibility-node-name n) (and window? window-name)))
  (define text-label? (and (not window?) (eq? (accessibility-node-role n) 'label)))
  (define props
    (for/fold ([h (hasheq 'children (append (accessibility-node-children n) (map car pieces)))])
              ([kv (in-list
                    (list* (cons 'label (and (not text-label?) name))
                          (cons 'value (cond [(string? v) v] [(assq 'value-text extras) => cdr] [else (and text-label? name)]))
                          (cons 'numericValue (if (real? v) (exact->inexact v) (number-extra 'number)))
                          (cons 'minNumericValue (number-extra 'min)) (cons 'maxNumericValue (number-extra 'max)) (cons 'numericValueStep (number-extra 'step))
                          (cons 'orientation (cond [(not (real? v)) #f] [(memq 'vertical states) "vertical"] [(memq 'horizontal states) "horizontal"] [else #f]))
                          (cons 'toggled (cond [(memq 'checked states) "true"]
                                               [(memq 'checkbox-role states) "false"] [else #f]))
                          (cons 'selected (and (memq 'selected states) #t))
                          (cons 'expanded (cond [(memq 'expanded states) #t] [(memq 'collapsed states) 'false] [else #f]))
                          (cons 'invalid (and (memq 'invalid states) "true"))
                          (cons 'description (extra 'description))
                          (cons 'level (extra 'level))
                          (cons 'positionInSet (extra 'position))
                          (cons 'sizeOfSet (extra 'set-size))
                          (cons 'keyboardShortcut (extra 'shortcut))
                          (cons 'rowCount (extra 'row-count))
                          (cons 'columnCount (extra 'column-count))
                          (cons 'rowIndex (extra 'row-index))
                          (cons 'columnIndex (extra 'column-index))
                          (cons 'description (let ([x (assq 'description extras)]) (and x (cdr x))))
                          (cons 'sortDirection (cond [(memq 'sorted-ascending states) "ascending"]
                                                     [(memq 'sorted-descending states) "descending"]
                                                     [else #f]))
                          (cons 'textSelection
                                (and (pair? pieces)
                                     (let ([c (accessibility-node-content n)])
                                       (hasheq 'anchor (position->json pieces (text-content-anchor c))
                                               'focus (position->json pieces (text-content-caret c))))))
                          (cons 'bounds (and (not (rect-empty? b)) (rect->json b)))
                          (relation-props n)))]
                    #:when (cdr kv))
      (hash-set h (car kv) (if (eq? (cdr kv) 'false) #f (cdr kv)))))
  (define role
    (cond [window? "window"]
          [(and (eq? (accessibility-node-role n) 'text-input) (memq 'multiline states)) "multilineTextInput"]
          [(and (eq? (accessibility-node-role n) 'text-input) (memq 'protected states)) "passwordInput"]
          [else (role->accesskit (accessibility-node-role n))]))
  ;; a check box with no 'checked state is unchecked, not "no toggle"
  ;; so is a switch and a radio button
  (define props* (if (and (member role '("checkBox" "switch" "radioButton")) (not (hash-ref props 'toggled #f))) (hash-set props 'toggled "false") props))
  (list (accessibility-node-id n)
        (hasheq 'role role 'childActions 0
                'actions (action-bits (if (memq (accessibility-node-role n) keyed-views)
                                          (remq 'select (accessibility-node-actions n))
                                          (accessibility-node-actions n)))
                'flags (flag-bits states) 'properties props*)))

(define (update->json u [full? #f] #:window-name [window-name #f] #:announcer [slot 0])
  (define root (accessibility-update-root u))
  (define said (accessibility-update-announcements u))
  (hasheq 'nodes (append
                  (append*
                   (for/list ([n (in-list (accessibility-update-nodes u))])
                     (define window? (= (accessibility-node-id n) root))
                     (define pieces (if (accessibility-node-content n) (text-pieces n) '()))
                     (define json (node->json n window? window-name pieces))
                     (cons (if window? (with-announcers json) json) (map piece->json pieces))))
                  (if (or full? (pair? said)) (announcer-nodes said slot) '()))
          'tree (and full? (hasheq 'root root 'toolkitName "Rally" 'toolkitVersion 'null))
          'treeId "00000000-0000-0000-0000-000000000000"
          'focus (or (accessibility-update-focus u) root)))

;; What live nodes say is told one way on every system, Rally's (accessibility-update-announcements):
;; AccessKit's adapters announce a live node only when its name changes, so a changed value would be
;; silent (#168). The window has two nodes of its own for it; each announcement goes to the other one,
;; so the same words said twice are two announcements. No node of Rally's tree is marked live.
(define announcer-ids (list (- run-id-step 2) (- run-id-step 1)))
(define (with-announcers node)
  (define json (cadr node))
  (define props (hash-ref json 'properties))
  (list (car node) (hash-set json 'properties (hash-set props 'children (append (hash-ref props 'children) announcer-ids)))))
(define (announcer-nodes said slot)
  (define words (string-join (map cdr said) "; "))
  (define level (if (assq 'assertive said) "assertive" "polite"))
  (for/list ([id (in-list announcer-ids)] [i (in-naturals)])
    (define speaks? (and (pair? said) (= i slot)))
    (list id (hasheq 'role "label" 'childActions 0 'actions 0 'flags 0
                     'properties (if speaks?
                                     (hasheq 'children '() 'value words 'live level)
                                     (hasheq 'children '()))))))

;; An action's argument as Rally's actions take it: a string, a number, or for set-selection a pair of
;; the anchor and the caret, in the element's own text. starts: where that text's runs start, or #f.
(define (action-argument js starts)
  (define (position p)
    (define k (run-id->index (hash-ref p 'node)))
    (and starts (< -1 k (length starts)) (+ (list-ref starts k) (hash-ref p 'characterIndex))))
  (match (hash-ref js 'data #f)
    [(hash-table ['setTextSelection (hash-table ['anchor a] ['focus f])])
     (define from (position a)) (define to (position f))
     (and from to (cons from to))]
    [(hash-table ['value v]) v]
    [(hash-table ['numericValue v]) v]
    [_ #f]))

;; ---- the adapter ------------------------------------------------------------------------------------
(struct ak ([ptr #:mutable]))

(define (make-accesskit-adapter post-action! #:toolkit [toolkit "Rally"] #:window-name [window-name (lambda () #f)]
                                #:hwnd [hwnd #f] #:wake-message [wake-message 0])
  (define p (if hwnd (ak-new-window toolkit "0.7.1" hwnd wake-message) (ak-new toolkit "0.7.1")))
  (define a (ak p))
  (define first? #t)
  (define starts (make-hasheqv))   ; a text node's id -> where each of its runs starts
  (define slot 0)                  ; the announcer node that speaks next
  (define (adapter u)
    (when (ak-ptr a) (adapter* u)))
  (define (adapter* u)
    (define js (update->json u first? #:window-name (window-name) #:announcer slot))
    (when (pair? (accessibility-update-announcements u)) (set! slot (- 1 slot)))
    (set! first? #f)
    (define status (ak-update p (jsexpr->string (if (hash-ref js 'tree #f) js (hash-remove js 'tree)) #:null 'null)))
    (unless (zero? status) (log-error "rally: AccessKit refused a tree update (~a); assistive technology sees the last one" status))
    (for ([n (in-list (accessibility-update-nodes u))])
      (hash-set! starts (accessibility-node-id n)
                 (and (accessibility-node-content n) (map cadr (text-pieces n)))))
    (for ([id (in-list (accessibility-update-removed u))]) (hash-remove! starts id)))
  (define fd (ak-fd p))
  (define evt (if (>= fd 0) (unsafe-fd->evt fd 'read) never-evt))
  (define (pump!)
    (let loop ()
      (define s (and (ak-ptr a) (ak-take p)))
      (when s
        (define js (string->jsexpr (cast s _pointer _string/utf-8)))
        (ak-free-string s)
        (define action (string->symbol (hash-ref js 'action)))
        (define rally (case action
                        [(click) 'press] [(focus) 'focus] [(expand) 'expand] [(collapse) 'collapse]
                        [(setValue) 'set-value] [(showContextMenu) 'show-menu]
                        [(increment) 'increment] [(decrement) 'decrement]
                        [(setTextSelection) 'set-selection] [(replaceSelectedText) 'replace-selection] [else #f]))
        (define target (hash-ref js 'targetNode))
        (when rally (post-action! target rally (action-argument js (hash-ref starts target #f))))
        (loop))))
  (values adapter evt pump! a))

(define (accesskit-set-window-focused! a on?) (when (and (ak? a) (ak-ptr a)) (ak-focused (ak-ptr a) (if on? 1 0))) (void))
(define (accesskit-close! a)
  (when (and (ak? a) (ak-ptr a) ak-free)
    (ak-free (ak-ptr a))
    (set-ak-ptr! a #f))
  (void))
