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
;;   (update->json u [full? #f])   the TreeUpdate as a jsexpr (for tests)
;;   (accesskit-set-window-focused! a on?)
;;
;; The window node: the root's node becomes AccessKit's window; its bounds are in surface
;; coordinates (points), which AccessKit takes as the window's client coordinates.
(require racket/contract/base racket/list racket/runtime-path json
         (rename-in ffi/unsafe [-> f:->]) ffi/unsafe/port
         "../../geom.rkt" "../../accessibility.rkt" "../../accessibility-bridge.rkt")
(provide
 (contract-out
  [accesskit-available? (-> (or/c #t string?))]
  [make-accesskit-adapter (->* ((-> exact-integer? symbol? any/c any))
                               (#:toolkit string? #:window-name (-> (or/c #f string?))
                                #:hwnd (or/c #f cpointer?) #:wake-message exact-nonnegative-integer?)
                               (values procedure? evt? (-> void?) any/c))]
  [accesskit-close! (-> any/c void?)]
  [accesskit-set-window-focused! (-> any/c boolean? void?)]
  [update->json (->* (accessibility-update?) (boolean? #:window-name (or/c #f string?)) jsexpr?)]
  [role->accesskit (-> symbol? string?)]))

;; ---- the library ------------------------------------------------------------------------------------
(define-runtime-path lib-dir "../../native/rally-accesskit/target/release")
(define lib
  (with-handlers ([exn:fail? (lambda (e) #f)])
    ;; cargo names a Windows DLL without the lib prefix
    (ffi-lib (or (getenv "RALLY_ACCESSKIT_LIB")
                 (build-path lib-dir (if (eq? (system-type 'os) 'windows) "rally_accesskit" "librally_accesskit"))))))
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
  (cond [(not lib) "librally_accesskit is not built (cargo build --release in native/rally-accesskit)"]
        [(eq? (system-type 'os) 'windows) #t]
        [(not (getenv "DBUS_SESSION_BUS_ADDRESS")) "no D-Bus session bus, so no AT-SPI"]
        [else #t]))

;; ---- Rally -> AccessKit ---------------------------------------------------------------------------
(define roles
  (hasheq 'button "button" 'toggle-button "button" 'checkbox "checkBox" 'text-input "textInput"
          'label "label" 'image "image" 'list "list" 'list-box "listBox" 'list-item "listItem"
          'tree "tree" 'tree-item "treeItem" 'row "row" 'menu "menu" 'menu-item "menuItem" 'menu-bar "menuBar"
          'menu-item-checkbox "menuItemCheckBox"
          'tab-list "tabList" 'tab "tab" 'toolbar "toolbar" 'separator "splitter" 'splitter "splitter"
          'scroll-area "scrollView" 'combo-box "comboBox" 'group "group" 'generic-container "genericContainer"
          'window "window" 'slider "slider" 'tooltip "tooltip"
          'grid "grid" 'cell "cell" 'column-header "columnHeader" 'row-header "rowHeader"))
(define (role->accesskit r) (hash-ref roles r "unknown"))

;; AccessKit's Action enum, in order: an action's bit is 1 << its position.
(define ak-actions '(click focus blur collapse expand customAction decrement increment hideTooltip
                     showTooltip replaceSelectedText scrollDown scrollLeft scrollRight scrollUp
                     scrollIntoView scrollToPoint setScrollOffset setTextSelection
                     setSequentialFocusNavigationStartingPoint setValue showContextMenu))
(define rally->ak (hasheq 'press 'click 'toggle 'click 'focus 'focus 'expand 'expand 'collapse 'collapse
                          'set-value 'setValue 'show-menu 'showContextMenu 'increment 'increment
                          'decrement 'decrement 'select 'click))
(define (action-bits names)
  (for/fold ([b 0]) ([n (in-list names)])
    (define a (hash-ref rally->ak n #f))
    (define i (and a (index-of ak-actions a)))
    (if i (bitwise-ior b (arithmetic-shift 1 i)) b)))
;; AccessKit's Flag enum: Disabled is bit 9, Busy 4, ReadOnly 8, Multiselectable 1.
(define (flag-bits states)
  (for/fold ([b 0]) ([s (in-list states)])
    (bitwise-ior b (case s [(disabled) 512] [(busy) 16] [(read-only) 256] [(multiselectable) 2] [else 0]))))

(define (node->json n window? [window-name #f])
  (define states (accessibility-node-states n))
  (define b (accessibility-node-bounds n))
  (define extras (accessibility-node-extras n))
  (define v (accessibility-node-value n))
  (define props
    (for/fold ([h (hasheq 'children (accessibility-node-children n))])
              ([kv (in-list
                    (list (cons 'label (or (accessibility-node-name n) (and window? window-name)))
                          (cons 'value (and (string? v) v))
                          (cons 'numericValue (and (real? v) (exact->inexact v)))
                          (cons 'toggled (cond [(memq 'checked states) "true"]
                                               [(memq 'checkbox-role states) "false"] [else #f]))
                          (cons 'selected (and (memq 'selected states) #t))
                          (cons 'expanded (cond [(memq 'expanded states) #t] [(memq 'collapsed states) 'false] [else #f]))
                          (cons 'level (let ([x (assq 'level extras)]) (and x (cdr x))))
                          (cons 'positionInSet (let ([x (assq 'position extras)]) (and x (cdr x))))
                          (cons 'sizeOfSet (let ([x (assq 'set-size extras)]) (and x (cdr x))))
                          (cons 'keyboardShortcut (let ([x (assq 'shortcut extras)]) (and x (cdr x))))
                          (cons 'rowCount (let ([x (assq 'row-count extras)]) (and x (cdr x))))
                          (cons 'columnCount (let ([x (assq 'column-count extras)]) (and x (cdr x))))
                          (cons 'rowIndex (let ([x (assq 'row-index extras)]) (and x (cdr x))))
                          (cons 'columnIndex (let ([x (assq 'column-index extras)]) (and x (cdr x))))
                          (cons 'bounds (and (not (rect-empty? b))
                                             (hasheq 'x0 (exact->inexact (rect-x b)) 'y0 (exact->inexact (rect-y b))
                                                     'x1 (exact->inexact (+ (rect-x b) (rect-w b)))
                                                     'y1 (exact->inexact (+ (rect-y b) (rect-h b))))))))]
                    #:when (cdr kv))
      (hash-set h (car kv) (if (eq? (cdr kv) 'false) #f (cdr kv)))))
  (define role (if window? "window" (role->accesskit (accessibility-node-role n))))
  ;; a check box with no 'checked state is unchecked, not "no toggle"
  (define props* (if (and (equal? role "checkBox") (not (hash-ref props 'toggled #f))) (hash-set props 'toggled "false") props))
  (list (accessibility-node-id n)
        (hasheq 'role role 'actions (action-bits (accessibility-node-actions n)) 'childActions 0
                'flags (flag-bits states) 'properties props*)))

(define (update->json u [full? #f] #:window-name [window-name #f])
  (define root (accessibility-update-root u))
  (hasheq 'nodes (for/list ([n (in-list (accessibility-update-nodes u))])
                   (node->json n (= (accessibility-node-id n) root) window-name))
          'tree (and full? (hasheq 'root root 'toolkitName "Rally" 'toolkitVersion 'null))
          'treeId "00000000-0000-0000-0000-000000000000"
          'focus (or (accessibility-update-focus u) root)))

;; ---- the adapter ------------------------------------------------------------------------------------
(struct ak ([ptr #:mutable]))

(define (make-accesskit-adapter post-action! #:toolkit [toolkit "Rally"] #:window-name [window-name (lambda () #f)]
                                #:hwnd [hwnd #f] #:wake-message [wake-message 0])
  (define p (if hwnd (ak-new-window toolkit "0.1" hwnd wake-message) (ak-new toolkit "0.1")))
  (define a (ak p))
  (define first? #t)
  (define (adapter u)
    (when (ak-ptr a) (adapter* u)))
  (define (adapter* u)
    (define js (update->json u first? #:window-name (window-name)))
    (set! first? #f)
    (ak-update p (jsexpr->string (if (hash-ref js 'tree #f) js (hash-remove js 'tree)) #:null 'null)))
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
                        [(increment) 'increment] [(decrement) 'decrement] [else #f]))
        (define data (hash-ref js 'data #f))
        (define arg (and (hash? data) (or (hash-ref data 'value #f) (hash-ref data 'numericValue #f))))
        (when rally (post-action! (hash-ref js 'targetNode) rally arg))
        (loop))))
  (values adapter evt pump! a))

(define (accesskit-set-window-focused! a on?) (when (and (ak? a) (ak-ptr a)) (ak-focused (ak-ptr a) (if on? 1 0))) (void))
(define (accesskit-close! a)
  (when (and (ak? a) (ak-ptr a) ak-free)
    (ak-free (ak-ptr a))
    (set-ak-ptr! a #f))
  (void))
