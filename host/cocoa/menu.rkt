#lang racket/base
;; The application's menu bar on macOS (layer 3), from menu-bar.rkt's data. macOS has one menu bar
;; for the application; its first menu is the application menu (Hide, Quit), made once. Every call to
;; set-menu-bar! updates the NSMenu in place: a menu or command already at a position keeps its
;; NSMenuItem and only has its title, shortcut, enabled state and check mark set; only a position
;; whose kind changed (a command became a separator) or that is new or gone allocates or frees an
;; item. So an application that relabels or disables its commands every keystroke allocates nothing.
;; A chosen command's action is handed to on-action (the backend queues it for the driver). Its
;; shortcut is the item's key equivalent, which AppKit matches before the key reaches the window.
;;
;;   (set-menu-bar! mb on-action)    on-action: (thunk -> any), called in atomic mode
;;   (menu-bar-items)            every NSMenuItem the bar holds, in order (tests: identity, count)
;;   (menu-item-state title)     (list enabled? checked? key-equivalent) of the first command so titled
;;       with #:open? #t, as while its menu is open
;;   (perform-menu-command! title)  run that command's action as a click would (tests)
;;
;; An editing command (action.rkt's #:edit) with nothing to do is grey only while its menu is open. AppKit gives a
;; disabled item's key equivalent to nobody, and what there is to do is known a frame late: Command-A and
;; Command-C pressed quickly must both arrive.
(require ffi/unsafe racket/list "ffi.rkt" "app.rkt" "../../menu-bar.rkt" (only-in "../../action.rkt" action? action-edit))
(define on-action void)
(provide set-menu-bar! menu-bar-items menu-item-state perform-menu-command!)

(import-class NSObject NSMenu NSMenuItem NSProcessInfo)

(define actions (make-hasheqv)) ; tag -> thunk
(define grey (make-hasheqv))    ; tag -> #t: an editing command with nothing to do
(define open-menu #f)           ; the NSMenu that is open
(define (show-grey! menu)
  (for ([j (in-range (tell #:type _NSInteger menu numberOfItems))])
    (define it (tell menu itemAtIndex: #:type _NSInteger j))
    (when (hash-ref grey (tell #:type _NSInteger it tag) #f)
      (tellv it setEnabled: #:type _BOOL (not open-menu)))))
(define-callback-class RallyMenuTarget NSObject
  []
  [-a _void (menuWillOpen: [_id menu]) (guarded (void) (set! open-menu menu) (show-grey! menu))]
  [-a _void (menuDidClose: [_id menu]) (guarded (void) (set! open-menu #f) (show-grey! menu))]
  [-a _void (rallyMenuAction: [_id item])
      (guarded (void)
        (define f (hash-ref actions (tell #:type _NSInteger item tag) #f))
        (when f (on-action f)))])
(define target (tell (tell RallyMenuTarget alloc) init))

(define main-menu #f)
;; per menu: (mcons NSMenuItem-in-the-bar submenu); the bar's own items follow the application menu
(define shown '())

(define (ensure-main-menu!)
  (unless main-menu
    (with-autorelease
      (set! main-menu (tell (tell NSMenu alloc) init))
      (define app-item (tell (tell NSMenuItem alloc) init))
      (tellv main-menu addItem: app-item)
      (tellv app-item release)
      (define app-menu (tell (tell NSMenu alloc) init))
      (define name (or (tell #:type _NSString (tell NSProcessInfo processInfo) processName) "Racket"))
      (define (add title sel key)
        (define it (tell (tell NSMenuItem alloc) initWithTitle: #:type _NSString title
                         action: #:type _SEL sel keyEquivalent: #:type _NSString key))
        (tellv app-menu addItem: it)
        (tellv it release))
      (add (string-append "Hide " name) (selector hide:) "h")
      (add (string-append "Quit " name) (selector terminate:) "q")
      (tellv app-item setSubmenu: app-menu)
      (tellv app-menu release)
      (tellv app setMainMenu: main-menu))))

;; ---- one command ----------------------------------------------------------------------------------

(define mask-bits (hasheq 'shift (arithmetic-shift 1 17) 'control (arithmetic-shift 1 18)
                          'alt (arithmetic-shift 1 19) 'meta (arithmetic-shift 1 20)))
(define named-key-chars (hasheq 'enter "\r" 'tab "\t" 'escape "\e" 'backspace "\b" 'delete "\u7F"
                                'left "\uF702" 'right "\uF703" 'up "\uF700" 'down "\uF701"
                                'home "\uF729" 'end "\uF72B" 'page-up "\uF72C" 'page-down "\uF72D"))
(define (key-equivalent s)
  (if s
      (let ([k (shortcut-key s)])
        (values (if (char? k) (string (char-downcase k)) (hash-ref named-key-chars k ""))
                (for/sum ([m (in-list (shortcut-mods s))]) (hash-ref mask-bits m 0))))
      (values "" 0)))

(define (command-item? it) (not (tell #:type _BOOL it isSeparatorItem)))

;; Sets an existing command item to show c, touching only what differs.
(define (update-command! it c tag)
  (define a (menu-command*-action c))
  (define grey? (and (action? a) (action-edit a) (not (menu-command*-enabled? c))))
  (if grey? (hash-set! grey tag #t) (hash-remove! grey tag))
  (define label (menu-label-text (menu-command*-label c)))   ; macOS has no mnemonics
  (unless (equal? (tell #:type _NSString it title) label) (tellv it setTitle: #:type _NSString label))
  (define-values (key mask) (key-equivalent (menu-command*-shortcut c)))
  (unless (equal? (tell #:type _NSString it keyEquivalent) key) (tellv it setKeyEquivalent: #:type _NSString key))
  (unless (= (tell #:type _NSUInteger it keyEquivalentModifierMask) mask)
    (tellv it setKeyEquivalentModifierMask: #:type _NSUInteger mask))
  (define on? (or (menu-command*-enabled? c)
                  (and grey? (not (and open-menu (let ([m (tell it menu)]) (and m (ptr-equal? open-menu m))))))))
  (unless (eq? (tell #:type _BOOL it isEnabled) on?) (tellv it setEnabled: #:type _BOOL on?))
  (define st (if (menu-command*-checked? c) 1 0))
  (unless (= (tell #:type _NSInteger it state) st) (tellv it setState: #:type _NSInteger st))
  (unless (= (tell #:type _NSInteger it tag) tag) (tellv it setTag: #:type _NSInteger tag))
  (hash-set! actions tag (menu-command*-action c)))

(define (new-item c tag)
  (cond
    [(menu-separator? c) (tell NSMenuItem separatorItem)]
    [else
     (define it (tell (tell NSMenuItem alloc) initWithTitle: #:type _NSString (menu-label-text (menu-command*-label c))
                      action: #:type _SEL (selector rallyMenuAction:) keyEquivalent: #:type _NSString ""))
     (tellv it setTarget: target)
     (update-command! it c tag)
     (tellv it autorelease)
     it]))

;; ---- one menu ---------------------------------------------------------------------------------------

;; Brings submenu's items in line with items, in place where the kind at a position is unchanged.
(define (update-menu! sub items base-tag)
  (for ([c (in-list items)] [j (in-naturals)])
    (define tag (+ base-tag j))
    (define n (tell #:type _NSInteger sub numberOfItems))
    (define it (and (< j n) (tell sub itemAtIndex: #:type _NSInteger j)))
    (cond
      [(and it (menu-separator? c) (not (command-item? it))) (void)]
      [(and it (not (menu-separator? c)) (command-item? it)) (update-command! it c tag)]
      [else
       (when it (tellv sub removeItemAtIndex: #:type _NSInteger j))
       (tellv sub insertItem: (new-item c tag) atIndex: #:type _NSInteger j)]))
  (let loop ()
    (define n (tell #:type _NSInteger sub numberOfItems))
    (when (> n (length items))
      (tellv sub removeItemAtIndex: #:type _NSInteger (sub1 n))
      (loop))))

(define (set-menu-bar! mb handler)
  (set! on-action handler)
  (with-autorelease
    (ensure-main-menu!)
    (define menus (menu-bar*-menus mb))
    (hash-clear! actions)
    (hash-clear! grey)
    (for ([m (in-list menus)] [i (in-naturals)])
      (define label (menu-label-text (bar-menu*-label m)))
      (define slot (and (< i (length shown)) (list-ref shown i)))
      (define-values (bar-item sub)
        (cond
          [slot (values (mcar slot) (mcdr slot))]
          [else
           (define it (tell (tell NSMenuItem alloc) init))
           (define sub (tell (tell NSMenu alloc) initWithTitle: #:type _NSString label))
           (tellv sub setAutoenablesItems: #:type _BOOL #f)
           (tellv sub setDelegate: target)
           (tellv it setSubmenu: sub)
           (tellv main-menu addItem: it)
           (set! shown (append shown (list (mcons it sub))))
           (values it sub)]))
      (unless (equal? (tell #:type _NSString sub title) label)
        (tellv sub setTitle: #:type _NSString label)
        (tellv bar-item setTitle: #:type _NSString label))
      (update-menu! sub (bar-menu*-items m) (* 1000 (add1 i))))
    ;; menus that are gone
    (for ([slot (in-list (drop shown (min (length shown) (length menus))))])
      (tellv main-menu removeItem: (mcar slot))
      (release (mcar slot)) (release (mcdr slot)))
    (set! shown (take shown (min (length shown) (length menus))))
    (void)))

(define (all-items)
  (for*/list ([slot (in-list shown)]
              [it (in-list (cons (mcar slot)
                                 (for/list ([j (in-range (tell #:type _NSInteger (mcdr slot) numberOfItems))])
                                   (tell (mcdr slot) itemAtIndex: #:type _NSInteger j))))])
    it))
(define (menu-bar-items) (all-items))

(define (find-command title)
  (for/first ([it (in-list (all-items))]
              #:when (and (command-item? it) (equal? (tell #:type _NSString it title) title)
                          (not (tell it submenu))))
    it))
(define (menu-item-state title #:open? [open? #f])
  (define it (find-command title))
  (when (and it open?) (tellv target menuWillOpen: (tell it menu)))
  (begin0
    (and it (list (tell #:type _BOOL it isEnabled) (= 1 (tell #:type _NSInteger it state))
                  (tell #:type _NSString it keyEquivalent)))
    (when (and it open?) (tellv target menuDidClose: (tell it menu)))))
(define (perform-menu-command! title)
  (define it (find-command title))
  (when it
    (define sub (tell it menu))
    (tellv sub performActionForItemAtIndex: #:type _NSInteger (tell #:type _NSInteger sub indexOfItem: it))))
