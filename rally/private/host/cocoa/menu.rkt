#lang racket/base
;; The application's menu bar on macOS (layer 3), from menu-bar.rkt's data. macOS has one menu bar
;; for the application; its first menu is the application menu (Hide, Quit), made once. Every call to
;; set-menu-bar! updates the NSMenu in place: a menu or command already at a position keeps its
;; NSMenuItem and only has its title, shortcut, enabled state and check mark set; only a position
;; whose kind changed (a command became a separator) or that is new or gone allocates or frees an
;; item. So an application that relabels or disables its commands every keystroke allocates nothing.
;; A submenu (submenu) is an item with an NSMenu of its own, kept and updated the same way, to any
;; depth. One that is not enabled is greyed, and its commands are disabled with it, so that their key
;; equivalents do not run.
;; A chosen command's action is handed to on-action (the backend queues it for the driver). Its
;; shortcut is the item's key equivalent, which AppKit matches before the key reaches the window; it has room for one, so windows/window.rkt hears a command's others.
;; A sequence of keys can't be a key equivalent: a command that has nothing else shows it behind its title.
;;
;;   (set-menu-bar! mb on-action)    on-action: (thunk -> any), called in atomic mode
;;   (set-application-commands! settings about on-command)    the application's own menu begins with those of them that are commands
;;       and not #f; on-command: (command -> any), called in atomic mode
;;   (set-outside-menu! items on-command) -> the NSMenu outside the bar, the tray's, brought in line with items; on-command as on-action
;;   (icon-image name)           the icon as an NSImage
;;   (menu-bar-items)            every NSMenuItem the bar holds, in order (tests: identity, count)
;;   (menu-item-icon title)      the icon's name that the first command so titled shows, or #f (tests)
;;   (menu-item-state title)     (list enabled? checked? key-equivalent) of the first command so titled
;;       with #:open? #t, as while its menu is open
;;   (perform-menu-command! title)  run that command's action as a click would (tests)
;;
;; An icon is an NSImage made once for each name: a template, so AppKit draws it in the menu's own colours, greyed and
;; highlighted with the title.
;;
;; An editing command (action.rkt's #:edit) with nothing to do is grey only while its menu is open. AppKit gives a
;; disabled item's key equivalent to nobody, and what there is to do is known a frame late: Command-A and
;; Command-C pressed quickly must both arrive.
(require ffi/unsafe racket/list "ffi.rkt" "app.rkt" "../../mechanisms/menu-bar.rkt" (only-in "../../base/words.rkt" word) (only-in "../../tree/action.rkt" action? action-edit off-because-why)
         (only-in "../../drawing/icon.rkt" draw-icon!) (only-in "../../drawing/gfx.rkt" render-picture write-picture))
(define on-action void)
(provide set-menu-bar! set-application-commands! set-outside-menu! icon-image menu-bar-items menu-item-state menu-item-icon perform-menu-command!)

(import-class NSObject NSMenu NSMenuItem NSProcessInfo NSImage NSData)

(define actions (make-hasheqv)) ; tag -> thunk
(define grey (make-hasheqv))    ; tag -> #t: an editing command with nothing to do
(define open-menus '())         ; the NSMenus that are open: a menu and the submenus open from it
(define (menu-open? menu) (for/or ([m (in-list open-menus)]) (ptr-equal? m menu)))
;; menu's own items; a submenu's are shown when it opens in its turn
(define (show-grey! menu)
  (define open? (menu-open? menu))
  (for ([j (in-range (tell #:type _NSInteger menu numberOfItems))])
    (define it (tell menu itemAtIndex: #:type _NSInteger j))
    (when (hash-ref grey (tell #:type _NSInteger it tag) #f)
      (tellv it setEnabled: #:type _BOOL (not open?)))))
(define-callback-class RallyMenuTarget NSObject
  []
  [-a _void (menuWillOpen: [_id menu]) (guarded (void) (unless (menu-open? menu) (set! open-menus (cons menu open-menus))) (show-grey! menu))]
  [-a _void (menuDidClose: [_id menu]) (guarded (void)
                                               (set! open-menus (filter (lambda (m) (not (ptr-equal? m menu))) open-menus))
                                               (show-grey! menu))]
  [-a _void (rallyMenuAction: [_id item])
      (guarded (void)
        (define tag (tell #:type _NSInteger item tag))
        (define f (hash-ref actions tag #f))
        (define c (hash-ref application-commands tag #f))
        (cond [(hash-ref outside-actions tag #f) => on-outside-action] [f (on-action f)] [c (on-application-command c)]))])
(define application-commands (hasheqv))   ; tag -> command; the tags are negative, a bar's are not
(define on-application-command void)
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
      (tellv app-menu setAutoenablesItems: #:type _BOOL #f)
      (define name (or (tell #:type _NSString (tell NSProcessInfo processInfo) processName) "Racket"))
      (define (add title sel key)
        (define it (tell (tell NSMenuItem alloc) initWithTitle: #:type _NSString title
                         action: #:type _SEL sel keyEquivalent: #:type _NSString key))
        (tellv app-menu addItem: it)
        (tellv it release))
      (add (word 'hide name) (selector hide:) "h")
      (add (word 'quit name) (selector terminate:) "q")
      (tellv app-item setSubmenu: app-menu)
      (tellv app-menu release)
      (tellv app setMainMenu: main-menu))))

;; They change seldom, so the items are made anew each time: About first, then Settings, each in a group of its own.
(define application-items 0)               ; how many there are, separators and all
(define (set-application-commands! settings about on-command)
  (with-autorelease
    (ensure-main-menu!)
    (define menu (tell (tell main-menu itemAtIndex: #:type _NSInteger 0) submenu))
    (for ([_ (in-range application-items)]) (tellv menu removeItemAtIndex: #:type _NSInteger 0))
    (set! on-application-command on-command)
    (set! application-commands (hasheqv))
    (define commands (filter values (list about settings)))
    (for ([c (in-list commands)] [i (in-naturals)])
      (define tag (- -1 i))
      (define it (new-item c (lambda () tag) #f))
      (hash-remove! actions tag)
      (set! application-commands (hash-set application-commands tag c))
      (tellv menu insertItem: it atIndex: #:type _NSInteger (* 2 i))
      (tellv menu insertItem: (tell NSMenuItem separatorItem) atIndex: #:type _NSInteger (add1 (* 2 i))))
    (set! application-items (* 2 (length commands)))))

;; Its tags are below the application menu's, and its actions in a table of their own, which a new menu bar does not clear.
(define outside-menu #f)
(define outside-actions (hasheqv))
(define on-outside-action void)
(define (set-outside-menu! items on-command)
  (with-autorelease
    (unless outside-menu
      (set! outside-menu (tell (tell NSMenu alloc) init))
      (tellv outside-menu setAutoenablesItems: #:type _BOOL #f))
    (define first-tag -1000)
    (define tag first-tag)
    (update-menu! outside-menu items (lambda () (set! tag (sub1 tag)) tag) #f)
    (set! on-outside-action on-command)
    (set! outside-actions
          (for/hasheqv ([t (in-range (sub1 first-tag) (sub1 tag) -1)])
            (define f (hash-ref actions t))
            (hash-remove! actions t)
            (hash-remove! grey t)
            (values t f)))
    outside-menu))

;; ---- icons ----------------------------------------------------------------------------------------

(define icon-points 16)
(define icon-images (make-hasheq))   ; name -> NSImage, ours for good
(define (icon-image name)
  (hash-ref! icon-images name
             (lambda ()
               (define pixels (* 2 icon-points))       ; for a Retina display; halved on another
               (define rtl? (= 1 (tell #:type _NSInteger app userInterfaceLayoutDirection)))
               (define png (write-picture (render-picture pixels pixels (lambda (g) (draw-icon! g name 0 0 pixels "black" #:direction (if rtl? 'rtl 'ltr))))))
               (define data (tell NSData dataWithBytes: #:type _bytes png length: #:type _NSUInteger (bytes-length png)))
               (define image (tell (tell NSImage alloc) initWithData: data))
               (tellv image setSize: #:type _NSSize (make-NSSize (* 1.0 icon-points) (* 1.0 icon-points)))
               (tellv image setTemplate: #:type _BOOL #t)
               image)))
(define (same-object? a b) (if (and a b) (ptr-equal? a b) (eq? a b)))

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

(define (command-title c)
  (define label (menu-label-text (menu-command*-label c)))   ; macOS has no mnemonics
  (define keys (menu-command-shortcut c))
  (if (and keys (not (menu-command-single-key c))) (string-append label " [" (shortcut->string keys #:os 'macosx) "]") label))
(define (command-item? it) (not (tell #:type _BOOL it isSeparatorItem)))
;; what a position holds now, and what it is to hold
(define (item-kind it)
  (cond [(tell #:type _BOOL it isSeparatorItem) 'separator] [(tell it submenu) 'submenu] [else 'command]))
(define (kind-of c) (cond [(menu-separator? c) 'separator] [(submenu*? c) 'submenu] [else 'command]))

;; Sets an existing command item to show c, touching only what differs. off?: it is inside a submenu that
;; is not enabled.
(define (update-command! it c tag off?)
  (define a (menu-command*-action c))
  (define grey? (and (action? a) (action-edit a) (not (menu-command*-enabled? c))))
  (if grey? (hash-set! grey tag #t) (hash-remove! grey tag))
  (define label (command-title c))
  (unless (equal? (tell #:type _NSString it title) label) (tellv it setTitle: #:type _NSString label))
  (define-values (key mask) (key-equivalent (menu-command-single-key c)))
  (unless (equal? (tell #:type _NSString it keyEquivalent) key) (tellv it setKeyEquivalent: #:type _NSString key))
  (unless (= (tell #:type _NSUInteger it keyEquivalentModifierMask) mask)
    (tellv it setKeyEquivalentModifierMask: #:type _NSUInteger mask))
  (define on? (and (not off?)
                   (or (menu-command*-enabled? c)
                       (and grey? (not (let ([m (tell it menu)]) (and m (menu-open? m))))))))
  (unless (eq? (tell #:type _BOOL it isEnabled) on?) (tellv it setEnabled: #:type _BOOL on?))
  (set-reason! it c)
  (define st (if (menu-command*-checked? c) 1 0))
  (unless (= (tell #:type _NSInteger it state) st) (tellv it setState: #:type _NSInteger st))
  (define image (and (menu-command*-icon c) (icon-image (menu-command*-icon c))))
  (unless (same-object? (tell it image) image) (tellv it setImage: image))
  (unless (= (tell #:type _NSInteger it tag) tag) (tellv it setTag: #:type _NSInteger tag))
  (hash-set! actions tag (menu-command*-action c)))

;; Why it is off, as its tooltip, which is all that the system's menu has a place for: it shows it to a resting pointer and gives it to VoiceOver as
;; the item's help. The step that would allow it is offered where the application shows the command itself.
(define (set-reason! it c)
  (define why (let ([off (menu-entry-off-because c)]) (and off (off-because-why off))))
  (define now (tell it toolTip))
  (unless (equal? why (and now (tell #:type _NSString it toolTip))) (if why (tellv it setToolTip: #:type _NSString why) (tellv it setToolTip: #:type _id #f))))

;; Sets an existing submenu item to show c, its own menu's items in place.
(define (update-submenu! it c next-tag! off?)
  (define label (menu-label-text (submenu*-label c)))
  (define sub (tell it submenu))
  (unless (equal? (tell #:type _NSString it title) label)
    (tellv it setTitle: #:type _NSString label)
    (tellv sub setTitle: #:type _NSString label))
  (define on? (and (not off?) (submenu*-enabled? c)))
  (unless (eq? (tell #:type _BOOL it isEnabled) on?) (tellv it setEnabled: #:type _BOOL on?))
  (set-reason! it c)
  (update-menu! sub (submenu*-items c) next-tag! (not on?)))

(define (new-item c next-tag! off?)
  (case (kind-of c)
    [(separator) (tell NSMenuItem separatorItem)]
    [(submenu)
     (define label (menu-label-text (submenu*-label c)))
     (define it (tell (tell NSMenuItem alloc) init))
     (tellv it setTitle: #:type _NSString label)
     (define sub (tell (tell NSMenu alloc) initWithTitle: #:type _NSString label))
     (tellv sub setAutoenablesItems: #:type _BOOL #f)
     (tellv sub setDelegate: target)   ; as a menu of the bar: its editing commands grey while it is open
     (tellv it setSubmenu: sub)
     (tellv sub release)   ; the item holds it
     (update-submenu! it c next-tag! off?)
     (tellv it autorelease)
     it]
    [else
     (define it (tell (tell NSMenuItem alloc) initWithTitle: #:type _NSString (command-title c)
                      action: #:type _SEL (selector rallyMenuAction:) keyEquivalent: #:type _NSString ""))
     (tellv it setTarget: target)
     (update-command! it c (next-tag!) off?)
     (tellv it autorelease)
     it]))

;; ---- one menu ---------------------------------------------------------------------------------------

;; Brings sub's items in line with items, in place where the kind at a position is unchanged. next-tag!
;; gives each command a tag of its own, across the whole bar; off?: sub is inside a submenu that is not
;; enabled.
(define (update-menu! sub items next-tag! off?)
  (for ([c (in-list items)] [j (in-naturals)])
    (define n (tell #:type _NSInteger sub numberOfItems))
    (define it (and (< j n) (tell sub itemAtIndex: #:type _NSInteger j)))
    (cond
      [(and it (eq? (item-kind it) (kind-of c)))
       (case (kind-of c)
         [(command) (update-command! it c (next-tag!) off?)]
         [(submenu) (update-submenu! it c next-tag! off?)]
         [else (void)])]
      [else
       ;; removing an item with a submenu frees that menu and its items with it
       (when it (tellv sub removeItemAtIndex: #:type _NSInteger j))
       (tellv sub insertItem: (new-item c next-tag! off?) atIndex: #:type _NSInteger j)]))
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
    ;; a command's tag is its place in the whole bar, counted through the submenus
    (define tag 0)
    (define (next-tag!) (set! tag (add1 tag)) tag)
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
      (update-menu! sub (bar-menu*-items m) next-tag! #f))
    ;; menus that are gone
    (for ([slot (in-list (drop shown (min (length shown) (length menus))))])
      (tellv main-menu removeItem: (mcar slot))
      (release (mcar slot)) (release (mcdr slot)))
    (set! shown (take shown (min (length shown) (length menus))))
    (void)))

;; every item of menu, each submenu's own after it
(define (items-in menu)
  (for*/list ([j (in-range (tell #:type _NSInteger menu numberOfItems))]
              [it (in-value (tell menu itemAtIndex: #:type _NSInteger j))]
              [each (in-list (cons it (let ([sub (tell it submenu)]) (if sub (items-in sub) '()))))])
    each))
(define (all-items)
  (for*/list ([slot (in-list shown)]
              [it (in-list (cons (mcar slot) (items-in (mcdr slot))))])
    it))
(define (menu-bar-items) (all-items))

(define (find-command title)
  (for/first ([it (in-list (all-items))]
              #:when (and (command-item? it) (equal? (tell #:type _NSString it title) title)
                          (not (tell it submenu))))
    it))
(define (menu-item-icon title)
  (define it (find-command title))
  (define image (and it (tell it image)))
  (and image (for/first ([(name i) (in-hash icon-images)] #:when (ptr-equal? i image)) name)))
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
