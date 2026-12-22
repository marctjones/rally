#lang racket/base
;; A Windows window's menu bar (layer 3), from menu-bar.rkt's data: a native HMENU, one per window
;; (Windows menus belong to a window). Each set-menu-bar! updates it in place, as the Cocoa host
;; does: a menu or command already at a position keeps its HMENU and item and only has its label,
;; shortcut text, enabled state and check mark set (SetMenuItemInfoW); only a menu whose shape
;; changed (a command became a separator, items came or went) has its items replaced. So an
;; application that relabels or disables its commands every keystroke allocates no USER handle,
;; and the popup menus a bar holds are destroyed with it (racket/gui leaked one per rebuild:
;; rackmac #704, #725).
;;
;; Icons: a bitmap with alpha for each name, greyed for a command that is off, in the menu's text colour. Each is made
;; once and kept, so there are at most two for an icon however often menus change.
;;
;; Shortcuts: Windows shows a command's first shortcut as text after a tab; the backend matches keys
;; against (menu-shortcut-action st mods key) before they reach Rally, as AppKit matches key
;; equivalents.
;;
;;   (make-menu-state) -> st
;;   (set-window-menu-bar! hwnd st mb)     mb: menu-bar.rkt's data or #f (no bar)
;;   (menu-command-action st id) -> thunk or #f       for WM_COMMAND
;;   (menu-shortcut-action st mods key) -> thunk or #f
;;   (destroy-window-menu-bar! hwnd st)    before the window is destroyed
;;   (menu-state-handles st) -> (listof HMENU)  the bar and its popups (tests)
;;   (choose-from-menu hwnd items x y) -> the command chosen from a menu opened there on the screen, or #f. Windows loops until it
;;       is closed; hwnd owns it and is brought to the front, or it would stay open after a click elsewhere
;;   (menu-item-icon st i j) -> the icon's name of menu i's item j, or #f (tests)
;;   (menu-item-text st i j) -> string     the text Windows shows for menu i's item j (tests)
(require racket/list racket/string ffi/unsafe "ffi.rkt" "../../menu-bar.rkt" (only-in "../../keys.rkt" sign?)
         (only-in "../../icon.rkt" draw-icon!) (only-in "../../gfx.rkt" render-picture) (only-in "../../color.rkt" rgba) (only-in (submod "../../picture.rkt" stored) picture-stored))
(provide make-menu-state set-window-menu-bar! menu-command-action menu-shortcut-action
         destroy-window-menu-bar! menu-state-handles menu-item-text menu-label shortcut-text
         canonical-mods menu-item-icon choose-from-menu)

;; bar: the HMENU or #f; menus: a vector-like list of (mcons popup items-shown) per menu, where
;; items-shown is a list of 'separator or (vector text enabled? checked? icon); labels: the bar's labels
(struct menu-state ([bar #:mutable] [menus #:mutable] [labels #:mutable] [actions #:mutable] [keys #:mutable]))
(define (make-menu-state) (menu-state #f '() '() (hasheqv) (hash)))

(define mod-order '(shift control alt meta))
(define (canonical-mods mods) (filter (lambda (m) (memq m mods)) mod-order))
;; Shift does not count with a sign (keys.rkt).
(define (shortcut-id mods key)
  (cons (canonical-mods (if (sign? key) (remq 'shift mods) mods)) (if (char? key) (char-downcase key) key)))

(define (menu-label s) (string-replace s "&" "&&"))
(define named-key-text
  (hasheq 'enter "Enter" 'tab "Tab" 'escape "Esc" 'backspace "Backspace" 'delete "Del" 'insert "Ins"
          'left "Left" 'right "Right" 'up "Up" 'down "Down" 'home "Home" 'end "End"
          'page-up "PgUp" 'page-down "PgDn" 'menu "Menu"))
(define (shortcut-text s)
  (define k (shortcut-key s))
  (string-join (append (for/list ([m (in-list (canonical-mods (shortcut-mods s)))])
                         (case m [(control) "Ctrl"] [(alt) "Alt"] [(shift) "Shift"] [(meta) "Win"]))
                       (list (cond [(char? k) (string (char-upcase k))]
                                   [(hash-ref named-key-text k #f)]
                                   [else (string-upcase (symbol->string k))])))
               "+"))
(define (item-text c)
  (define s (menu-command-shortcut c))
  (string-append (menu-label (menu-command*-label c)) (if s (string-append "\t" (shortcut-text s)) "")))
(define (shown-of item)
  (if (menu-separator? item)
      'separator
      (vector (item-text item) (menu-command*-enabled? item) (menu-command*-checked? item) (menu-command*-icon item))))
;; A submenu's items are shown in its place, between separators: this host has no popup inside a popup yet
;; (rally #194).
(define (items-of m) (bar-items-flat (bar-menu*-items m)))
(define (kind-of shown) (if (eq? shown 'separator) 'separator 'command))
(define (command-id i j) (+ 1 (* i 512) j))

;; ---- Win32 ------------------------------------------------------------------------------------------
;; The icon as a 32-bit bitmap, its pixels blue, green, red and alpha with the alpha multiplied in, as Windows has them.
(define icon-bitmaps (make-hash))    ; (cons name enabled?) -> HBITMAP
(define (icon-bitmap name enabled?)
  (hash-ref! icon-bitmaps (cons name enabled?)
             (lambda ()
               (define size (max 1 (GetSystemMetrics 49)))                    ; SM_CXSMICON
               (define rgb (GetSysColor (if enabled? 7 17)))                  ; COLOR_MENUTEXT, COLOR_GRAYTEXT: 0x00bbggrr
               (define (byte-at n) (bitwise-and #xFF (arithmetic-shift rgb (- n))))
               (define ink (rgba (byte-at 0) (byte-at 8) (byte-at 16)))
               (define pixels (picture-stored (render-picture size size (lambda (g) (draw-icon! g name 0 0 size ink)))))
               (define hdr (make-BITMAPINFOHEADER (ctype-sizeof _BITMAPINFOHEADER) size (- size) 1 32 BI_RGB 0 0 0 0 0))
               (define-values (dib bits) (CreateDIBSection #f hdr DIB_RGB_COLORS #f 0))
               (unless dib (error 'set-window-menu-bar! "CreateDIBSection failed: ~a" (GetLastError)))
               (memcpy bits pixels (bytes-length pixels))
               dib)))
(define (shown-bitmap shown) (and (vector-ref shown 3) (icon-bitmap (vector-ref shown 3) (vector-ref shown 1))))

(define (set-item-info! menu pos mask #:text [text #f] #:state [state 0] #:bitmap [bitmap #f])
  (define p (and text (wide-string text)))
  (define info (make-MENUITEMINFOW (ctype-sizeof _MENUITEMINFOW) mask MFT_STRING state 0 #f #f #f 0 p 0 bitmap))
  (SetMenuItemInfoW menu pos 1 info)
  (when p (free p)))
(define (state-bits shown) (bitwise-ior (if (vector-ref shown 1) 0 MFS_GRAYED) (if (vector-ref shown 2) MFS_CHECKED 0)))

(define (append-item! popup shown id)
  (cond
    [(eq? shown 'separator) (AppendMenuW popup MF_SEPARATOR 0 #f)]
    [else
     (AppendMenuW popup (bitwise-ior MF_STRING (if (vector-ref shown 1) 0 MF_GRAYED) (if (vector-ref shown 2) MF_CHECKED 0))
                  id (vector-ref shown 0))
     (when (vector-ref shown 3)
       (set-item-info! popup (sub1 (GetMenuItemCount popup)) MIIM_BITMAP #:bitmap (shown-bitmap shown)))]))

;; popup's items as `new`, given they now show `old`
(define (update-items! popup i old new)
  (cond
    [(equal? (map kind-of old) (map kind-of new))
     (for ([o (in-list old)] [n (in-list new)] [j (in-naturals)] #:unless (equal? o n))
       (set-item-info! popup j (bitwise-ior MIIM_STRING MIIM_STATE MIIM_BITMAP)
                       #:text (vector-ref n 0) #:state (state-bits n) #:bitmap (shown-bitmap n)))]
    [else
     ;; command items hold no submenus, so deleting them frees nothing else
     (for ([_ (in-range (GetMenuItemCount popup))]) (DeleteMenu popup 0 MF_BYPOSITION))
     (for ([n (in-list new)] [j (in-naturals)]) (append-item! popup n (command-id i j)))]))

(define (set-window-menu-bar! hwnd st mb)
  (cond
    [(not mb) (destroy-window-menu-bar! hwnd st)]
    [else
     (define new? (not (menu-state-bar st)))
     (when new? (set-menu-state-bar! st (CreateMenu)))
     (define bar (menu-state-bar st))
     (define menus (menu-bar*-menus mb))
     (define old (menu-state-menus st))
     (define labels-changed? #f)
     (define kept
       (for/list ([m (in-list menus)] [i (in-naturals)])
         (define label (menu-label (bar-menu*-label m)))
         (define shown (map shown-of (items-of m)))
         (cond
           [(< i (length old))
            (define slot (list-ref old i))
            (unless (equal? label (list-ref (menu-state-labels st) i))
              (set! labels-changed? #t)
              (set-item-info! bar i MIIM_STRING #:text label))
            (update-items! (mcar slot) i (mcdr slot) shown)
            (mcons (mcar slot) shown)]
           [else
            (define popup (CreatePopupMenu))
            (for ([n (in-list shown)] [j (in-naturals)]) (append-item! popup n (command-id i j)))
            (AppendMenuW bar MF_POPUP (cast popup _pointer _uintptr) label)
            (set! labels-changed? #t)
            (mcons popup shown)])))
     ;; menus that are gone: DeleteMenu destroys a popup with its item
     (for ([_ (in-range (length menus) (length old))])
       (DeleteMenu bar (length menus) MF_BYPOSITION)
       (set! labels-changed? #t))
     (set-menu-state-menus! st kept)
     (set-menu-state-labels! st (for/list ([m (in-list menus)]) (menu-label (bar-menu*-label m))))
     (define actions
       (for*/hasheqv ([(m i) (in-indexed menus)] [(c j) (in-indexed (items-of m))] #:unless (menu-separator? c))
         (values (command-id i j) (menu-command*-action c))))
     ;; the keys that menus show after the others, so that one is its command's whatever else has it
     (define (keys-of pick)
       (for*/list ([m (in-list menus)] [c (in-list (items-of m))] #:when (and (menu-command*? c) (menu-command*-enabled? c))
                   [s (in-list (pick c))])
         (cons (shortcut-id (shortcut-mods s) (shortcut-key s)) (menu-command*-action c))))
     (define (shown c) (let ([s (menu-command-shortcut c)]) (if s (list s) '())))
     (define keys (make-immutable-hash (append (keys-of menu-command*-shortcuts) (keys-of shown))))
     (set-menu-state-actions! st actions)
     (set-menu-state-keys! st keys)
     (cond [new? (SetMenu hwnd bar)]
           [labels-changed? (DrawMenuBar hwnd)])]))

(define (in-indexed l) (in-parallel (in-list l) (in-naturals)))

(define (destroy-window-menu-bar! hwnd st)
  (define bar (menu-state-bar st))
  (when bar
    ;; detach first: a window destroys the menu it holds, and the bar is destroyed exactly once, here
    (SetMenu hwnd #f)
    (DestroyMenu bar)
    (set-menu-state-bar! st #f)
    (set-menu-state-menus! st '())
    (set-menu-state-labels! st '())
    (set-menu-state-actions! st (hasheqv))
    (set-menu-state-keys! st (hash))))

(define (menu-command-action st id) (hash-ref (menu-state-actions st) id #f))
(define (menu-shortcut-action st mods key) (hash-ref (menu-state-keys st) (shortcut-id mods key) #f))
(define (menu-state-handles st)
  (if (menu-state-bar st) (cons (menu-state-bar st) (map mcar (menu-state-menus st))) '()))
(define (menu-item-icon st i j)
  (define shown (list-ref (mcdr (list-ref (menu-state-menus st) i)) j))
  (and (vector? shown) (vector-ref shown 3)))
(define (menu-item-text st i j)
  (define shown (list-ref (mcdr (list-ref (menu-state-menus st) i)) j))
  (if (eq? shown 'separator) 'separator (vector-ref shown 0)))

;; ---- a menu outside a window ---------------------------------------------------------------------------
(define-user32 TrackPopupMenu (_wfun _HMENU _UINT _int _int _int _HWND _pointer -> _BOOL))
(define TPM_RIGHTBUTTON 2) (define TPM_RETURNCMD #x100)
(define WM_NULL 0)
(define (choose-from-menu hwnd items x y)
  (define commands (make-hasheqv))   ; id -> command
  (define (popup-of items)
    (define popup (CreatePopupMenu))
    (for ([c (in-list items)])
      (cond
        [(submenu*? c)
         (AppendMenuW popup (bitwise-ior MF_POPUP (if (submenu*-enabled? c) 0 MF_GRAYED)) (cast (popup-of (submenu*-items c)) _pointer _uintptr)
                      (menu-label (submenu*-label c)))]
        [else
         (define id (add1 (hash-count commands)))
         (unless (menu-separator? c) (hash-set! commands id c))
         (append-item! popup (shown-of c) id)]))
    popup)
  (define popup (popup-of items))
  (SetForegroundWindow hwnd)
  (define id (TrackPopupMenu popup (bitwise-ior TPM_RIGHTBUTTON TPM_RETURNCMD) x y 0 hwnd #f))
  (PostMessageW hwnd WM_NULL 0 0)      ; as Microsoft's documentation asks after a menu of the notification area
  (DestroyMenu popup)                  ; and its submenus
  (hash-ref commands id #f))
