#lang racket/base
;; A native menu opened at a point of the screen, for the icon in the notification area (layer 3; tray.rkt), from menu-bar.rkt's data.
;; A window's own menu bar and menus are drawn by Rally (rally #37), so there is no other.
;;
;;   (choose-from-menu hwnd items x y) -> the command chosen, or #f. Windows loops until the menu is closed; hwnd owns it and is
;;       brought to the front, or it would stay open after a click elsewhere
;;
;; Labels mark a mnemonic as Windows does. A command's first shortcut shows after a tab. An icon is a bitmap with alpha in the menu's
;; text colour, greyed for a command that is off, made once and kept: at most two for an icon however often menus open.
(require ffi/unsafe "ffi.rkt" "surface.rkt" "../../mechanisms/menu-bar.rkt"
         (only-in "../../drawing/icon.rkt" draw-icon!) (only-in "../../drawing/gfx.rkt" render-picture) (only-in "../../drawing/color.rkt" rgba)
         (only-in (submod "../../drawing/picture.rkt" stored) picture-stored))
(provide choose-from-menu)

(define SM_CXSMICON 49)
(define COLOR_MENUTEXT 7) (define COLOR_GRAYTEXT 17)
(define icon-bitmaps (make-hash))    ; (cons name enabled?) -> HBITMAP
(define (icon-bitmap name enabled?)
  (hash-ref! icon-bitmaps (cons name enabled?)
             (lambda ()
               (define size (max 1 (GetSystemMetrics SM_CXSMICON)))
               (define color (GetSysColor (if enabled? COLOR_MENUTEXT COLOR_GRAYTEXT)))   ; 0x00bbggrr
               (define (byte-at n) (bitwise-and #xFF (arithmetic-shift color (- n))))
               (define ink (rgba (byte-at 0) (byte-at 8) (byte-at 16)))
               (define pixels (picture-stored (render-picture size size (lambda (g) (draw-icon! g name 0 0 size ink)))))
               (define-values (bitmap bits) (make-dib size size))
               (memcpy bits pixels (bytes-length pixels))
               bitmap)))
(define (set-icon! menu position bitmap)
  (SetMenuItemInfoW menu position 1
                    (make-MENUITEMINFOW (ctype-sizeof _MENUITEMINFOW) MIIM_BITMAP MFT_STRING 0 0 #f #f #f 0 #f 0 bitmap)))

(define (command-text c)
  (define s (menu-command-shortcut c))
  (if s (string-append (menu-command*-label c) "\t" (shortcut->string s #:os 'windows)) (menu-command*-label c)))

(define-user32 TrackPopupMenu (_wfun _HMENU _UINT _int _int _int _HWND _pointer -> _BOOL))
(define TPM_RIGHTBUTTON 2) (define TPM_RETURNCMD #x100)
(define WM_NULL 0)
(define (choose-from-menu hwnd items x y)
  (define commands (make-hasheqv))   ; id -> command
  (define (add-command! popup c)
    (define id (add1 (hash-count commands)))
    (hash-set! commands id c)
    (define enabled? (menu-command*-enabled? c))
    (AppendMenuW popup (bitwise-ior MF_STRING (if enabled? 0 MF_GRAYED) (if (menu-command*-checked? c) MF_CHECKED 0)) id (command-text c))
    (when (menu-command*-icon c)
      (set-icon! popup (sub1 (GetMenuItemCount popup)) (icon-bitmap (menu-command*-icon c) enabled?))))
  (define (popup-of items)
    (define popup (CreatePopupMenu))
    (for ([c (in-list items)])
      (cond
        [(menu-separator? c) (AppendMenuW popup MF_SEPARATOR 0 #f)]
        [(submenu*? c)
         (AppendMenuW popup (bitwise-ior MF_POPUP (if (submenu*-enabled? c) 0 MF_GRAYED))
                      (cast (popup-of (submenu*-items c)) _pointer _uintptr) (submenu*-label c))]
        [else (add-command! popup c)]))
    popup)
  (define popup (popup-of items))
  (SetForegroundWindow hwnd)
  (define id (TrackPopupMenu popup (bitwise-ior TPM_RIGHTBUTTON TPM_RETURNCMD) x y 0 hwnd #f))
  (PostMessageW hwnd WM_NULL 0 0)      ; as Microsoft's documentation asks after a menu of the notification area
  (DestroyMenu popup)                  ; and its submenus
  (hash-ref commands id #f))
