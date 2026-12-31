#lang racket/base
;; The program's icon in the notification area on Windows (layer 3; rally #361). There is one, which the tray (tray.rkt) and
;; notifications (notifications.rkt) share: a notification comes out of an icon, so while there is no tray the program's own shows for as long.
;;
;;   (notify-icon-show! icon title)   the tray's: an HICON, which this destroys when another comes, and its tooltip -> boolean
;;   (notify-icon-hide!)
;;   (notify-icon-say! title body)    shows a notification, in place of an earlier one -> boolean
;;   (notify-icon-hush!)              takes it back
;;   (on-notify-icon! event proc)     (proc x y) in atomic mode, x and y being where on the screen, when the person has
;;       'select   clicked the icon, or chosen it by a key       'menu   asked for its menu
;;       'said     clicked the notification                      'gone   closed it, or let its time pass
(require ffi/unsafe "ffi.rkt" "service-window.rkt" (only-in "../../tree/service.rkt" program-name))
(provide notify-icon-show! notify-icon-hide! notify-icon-say! notify-icon-hush! on-notify-icon!)

(define-shell32 Shell_NotifyIconW (_wfun _DWORD _pointer -> _BOOL))
(define-shell32 ExtractIconExW (_wfun _pointer _int _pointer (small : (_ptr o _pointer atomic-interior)) _UINT -> _UINT -> small))
(define-user32 LoadIconW (_wfun _pointer _intptr -> _pointer))
(define-kernel32 GetModuleFileNameW (_wfun _HINSTANCE _pointer _DWORD -> _DWORD))
(define IDI_APPLICATION 32512)

(define NIM_ADD 0) (define NIM_MODIFY 1) (define NIM_DELETE 2) (define NIM_SETVERSION 4)
(define NIF_MESSAGE 1) (define NIF_ICON 2) (define NIF_TIP 4) (define NIF_INFO #x10) (define NIF_SHOWTIP #x80)
(define NIIF_NOSOUND #x10)
(define NOTIFYICON_VERSION_4 4)
(define WM_RALLY_ICON (+ WM_APP 16))
(define events                           ; what version 4 puts in the message's low word
  (hasheqv #x400 'select #x401 'select   ; NIN_SELECT, NIN_KEYSELECT
           #x7B 'menu                    ; WM_CONTEXTMENU
           #x404 'gone #x405 'said))     ; NIN_BALLOONTIMEOUT, NIN_BALLOONUSERCLICK

;; NOTIFYICONDATAW on 64-bit Windows, in raw memory: Explorer is asked by a message, during which Racket may collect
(define-abi-fact DATA-SIZE 976 #:c "sizeof(NOTIFYICONDATAW)")
(define-abi-fact WINDOW-AT 8 #:c "offsetof(NOTIFYICONDATAW, hWnd)")
(define-abi-fact ID-AT 16 #:c "offsetof(NOTIFYICONDATAW, uID)")
(define-abi-fact FLAGS-AT 20 #:c "offsetof(NOTIFYICONDATAW, uFlags)")
(define-abi-fact MESSAGE-AT 24 #:c "offsetof(NOTIFYICONDATAW, uCallbackMessage)")
(define-abi-fact ICON-AT 32 #:c "offsetof(NOTIFYICONDATAW, hIcon)")
(define-abi-fact TIP-AT 40 #:c "offsetof(NOTIFYICONDATAW, szTip)")
(define-abi-fact INFO-AT 304 #:c "offsetof(NOTIFYICONDATAW, szInfo)")
(define-abi-fact VERSION-AT 816 #:c "offsetof(NOTIFYICONDATAW, uVersion)")
(define-abi-fact TITLE-AT 820 #:c "offsetof(NOTIFYICONDATAW, szInfoTitle)")
(define-abi-fact INFO-FLAGS-AT 948 #:c "offsetof(NOTIFYICONDATAW, dwInfoFlags)")
(define-abi-fact TIP-UNITS 128 #:c "sizeof(NOTIFYICONDATAW::szTip) / sizeof(WCHAR)")
(define-abi-fact INFO-UNITS 256 #:c "sizeof(NOTIFYICONDATAW::szInfo) / sizeof(WCHAR)")
(define-abi-fact TITLE-UNITS 64 #:c "sizeof(NOTIFYICONDATAW::szInfoTitle) / sizeof(WCHAR)")
(define (put-text! p at units s)
  (define text (wide-string s))
  (define n (let loop ([i 0]) (if (or (= i (sub1 units)) (zero? (ptr-ref text _uint16 i))) i (loop (add1 i)))))
  ;; not between the halves of a surrogate pair
  (define end (if (and (positive? n) (<= #xD800 (ptr-ref text _uint16 (sub1 n)) #xDBFF)) (sub1 n) n))
  (memcpy (ptr-add p at) text (* 2 end))
  (free text))
(define (tell-shell! what flags #:icon [icon #f] #:tip [tip ""] #:title [title ""] #:body [body ""])
  (define p (malloc DATA-SIZE 'raw))
  (memset p 0 DATA-SIZE)
  (ptr-set! p _DWORD DATA-SIZE)
  (ptr-set! p _HWND 'abs WINDOW-AT (service-hwnd))
  (ptr-set! p _UINT 'abs ID-AT 1)
  (ptr-set! p _UINT 'abs FLAGS-AT flags)
  (ptr-set! p _UINT 'abs MESSAGE-AT WM_RALLY_ICON)
  (ptr-set! p _pointer 'abs ICON-AT icon)
  (put-text! p TIP-AT TIP-UNITS tip)
  (put-text! p INFO-AT INFO-UNITS body)
  (ptr-set! p _UINT 'abs VERSION-AT NOTIFYICON_VERSION_4)
  (put-text! p TITLE-AT TITLE-UNITS title)
  (ptr-set! p _DWORD 'abs INFO-FLAGS-AT NIIF_NOSOUND)
  (begin0 (not (zero? (Shell_NotifyIconW what p)))
          (free p)))

;; The icon Windows has for the program's file, or its plain one
(define own-icon #f)
(define (program-icon)
  (unless own-icon
    (define path (malloc 'raw 1024 _uint16))
    (define n (GetModuleFileNameW #f path 1023))
    (ptr-set! path _uint16 n 0)
    (set! own-icon (or (and (positive? n) (ExtractIconExW path 0 #f 1)) (LoadIconW #f IDI_APPLICATION)))
    (free path))
  own-icon)

(define tray #f)            ; (cons HICON title), or #f
(define saying? #f)         ; a notification shows
(define added? #f)
(define (tip) (if tray (cdr tray) (or (program-name) "")))

;; Brings the area in line: the icon is there while there is a tray or a notification. -> whether it is
(define (update!)
  (listen!)
  (define icon (if tray (car tray) (program-icon)))
  (define flags (bitwise-ior NIF_MESSAGE NIF_ICON NIF_TIP NIF_SHOWTIP))
  (cond
    [(or tray saying?)
     (cond
       [added? (tell-shell! NIM_MODIFY flags #:icon icon #:tip (tip))]
       [else
        (set! added? (tell-shell! NIM_ADD flags #:icon icon #:tip (tip)))
        (when added? (tell-shell! NIM_SETVERSION 0))])
     added?]
    [else
     (when added? (tell-shell! NIM_DELETE 0))
     (set! added? #f)
     #f]))

(define (notify-icon-show! icon title)
  (define old tray)
  (set! tray (cons icon title))
  (begin0 (update!)
          (when old (DestroyIcon (car old)))))
(define (notify-icon-hide!)
  (define old tray)
  (set! tray #f)
  (update!)
  (when old (DestroyIcon (car old)))
  (void))
;; Windows shows none without a text, so a title alone is the text.
(define (notify-icon-say! title body)
  (set! saying? #t)
  (define-values (first second) (if (equal? body "") (values (or (program-name) "") title) (values title body)))
  (define said? (and (update!) (tell-shell! NIM_MODIFY NIF_INFO #:title first #:body second)))
  (unless said? (set! saying? #f) (update!))
  said?)
(define (notify-icon-hush!)
  (when saying?
    (when tray (tell-shell! NIM_MODIFY NIF_INFO))   ; an empty text takes back what shows
    (set! saying? #f)
    (update!))
  (void))

(define heard (make-hasheq))   ; event -> proc
(define (on-notify-icon! event proc) (hash-set! heard event proc))
(define listening? #f)
(define (listen!)
  (unless listening?
    (set! listening? #t)
    (on-service-message! WM_RALLY_ICON
                         (lambda (wp lp)
                           (define proc (hash-ref heard (hash-ref events (LOWORD lp) #f) #f))
                           (when proc (proc (GET_X_LPARAM wp) (GET_Y_LPARAM wp)))))
    ;; Explorer has started anew, and knows no icons
    (on-service-message! (registered-message "TaskbarCreated")
                         (lambda (wp lp) (when added? (set! added? #f) (update!))))))
