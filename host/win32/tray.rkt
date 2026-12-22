#lang racket/base
;; The tray icon on Windows (layer 3; rally #361): the program's icon in the notification area (notify-icon.rkt), with a native menu.
;;
;;   (win32-tray post!) -> the service the backend lists (host/tray.rkt); post! queues a host event
;;
;; The menu opens inside the message that asks for it, and Windows loops until it is closed: a timer gives Racket's other threads
;; turns meanwhile, as in a window's menu.
(require ffi/unsafe "ffi.rkt" "service-window.rkt" "notify-icon.rkt" "icon.rkt" "menu.rkt" "../tray.rkt" "../native/turns.rkt"
         (only-in "../../menu-bar.rkt" menu-command*-action) (only-in "../native/backend.rkt" host-call))
(provide win32-tray)

(define SM_CXSMICON 49)
(define turn-timer 1)
(define turn-interval 10)   ; ms

;; Whether the taskbar is light, which has a setting apart from that for programs.
(define (light-taskbar?)
  (define v (malloc 4 'raw)) (define n (malloc 4 'raw))
  (ptr-set! n _uint32 4)
  (define r (RegGetValueW HKEY_CURRENT_USER "Software\\Microsoft\\Windows\\CurrentVersion\\Themes\\Personalize" "SystemUsesLightTheme"
                          RRF_RT_REG_DWORD #f v n))
  (begin0 (and (zero? r) (= 1 (ptr-ref v _uint32))) (free v) (free n)))

(define (win32-tray post!)
  (define icon #f) (define title "") (define items '()) (define click? #f) (define press! void)
  (define shown #f)          ; (list icon title light?) as the area shows it, or #f
  (define (press-soon! what) (define press press!) (post! (host-call (lambda () (press what)))))
  (define (open-menu! x y)
    (when (pair? items)
      (define c (choose-from-menu (service-hwnd) items x y))
      (when c (press-soon! (menu-command*-action c)))))
  (define (update!)
    (define now (list icon title (light-taskbar?)))
    (cond
      [(equal? now shown) #t]
      [else
       (define hicon (picture->icon (tray-icon-picture icon (max 16 (GetSystemMetrics SM_CXSMICON)) (if (caddr now) "black" "white"))))
       (define shown? (and hicon (notify-icon-show! hicon title)))
       (set! shown (and shown? now))
       shown?]))
  (define listening? #f)
  (define (listen!)
    (unless listening?
      (set! listening? #t)
      (on-notify-icon! 'select (lambda (x y) (cond [(not shown) (void)] [click? (press-soon! 'click)] [else (open-menu! x y)])))
      (on-notify-icon! 'menu (lambda (x y) (when shown (open-menu! x y))))
      (on-service-message! WM_ENTERMENULOOP (lambda (wp lp) (SetTimer (service-hwnd) turn-timer turn-interval #f)))
      (on-service-message! WM_EXITMENULOOP (lambda (wp lp) (KillTimer (service-hwnd) turn-timer)))
      (on-service-message! WM_TIMER (lambda (wp lp) (give-turns)))
      ;; the taskbar's colour may have changed
      (on-service-message! WM_SETTINGCHANGE (lambda (wp lp) (post! (host-call (lambda () (when shown (update!)))))))))
  (make-tray-service
   (lambda (new-icon new-title new-items new-click? pressed!)
     (listen!)
     (set!-values (icon title items click? press!) (values new-icon new-title new-items new-click? pressed!))
     (update!))
   (lambda ()
     (set! shown #f)
     (notify-icon-hide!))))
