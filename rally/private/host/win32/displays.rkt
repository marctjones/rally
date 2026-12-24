#lang racket/base
;; The displays on Windows (layer 3). The process is per-monitor DPI aware, so every rectangle Windows gives is in the desktop's
;; pixels; a display's points are its pixels at its own DPI over 96.
;;
;;   (monitors)              the displays, the primary one first. (monitor handle area work dpi primary?): area and work, what the
;;                           task bar leaves of it, are RECTs
;;   (monitor-of rect)       the one that holds most of a RECT, or is nearest
;;   (monitor->screen m)     as the driver knows it, a host-screen
;;   (work-around hwnd)      the RECT that the task bar leaves of the display a window is on
(require racket/list ffi/unsafe ffi/unsafe/atomic "ffi.rkt" "../native/callback.rkt" "../native/backend.rkt" "../../base/geom.rkt")
(provide (struct-out monitor) monitors monitor-of monitor->screen work-around)

(struct monitor (handle area work dpi primary?))
(define (info-of handle)
  (define mi (make-MONITORINFO (ctype-sizeof _MONITORINFO) (make-RECT 0 0 0 0) (make-RECT 0 0 0 0) 0))
  (and (not (zero? (GetMonitorInfoW handle mi))) mi))
(define (monitors)
  (define found '())
  (define each
    (foreign-callback
     (lambda (handle hdc rect data)
       (define mi (info-of handle))
       (when mi
         (set! found (cons (monitor handle (MONITORINFO-rcMonitor mi) (MONITORINFO-rcWork mi) (or (GetDpiForMonitor handle) 96)
                                    (not (zero? (bitwise-and (MONITORINFO-dwFlags mi) MONITORINFOF_PRIMARY))))
                           found)))
       1)
     monitor-enum-type))
  (call-as-atomic (lambda () (EnumDisplayMonitors #f #f each 0)))
  (void/reference-sink each)
  (define-values (primary others) (partition monitor-primary? (reverse found)))
  (append primary others))

(define (monitor-of r)
  (define h (call-as-atomic (lambda () (MonitorFromRect r MONITOR_DEFAULTTONEAREST))))
  (define all (monitors))
  (or (findf (lambda (m) (ptr-equal? h (monitor-handle m))) all) (car all)))

;; Displays of different scales share no desktop in points: a screen's corner is in its own, so its size and what is in
;; it are exact, and corners tell the displays apart and in what order they lie.
(define (monitor->screen m)
  (define k (/ (monitor-dpi m) 96))
  (define a (monitor-area m)) (define w (monitor-work m))
  (define (extent from to) (/ (- to from) k))
  (host-screen (/ (RECT-left a) k) (/ (RECT-top a) k) (extent (RECT-left a) (RECT-right a)) (extent (RECT-top a) (RECT-bottom a)) k
               (rect (extent (RECT-left a) (RECT-left w)) (extent (RECT-top a) (RECT-top w))
                     (extent (RECT-left w) (RECT-right w)) (extent (RECT-top w) (RECT-bottom w)))))

(define (work-around hwnd)
  (define mi (info-of (MonitorFromWindow hwnd MONITOR_DEFAULTTONEAREST)))
  (if mi (MONITORINFO-rcWork mi) (monitor-work (car (monitors)))))
