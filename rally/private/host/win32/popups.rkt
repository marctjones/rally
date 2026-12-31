#lang racket/base
;; Popups that may reach past their window's edge, on Windows (layer 3; rally #295; host/native/backend.rkt says what one is).
;; Each is a window of its own without a frame, owned by its Rally window: Windows keeps it in front of that one, and hides it when
;; that one is minimized. It is never active, so the keyboard stays where it is. It is layered: its pixels go to the compositor
;; with their alpha, so its corners and its shadow show what is behind.
;;
;;   (make-popups window hwnd scale pointer post!)   the popups of a window: scale is a thunk, pointer is pointer.rkt's
;;   (popups-room ps)                                those of a backend's popup-surfaces, position to close!, which take a popup
;;   (popup-open! ps anchor w h placement direction margins)
;;   (popup-place! p anchor w h placement direction margins)
;;   (popup-position-of p) (popup-pixels! p wide high) (popup-present! p frame damage) (popup-close! p)
;;   (popups-follow! ps)                             the window has moved or its scale changed: so do they
;;   (popups-own? ps hwnd)                           whether hwnd is one of them
;;   (close-popups! ps)
;;   (popups-open ps) (popup-hwnd p) (popup-margins p) (popup-argb p x y)    tests
;;
;; All of it runs on the thread that owns the windows, in atomic mode where it calls Windows.
(require racket/list racket/match racket/math ffi/unsafe ffi/unsafe/atomic "ffi.rkt" "displays.rkt" "surface.rkt" "pointer.rkt"
         "../native/callback.rkt" "../native/backend.rkt" "../../base/geom.rkt")
(provide make-popups popups-room popup-open! popup-place! popup-position-of popup-pixels! popup-present! popup-close!
         popups-follow! popups-own? close-popups! popups-open popup-hwnd popup-margins popup-argb)

(struct popups (window hwnd scale pointer post! [open #:mutable]))   ; open: newest first
(define (make-popups window hwnd scale pointer post!) (popups window hwnd scale pointer post! '()))
;; asked: what it was last placed by; x y: its corner in the window's points, without its margins; surface: #f until it is presented
(struct popup (of hwnd [asked #:mutable] [x #:mutable] [y #:mutable] [surface #:mutable] [next #:auto #:mutable]))   ; next: as a window's (backend.rkt)
(define (popup-margins p) (last (popup-asked p)))   ; (list left top right bottom)
(define (popup-argb p x y) (and (popup-surface p) (surface-argb (popup-surface p) x y)))

;; ---- its window ------------------------------------------------------------------------------------------
(define of-hwnd (make-hash))   ; HWND address -> popup
(define (address hwnd) (cast hwnd _pointer _intptr))
(define (popups-own? ps hwnd)
  (define p (hash-ref of-hwnd (address hwnd) #f))
  (and p (eq? (popup-of p) ps)))

(define (heard p hwnd m wp lp)
  (cond
    [(= m WM_MOUSEACTIVATE) MA_NOACTIVATE]
    [(= m WM_POINTERACTIVATE) PA_NOACTIVATE]
    [(= m WM_DPICHANGED) 0]   ; its size is its window's to say
    [else
     (match-define (list left top _ _) (popup-margins p))
     (hear-pointer! (popups-pointer (popup-of p)) hwnd m wp lp (- (popup-x p) left) (- (popup-y p) top))]))
(define the-wndproc
  (foreign-callback (lambda (hwnd m wp lp)
                      (define p (hash-ref of-hwnd (address hwnd) #f))
                      (or (and p (guarded #f (heard p hwnd m wp lp)))
                          (DefWindowProcW hwnd m wp lp)))
                    wndproc-type))
(define class-name #f)   ; kept for the process
(define (the-class)
  (unless class-name
    (define name (wide-string "RallyPopup"))
    (when (zero? (RegisterClassExW (make-WNDCLASSEXW (ctype-sizeof _WNDCLASSEXW) 0 the-wndproc 0 0 (GetModuleHandleW #f)
                                                     #f #f #f #f name #f)))
      (error 'popup-open! "RegisterClassExW failed: ~a" (GetLastError)))
    (set! class-name name))
  class-name)

;; ---- where it is -----------------------------------------------------------------------------------------
;; The corner of the window's content on the desktop, in pixels
(define (content-corner ps)
  (define p (make-POINT 0 0))
  (ClientToScreen (popups-hwnd ps) p)
  (values (POINT-x p) (POINT-y p)))
;; What is free of the window's display, in the window's points
(define (room-around ps)
  (define s ((popups-scale ps)))
  (define-values (left top) (content-corner ps))
  (define work (work-around (popups-hwnd ps)))
  (rect (/ (- (RECT-left work) left) s) (/ (- (RECT-top work) top) s)
        (/ (- (RECT-right work) (RECT-left work)) s) (/ (- (RECT-bottom work) (RECT-top work)) s)))
(define (popups-room ps)
  (define r (call-as-atomic (lambda () (room-around ps))))
  (values (rect-w r) (rect-h r)))

(define (find-place! p)
  (match-define (list anchor w h placement direction _) (popup-asked p))
  (define s ((popups-scale (popup-of p))))
  (define-values (x y) (popup-position anchor w h (room-around (popup-of p)) #:placement placement #:direction direction))
  (define (on-pixel v) (/ (exact-round (* s v)) s))
  (set-popup-x! p (on-pixel x))
  (set-popup-y! p (on-pixel y)))
;; The corner of its window on the desktop, margins and all, in pixels
(define (corner p)
  (define ps (popup-of p))
  (define s ((popups-scale ps)))
  (match-define (list left top _ _) (popup-margins p))
  (define-values (x y) (content-corner ps))
  (values (+ x (exact-round (* s (- (popup-x p) left)))) (+ y (exact-round (* s (- (popup-y p) top))))))
(define (move! p)
  (when (popup-surface p)
    (define-values (x y) (corner p))
    (SetWindowPos (popup-hwnd p) 0 x y 0 0 (bitwise-ior SWP_NOSIZE SWP_NOZORDER SWP_NOACTIVATE SWP_NOOWNERZORDER)))
  (void))
(define (popup-position-of p) (values (popup-x p) (popup-y p)))

(define (popup-open! ps . asked)
  (call-as-atomic
   (lambda ()
     (define hwnd
       (CreateWindowExW (bitwise-ior WS_EX_NOACTIVATE WS_EX_TOOLWINDOW WS_EX_LAYERED) (the-class) (wide-string "" 'atomic-interior)
                        WS_POPUP 0 0 0 0 (address (popups-hwnd ps)) #f (GetModuleHandleW #f) #f))
     (unless hwnd (error 'popup-open! "CreateWindowExW failed: ~a" (GetLastError)))
     (define p (popup ps hwnd asked 0 0 #f))
     (hash-set! of-hwnd (address hwnd) p)
     (set-popups-open! ps (cons p (popups-open ps)))
     (find-place! p)
     p)))
(define (popup-place! p . asked)
  (define (extent asked) (match asked [(list _ w h _ _ margins) (list w h margins)]))
  (define resized? (not (equal? (extent asked) (extent (popup-asked p)))))
  (set-popup-asked! p asked)
  (call-as-atomic
   (lambda ()
     (find-place! p)
     ;; one of another size moves with its next frame, so that no part of the old one shows in the new place
     (unless resized? (move! p)))))
(define (popups-follow! ps)
  (for ([p (in-list (popups-open ps))])
    (define-values (x y) (popup-position-of p))
    (find-place! p)
    (move! p)
    (unless (and (= x (popup-x p)) (= y (popup-y p)))
      ((popups-post! ps) (host-popup-moved (popups-window ps))))))

;; ---- what it shows ---------------------------------------------------------------------------------------
(define alpha-blend   ; a BLENDFUNCTION: AC_SRC_OVER, the whole as opaque as its pixels' own alpha says
  (let ([p (malloc _DWORD 'raw)])
    (for ([b (in-list '(0 0 255 1))] [i (in-naturals)]) (ptr-set! p _uint8 i b))
    p))
(define (popup-pixels! p wide high)
  (and (memq p (popups-open (popup-of p)))
       (call-as-atomic
        (lambda ()
          (when (popup-next p) (let-go-of-surface! (popup-next p)))
          (set-popup-next! p (make-surface wide high))
          (surface-pixels (popup-next p))))))
(define (popup-present! p f damage)
  (when (memq p (popups-open (popup-of p)))
    (call-as-atomic
     (lambda ()
       (define old (popup-surface p))
       (define s (surface-for old (popup-next p) f))
       (set-popup-surface! p s)
       (set-popup-next! p #f)
       (surface-show! s f (and (eq? s old) damage))
       (define-values (x y) (corner p))
       (when (zero? (UpdateLayeredWindow (popup-hwnd p) #f (make-POINT x y) (make-POINT (surface-wide s) (surface-high s))
                                         (surface-dc s) (make-POINT 0 0) 0 alpha-blend ULW_ALPHA))
         (log-warning "rally win32: UpdateLayeredWindow failed: ~a" (GetLastError)))
       (GdiFlush)   ; as a window's
       (unless old (ShowWindow (popup-hwnd p) SW_SHOWNOACTIVATE)))))
  #t)

(define (popup-close! p)
  (define ps (popup-of p))
  (when (memq p (popups-open ps))
    (set-popups-open! ps (remq p (popups-open ps)))
    (call-as-atomic
     (lambda ()
       (pointer-window-closes! (popups-pointer ps) (popup-hwnd p))
       (hash-remove! of-hwnd (address (popup-hwnd p)))
       (DestroyWindow (popup-hwnd p))
       (for ([s (in-list (list (popup-surface p) (popup-next p)))] #:when s) (let-go-of-surface! s))))))
(define (close-popups! ps) (for-each popup-close! (popups-open ps)))
