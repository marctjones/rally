#lang racket/base
;; What the mouse, a pen and fingers do over a window or a popup of it, as the window's events (layer 3, Windows only; rally #383).
;;
;;   (make-pointer window hwnd scale post! own?)   what is known of the pointer over a window. scale: a thunk;
;;                                      (own? hwnd): whether that is a popup of the window's
;;   (hear-pointer! p hwnd m wp lp left top)       the answer to a message of the pointer's, or #f for any other. hwnd: the window's
;;                                      or a popup's, whose corner is at left, top in the window's points
;;   (pointer-window-closes! p hwnd)    a popup is about to go: a press that began in it goes on in the window
;;   (pointer-over? p)                  whether the mouse is over the window or a popup of it
;;   (set-pointer-cursor! p shape)      its shape there, a cursor.rkt name
;;   (held-mods)                        the modifiers held now
;;
;; A mouse comes as Windows' mouse messages. Fingers and pens come as WM_POINTER's, and these are answered here, so that Windows makes
;; no mouse messages, scrolls or right clicks of its own from them: root.rkt says what a finger does. A finger has one number from
;; its press to its release, the lowest that was free. One that Windows takes for itself is let go outside the window, so it
;; clicks nothing. A drag begun with a finger is Rally's own, and is not handed to the system.
(require racket/math ffi/unsafe ffi/unsafe/atomic "ffi.rkt" "../native/backend.rkt" (only-in "../../mechanisms/input.rkt" wheel-notch))
(provide make-pointer hear-pointer! pointer-window-closes! pointer-over? set-pointer-cursor! held-mods)

;; over: the HWND the mouse is over, whose WM_MOUSELEAVE was asked for, or #f. last-press: what a double click is counted from.
;; fingers: Windows' number for a finger -> its contact
(struct pointer (window hwnd scale post! own? [over #:mutable] [shape #:mutable] [last-press #:mutable] fingers))
(define (make-pointer window hwnd scale post! own?) (pointer window hwnd scale post! own? #f 'default #f (make-hasheqv)))
(struct press (what time x y clicks))
(struct contact (id hwnd clicks))
(define (pointer-over? p) (and (pointer-over p) #t))

(define (held-mods)
  (append (if (key-down? VK_SHIFT) '(shift) '()) (if (key-down? VK_CONTROL) '(control) '())
          (if (key-down? VK_MENU) '(alt) '()) (if (or (key-down? VK_LWIN) (key-down? VK_RWIN)) '(meta) '())))

(define (hear-pointer! p hwnd m wp lp left top)
  (define s ((pointer-scale p)))
  (define (here) (values (+ left (/ (GET_X_LPARAM lp) s)) (+ top (/ (GET_Y_LPARAM lp) s))))
  (define (from-screen)
    (define at (make-POINT (GET_X_LPARAM lp) (GET_Y_LPARAM lp)))
    (ScreenToClient hwnd at)
    (values (+ left (/ (POINT-x at) s)) (+ top (/ (POINT-y at) s))))
  (define (told place proc) (call-with-values place proc) 0)
  (cond
    [(= m WM_MOUSEMOVE)
     (unless (and (pointer-over p) (ptr-equal? hwnd (pointer-over p)))
       (set-pointer-over! p hwnd)
       (TrackMouseEvent (make-TRACKMOUSEEVENT (ctype-sizeof _TRACKMOUSEEVENT) TME_LEAVE hwnd 0)))
     (told here (lambda (x y) (tell! p 'pointer-move x y)))]
    [(= m WM_MOUSELEAVE)
     (when (and (pointer-over p) (ptr-equal? hwnd (pointer-over p))) (set-pointer-over! p #f))
     ;; from the window to a popup of it, and back, there is no leave
     (unless (or (pointer-over p) (over-own? p)) (tell! p 'pointer-leave 0 0))
     0]
    ;; asked at every move: over the content the shape is Rally's, over the frame Windows' own
    [(and (= m WM_SETCURSOR) (= (LOWORD lp) HTCLIENT)) (SetCursor (win-cursor (pointer-shape p))) 1]
    [(button-of m WM_LBUTTONDOWN)
     => (lambda (button)
          (SetCapture hwnd)
          (told here (lambda (x y) (tell! p 'pointer-down x y #:button button #:clicks (count-clicks! p button x y (mouse-reach p))))))]
    [(button-of m WM_LBUTTONUP)
     => (lambda (button)
          (when (zero? (bitwise-and wp (bitwise-ior MK_LBUTTON MK_RBUTTON MK_MBUTTON))) (ReleaseCapture))
          (told here (lambda (x y) (tell! p 'pointer-up x y #:button button #:clicks (last-clicks p)))))]
    ;; WHEEL_DELTA (120) a notch, a precision touchpad's messages parts of one; up (away) is negative
    [(or (= m WM_MOUSEWHEEL) (= m WM_MOUSEHWHEEL))
     (define steps (* wheel-notch (/ (signed16 (HIWORD wp)) 120.0)))
     (define-values (dx dy) (if (= m WM_MOUSEHWHEEL) (values steps 0) (values 0 (- steps))))
     (told from-screen (lambda (x y) ((pointer-post! p) (make-host-wheel (pointer-window p) x y #:dx dx #:dy dy #:mods (wheel-mods wp)))))]
    [(memv m (list WM_POINTERDOWN WM_POINTERUPDATE WM_POINTERUP WM_POINTERLEAVE WM_POINTERCAPTURECHANGED))
     (define number (LOWORD wp))
     (define kind (pointer-kind number))
     (cond [(= kind PT_TOUCH) (told from-screen (lambda (x y) (finger! p hwnd m number (HIWORD wp) x y)))]
           [(= kind PT_PEN) (told from-screen (lambda (x y) (pen! p hwnd m number (HIWORD wp) x y)))]
           [else #f])]
    [else #f]))

;; A pinch on a touchpad comes as a wheel with Control held, which the message says and the keyboard may not.
(define (wheel-mods wp) (if (bitwise-bit-set? wp 3) (cons 'control (remq 'control (held-mods))) (held-mods)))

(define (tell! p type x y #:button [button #f] #:clicks [clicks 1] #:device [device 'mouse] #:id [id 0] #:pressure [pressure #f])
  ((pointer-post! p) (make-host-pointer (pointer-window p) type x y #:button button #:clicks clicks #:mods (held-mods)
                                        #:device device #:id id #:pressure pressure)))

;; The messages of the three buttons are three apart: left, right, middle
(define (button-of m left) (case (- m left) [(0) 'left] [(3) 'right] [(6) 'middle] [else #f]))

(define (own-window? p hwnd) (or (ptr-equal? hwnd (pointer-hwnd p)) ((pointer-own? p) hwnd)))
(define (over-own? p)
  (define at (make-POINT 0 0))
  (define hwnd (and (not (zero? (GetCursorPos at))) (WindowFromPoint at)))
  (and hwnd (own-window? p hwnd)))

;; ---- clicks: Windows' double-click time, counted here so that a third click is 3 ------------------------------
(define (count-clicks! p what x y reach)
  (define now (current-inexact-monotonic-milliseconds))
  (define last (pointer-last-press p))
  (define n (if (and last (eq? (press-what last) what) (< (- now (press-time last)) (GetDoubleClickTime))
                     (<= (abs (- x (press-x last))) reach) (<= (abs (- y (press-y last))) reach))
                (add1 (press-clicks last))
                1))
  (set-pointer-last-press! p (press what now x y n))
  n)
(define (last-clicks p) (let ([last (pointer-last-press p)]) (if last (press-clicks last) 1)))
(define SM_CXDOUBLECLK 36)
(define (mouse-reach p)
  (define s ((pointer-scale p)))
  (/ (GetSystemMetricsForDpi SM_CXDOUBLECLK (exact-round (* 96 s))) 2 s))
(define finger-reach 24)   ; points: a finger lands less exactly than a mouse

;; ---- fingers ---------------------------------------------------------------------------------------------------
(define (finger! p hwnd m number flags x y)
  (define fingers (pointer-fingers p))
  (define c (hash-ref fingers number #f))
  (define (tell-finger! type x y c)
    (tell! p type x y #:button (if (eq? type 'pointer-move) #f 'left) #:clicks (contact-clicks c)
           #:device 'touch #:id (contact-id c) #:pressure (touch-pressure number)))
  (define (lifted! x y)
    (hash-remove! fingers number)
    (tell-finger! 'pointer-up x y c)
    (finger-gone! p))
  (cond
    [(= m WM_POINTERDOWN)
     (define down (map contact-id (hash-values fingers)))
     (define id (let loop ([n 0]) (if (memv n down) (loop (add1 n)) n)))
     (define new (contact id hwnd (if (zero? id) (count-clicks! p 'touch x y finger-reach) 1)))
     (hash-set! fingers number new)
     (tell-finger! 'pointer-down x y new)]
    [(not c) (void)]
    [(or (= m WM_POINTERCAPTURECHANGED) (and (= m WM_POINTERUP) (bitwise-bit-set? flags canceled-bit)))
     (set-pointer-last-press! p #f)
     (lifted! outside outside)]
    [(= m WM_POINTERUP) (lifted! x y)]
    [(= m WM_POINTERUPDATE) (tell-finger! 'pointer-move x y c)]
    [else (void)]))
(define outside -1)
;; a finger that is gone is over nothing
(define (finger-gone! p)
  (when (zero? (hash-count (pointer-fingers p))) (tell! p 'pointer-leave 0 0 #:device 'touch)))

;; ---- pens: a mouse with a pressure ---------------------------------------------------------------------------
(define (pen! p hwnd m number flags x y)
  (define (tell-pen! type x y #:button [button #f] #:clicks [clicks 1])
    (tell! p type x y #:button button #:clicks clicks #:device 'pen #:pressure (pen-pressure number)))
  ;; the button on its barrel is held; at the release Windows tells no longer which it was
  (define (button) (if (bitwise-bit-set? flags second-button-bit) 'right 'left))
  (define fingers (pointer-fingers p))   ; a pen that is down is there too, with its button in place of a number
  (define c (hash-ref fingers number #f))
  (define (lifted! x y)
    (hash-remove! fingers number)
    (tell-pen! 'pointer-up x y #:button (contact-id c) #:clicks (contact-clicks c)))
  (cond
    [(= m WM_POINTERDOWN)
     (define b (button))
     (define clicks (count-clicks! p b x y finger-reach))
     (hash-set! fingers number (contact b hwnd clicks))
     (tell-pen! 'pointer-down x y #:button b #:clicks clicks)]
    [(= m WM_POINTERUPDATE) (tell-pen! 'pointer-move x y)]
    [(= m WM_POINTERLEAVE)
     (unless (and (bitwise-bit-set? flags in-range-bit) (over-own? p)) (tell-pen! 'pointer-leave 0 0))]
    [(not c) (void)]
    [(or (= m WM_POINTERCAPTURECHANGED) (bitwise-bit-set? flags canceled-bit)) (lifted! outside outside)]
    [else (lifted! x y)]))

;; WM_POINTER's flags, by their places in the high word of wParam
(define in-range-bit 1) (define second-button-bit 5) (define canceled-bit 15)

(define (pointer-kind number)
  (define kind (malloc _uint32 'atomic-interior))
  (if (zero? (GetPointerType number kind)) 0 (ptr-ref kind _uint32)))
;; 0 to 1, or #f from a device that measures none. Windows' goes to 1024; a mask says what is known
(define-abi-fact PEN-SIZE 120 #:c "sizeof(POINTER_PEN_INFO)")
(define-abi-fact PEN-MASK-AT 100 #:c "offsetof(POINTER_PEN_INFO, penMask)")
(define-abi-fact PEN-PRESSURE-AT 104 #:c "offsetof(POINTER_PEN_INFO, pressure)")
(define-abi-fact TOUCH-SIZE 144 #:c "sizeof(POINTER_TOUCH_INFO)")
(define-abi-fact TOUCH-MASK-AT 100 #:c "offsetof(POINTER_TOUCH_INFO, touchMask)")
(define-abi-fact TOUCH-PRESSURE-AT 140 #:c "offsetof(POINTER_TOUCH_INFO, pressure)")
(define (pressure-in get number size mask-at mask-bit at)
  (define info (malloc size 'atomic-interior))
  (and (not (zero? (get number info)))
       (bitwise-bit-set? (ptr-ref info _uint32 'abs mask-at) mask-bit)
       (min 1 (/ (ptr-ref info _uint32 'abs at) 1024))))
(define (pen-pressure number) (pressure-in GetPointerPenInfo number PEN-SIZE PEN-MASK-AT 0 PEN-PRESSURE-AT))   ; PEN_MASK_PRESSURE
(define (touch-pressure number) (pressure-in GetPointerTouchInfo number TOUCH-SIZE TOUCH-MASK-AT 2 TOUCH-PRESSURE-AT))   ; TOUCH_MASK_PRESSURE

;; ---- a popup that goes -------------------------------------------------------------------------------------------
(define (pointer-window-closes! p hwnd)
  (when (and (pointer-over p) (ptr-equal? hwnd (pointer-over p))) (set-pointer-over! p #f))
  (define captured (GetCapture))
  (when (and captured (ptr-equal? hwnd captured)) (SetCapture (pointer-hwnd p)))
  ;; a finger's messages go to the window it came down on, so none come any more
  (define gone (for/list ([(number c) (in-hash (pointer-fingers p))] #:when (ptr-equal? hwnd (contact-hwnd c))) (cons number c)))
  (for ([g (in-list gone)])
    (hash-remove! (pointer-fingers p) (car g))
    (define id (contact-id (cdr g)))
    (if (symbol? id)
        (tell! p 'pointer-up outside outside #:button id #:device 'pen)
        (tell! p 'pointer-up outside outside #:button 'left #:device 'touch #:id id)))
  (when (pair? gone) (finger-gone! p)))

;; ---- its shape ---------------------------------------------------------------------------------------------------
(define (set-pointer-cursor! p shape)
  (set-pointer-shape! p shape)
  (when (pointer-over p) (call-as-atomic (lambda () (SetCursor (win-cursor shape)))))
  (void))
;; Windows has no open or closed hand of its own: grab is the link's hand, grabbing the four arrows. #f, for none, shows no pointer.
(define (win-cursor shape)
  (and (not (eq? shape 'none))
       (LoadCursorW #f (case shape
                    [(text) IDC_IBEAM] [(pointer grab) IDC_HAND] [(col-resize) IDC_SIZEWE] [(row-resize) IDC_SIZENS]
                    [(crosshair) IDC_CROSS] [(grabbing) IDC_SIZEALL] [(not-allowed) IDC_NO] [else IDC_ARROW]))))
