#lang racket/base
;; Global shortcuts on Windows (layer 3; rally #361): RegisterHotKey, which refuses keys that another program has.
;;
;;   (win32-global-keys post!) -> the service the backend lists (tree/global-keys.rkt); post! queues a host event
(require ffi/unsafe "ffi.rkt" "service-window.rkt" "../../tree/global-keys.rkt" (only-in "../native/backend.rkt" host-call))
(provide win32-global-keys)

(define WM_HOTKEY #x0312)
(define MOD_NOREPEAT #x4000)
(define-user32 RegisterHotKey (_wfun _HWND _int _UINT _UINT -> _BOOL))
(define-user32 UnregisterHotKey (_wfun _HWND _int -> _BOOL))
(define-user32 VkKeyScanW (_wfun _uint16 -> _int16))
(define mod-bits (hasheq 'alt 1 'control 2 'shift 4))   ; 'meta is Control here (keys.rkt)
(define named-vks
  (hasheq 'enter #x0D 'backspace #x08 'tab #x09 'escape #x1B 'delete #x2E 'insert #x2D 'home #x24 'end #x23 'left #x25 'up #x26
          'right #x27 'down #x28 'page-up #x21 'page-down #x22 'menu #x5D 'help #x2F))

;; The virtual key and the modifiers the layout needs to type it, or #f and 0.
(define (key->vk key)
  (cond
    [(and (char? key) (< (char->integer key) #x10000))
     (define r (VkKeyScanW (char->integer key)))
     (define state (bitwise-and (arithmetic-shift r -8) #xFF))   ; 1 Shift, 2 Control, 4 Alt
     (if (= r -1)
         (values #f 0)
         (values (bitwise-and r #xFF)
                 (bitwise-ior (if (bitwise-bit-set? state 0) 4 0) (if (bitwise-bit-set? state 1) 2 0) (if (bitwise-bit-set? state 2) 1 0))))]
    [(char? key) (values #f 0)]
    [(hash-ref named-vks key #f) => (lambda (vk) (values vk 0))]
    [(regexp-match #rx"^f([0-9]+)$" (symbol->string key)) => (lambda (m) (values (+ #x6F (string->number (cadr m))) 0))]
    [else (values #f 0)]))

(define (win32-global-keys post!)
  (define ids (make-hash))             ; chord -> id
  (define pressed-of (make-hasheqv))   ; id -> thunk
  (define next-id 1)
  (define (add! chord title pressed)
    (define-values (key mods) (if (pair? chord) (let ([r (reverse chord)]) (values (car r) (cdr r))) (values chord '())))
    (define-values (vk typing) (key->vk key))
    (define id next-id)
    (on-service-message! WM_HOTKEY (lambda (wp lp)
                                     (define pressed (hash-ref pressed-of wp #f))
                                     (when pressed (post! (host-call pressed)))))
    (cond
      [(and vk (not (zero? (RegisterHotKey (service-hwnd) id
                                           (for/fold ([bits (bitwise-ior MOD_NOREPEAT typing)]) ([m (in-list mods)])
                                             (bitwise-ior bits (hash-ref mod-bits m)))
                                           vk))))
       (set! next-id (add1 id))
       (hash-set! ids chord id)
       (hash-set! pressed-of id pressed)
       #t]
      [else #f]))
  (define (remove! chord)
    (define id (hash-ref ids chord #f))
    (when id
      (hash-remove! ids chord)
      (hash-remove! pressed-of id)
      (UnregisterHotKey (service-hwnd) id)))
  (make-global-keys add! remove!))
