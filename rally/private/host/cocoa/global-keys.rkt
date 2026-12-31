#lang racket/base
;; Global shortcuts on macOS (layer 3; rally #361): Carbon's hot keys, which need no permission of the person's, as an event tap
;; would. They come through the application's event loop. macOS does not say when another program has the same keys: both hear them.
;;
;;   cocoa-global-keys    the service the backend lists (tree/global-keys.rkt)
;;
;; A hot key is a place on the keyboard, so a character is looked up in the person's layout, or for one without Latin letters in
;; the one macOS uses for shortcuts. It stays that place when the layout changes later.
;; With RALLY_NO_ACTIVATE (app.rkt) there are none: a test takes no keys from the person at the machine.
(require ffi/unsafe "ffi.rkt" "app.rkt" "../../tree/global-keys.rkt" "../native/callback.rkt" (only-in "../native/backend.rkt" host-call))
(provide cocoa-global-keys)

(define _OSStatus _int32)
(define-cstruct _EventTypeSpec ([class _uint32] [kind _uint32]))
(define-cstruct _EventHotKeyID ([signature _uint32] [id _uint32]))
(define-carbon GetApplicationEventTarget (_fun -> _pointer))
(define-carbon InstallEventHandler (_fun _pointer _fpointer _ulong _EventTypeSpec-pointer _pointer _pointer -> _OSStatus))
(define-carbon GetEventParameter (_fun _pointer _uint32 _uint32 _pointer _ulong _pointer _EventHotKeyID-pointer -> _OSStatus))
(define-carbon RegisterEventHotKey
  (_fun _uint32 _uint32 _EventHotKeyID _pointer _uint32 (ref : (_ptr o _pointer atomic-interior)) -> (status : _OSStatus) -> (and (zero? status) ref)))
(define-carbon UnregisterEventHotKey (_fun _pointer -> _OSStatus))
(define-carbon TISCopyCurrentASCIICapableKeyboardLayoutInputSource (_fun -> _pointer))
(define-carbon TISGetInputSourceProperty (_fun _pointer _pointer -> _pointer))
(define-carbon kTISPropertyUnicodeKeyLayoutData _pointer)
(define-carbon LMGetKbdType (_fun -> _uint8))
(define-carbon UCKeyTranslate
  (_fun _pointer _uint16 _uint16 _uint32 _uint32 _uint32 (dead : (_ptr io _uint32 atomic-interior) = 0) (_ulong = 4)
        (n : (_ptr o _ulong atomic-interior)) (units : _pointer = (malloc 4 _uint16 'atomic-interior)) -> (status : _OSStatus)
        -> (and (zero? status) (= n 1) (let ([u (ptr-ref units _uint16 0)]) (and (not (<= #xD800 u #xDFFF)) (integer->char u))))))
(define-cf CFDataGetBytePtr (_fun _pointer -> _pointer))
(define-cf CFRelease (_fun _pointer -> _void))

(define (four-chars s) (integer-bytes->integer (string->bytes/latin-1 s) #f #t))
(define kEventClassKeyboard (four-chars "keyb"))
(define kEventHotKeyPressed 5)
(define kEventParamDirectObject (four-chars "----"))
(define typeEventHotKeyID (four-chars "hkid"))
(define signature (four-chars "Rlly"))
(define kUCKeyActionDisplay 3)
(define kUCKeyTranslateNoDeadKeysMask 1)
(define carbon-mods (hasheq 'meta #x100 'shift #x200 'alt #x800 'control #x1000))

;; The key's place, and whether the layout needs Shift to type it; or #f and #f.
(define (key-place key)
  (if (char? key)
      (let ([source (TISCopyCurrentASCIICapableKeyboardLayoutInputSource)])
        (define layout (and source (TISGetInputSourceProperty source kTISPropertyUnicodeKeyLayoutData)))
        (define (typing key shift?)
          (define state (if shift? 2 0))   ; Carbon's modifiers, shifted right by 8
          (for/first ([code (in-range 128)]
                      #:unless (mac-key->rally code)
                      #:when (eqv? key (UCKeyTranslate (CFDataGetBytePtr layout) code kUCKeyActionDisplay state (LMGetKbdType)
                                                       kUCKeyTranslateNoDeadKeysMask)))
            code))
        (define plain (and layout (typing key #f)))
        (define shifted (and layout (not plain) (typing key #t)))
        (when source (CFRelease source))
        (values (or plain shifted) (and shifted #t)))
      (values (for/first ([code (in-range 128)] #:when (eq? key (mac-key->rally code))) code) #f)))

(struct held (id ref))
(define all (make-hash))         ; chord -> held
(define pressed-of (make-hasheqv)) ; id -> thunk
(define next-id 1)

;; #:async-apply: AppKit may send it while Racket waits for events, a blocking call (app.rkt's socket-callback)
(define pressed-callback
  (foreign-callback
   (lambda (call event data)
     (define which (make-EventHotKeyID 0 0))
     (when (zero? (GetEventParameter event kEventParamDirectObject typeEventHotKeyID #f (ctype-sizeof _EventHotKeyID) #f which))
       (define pressed (hash-ref pressed-of (EventHotKeyID-id which) #f))
       (when pressed (queue-event! (host-call pressed))))
     0)
   (callback-type (c-type "EventHandlerProcPtr" (_fun #:atomic? #t #:async-apply (lambda (f) (f)) _pointer _pointer _pointer -> _OSStatus)) 0)))
(define listening? #f)
(define (listen!)
  (unless listening?
    (set! listening? #t)
    (void (InstallEventHandler (GetApplicationEventTarget) pressed-callback 1
                               (make-EventTypeSpec kEventClassKeyboard kEventHotKeyPressed) #f #f))))

(define (add! chord title pressed)
  (define-values (key mods) (if (pair? chord) (let ([r (reverse chord)]) (values (car r) (cdr r))) (values chord '())))
  (define-values (code shift?) (if no-activate? (values #f #f) (key-place key)))
  (define ref
    (and code
         (let ([id next-id])
           (set! next-id (add1 id))
           (listen!)
           (hash-set! pressed-of id pressed)
           (RegisterEventHotKey code
                                (for/fold ([bits (if shift? (hash-ref carbon-mods 'shift) 0)]) ([m (in-list mods)])
                                  (bitwise-ior bits (hash-ref carbon-mods m)))
                                (make-EventHotKeyID signature id) (GetApplicationEventTarget) 0))))
  (cond [ref (hash-set! all chord (held (sub1 next-id) ref)) #t]
        [else (when code (hash-remove! pressed-of (sub1 next-id))) #f]))
(define (remove! chord)
  (define h (hash-ref all chord #f))
  (when h
    (hash-remove! all chord)
    (hash-remove! pressed-of (held-id h))
    (UnregisterEventHotKey (held-ref h))))

(define cocoa-global-keys (make-global-keys add! remove! (lambda () (not no-activate?))))
