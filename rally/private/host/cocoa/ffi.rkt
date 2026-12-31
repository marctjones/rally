#lang racket/base
;; The Cocoa host's foreign definitions (layer 8, macOS only): the AppKit, Foundation, Core
;; Foundation and Core Graphics entry points the host uses, the geometry structs, NSString
;; conversion, an autorelease pool form (atomic), and macOS's virtual key codes as Rally's key names.
;; Instantiating this module opens the frameworks, so only the Cocoa host requires it, and only
;; host/select.rkt loads that, on macOS. It requires nothing of racket/gui.
;;
;; Callbacks from Objective-C, over host/native/callback.rkt's guarded:
;;   (define-callback-class name super #:protocols (p ...) [ivar ...] method ...)
;;       define-objc-class, whose every method body must be (guarded default body ...), a constant or
;;       a name: an unguarded one is a syntax error. A method AppKit may call while Racket waits for events,
;;       rather than while one is sent, says so: [-a #:while-waiting type signature body]. Any method may be called then:
;;       define-objc-class gives each an #:async-apply. This one has it run, not refused, on another thread too
;;   (completion-block proc)   a block for a completion handler that takes an integer: (proc n). The
;;       block, and what it needs, live until it has run once
;;   (file-block proc)         a block for a reader of files: (proc path), path #f for one that failed, once for each file. It
;;       may be called while Racket waits for events. The block lives until proc has answered #f
;;   (consent-block proc)      a block for a handler that takes a BOOL and an error, called from any thread: (proc yes? problem),
;;       problem a string or #f
;;   Every block made here has #:async-apply (#476). Each look for an event is a blocking call, in which Racket has given up its hold
;;   on the thread, and AppKit's run loop turns in it and may call any of them. With #:async-apply a callback takes the hold back
;;   first, and gives it up again after; without it Racket code runs while the collector takes the thread for one that is out
;;   of the way. Unlike define-objc-class, objc-block does not add it by itself.
;;   (call-block block type arg ...)   calls a block that AppKit gave; type: a _fun type whose first argument is the block
(require ffi/unsafe ffi/unsafe/atomic (except-in "../../../platform/private/system-objc.rkt" _NSString with-autorelease call-with-autorelease objc-loaded) (only-in "../../../platform/private/system-library.rkt" define-abi-fact c-type) ffi/unsafe/define "../native/callback.rkt" (for-syntax racket/base))
(provide (except-out (all-from-out "../../../platform/private/system-objc.rkt") define-objc-class objc-block)
         guarded define-callback-class completion-block file-block consent-block call-block
         define-appkit define-foundation define-cf define-cg define-carbon
         define-abi-fact c-type
         _CGFloat _NSInteger _NSUInteger
         (struct-out NSPoint) _NSPoint (struct-out NSSize) _NSSize (struct-out NSRect) _NSRect
         (struct-out NSRange) _NSRange NSNotFound
         _NSString ns->string with-autorelease retain release
         mac-key->rally mods-of)

(define (framework name) (ffi-lib (format "/System/Library/Frameworks/~a.framework/~a" name name)))
(define-ffi-definer define-appkit (framework "AppKit"))
(define-ffi-definer define-foundation (framework "Foundation"))
(define-ffi-definer define-cf (framework "CoreFoundation"))
(define-ffi-definer define-cg (framework "CoreGraphics"))
(define-ffi-definer define-carbon (framework "Carbon"))

(define _CGFloat _double)
(define _NSInteger _long)
(define _NSUInteger _ulong)
(define-cstruct _NSPoint ([x _CGFloat] [y _CGFloat]))
(define-cstruct _NSSize ([width _CGFloat] [height _CGFloat]))
(define-cstruct _NSRect ([origin _NSPoint] [size _NSSize]))
(define-cstruct _NSRange ([location _NSUInteger] [length _NSUInteger]))
(define NSNotFound (sub1 (arithmetic-shift 1 63)))

(import-class NSString NSAttributedString NSAutoreleasePool)

;; A Racket string as an autoreleased NSString, and back; #f is nil both ways.
(define (ns->string o)
  (cond [(not o) #f]
        [(tell #:type _BOOL o isKindOfClass: (tell NSAttributedString class)) (ns->string (tell o string))]
        [else (let ([b (tell #:type _bytes o UTF8String)]) (and b (bytes->string/utf-8 b #\?)))]))
(define _NSString
  (make-ctype _id
              (lambda (s) (and s (let ([o (tell (tell NSString alloc) initWithUTF8String: #:type _string/utf-8 s)])
                                   (tellv o autorelease) o)))
              ns->string))

;; Atomic: pools are a stack of the OS thread's, and the pump's thread and the driver's both open them
;; (app.rkt), so a switch between the two inside one would close the other's. The body must not block.
(define-syntax-rule (with-autorelease body ...) (call-with-autorelease (lambda () body ...)))
(define (call-with-autorelease thunk)
  (define pool #f)
  (dynamic-wind (lambda () (start-atomic) (set! pool (tell (tell NSAutoreleasePool alloc) init)))
                thunk
                (lambda () (tellv pool release) (end-atomic))))
(define (retain o) (when o (tellv o retain)) o)
(define (release o) (when o (tellv o release)))

;; ---- callbacks ------------------------------------------------------------------------------------------

(define-syntax (define-callback-class stx)
  (define (check-method! m)
    (syntax-case m ()
      [(kind #:while-waiting type signature body) (check-method! #'(kind type signature body))]
      [(kind type signature body)
       (syntax-case #'body (guarded)
         [(guarded default e0 e ...) (void)]
         [b (or (identifier? #'b) (memv (syntax-e #'b) '(#t #f)) (number? (syntax-e #'b))) (void)]
         [b (raise-syntax-error 'define-callback-class "a method's body must be (guarded default body ...)" m #'b)])]
      [_ (raise-syntax-error 'define-callback-class "a method has one body: (guarded default body ...)" m)]))
  ;; the wait is a blocking call, in which Racket has given up its hold on the thread (app.rkt's socket-callback)
  (define (objc-method m)
    (check-method! m)
    (syntax-case m ()
      [(kind #:while-waiting more ...) #'(kind #:async-apply (lambda (f) (f)) more ...)]
      [_ m]))
  (define (objc-methods ms) (map objc-method (syntax->list ms)))
  (syntax-case stx ()
    [(_ name super #:protocols protocols ivars method ...)
     (with-syntax ([(m ...) (objc-methods #'(method ...))])
       #'(define-objc-class name super #:protocols protocols ivars m ...))]
    [(_ name super ivars method ...)
     (with-syntax ([(m ...) (objc-methods #'(method ...))])
       #'(define-objc-class name super ivars m ...))]))

(define blocks (make-hasheq))   ; the boxes that keep blocks AppKit has not called yet
(define (completion-block proc)
  (define keep (box null))
  (hash-set! blocks keep #t)
  (objc-block (_fun #:atomic? #t #:async-apply (lambda (f) (f)) #:keep keep _pointer _NSInteger -> _void)
              (lambda (block n)
                (hash-remove! blocks keep)
                (guarded (void) (proc n)))
              #:keep keep))
(define (file-block proc)
  (define keep (box null))
  (hash-set! blocks keep #t)
  (objc-block (_fun #:atomic? #t #:async-apply (lambda (f) (f)) #:keep keep _pointer _id _id -> _void)
              (lambda (block url problem)
                (guarded (void)
                  (unless (proc (and url (not problem) (ns->string (tell url path)))) (hash-remove! blocks keep))))
              #:keep keep))
(define (consent-block proc)
  (define keep (box null))
  (hash-set! blocks keep #t)
  (objc-block (_fun #:atomic? #t #:async-apply (lambda (f) (f)) #:keep keep _pointer _BOOL _id -> _void)
              (lambda (block yes? problem)
                (hash-remove! blocks keep)
                (guarded (void) (proc yes? (and problem (with-autorelease (ns->string (tell problem localizedDescription)))))))
              #:keep keep))
;; Where a block has its function. Its layout is in clang's "Block Implementation Specification", and in no header.
(define-abi-fact BLOCK-FUNCTION 16 #:c "offsetof(rally::block_literal, invoke)")
(define (call-block block type . arguments)
  (apply (cast (ptr-ref block _pointer 'abs BLOCK-FUNCTION) _pointer type) block arguments))

;; ---- keys -------------------------------------------------------------------------------------------

;; NSEvent modifier flags as Rally's modifiers: Command is 'meta, Option is 'alt.
(define (mods-of flags)
  (define (bit m s) (if (zero? (bitwise-and flags m)) '() (list s)))
  (append (bit (arithmetic-shift 1 17) 'shift) (bit (arithmetic-shift 1 18) 'control)
          (bit (arithmetic-shift 1 19) 'alt) (bit (arithmetic-shift 1 20) 'meta)))

;; The keys that are not text, by virtual key code (HIToolbox's Events.h), as Rally names them; #f
;; for a key that types (its character comes from the event, through the input method).
(define special-keys
  (hasheqv 36 'enter 76 'enter 48 'tab 51 'backspace 117 'delete 53 'escape
           123 'left 124 'right 125 'down 126 'up 115 'home 119 'end 116 'page-up 121 'page-down
           114 'help 122 'f1 120 'f2 99 'f3 118 'f4 96 'f5 97 'f6 98 'f7 100 'f8 101 'f9 109 'f10
           103 'f11 111 'f12))
(define (mac-key->rally code) (hash-ref special-keys code #f))
