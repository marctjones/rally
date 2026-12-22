#lang racket/base
;; Input events (layer 2; design §8): host-neutral structs. A host turns its platform's events
;; into these once (wheel units, click counts and key names normalised here, above the host), and
;; the root routes them: to the element under the pointer or with the focus, then up through its
;; ancestors (bubbling) until a handler answers #t.
;;
;;   pointer-event  type x y button clicks mods time device id pressure
;;       type: 'pointer-down 'pointer-up 'pointer-move 'pointer-leave 'click 'context-menu
;;       x y: the position in the receiving element's coordinates (set as the event bubbles)
;;       button: 'left 'right 'middle or #f;  clicks: 1, 2 or 3
;;       device: 'mouse 'touch 'pen;  id: which finger or pen, of those down at once; 0 for a mouse
;;       pressure: 0 to 1, or #f from a device that measures none
;;   wheel-event  x y dx dy mods time phase      dx dy: wheel steps, each wheel-step pixels to scroll, and
;;       parts of one: a wheel's notch is wheel-notch steps, and a trackpad's pixels are divided by wheel-step
;;       phase: 'began 'changed 'ended while fingers scroll, 'momentum after they let go, #f for a notched wheel
;;   key-event  type key mods time
;;       type: 'key-down 'key-up 'char;  key: a character (the space bar's is #\space) or one of
;;       keys.rkt's named-keys ('tab 'enter 'escape 'left ...)
;;   focus-event  type                           type: 'focus 'blur
;;   text-event  type text start length time     text from an input method, not a key:
;;       type 'compose: the composition so far (Japanese before conversion, a dead key's accent),
;;       drawn inline at the caret; "" ends it. start, length: its selected part, in characters.
;;       type 'commit: text to insert (the composition's result); start and length are 0.
;;   edit-event  type time                       an editing command chosen from a menu, for the element with the
;;       focus: 'copy 'cut 'paste 'select-all 'undo 'redo. An element that edits text answers #t; when none
;;       does, the application's own command runs (root.rkt's root-perform!)
;;   mods: a list of 'shift 'control 'alt 'meta
;;
;; More fields may come, so an event is matched by field, (struct* pointer-event ([type 'click] [x x])), and made with
;; the make- function of its kind; one matched or made by position does not compile (private/event-struct.rkt, #360).
;; No host says the device, the pressure or the phase yet: 'mouse and #f until touch and pen are built (#360).
;;
;; event-type, event-mods and event-time read any of them; event-at moves a positioned one.
(require racket/contract/base (only-in "keys.rkt" current-key-os key-mods-on key/c)
         "private/event-struct.rkt")
(define mods/c (listof (or/c 'shift 'control 'alt 'meta)))
;; What a pointer is, how hard it presses, and where in a scroll a wheel's event is.
(define device/c (or/c 'mouse 'touch 'pen))
(define pressure/c (or/c #f (real-in 0 1)))
(define wheel-phase/c (or/c #f 'began 'changed 'ended 'momentum))
(provide (contract-out
          [device/c flat-contract?]
          [pressure/c flat-contract?]
          [wheel-phase/c flat-contract?]
          [wheel-step (and/c real? positive?)]
          [wheel-notch (and/c real? positive?)]
          [event? (-> any/c boolean?)]
          [event-type (-> event? symbol?)]
          [event-mods (-> event? (listof symbol?))]
          [event-time (-> event? real?)]
          [event-x (-> event? real?)]
          [event-y (-> event? real?)]
          [event-at (-> event? real? real? event?)]
          [mod? (-> event? symbol? boolean?)]
          [make-pointer-event (->* (symbol?) (#:x real? #:y real? #:button (or/c #f symbol?)
                                              #:clicks exact-nonnegative-integer? #:mods mods/c #:time real?
                                              #:device device/c #:id exact-nonnegative-integer? #:pressure pressure/c)
                                   pointer-event?)]
          [make-wheel-event (->* () (#:x real? #:y real? #:dx real? #:dy real? #:mods mods/c #:time real?
                                     #:phase wheel-phase/c)
                                 wheel-event?)]
          [make-key-event (->* (symbol? key/c) (#:mods mods/c #:time real?) key-event?)]
          [make-focus-event (-> (or/c 'focus 'blur) focus-event?)]
          [make-text-event (->* ((or/c 'compose 'commit) string?)
                                (#:start exact-nonnegative-integer? #:length exact-nonnegative-integer? #:time real?)
                                text-event?)]
          [make-edit-event (->* (symbol?) (#:time real?) edit-event?)]))

(define-event-struct pointer-event (type x y button clicks mods time device id pressure)
  #:constructor pointer #:make make-pointer-event)
(define-event-struct wheel-event (x y dx dy mods time phase) #:constructor wheel #:make make-wheel-event)
(define-event-struct key-event (type key mods time) #:constructor key #:make make-key-event)
(define-event-struct focus-event (type) #:constructor focus #:make make-focus-event)
(define-event-struct text-event (type text start length time) #:constructor text #:make make-text-event)
(define-event-struct edit-event (type time) #:constructor edit #:make make-edit-event)

;; A wheel's steps, the one measure of scrolling that hosts give and elements take.
(define wheel-step 16)   ; pixels
(define wheel-notch 3)   ; steps

(define (now) (current-inexact-milliseconds))
(define (make-pointer-event type #:x [x 0] #:y [y 0] #:button [button #f] #:clicks [clicks 1]
                            #:mods [mods '()] #:time [time (now)]
                            #:device [device 'mouse] #:id [id 0] #:pressure [pressure #f])
  (pointer type x y button clicks mods time device id pressure))
(define (make-wheel-event #:x [x 0] #:y [y 0] #:dx [dx 0] #:dy [dy 0] #:mods [mods '()] #:time [time (now)]
                          #:phase [phase #f])
  (wheel x y dx dy mods time phase))
(define (make-key-event type k #:mods [mods '()] #:time [time (now)]) (key type k mods time))
(define (make-focus-event type) (focus type))
(define (make-text-event type s #:start [start 0] #:length [length 0] #:time [time (now)])
  (text type s start length time))
(define (make-edit-event type #:time [time (now)]) (edit type time))

(define (event? v) (or (pointer-event? v) (wheel-event? v) (key-event? v) (focus-event? v) (text-event? v) (edit-event? v)))
(define (event-type e)
  (cond [(pointer-event? e) (pointer-event-type e)] [(wheel-event? e) 'wheel]
        [(key-event? e) (key-event-type e)] [(text-event? e) (text-event-type e)]
        [(edit-event? e) (edit-event-type e)] [else (focus-event-type e)]))
(define (event-mods e)
  (cond [(pointer-event? e) (pointer-event-mods e)] [(wheel-event? e) (wheel-event-mods e)]
        [(key-event? e) (key-event-mods e)] [else '()]))
(define (event-time e)
  (cond [(pointer-event? e) (pointer-event-time e)] [(wheel-event? e) (wheel-event-time e)]
        [(key-event? e) (key-event-time e)] [(text-event? e) (text-event-time e)]
        [(edit-event? e) (edit-event-time e)] [else (now)]))
(define (event-x e) (cond [(pointer-event? e) (pointer-event-x e)] [(wheel-event? e) (wheel-event-x e)] [else 0]))
(define (event-y e) (cond [(pointer-event? e) (pointer-event-y e)] [(wheel-event? e) (wheel-event-y e)] [else 0]))

;; e with its position moved to (x, y); an event without one is returned as it is.
(define (event-at e x y)
  (cond [(pointer-event? e) (struct-copy pointer-event e [x x] [y y])]
        [(wheel-event? e) (struct-copy wheel-event e [x x] [y y])]
        [else e]))
(define (mod? e m) (and (memq m (event-mods e)) #t))

;; The modifier that is Mod on the system whose conventions hold (keys.rkt), as a host sends it: Command ('meta) on
;; macOS, Control elsewhere. A key binding is written with 'meta, which is Mod everywhere.
(provide shortcut-mod shortcut? current-clipboard
         (contract-out (struct clipboard ([read (-> (-> (or/c #f string?) any) any)]
                                          [write (-> string? any)]))
                       [memory-clipboard (->* () ((or/c #f string?)) clipboard?)]
                       [set-system-clipboard! (-> clipboard? void?)]
                       [call-with-clipboard-text (-> (-> (or/c #f string?) any) any)]
                       [copy-to-clipboard! (-> string? any)]))
(define (shortcut-mod) (car (key-mods-on '(meta) (current-key-os))))
(define (shortcut? e) (mod? e (shortcut-mod)))

;; The clipboard an element copies to and pastes from. (read on-text) calls on-text once with the text
;; or #f: at once, or later, when a system must first ask the program that owns it (rally #61). Nothing
;; reads it any other way. (write s) sets it. A program or a test may set its own.
(struct clipboard (read write))
;; One that keeps the text in memory and answers at once.
(define (memory-clipboard [text #f])
  (clipboard (lambda (on-text) (on-text text)) (lambda (s) (set! text s))))
;; The one current-clipboard has at first: the system's, once a host has installed that
;; (set-system-clipboard!, when the host starts, rally #184), and before then, as in a tree with no
;; window, one in memory.
(define system-clipboard (memory-clipboard))
(define (set-system-clipboard! c) (set! system-clipboard c))
(define current-clipboard
  (make-parameter (clipboard (lambda (on-text) ((clipboard-read system-clipboard) on-text))
                             (lambda (s) ((clipboard-write system-clipboard) s)))))
(define (call-with-clipboard-text on-text) ((clipboard-read (current-clipboard)) on-text))
(define (copy-to-clipboard! s) ((clipboard-write (current-clipboard)) s))