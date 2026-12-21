#lang racket/base
;; Input events (layer 2; design §8): one flat, host-neutral struct. A host turns its platform's
;; events into these once (wheel units, click counts and key names normalised here, above the
;; host), and the root routes them: to the element under the pointer or with the focus, then up
;; through its ancestors (bubbling) until a handler answers #t.
;;
;;   type      'pointer-down 'pointer-up 'pointer-move 'pointer-leave 'wheel 'click
;;             'key-down 'key-up 'char 'focus 'blur
;;   x y       pointer position in the receiving element's coordinates (set as the event bubbles)
;;   button    'left 'right 'middle or #f;  clicks: 1, 2 or 3
;;   key       a char or a symbol ('tab 'enter 'escape 'left 'right 'up 'down 'home 'end 'backspace
;;             'delete 'space ...);  mods: a list of 'shift 'control 'alt 'meta
;;   dx dy     wheel steps
(provide (struct-out ev) make-ev ev-at mod?)

(struct ev (type x y button clicks key mods dx dy time) #:transparent)

(define (make-ev type #:x [x 0] #:y [y 0] #:button [button #f] #:clicks [clicks 1] #:key [key #f]
                 #:mods [mods '()] #:dx [dx 0] #:dy [dy 0] #:time [time (current-inexact-milliseconds)])
  (ev type x y button clicks key mods dx dy time))

;; e with its position moved to (x, y).
(define (ev-at e x y) (struct-copy ev e [x x] [y y]))
(define (mod? e m) (and (memq m (ev-mods e)) #t))

;; The platform's shortcut modifier: Command ('meta) on macOS, Control elsewhere.
(provide shortcut-mod shortcut? current-clipboard)
(define shortcut-mod (if (eq? (system-type 'os) 'macosx) 'meta 'control))
(define (shortcut? e) (mod? e shortcut-mod))

;; The clipboard a control copies to and pastes from: a procedure, (clip) gives the text or #f,
;; (clip s) sets it. A host installs the system's; the default keeps the text in memory, so
;; headless tests copy and paste.
(define current-clipboard
  (make-parameter
   (let ([text #f])
     (case-lambda [() text] [(s) (set! text s)]))))
