#lang racket/base
;; Sway as the checks drive it: a Wayland compositor that takes commands, so it can do what a person at a desktop does,
;; place a window, change a display's scale, close one. swaymsg finds the running one by SWAYSOCK. Its display is a window on
;; an X server of its own (Xvfb), whose DISPLAY is in RALLY_SWAY_DISPLAY: the pointer and the keys that xdotool makes there
;; are a mouse and a keyboard to sway. Its own `cursor set` is not: nothing hears a movement with a button down.
;;
;;   (sway?)   whether one is running and what drives it is there
;;   (sway! format v ...)   runs a command; raises with sway's answer when it fails
;;   (pointer! x y) (button! 'down n) (key! name)    a place on the screen, at scale 1; a key as xdotool names it
;;   (sway-window title) -> the window's node of `swaymsg -t get_tree`, or #f
;;   (node-content n) (node-floating? n)   where its content is on the screen (a rect), and whether it floats
(require racket/contract/base racket/math racket/string racket/system json "../../rally/private/base/geom.rkt")
(provide (contract-out [sway? (-> boolean?)]
                       [pointer! (-> real? real? void?)]
                       [button! (-> (or/c 'down 'up) exact-positive-integer? void?)]
                       [key! (-> string? void?)]
                       [sway! (->* (string?) #:rest list? void?)]
                       [sway-window (-> string? (or/c #f hash?))]
                       [node-content (-> hash? rect?)]
                       [node-floating? (-> hash? boolean?)]))

(define swaymsg (find-executable-path "swaymsg"))
(define xdotool (find-executable-path "xdotool"))
(define screen (getenv "RALLY_SWAY_DISPLAY"))
(define (sway?) (and swaymsg xdotool screen (getenv "SWAYSOCK") #t))
(define (x! . args)
  (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
    (putenv "DISPLAY" screen)
    (unless (apply system* xdotool args) (error 'sway "xdotool ~a failed" (string-join args)))))
(define (pointer! x y) (x! "mousemove" (number->string (exact-round x)) (number->string (exact-round y))))
(define (button! way n) (x! (if (eq? way 'down) "mousedown" "mouseup") (number->string n)))
(define (key! name) (x! "key" name))
(define (ask . args)
  (define out (open-output-string))
  (parameterize ([current-output-port out] [current-error-port out]) (apply system* swaymsg args))
  (get-output-string out))
(define (sway! fmt . args)
  (define command (apply format fmt args))
  (define said (ask "-r" "--" command))
  (unless (for/and ([r (in-list (string->jsexpr said))]) (hash-ref r 'success #f))
    (error 'sway! "~a: ~a" command (string-trim said))))

(define (sway-window title)
  (let find ([n (string->jsexpr (ask "-r" "-t" "get_tree"))])
    (if (and (equal? (hash-ref n 'name #f) title) (exact-integer? (hash-ref n 'pid #f)))
        n
        (for/or ([c (in-list (append (hash-ref n 'nodes) (hash-ref n 'floating_nodes)))]) (find c)))))
(define (json->rect h) (rect (hash-ref h 'x) (hash-ref h 'y) (hash-ref h 'width) (hash-ref h 'height)))
(define (node-content n)
  (define outer (json->rect (hash-ref n 'rect))) (define inner (json->rect (hash-ref n 'window_rect)))
  (rect (+ (rect-x outer) (rect-x inner)) (+ (rect-y outer) (rect-y inner)) (rect-w inner) (rect-h inner)))
(define (node-floating? n) (equal? (hash-ref n 'type) "floating_con"))
