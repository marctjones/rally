#lang racket/base
;; The native host driver (layer 3; design §5): everything a window needs that is the same on every
;; OS, over a backend (backend.rkt) that has only the OS calls. Per window it owns the root, the
;; frame bitmap at the window's scale, frame pacing and the accessibility session; for the process
;; it runs one loop that drains the backend's events and the roots' deadlines.
;;
;;   (open-native-window b tree #:title s #:width w #:height h #:theme t) -> native-window
;;       t: a theme or a thunk giving one, as make-root takes; with #:follow-appearance a procedure
;;       ('light or 'dark -> theme), the window follows the desktop's light and dark mode.
;;   (native-window-root w)  (native-window-close! w)  (native-window-render! w)
;;   (native-host-run! b)    runs the loop on this thread until b's last window closes
;;   (native-host-step! b #:timeout s)  one turn of it;  (open-windows b)
;;   (native-window-frame-times w)  milliseconds of the last frames (style, layout, paint, present),
;;                                  newest first, for the frame-time comparison
;;
;; Frames: a root asks for a frame (its #:request-frame), the driver asks the backend once
;; (window-request-frame!), and the backend's frame clock answers with a host-frame event, so a
;; burst of input costs one frame per vsync. render! is also the render-now a backend may call
;; inside an OS callback (live resize).
(require racket/contract/base racket/list racket/class racket/draw
         "../../geom.rkt" "../../gfx.rkt" "../../theme.rkt" "../../element.rkt" "../../root.rkt"
         "../../accessibility-bridge.rkt" "backend.rkt")

(struct native-window (backend handle root [bitmap #:mutable] [pending? #:mutable]
                       [closed? #:mutable] [times #:mutable] [session #:mutable] follow))

(provide
 (contract-out
  [open-native-window (->* (backend? element?)
                           (#:title string? #:width real? #:height real? #:theme any/c
                            #:follow-appearance (or/c #f (-> (or/c 'light 'dark) any/c)))
                           native-window?)]
  [native-window? (-> any/c boolean?)]
  [native-window-root (-> native-window? root?)]
  [native-window-handle (-> native-window? any/c)]
  [native-window-close! (-> native-window? void?)]
  [native-window-render! (-> native-window? void?)]
  [native-window-frame-times (-> native-window? (listof real?))]
  [native-host-run! (->* (backend?) (#:until (-> boolean?)) void?)]
  [native-host-step! (->* (backend?) (#:timeout (or/c #f (>=/c 0))) void?)]
  [open-windows (-> backend? (listof native-window?))]))

;; handle -> native-window, for the windows open in this process
(define windows (make-hasheq))
(define started (make-hasheq))   ; backend -> #t once started

(define (open-native-window b tree #:title [title "Rally"] #:width [w 640] #:height [h 480]
                            #:theme [theme #f] #:follow-appearance [follow #f])
  (unless (hash-ref started b #f) ((backend-start! b)) (hash-set! started b #t))
  (define nw-box (box #f))
  (define (render-now) (let ([nw (unbox nw-box)]) (when nw (render! nw))))
  (define handle ((backend-open-window b) title w h render-now))
  (define-values (cw ch) ((backend-window-size b) handle))
  (define scale ((backend-window-scale b) handle))
  (define t (if follow (follow ((backend-appearance b))) theme))
  (define r (make-root tree #:width (max 1 cw) #:height (max 1 ch) #:scale scale #:theme t
                       #:request-frame (lambda () (request! (unbox nw-box)))))
  (define nw (native-window b handle r #f #f #f '() #f follow))
  (set-box! nw-box nw)
  (hash-set! windows handle nw)
  (attach-bridge! nw)
  (request! nw)
  nw)

(define (request! nw)
  (when (and nw (not (native-window-pending? nw)) (not (native-window-closed? nw)))
    (set-native-window-pending?! nw #t)
    ((backend-window-request-frame! (native-window-backend nw)) (native-window-handle nw))))

;; The accessibility bridge, when the backend has one: the session diffs the tree after each frame
;; and hands the changes to the backend's adapter.
(define (attach-bridge! nw)
  (define r (native-window-root nw))
  (define (full)
    (define got #f)
    (define s (attach-accessibility! r (lambda (u) (set! got u))))
    (detach-accessibility! s)
    got)
  (define adapter ((backend-window-attach-accessibility! (native-window-backend nw)) (native-window-handle nw) full))
  (when adapter (set-native-window-session! nw (attach-accessibility! r adapter))))

;; w and h are points, which a backend may give as flonums (AppKit's are): the bitmap's are whole.
(define (ensure-bitmap! nw w h s)
  (define bw (max 1 (inexact->exact (ceiling w)))) (define bh (max 1 (inexact->exact (ceiling h))))
  (define bm (native-window-bitmap nw))
  (unless (and bm (= (send bm get-width) bw) (= (send bm get-height) bh) (= (send bm get-backing-scale) s))
    (set-native-window-bitmap! nw (make-bitmap bw bh #f #:backing-scale s))))

;; One frame: style, layout, paint the damage into the frame bitmap, present it.
(define (render! nw)
  (set-native-window-pending?! nw #f)
  (unless (native-window-closed? nw)
    (define b (native-window-backend nw)) (define h (native-window-handle nw))
    (define r (native-window-root nw))
    (define t0 (current-inexact-milliseconds))
    (define-values (w ht) ((backend-window-size b) h))
    (define s ((backend-window-scale b) h))
    (root-resize! r (max 1 w) (max 1 ht) s)
    (ensure-bitmap! nw w ht s)
    (define damage (root-frame! r))
    (unless (null? damage)
      (define g (image-gfx (native-window-bitmap nw)))
      (define ground (theme-color (element-theme (root-element r)) 'window))
      (for ([d (in-list damage)]) (fill-rect! g ground (rect-x d) (rect-y d) (rect-w d) (rect-h d)))
      (root-paint! r g damage)
      ((backend-window-present! b) h (native-window-bitmap nw) damage)
      (set-native-window-times! nw (take-up-to (cons (- (current-inexact-milliseconds) t0) (native-window-times nw)) 240)))
    (update-input-method! nw)))

;; The input method is on while a text input has the focus, its candidate window beside the caret
;; (root-caret-rect), or beside the element when it keeps no caret rectangle.
(define (update-input-method! nw)
  (define b (native-window-backend nw)) (define h (native-window-handle nw))
  (define f (root-focused (native-window-root nw)))
  (define text? (and f (eq? (element-type-role (element-type f)) 'text-input)))
  ((backend-window-set-input-enabled! b) h (and text? #t))
  (when text? ((backend-window-set-input-rect! b) h (or (root-caret-rect (native-window-root nw)) (element-absolute-bounds f)))))

(define (take-up-to l n) (if (> (length l) n) (take l n) l))
(define (native-window-render! nw) (render! nw))
(define (native-window-frame-times nw) (native-window-times nw))

(define (native-window-close! nw)
  (unless (native-window-closed? nw)
    (set-native-window-closed?! nw #t)
    (define s (native-window-session nw))
    (when s (detach-accessibility! s))
    ((backend-window-close! (native-window-backend nw)) (native-window-handle nw))
    (hash-remove! windows (native-window-handle nw)))
  (void))

;; ---- events --------------------------------------------------------------------------------

(define (window-of handle) (hash-ref windows handle #f))

(define (dispatch! e)
  (cond
    [(host-appearance? e)
     (for ([nw (in-hash-values windows)] #:when (native-window-follow nw))
       (root-set-theme! (native-window-root nw) ((native-window-follow nw) (host-appearance-mode e))))]
    [else
     (define nw (window-of (event-window e)))
     (when nw
       (define r (native-window-root nw))
       (cond
         [(host-frame? e) (render! nw)]
         [(host-resize? e) (request! nw)]
         [(host-close? e) (native-window-close! nw)]
         [(host-pointer? e)
          (root-pointer! r (host-pointer-type e) (host-pointer-x e) (host-pointer-y e)
                         #:button (or (host-pointer-button e) 'left) #:clicks (max 1 (host-pointer-clicks e))
                         #:mods (host-pointer-mods e))]
         [(host-wheel? e)
          (root-pointer! r 'wheel (host-wheel-x e) (host-wheel-y e) #:dx (host-wheel-dx e) #:dy (host-wheel-dy e)
                         #:mods (host-wheel-mods e))]
         [(host-key? e) (root-key! r (host-key-type e) (host-key-key e) #:mods (host-key-mods e))]
         [(host-text? e) (text-input! r e)]
         [(host-focus? e) (void)]
         ;; a menu-bar.rkt command's action (the backend passes it as the id)
         [(host-menu? e) (let ([a (host-menu-id e)]) (when (procedure? a) (a)))]
         [(host-accessibility-action? e)
          (define s (native-window-session nw))
          ;; AccessKit's click is press, toggle or select, whichever the node has
          (define a (host-accessibility-action-action e))
          (when s
            (for/or ([act (in-list (if (memq a '(press click)) '(press toggle select) (list a)))])
              (accessibility-action! s (host-accessibility-action-id e) act (host-accessibility-action-arg e))))]))]))

(define (event-window e)
  (cond [(host-pointer? e) (host-pointer-window e)] [(host-wheel? e) (host-wheel-window e)]
        [(host-key? e) (host-key-window e)] [(host-text? e) (host-text-window e)]
        [(host-resize? e) (host-resize-window e)] [(host-frame? e) (host-frame-window e)]
        [(host-close? e) (host-close-window e)] [(host-focus? e) (host-focus-window e)]
        [(host-menu? e) (host-menu-window e)] [(host-accessibility-action? e) (host-accessibility-action-window e)]
        [else #f]))

;; An input method's composition and committed text go to the focused element, which draws the
;; composition inline.
(define (text-input! r e)
  (root-text-input! r (host-text-type e) (host-text-text e) #:start (host-text-start e) #:length (host-text-length e)))

;; ---- the loop -------------------------------------------------------------------------------

(define (next-deadline b)
  (for/fold ([d #f]) ([nw (in-list (open-windows b))])
    (define x (root-next-deadline (native-window-root nw)))
    (if (and x (or (not d) (< x d))) x d)))

;; One turn: wait for the backend or the earliest deadline (or timeout seconds), then run both.
(define (native-host-step! b #:timeout [timeout #f])
  (define d (next-deadline b))
  (sync/timeout timeout
                ((backend-event-evt b))
                (if d (alarm-evt d) never-evt))
  (for-each dispatch! ((backend-pump! b)))
  (define now (current-inexact-milliseconds))
  (for ([nw (in-list (open-windows b))])
    (define x (root-next-deadline (native-window-root nw)))
    (when (and x (<= x now)) (root-tick! (native-window-root nw) now))))

(define (open-windows b)
  (for/list ([nw (in-hash-values windows)] #:when (eq? (native-window-backend nw) b)) nw))
(define (native-host-run! b #:until [done? (lambda () (null? (open-windows b)))])
  (let loop ()
    (unless (done?)
      (native-host-step! b)
      (loop))))
