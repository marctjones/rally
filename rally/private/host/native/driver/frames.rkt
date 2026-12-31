#lang racket/base
;; A window's frames: the tree painted and presented, in the window and on the popups that are the backend's; and what the backend is told
;; after one: the pointer's shape, the input method, secure input.
(require racket/list racket/match "../../../base/geom.rkt" "../../../tree/element.rkt" "../../../runtime/root.rkt" (only-in "../../../runtime/root/effects.rkt" dark-theme?)
         (only-in "../../../mechanisms/accessibility.rkt" element-semantics) (only-in "../../../tree/semantics.rkt" semantics-states)
         "../../../drawing/current-backend.rkt" "../../../drawing/drawing-backend.rkt" "../backend.rkt" "../placement.rkt" "work.rkt" "window.rkt")
(provide nowhere popup-host-of new-frame render! note-seen! update-cursor! update-secure-input! end-secure-input! native-window-render! native-window-frame-times)

(define nowhere -1e9)   ; not just outside the window, where a popup may be

;; The root's popups, on the backend's: one is asked to move only when what places it has changed.
(define (popup-host-of nw p)
  (define h (native-window-handle nw))
  (popup-host (lambda () ((popup-surfaces-room p) h))
              (lambda (el anchor w ht placement direction margins)
                (define asked (list anchor (points w) (points ht) placement direction margins))
                (define s (hash-ref (native-window-popups nw) el #f))
                (cond
                  [(not s) (set-native-window-popups! nw (hash-set (native-window-popups nw) el
                                                                   (shown (apply (popup-surfaces-open! p) h asked) asked #f)))]
                  [(not (equal? asked (shown-asked s)))
                   (apply (popup-surfaces-place! p) (shown-handle s) asked)
                   (set-shown-asked! s asked)])
                ((popup-surfaces-position p) (shown-handle (hash-ref (native-window-popups nw) el))))
              (lambda (el)
                (define s (hash-ref (native-window-popups nw) el #f))
                (set-native-window-popups! nw (hash-remove (native-window-popups nw) el))
                (when s ((popup-surfaces-close! p) (shown-handle s))))))

;; w and h are the root's whole points.
(define (ensure-frame! nw w h s)
  (unless (frame-of? (native-window-frame nw) w h s)
    (define b (native-window-backend nw))
    (set-native-window-frame! nw (new-frame w h s (backend-frame-kinds b) #:old (native-window-frame nw) #:pixels (pixels-from (backend-window-pixels! b) (native-window-handle nw))))))
;; A frame for w x h points, of a kind the backend shows. old: one whose memory it may take over; a host copies what it presents. pixels: #f, or a
;; procedure that gives the backend's own memory for a frame of so many pixels, wide and high, which it need not copy
(define (new-frame w h s kinds #:transparent? [transparent? #f] #:old [old #f] #:pixels [give (lambda (wide high) #f)])
  (define-values (wide high) (values (pixels w s) (pixels h s)))
  ((drawing-backend-make-frame (current-drawing-backend)) wide high s transparent? kinds old (lambda () (give wide high))))
(define ((pixels-from pixels! handle) wide high) (and pixels! (pixels! handle wide high)))
(define (pixels v s) (inexact->exact (ceiling (* s v))))
(define (frame-of? f w h s) (and f (= (frame-wide f) (pixels w s)) (= (frame-high f) (pixels h s)) (= (frame-scale f) s)))
;; Paints damage on f and presents that, by (paint f damage) and (present f damage), which answer #f when the texture f is
;; on is lost, as memory never is: then all is painted on a frame of pixels in memory, which stays. -> the frame that was presented
(define (paint-and-present f damage all paint present)
  (cond
    [(and (paint f damage) (or (present f damage) (frame-stride f))) f]
    [else
     (define in-memory (new-frame (rect-w all) (rect-h all) (frame-scale f) '() #:transparent? (frame-transparent? f)))
     (paint in-memory (list all))
     (present in-memory (list all))
     in-memory]))

;; What the frame changed in the popups that are the backend's.
(define (render-popups! nw s)
  (define r (native-window-root nw))
  (for* ([d (in-list (root-popup-damage r))]
         [el (in-value (car d))]
         [p (in-value (hash-ref (native-window-popups nw) el #f))] #:when p)   ; none where the root was given another popup host
    (define b (element-bounds el))
    (match-define (list _ own-w own-h _ _ (list left top right bottom)) (shown-asked p))
    (define-values (w h) (values (+ own-w left right) (+ own-h top bottom)))
    (define-values (x y) (values (- (rect-x b) left) (- (rect-y b) top)))   ; the corner of the popup, in the window's points
    (define backend (native-window-backend nw))
    (define old? (frame-of? (shown-frame p) w h s))
    (define all (rect 0 0 w h))
    (define damage (if old? (for/list ([c (in-list (cdr d))]) (rect-translate c (- x) (- y))) (list all)))
    (set-shown-frame! p
      (paint-and-present (if old? (shown-frame p) (new-frame w h s (backend-popup-frame-kinds backend) #:transparent? #t #:pixels (pixels-from (popup-surfaces-pixels! (backend-popups backend)) (shown-handle p)))) damage all
                         (lambda (f rects) (root-paint-popup! r el f (for/list ([c (in-list rects)]) (rect-translate c x y))))
                         (lambda (f rects) ((popup-surfaces-present! (backend-popups backend)) (shown-handle p) f rects))))))

;; A window that nobody can see, minimized or covered, keeps no pixels of its own: they are 15 MB for 2400 x 1600 (#430). Its tree goes on, with
;; all but the painting, and all of it is painted when it can be seen again.
(define (note-seen! nw seen?)
  (set-native-window-unseen?! nw (not seen?))
  (if seen?
      (request! nw)
      (set-native-window-frame! nw #f)))

;; One frame: style, layout, paint the damage, present it.
(define (render! nw)
  (set-native-window-pending?! nw #f)
  (unless (native-window-closed? nw)
    (define b (native-window-backend nw)) (define h (native-window-handle nw))
    (define r (native-window-root nw))
    (define t0 (current-inexact-milliseconds))
    (define-values (w ht) ((backend-window-size b) h))
    (define s ((backend-window-scale b) h))
    (root-resize! r (points w) (points ht) s)
    ;; the frame is new where the size is, for which the root repaints all, and where the window can be seen again
    (define again? (not (or (native-window-frame nw) (native-window-unseen? nw))))
    (unless (native-window-unseen? nw) (ensure-frame! nw (points w) (points ht) s))
    (define changed (root-frame! r))
    (define damage (cond [(native-window-unseen? nw) '()] [again? (list (rect 0 0 (points w) (points ht)))] [else changed]))
    (tell-tone! nw)
    (set-native-window-damage! nw damage)
    (set-native-window-frames! nw (add1 (native-window-frames nw)))
    (unless (and (null? damage) (null? (root-popup-damage r)))
      (render-popups! nw s)
      (unless (null? damage)
        (set-native-window-frame! nw
          (paint-and-present (native-window-frame nw) damage (rect 0 0 (points w) (points ht))
                             (lambda (f rects) (root-paint! r f rects))
                             (lambda (f rects) ((backend-window-present! b) h f rects)))))
      (set-native-window-times! nw (take-up-to (cons (- (current-inexact-milliseconds) t0) (native-window-times nw)) 240)))
    (update-input-method! nw)
    (update-secure-input! nw #:look-again? #t)
    (update-cursor! nw)))

;; The title bar is dark with a dark theme and light with a light one, also where the desktop's look is the other (rally #575).
(define (tell-tone! nw)
  (define t (root-current-theme (native-window-root nw)))
  (unless (eq? t (native-window-toned nw))
    (set-native-window-toned! nw t)
    ((backend-window-set-dark! (native-window-backend nw)) (native-window-handle nw) (dark-theme? t))))

;; After the pointer's own events, and after a frame, which may have put something else under a pointer at rest.
(define (update-cursor! nw)
  (unless (native-window-closed? nw)
    (define shape (root-cursor (native-window-root nw)))
    (unless (eq? shape (native-window-cursor nw))
      (set-native-window-cursor! nw shape)
      ((backend-window-set-cursor! (native-window-backend nw)) (native-window-handle nw) shape))))

;; The input method is on while a text input has the focus, its candidate window beside the caret
;; (root-caret-rect), or beside the element when it keeps no caret rectangle.
(define (update-input-method! nw)
  (define b (native-window-backend nw)) (define h (native-window-handle nw))
  (define f (root-focused (native-window-root nw)))
  (define text? (and f (eq? (element-type-role (element-type f)) 'text-input)))
  ;; from one text input to another it is turned off and on, so that no composition goes along (rally #44)
  (when (and text? (native-window-typed nw) (not (eq? f (native-window-typed nw)))) ((backend-window-set-input-enabled! b) h #f))
  (set-native-window-typed! nw (and text? f))
  ((backend-window-set-input-enabled! b) h (and text? #t))
  (when text? ((backend-window-set-input-rect! b) h (or (root-caret-rect (native-window-root nw)) (element-absolute-bounds f)))))

;; While a password field has the focus, no other program is to see the keys. Told as soon as the focus has moved, before
;; the next key; a field may also become one, or stop being one, which a frame shows.
(define (update-secure-input! nw #:look-again? [again? #f])
  (define tell! (backend-window-set-secure-input! (native-window-backend nw)))
  (define was (native-window-secure nw))
  (define f (root-focused (native-window-root nw)))
  (when (and tell! (not (native-window-closed? nw)) (or again? (not was) (not (eq? f (car was)))))
    (define secure? (and f (memq 'protected (semantics-states (element-semantics f))) #t))
    (set-native-window-secure! nw (cons f secure?))
    (unless (eq? secure? (and was (cdr was))) (tell! (native-window-handle nw) secure?))))
(define (end-secure-input! nw)
  (define was (native-window-secure nw))
  (set-native-window-secure! nw #f)
  (when (and was (cdr was)) ((backend-window-set-secure-input! (native-window-backend nw)) (native-window-handle nw) #f)))

(define (take-up-to l n) (if (> (length l) n) (take l n) l))
(define (native-window-render! nw) (in-settings (native-window-settings nw) (lambda () (render! nw))))
(define (native-window-frame-times nw) (native-window-times nw))
