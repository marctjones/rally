#lang racket/base
;; Drag and drop (docs/DESIGN.md, and tree/drag.rkt for the values).
(require "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/action.rkt" "../../mechanisms/input.rkt" "../../mechanisms/touch.rkt"
         "../../tree/drag.rkt" "state.rkt" "route.rkt" "contacts.rkt" "overlays.rkt")
(provide (struct-out dragging) drag-pointer! root-drag-preview root-drag-over! aim! root-drag-leave! root-drop! end-drag! root-dragged
  root-drag-ended! drag-scroll!)

;; One drag at a time, whoever began it (rally #16). Its own begins with a left press that has moved, on the nearest
;; element there that drags something, unless an element claimed the press for itself (claim-press!). The press ends
;; then: what was pressed is pressed no more and gets no click. While it goes on, the pointer's events are the drag's,
;; and so are the keys: Escape ends it. When the pointer leaves the window, the host may hand the drag to the system
;; (drag-out). One from elsewhere, or that comes back, is told by the host with the same procedures the root's own use.

;; source: the element it began in, or #f for one from elsewhere; given: its drag, or #f; at: (cons x y) in the surface,
;; or #f while it is elsewhere; target, action: what takes it there, and how; out?: the system has it.
(struct dragging (source given data [actions #:mutable] [at #:mutable] [mods #:mutable] [target #:mutable] [action #:mutable]
                         [out? #:mutable] [scroll-at #:mutable] [preview-at #:auto #:mutable]
                         [pointer #:auto #:mutable]))      ; the id of the one that drags, #f in a drag from elsewhere
(define drag-start 5)            ; how far a press moves before it drags
(define drag-scroll-edge 20)     ; how near its edge what scrolls does so under a drag
(define drag-scroll-step 50)     ; ms from one step to the next

(define (drag-of el x y)
  (define own (property el 'drag))
  (define d (or (and own (perform #:default #f #:element el #:name 'drag own x y)) (call-hook el event drag element-type-drag #f x y)))
  (unless (or (not d) (drag? d)) (raise-result-error 'drag "(or/c #f drag?)" d))
  d)
(define (drop-target-of el) (or (property el 'drop) (call-hook el event drop element-type-drop #f)))

;; The pointer did something: #t when it was a drag's.
(define (drag-pointer! r type x y button mods e)
  (define d (root-dragging r))
  (define id (and (pointer-event? e) (pointer-event-id e)))
  (define c (and id (contact-with r id)))
  (define p (and c (contact-drag-from c)))
  (cond
    [(and d (or (dragging-out? d) (not (dragging-source d)))) #f]      ; the system tells of it
    [(and d id (not (eq? type 'pointer-leave)) (not (eqv? id (dragging-pointer d)))) #t]              ; another pointer than the one that drags
    [d (case type
         [(pointer-move)
          (unless (and (outside? r x y) (hand-out! r d)) (root-drag-over! r x y (dragging-data d) #:mods mods))
          #t]
         [(pointer-leave) (or (hand-out! r d) (root-drag-leave! r)) #t]
         [(pointer-up) (when (eq? button 'left) (end-drag! r (root-drop! r x y (dragging-data d) #:mods mods))) #t]
         [(wheel) #f]
         [else #t])]
    [(and p (eq? type 'pointer-move))
     (define el (still-in r (contact-element c)))
     (cond
       [(not el) (set-contact-drag-from! c #f) #f]
       [(> (max (abs (- x (car p))) (abs (- y (cdr p)))) drag-start)
        (set-contact-drag-from! c #f)
        (define-values (source given) (find-drag r el (car p) (cdr p)))
        (cond [given (begin-drag! r source given x y mods id) #t]
              [else #f])]
       [else #f])]
    [else (when (and c (memq type '(pointer-up pointer-down))) (set-contact-drag-from! c #f)) #f]))
;; Whether (x, y) is past the window, and over no popup of it that takes the pointer there.
(define (outside? r x y)
  (not (or (and (<= 0 x) (< x (root-width r)) (<= 0 y) (< y (root-height r)))
           (for/or ([o (in-list (root-overlays r))] #:unless ((of-kind? 'tooltip) o))
             (and (memq (overlay-element o) (root-surfaced r)) (rect-contains? (element-bounds (overlay-element o)) x y))))))
(define (find-drag r el x y)
  (let up ([a el])
    (cond [(not a) (values #f #f)]
          [else (define b (element-absolute-bounds a))
                (define d (and (element-enabled? a) (drag-of a (- x (rect-x b)) (- y (rect-y b)))))
                (if d (values a d) (up (element-parent a)))])))

(define (begin-drag! r source given x y mods id)
  (define preview (drag-preview given))
  (hide-tooltip! r)
  (release-captures! r)
  (set-root-contacts! r (hasheqv))
  (set-hover! r #f)
  (set-root-dragging! r (dragging source given (drag-dragged given) (drag-actions given) #f mods #f #f #f #f))
  (set-dragging-pointer! (root-dragging r) id)
  (when preview
    (define d (root-dragging r))
    (set-dragging-preview-at! d (preview-place x y))
    (root-open-overlay! r preview #:anchor (lambda () (dragging-preview-at d)) #:placement 'pointer #:kind 'tooltip #:from source))
  (root-drag-over! r x y (drag-dragged given) #:mods mods))

;; The host is offered the drag, once each time it leaves. It lets go of the preview, which the system shows from then.
(define (hand-out! r d)
  (define given (dragging-given d))
  (and (not (drag-within-window? given))
       ((root-drag-out r) given)
       (begin (set-dragging-out?! d #t) (root-drag-leave! r) (close-preview! r d) #t)))
(define (close-preview! r d)
  (define preview (and (dragging-given d) (drag-preview (dragging-given d))))
  (when (and preview (root-element-overlay r preview)) (root-close-overlay! r preview)))
;; The preview on show, for a host that gives the drag to the system.
(define (root-drag-preview r)
  (define d (root-dragging r))
  (define preview (and d (dragging-given d) (drag-preview (dragging-given d))))
  (and preview (root-element-overlay r preview) preview))
;; What shows what is dragged goes clear of the pointer.
(define (preview-place x y) (rect (+ x 12) (+ y 12) 0 0))

;; A drag is over (x, y). -> what a drop there would do, or #f. data and actions are for one from elsewhere; the root's
;; own has them.
(define (root-drag-over! r x y data #:actions [actions '(move copy)] #:mods [mods '()])
  (define d (the-drag! r data actions))
  (define at (cons x y))
  (move-preview! r d x y)
  (set-dragging-at! d at) (set-dragging-mods! d mods)
  (unless (dragging-scroll-at d) (set-dragging-scroll-at! d (+ (current-inexact-milliseconds) (* 4 drag-scroll-step))))
  (define-values (target action) (find-target r d))
  (aim! r d target action)
  action)
(define (the-drag! r data actions)
  (define d (or (root-dragging r)
                (let ([d (dragging #f #f data actions #f '() #f #f #f #f)]) (set-root-dragging! r d) d)))
  ;; what its source allows changes with the keys held
  (unless (dragging-source d) (set-dragging-actions! d actions))
  d)

;; The nearest element there that takes the drag, and how it would.
(define (find-target r d)
  (define at (dragging-at d))
  (define el (root-find r (car at) (cdr at) (lambda (el x y) (or (claims? el x y) (and (drop-target-of el) #t)))))
  (let up ([a el])
    (cond
      [(not a) (values #f #f)]
      [else
       (define t (and (element-enabled? a) (drop-target-of a)))
       (define action (and t (perform #:default #f #:element a #:name 'drop (drop-target-over t) (event-in a d))))
       (if (and action (memq action (dragging-actions d))) (values a action) (up (element-parent a)))])))
(define (event-in el d)
  (define b (element-absolute-bounds el))
  (drop-event (dragging-data d) (- (car (dragging-at d)) (rect-x b)) (- (cdr (dragging-at d)) (rect-y b))
              (dragging-actions d) (dragging-mods d)))
(define (aim! r d target action)
  (define was (dragging-target d))
  (set-dragging-target! d target) (set-dragging-action! d action)
  (unless (eq? was target)
    (when was
      (remove-state! was 'drop-target)
      (let ([t (drop-target-of was)]) (when t (perform #:element was #:name 'drop (drop-target-on-leave t)))))
    (when target (add-state! target 'drop-target))))

;; It is over the window no more. One from elsewhere is forgotten.
(define (root-drag-leave! r)
  (define d (root-dragging r))
  (when d
    (aim! r d #f #f)
    (set-dragging-at! d #f) (set-dragging-scroll-at! d #f)
    (unless (dragging-source d) (set-root-dragging! r #f)))
  (void))

;; It is dropped at (x, y): the target is told. -> the action done, or #f.
(define (root-drop! r x y data #:actions [actions '(move copy)] #:mods [mods '()])
  (define action (root-drag-over! r x y data #:actions actions #:mods mods))
  (define d (root-dragging r))
  (define target (and action (dragging-target d)))
  (when target
    (define e (event-in target d))
    (define on-drop (drop-target-on-drop (drop-target-of target)))
    (root-drag-leave! r)
    (perform #:element target #:name 'drop on-drop e action))
  (unless target (root-drag-leave! r))
  action)

;; The root's own drag is over; its source hears what was done. For a host, once the system says so.
(define (end-drag! r action)
  (define d (root-dragging r))
  (when d
    (root-drag-leave! r)
    (set-root-dragging! r #f)
    (close-preview! r d)
    (when (dragging-given d) (perform #:element (dragging-source d) #:name 'drag (drag-on-end (dragging-given d)) action))))
;; What is being dragged in or over r now, or #f.
(define (root-dragged r) (let ([d (root-dragging r)]) (and d (dragging-data d))))
(define (root-drag-ended! r action) (end-drag! r action) (void))

(define (move-preview! r d x y)
  (define preview (and (dragging-given d) (drag-preview (dragging-given d))))
  (when (and preview (overlay-of r preview))
    (set-dragging-preview-at! d (preview-place x y))
    (add-damage! r (element-bounds preview))
    ((root-request r))))

;; Held near the edge of what scrolls, a drag scrolls it: the nearest that takes a wheel's step there.
(define (drag-scroll! r now)
  (define d (root-dragging r))
  (when (and d (dragging-at d) (dragging-scroll-at d) (>= now (dragging-scroll-at d)))
    (set-dragging-scroll-at! d (+ now drag-scroll-step))
    (define x (car (dragging-at d))) (define y (cdr (dragging-at d)))
    (define (way at from len)
      (define edge (min drag-scroll-edge (/ len 4)))
      (cond [(<= from at (+ from edge)) -1] [(<= (- (+ from len) edge) at (+ from len)) 1] [else 0]))
    (define scrolled?
      (let up ([a (root-hit r x y)])
        (and a
             (let* ([o (element-absolute-bounds a)] [in-x (- x (rect-x o))] [in-y (- y (rect-y o))]
                    [t (drop-target-of a)] [area (and t ((drop-target-area t) in-x in-y))])
               (define (scroll-in? b)
                 (define-values (dx dy) (values (way x (rect-x b) (rect-w b)) (way y (rect-y b) (rect-h b))))
                 (and (not (and (zero? dx) (zero? dy))) (element-enabled? a)
                      (call-hook a event on-event element-type-on-event #f (make-wheel-event #:x in-x #:y in-y #:dx dx #:dy dy #:time now))))
               (or (and area (scroll-in? (rect-translate area (rect-x o) (rect-y o))))
                   (scroll-in? (element-damage-bounds a))
                   (up (element-parent a)))))))
    ;; what is under it may be something else now
    (when scrolled?
      (define-values (target action) (find-target r d))
      (aim! r d target action))))
