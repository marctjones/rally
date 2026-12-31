#lang racket/base
;; One frame: styles, then layout, then the overlays' places, then the damage. root-paint! (paint.rkt) draws it.
(require racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/layout.rkt" "../../mechanisms/style.rkt"
         "../../drawing/theme.rkt" "../../drawing/display-difference.rkt" "state.rkt" "scene.rkt" "damage.rkt" "effects.rkt" "glass.rkt" "paint.rkt"
         "leaving.rkt" "popups.rkt" "open.rkt")
(provide root-needs-frame? root-resize! root-frame! root-natural-size)

;; The elements marked for paint that are damaged only where they draw something else than they did
;; (#:damage-differences?), each with where it was when it was marked: once a frame's layout is done, its painter
;; runs, the new list is compared with the kept one, which is what is on screen, and the difference is damage. One
;; that is no longer shown keeps no list, since something else is on screen in its place.
(define (damage-differences! r)
  (define marked (root-differing r))
  (set-root-differing! r '())
  (for ([m (in-list (remove-duplicates marked eq? #:key car))])
    (define el (car m))
    (cond
      [(not (and (still-in r el) (element-shown? el) (element-painted el)))
       (set-element-painted! el #f)
       (for ([n (in-list marked)] #:when (eq? (car n) el)) (add-damage! r (cdr n)))
       (when (still-in r el) (note-damage! r el))]
      [(flag? el 'paint)
       (define b (element-bounds el)) (define at (element-absolute-bounds el)) (define seen (drawn-ink r el))
       (define was (element-painted el))
       (define now (call-with-theme (element-theme el) (lambda () (record-element el (root-surface r)))))
       (keep-painted! el now)
       (define all (grown (rect 0 0 (rect-w b) (rect-h b)) (effect-overflow (effect-of r el))))
       (for ([d (in-list (append (display-difference (painted-under was) (painted-under now) all)
                                 (display-difference (painted-over was) (painted-over now) all)))])
         (add-damage! r (rect-intersect seen (rect-translate d (rect-x at) (rect-y at)))))
       ;; the elements in it may draw by what it is, so each that draws is painted again
       (for ([k (in-list (element-descendants el))])
         (define kept (element-painted k))
         (when (and kept (pair? (painted-ops kept))) (add-damage! r (element-damage-bounds k))))])))
;; Lays out the boundaries that were marked, the shallowest first, since one may hold another and
;; then lays it out too. One whose size did change sends the change on to its parent.
(define (layout-boundaries! r)
  (define bs (remove-duplicates (root-boundaries r) eq?))
  (set-root-boundaries! r '())
  (define (depth el) (let up ([e (element-parent el)] [n 0]) (if e (up (element-parent e) (add1 n)) n)))
  (or-put-back
   (lambda ()
     (for ([b (in-list (if (and (pair? bs) (pair? (cdr bs))) (sort bs < #:key depth #:cache-keys? #t) bs))])
       (when (and (flag? b 'measure) (element-shown? b) (eq? (element-host (element-root b)) (root-host r)))
         (unless (relayout! b)
           (define p (element-parent b))
           (when p (invalidate! p '(measure)))))))
   (lambda () (set-root-boundaries! r (append bs (root-boundaries r))))))     ; one that was laid out is clean, and passed over

(define (root-needs-frame? r)
  (or (pair? (root-effects-due r)) (pair? (root-settling r)) (positive? (hash-count (root-moving r))) (root-layout? r) (pair? (root-boundaries r)) (pair? (root-style-dirty r)) (pair? (root-damage r)) (pair? (root-differing r))
      (and (root-accessibility-dirty? r) (pair? (root-frame-hooks r)))))

(define (root-resize! r w h [scale (root-scale r)])
  (unless (and (= w (root-width r)) (= h (root-height r)) (= scale (root-scale r)))
    (set-root-width! r w) (set-root-height! r h)
    (set-root-resized?! r #t)
    (when (not (= scale (root-scale r)))
      (set-root-scale! r scale)
      (for ([top (in-list (cons (root-element r) (map overlay-element (root-overlays r))))])
        (invalidate-subtree! top '(measure))))
    (set-root-layout?! r #t)
    (damage-everything! r)))
;; The clock is read once a frame, and what asked for this one is marked.
(define (begin-frame! r)
  (define clock (root-clock r))
  (when clock (set-root-time! r (clock)))
  (define moving (root-moving r))
  (set-root-moving! r (hasheq))
  (for ([(el kinds) (in-hash moving)] #:when (still-in r el))
    (when (memq 'effect kinds) (effect-due! r el))
    (define marks (remq 'effect kinds))
    (unless (null? marks) (invalidate! el marks))))

;; One frame: styles, then layout, then the damage to repaint (surface coordinates), which it clears.
(define (root-frame! r) (start-work! r) (begin-frame! r) (in-frame r (lambda ()
    (define d (count-work! r (lambda () (make-frame! r))))
    ;; a frame that draws in the window ends when that is drawn (root-paint!)
    (when (null? d) (end-work! r))
    d)))
(define (restyle! r)
  (define dirty (remove-duplicates (root-style-dirty r) eq?))
  (set-root-style-dirty! r '())
  (or-put-back
   (lambda ()
     (for ([el (in-list dirty)])
       (define s0 (element-style-map el))
       (apply-style! el (element-theme el))
       (unless (equal? s0 (element-style-map el))
         (invalidate! el '(measure paint)))
       (effect-due! r el)))
   (lambda () (set-root-style-dirty! r (append dirty (root-style-dirty r))))))
;; The size the tree takes when nothing holds it: its natural width, or w, and the height it has at that width with no
;; end to it, so text that wraps counts with all its lines. The next frame lays the tree out in the surface again.
(define (root-natural-size r [w #f])
  (define el (root-element r))
  (define s
    (let pass ([n 0])
      (restyle! r)
      (define width (or w (size-w (intrinsic-size el))))
      (define s (layout-child! el (constraints width width 0 +inf.0)))
      (if (and (< n 3) (pair? (root-style-dirty r))) (pass (add1 n)) s)))   ; layout made elements, not styled yet
  (set-root-layout?! r #t)
  ((root-request r))
  (values (size-w s) (size-h s)))
;; What is drawn on part of a pixel changes that pixel, and a clip takes whole ones: a rectangle grown to the pixels it touches.
(define (whole-pixels b scale)
  (define (down v) (/ (floor (+ (* v scale) 1e-3)) scale))
  (define (up v) (/ (ceiling (- (* v scale) 1e-3)) scale))
  (cond
    [(rect-empty? b) b]
    [else (define x (down (rect-x b))) (define y (down (rect-y b)))
          (define whole (rect x y (- (up (rect-right b)) x) (- (up (rect-bottom b)) y)))
          (if (for/and ([part (in-list (list rect-x rect-y rect-w rect-h))]) (= (part whole) (part b))) b whole)]))
(define (make-frame! r)
  (lay-out-all! r)
  (let-go-of-gone! r)
  (settle-ghosts! r)
  (settle-effects! r)
  ;; what draws only what is in sight may have more to lay out, now that everything is in its place
  (look-at-sights! r)
  (when (or (root-layout? r) (pair? (root-boundaries r))) (lay-out-all! r) (settle-effects! r))
  (set-root-resized?! r #f)
  (settle-past-clips! r)
  (tell-backdrops! r)
  (for ([h (in-list (root-frame-hooks r))]) (h r))
  (damage-differences! r)
  (define window (rect 0 0 (root-width r) (root-height r)))
  (define (within b) (merge-damage (for/list ([d (in-list (root-damage r))]) (whole-pixels (rect-intersect d b) (root-scale r)))))
  (define d (with-glass r (within window) window))
  (set-root-popup-damage! r (for*/list ([el (in-list (root-surfaced r))] [d (in-value (within (popup-box el)))] #:unless (null? d))
                              (cons el d)))
  (set-root-damage! r '())
  (define began (root-work r))
  (when began (set-root-work! r (list (car began) (cadr began) (caddr began) (append d (append-map cdr (root-popup-damage r))))))
  d)
(define (lay-out-all! r)
  ;; Layout can insert elements (a signal-view makes its child when measured): they are styled and laid
  ;; out again before anything paints, so no element is ever drawn without its style. A few passes at most.
  (let pass ([n 0])
    (restyle! r)
    (when (root-layout? r)
      (set-root-layout?! r #f)
      (define el (root-element r))
      (or-put-back (lambda ()
                     (layout-child! el (tight (root-width r) (root-height r)))
                     (place-child! el 0 0))
                   (lambda () (set-root-layout?! r #t))))
    (layout-boundaries! r)
    (settle! r)
    (when (and (< n 3) (or (pair? (root-style-dirty r)) (root-layout? r) (pair? (root-boundaries r))))
      (pass (add1 n))))
  ;; the overlays' layout can insert elements too, and leave things to settle
  (let pass ([n 0])
    (place-overlays! r)
    (settle! r)
    (when (and (< n 3) (pair? (root-style-dirty r)))
      (restyle! r)
      (pass (add1 n)))))
