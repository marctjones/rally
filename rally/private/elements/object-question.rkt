#lang racket/base
;; What controls/ask-object.rkt lays over a window while a person is asked to point at one of the program's things: all else is dim,
;; each that fits is outlined, and one of them, which Return takes, has a ring. A screen reader hears a list of them. Its children are
;; a ring, which is an element of its own so that moving it paints none of the others again, and the question's banner.
(require racket/list "../base/geom.rkt" "../tree/element.rkt" "../tree/semantics.rkt"
         "../tree/look-properties.rkt" "../mechanisms/accessibility.rkt" "../mechanisms/input.rkt" (only-in "../mechanisms/layout.rkt" layout-child! place-child!)
         "../drawing/gfx.rkt" "../drawing/path.rkt" (only-in "../drawing/color.rkt" color-with-alpha) (only-in "../drawing/theme.rkt" theme-color) "../paint-kit/base.rkt"
         "../runtime/root.rkt" "../runtime/behavior.rkt" "../runtime/shown-objects.rkt" (only-in "../runtime/element-services.rkt" element-theme element-root-of)
         (only-in "../runtime/root/route.rkt" find-in route! claims?))
(provide ring object-question)

(define (box-of s) (let ([b (shown-object-bounds s)]) (rect (- (rect-x b) 2) (- (rect-y b) 1) (+ (rect-w b) 4) (+ (rect-h b) 2))))
(define (mark-at el x y)
  (for/last ([s (in-list (property el 'marks))] [i (in-naturals)] #:when (rect-contains? (shown-object-bounds s) x y)) i))

;; The ring round the one that a press or Return takes: an element of its own, so that moving it paints none of the others again
(define-element ring
  #:paint (lambda (el g w h)
            (when (positive? w)
              (define accent (theme-color (element-theme el) 'accent))
              (fill-rounded-rect! g (color-with-alpha accent 0.25) 1 1 (- w 2) (- h 2) 4)
              (stroke-rounded-rect! g accent 3 1.5 1.5 (- w 3) (- h 3) 4)))
  #:hit (lambda (el x y) #f)
  #:exclude-children? #t)

(define-element object-question
  #:properties (append look-properties
                 (properties [marks '() measure paint accessibility #:incomparable] [on #f measure accessibility]
                             [choose void #:incomparable] [cancel void #:incomparable]))
  #:layout (lambda (el c)      ; over the whole window
             (define r (element-root-of el))
             (define w (root-width r))
             (define-values (light banner) (apply values (element-children el)))
             (define s (layout-child! banner (constraints 0 w 0 (root-height r))))
             ;; the question is at the top, or at the bottom where it covers fewer of them there
             (define x (/ (- w (size-w s)) 2))
             (define (covered y) (for/sum ([m (in-list (property el 'marks))]) (if (rect-empty? (rect-intersect (rect x y (size-w s) (size-h s)) (shown-object-bounds m))) 0 1)))
             (define low (max 8 (- (root-height r) (size-h s) 8)))
             (place-child! banner x (if (< (covered low) (covered 8)) low 8))
             (define on (property el 'on))
             (define b (if on (box-of (list-ref (property el 'marks) on)) (rect 0 0 0 0)))
             (layout-child! light (tight (rect-w b) (rect-h b)))
             (place-child! light (rect-x b) (rect-y b))
             (size w (root-height r)))
  #:paint (lambda (el g w h)
            (define boxes (map box-of (property el 'marks)))
            (define t (element-theme el))
            ;; each thing's place is a hole in what makes the rest dim: its outline goes round the other way
            (fill-path! g (theme-color t 'smoke)
                        (path (append `((move 0 0) (line ,w 0) (line ,w ,h) (line 0 ,h) (close))
                                      (append* (for/list ([b (in-list boxes)])
                                                 `((move ,(rect-x b) ,(rect-y b)) (line ,(rect-x b) ,(rect-bottom b))
                                                   (line ,(rect-right b) ,(rect-bottom b)) (line ,(rect-right b) ,(rect-y b)) (close))))))
                        0 0)
            (for ([b (in-list boxes)])
              (stroke-rounded-rect! g (theme-color t 'accent) 1.5 (rect-x b) (rect-y b) (rect-w b) (rect-h b) 4)))
  #:cursor (lambda (el x y) (if (mark-at el x y) 'pointer 'default))
  #:focusable? #t
  #:on-event (lambda (el e) (question-event el e))
  #:semantics (lambda (el) (semantics #:role 'list-box))
  #:rows (lambda (el)
           (define marks (property el 'marks))
           (for/list ([s (in-list marks)] [i (in-naturals)])
             (vnode i 'list-box-option (shown-object-name s) #:bounds (shown-object-bounds s) #:position (add1 i) #:set-size (length marks)
                    #:states (if (eqv? i (property el 'on)) '(selected) '())
                    #:actions (hasheq 'press (lambda (_) (run-callback! el 'choose i))))))
  #:active-row (lambda (el) (property el 'on)))

(define (question-event el e)
  (define marks (property el 'marks)) (define n (length marks)) (define on (property el 'on))
  (define (go! i) (set-uncontrolled! el 'on i))
  (define (step by) (when (positive? n) (go! (if on (modulo (+ on by) n) (if (positive? by) 0 (sub1 n))))) #t)
  (cond
    [(wheel-event? e)          ; the window under it scrolls; were it part of that content, the wheel would come back to it without end
     (define r (element-root-of el))
     (define under (and (not (eq? (root-element r) (last (cons el (element-ancestors el)))))
                        (find-in r (root-element r) (event-x e) (event-y e) claims?)))
     (when under (route! r under e))
     #t]
    [(pointer-event? e)
     (case (event-type e)
       [(pointer-move) (define i (mark-at el (event-x e) (event-y e))) (when (and i (not (eqv? i on))) (go! i))]     ; over none of them, the last one stays
       [(click) (define i (mark-at el (event-x e) (event-y e))) (when i (run-callback! el 'choose i))]
       [else (void)])
     #t]
    [(and (key-event? e) (eq? (key-event-type e) 'key-down))
     (case (key-event-key e)
       [(down right) (step 1)]
       [(up left) (step -1)]
       [(return enter #\return) (when on (run-callback! el 'choose on)) #t]
       [(escape) (run-callback! el 'cancel) #t]
       [else (type-ahead-behavior el e #:count n #:current on #:select! go! #:label (lambda (i) (shown-object-name (list-ref marks i))))])]
    [else #f]))
