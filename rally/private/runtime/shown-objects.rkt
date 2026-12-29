#lang racket/base
;; TRIAL, not public. What a window shows of the program's own values, and asking the person to point at one.
;; Rally carries the values and never looks into them: which ones count is the caller's predicate.
;;
;;   (shown-objects r accepts?)          every one in view that accepts? takes, a `shown` each, in reading order
;;   (shown-object-at r x y accepts?)    the innermost one at a point of the window, or #f
;;   (shown-object-focused r accepts?)   the one that the keyboard is on, or #f
;;   (set-object-menu! r proc)           (proc value) -> menu entries that come first in the context menu of such a value, or #f
;;   (ask-for-object! r accepts? #:prompt s #:on-answer proc)   everything else goes dim and the person picks one, by the
;;                                       pointer, the arrows or a screen reader; (proc value), or (proc #f) after Escape.
;;
;;   (allow-asking! accepts?)            lets extensions ask with this predicate
;;
;; Code that runs under an owner is given nothing by the first four. It may ask, with a predicate of the program's: the person's
;; choice is what it gets.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" "../tree/element.rkt" "../tree/owner.rkt" "../mechanisms/accessibility.rkt"
         "../mechanisms/input.rkt" "../drawing/gfx.rkt" "../drawing/path.rkt" "../paint-kit/base.rkt"
         "../tree/look-properties.rkt" "../tree/semantics.rkt" "root.rkt" (only-in "root/route.rkt" root-find claims?) (only-in "../drawing/theme.rkt" theme-color) (only-in "element-services.rkt" element-theme) (only-in "../mechanisms/layout.rkt" row layout-child! place-child!) (only-in "../controls/simple.rkt" button text))
(provide shown-objects shown-object-at shown-object-focused set-object-menu! ask-for-object! allow-asking! asking? (struct-out shown) current-pick)

(struct shown (value name bounds node) #:transparent)

(define (of-node n accepts?)
  (define v (accessibility-node-presents n))
  (and v (accepts? v) (shown v (or (accessibility-node-name n) "") (accessibility-node-bounds n) (accessibility-node-id n))))
(define (gather nodes accepts?)
  (define found '())
  (let walk ([ns nodes])
    (for ([n (in-list ns)])
      (define s (of-node n accepts?))
      (when s (set! found (cons s found)))
      (walk (accessibility-node-children n))))
  (reverse found))
(define (own-nodes el) (accessibility-node-children (node-of el #:below (lambda (_) '()))))

(define (shown-objects r accepts?)
  (check-program 'shown-objects)
  (define w (root-width r)) (define h (root-height r))
  (for/list ([s (in-list (gather (list (accessibility-root (root-element r))) accepts?))]
             #:when (let ([b (shown-bounds* s)]) (and (< (rect-x b) w) (< (rect-y b) h) (> (rect-right b) 0) (> (rect-bottom b) 0))))
    s))
(define shown-bounds* shown-bounds)
(define (inside? s x y) (let ([b (shown-bounds* s)]) (rect-contains? b x y)))

(define (shown-object-at r x y accepts?)
  (check-program 'shown-object-at)
  ; a label takes no press, but one that shows a value counts here
  (let up ([el (root-find r x y (lambda (el lx ly) (or (property el 'presents) (claims? el lx ly))))])
    (and el
         (or (let ([at (filter (lambda (s) (inside? s x y)) (gather (own-nodes el) accepts?))]) (and (pair? at) (last at)))
             (of-node (node-of el #:below (lambda (_) '())) accepts?)
             (up (element-parent el))))))
(define (shown-object-focused r accepts?)
  (check-program 'shown-object-focused)
  (define el (root-focused r))
  (and el
       (for/or ([s (in-list (own-nodes el))])
         (let find ([n s])
           (or (and (memq 'selected (accessibility-node-states n)) (of-node n accepts?))
               (ormap find (accessibility-node-children n)))))))

(define (set-object-menu! r entries-for)
  (check-program 'set-object-menu!)
  (hash-set! (element-data (root-element r)) 'object-menu
             (lambda (r el x y key?)
               ;; the press may be on an extension's view: the menu is the program's all the same
               (run-as #f
                 (lambda ()
                   (define s (if key? (shown-object-focused r values) (shown-object-at r x y values)))
                   (and s (entries-for (shown-value s))))))))

;; An extension's own predicate would be handed every value in view, so it may ask only with one that the program let out.
(define askable (make-weak-hasheq))      ; predicate -> #t
(define (allow-asking! accepts?) (check-program 'allow-asking!) (hash-set! askable accepts? #t))

;; ---- asking ---------------------------------------------------------------------------------------

(define (box-of s) (let ([b (shown-bounds* s)]) (rect (- (rect-x b) 2) (- (rect-y b) 1) (+ (rect-w b) 4) (+ (rect-h b) 2))))
;; the ring round the one that a press or Return would take: an element of its own, so that moving it draws nothing else again
(define-element light
  #:paint (lambda (el g w h) (when (positive? w) (stroke-rounded-rect! g "#ff8c00" 3 1.5 1.5 (- w 3) (- h 3) 4)))
  #:hit (lambda (el x y) #f)
  #:exclude-children? #t)
(define-element asker
  #:properties (append look-properties
                 (properties [marks '() paint accessibility #:incomparable] [on #f measure] [choose void #:incomparable] [move void #:incomparable]))
  #:layout (lambda (el c)      ; the question at the top, in the middle
             (define w (property el 'width)) (define h (property el 'height))
             (define-values (light banner) (apply values (element-children el)))
             (define s (layout-child! banner (constraints 0 w 0 h)))
             (place-child! banner (/ (- w (size-w s)) 2) 8)
             (define on (property el 'on))
             (define b (if on (box-of (list-ref (property el 'marks) on)) (rect 0 0 0 0)))
             (layout-child! light (tight (rect-w b) (rect-h b)))
             (place-child! light (rect-x b) (rect-y b))
             (size w h))
  #:paint (lambda (el g w h)
            (define marks (property el 'marks))
            ;; each value's place is a hole in what makes the rest dim: its outline goes round the other way
            (fill-path! g "#66000000"
                        (path (append `((move 0 0) (line ,w 0) (line ,w ,h) (line 0 ,h) (close))
                                      (append* (for/list ([s (in-list marks)])
                                                 (define b (box-of s))
                                                 `((move ,(rect-x b) ,(rect-y b)) (line ,(rect-x b) ,(rect-bottom b))
                                                   (line ,(rect-right b) ,(rect-bottom b)) (line ,(rect-right b) ,(rect-y b)) (close))))))
                        0 0)
            (for ([s (in-list marks)])
              (define b (box-of s))
              (stroke-rounded-rect! g "#3b82f6" 1.5 (rect-x b) (rect-y b) (rect-w b) (rect-h b) 4)))
  #:cursor (lambda (el x y) (if (mark-at el x y) 'pointer 'default))
  #:focusable? #t
  #:on-event (lambda (el e)
               (cond
                 [(pointer-event? e)
                  (define i (mark-at el (event-x e) (event-y e)))
                  (case (event-type e)
                    [(pointer-move) (unless (eqv? i (property el 'on)) ((property el 'move) i)) #t]
                    [(click) (when i ((property el 'choose) i)) #t]
                    [(pointer-leave) #f]
                    [else #t])]
                 [(and (key-event? e) (eq? (key-event-type e) 'key-down))
                  (define marks (property el 'marks)) (define n (length marks)) (define on (property el 'on))
                  (define (step by) (when (positive? n) ((property el 'move) (if on (modulo (+ on by) n) (if (positive? by) 0 (sub1 n))))) #t)
                  (case (key-event-key e)
                    [(down right) (step 1)] [(up left) (step -1)]
                    [(tab) (step (if (memq 'shift (key-event-mods e)) -1 1))]
                    [(return enter #\return) (when on ((property el 'choose) on)) #t]
                    [(escape) ((property el 'choose) #f) #t]
                    [else #f])]
                 [else #f]))
  #:role 'list-box
  #:semantics (lambda (el) (semantics #:role 'list-box))
  ;; a screen reader hears a list of the values to choose from, each by its name, and presses one
  #:rows (lambda (el)
           (for/list ([s (in-list (property el 'marks))] [i (in-naturals)])
             (vnode (list 'choice i) 'list-box-option (shown-name s) #:bounds (shown-bounds* s) #:position (add1 i)
                    #:states (if (eqv? i (property el 'on)) '(selected) '())
                    #:actions (hasheq 'press (lambda (_) ((property el 'choose) i))))))
  #:active-row (lambda (el) (let ([i (property el 'on)]) (and i (list 'choice i)))))
(define (mark-at el x y)
  (for/last ([s (in-list (property el 'marks))] [i (in-naturals)] #:when (inside? s x y)) i))

(define current-pick (make-weak-hasheq))        ; root -> the overlay, for the trial's measurements
(define (asking? r) (and (hash-ref current-pick r #f) #t))

(define (ask-for-object! r accepts? #:prompt prompt #:on-answer on-answer)
  ;; who asks is told only what was chosen; looking for candidates is Rally's own work
  (define asker-of (current-owner))
  (when (and asker-of (not (hash-ref askable accepts? #f)))
    (raise-arguments-error 'ask-for-object! "an extension may ask only for a kind of value that the program lets it ask for" "extension" (owner-name asker-of)))
  (define (look) (run-as #f (lambda () (shown-objects r (lambda (v) (accepts? v))))))
  (define marks (look))
  (define (finish! v)
    (root-remove-frame-hook! r follow)
    (hash-remove! current-pick r)
    (root-close-overlay! r top)
    (run-as asker-of (lambda () (on-answer v))))
  (define pick
    (asker #:name prompt #:width (root-width r) #:height (root-height r) #:marks marks #:move (lambda (i) (set-property! pick 'on i))
           #:choose (lambda (i) (finish! (and i (shown-value (list-ref (property pick 'marks) i)))))))
  ;; while it is asked, the window goes on: what was shown may move, change or go
  (define (follow _)
    ;; looked at again only when something in the window has changed
    (when (root-accessibility-dirty? r) (set-root-accessibility-dirty?! r #f) (look-again!)))
  (define (look-again!)
    (define now (look))
    (unless (equal? now (property pick 'marks))
      (define on (property pick 'on))
      (define was (and on (< on (length (property pick 'marks))) (shown-node (list-ref (property pick 'marks) on))))
      (set-property! pick 'marks now)
      (set-property! pick 'on (and was (index-where now (lambda (s) (eqv? (shown-node s) was)))))
      (invalidate! pick '(paint accessibility))))
  (define banner
    (row #:gap 12 #:align 'center #:padding 10 #:shadow 'shadow-flyout #:shadow-radius 8
         #:backdrop (lambda (el g w h) (fill-rounded-rect! g (theme-color (element-theme el) 'surface) 0 0 w h 8))
         (text prompt #:font 'body-strong)
         (text (if (null? marks) "Nothing here fits" (format "~a to choose from" (length (remove-duplicates (map shown-value marks))))) #:style-class 'secondary)
         (button "Cancel" #:action (lambda () (finish! #f)))))
  (set-children! pick (list (light) banner))
  (define top pick)
  (hash-set! current-pick r pick)
  (root-open-overlay! r top #:anchor (rect 0 0 0 0) #:placement 'below #:kind 'modal #:focus pick #:on-dismiss (lambda () (root-remove-frame-hook! r follow) (hash-remove! current-pick r) (run-as asker-of (lambda () (on-answer #f)))))
  (root-add-frame-hook! r follow)
  (void))
