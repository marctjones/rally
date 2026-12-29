#lang racket/base
;; A question that is answered by pointing at one of the program's things (rally #647; docs/DESIGN.md section 11). Everything else
;; in the window goes dim, and the person picks one of those that fit: by the pointer, by the arrows or the first letters of its name
;; and Return, or with a screen reader, which hears a list. The window scrolls and goes on changing meanwhile.
;;
;;   (ask-for-object! r accepts? #:prompt s #:on-answer proc #:more a)
;;       (proc value), or (proc #f) after Escape or Cancel. more: an action, a button beside the question that ends it without an
;;       answer: the program's own list of what is not in sight
;;   (asking-for-object? r)
;;   (allow-asking-for! o accepts?)      code under the owner o may ask with this test
;;
;; Code under an owner gets what the person chose and nothing else. A test of its own would be handed every value in sight, so it
;; may ask only with one that the program let it.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" "../base/words.rkt" "../tree/element.rkt" "../tree/owner.rkt" "../tree/action.rkt" "../tree/semantics.rkt"
         "../tree/look-properties.rkt" "../mechanisms/accessibility.rkt" "../mechanisms/input.rkt" (only-in "../mechanisms/layout.rkt" row layout-child! place-child!)
         "../drawing/gfx.rkt" "../drawing/path.rkt" (only-in "../drawing/color.rkt" color-with-alpha) (only-in "../drawing/theme.rkt" theme-color) "../paint-kit/base.rkt"
         "../runtime/root.rkt" "../runtime/behavior.rkt" "../runtime/shown-objects.rkt" (only-in "../runtime/element-services.rkt" element-theme element-root-of)
         (only-in "../runtime/root/route.rkt" find-in route! claims?) (only-in "simple.rkt" button text))
(define accepts/c (procedure-arity-includes/c 1))    ; no wrapper: a test is known by eq?
(provide
 (contract-out
  [ask-for-object! (->* (root? accepts/c #:prompt string? #:on-answer (-> any/c any)) (#:more (or/c #f action?)) void?)]
  [asking-for-object? (-> root? boolean?)]
  [allow-asking-for! (-> owner? accepts/c void?)]))

(define allowed (make-weak-hasheq))         ; owner -> the tests it may ask with
(define (allow-asking-for! o accepts?)
  (check-program 'allow-asking-for!)
  (hash-update! allowed o (lambda (tests) (if (memq accepts? tests) tests (cons accepts? tests))) '()))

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
                 (properties [marks '() paint accessibility #:incomparable] [on #f measure accessibility]
                             [choose void #:incomparable] [cancel void #:incomparable]))
  #:layout (lambda (el c)      ; over the whole window, the question at the top in the middle
             (define r (element-root-of el))
             (define w (root-width r))
             (define-values (light banner) (apply values (element-children el)))
             (define s (layout-child! banner (constraints 0 w 0 (root-height r))))
             (place-child! banner (/ (- w (size-w s)) 2) 8)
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
                    #:actions (hasheq 'press (lambda (_) ((property el 'choose) i))))))
  #:active-row (lambda (el) (property el 'on)))

(define (question-event el e)
  (define marks (property el 'marks)) (define n (length marks)) (define on (property el 'on))
  (define (go! i) (set-property! el 'on i))
  (define (step by) (when (positive? n) (go! (if on (modulo (+ on by) n) (if (positive? by) 0 (sub1 n))))) #t)
  (cond
    [(wheel-event? e)          ; the window under it scrolls
     (define r (element-root-of el))
     (define under (find-in r (root-element r) (event-x e) (event-y e) claims?))
     (when under (route! r under e))
     #t]
    [(pointer-event? e)
     (case (event-type e)
       [(pointer-move) (define i (mark-at el (event-x e) (event-y e))) (when (and i (not (eqv? i on))) (go! i))]     ; over none of them, the last one stays
       [(click) (define i (mark-at el (event-x e) (event-y e))) (when i ((property el 'choose) i))]
       [else (void)])
     #t]
    [(and (key-event? e) (eq? (key-event-type e) 'key-down))
     (case (key-event-key e)
       [(down right) (step 1)]
       [(up left) (step -1)]
       [(return enter #\return) (when on ((property el 'choose) on)) #t]
       [(escape) ((property el 'cancel)) #t]
       [else (type-ahead-behavior el e #:count n #:current on #:select! go! #:label (lambda (i) (shown-object-name (list-ref marks i))))])]
    [else #f]))

(define questions (make-weak-hasheq))        ; root -> what ends the question that is asked there
(define (asking-for-object? r) (and (hash-ref questions r #f) #t))

(define (ask-for-object! r accepts? #:prompt prompt #:on-answer on-answer #:more [more #f])
  (define asked-by (current-owner))
  (when (and asked-by (not (memq accepts? (hash-ref allowed asked-by '()))))
    (raise-arguments-error 'ask-for-object! "an owner's code may ask only with a test that the program let it (allow-asking-for!)"
                           "owner" (owner-name asked-by)))
  ;; a second question takes the place of the first, which is not answered
  (let ([end! (hash-ref questions r #f)]) (when end! (end! (lambda () (void)) #f)))
  ;; looking for what fits is the program's own work, whoever asks
  (define (look) (run-as #f (lambda () (shown-objects r accepts?))))
  (define changed? (watch-contents! r))
  (define over? #f)
  (define (end! then value)
    (unless over?
      (set! over? #t)
      (root-remove-frame-hook! r follow)
      (unwatch-contents! r)
      (hash-remove! questions r)
      (root-close-overlay! r question)
      (if value (perform #:owner asked-by #:name 'on-answer on-answer (unbox value)) (then))))
  (define (cancel!) (end! void (box #f)))
  (define (say marks)
    (define n (length (remove-duplicates (map shown-object-value marks) eq?)))
    (if (zero? n) (word 'nothing-to-choose) (word 'choose-from n)))
  (define count (text "" #:style-class 'secondary #:live 'polite))
  (define banner
    (row #:gap 12 #:align 'center #:padding 10 #:shadow 'shadow-flyout #:shadow-radius 8
         #:backdrop (lambda (el g w h) (fill-rounded-rect! g (theme-color (element-theme el) 'surface) 0 0 w h 8))
         (text prompt #:font 'body-strong)
         count
         (and more (button (action-title more) #:action (lambda () (end! (lambda () (perform more)) #f))))
         (button (word 'cancel) #:action cancel!)))
  (define question
    (object-question #:name prompt
                     #:choose (lambda (i) (end! void (box (shown-object-value (list-ref (property question 'marks) i)))))
                     #:cancel cancel!))
  (define (show! now)
    (define was (let ([on (property question 'on)]) (and on (list-ref (property question 'marks) on))))
    (set-property! question 'on #f)
    (set-property! question 'marks now)
    ;; the one that was on stays so, where it is now
    (set-property! question 'on
      (and was (or (index-where now (lambda (s) (equal? s was)))
                   (index-where now (lambda (s) (eq? (shown-object-value s) (shown-object-value was)))))))
    (set-property! count 'text (say now)))
  ;; the window goes on while it is asked: what is shown may move, change or go
  (define (follow _)
    (when (changed?)
      (define now (look))
      (unless (equal? now (property question 'marks)) (show! now))))
  (set-children! question (list (ring) banner))
  (show! (look))
  (hash-set! questions r end!)
  (root-open-overlay! r question #:anchor (rect 0 0 0 0) #:placement 'below #:kind 'modal #:focus question #:on-dismiss cancel!)
  (root-add-frame-hook! r follow)
  (void))
