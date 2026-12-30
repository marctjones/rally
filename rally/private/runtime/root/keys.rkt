#lang racket/base
;; The keyboard: where a key goes, and how Tab and the arrows move the focus.
(require racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/action.rkt" "../../mechanisms/input.rkt"
         (only-in "../../tree/keys.rkt" current-unshifted-key default-text-keymap keymap-lookup) (only-in "../../tree/paste-check.rkt" call-as-input call-as-paste) "state.rkt" "scene.rkt" "route.rkt" "overlays.rkt" "drag.rkt" "commands.rkt" "off.rkt")
(provide focus-order root-key! root-text-input! root-caret-rect)

;; A roving group's focusable descendants, and the one Tab stops at: the last focused, or the first; in a group with the
;; role 'radio-group, the checked one while there is one.
(define (roving-items g)
  (filter (lambda (k) (and (element-focusable? k) (element-visible? k))) (element-descendants g)))
(define (roving-current g)
  (define its (roving-items g))
  (define last-one (element-datum g 'roving-current #f))
  (or (and (radio? g) (findf (lambda (k) (memq 'checked (element-style-states k))) its))
      (if (and last-one (memq last-one its)) last-one (and (pair? its) (car its)))))
(define (radio? g) (eq? (property g 'role) 'radio-group))
(define (roving-group el)
  (for/first ([a (in-list (element-ancestors el))] #:when (property a 'roving)) a))

;; The focusable elements in tree order that Tab stops at: in a roving group, only its current one.
;; One walk down: `only` is the one element the roving groups above allow (#f: any; 'none: none),
;; and a subtree that is hidden or disabled is not entered.
(define (focus-order r)
  (define holding (findf (of-kind? 'menu 'modal) (root-overlays r)))
  (define top (if holding (overlay-element holding) (root-element r)))
  (let walk ([el top] [only #f] [after '()])
    (cond
      [(not (element-visible? el)) after]
      ;; one that is off is a stop where it says why, and what is in it is none
      [(not (element-on-itself? el)) (if (and (or (not only) (eq? only el)) (element-focusable? el)) (cons el after) after)]
      [else
       (define below
         (cond [(not (property el 'roving)) only]
               [else (define current (roving-current el))
                     (if (and current (or (not only) (eq? only current))) current 'none)]))
       (define rest
         (for/foldr ([acc after]) ([k (in-list (element-children el))]) (walk k below acc)))
       (if (and (or (not only) (eq? only el)) (element-focusable? el)) (cons el rest) rest)])))

;; An arrow key along a roving group's axis, Home or End, moves the focus within the group. Among radio buttons an arrow
;; along either axis does, and chooses the one it comes to (WAI-ARIA's radio group).
(define (roving-key! r f key)
  (define g (and f (roving-group f)))
  (and g
       (let* ([v? (eq? (property g 'roving) 'vertical)]
              [rtl? (eq? (property g 'direction) 'rtl)]
              [next (if v? 'down (if rtl? 'left 'right))]
              [prev (if v? 'up (if rtl? 'right 'left))]
              [its (roving-items g)]
              [i (or (for/first ([k (in-list its)] [j (in-naturals)] #:when (eq? k f)) j) 0)]
              [n (length its)])
         (define-values (next* prev*) (if (radio? g) (values (list 'down (if rtl? 'left 'right)) (list 'up (if rtl? 'right 'left)))
                                          (values (list next) (list prev))))
         (define j (cond [(zero? n) #f]
                         [(memq key next*) (modulo (add1 i) n)] [(memq key prev*) (modulo (sub1 i) n)]
                         [(eq? key 'home) 0] [(eq? key 'end) (sub1 n)] [else #f]))
         (when j
           (define to (list-ref its j))
           (root-focus! r to)
           (when (and (radio? g) (element-enabled? to) (not (memq 'checked (element-style-states to)))) (fire! to (make-pointer-event 'click))))
         (and j #t))))

;; type: 'key-down 'key-up 'char. A key nothing takes: Tab and Shift-Tab move the focus.
;; Where a key goes while nothing has the focus: the application's own tree. An element that Rally puts around that one,
;; as the drawn menu bar's frame, names it under 'content in its element-data, and hears what it leaves. While a modal
;; overlay is open, to that.
(define (unfocused-target r)
  (define top (or (root-modal r) (root-element r)))
  (element-datum top 'content top))
;; Where a key goes when the element with the focus takes none now, as a button that its own press disabled: to what it is
;; in, whose keys go on working. Not when that is behind a modal overlay.
(define (around-focused r)
  (define target (unfocused-target r))
  (define f (root-focused r))
  (if (and f (memq target (element-ancestors f))) (element-parent f) target))

;; unshifted: what the key types without Shift, which a shortcut written with Shift and a sign is heard by (keys.rkt)
(define (root-key! r type key #:mods [mods '()] #:unshifted [unshifted #f])
  (parameterize ([current-unshifted-key unshifted])
    (define paste? (and (eq? type 'key-down) (paste-key? key mods)))
    (call-as-input (and paste? 'paste-key) (lambda () (dispatch-key! r type key mods paste?)))))
;; Whether the key is the system's for Paste, whatever a keymap of the program's or of an element's has for it.
(define (paste-key? key mods)
  (define-values (command _extend?) (keymap-lookup (default-text-keymap) key mods))
  (and (memq command '(paste paste-plain)) #t))
(define (dispatch-key! r type key mods paste?)
  (define e (make-key-event type key #:mods mods))
  (define f (let ([f (root-focused r)]) (and f (element-focusable? f) f)))
  (when (eq? type 'key-down)
    (hide-tooltip! r)
    (let ([said (root-explained r)]) (when (and said ((of-kind? 'suggestions) (root-element-overlay r (cdr said)))) (close-explained! r)))
    ;; not a shortcut's key: copying what a click selected is still the pointer's work
    (when (null? (remq 'shift mods)) (note-input! r #t)))
  (define dragged (let ([d (root-dragging r)]) (and d (not (dragging-out? d)) (dragging-source d))))
  ;; what is off hears no key: Space and Return ask why, and the others go to what it is in
  (define off (and f (not (element-enabled? f)) f))
  (define target (if (and f (not off)) f (around-focused r)))
  (define keeper (keeper-of target key mods))
  (define asks? (and off (eq? type 'key-down) (null? (remq 'shift mods)) (memv key '(#\space space enter)) #t))
  (define taken (or (and dragged (begin (when (and (eq? key 'escape) (eq? type 'key-down)) (end-drag! r #f)) #t))
                    (and (for/or ([h (in-list (root-key-hooks r))]) (and (h type key mods) #t))
                         ;; a shortcut: no element got it
                         (let ([w (root-watcher r)]) (when w ((perform #:default void #:owner #f (window-watcher-on-event w) e #f) #t)) #t))
                    (and asks? (root-explain-element! r off))
                    (let ([go! (lambda () (route! r (or keeper target) e))]) (if paste? (call-as-paste go!) (go!)))))
  (cond
    [taken #t]
    [(and (eq? type 'key-down) (eq? key 'escape) (findf (of-kind? 'menu 'suggestions) (root-overlays r)))
     => (lambda (o) (dismiss! r o) #t)]
    [(and (eq? type 'key-down) (or (eq? key 'menu) (and (eq? key 'f10) (equal? mods '(shift)))))
     ;; the keyboard's context menu: under the focused element's caret, else at its lower left
     (define el (or f (unfocused-target r)))
     (define caret (root-caret-rect r))
     (define at (and caret (rect-intersect caret (element-absolute-bounds el))))
     (define b (if (and at (not (rect-empty? at))) (rect-translate at -4 0) (element-absolute-bounds el)))
     (context-menu! r el (+ (rect-x b) 4) (rect-bottom b) e)]
    [(and (eq? type 'key-down) (null? mods) (not keeper) (roving-key! r f key)) #t]
    [(and (eq? type 'key-down) (eq? key 'tab) (null? (remq 'shift mods)))
     (define order (focus-order r))
     (cond
       [(null? order) #f]
       [else
        (define i (or (index-of order f eq?) (if (memq 'shift mods) 0 -1)))
        (root-focus! r (list-ref order (modulo (+ i (if (memq 'shift mods) -1 1)) (length order))))
        #t])]
    [else (explain-key! r (or keeper target) e)]))

;; An input method's text: to the focused element, as a key is. #t when something took it.
(define (root-text-input! r type text #:start [start 0] #:length [len 0])
  (hide-tooltip! r)
  (define f (let ([f (root-focused r)]) (and f (element-focusable? f) (element-enabled? f) f)))
  (and (route! r (or f (unfocused-target r)) (make-text-event type text #:start start #:length len)) #t))

(define (root-caret-rect r)
  (define f (still-in r (root-focus r)))
  (define c (and f (element-datum f 'caret-rect #f)))
  (and c (let ([a (element-absolute-bounds f)])
           (shown-from r f (rect (+ (rect-x a) (rect-x c)) (+ (rect-y a) (rect-y c)) (rect-w c) (rect-h c))))))
