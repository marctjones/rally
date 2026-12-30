#lang racket/base
;; What a window shows of the program's own things (docs/DESIGN.md section 11, "What is shown, linked to its object"; rally #647).
;; Rally carries the values and never looks into them: which ones count is the caller's test. An element says what it shows by
;; #:presents, its own or that of a row or a cell, and by #:objects, for a text and a canvas (tree/semantics.rkt's object-mark). Its
;; #:object-menu, or that of one it is in, gives the entries that come first in the context menu of such a thing (root/commands.rkt).
;;
;;   (shown-objects r accepts?)          those in sight that accepts? takes, a shown-object each, in reading order
;;   (shown-object-at r x y accepts?)    the innermost one at a point of the window, or #f
;;   (focused-object r accepts?)         the one that the keyboard is on, or #f
;;   (watch-contents! r) -> changed?     whether anything in the window's own tree changed since (changed?) was last asked. (unwatch-contents! r)
;;   (follow-hints! el say)             el, which is laid out, is told by (say hint) what a click and the keys do on what is under the pointer or
;;                                       has the focus, a string or #f, in a frame after that may have changed
;;
;; They are the program's. Code that runs under an owner is refused, as it would see what others show.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" "../tree/element.rkt" "../tree/owner.rkt" "../mechanisms/accessibility.rkt"
         "root.rkt" (only-in "root/state.rkt" set-root-contents-watch! root-stale-hints root-pointer root-keyboard?) "element-services.rkt" "../mechanisms/command-hints.rkt" "root/objects.rkt" "root/object-at.rkt")
(define accepts/c (procedure-arity-includes/c 1))    ; no wrapper: allow-asking-for! knows a test by eq?
(provide
 (contract-out
  [struct shown-object ([value any/c] [name string?] [bounds rect?])]
  [shown-objects (-> root? accepts/c (listof shown-object?))]
  [shown-object-at (-> root? real? real? accepts/c (or/c #f shown-object?))]
  [focused-object (-> root? accepts/c (or/c #f shown-object?))]
  [watch-contents! (-> root? (-> boolean?))]
  [unwatch-contents! (-> root? void?)]
  [follow-hints! (-> element? (-> (or/c #f string?) any) void?)]))

(define (shown-objects r accepts?)
  (check-program 'shown-objects)
  (define window (rect 0 0 (root-width r) (root-height r)))
  (define nodes (list (parameterize ([all-objects? #t]) (accessibility-root (root-element r)))))
  (filter (lambda (s) (not (rect-empty? (rect-intersect window (shown-object-bounds s))))) (gather nodes accepts?)))

(define (shown-object-at r x y accepts?)
  (check-program 'shown-object-at)
  (define found (object-at r x y accepts?))
  (and found (car found)))
(define (focused-object r accepts?)
  (check-program 'focused-object)
  (define el (root-focused r))
  (and el (object-focused el accepts?)))

(define (watch-contents! r)
  (define changed (box #f))
  (set-root-contents-watch! r changed)
  (lambda () (begin0 (unbox changed) (set-box! changed #f))))
(define (unwatch-contents! r) (set-root-contents-watch! r #f))

(define (follow-hints! el say)
  (define r (element-root-of el))
  (define stale (and r (root-stale-hints r)))
  ;; once for a window: it is laid out again whenever the line changes
  (when (and r (not (hash-has-key? stale el)))
    (define last-point (root-pointer r))
    (define last-on #f)
    (define by-pointer? #t)
    (hash-set! stale el #t)
    (element-watch-sight! el (lambda ()
                               (when (hash-ref stale el #f)
                                 (define point (root-pointer r))
                                 ;; found only where it counts: in a large table it takes a while
                                 (define (focused) (run-as #f (lambda () (at-focus r))))
                                 (define on (if (root-keyboard? r) (focused) 'not-asked))
                                 ;; what the person used last says which counts: the pointer, once it moves, or the keyboard
                                 (cond [(not (equal? point last-point)) (set! by-pointer? #t)]
                                       [(and (root-keyboard? r) (not (and (pair? on) (pair? last-on) (eq? (car on) (car last-on)) (eq? (shown-object-value (cdr on)) (shown-object-value (cdr last-on)))))) (set! by-pointer? #f)])
                                 (set! last-point point)
                                 (set! last-on on)
                                 (define (of-focus) (let ([on (if (eq? on 'not-asked) (focused) on)]) (and on (command-hints (car on) (shown-object-value (cdr on)) #:written? (written-object? (cdr on))))))
                                 (say (run-as #f (lambda () (or (and by-pointer? (hint-at r point)) (of-focus)))))
                                 (hash-set! stale el #f))))))
;; (element . shown-object) for the thing that the keyboard is on, or #f
(define (at-focus r)
  (define el (root-focused r))
  (define s (and el (object-focused el values)))
  (and s (cons el s)))
(define (hint-at r point)
  (define found (and point (object-at r (car point) (cdr point) values)))
  (and found (command-hints (cdr found) (shown-object-value (car found)) #:written? (written-object? (car found)))))
