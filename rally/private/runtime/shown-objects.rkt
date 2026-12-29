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
;;
;; They are the program's. Code that runs under an owner is refused, as it would see what others show.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" "../tree/element.rkt" "../tree/owner.rkt" "../mechanisms/accessibility.rkt"
         "root.rkt" (only-in "root/state.rkt" set-root-contents-watch!) "root/objects.rkt")
(define accepts/c (procedure-arity-includes/c 1))    ; no wrapper: allow-asking-for! knows a test by eq?
(provide
 (contract-out
  [struct shown-object ([value any/c] [name string?] [bounds rect?])]
  [shown-objects (-> root? accepts/c (listof shown-object?))]
  [shown-object-at (-> root? real? real? accepts/c (or/c #f shown-object?))]
  [focused-object (-> root? accepts/c (or/c #f shown-object?))]
  [watch-contents! (-> root? (-> boolean?))]
  [unwatch-contents! (-> root? void?)]))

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
