#lang racket/base
;; What a window shows of the program's own things (docs/DESIGN.md section 11, "What is shown, linked to its object"; rally #647).
;; Rally carries the values and never looks into them: which ones count is the caller's test. An element says what it shows by
;; #:presents, its own or that of a row or a cell, and by #:objects, for a text and a canvas (tree/semantics.rkt's object-mark).
;;
;;   (shown-objects r accepts?)          those in sight that accepts? takes, a shown-object each, in reading order
;;   (shown-object-at r x y accepts?)    the innermost one at a point of the window, or #f
;;   (focused-object r accepts?)         the one that the keyboard is on, or #f
;;   (set-object-menu! r proc)           (proc value) -> a list of menu entries for such a thing, or #f: they come first in its context menu
;;   (watch-contents! r) -> changed?     whether anything in the window's own tree changed since (changed?) was last asked. (unwatch-contents! r)
;;
;; They are the program's. Code that runs under an owner is refused, as it would see what others show.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" "../tree/element.rkt" "../tree/owner.rkt" "../mechanisms/accessibility.rkt"
         "root.rkt" (only-in "root/state.rkt" set-root-object-menu! set-root-contents-watch!) (only-in "root/route.rkt" root-find claims?))
(define accepts/c (procedure-arity-includes/c 1))    ; no wrapper: allow-asking-for! knows a test by eq?
(provide
 (contract-out
  [struct shown-object ([value any/c] [name string?] [bounds rect?])]
  [shown-objects (-> root? accepts/c (listof shown-object?))]
  [shown-object-at (-> root? real? real? accepts/c (or/c #f shown-object?))]
  [focused-object (-> root? accepts/c (or/c #f shown-object?))]
  [set-object-menu! (-> root? (or/c #f (-> any/c (or/c #f list?))) void?)]
  [watch-contents! (-> root? (-> boolean?))]
  [unwatch-contents! (-> root? void?)]))

;; bounds: in the window's coordinates
(struct shown-object (value name bounds) #:transparent)

(define (of-node n accepts?)
  (define v (accessibility-node-presents n))
  (and v (accepts? v) (shown-object v (or (accessibility-node-name n) "") (accessibility-node-bounds n))))
(define (gather nodes accepts?)
  (define found '())
  (let walk ([ns nodes])
    (for ([n (in-list ns)])
      (define s (of-node n accepts?))
      (when s (set! found (cons s found)))
      (walk (accessibility-node-children n))))
  (reverse found))
;; An element's node with its rows, and without its children
(define (own-node el) (parameterize ([all-objects? #t]) (node-of el #:below (lambda (_) '()))))

(define (shown-objects r accepts?)
  (check-program 'shown-objects)
  (define window (rect 0 0 (root-width r) (root-height r)))
  (define nodes (list (parameterize ([all-objects? #t]) (accessibility-root (root-element r)))))
  (filter (lambda (s) (not (rect-empty? (rect-intersect window (shown-object-bounds s))))) (gather nodes accepts?)))

(define (shown-object-at r x y accepts?)
  (check-program 'shown-object-at)
  ;; a label takes no press, but one that shows a thing counts here
  (let up ([el (root-find r x y (lambda (el lx ly) (or (property el 'presents) (property el 'objects) (claims? el lx ly))))])
    (and el
         (let ([here (filter (lambda (s) (rect-contains? (shown-object-bounds s) x y)) (gather (list (own-node el)) accepts?))])
           (if (pair? here) (last here) (up (element-parent el)))))))

(define (focused-object r accepts?)
  (check-program 'focused-object)
  (define el (root-focused r))
  (define n (and el (own-node el)))
  (and n
       (or (let find ([kids (accessibility-node-children n)])
             (for/or ([k (in-list kids)])
               (or (and (memq 'selected (accessibility-node-states k)) (of-node k accepts?)) (find (accessibility-node-children k)))))
           (of-node n accepts?))))

(define (set-object-menu! r entries-for)
  (check-program 'set-object-menu!)
  (set-root-object-menu! r
    (and entries-for
         (lambda (x y key?)
           (define s (if key? (focused-object r values) (shown-object-at r x y values)))
           (and s (entries-for (shown-object-value s)))))))

(define (watch-contents! r)
  (define changed (box #f))
  (set-root-contents-watch! r changed)
  (lambda () (begin0 (unbox changed) (set-box! changed #f))))
(define (unwatch-contents! r) (set-root-contents-watch! r #f))
