#lang racket/base
;; What changed in an element: its flags and states, and what of the window that damages, cut by what clips.
(require "../../base/geom.rkt" "../property.rkt" "type.rkt" "node.rkt" "base.rkt" "slots.rkt" "reading.rkt")
(provide refresh-type! set-style! set-style-map! has-state? add-state! remove-state! claim-press! set-state! flag? clear-flag! invalidate! damage!
         mark-repaint! mark-asked! element-clips? element-clip-rect set-element-clip-rect! element-damage-bounds element-clip-bounds cut-by-ancestors
         mark-subtree! invalidate-subtree!)

;; For a reload: brings el's type up to date, and marks it for everything the type decides; -> whether it changed. Its style went by
;; the old type's numbers: it has none until the next frame gives it the new type's.
(define (refresh-type! el)
  (define now (type-of el))
  (and (not (eq? now (element-type el)))
       (begin (slots-retyped! el now)
              (set-style! el (element-type-unstyled now))
              (invalidate! el all-kinds)
              #t)))

;; An element's style, set by style.rkt: a resolved-style of el's type. A style may give context too.
(define (set-style! el st)
  (define old (element-style el))
  (unless (eq? old st)
    (set-element-style! el st)
    (define before (resolved-style-given old))
    (define after (resolved-style-given st))
    (unless (for/and ([i (in-list context-numbers)]) (equal? (vector-ref before i) (vector-ref after i)))
      (context-changed!))))
;; The numbers of the properties that an element's context holds: every element's, so the same in every type
(define context-numbers
  (for/list ([name (in-list context-names)]) (property-spec-index (hash-ref (element-type-props base-type) name))))
;; The same of what rules say by name, for a test that has no theme.
(define (set-style-map! el m) (set-style! el (make-resolved-style (element-type el) m)))

;; ---- states and flags -------------------------------------------------------------------------------

(define (has-state? el s) (and (memq s (element-states el)) #t))
(define (add-state! el s)
  (unless (has-state? el s) (set-element-states! el (cons s (element-states el))) (invalidate! el '(style paint accessibility))))
(define (remove-state! el s)
  (when (has-state? el s) (set-element-states! el (remq s (element-states el))) (invalidate! el '(style paint accessibility))))
;; For a type whose own #:on-event follows the pointer while it is pressed (a text's selection, a divider), called at
;; the 'pointer-down: the press drags nothing by #:drag, neither el nor what el is in.
(define (claim-press! el)
  (define host (element-host (element-root el)))
  (when host ((tree-host-claim-press host) el))
  (void))
(define (set-state! el s on?) (if on? (add-state! el s) (remove-state! el s)))
(define (flag? el f) (and (memq f (element-flags el)) #t))
;; What was asked of its size, whatever it was to fit in: el's content may have another now
(define (forget-sizes! el)
  (set-element-intrinsic! el #f)
  (set-element-other-size! el #f)
  (forget-min-content! el))
(define (clear-flag! el f) (set-element-flags! el (remq f (element-flags el))))
;; Marks el for what changed, and tells the tree's host, which schedules a frame and records damage
;; for 'paint. 'measure climbs: each ancestor is marked, so the next frame lays out the path, up to
;; the nearest relayout boundary (docs/DESIGN.md §6, rally #133): an ancestor whose size does not
;; follow its content, because it was laid out under tight constraints or its type says so. The climb
;; stops there, and the host is told where (layout) and lays out from it. It goes on past a
;; boundary whose natural size someone asked for since it last changed (a grid's auto column holds a
;; child tight at a size that came from the child), and to the top in a tree no host holds, which
;; nothing would lay out from a boundary. element-boundary? is #t for a boundary; layout.rkt's
;; layout-child! sets it, and gives 'measured to an element whose tight size its parent took from a
;; loose layout of it (a grid's auto row).
;; 'arrange is for a change inside el that leaves its own size as it is (a text scrolled under the
;; elements in it): el alone is laid out again when it is a boundary, else it is as 'measure.
(define (invalidate! el kinds0)
  (define alone? (and (memq 'arrange kinds0) (not (memq 'measure kinds0)) (eq? (element-boundary? el) #t) (element-host (element-root el)) #t))
  (define kinds (cond [(not (memq 'arrange kinds0)) kinds0]
                      [(or alone? (memq 'measure kinds0)) (remq 'arrange kinds0)]
                      [else (cons 'measure (remq 'arrange kinds0))]))
  (when alone?
    (unless (flag? el 'measure) (set-element-flags! el (cons 'measure (element-flags el))))
    ((tree-host-layout (element-host (element-root el))) el))
  (for ([k (in-list kinds)])
    (unless (flag? el k) (set-element-flags! el (cons k (element-flags el)))))
  ;; a child that draws with this element's look changes when this one does, and is marked even when
  ;; this one is clipped away before it can paint and pass the change on by its stamp. One that is marked
  ;; stays so until it paints, and is not marked again.
  (when (memq 'paint kinds)
    (for ([c (in-list (element-children el))] #:unless (flag? c 'paint) #:when (property c 'look-from))
      (invalidate! c '(paint))))
  (define host (element-host (element-root el)))
  (when (memq 'measure kinds)
    (forget-sizes! el)
    (define stop
      (let climb ([e el])
        (define p (element-parent e))
        (cond
          [(not p) e]
          [else
           (define asked? (and (or (element-intrinsic p) (real? (element-min-content p #f))) (not (fixed-size? p))))
           (forget-sizes! p)
           (unless (flag? p 'measure) (set-element-flags! p (cons 'measure (element-flags p))))
           (if (and host (eq? (element-boundary? p) #t) (not asked?)) p (climb p))])))
    (when host ((tree-host-layout host) stop)))
  (when host ((tree-host-invalidated host) el kinds)))
;; Where el is drawn, with the shadows on it, is to be painted again, and el's painter need not run for it: for an
;; element that moved or goes. What it draws is the same at its new place, so its kept list serves (root.rkt).
(define (damage! el)
  (define host (element-host (element-root el)))
  (when host ((tree-host-damaged host) el)))
;; Its width and height are both given: its natural size is those, whatever it holds.
(define (fixed-size? el) (and (property el 'width) (property el 'height) #t))

;; el's painter is to run again when el is next painted, and nothing is damaged and nothing inside el
;; is drawn again for it: for what changes what the painter may read without changing where anything
;; is or what el's properties say (its layout ran again).
(define (mark-repaint! el)
  (unless (flag? el 'repaint) (set-element-flags! el (cons 'repaint (element-flags el)))))

;; Only el's size was asked for (layout.rkt), and its hook ran for that: it is laid out again when its turn comes.
(define (mark-asked! el)
  (unless (flag? el 'asked) (set-element-flags! el (cons 'asked (element-flags el)))))

;; Whether el clips its children to its bounds: a repaint boundary (docs/DESIGN.md §6, rally #147).
(define (element-clips? el)
  (or (element-type-repaint-boundary? (type-of el)) (and (property el 'clip-children?) #t)))
;; What an element that clips shows its children through, in its own coordinates: all of its bounds, or
;; the part of them its layout set aside (a scroll area's view beside its bars, rally #177). Children are
;; drawn, damaged and found by the pointer only inside it.
(define (element-clip-rect el)
  (define b (element-bounds el))
  (define all (rect 0 0 (rect-w b) (rect-h b)))
  (define part (element-datum el clip-key #f))
  (if part (rect-intersect all part) all))
(define (set-element-clip-rect! el r)
  (if r (hash-set! (element-data el) clip-key r) (hash-remove! (element-data el) clip-key)))
(define clip-key (string->uninterned-symbol "clip-rect"))
;; What a paint change of el can show of: its bounds in the top's coordinates, cut by every ancestor
;; that clips. One climb. cut-by-ancestors: the same for a rectangle in the coordinates of el's parent.
(define (element-damage-bounds el) (cut-by-ancestors el (element-bounds el)))
;; All that el's subtree can show of, in the top's coordinates: what the ancestors that clip leave.
(define (element-clip-bounds el) (cut-by-ancestors el everywhere))
(define everywhere (rect -1e9 -1e9 2e9 2e9))
(define (cut-by-ancestors el r0)
  (let climb ([e el] [r r0])       ; r: in the coordinates of e's parent
    (define p (element-parent e))
    (cond
      [(not p) r]
      [else
       (define pb (element-bounds p))
       (define in-child (if (element-type-child-boundaries? (type-of p)) (rect-intersect r (element-bounds e)) r))
       (define in-parent (if (element-clips? p) (rect-intersect in-child (element-clip-rect p)) in-child))
       (climb p (rect-translate in-parent (rect-x pb) (rect-y pb)))])))

;; Marks every element of el's subtree, el too, in one walk that climbs nowhere.
(define (mark-subtree! el kinds)
  (define measure? (memq 'measure kinds))
  (let mark! ([e el])
    (define flags (element-flags e))
    (set-element-flags! e (if (eq? kinds all-kinds)
                              all-kinds
                              (for/fold ([fs flags]) ([k (in-list kinds)]) (if (memq k fs) fs (cons k fs)))))
    (when measure? (forget-sizes! e))
    (for ([k (in-list (element-children e))]) (mark! k))))
;; invalidate! for el and all its descendants: one walk down, one climb, and the host hears of el
;; and then once of the subtree, not once of each element.
(define (invalidate-subtree! el kinds)
  (mark-subtree! el kinds)
  (invalidate! el kinds)
  (define host (element-host (element-root el)))
  (when host ((tree-host-subtree host) el kinds)))
