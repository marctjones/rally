#lang racket/base
;; A whole window as one text, with where each control is in it (layer 5; docs/DESIGN.md §7; rally #446): for a search over a
;; window, "copy all" of a dialog, a test, or a model that reads the screen. It is made of the tree that assistive technology
;; is given (kept-tree.rkt's window-node), so it says what a screen reader would, in the same order.
;;
;;   (root->text r #:rows 'shown #:limit 1000000) -> root-text      as the last frame laid it out
;;       #:rows    'shown: of a list, a tree and a grid the rows in view; 'all: every row there is to scroll to
;;       #:limit   the most characters; past it the text ends and root-text-cut? is #t
;;   (root-text string places cut?)
;;   (text-place node key role control name states from to)      a node of the tree, and what it is in the string: from `from` up to but
;;       not `to`. node: its id, or #f for a row out of view, which has no node; key: such a row's key, else #f. What is in a node is
;;       inside its range. Places are in reading order, a node before what is in it
;;   (root-text-range t id)      (cons from to) for the node with that id, or #f
;;   (root-text-at t pos)        the places that pos is in, outermost first
;;
;; Reading order is the tree's: an element's rows, then its children, in the order they were added; then what is open above the window's
;; content (a menu, a dialog), or that alone when it is modal. A system's own menu bar (macOS) is not in the window, so not in this either.
;;
;; What stands for a node:
;;   one with a text or a value   that, after its name and a colon: "Plan: Free". The name is left out when what was read just before
;;                                it says it, or an element that labels it, and for a row. Of a text of several lines the name is
;;                                on a line of its own
;;   one with neither             its name
;;   one that is ticked or not    the same after "[x] " or "[ ] "
;;   one with a password          its name alone, never what is in it nor how long that is (the state 'protected)
;;   a row of a grid              its cells on one line, a tab between them, without the number at its side
;;   an image, a hint or a table  nothing more: its range is where it stands in that text
;;     in a text
;;   any other                    nothing, and a range of no length
;; Everything else that a node has, its states for one, is in its place.
;;
;; It reads past every owner's view (rally #411), so an owner's code may not call it.
(require "../base/contract.rkt" racket/list racket/string "../tree/element.rkt" "../tree/semantics.rkt" "../tree/row-texts.rkt" "../mechanisms/accessibility.rkt"
         (only-in "../tree/owner.rkt" check-program) "kept-tree.rkt" "root.rkt")
(define pos/c exact-nonnegative-integer?)
(provide
 (contract-out
  [struct root-text ([string string?] [places (listof text-place?)] [cut? boolean?])]
  [struct text-place ([node (or/c #f exact-positive-integer?)] [key any/c] [role symbol?] [control (or/c #f symbol?)] [name (or/c #f string?)]
                      [states (listof symbol?)] [from pos/c] [to pos/c])]
  [root->text (->* (root?) (#:rows (or/c 'shown 'all) #:limit pos/c) root-text?)]
  [root-text-range (-> root-text? exact-positive-integer? (or/c #f (cons/c pos/c pos/c)))]
  [root-text-at (-> root-text? pos/c (listof text-place?))]))

(struct root-text (string places cut?) #:transparent)
(struct text-place (node key role control name states from to) #:transparent)

(define (root-text-range t id)
  (for/first ([p (in-list (root-text-places t))] #:when (eqv? (text-place-node p) id)) (cons (text-place-from p) (text-place-to p))))
(define (root-text-at t pos)
  (filter (lambda (p) (<= (text-place-from p) pos (sub1 (text-place-to p)))) (root-text-places t)))

(define ticked-roles '(checkbox switch radio-button menu-item-checkbox))
(define protected-state 'protected)

;; ---- writing ----

;; A text as it is written: how much of it there is, what was read last, whether nothing is on the line yet, and the places so far,
;; each with its number, in no order. with-rows: the elements whose rows are all read, by their nodes' ids.
(struct writing (out limit with-rows [pos #:mutable] [said #:mutable] [fresh? #:mutable] [places #:mutable] [count #:mutable]))
(define (make-writing limit with-rows) (writing (open-output-string) limit with-rows 0 "" #t '() 0))

(define (full? w) (>= (writing-pos w) (writing-limit w)))
(define (write! w s)
  (write-string s (writing-out w))
  (set-writing-pos! w (+ (writing-pos w) (string-length s)))
  (unless (string=? s "") (set-writing-fresh?! w #f)))
(define (say! w s) (write! w s) (set-writing-said! w s))
(define (new-line! w) (unless (writing-fresh? w) (write! w "\n") (set-writing-fresh?! w #t)))

;; ---- placing ----

;; A place's range is what write-it! writes. n: its node, or #f with the row's key.
(define (place! w n key write-it!)
  (define number (next-number! w))
  (define from (writing-pos w))
  (write-it!)
  (keep! w number n key from (writing-pos w)))
(define (note! w n from to)              ; a node whose text is written already
  (keep! w (next-number! w) n #f from to))
;; A node's number is lower than those of what is in it.
(define (next-number! w)
  (define number (writing-count w))
  (set-writing-count! w (add1 number))
  number)
(define (keep! w number n key from to)
  (define p
    (if n
        (text-place (accessibility-node-id n) key (accessibility-node-role n) (accessibility-node-control n) (accessibility-node-name n)
                    (accessibility-node-states n) from to)
        (text-place #f key 'row #f #f '() from to)))
  (set-writing-places! w (cons (cons number p) (writing-places w))))

;; ---- walking: a node on lines of its own ----

(define (read! w n)
  (unless (or (full? w) (eq? (accessibility-node-role n) 'scroll-bar) (memq 'hidden (accessibility-node-states n)) (accessibility-node-out-of-view? n))      ; how far a view is scrolled is no text
    (new-line! w)
    (define of-rows (hash-ref (writing-with-rows w) (accessibility-node-id n) #f))
    (place! w n #f
            (lambda ()
              (cond
                [(protected? n) (name! w n)]
                [(eq? (accessibility-node-role n) 'row) (cells! w n)]
                [else
                 (define from (own! w n))
                 (if of-rows (all-rows! w n of-rows) (all-below! w (accessibility-node-children n) from))])))))
(define (name! w n)
  (define name (accessibility-node-name n))
  (when (and name (not (string=? name (writing-said w)))) (say! w name)))
;; What stands for n itself. -> where its text begins, when that is its own and what is in n may be in it; else #f
(define (own! w n)
  (define name (accessibility-node-name n))
  (define value (value-text (accessibility-node-value n)))
  ;; a control made of a button has its name for a text, and its choice for a value
  (define own (let ([t (read-text (accessibility-node-text n))]) (and t (not (and value (equal? t name))) t)))
  (define text (or own value))
  (tick! w n)
  (cond
    [(not text) (name! w n) #f]
    [else
     (when (and name (accessibility-node-control n) (not (string=? name "")) (not (string-prefix? text name)) (not (string=? name (writing-said w)))
                (null? (hash-ref (accessibility-node-relations n) 'labelled-by '())))
       (write! w name)
       (cond [(or (memq 'multiline (accessibility-node-states n)) (string-contains? text "\n")) (new-line! w)]
             [(string=? text "") (void)]
             [else (write! w ": ")]))
     (define from (writing-pos w))
     (say! w text)
     (and own from)]))
(define (tick! w n)
  (define states (accessibility-node-states n))
  (when (or (memq (accessibility-node-role n) ticked-roles) (memq 'checked states) (memq 'mixed states) (memq 'checkbox-role states))
    (write! w (cond [(memq 'checked states) "[x] "] [(memq 'mixed states) "[-] "] [else "[ ] "]))))
;; The headings of a list's columns are side by side, so on one line.
(define (all-below! w nodes from)
  (define-values (headings others) (splitf-at nodes (lambda (c) (eq? (accessibility-node-role c) 'column-header))))
  (cond [(pair? headings)
         (unless (full? w) (new-line! w) (side-by-side! w headings))
         (all-below! w others from)]
        [(pair? others) (below! w (car others) from) (all-below! w (cdr others) from)]))
(define (side-by-side! w nodes)
  (for ([c (in-list nodes)] [i (in-naturals)])
    (unless (zero? i) (write! w "\t"))
    (place! w c #f (lambda () (own! w c)))))
;; What is in n: in its text, which begins at from, or after it.
(define (below! w n from)
  (cond [(and from (range-in-text n)) => (lambda (range) (in-text! w n range from))]
        [else (read! w n)]))
(define (in-text! w n range from)
  (note! w n (+ from (car range)) (+ from (cdr range)))
  (for ([c (in-list (accessibility-node-children n))])
    (define inner (range-in-text c))
    (when inner (in-text! w c inner from))))

;; ---- walking: rows ----

;; A grid's row: its cells beside each other. What names the row at its side is no cell: it has no column.
(define (cells! w n)
  (define cells (filter (lambda (c) (not (row-label? c))) (accessibility-node-children n)))
  (cond
    [(null? cells) (own! w n)]
    [else (side-by-side! w cells)]))
;; All the rows of the element whose node is n; those in view have nodes, among n's children.
(define (all-rows! w n el)
  (define texts (element-row-texts el 'all))
  (define ids (element-datum el 'a11y-ids (hash)))
  (define nodes (for/hasheqv ([c (in-list (accessibility-node-children n))]) (values (accessibility-node-id c) c)))
  (define total (if texts (row-texts-count texts) 0))
  ;; the headings come first, and what is no row last
  (define-values (headings others)
    (let ([in-view (for*/hasheqv ([i (in-range total)] #:when (positive? (hash-count nodes))
                                  [id (in-value (hash-ref ids ((row-texts-key texts) i) #f))] #:when (and id (hash-ref nodes id #f)))
                     (values id #t))])
      (splitf-at (filter (lambda (c) (not (hash-ref in-view (accessibility-node-id c) #f))) (accessibility-node-children n))
                 (lambda (c) (and (memq (accessibility-node-role c) '(row column-header)) #t)))))
  (all-below! w headings #f)
  (for ([i (in-range total)] #:break (full? w))
    (define key ((row-texts-key texts) i))
    (define node (let ([id (hash-ref ids key #f)]) (and id (hash-ref nodes id #f))))
    (define cells ((row-texts-cells texts) i))
    (new-line! w)
    (define starts (for/fold ([at (writing-pos w)] [acc '()] #:result (list->vector (reverse (cons at acc)))) ([c (in-list cells)])
                     (values (+ at (string-length c) 1) (cons at acc))))
    (place! w node key
            (lambda ()
              (when node (unless (eq? (accessibility-node-role node) 'row) (tick! w node)))
              (say! w (string-join cells "\t"))
              (when node
                (for ([c (in-list (accessibility-node-children node))] #:unless (row-label? c))
                  (define column (and (memq (accessibility-node-role node) '(row)) (extra c 'column-index)))
                  (if (and column (< column (length cells)))
                      (note! w c (vector-ref starts column) (sub1 (vector-ref starts (add1 column))))
                      (read! w c)))))))
  (for ([n (in-list others)]) (read! w n)))

;; ---- a window ----

(define (root->text r #:rows [rows 'shown] #:limit [limit 1000000])
  (check-program 'root->text)
  (define w (make-writing limit (if (eq? rows 'all) (elements-with-rows r) (hasheqv))))
  (read! w (window-node r))
  (define all (get-output-string (writing-out w)))
  (define cut? (> (string-length all) limit))
  (define (within p) (min p limit))
  (root-text (string->immutable-string (if cut? (substring all 0 limit) all))
             (for/list ([p (in-list (sort (writing-places w) < #:key car))] #:when (<= (text-place-from (cdr p)) limit))
               (struct-copy text-place (cdr p) [to (within (text-place-to (cdr p)))]))
             (or cut? (full? w))))
(define (elements-with-rows r)
  (for*/hasheqv ([top (in-list (cons (root-element r) (root-overlays r)))]
                 [el (in-list (cons top (element-descendants top)))]
                 #:when (element-type-row-texts (element-type el)))
    (values (element-id el) el)))

;; ---- what a node says ----

(define (protected? n) (memq protected-state (accessibility-node-states n)))
(define (extra n name) (let ([p (assq name (accessibility-node-extras n))]) (and p (cdr p))))
(define (row-label? n) (and (eq? (accessibility-node-role n) 'row-header) (not (extra n 'column-index))))
(define (value-text v)
  (cond [(string? v) v]
        [(not (real? v)) #f]
        [(and (rational? v) (integer? v)) (number->string (inexact->exact v))]
        [else (number->string (exact->inexact v))]))
;; Where n stands in the text of the node it is in, or #f when it is not in it. A table's is that of its cells; an element with a
;; content of its own, a button or a field in the text, is read after it.
(define (range-in-text n)
  (case (accessibility-node-role n)
    [(label image cell) (extra n 'text-range)]
    [(grid row)
     (define inner (filter-map range-in-text (accessibility-node-children n)))
     (and (pair? inner) (cons (apply min (map car inner)) (apply max (map cdr inner))))]
    [else #f]))
