#lang racket/base
;; What a text view tells assistive technology.
(require racket/list racket/promise racket/string "../../base/geom.rkt" "../../base/text-lib.rkt" "../../base/rich-text.rkt" (only-in "../../base/words.rkt" word) "../../tree/element.rkt" "../../tree/semantics.rkt"
         "../../tree/text-decoration.rkt" "../../mechanisms/accessibility.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../mechanisms/text-view-state.rkt" "state.rkt" "document.rkt" "geometry.rkt" "edges.rkt" "floats.rkt" "completions.rkt" "change.rkt" "margin.rkt")
(provide shown-nodes text-view-semantics)

;; Three things make up the text as assistive technology has it. The runs, caret and selection are of the document. What
;; is shown and is not in it, a hint, an image, an element, is a node under the view, whose text-range says where it stands.
;; An element is one by being a child; these are the others. One keeps its id while an edit moves it: its key is what it
;; shows and which of its like it is.
(define (shown-nodes el)
  (define seen (make-hash))
  (append
   (selections-node el)
   (caret-place-nodes el)
   (caret-line-nodes el)
   (caret-link-nodes el)
   (if (all-objects?) (link-nodes el) '())
   (table-nodes el)
   (if (paper el)
       (for/list ([e (in-list (edges-in-view el))] #:unless (or (margin-edited? el e) (and (eq? (edge-side e) 'foot) (string=? (edge-text e) ""))))
         (vnode (list (edge-side e) (edge-part e) (edge-page e)) 'label (edge-text e) #:bounds (zoomed-rect el (edge-bounds e))
                #:actions (if (edge-said e)
                              (hasheq 'press (lambda (_arg) (edit-margin! el (edge-side e) (if (eq? (edge-side e) 'foot) (car (edge-part e)) (edge-page e)))))
                              (hasheq))))
       '())
   ;; an item's bullet or number, and what else stands before a line
   (for*/list ([l (in-list (placement-text-lines (placed-in-sight el)))] [r (in-value (placed-line-line l))] #:when (flow-row-first? r)
               [prefix (in-value (flow-row-prefix r))] #:when (and prefix (non-empty-string? (string-trim prefix))))
     (vnode (list 'line-prefix (flow-row-start r)) 'label (string-trim prefix)
            #:bounds (zoomed-rect el (rect-translate (flow-row-prefix-bounds (placement-flow (placed-in-sight el)) r) (placed-line-x l) (placed-line-y l)))
            #:text-range (cons (flow-row-start r) (flow-row-start r))))
   (for*/list ([s (in-list (append (placement-shown (placed-in-sight el)) (map float-spot (floats-shown el))))]
               [c (in-value (flow-shown-content s))]
               [name (in-value (cond [(string? c) (string-trim c)] [(inline-image? c) (inline-image-description c)] [else ""]))]
               #:unless (equal? name ""))
     (define role (if (string? c) 'label 'image))
     (define n (hash-ref seen (cons role name) 0))
     (hash-set! seen (cons role name) (add1 n))
     (vnode (list role name n) role name #:bounds (zoomed-rect el (flow-shown-bounds s))
            #:text-range (cons (flow-shown-from s) (flow-shown-to s))))))
;; Each table in view, with the rows and cells of it that are: they say where one is, and the text in them is the view's
;; own, whose places they give. A row and a column are counted in the whole table.
(define (table-nodes el)
  (define s (view el))
  (define t (editor-state-text (text-view-document el)))
  (define selected (if (text-view-state-corners s) (for/hasheqv ([r (in-list (ranges-of s))]) (values (sel-range-from r) #t)) (hasheqv)))
  (define (table-of at) (flow-row-table (placed-row-row at)))
  (for/list ([of-table (in-list (group-by table-of (filter table-of (placement-rows (placed-in-sight el))) eq?))])
    (define table (table-of (car of-table)))
    (define row-nodes
      (for/list ([at (in-list of-table)])
        (define r (placed-row-row at)) (define-values (x y) (values (placed-row-x at) (placed-row-y at)))
        (define cells (flow-row-cells r))
        (define index (flow-row-index r))
        (vnode (list 'table-row (flow-row-start r)) 'row #f #:row-index index
               #:bounds (zoomed-rect el (row-bounds at))
               #:children
               (for/list ([c (in-list cells)]
                          ;; one that goes on from a row above is told of there, or in the first row in view
                          #:when (or (= index (text-table-cell-row (flow-cell-cell c))) (eq? at (car of-table))))
                 (define cell (flow-cell-cell c))
                 (define from (text-table-cell-from cell)) (define to (min (rope-length t) (text-table-cell-to cell)))
                 (define (text) (if (<= from to) (rope-ref-string t from to) ""))
                 (vnode (list 'table-cell from (text-table-cell-column cell)) 'cell (text) #:bounds (zoomed-rect el (rect-translate (flow-cell-bounds c) x y))
                        #:row-index index #:column-index (text-table-cell-column cell) #:text-range (cons from (max from to))
                        #:row-span (text-table-cell-row-span cell) #:column-span (text-table-cell-column-span cell)
                        #:states (if (hash-ref selected from #f) '(selected) '()) #:text text
                        #:actions (hasheq 'select (lambda (_arg) (text-view-select! el from to))))))))
    (vnode (list 'table (text-table-from table)) 'grid (word 'table) #:children row-nodes
           #:value (format "~a × ~a" (text-table-row-count table) (text-table-column-count table))
           #:bounds (zoomed-rect el (for/fold ([b (row-bounds (car of-table))]) ([at (in-list (cdr of-table))]) (rect-union b (row-bounds at)))))))
(define (row-bounds at) (define r (placed-row-row at)) (rect (placed-row-x at) (placed-row-y at) (flow-row-right r) (flow-row-height r)))
;; Of several selections macOS is told each (text-content-ranges); AccessKit, for Windows and Linux, takes one, the main one. That there are
;; more is said on every system, whenever their number changes.
(define (selections-node el)
  (define n (length (ranges-of (text-view-state-of el))))
  (if (> n 1) (list (vnode 'selections 'label (word 'selections n) #:live 'polite)) '()))

;; In a table the caret's lines are read as any others, so what table it came into and which cell it is in is said beside them (rally #679).
(define (caret-place-nodes el)
  (define d (text-view-document el))
  (define at (and (active? el) (min (editor-state-length d) (text-view-state-caret (view el)))))
  (define table (and at (flow-table-at (flow-of el) at)))   ; as the layout has it: to read it from the text would read all of it at each key (#694)
  (define cell (and table (text-table-cell-at table at)))
  (if cell
      (list (vnode 'caret-table 'label (word 'table-of (text-table-row-count table) (text-table-column-count table)) #:live 'polite)
            (vnode 'caret-cell 'label (word 'cell-place (add1 (text-table-cell-row cell)) (add1 (text-table-cell-column cell))) #:live 'polite))
      '()))

;; What a person sees of the caret's paragraph and its text doesn't say: that it is a heading, and an item's number or bullet. The key has the
;; paragraph's place, so that the same words are said again of another one. Of an item it is what is
;; shown before it, which a program's line decoration may have put in place of the marker (rally #727).
(define (caret-line-nodes el)
  (define d (text-view-document el))
  (define t (editor-state-text d))
  (define at (and (active? el) (min (rope-length t) (text-view-state-caret (view el)))))
  (define line (and at (rope-offset->line t at)))
  (define from (and line (rope-line->offset t line)))
  (define end (and line (< line (rope-line-count t)) (sub1 (rope-line->offset t (add1 line)))))      ; its break, if it has one
  (define (said-at p) (if (and p (< p (rope-length t))) (property-set-at (editor-state-properties d) p) (hasheq)))
  (define said (said-at from))
  ;; the numbers are counted through the whole text, so they are asked for only where the paragraph says that it is an item
  (define item (and (hash-ref (said-at end) 'list-level #f) (text-list-item (state-rich-text d) from)))
  (define marker (and item (marker-words item (prefix-at (flow-of el) from))))
  (define (says what words) (vnode (list what from) 'label words #:live 'polite))
  (append (if (hash-ref said 'heading #f) (list (says 'caret-heading (word 'heading-of (hash-ref said 'heading)))) '())
          (if marker
              (let ([level (list-item-level item)]) (list (says 'caret-item (if (> level 1) (word 'item-level marker level) marker))))
              '())))
;; What stands before the line that starts at from, or #f.
(define (prefix-at f from)
  (define r (flow-place-line (flow-place-at f from)))
  (define prefix (and (flow-row-first? r) (flow-row-prefix r)))
  (define words (and prefix (string-trim prefix)))
  (and words (non-empty-string? words) words))
;; How an item's marker is said: a number as it is, and a sign as a bullet, which readers pass over or call by the sign's name. "o" is the second
;; level's bullet in word processors.
(define (marker-words item shown)
  (cond [(not shown) #f]
        [(and (not (list-item-number item)) (equal? shown (list-item-label item))) (word 'bullet)]
        [(and (regexp-match? #px"\\p{L}|\\p{N}" shown) (not (string=? shown "o"))) shown]
        [else (word 'bullet)]))

;; What the program's recognizers found (rally #698). A reader hears the names in the text itself, and that one is linked as the caret comes onto it, or
;; as it is recognized there. Only a look for the program's things is given a node for each, as for those of #:objects.
(define (caret-link-nodes el)
  (define d (and (active? el) (caret-link el)))
  (if d (list (vnode 'caret-link 'label (word 'linked-name (recognized-name d)) #:live 'polite)) '()))
(define (link-nodes el)
  (define k (text-state-recognition (state el)))
  (define lines (if k (map placed-line-line (placement-text-lines (placed-in-sight el))) '()))
  (cond
    [(null? lines) '()]
    [else
     (define on (caret-link el))
     (for*/list ([d (in-list (decorations-in (recognition-shown k) (flow-row-start (first lines)) (add1 (flow-row-end (last lines)))))]
                 [b (in-list (text-view-range-rects el (decoration-from d) (decoration-to d)))])
       (define node
         (vnode (list 'link (decoration-from d) (rect-y b)) 'label (recognized-name d) #:bounds b #:presents (recognized-value d)
                #:text-range (cons (decoration-from d) (decoration-to d))
                #:states (if (and on (= (decoration-from d) (decoration-from on))) '(selected) '())))
       (if (property el 'read-only?) node (vnode-in-writing node)))]))

;; Where the run of a line ends: after its line break, if it has one. Runs follow one another, so in a table the last line of a
;; cell has the breaks up to the next line too, which end a row and are covered cells'.
(define (run-end f l next)
  (define r (placed-line-line l))
  (define end (flow-row-end r))
  (define t (text-flow-text f))
  (cond
    [(not (flow-row-last? r)) end]
    [(flow-place-cell (placed-line-place l))
     (cond [(and next (flow-place-cell (placed-line-place next)) (not (regexp-match? #rx"[^\r\n]" (rope-ref-string t end (flow-row-start (placed-line-line next))))))
            (flow-row-start (placed-line-line next))]
           [else (define line (rope-offset->line t end))
                 (if (< line (rope-line-count t)) (rope-line->offset t (add1 line)) end)])]
    [(flow-row-after f r) => flow-row-start]
    [else end]))
;; The rows in view are its runs, with places counted in the whole text; the text itself is read only when asked for.
(define (text-view-semantics el)
  (define d (text-view-document el)) (define t (editor-state-text d))
  (define (inside p) (max 0 (min p (editor-state-length (text-view-document el)))))
  (define (insert! s) (dispatch! el (view-replace (context el) s #:event 'paste)))
  ;; AccessKit's bridge asks where each character of an edited line is, so the lines in view are found once for all of them (rally #725). What is
  ;; read here is of this one reading: whatever moves the text has it read again
  (define bounds (delay (ranges-bounds el)))
  (semantics
   #:role 'text-input #:text (lambda () (rope->string t))
   #:states (append (if (property el 'read-only?) '(multiline read-only) '(multiline))
                    (cond [(not (property el 'completions)) '()] [(open-completions el) '(expanded)] [else '(collapsed)]))
   #:relations (let ([c (text-view-completion-list el)]) (if c (hasheq 'controls (list c)) (hasheq)))
   #:text-runs
   (lambda ()
     (define p (placed-in-sight el))
     (define f (placement-flow p))
     (define n (rope-length (text-flow-text f)))
     (define lines (placement-text-lines p))
     (text-content-with-ranges (for/list ([l (in-list lines)] [next (in-list (append (if (pair? lines) (cdr lines) '()) '(#f)))])
                     (define r (placed-line-line l)) (define a (flow-row-start r))
                     (define left (flow-row-left r))
                     (text-run a (rope-ref-string (text-flow-text f) a (run-end f l next))
                               (zoomed-rect el (rect (+ (placed-line-x l) left) (placed-line-top l) (max 0 (- (flow-row-width r) left)) (flow-row-line-height r)))))
                   (min n (text-view-state-anchor (view el))) (min n (text-view-state-caret (view el))) n
                   (for/list ([r (in-list (ranges-of (view el)))]) (cons (min n (sel-range-from r)) (min n (sel-range-to r))))))
   #:text-bounds (lambda (from to) (map (lambda (r) (zoomed-rect el r)) ((force bounds) from to)))
   #:actions
   (hasheq 'set-value (lambda (s) (text-view-select! el 0 (editor-state-length (text-view-document el))) (insert! (if (string? s) s "")))
           'replace-selection (lambda (s) (when (string? s) (insert! s)))
           'set-selection (lambda (p)
                            (when (and (pair? p) (exact-integer? (car p)) (exact-integer? (cdr p)))
                              (text-view-select! el (inside (car p)) (inside (cdr p))))))))
