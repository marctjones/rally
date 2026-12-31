#lang racket/base
;; Editing a text (layer 2; rally #469), the same in a text view, a text field and a grid's cell: what a view of a text holds, and what the keys and the
;; menus do. Pure: a state is an immutable value, and a command is a function from where the view is to what comes next. It knows nothing of rows, tables or
;; lines but what a geometry (text-geometry.rkt) tells it: that of a text view is the text laid out, a text-flow, and that of a field is one line.
;; line-editing.rkt has the case of one line. What the states and the commands are for a program, with contracts, is in text-view-state.rkt.
(require racket/list racket/string "../tree/keys.rkt" (only-in "../tree/request.rkt" current-author) "../tree/cut-history.rkt" (only-in "../tree/paste-check.rkt" may-paste-heard?) "../base/text-lib.rkt" "../base/text-words.rkt" "../base/rich-text.rkt" "../drawing/text-layout.rkt" "text-geometry.rkt"
         (only-in "../tree/clipboard.rkt" set-clipboard! clip as-html as-rtf as-text))
(provide (struct-out preedit) (struct-out text-view-state) (struct-out view-context) initial-text-view-state no-others
         text-view-state-anchor text-view-state-caret view-selection-from view-selection-to view-move view-map view-ranges view-singles at-each-caret view-settle
         (struct-out composed) view-composition view-compose composed-changes composed-end document->shown shown->document view-composed units-selected
         view-replace view-paste view-drop view-page-break view-context-styles document-slice command-refusal styled-text->clip text-commands key->command
         doing-annotation view-doing (struct-out pasted))

(struct preedit (text start length) #:transparent)
(struct text-view-state (top offset part scroll-x selection affinity goal-x others preedit switched corners doing) #:transparent)
;; doing: 'marking, while every move of the caret selects from the mark; 'cutting, after a cut that the next one goes on; a pasted, after a
;; paste, for the key that puts an earlier cut in its place; or #f. An edit says with an annotation what comes after it, and any other has #f.
;; at: which of the cuts it was (cut-history.rkt), or #f for the clipboard's text
(struct pasted (from to at) #:transparent)
(define doing-annotation (annotation-type 'doing))
(define (view-doing s doing) (struct-copy text-view-state s [doing doing]))
(define (marking? s) (eq? (text-view-state-doing s) 'marking))
;; flow: the geometry, which for a program is a text view's text-flow
;; words: what a word is (base/text-words.rkt)
(struct view-context (document state flow page extend? time styled? typed words))
(define no-others (hasheqv))
(define initial-text-view-state (text-view-state 0 0 #f 0 (selection-cursor 0) 'after #f no-others #f '() #f #f))

(define (main-range s) (selection-main (text-view-state-selection s)))
(define (text-view-state-anchor s) (sel-range-anchor (main-range s)))
(define (text-view-state-caret s) (sel-range-head (main-range s)))
(define (view-selection-from s) (min (text-view-state-anchor s) (text-view-state-caret s)))
(define (view-selection-to s) (max (text-view-state-anchor s) (text-view-state-caret s)))
(define (selected? s) (not (= (text-view-state-anchor s) (text-view-state-caret s))))

;; The state with one range, the main one with its caret moved.
(define (view-move s pos [affinity 'after] #:extend? [extend? #f] #:goal-x [goal-x #f])
  (struct-copy text-view-state s [selection (selection-single (if extend? (text-view-state-anchor s) pos) pos)]
               [affinity affinity] [goal-x goal-x] [others no-others] [switched '()] [corners #f] [doing (and extend? (marking? s) 'marking)]))

;; The state after the text changed under it: every position moves with its character.
(define (view-map s c)
  (define (to p side) (changes-map-pos c (min p (changes-length c)) #:side side))
  (struct-copy text-view-state s [top (to (text-view-state-top s) 'before)] [goal-x #f] [others no-others] [switched '()] [doing (and (marking? s) 'marking)]
               [corners (let ([at (text-view-state-corners s)]) (and at (cons (to (car at) 'before) (to (cdr at) 'before))))]
               [selection (selection-update (text-view-state-selection s)
                                            (lambda (r _i) (sel-range (to (sel-range-anchor r) 'before) (to (sel-range-head r) 'before))))]))

;; ---- an input method's composition ------------------------------------------------------------------

;; The view's state with the composition so far: text, and the selected part of it. "" ends it.
(define (view-compose s text start length)
  (struct-copy text-view-state s [preedit (and (not (string=? text "")) (preedit text start length))]))

;; It is drawn in place of the main range, and is not in the text: what is laid out is another text, whose positions differ after it. Everything
;; about the two goes by this. from, to: the range; text: what stands there; caret: the place in the text laid out of its selected part.
(struct composed (from to text caret) #:transparent)
(define (view-composition s)
  (define p (text-view-state-preedit s))
  (define from (view-selection-from s))
  (and p (composed from (view-selection-to s) (preedit-text p) (+ from (min (preedit-start p) (string-length (preedit-text p)))))))
;; What makes the text laid out from one of n characters.
(define (composed-changes c n) (changes-single n (composed-from c) (composed-to c) (composed-text c)))
(define (composed-end c) (+ (composed-from c) (string-length (composed-text c))))
;; A position of the document as the text laid out counts, and back; all of the composition is the range's start. c may be #f: they are the same then.
(define (document->shown c pos)
  (cond [(or (not c) (<= pos (composed-from c))) pos]
        [(< pos (composed-to c)) (composed-from c)]
        [else (+ (composed-end c) (- pos (composed-to c)))]))
(define (shown->document c pos)
  (cond [(or (not c) (<= pos (composed-from c))) pos]
        [(< pos (composed-end c)) (composed-from c)]
        [else (+ (composed-to c) (- pos (composed-end c)))]))
;; The state as it is drawn while an input method composes, its places those of the text laid out.
(define (view-composed s c)
  (define mapped (view-map s c))
  (define sel (text-view-state-selection mapped))
  (define caret (composed-caret (view-composition s)))
  (view-ranges mapped (list-set (selection-ranges sel) (selection-main-index sel) (sel-range caret caret)) (selection-main-index sel)))

;; ---- a selection dragged out ------------------------------------------------------------------------

;; What a drag selects that began on the unit [a, b), a word for one, or a = b for a place, and is over the unit [from, to): -> anchor, caret.
(define (units-selected a b from to) (if (< from a) (values b from) (values a (max to b))))

;; ---- several ranges (#355) ------------------------------------------------------------------------

(define (several? s) (pair? (cdr (selection-ranges (text-view-state-selection s)))))
;; The state with these ranges selected, the main one at that index.
(define (view-ranges s ranges main [affinity 'before] [others no-others])
  (struct-copy text-view-state s [selection (make-selection ranges main)] [affinity affinity] [goal-x #f] [others others]
               [switched '()] [corners #f] [doing #f]))
;; For each range, in the text's order, the state as it would be with that range alone.
(define (view-singles s)
  (cond
    [(several? s)
     (define sel (text-view-state-selection s))
     (for/list ([r (in-list (selection-ranges sel))] [i (in-naturals)])
       (define place (if (= i (selection-main-index sel))
                         (cons (text-view-state-affinity s) (text-view-state-goal-x s))
                         (hash-ref (text-view-state-others s) (sel-range-head r) (lambda () (cons (text-view-state-affinity s) #f)))))
       (struct-copy text-view-state s [selection (selection-single (sel-range-anchor r) (sel-range-head r))]
                    [affinity (car place)] [goal-x (cdr place)] [others no-others] [corners #f]))]
    [else (list s)]))
;; One state of several with a range each, the main one at that index. It is scrolled as the main one is.
(define (joined singles main)
  (define m (list-ref singles main))
  (struct-copy text-view-state m [selection (make-selection (map main-range singles) main)] [corners #f]
               [others (for/hasheqv ([q (in-list singles)] #:unless (eq? q m))
                         (values (text-view-state-caret q) (cons (text-view-state-affinity q) (text-view-state-goal-x q))))]))
(define (view-each s f)
  (if (several? s)
      (joined (map f (view-singles s)) (selection-main-index (text-view-state-selection s)))
      (f s)))
(define (with-state c s) (struct-copy view-context c [state s]))
(define ((at-each-caret move) c)
  (view-each (uncornered (view-context-state c)) (lambda (s) (move (with-state c s)))))

;; ---- whole cells (#363) ---------------------------------------------------------------------------

;; Each end of the selection where a caret can stand (geometry-stop). One range from a cell of a table into another is then a
;; range for each cell of the rectangle between them, the head's cell the main one. A range with an end outside the table
;; stays a range of text. A text with no table is as it was.
(define (view-settle s f)
  (define (stop p) (geometry-stop f (min p (rope-length (geometry-text f)))))
  (define sel (text-view-state-selection s))
  (define settled? (for/and ([r (in-list (selection-ranges sel))]) (and (= (stop (sel-range-anchor r)) (sel-range-anchor r)) (= (stop (sel-range-head r)) (sel-range-head r)))))
  ;; the places that whole cells go from and to, while they are still in one table: an edit of a program's may have taken it
  (define corners (text-view-state-corners s))
  (define table (and corners (several? s) (geometry-table f (min (car corners) (rope-length (geometry-text f))))))
  (define kept? (and table (eq? table (geometry-table f (min (cdr corners) (rope-length (geometry-text f)))))))
  (define at (if settled? (if kept? s (struct-copy text-view-state s [corners (and (several? s) (whole-cells sel f))]))
                 (struct-copy text-view-state s [corners #f] [others no-others]
                              [selection (selection-update sel (lambda (r _i) (sel-range (stop (sel-range-anchor r)) (stop (sel-range-head r)))))])))
  (cond
    [(or (several? at) (not (selected? at))) at]
    [else
     (define anchor (text-view-state-anchor at)) (define head (text-view-state-caret at))
     (define t (geometry-table f anchor))
     (define-values (a b) (values (and t (text-table-cell-at t anchor)) (and t (text-table-cell-at t head))))
     (cond
       [(and a b (not (eq? a b)))
        (define cells (text-table-cells-between t a b))
        (struct-copy text-view-state
                     (view-ranges at (for/list ([c (in-list cells)]) (sel-range (text-table-cell-from c) (text-table-cell-to c)))
                                  (index-where cells (lambda (c) (eq? c b))))
                     [goal-x (text-view-state-goal-x at)] [corners (cons anchor head)])]
       [else at])]))
;; Undo brings back whole cells as ranges alone. Those that are just the cells of a rectangle, with text in one at least, are whole
;; cells again: from the first to the last. Else #f; carets in empty cells are a person's own.
(define (whole-cells sel f)
  (define ranges (sort (selection-ranges sel) < #:key sel-range-from))
  (define-values (from to) (values (sel-range-from (first ranges)) (sel-range-to (last ranges))))
  (define t (geometry-table f from))
  (define-values (a b) (values (and t (text-table-cell-at t from)) (and t (text-table-cell-at t to))))
  (and a b (not (andmap sel-range-empty? ranges))
       (equal? (for/list ([r (in-list ranges)]) (cons (sel-range-from r) (sel-range-to r)))
               (for/list ([c (in-list (text-table-cells-between t a b))]) (cons (text-table-cell-from c) (text-table-cell-to c))))
       (cons from to)))
;; Whole cells as the one range they were made from, for a command that moves the caret or an end of the selection.
(define (uncornered s)
  (define at (text-view-state-corners s))
  (if at
      (view-move (view-move s (car at)) (cdr at) (text-view-state-affinity s) #:extend? #t #:goal-x (text-view-state-goal-x s))
      s))
;; pos, or as far towards it as an edit from the caret goes: not out of the cell the caret is in, nor into a table.
(define (edit-end f caret pos)
  (define cell (geometry-cell f caret))
  (define t (geometry-table f pos))
  (cond [cell (max (car cell) (min pos (cdr cell)))]
        [(not t) pos]
        [(> pos caret) (text-table-from t)]
        [else caret]))
;; ---- commands: moving -----------------------------------------------------------------------------

(define (text-of c) (editor-state-text (view-context-document c)))
(define (to c pos [affinity 'after] #:goal-x [goal-x #f])
  (view-move (view-context-state c) pos affinity #:extend? (extends? c) #:goal-x goal-x))
;; Whether a move selects: Shift is held, or the person has set a mark.
(define (extends? c) (or (view-context-extend? c) (marking? (view-context-state c))))

(define ((arrow dir) c)
  (define s (view-context-state c)) (define g (view-context-flow c))
  (define-values (caret affinity) (values (text-view-state-caret s) (text-view-state-affinity s)))
  (define (forward?) (eq? (eq? dir 'right) (not (geometry-rtl? g caret affinity))))
  (cond
    ;; from a selection the caret goes to the end of it on that side
    [(and (selected? s) (not (extends? c)))
     (define-values (from to-end) (values (view-selection-from s) (view-selection-to s)))
     (if (eq? (eq? dir 'left) (starts-at-left? g from to-end)) (to c from 'after) (to c to-end 'before))]
    [(eq? (current-caret-order) 'visual)
     (define-values (p side) (geometry-move g caret affinity dir))
     (to c p side)]
    [else (to c (geometry-step g caret (if (forward?) 'forward 'back)))]))
;; Whether the start of [from, to) is drawn left of its end, where one row shows both; else whether its text reads from the left.
(define (starts-at-left? g from to-end)
  (define-values (row-from _to) (geometry-row g from 'after))
  (define-values (last-from _last-to) (geometry-row g to-end 'before))
  (if (= row-from last-from)
      (<= (geometry-x g from 'after) (geometry-x g to-end 'before))
      (not (geometry-rtl? g from 'after))))

;; n rows down (up when negative), keeping to the x the caret had when the first of these moves began; past the first or the last row, to
;; the text's end on that side.
(define ((rows-by count) c)
  (define s (view-context-state c)) (define g (view-context-flow c))
  (define n (count c))
  (define x (goal-of g s))
  (define-values (gone pos side) (geometry-rows g (text-view-state-caret s) (text-view-state-affinity s) x n))
  (if (= gone 0)
      (to c (if (> n 0) (rope-length (text-of c)) 0) (if (> n 0) 'before 'after) #:goal-x x)
      (to c pos side #:goal-x x)))
(define (goal-of g s) (or (text-view-state-goal-x s) (geometry-x g (text-view-state-caret s) (text-view-state-affinity s))))
(define (row-now c) (let ([s (view-context-state c)]) (geometry-row (view-context-flow c) (text-view-state-caret s) (text-view-state-affinity s))))
(define (row-start c) (let-values ([(from _to) (row-now c)]) (to c from 'after)))
(define (row-end c) (let-values ([(_from end) (row-now c)]) (to c end 'before)))

;; ---- commands: from a mark (#691) -----------------------------------------------------------------

;; Every caret's place is a mark, from which the moves after it select, until an edit, a copy or 'cancel. Twice at one place: no mark.
(define (set-mark c)
  (define s (uncornered (view-context-state c)))
  (define off? (and (marking? s) (not (ormap selected? (view-singles s)))))
  (view-doing (view-each s (lambda (q) (view-move q (text-view-state-caret q) (text-view-state-affinity q)))) (and (not off?) 'marking)))
;; The caret goes to the other end of what is selected, which stays, and is selected from there on.
(define (swap-ends c)
  (define s (uncornered (view-context-state c)))
  (if (ormap selected? (view-singles s))
      (view-doing (view-each s (lambda (q) (view-move (view-move q (text-view-state-caret q)) (text-view-state-anchor q) #:extend? #t))) 'marking)
      #t))
;; No mark and one range; not for it when there is neither, so that the key goes on.
(define (cancel c)
  (define s (view-context-state c))
  (cond [(marking? s) (unmarked s)] [else (one-selection c)]))
(define (unmarked s) (view-doing (view-each s (lambda (q) (view-move q (text-view-state-caret q) (text-view-state-affinity q)))) #f))

(define (select-all c) (view-move (view-move (view-context-state c) 0) (rope-length (text-of c)) 'before #:extend? #t))

;; ---- commands: more carets (#355) -----------------------------------------------------------------

;; Another range, which becomes the main one; where the others are drawn is kept.
(define (add-range s r affinity [goal-x #f])
  (define singles (view-singles s))
  (joined (append singles (list (struct-copy text-view-state s [selection (selection-single (sel-range-anchor r) (sel-range-head r))]
                                             [affinity affinity] [goal-x goal-x] [others no-others])))
          (length singles)))
;; A caret in the row above the first one, or below the last one, at the x that one keeps to.
(define ((caret-beside way) c)
  (define s (view-context-state c)) (define g (view-context-flow c))
  (define singles (view-singles s))
  (define edge (if (eq? way 'above) (first singles) (last singles)))
  (define x (goal-of g edge))
  (define-values (gone pos side) (geometry-rows g (text-view-state-caret edge) (text-view-state-affinity edge) x (if (eq? way 'above) -1 1)))
  (if (= gone 0) #t (add-range s (sel-range pos pos) side x)))
(define (select-word s t words)
  (define-values (from to) (word-range t (text-view-state-caret s) words))
  (view-move (view-move s from) to 'before #:extend? #t))
;; With nothing selected at the main caret, the word at each caret; then the next place that has the main range's text,
;; from the text's end on to its start, which becomes the main range.
(define (select-next-match c)
  (define s (view-context-state c)) (define t (text-of c))
  (define ranges (selection-ranges (text-view-state-selection s)))
  (define (taken? m) (for/or ([r (in-list ranges)]) (and (< (sel-range-from r) (cdr m)) (< (car m) (sel-range-to r)))))
  (cond
    [(selected? s)
     (define what (text-search (rope-ref-string t (view-selection-from s) (view-selection-to s)) #:case? #t))
     (define found
       (let loop ([pos (view-selection-to s)] [wrapped? #f])
         (define m (search-next what t pos))
         (define wraps? (and m (< (car m) pos)))
         (cond [(or (not m) (and wraps? wrapped?)) #f]
               [(taken? m) (loop (cdr m) (or wraps? wrapped?))]
               [else m])))
     (if found (add-range s (sel-range (car found) (cdr found)) 'before) #t)]
    [else (view-each s (lambda (q) (if (selected? q) q (select-word q t (view-context-words c)))))]))
;; Every place that has the main range's text, or that is the word at the main caret.
(define (select-all-matches c)
  (define s (view-context-state c)) (define t (text-of c))
  (define word? (not (selected? s)))
  (define words (view-context-words c))
  (define-values (from to) (if word? (word-range t (text-view-state-caret s) words) (values (view-selection-from s) (view-selection-to s))))
  (define (word-itself? m) (let-values ([(a b) (word-range t (car m) words)]) (and (= a (car m)) (= b (cdr m)))))
  (define all (let ([ms (text-find-all t (rope-ref-string t from to))]) (if word? (filter word-itself? ms) ms)))
  (define main (index-where all (lambda (m) (>= (car m) from))))
  (if main (view-ranges s (for/list ([m (in-list all)]) (sel-range (car m) (cdr m))) main) #t))
;; The sentence the caret is in, or all those that what is selected is in.
(define (select-sentence c)
  (define s (view-context-state c)) (define t (text-of c))
  (define-values (from a) (sentence-range t (view-selection-from s)))
  (define-values (_from b) (if (selected? s) (sentence-range t (sub1 (view-selection-to s))) (values from a)))
  (view-move (view-move s from) (max a b) 'before #:extend? #t))
;; The main range alone; not for it when there is no other, so that Escape goes on.
(define (one-selection c)
  (define s (view-context-state c))
  (and (several? s)
       (view-move (view-move s (text-view-state-anchor s)) (text-view-state-caret s) (text-view-state-affinity s) #:extend? #t)))

;; ---- commands: editing ----------------------------------------------------------------------------

;; What goes into the text is a string, which takes the style of the text around it, or a styled text (rally #380), which
;; brings its own.
(define (string-of text) (if (styled-text? text) (styled-text-string text) text))
(define (effects-of text at) (if (styled-text? text) (styled-text-effects text at) '()))

;; The transaction that puts text in place of [from, to), with the caret after it; unless they are given, in place of each
;; range of the selection, with a caret after each.
(define (view-replace c text #:from [from #f] #:to [to #f] #:event [event 'typing])
  (define s (view-context-state c))
  (cond
    [(or from to (not (several? s))) (replace-one c text (or from (view-selection-from s)) (or to (view-selection-to s)) event)]
    [(text-view-state-corners s) (replace-cells c text event)]
    [else (edit-each c (lambda (r _i) (list (sel-range-from r) (sel-range-to r) text)) event)]))
;; Whole cells are emptied, and text goes into the first, with the caret after it.
(define (replace-cells c text event)
  (define ranges (sort (selection-ranges (text-view-state-selection (view-context-state c))) < #:key sel-range-from))
  (define at (sel-range-from (car ranges)))
  (define in (in-style c text at (sel-range-to (car ranges)) event))
  (make-transaction (with-view-selection c)
                    #:changes (for/list ([r (in-list ranges)] [i (in-naturals)]) (list (sel-range-from r) (sel-range-to r) (if (= i 0) (string-of in) "")))
                    #:selection (selection-cursor (+ at (string-length (string-of in))))
                    #:effects (effects-of in at) #:annotations (signed c event)))
;; One edit for each range, all of them one transaction, so that Undo takes them back in one step and brings back every
;; range. f: a range and its index -> (list from to text), or #f for a range that only moves with the text.
(define (edit-each c f event)
  (define d (with-view-selection c))
  (define sel (editor-state-selection d))
  (define edits
    (for/list ([r (in-list (selection-ranges sel))] [i (in-naturals)])
      (define e (f r i))
      (and e (list (car e) (cadr e) (in-style c (caddr e) (car e) (cadr e) event)))))
  (define-values (cs after)
    (multi-edit (editor-state-length d) sel (for/list ([e (in-list edits)]) (and e (list (car e) (cadr e) (string-of (caddr e)))))))
  (make-transaction d #:changes cs #:selection after
                    #:effects (append* (for/list ([e (in-list edits)] #:when e) (effects-of (caddr e) (changes-map-pos cs (car e) #:side 'before))))
                    #:annotations (signed c event)))
(define (replace-one c text0 from to event)
  (define text (in-style c text0 from to event))
  (define str (string-of text))
  (make-transaction (with-view-selection c) #:changes (list (list from to str)) #:selection (selection-cursor (+ from (string-length str)))
                    #:effects (effects-of text from) 
                    #:annotations (append (if (eq? event 'paste) (list (cons doing-annotation (pasted from (+ from (string-length str)) #f))) '()) (signed c event))))
;; A string that the person puts in place of [from, to) of a text they may style, as a styled text that goes on in the
;; style there. It stays a string where the text around it gives it that style by itself.
(define (in-style c text from to event)
  (define d (view-context-document c))
  (cond
    ;; tables do not go into a cell, nor start in the middle of a line
    [(and (styled-text? text) (rich? d)) (fit-styled-text (state-rich-text d) from text)]
    [(and (or (view-context-styled? c) (pair? (view-context-typed c))) (string? text) (not (string=? text "")) (memq event '(typing new-line paste complete)))
     (define here (style-at c from to event))
     (define around (for/hash ([r (in-list (property-set-in (editor-state-properties (view-context-document c)) from to))]
                               #:when (and (< (car r) from) (< to (cadr r)) (goes-with-typing? c (caddr r) (cadddr r))))
                      (values (caddr r) (cadddr r))))
     (if (equal? here around) text
         (styled-text text (for/list ([(key value) (in-hash here)]) (list 0 (string-length text) key value))))]
    [else text]))
;; Whether typed text has a property of the text that it follows.
(define (goes-with-typing? c key value)
  (or (and (view-context-styled? c) (styled-text-property? key value))
      (and (member key (view-context-typed c)) #t)))
;; What text put in place of [from, to) has, a hash from style to value: what the first character it replaces has, else the
;; one before it, or at a line's start the one after; with the styles that are switched. A link ends where its text does,
;; and a new line after a heading is none.
(define (style-at c from to event)
  (define t (text-of c)) (define ps (editor-state-properties (view-context-document c)))
  (define (break? p) (char=? (rope-char-ref t p) #\newline))
  (define like
    (cond [(< from to) from]
          [(and (or (= from 0) (break? (sub1 from))) (< from (rope-length t)) (not (break? from))) from]
          [(> from 0) (sub1 from)]
          [else #f]))
  (define there (if like (property-set-at ps like) (hash)))
  (define (goes-on? key)
    (case key
      [(link) (for/or ([r (in-list (property-set-in ps from to))]) (and (eq? (caddr r) 'link) (< (car r) from) (< to (cadr r))))]
      [(heading) (not (eq? event 'new-line))]
      [else #t]))
  (define kept (for/hash ([(key value) (in-hash there)] #:when (and (goes-with-typing? c key value) (goes-on? key))) (values key value)))
  (for/fold ([h kept]) ([key (in-list (if (view-context-styled? c) (text-view-state-switched (view-context-state c)) '()))])
    (if (hash-has-key? h key) (hash-remove h key) (hash-set h key #t))))
;; The transaction that pastes text: a line to each range when there are as many of both, as copying them gave, else all of
;; it at each.
(define (view-paste c text)
  (define s (view-context-state c))
  (define n (selection-count (text-view-state-selection s)))
  (define table? (and (styled-text? text) (styled-text-table? text)))
  (define lines (and (> n 1) (not (text-view-state-corners s)) (not table?) (list->vector (lines-of text))))
  (cond
    [(and lines (= (vector-length lines) n))
     (edit-each c (lambda (r i) (list (sel-range-from r) (sel-range-to r) (vector-ref lines i))) 'paste)]
    [(and (text-view-state-corners s) (paste-cells c text))]
    [else (view-replace c text #:event 'paste)]))
;; Into whole cells: a table, or lines that are one (text->table), cell by cell from the first one on. Else #f.
(define (paste-cells c text)
  (define d (view-context-document c))
  (define ranges (sort (selection-ranges (text-view-state-selection (view-context-state c))) < #:key sel-range-from))
  (define at (sel-range-from (car ranges)))
  (define t (and (rich? d) (geometry-table (view-context-flow c) at)))
  (define rows (and t (remove-duplicates (for*/list ([r (in-list ranges)] [cell (in-value (text-table-cell-at t (sel-range-from r)))] #:when cell) (text-table-cell-row cell)))))
  (define table (and rows (pair? rows) (text->table text (length rows))))
  (and table (table-edit c (lambda (d*) (paste-table-cells d* at table #:merged-cells? (eq? #t (state-merged-cells d)))) 'paste)))
(define (rich? d) (and (state-merged-cells d) #t))
;; A line break at the end starts no other line.
(define (lines-of text)
  (define lines (if (styled-text? text) (styled-text-split text) (string-split text "\n" #:trim? #f)))
  (if (and (pair? lines) (pair? (cdr lines)) (string=? (string-of (last lines)) "")) (drop-right lines 1) lines))
(define (signed c event)
  (define by (current-author))      ; an assistant's edit is the person's to undo, and known as the assistant's (rally #700)
  (append (if (eq? by 'person) '() (list (cons author-annotation by)))
          (list (cons source-annotation 'person) (cons user-event-annotation event) (cons time-annotation (view-context-time c)))))
;; The transaction that puts text in at pos and selects it. moved: the range it was dragged from, which goes in the same
;; edit; pos is not inside it.
(define (view-drop c text0 pos #:moved [moved #f])
  (define d (view-context-document c))
  (define text (if (and (styled-text? text0) (rich? d)) (fit-styled-text (state-rich-text d) pos text0) text0))
  (define str (string-of text))
  (define at (if (and moved (>= pos (cdr moved))) (- pos (- (cdr moved) (car moved))) pos))
  (make-transaction (with-view-selection c)
                    #:changes (cons (list pos pos str) (if moved (list (list (car moved) (cdr moved) "")) '()))
                    #:selection (selection-single at (+ at (string-length str)))
                    #:effects (effects-of text at)
                    #:annotations (signed c 'drop)))
;; The document with the view's own selection, which undo then brings back.
(define (with-view-selection c)
  (define d (view-context-document c))
  (define sel (text-view-state-selection (view-context-state c)))
  (if (equal? sel (editor-state-selection d)) d (apply-transaction d (make-transaction d #:selection sel))))

(define ((delete-to where event) c)
  (define singles (view-singles (view-context-state c)))
  (if (text-view-state-corners (view-context-state c))
      (replace-cells c "" 'delete)
      (delete-spans c (for/list ([s (in-list singles)]) (span-to-delete (with-state c s) where))
                    (if (andmap selected? singles) 'delete event))))
;; What goes for the one range of c: its text, or with nothing selected what is between the caret and where that says.
(define (span-to-delete c where)
  (define s (view-context-state c))
  (define caret (text-view-state-caret s))
  (cond
    [(selected? s) (span-of s)]
    [else
     (define p (edit-end (view-context-flow c) caret (where c caret)))
     ;; what a fold hides beside the caret stays: only the character that shows goes
     (if (< p caret) (cons p (visible-end c p caret)) (cons (visible-start c caret p) p))]))
(define (span-of s) (cons (view-selection-from s) (view-selection-to s)))
;; The edit that takes out a span for each range, in their order; #t when all of them are empty.
(define (delete-spans c spans event #:doing [doing #f])
  (define (empty-span? p) (= (car p) (cdr p)))
  (cond
    [(andmap empty-span? spans) #t]
    [else
     (define tr
       (cond [(null? (cdr spans)) (view-replace c "" #:from (caar spans) #:to (cdar spans) #:event event)]
             [else (define by-index (list->vector spans))
                   (edit-each c (lambda (_r i) (define p (vector-ref by-index i)) (and (not (empty-span? p)) (list (car p) (cdr p) ""))) event)]))
     (if doing (transaction-with-annotation tr doing-annotation doing) tr)]))
(define (visible-end c p caret) (if (= 1 (- caret p)) caret (let ([h (hidden c p caret)]) (if (and h (= (cdr h) caret)) (max p (car h)) caret))))
(define (visible-start c caret p) (if (= 1 (- p caret)) caret (let ([h (hidden c caret p)]) (if (and h (= (car h) caret)) (min p (cdr h)) caret))))
(define (hidden c from to)
  (define h (geometry-hidden (view-context-flow c) from to))
  (and h (not (and (= (car h) from) (= (cdr h) to))) h))      ; the whole step is the unit itself: it goes as one

(define (move-history step)
  (lambda (c) (or (with-handlers ([exn:fail:contract? (lambda (e) #f)]) (step (view-context-document c))) #t)))
;; What is selected, a line for each range where there are several; an empty one has none. Whole cells are a table.
(define (selected-text c)
  (define d (view-context-document c))
  (define corners (text-view-state-corners (view-context-state c)))
  (or (and corners (rich? d) (table-cells-text (state-rich-text d) (car corners) (cdr corners)))
      (styled-text-join (for/list ([s (in-list (view-singles (view-context-state c)))] #:when (selected? s))
                          (document-slice d (view-selection-from s) (view-selection-to s)))
                        "\n")))
(define (document-slice d from to)
  (if (rich? d) (rich-text-slice (state-rich-text d) from to) (state-styled-text d from to)))
(define (copy c)
  (define s (view-context-state c))
  (when (ormap selected? (view-singles s)) (copied! (selected-text c)))
  (if (marking? s) (unmarked s) #t))
(define (copied! st)
  (keep-cut! st)
  (set-clipboard! (styled-text->clip st)))
;; Text in a style goes out as HTML and RTF besides, and any other as the plain text alone, so that it takes the style of
;; what it is pasted into.
(define (styled-text->clip st)
  (define plain (as-text (styled-text->string st)))
  (if (styled-text-plain? st)
      (clip plain)
      (clip (as-html (lambda () (styled-text->html st))) (as-rtf (lambda () (styled-text->rtf st))) plain)))
(define (cut c)
  (copy c)
  (if (text-view-state-corners (view-context-state c))
      (replace-cells c "" 'cut)
      (delete-spans c (map span-of (view-singles (view-context-state c))) 'cut)))
;; Cuts from each caret to where that says, whatever is selected. One right after another goes on it: the clipboard then has both.
(define ((cut-to where side) c)
  (define s (uncornered (view-context-state c)))
  (define spans
    (for/list ([q (in-list (view-singles s))])
      (define caret (text-view-state-caret q))
      (define p (edit-end (view-context-flow c) caret (where c caret)))
      (cons (min p caret) (max p caret))))
  (define what (for/list ([p (in-list spans)] #:when (< (car p) (cdr p))) (document-slice (view-context-document c) (car p) (cdr p))))
  (cond
    [(null? what) #t]
    [else
     (define st (styled-text-join what "\n"))
     (define all (if (eq? (text-view-state-doing s) 'cutting) (extend-cut! st side) (begin (keep-cut! st) st)))
     (set-clipboard! (styled-text->clip all))
     ;; from the carets: what is selected stays
     (define at-carets (with-state c (view-each s (lambda (q) (view-move q (text-view-state-caret q))))))
     (delete-spans at-carets spans 'cut #:doing 'cutting)]))
;; The end of the caret's line, or its line break from there
(define (line-end t caret)
  (define n (rope-length t))
  (define end (let next ([p caret]) (if (or (= p n) (char=? (rope-char-ref t p) #\newline)) p (next (add1 p)))))
  (if (= end caret) (min n (add1 caret)) end))
;; An earlier cut in place of what was pasted just now, and each time one earlier than that.
(define (paste-earlier c)
  (define last-paste (text-view-state-doing (view-context-state c)))
  (define i (and (pasted? last-paste) (positive? (cut-history-length))
                 (let ([at (pasted-at last-paste)])
                   (cond [at (add1 at)]
                         ;; the clipboard's text may be the newest cut, or another program's
                         [(equal? (rope-ref-string (text-of c) (pasted-from last-paste) (pasted-to last-paste)) (string-of (earlier-cut 0))) 1]
                         [else 0]))))
  (define-values (from to) (if i (values (pasted-from last-paste) (pasted-to last-paste)) (values 0 0)))
  (cond
    ;; with one cut there is no other
    [(and i (not (equal? (string-of (earlier-cut i)) (rope-ref-string (text-of c) from to))) (may-paste-heard?))
     (define tr (view-replace c (earlier-cut i) #:from from #:to to #:event 'paste))
     (define end (sel-range-head (selection-main (transaction-selection tr))))
     (transaction-with-annotation tr doing-annotation (pasted from end i))]
    [else #t]))
;; the view asks for the clipboard's text, which the system may give only later (rally #61)
(define (paste c) 'paste)
;; what it asks for has no styles of its own, and takes those there (#343)
(define (paste-plain c) 'paste-plain)
;; the view asks its #:completions, which answers on a thread of its own (rally #352)
(define (complete c) 'complete)

;; ---- commands: tables (#363) -------------------------------------------------------------------------

;; To the cell after the caret's, or before it, with its text selected; from the last one into a new row. Not for these
;; outside a table, nor before its first cell, so that Tab and Shift-Tab leave the text there.
(define ((cell-beside way) c)
  (define s (uncornered (view-context-state c))) (define f (view-context-flow c))
  (define caret (text-view-state-caret s))
  (define t (geometry-table f caret))
  (define here (and t (text-table-cell-at t caret)))
  (define cells (if here (append-map text-table-row-cells (text-table-rows t)) '()))
  (define next (for/first ([cell (in-list cells)] [after (in-list (if (pair? cells) (cdr cells) '()))]
                           #:when (eq? here (if (eq? way 'next) cell after)))
                 (if (eq? way 'next) after cell)))
  (cond
    [next (view-move (view-move s (text-table-cell-from next)) (text-table-cell-to next) 'before #:extend? #t)]
    [(and here (eq? way 'next))
     (define last-row (text-table-cell-ref t (sub1 (length (text-table-rows t))) 0))   ; its first cell, for the caret to go below
     (table-edit c (lambda (d) (insert-table-row d (text-table-cell-from last-row))) 'table-row)]
    [else #f]))
(define (paragraph-above-table c)
  (table-edit c (lambda (d) (insert-paragraph-above-table d (text-view-state-caret (uncornered (view-context-state c))))) 'table-paragraph))
;; The cells that are selected whole as one cell, and the caret's cell taken apart.
(define (merge-cells c)
  (define corners (text-view-state-corners (view-context-state c)))
  (define merged? (eq? #t (state-merged-cells (view-context-document c))))
  (and corners merged? (table-edit c (lambda (d) (merge-table-cells d (car corners) (cdr corners))) 'table-merge)))
(define (split-cell c)
  (define s (view-context-state c))
  (define at (if (text-view-state-corners s) (car (text-view-state-corners s)) (text-view-state-caret s)))
  (table-edit c (lambda (d) (split-table-cell d at)) 'table-split))
;; A new page where the caret is, in place of what is selected; #f in a table, and in a text that is no rich one.
(define (view-page-break c)
  (define s (view-context-state c))
  (and (state-merged-cells (view-context-document c))
       (table-edit c (lambda (d) (insert-page-break d (view-selection-from s) (view-selection-to s))) 'page-break)))
(define (command-refusal d name)
  (define merged-cells (state-merged-cells d))
  (and (eq? name 'merge-cells) (string? merged-cells) merged-cells))
;; What a command of the text package's gives for the document, as an edit of the person's; #f when it has nothing to do.
(define (table-edit c command event)
  (define d (with-view-selection c))
  (define-values (change selection) (command (state-rich-text d)))
  (rich-text-transaction d change selection #:annotations (signed c event)))

;; ---- commands: styles (#343) -----------------------------------------------------------------------

(define (selected-spans c) (for/list ([s (in-list (view-singles (view-context-state c)))] #:when (selected? s)) (span-of s)))
(define (view-context-styles c)
  (define spans (selected-spans c))
  (define ps (editor-state-properties (view-context-document c)))
  ;; two ranges of one style that touch are one, so what is all in a style is in one range of it
  (define (all-in? span key)
    (for/or ([r (in-list (property-set-in ps (car span) (cdr span)))])
      (and (eq? (caddr r) key) (styled-text-property? key (cadddr r)) (<= (car r) (car span)) (<= (cdr span) (cadr r)))))
  (define caret (text-view-state-caret (view-context-state c)))
  (define typed (if (null? spans) (style-at c caret caret 'typing) (hash)))
  (filter (lambda (key) (if (null? spans) (hash-has-key? typed key) (andmap (lambda (span) (all-in? span key)) spans))) styled-text-keys))
;; Takes the style from what is selected when all of that has it, else gives it to all; with nothing selected, switches it
;; for what is typed next.
(define ((switch-style key) c)
  (define s (view-context-state c))
  (define spans (selected-spans c))
  (cond
    [(not (view-context-styled? c)) #f]
    [(null? spans)
     (define now (text-view-state-switched s))
     (struct-copy text-view-state s [switched (if (memq key now) (remq key now) (cons key now))])]
    [else
     (define on? (memq key (view-context-styles c)))
     (make-transaction (with-view-selection c) #:selection (text-view-state-selection s)
                       #:effects (for/list ([span (in-list spans)])
                                   (if on?
                                       (effect remove-property-effect (list (car span) (cdr span) key))
                                       (effect set-property-effect (list (car span) (cdr span) key #t))))
                       #:annotations (signed c 'style))]))

(define ((of-one-range command) c) (command (with-state c (uncornered (view-context-state c)))))
;; Where a move, a deletion or a cut by word from p ends, by the words of the view.
(define (a-word-back c p) (word-back (text-of c) p (view-context-words c)))
(define (a-word-forward c p) (word-forward (text-of c) p (view-context-words c)))
(define text-commands
  (hasheq
   'left (at-each-caret (arrow 'left)) 'right (at-each-caret (arrow 'right))
   'up (at-each-caret (rows-by (lambda (c) -1))) 'down (at-each-caret (rows-by (lambda (c) 1)))
   'page-up (at-each-caret (rows-by (lambda (c) (- (view-context-page c))))) 'page-down (at-each-caret (rows-by view-context-page))
   'word-back (at-each-caret (lambda (c) (to c (a-word-back c (text-view-state-caret (view-context-state c))))))
   'word-forward (at-each-caret (lambda (c) (to c (a-word-forward c (text-view-state-caret (view-context-state c))) 'before)))
   'row-start (at-each-caret row-start) 'row-end (at-each-caret row-end)
   'text-start (of-one-range (lambda (c) (to c 0))) 'text-end (of-one-range (lambda (c) (to c (rope-length (text-of c)) 'before)))
   'select-all select-all 'select-sentence (at-each-caret select-sentence) 'set-mark set-mark 'swap-ends swap-ends 'cancel cancel
   'cut-to-line-end (cut-to (lambda (c p) (line-end (text-of c) p)) 'after) 'cut-word-forward (cut-to a-word-forward 'after) 'cut-word-back (cut-to a-word-back 'before)
   'paste-earlier paste-earlier
   'caret-above (caret-beside 'above) 'caret-below (caret-beside 'below)
   'select-next-match select-next-match 'select-all-matches select-all-matches 'one-selection one-selection
   'delete-back (delete-to (lambda (c p) (geometry-step (view-context-flow c) p 'back)) 'delete)
   'delete-forward (delete-to (lambda (c p) (geometry-step (view-context-flow c) p 'forward)) 'delete)
   'delete-word-back (delete-to a-word-back 'delete-word)
   'delete-word-forward (delete-to a-word-forward 'delete-word)
   'delete-to-row-start (delete-to (lambda (c p) (let-values ([(from _to) (row-now c)]) from)) 'delete-word)
   'new-line (lambda (c) (view-replace c "\n" #:event 'new-line))
   'undo (move-history undo-transaction) 'redo (move-history redo-transaction)
   'next-cell (cell-beside 'next) 'previous-cell (cell-beside 'previous) 'paragraph-above-table paragraph-above-table
   'merge-cells merge-cells 'split-cell split-cell 'page-break (lambda (c) 'page-break)
   'dont-link (lambda (c) 'dont-link) 'link-again (lambda (c) 'link-again)
   'copy copy 'cut cut 'paste paste 'paste-plain paste-plain 'complete complete
   'bold (switch-style 'bold) 'italic (switch-style 'italic)
   'underline (switch-style 'underline) 'strike (switch-style 'strike) 'code (switch-style 'code)))
;; ---- keys -----------------------------------------------------------------------------------------

(define (key->command keymap key mods)
  (define-values (v extend?) (keymap-lookup keymap key mods))
  (define command (if (more-keys? v) begin-sequence (if (symbol? v) (hash-ref text-commands v #f) v)))
  (values command (and command extend?)))

;; The key begins a sequence: the root waits for the next.
(define (begin-sequence c) (await-more-keys!) #t)
