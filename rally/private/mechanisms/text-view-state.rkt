#lang racket/base
;; What one view of a text holds, and what its keys do (layer 2; docs/DESIGN.md section 11, C2, #123). Pure: the state
;; is an immutable value, a command is a function from where the view is to what comes next, and a keymap is a hash
;; from keys to commands. An element draws the state and applies what a command returns; tests need no element.
;;
;;   (text-view-state top offset scroll-x selection affinity goal-x others preedit switched corners)
;;       top, offset   the row at the top of the view, by a position in it, and how much of it is scrolled out
;;                     On pages of paper it may be below 0: the view then starts in the margin above that row
;;       scroll-x      how far unwrapped text is scrolled
;;       selection     the text package's: one range or several (rally #355), one of them the main one. A range is a fixed
;;                     end and the end that moves, its caret; equal when nothing is selected
;;       affinity      which side of its position the main caret is drawn on (text-layout.rkt)
;;       goal-x        the x that Up and Down keep the main caret to, or #f
;;       others        the same two for the other carets, a hash from a caret's position to (cons affinity goal-x). One
;;                     that is not there is drawn as the main one is, and has no x to keep to
;;       preedit       an input method's composition, or #f; it is at the main caret
;;       switched      the styles, 'bold or 'italic, that a command switched at the caret with nothing selected: what is typed
;;                     next has them if the text it follows has not, and the other way round, until the caret moves
;;       corners       where the selection is whole cells of a table (rally #363), a range for each: (cons anchor head), the places
;;                     it goes from and to, which Shift and a drag go on from; else #f. view-settle makes such a selection
;;   (text-view-state-anchor s) (text-view-state-caret s)   the main range's ends
;;
;;   a command: view-context -> a text-view-state (the caret moved), a transaction (the text changed),
;;              'paste (ask for the clipboard's text and insert it),
;;              'paste-plain (the same without its styles, where 'paste would bring them),
;;              'complete (ask the view's #:completions what could be typed here, and show it),
;;              'page-break (start a new page here, where the view has pages),
;;              #t (done, with nothing to change), or #f (not for this command: the key goes on)
;;   (view-context document state flow page extend? time styled? typed)   styled?: the person may style the text. What is typed or
;;                          pasted as plain text then goes on in the style of the text it follows, and the commands 'bold and
;;                          'italic have something to do (#343). typed: the names of a program's own properties that what is
;;                          typed or pasted as plain text goes on with too, styled? or not (rally #363)
;;   (view-context-styles c)        the names of styled-text.rkt that all of what is selected has, or that what is typed next will have
;;   (view-settle s flow)   s with each end of its selection where a caret can stand, and one from a cell into another as
;;                          whole cells
;;   (at-each-caret move)   the command that does for every range of the selection what move, a command that gives a state,
;;                          does for one
;;   (styled-text->clip st)     what Copy puts on the clipboard: st as HTML, RTF and plain text (rally #380)
;;   (document-slice d from to) that part of a document's text as it is copied or dragged: of a rich text (rally #363), what is
;;                              inside one cell of a table comes without the cell
;;   (command-refusal document name)   why the command of that name is off in the document, for the person to read, or #f: that of
;;                              rich-text-extension for 'merge-cells (rally #363)
;;   (key->command keymap key mods)   -> (values command extend?), or #f and #f
;;
;;   (completions from choices)       what a view's #:completions answers (rally #352): the text from `from` to the caret
;;                                    is what a choice would replace. A choice is a string, or (completion label text)
;;                                    where what the list shows is not what goes into the text
;;   (word-completions document position)   the words of the text that start as the word before position does
;;
;; A keymap's command is a name from text-commands or a procedure. Its keys, and each system's own keymap, are
;; keys.rkt's.
(require racket/contract/base racket/list racket/string "input.rkt" (only-in "../tree/keys.rkt" keymap-lookup key/c key-spec/c) "../base/text-lib.rkt" "text-flow.rkt" "../drawing/text-layout.rkt" "../base/rich-text.rkt"
         (only-in "../tree/clipboard.rkt" set-clipboard! clip clip? as-html as-rtf as-text))
(define position/c exact-nonnegative-integer?)
(define text/c (or/c string? styled-text?))
(define command/c (procedure-arity-includes/c 1))
(define others/c (hash/c position/c (cons/c affinity/c (or/c #f real?)) #:immutable #t #:flat? #t))
(define keymap/c (hash/c key-spec/c (or/c symbol? (procedure-arity-includes/c 1)) #:immutable #t #:flat? #t))
(provide
 (contract-out
  [struct text-view-state ([top position/c] [offset real?] [scroll-x (>=/c 0)] [selection selection?]
                           [affinity affinity/c] [goal-x (or/c #f real?)] [others others/c] [preedit (or/c #f preedit?)] [switched (listof symbol?)]
                           [corners (or/c #f (cons/c position/c position/c))])]
  [text-view-state-anchor (-> text-view-state? position/c)]
  [text-view-state-caret (-> text-view-state? position/c)]
  [struct preedit ([text string?] [start position/c] [length position/c])]
  [struct view-context ([document editor-state?] [state text-view-state?] [flow text-flow?] [page exact-positive-integer?]
                        [extend? boolean?] [time real?] [styled? boolean?] [typed list?])]
  [view-context-styles (-> view-context? (listof symbol?))]
  [initial-text-view-state text-view-state?]
  [view-selection-from (-> text-view-state? position/c)]
  [view-selection-to (-> text-view-state? position/c)]
  [view-move (->* (text-view-state? position/c) (affinity/c #:extend? any/c #:goal-x (or/c #f real?)) text-view-state?)]
  [view-ranges (->* (text-view-state? (listof sel-range?) position/c) (affinity/c others/c) text-view-state?)]
  [view-singles (-> text-view-state? (listof text-view-state?))]
  [view-composing (-> text-view-state? position/c text-view-state?)]
  [at-each-caret (-> (-> view-context? text-view-state?) (-> view-context? text-view-state?))]
  [view-settle (-> text-view-state? text-flow? text-view-state?)]
  [view-map (-> text-view-state? changes? text-view-state?)]
  [view-replace (->* (view-context? text/c) (#:from position/c #:to position/c #:event symbol?) transaction?)]
  [view-paste (-> view-context? text/c transaction?)]
  [view-drop (->* (view-context? text/c position/c) (#:moved (or/c #f (cons/c position/c position/c))) transaction?)]
  [view-scroll (-> text-view-state? text-flow? real? (>=/c 0) text-view-state?)]
  [view-page-break (-> view-context? (or/c #f transaction?))]
  [view-scroll-to-row (-> text-view-state? text-flow? flow-row? (>=/c 0) (>=/c 0) text-view-state?)]
  [view-rows (-> text-flow? (or/c #f (>/c 0)) (>/c 0))]
  [view-scroll-fraction (-> text-view-state? text-flow? (or/c #f (>/c 0)) (>/c 0) (real-in 0 1))]
  [view-scroll-to-fraction (-> text-view-state? text-flow? (real-in 0 1) (or/c #f (>/c 0)) (>/c 0) (>=/c 0) text-view-state?)]
  [view-reveal (-> text-view-state? text-flow? (>=/c 0) (or/c #f (>=/c 0)) text-view-state?)]
  [document-slice (-> editor-state? position/c position/c styled-text?)]
  [command-refusal (-> editor-state? symbol? (or/c #f string?))]
  [styled-text->clip (-> styled-text? clip?)]
  [text-commands (hash/c symbol? command/c #:immutable #t #:flat? #t)]
  [text-keymap/c contract?]
  [key->command (-> keymap/c key/c (listof symbol?) (values (or/c #f procedure?) boolean?))]
  [word-range (-> rope? position/c (values position/c position/c))]
  [rename make-completions completions (-> position/c (listof (or/c string? completion?)) completions?)]
  [completions? (-> any/c boolean?)]
  [completions-from (-> completions? position/c)]
  [completions-choices (-> completions? (listof (or/c string? completion?)))]
  [rename make-completion completion (-> string? string? completion?)]
  [completion? (-> any/c boolean?)]
  [completion-label (-> completion? string?)]
  [completion-text (-> completion? string?)]
  [word-completions (->* (editor-state? position/c) (#:least exact-positive-integer? #:most exact-positive-integer?) (or/c #f completions?))]))
(define text-keymap/c keymap/c)

(struct preedit (text start length) #:transparent)
(struct text-view-state (top offset scroll-x selection affinity goal-x others preedit switched corners) #:transparent)
(struct view-context (document state flow page extend? time styled? typed))
(define no-others (hasheqv))
(define initial-text-view-state (text-view-state 0 0 0 (selection-cursor 0) 'after #f no-others #f '() #f))

(define (main-range s) (selection-main (text-view-state-selection s)))
(define (text-view-state-anchor s) (sel-range-anchor (main-range s)))
(define (text-view-state-caret s) (sel-range-head (main-range s)))
(define (view-selection-from s) (min (text-view-state-anchor s) (text-view-state-caret s)))
(define (view-selection-to s) (max (text-view-state-anchor s) (text-view-state-caret s)))
(define (selected? s) (not (= (text-view-state-anchor s) (text-view-state-caret s))))

;; The state with one range, the main one with its caret moved.
(define (view-move s pos [affinity 'after] #:extend? [extend? #f] #:goal-x [goal-x #f])
  (struct-copy text-view-state s [selection (selection-single (if extend? (text-view-state-anchor s) pos) pos)]
               [affinity affinity] [goal-x goal-x] [others no-others] [switched '()] [corners #f]))

;; The state after the text changed under it: every position moves with its character.
(define (view-map s c)
  (define (to p side) (changes-map-pos c (min p (changes-length c)) #:side side))
  (struct-copy text-view-state s [top (to (text-view-state-top s) 'before)] [goal-x #f] [others no-others] [switched '()]
               [corners (let ([at (text-view-state-corners s)]) (and at (cons (to (car at) 'before) (to (cdr at) 'before))))]
               [selection (selection-update (text-view-state-selection s)
                                            (lambda (r _i) (sel-range (to (sel-range-anchor r) 'before) (to (sel-range-head r) 'before))))]))

;; ---- several ranges (#355) ------------------------------------------------------------------------

(define (several? s) (pair? (cdr (selection-ranges (text-view-state-selection s)))))
;; The state with these ranges selected, the main one at that index.
(define (view-ranges s ranges main [affinity 'before] [others no-others])
  (struct-copy text-view-state s [selection (make-selection ranges main)] [affinity affinity] [goal-x #f] [others others]
               [switched '()] [corners #f]))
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
;; The state as it is drawn while an input method composes, with the main caret at pos.
(define (view-composing s pos)
  (define sel (text-view-state-selection s))
  (view-ranges s (list-set (selection-ranges sel) (selection-main-index sel) (sel-range pos pos)) (selection-main-index sel)))

;; ---- whole cells (#363) ---------------------------------------------------------------------------

;; Each end of the selection where a caret can stand (flow-stop). One range from a cell of a table into another is then a
;; range for each cell of the rectangle between them, the head's cell the main one. A range with an end outside the table
;; stays a range of text. A text with no table is as it was.
(define (view-settle s f)
  (define (stop p) (flow-stop f (min p (rope-length (text-flow-text f))) 'forward))
  (define sel (text-view-state-selection s))
  (define settled? (for/and ([r (in-list (selection-ranges sel))]) (and (= (stop (sel-range-anchor r)) (sel-range-anchor r)) (= (stop (sel-range-head r)) (sel-range-head r)))))
  ;; the places that whole cells go from and to, while they are still in one table: an edit of a program's may have taken it
  (define corners (text-view-state-corners s))
  (define table (and corners (several? s) (flow-table-at f (min (car corners) (rope-length (text-flow-text f))))))
  (define kept? (and table (eq? table (flow-table-at f (min (cdr corners) (rope-length (text-flow-text f)))))))
  (define at (if settled? (if kept? s (struct-copy text-view-state s [corners (and (several? s) (whole-cells sel f))]))
                 (struct-copy text-view-state s [corners #f] [others no-others]
                              [selection (selection-update sel (lambda (r _i) (sel-range (stop (sel-range-anchor r)) (stop (sel-range-head r)))))])))
  (cond
    [(or (several? at) (not (selected? at))) at]
    [else
     (define anchor (text-view-state-anchor at)) (define head (text-view-state-caret at))
     (define t (flow-table-at f anchor))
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
  (define t (flow-table-at f from))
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
  (define cell (flow-cell-range f caret))
  (define t (flow-table-at f pos))
  (cond [cell (max (car cell) (min pos (cdr cell)))]
        [(not t) pos]
        [(> pos caret) (text-table-from t)]
        [else caret]))

;; ---- scrolling ------------------------------------------------------------------------------------

;; s scrolled so that off px of r are above the view. The place is kept as a position and a distance below the first
;; row that starts there.
(define (at-top s f r off)
  (define first-row (flow-top-row f (flow-row-start r)))
  (define above (let loop ([q first-row]) (if (eq? q r) 0 (+ (flow-row-height q) (loop (flow-row-after f q))))))
  (struct-copy text-view-state s [top (flow-row-start r)] [offset (+ above off)]))

;; Moves the text up by dy (down when it is negative), not past its first row, nor past its last one's end when the
;; view is h tall.
(define (view-scroll s f dy h)
  (define r0 (flow-top-row f (text-view-state-top s)))
  (define-values (r off)
    (let loop ([r r0] [off (+ (text-view-state-offset s) dy)])
      (cond [(< off 0) (define b (flow-row-before f r)) (if b (loop b (+ off (flow-row-height b))) (values r 0))]
            [(>= off (flow-row-height r)) (define n (flow-row-after f r)) (if n (loop n (- off (flow-row-height r))) (values r off))]
            [else (values r off)])))
  ;; what is left below the view's bottom; when nothing is, the last rows are moved to it
  (define-values (r* off*)
    (let loop ([q r] [below (- (+ h off))])
      (cond [(>= (+ below (flow-row-height q)) 0) (values r off)]
            [(flow-row-after f q) => (lambda (n) (loop n (+ below (flow-row-height q))))]
            [else (back f r (+ off below (flow-row-height q)))])))
  (at-top s f r* off*))
;; s scrolled so that the view starts off px below r's top, or as near that as the text's end allows.
(define (view-scroll-to-row s f r off h) (view-scroll (at-top s f r off) f 0 h))
;; The row off px down from r's top, looking back when off is negative; the text's start when there is none.
(define (back f r off)
  (cond [(>= off 0) (values r off)]
        [(flow-row-before f r) => (lambda (b) (back f b (+ off (flow-row-height b))))]
        [else (values r 0)]))

;; Where the view is in the whole text, for a program that draws a scroll bar and has nothing but a flow. The height of text not laid out
;; is not known, so rows are reckoned: one for each line, and one more for each row-length characters (#f: rows do not wrap). The text
;; view's own bar goes by the heights themselves (flow-heights.rkt).
(define (rows-to f pos row-length)
  (define t (text-flow-text f))
  (+ (sub1 (rope-offset->line t pos)) (if row-length (/ pos row-length) 0)))
(define (view-rows f row-length) (add1 (rows-to f (rope-length (text-flow-text f)) row-length)))
;; How far into a row's share of the reckoning off px is, as (values its start's rows, its share).
(define (share-of f r row-length)
  (define a (rows-to f (flow-row-start r) row-length))
  (define next (flow-row-after f r))
  (values a (if next (- (rows-to f (flow-row-start next) row-length) a) 1)))
;; From 0, at the start, to 1, where the last row is in a view of `visible` rows.
(define (view-scroll-fraction s f row-length visible)
  (define-values (r off) (let ([top (flow-top-row f (min (text-view-state-top s) (rope-length (text-flow-text f))))])
                           (let loop ([r top] [off (text-view-state-offset s)])
                             (define n (and (>= off (flow-row-height r)) (flow-row-after f r)))
                             (if n (loop n (- off (flow-row-height r))) (values r off)))))
  (define-values (a share) (share-of f r row-length))
  (define span (- (view-rows f row-length) visible))
  (if (<= span 0) (if (= a off 0) 0 1) (max 0 (min 1 (/ (+ a (* share (min 1 (/ off (flow-row-height r))))) span)))))
(define (view-scroll-to-fraction s f fraction row-length visible h)
  (define n (rope-length (text-flow-text f)))
  (cond
    [(<= fraction 0) (struct-copy text-view-state s [top 0] [offset 0])]
    [else
     (define goal (* fraction (max 0 (- (view-rows f row-length) visible))))
     ;; the last position the reckoning puts at or before the goal
     (define pos (if (>= fraction 1) n (let loop ([lo 0] [hi n]) (if (= lo hi) lo (let ([mid (quotient (+ lo hi 1) 2)]) (if (<= (rows-to f mid row-length) goal) (loop mid hi) (loop lo (sub1 mid))))))))
     (define r (flow-row-at f pos))
     (define-values (a share) (share-of f r row-length))
     (define off (* (flow-row-height r) (max 0 (min 1 (/ (- goal a) (max share 1e-6))))))
     (view-scroll (at-top s f r (if (>= fraction 1) 0 off)) f 0 h)]))

;; Scrolls as little as shows the caret whole in a view h tall, and w wide when the text is not wrapped. When it has to
;; scroll, the space above or below the caret's line comes into view too, as far as there is room beside the line.
(define (view-reveal s0 f h w)
  (define place (flow-place-at f (text-view-state-caret s0) (text-view-state-affinity s0)))
  (define r (flow-place-row place)) (define line (flow-place-line place))
  (define s (let ([top (flow-top-row f (min (text-view-state-top s0) (rope-length (text-flow-text f))))])
              (at-top s0 f top (if (flow-row-after f top) (text-view-state-offset s0) (min (text-view-state-offset s0) (flow-row-height top))))))
  (define top (flow-top-row f (text-view-state-top s)))
  (define start (flow-row-start r))
  (define line-top (+ (flow-place-y place) (flow-row-space-before line))) (define line-bottom (+ line-top (flow-row-line-height line)))
  ;; where what belongs to the line starts and ends in its row: in a table's row, the line and a little around it
  (define around (if (flow-place-cell place) 8 0))
  (define from (max 0 (- (flow-place-y place) around)))
  (define end (min (flow-row-height r) (+ (flow-place-y place) (flow-row-height line) around)))
  (define (from-above) (at-top s f r (max from (min line-top (- line-bottom h)))))
  (define down
    (cond
      [(< start (flow-row-start top)) (from-above)]
      [else
       ;; how far down the caret's row starts, or #f when that is more than a view away
       (define y
         (let loop ([q top] [y (- (text-view-state-offset s))])
           (cond [(eq? q r) y]
                 [(> (+ y (flow-row-height q)) h) #f]
                 [else (define n (flow-row-after f q)) (and n (loop n (+ y (flow-row-height q))))])))
       (cond [(and y (< (+ y line-top) 0)) (from-above)]
             [(and y (<= (+ y line-bottom) h)) s]
             [else (define-values (q off) (back f r (max (- line-bottom h) (min line-top (- end h)))))
                   (at-top s f q (max 0 off))])]))
  (cond
    [w (define x (place-caret-x f place (text-view-state-caret s) (text-view-state-affinity s)))
       (define now (text-view-state-scroll-x down))
       (struct-copy text-view-state down [scroll-x (max 0 (cond [(< x now) (- x (min x 24))] [(> x (- w 2)) (max now (+ (- x w) 24))] [else now]))])]
    [else (struct-copy text-view-state down [scroll-x 0])]))

;; ---- words ----------------------------------------------------------------------------------------

(define (word-char? c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\_ #\')) (memq (char-general-category c) '(mn mc me))))
(define ((reader t) p) (rope-char-ref t p))
(define (word-forward t pos)
  (define n (rope-length t)) (define ch (reader t))
  (let* ([p (let skip ([p pos]) (if (and (< p n) (not (word-char? (ch p)))) (skip (add1 p)) p))])
    (let on ([p p]) (if (and (< p n) (word-char? (ch p))) (on (add1 p)) p))))
(define (word-back t pos)
  (define ch (reader t))
  (let* ([p (let skip ([p pos]) (if (and (> p 0) (not (word-char? (ch (sub1 p))))) (skip (sub1 p)) p))])
    (let on ([p p]) (if (and (> p 0) (word-char? (ch (sub1 p)))) (on (sub1 p)) p))))
;; The word at pos, or the run of spaces or of other characters, within its line.
(define (word-range t pos)
  (define n (rope-length t)) (define ch (reader t))
  (define (kind c) (cond [(char=? c #\newline) 'break] [(word-char? c) 'word] [(char-whitespace? c) 'space] [else 'other]))
  (define at (cond [(and (< pos n) (not (char=? (ch pos) #\newline))) pos]
                   [(and (> pos 0) (not (char=? (ch (sub1 pos)) #\newline))) (sub1 pos)]
                   [else #f]))
  (cond
    [(not at) (values pos pos)]
    [else
     (define k (kind (ch at)))
     (values (let loop ([p at]) (if (and (> p 0) (eq? k (kind (ch (sub1 p))))) (loop (sub1 p)) p))
             (let loop ([p at]) (if (and (< p n) (eq? k (kind (ch p)))) (loop (add1 p)) p)))]))

;; ---- completions (#352) ---------------------------------------------------------------------------

;; What a program calls is a procedure, so that a choice can say more one day (a kind, a detail) by a keyword.
(struct completions (from choices) #:transparent)
(struct completion (label text) #:transparent)
(define (make-completions from choices) (completions from choices))
(define (make-completion label text) (completion label text))

;; The words of d's text that go on from the word that ends at pos, in order, at most `most` of them; #f when that word
;; has fewer than `least` characters, goes on after pos, or nothing in the text goes on from it.
(define (word-completions d pos #:least [least 2] #:most [most 50])
  (define t (editor-state-text d))
  (define n (rope-length t))
  (define at (min pos n))
  (define from (let loop ([p at]) (if (and (> p 0) (word-char? (rope-char-ref t (sub1 p)))) (loop (sub1 p)) p)))
  (cond
    [(or (< (- at from) least) (and (< at n) (word-char? (rope-char-ref t at)))) #f]
    [else
     (define words (sort (words-from t (rope-ref-string t from at)) string<?))
     (and (pair? words) (completions from (if (> (length words) most) (take words most) words)))]))

;; The words of t that begin with start and are longer, each once. It is asked after every letter typed, so it reads the
;; text's own bytes, all of them once, and copies only the words it finds, not the text (#447).
(define (words-from t start)
  (define k (string-length start))
  (define found (make-hash))
  ;; p: the position of c. from: where the word that c may go on with began, while it is start so far; 'other in another
  ;; word; #f between words. The result is from for the next character
  (define (step c p from)
    (cond
      [(not (word-char? c)) (end! p from) #f]
      [(eq? from 'other) 'other]
      [else
       (define began (or from p))
       (define i (- p began))
       (if (or (>= i k) (char=? c (string-ref start i))) began 'other)]))
  (define (end! p from)
    (when (and (exact-integer? from) (> (- p from) k))
      (hash-set! found (rope-ref-string t from p) #t)))
  (define p 0) (define from #f)
  (rope-for-each-chunk t
    (lambda (bs)
      (define n (bytes-length bs))
      (let loop ([i 0] [at p] [was from])
        (cond
          [(< i n)
           (define size (utf-8-size (bytes-ref bs i)))
           (loop (+ i size) (add1 at) (step (utf-8-char bs i size) at was))]
          [else (set! p at) (set! from was)]))))
  (end! p from)
  (hash-keys found))
;; The character that begins at i, of a chunk, which is valid UTF-8; and how many bytes it has, by its first.
(define (utf-8-size b) (cond [(< b #x80) 1] [(< b #xE0) 2] [(< b #xF0) 3] [else 4]))
(define (utf-8-char bs i size)
  (define b (bytes-ref bs i))
  (define (more k) (bitwise-and (bytes-ref bs (+ i k)) #x3F))
  (integer->char
   (case size
     [(1) b]
     [(2) (+ (* (bitwise-and b #x1F) 64) (more 1))]
     [(3) (+ (* (bitwise-and b #x0F) 4096) (* (more 1) 64) (more 2))]
     [else (+ (* (bitwise-and b #x07) 262144) (* (more 1) 4096) (* (more 2) 64) (more 3))])))

;; ---- commands: moving -----------------------------------------------------------------------------

(define (text-of c) (editor-state-text (view-context-document c)))
(define (to c pos [affinity 'after] #:goal-x [goal-x #f])
  (view-move (view-context-state c) pos affinity #:extend? (view-context-extend? c) #:goal-x goal-x))

(define ((arrow dir) c)
  (define s (view-context-state c)) (define f (view-context-flow c))
  (define caret (text-view-state-caret s))
  (define rtl? (flow-row-rtl? (flow-place-line (flow-place-at f caret (text-view-state-affinity s)))))
  (define forward? (eq? (eq? dir 'right) (not rtl?)))
  (cond
    ;; from a selection the caret goes to the end of it on that side
    [(and (selected? s) (not (view-context-extend? c)))
     (if forward? (to c (view-selection-to s) 'before) (to c (view-selection-from s) 'after))]
    [(eq? (current-caret-order) 'visual)
     (define-values (p side) (flow-move f caret (text-view-state-affinity s) dir))
     (to c p side)]
    [else (to c (flow-step f caret (if forward? 'forward 'back)))]))

;; n rows down (up when negative), keeping to the x the caret had when the first of these moves began.
(define ((rows-by count) c)
  (define s (view-context-state c)) (define f (view-context-flow c))
  (define n (count c))
  (define p0 (flow-place-at f (text-view-state-caret s) (text-view-state-affinity s)))
  (define x (or (text-view-state-goal-x s) (place-caret-x f p0 (text-view-state-caret s) (text-view-state-affinity s))))
  (define-values (p gone)
    (for/fold ([p p0] [gone 0]) ([_ (in-range (abs n))])
      (define q (flow-place-beside f p x (if (> n 0) 'down 'up)))
      (if q (values q (add1 gone)) (values p gone))))
  (cond
    ;; past the first or the last row: to the text's end on that side
    [(= gone 0) (to c (if (> n 0) (rope-length (text-of c)) 0) (if (> n 0) 'before 'after) #:goal-x x)]
    [else (define-values (pos side) (place-hit f p x)) (to c pos side #:goal-x x)]))
;; The caret's x in a place, and the position nearest an x there, both counted from the left end of the place's row.
(define (place-caret-x f p pos affinity) (+ (flow-place-x p) (flow-caret-x f (flow-place-line p) pos affinity)))
(define (place-hit f p x) (flow-hit f (flow-place-line p) (- x (flow-place-x p))))
(define (row-now c)
  (flow-place-line (flow-place-at (view-context-flow c) (text-view-state-caret (view-context-state c)) (text-view-state-affinity (view-context-state c)))))
(define (row-start c) (to c (flow-row-start (row-now c)) 'after))
(define (row-end c) (to c (flow-row-end (row-now c)) 'before))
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
  (define s (view-context-state c)) (define f (view-context-flow c))
  (define singles (view-singles s))
  (define edge (if (eq? way 'above) (first singles) (last singles)))
  (define p0 (flow-place-at f (text-view-state-caret edge) (text-view-state-affinity edge)))
  (define x (or (text-view-state-goal-x edge) (place-caret-x f p0 (text-view-state-caret edge) (text-view-state-affinity edge))))
  (define p (flow-place-beside f p0 x (if (eq? way 'above) 'up 'down)))
  (cond
    [p (define-values (pos side) (place-hit f p x))
       (add-range s (sel-range pos pos) side x)]
    [else #t]))
(define (select-word s t)
  (define-values (from to) (word-range t (text-view-state-caret s)))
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
    [else (view-each s (lambda (q) (if (selected? q) q (select-word q t))))]))
;; Every place that has the main range's text, or that is the word at the main caret.
(define (select-all-matches c)
  (define s (view-context-state c)) (define t (text-of c))
  (define word? (not (selected? s)))
  (define-values (from to) (if word? (word-range t (text-view-state-caret s)) (values (view-selection-from s) (view-selection-to s))))
  (define sel (selection-select-matches t (rope-ref-string t from to) #:near from #:whole-word? word?))
  (if sel (view-ranges s (selection-ranges sel) (selection-main-index sel)) #t))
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
                    #:effects (effects-of text from) #:annotations (signed c event)))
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
  (define t (and (rich? d) (flow-table-at (view-context-flow c) at)))
  (define rows (and t (remove-duplicates (for*/list ([r (in-list ranges)] [cell (in-value (text-table-cell-at t (sel-range-from r)))] #:when cell) (text-table-cell-row cell)))))
  (define table (and rows (pair? rows) (text->table text (length rows))))
  (and table (table-edit c (lambda (d*) (paste-table-cells d* at table #:merged-cells? (eq? #t (state-merged-cells d)))) 'paste)))
(define (rich? d) (and (state-merged-cells d) #t))
;; A line break at the end starts no other line.
(define (lines-of text)
  (define lines (if (styled-text? text) (styled-text-split text) (string-split text "\n" #:trim? #f)))
  (if (and (pair? lines) (pair? (cdr lines)) (string=? (string-of (last lines)) "")) (drop-right lines 1) lines))
(define (signed c event)
  (list (cons source-annotation 'person) (cons user-event-annotation event) (cons time-annotation (view-context-time c))))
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
(define (delete-spans c spans event)
  (define (empty-span? p) (= (car p) (cdr p)))
  (cond
    [(andmap empty-span? spans) #t]
    [(null? (cdr spans)) (view-replace c "" #:from (caar spans) #:to (cdar spans) #:event event)]
    [else (define by-index (list->vector spans))
          (edit-each c (lambda (_r i) (define p (vector-ref by-index i)) (and (not (empty-span? p)) (list (car p) (cdr p) ""))) event)]))
(define (visible-end c p caret) (if (= 1 (- caret p)) caret (let ([h (hidden c p caret)]) (if (and h (= (cdr h) caret)) (max p (car h)) caret))))
(define (visible-start c caret p) (if (= 1 (- p caret)) caret (let ([h (hidden c caret p)]) (if (and h (= (car h) caret)) (min p (cdr h)) caret))))
(define (hidden c from to)
  (define h (flow-hidden-range (view-context-flow c) from to))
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
  (when (ormap selected? (view-singles (view-context-state c))) (set-clipboard! (styled-text->clip (selected-text c))))
  #t)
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
  (define t (flow-table-at f caret))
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
(define text-commands
  (hasheq
   'left (at-each-caret (arrow 'left)) 'right (at-each-caret (arrow 'right))
   'up (at-each-caret (rows-by (lambda (c) -1))) 'down (at-each-caret (rows-by (lambda (c) 1)))
   'page-up (at-each-caret (rows-by (lambda (c) (- (view-context-page c))))) 'page-down (at-each-caret (rows-by view-context-page))
   'word-back (at-each-caret (lambda (c) (to c (word-back (text-of c) (text-view-state-caret (view-context-state c))))))
   'word-forward (at-each-caret (lambda (c) (to c (word-forward (text-of c) (text-view-state-caret (view-context-state c))) 'before)))
   'row-start (at-each-caret row-start) 'row-end (at-each-caret row-end)
   'text-start (of-one-range (lambda (c) (to c 0))) 'text-end (of-one-range (lambda (c) (to c (rope-length (text-of c)) 'before)))
   'select-all select-all
   'caret-above (caret-beside 'above) 'caret-below (caret-beside 'below)
   'select-next-match select-next-match 'select-all-matches select-all-matches 'one-selection one-selection
   'delete-back (delete-to (lambda (c p) (flow-step (view-context-flow c) p 'back)) 'delete)
   'delete-forward (delete-to (lambda (c p) (flow-step (view-context-flow c) p 'forward)) 'delete)
   'delete-word-back (delete-to (lambda (c p) (word-back (text-of c) p)) 'delete-word)
   'delete-word-forward (delete-to (lambda (c p) (word-forward (text-of c) p)) 'delete-word)
   'delete-to-row-start (delete-to (lambda (c p) (flow-row-start (row-now c))) 'delete-word)
   'new-line (lambda (c) (view-replace c "\n" #:event 'new-line))
   'undo (move-history undo-transaction) 'redo (move-history redo-transaction)
   'next-cell (cell-beside 'next) 'previous-cell (cell-beside 'previous) 'paragraph-above-table paragraph-above-table
   'merge-cells merge-cells 'split-cell split-cell 'page-break (lambda (c) 'page-break)
   'copy copy 'cut cut 'paste paste 'paste-plain paste-plain 'complete complete
   'bold (switch-style 'bold) 'italic (switch-style 'italic)))

;; ---- keys -----------------------------------------------------------------------------------------

(define (key->command keymap key mods)
  (define-values (v extend?) (keymap-lookup keymap key mods))
  (define command (if (symbol? v) (hash-ref text-commands v #f) v))
  (values command (and command extend?)))
