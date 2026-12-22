#lang racket/base
;; What one view of a text holds, and what its keys do (layer 2; docs/DESIGN.md section 11, C2, #123). Pure: the state
;; is an immutable value, a command is a function from where the view is to what comes next, and a keymap is a hash
;; from keys to commands. An element draws the state and applies what a command returns; tests need no element.
;;
;;   (text-view-state top offset scroll-x anchor caret affinity goal-x preedit)
;;       top, offset   the row at the top of the view, by a position in it, and how much of it is scrolled out
;;       scroll-x      how far unwrapped text is scrolled
;;       anchor, caret the selection's fixed end and the end that moves; equal when nothing is selected
;;       affinity      which side of the caret's position it is drawn on (text-layout.rkt)
;;       goal-x        the x that Up and Down keep to, or #f
;;       preedit       an input method's composition, or #f
;;
;;   a command: view-context -> a text-view-state (the caret moved), a transaction (the text changed),
;;              'paste (ask for the clipboard's text and insert it),
;;              'complete (ask the view's #:completions what could be typed here, and show it),
;;              #t (done, with nothing to change), or #f (not for this command: the key goes on)
;;   (view-context document state flow page extend? time)
;;   (key->command keymap key mods)   -> (values command extend?), or #f and #f
;;
;;   (completions from choices)       what a view's #:completions answers (rally #352): the text from `from` to the caret
;;                                    is what a choice would replace. A choice is a string, or (completion label text)
;;                                    where what the list shows is not what goes into the text
;;   (word-completions document position)   the words of the text that start as the word before position does
;;
;; A keymap's command is a name from text-commands or a procedure. Its keys, and each system's own keymap, are
;; keys.rkt's.
(require racket/contract/base racket/list "input.rkt" (only-in "keys.rkt" keymap-lookup key/c key-spec/c) "text-lib.rkt" "text-flow.rkt" "text-layout.rkt")
(define position/c exact-nonnegative-integer?)
(define command/c (procedure-arity-includes/c 1))
(define keymap/c (hash/c key-spec/c (or/c symbol? (procedure-arity-includes/c 1)) #:immutable #t #:flat? #t))
(provide
 (contract-out
  [struct text-view-state ([top position/c] [offset (>=/c 0)] [scroll-x (>=/c 0)] [anchor position/c] [caret position/c]
                           [affinity affinity/c] [goal-x (or/c #f real?)] [preedit (or/c #f preedit?)])]
  [struct preedit ([text string?] [start position/c] [length position/c])]
  [struct view-context ([document editor-state?] [state text-view-state?] [flow text-flow?] [page exact-positive-integer?]
                        [extend? boolean?] [time real?])]
  [initial-text-view-state text-view-state?]
  [view-selection-from (-> text-view-state? position/c)]
  [view-selection-to (-> text-view-state? position/c)]
  [view-move (->* (text-view-state? position/c) (affinity/c #:extend? any/c #:goal-x (or/c #f real?)) text-view-state?)]
  [view-map (-> text-view-state? changes? text-view-state?)]
  [view-replace (->* (view-context? string?) (#:from position/c #:to position/c #:event symbol?) transaction?)]
  [view-drop (->* (view-context? string? position/c) (#:moved (or/c #f (cons/c position/c position/c))) transaction?)]
  [view-scroll (-> text-view-state? text-flow? real? (>=/c 0) text-view-state?)]
  [view-rows (-> text-flow? (or/c #f (>/c 0)) (>/c 0))]
  [view-scroll-fraction (-> text-view-state? text-flow? (or/c #f (>/c 0)) (>/c 0) (real-in 0 1))]
  [view-scroll-to-fraction (-> text-view-state? text-flow? (real-in 0 1) (or/c #f (>/c 0)) (>/c 0) (>=/c 0) text-view-state?)]
  [view-reveal (-> text-view-state? text-flow? (>=/c 0) (or/c #f (>=/c 0)) text-view-state?)]
  [text-commands (hash/c symbol? command/c #:immutable #t #:flat? #t)]
  [text-keymap/c contract?]
  [key->command (-> keymap/c key/c (listof symbol?) (values (or/c #f procedure?) boolean?))]
  [word-range (-> rope? position/c (values position/c position/c))]
  [struct completions ([from position/c] [choices (listof (or/c string? completion?))])]
  [struct completion ([label string?] [text string?])]
  [word-completions (->* (editor-state? position/c) (#:least exact-positive-integer? #:most exact-positive-integer?) (or/c #f completions?))]))
(define text-keymap/c keymap/c)

(struct preedit (text start length) #:transparent)
(struct text-view-state (top offset scroll-x anchor caret affinity goal-x preedit) #:transparent)
(struct view-context (document state flow page extend? time))
(define initial-text-view-state (text-view-state 0 0 0 0 0 'after #f #f))

(define (view-selection-from s) (min (text-view-state-anchor s) (text-view-state-caret s)))
(define (view-selection-to s) (max (text-view-state-anchor s) (text-view-state-caret s)))
(define (selected? s) (not (= (text-view-state-anchor s) (text-view-state-caret s))))

(define (view-move s pos [affinity 'after] #:extend? [extend? #f] #:goal-x [goal-x #f])
  (struct-copy text-view-state s [caret pos] [anchor (if extend? (text-view-state-anchor s) pos)] [affinity affinity] [goal-x goal-x]))

;; The state after the text changed under it: every position moves with its character.
(define (view-map s c)
  (define (to p side) (changes-map-pos c (min p (changes-length c)) #:side side))
  (struct-copy text-view-state s [top (to (text-view-state-top s) 'before)] [goal-x #f]
               [anchor (to (text-view-state-anchor s) 'before)] [caret (to (text-view-state-caret s) 'before)]))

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
;; The row off px down from r's top, looking back when off is negative; the text's start when there is none.
(define (back f r off)
  (cond [(>= off 0) (values r off)]
        [(flow-row-before f r) => (lambda (b) (back f b (+ off (flow-row-height b))))]
        [else (values r 0)]))

;; Where the view is in the whole text, for a scroll bar. The height of text not laid out is not known, so rows are
;; reckoned: one for each line, and one more for each row-length characters (#f: rows do not wrap).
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

;; Scrolls as little as shows the caret whole in a view h tall, and w wide when the text is not wrapped.
(define (view-reveal s0 f h w)
  (define r (flow-row-at f (text-view-state-caret s0) (text-view-state-affinity s0)))
  (define s (let ([top (flow-top-row f (min (text-view-state-top s0) (rope-length (text-flow-text f))))])
              (at-top s0 f top (if (flow-row-after f top) (text-view-state-offset s0) (min (text-view-state-offset s0) (flow-row-height top))))))
  (define top (flow-top-row f (text-view-state-top s)))
  (define start (flow-row-start r))
  (define down
    (cond
      [(< start (flow-row-start top)) (at-top s f r 0)]
      [else
       ;; how far down the caret's row ends, or #f when that is more than a view away
       (define bottom
         (let loop ([q top] [y (- (text-view-state-offset s))])
           (define y* (+ y (flow-row-height q)))
           (cond [(eq? q r) y*]
                 [(> y* h) #f]
                 [else (define n (flow-row-after f q)) (if n (loop n y*) y*)])))
       (cond [(and bottom (< (- bottom (flow-row-height r)) 0)) (at-top s f r 0)]
             [(and bottom (<= bottom h)) s]
             [else (define-values (q off) (back f r (- (flow-row-height r) h)))
                   (at-top s f q (max 0 off))])]))
  (cond
    [w (define x (flow-caret-x f r (text-view-state-caret s) (text-view-state-affinity s)))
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

(struct completions (from choices) #:transparent)
(struct completion (label text) #:transparent)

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
     (define start (rope-ref-string t from at))
     (define found
       (regexp-match* (pregexp (string-append "(?<![\\p{L}\\p{N}_'])" (regexp-quote start) "[\\p{L}\\p{N}_']+")) (rope->string t)))
     (define words (sort (remove-duplicates found) string<?))
     (and (pair? words) (completions from (if (> (length words) most) (take words most) words)))]))

;; ---- commands: moving -----------------------------------------------------------------------------

(define (text-of c) (editor-state-text (view-context-document c)))
(define (to c pos [affinity 'after] #:goal-x [goal-x #f])
  (view-move (view-context-state c) pos affinity #:extend? (view-context-extend? c) #:goal-x goal-x))

(define ((arrow dir) c)
  (define s (view-context-state c)) (define f (view-context-flow c))
  (define caret (text-view-state-caret s))
  (define rtl? (flow-row-rtl? (flow-row-at f caret (text-view-state-affinity s))))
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
  (define r0 (flow-row-at f (text-view-state-caret s) (text-view-state-affinity s)))
  (define x (or (text-view-state-goal-x s) (flow-caret-x f r0 (text-view-state-caret s) (text-view-state-affinity s))))
  (define-values (r gone)
    (for/fold ([r r0] [gone 0]) ([_ (in-range (abs n))])
      (define q (if (> n 0) (flow-row-after f r) (flow-row-before f r)))
      (if q (values q (add1 gone)) (values r gone))))
  (cond
    ;; past the first or the last row: to the text's end on that side
    [(= gone 0) (to c (if (> n 0) (rope-length (text-of c)) 0) (if (> n 0) 'before 'after) #:goal-x x)]
    [else (define-values (p side) (flow-hit f r x)) (to c p side #:goal-x x)]))
(define (row-now c) (flow-row-at (view-context-flow c) (text-view-state-caret (view-context-state c)) (text-view-state-affinity (view-context-state c))))
(define (row-start c) (to c (flow-row-start (row-now c)) 'after))
(define (row-end c) (to c (flow-row-end (row-now c)) 'before))
(define (select-all c) (view-move (view-move (view-context-state c) 0) (rope-length (text-of c)) 'before #:extend? #t))

;; ---- commands: editing ----------------------------------------------------------------------------

;; The transaction that puts str in place of [from, to), the selection unless they are given, with the caret after it.
(define (view-replace c str #:from [from (view-selection-from (view-context-state c))] #:to [to (view-selection-to (view-context-state c))]
                      #:event [event 'typing])
  (make-transaction (with-view-selection c) #:changes (list (list from to str)) #:selection (selection-cursor (+ from (string-length str)))
                    #:annotations (signed c event)))
(define (signed c event)
  (list (cons source-annotation 'person) (cons user-event-annotation event) (cons time-annotation (view-context-time c))))
;; The transaction that puts str in at pos and selects it. moved: the range it was dragged from, which goes in the same
;; edit; pos is not inside it.
(define (view-drop c str pos #:moved [moved #f])
  (define at (if (and moved (>= pos (cdr moved))) (- pos (- (cdr moved) (car moved))) pos))
  (make-transaction (with-view-selection c)
                    #:changes (cons (list pos pos str) (if moved (list (list (car moved) (cdr moved) "")) '()))
                    #:selection (selection-single at (+ at (string-length str)))
                    #:annotations (signed c 'drop)))
;; The document with the view's own selection, which undo then brings back.
(define (with-view-selection c)
  (define d (view-context-document c)) (define s (view-context-state c))
  (define sel (selection-single (text-view-state-anchor s) (text-view-state-caret s)))
  (if (equal? sel (editor-state-selection d)) d (apply-transaction d (make-transaction d #:selection sel))))

(define ((delete-to where event) c)
  (define s (view-context-state c))
  (define caret (text-view-state-caret s))
  (cond
    [(selected? s) (view-replace c "" #:event 'delete)]
    [else
     (define p (where c caret))
     ;; what a fold hides beside the caret stays: only the character that shows goes
     (define-values (from to) (if (< p caret) (values p (visible-end c p caret)) (values (visible-start c caret p) p)))
     (if (= from to) #t (view-replace c "" #:from from #:to to #:event event))]))
(define (visible-end c p caret) (if (= 1 (- caret p)) caret (let ([h (hidden c p caret)]) (if (and h (= (cdr h) caret)) (max p (car h)) caret))))
(define (visible-start c caret p) (if (= 1 (- p caret)) caret (let ([h (hidden c caret p)]) (if (and h (= (car h) caret)) (min p (cdr h)) caret))))
(define (hidden c from to)
  (define h (flow-hidden-range (view-context-flow c) from to))
  (and h (not (and (= (car h) from) (= (cdr h) to))) h))      ; the whole step is the unit itself: it goes as one

(define (move-history step)
  (lambda (c) (or (with-handlers ([exn:fail:contract? (lambda (e) #f)]) (step (view-context-document c))) #t)))
(define (selected-text c)
  (define s (view-context-state c))
  (rope-ref-string (text-of c) (view-selection-from s) (view-selection-to s)))
(define (copy c)
  (when (selected? (view-context-state c)) (copy-to-clipboard! (selected-text c)))
  #t)
(define (cut c)
  (copy c)
  (if (selected? (view-context-state c)) (view-replace c "" #:event 'cut) #t))
;; the view asks for the clipboard's text, which the system may give only later (rally #61)
(define (paste c) 'paste)
;; the view asks its #:completions, which answers on a thread of its own (rally #352)
(define (complete c) 'complete)

(define text-commands
  (hasheq
   'left (arrow 'left) 'right (arrow 'right)
   'up (rows-by (lambda (c) -1)) 'down (rows-by (lambda (c) 1))
   'page-up (rows-by (lambda (c) (- (view-context-page c)))) 'page-down (rows-by view-context-page)
   'word-back (lambda (c) (to c (word-back (text-of c) (text-view-state-caret (view-context-state c)))))
   'word-forward (lambda (c) (to c (word-forward (text-of c) (text-view-state-caret (view-context-state c))) 'before))
   'row-start row-start 'row-end row-end
   'text-start (lambda (c) (to c 0)) 'text-end (lambda (c) (to c (rope-length (text-of c)) 'before))
   'select-all select-all
   'delete-back (delete-to (lambda (c p) (flow-step (view-context-flow c) p 'back)) 'delete)
   'delete-forward (delete-to (lambda (c p) (flow-step (view-context-flow c) p 'forward)) 'delete)
   'delete-word-back (delete-to (lambda (c p) (word-back (text-of c) p)) 'delete-word)
   'delete-word-forward (delete-to (lambda (c p) (word-forward (text-of c) p)) 'delete-word)
   'delete-to-row-start (delete-to (lambda (c p) (flow-row-start (row-now c))) 'delete-word)
   'new-line (lambda (c) (view-replace c "\n" #:event 'new-line))
   'undo (move-history undo-transaction) 'redo (move-history redo-transaction)
   'copy copy 'cut cut 'paste paste 'complete complete))

;; ---- keys -----------------------------------------------------------------------------------------

(define (key->command keymap key mods)
  (define-values (v extend?) (keymap-lookup keymap key mods))
  (define command (if (symbol? v) (hash-ref text-commands v #f) v))
  (values command (and command extend?)))
