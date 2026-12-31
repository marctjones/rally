#lang racket/base
;; What one view of a text holds, and what its keys do (layer 2; docs/DESIGN.md section 11, C2, #123). Pure: the state
;; is an immutable value, a command is a function from where the view is to what comes next, and a keymap is a hash
;; from keys to commands. An element draws the state and applies what a command returns; tests need no element.
;;
;;   (text-view-state top offset part scroll-x selection affinity goal-x others preedit switched corners doing)
;;       top, offset   the row at the top of the view, by a position in it, and how much of it is scrolled out
;;                     On pages of paper it may be below 0: the view then starts in the margin above that row
;;       part          #f, or on pages of paper, where a table's row goes over several and top and offset leave open which of them the view is at: how many
;;                     pages after the first of them (elements/text/sheets.rkt)
;;       scroll-x      how far unwrapped text is scrolled
;;       selection     the text package's: one range or several (rally #355), one of them the main one. A range is a fixed
;;                     end and the end that moves, its caret; equal when nothing is selected
;;       affinity      which side of its position the main caret is drawn on (text-layout.rkt)
;;       goal-x        the x that Up and Down keep the main caret to, or #f
;;       others        the same two for the other carets, a hash from a caret's position to (cons affinity goal-x). One
;;                     that is not there is drawn as the main one is, and has no x to keep to
;;       preedit       an input method's composition, or #f; it is at the main caret
;;       switched      the styles, 'bold, 'italic, 'underline, 'strike or 'code, that a command switched at the caret with nothing selected: what is typed
;;                     next has them if the text it follows has not, and the other way round, until the caret moves
;;       corners       where the selection is whole cells of a table (rally #363), a range for each: (cons anchor head), the places
;;                     it goes from and to, which Shift and a drag go on from; else #f. view-settle makes such a selection
;;       doing         what the last command leaves for the next one (rally #691): 'marking, from 'set-mark on, while every move of the caret
;;                     selects; 'cutting, after a cut that the next one goes on; one of text-editing.rkt's own after a paste; or #f
;;   (text-view-state-anchor s) (text-view-state-caret s)   the main range's ends
;;
;;   a command: view-context -> a text-view-state (the caret moved), a transaction (the text changed),
;;              'paste (ask for the clipboard's text and insert it),
;;              'paste-plain (the same without its styles, where 'paste would bring them),
;;              'complete (ask the view's #:completions what could be typed here, and show it),
;;              'dont-link, 'link-again (the name at the caret that a recognizer found is no link here, or is one after all),
;;              'page-break (start a new page here, where the view has pages),
;;              #t (done, with nothing to change), or #f (not for this command: the key goes on)
;;   (view-context document state flow page extend? time styled? typed words)   styled?: the person may style the text. What is typed or
;;                          pasted as plain text then goes on in the style of the text it follows, and the style commands
;;                          have something to do (#343, #551). typed: the names of a program's own properties that what is
;;                          typed or pasted as plain text goes on with too, styled? or not (rally #363). words: what a word is in this view,
;;                          for word-range and the like (base/text-words.rkt, rally #877)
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
;;                                    where what the list shows is not what goes into the text. A procedure in place of the
;;                                    text puts nothing in: it is called with the view, from and to (rally #625)
;;   (word-completions document position)   the words of the text that start as the word before position does
;;
;; A keymap's command is a name from text-commands or a procedure. Its keys, and each system's own keymap, are
;; keys.rkt's.
(require "../base/contract.rkt" racket/list racket/string (only-in "../tree/keys.rkt" key/c shortcut/c) "../base/text-lib.rkt" "../base/text-words.rkt" "text-flow.rkt" "../drawing/text-layout.rkt" "../base/rich-text.rkt"
         "text-editing.rkt" (only-in "../tree/clipboard.rkt" clip?))
(define position/c exact-nonnegative-integer?)
(define text/c (or/c string? styled-text?))
(define command/c (procedure-arity-includes/c 1))
(define others/c (hash/c position/c (cons/c affinity/c (or/c #f real?)) #:immutable #t #:flat? #t))
(define keymap/c (hash/c shortcut/c (or/c symbol? (procedure-arity-includes/c 1)) #:immutable #t #:flat? #t))
(provide
 (contract-out
  [struct text-view-state ([top position/c] [offset real?] [part (or/c #f position/c)] [scroll-x (>=/c 0)] [selection selection?]
                           [affinity affinity/c] [goal-x (or/c #f real?)] [others others/c] [preedit (or/c #f preedit?)] [switched (listof symbol?)]
                           [corners (or/c #f (cons/c position/c position/c))] [doing any/c])]
  [text-view-state-anchor (-> text-view-state? position/c)]
  [text-view-state-caret (-> text-view-state? position/c)]
  [struct preedit ([text string?] [start position/c] [length position/c])]
  [struct view-context ([document editor-state?] [state text-view-state?] [flow text-flow?] [page exact-positive-integer?]
                        [extend? boolean?] [time real?] [styled? boolean?] [typed list?] [words word-rule/c])]
  [view-context-styles (-> view-context? (listof symbol?))]
  [initial-text-view-state text-view-state?]
  [view-selection-from (-> text-view-state? position/c)]
  [view-selection-to (-> text-view-state? position/c)]
  [view-move (->* (text-view-state? position/c) (affinity/c #:extend? any/c #:goal-x (or/c #f real?)) text-view-state?)]
  [view-ranges (->* (text-view-state? (listof sel-range?) position/c) (affinity/c others/c) text-view-state?)]
  [view-singles (-> text-view-state? (listof text-view-state?))]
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
  [word-range (->* (rope? position/c) (word-rule/c) (values position/c position/c))]
  [sentence-range (-> rope? position/c (values position/c position/c))]
  [rename make-completions completions (-> position/c (listof (or/c string? completion?)) completions?)]
  [completions? (-> any/c boolean?)]
  [completions-from (-> completions? position/c)]
  [completions-choices (-> completions? (listof (or/c string? completion?)))]
  [rename make-completion completion (-> string? (or/c string? (procedure-arity-includes/c 3)) completion?)]
  [completion? (-> any/c boolean?)]
  [completion-label (-> completion? string?)]
  [completion-text (-> completion? (or/c string? procedure?))]
  [word-completions (->* (editor-state? position/c) (#:least exact-positive-integer? #:most exact-positive-integer?) (or/c #f completions?))]))
(define text-keymap/c keymap/c)
;; ---- scrolling ------------------------------------------------------------------------------------

;; s scrolled so that off px of r are above the view. The place is kept as a position and a distance below the first
;; row that starts there.
(define (at-top s f r off)
  (define first-row (flow-top-row f (flow-row-start r)))
  (define above (let loop ([q first-row]) (if (eq? q r) 0 (+ (flow-row-height q) (loop (flow-row-after f q))))))
  (struct-copy text-view-state s [top (flow-row-start r)] [offset (+ above off)] [part #f]))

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
    [(<= fraction 0) (struct-copy text-view-state s [top 0] [offset 0] [part #f])]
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
    [w (define x (flow-x-at f (text-view-state-caret s) (text-view-state-affinity s)))
       (define now (text-view-state-scroll-x down))
       (struct-copy text-view-state down [scroll-x (max 0 (cond [(< x now) (- x (min x 24))] [(> x (- w 2)) (max now (+ (- x w) 24))] [else now]))])]
    [else (struct-copy text-view-state down [scroll-x 0])]))

;; ---- completions (#352) ---------------------------------------------------------------------------

;; What a program calls is a procedure, so that a choice can say more one day (a kind, a detail) by a keyword.
(struct completions (from choices) #:transparent)
(struct completion (label text) #:transparent)
;; Each is named as it is called, for what an error says (rally #404).
(define make-completions (procedure-rename (lambda (from choices) (completions from choices)) 'completions))
(define make-completion (procedure-rename (lambda (label text) (completion label text)) 'completion))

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
