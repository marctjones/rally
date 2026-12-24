#lang racket/base
;; The one-line text field's model (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome"): editing on a
;; rally-text editor state (§4), pure, with no GUI. Every function takes a state and gives the
;; next one; the field (text-field.rkt) keeps the current one and draws it. When Phase 3's engine
;; has a single-line view, it replaces the field's drawing; this interface is what it must answer.
;;
;;   make-field-state       text -> a state, caret at the end, with undo
;;   field-text  field-caret  field-anchor  field-range  field-selected-text
;;   field-insert           replace the selection with text (typing, paste)
;;   field-drop             text put in at a position, and selected; #:moved: the range it was dragged from, which goes
;;                          in the same edit
;;   field-delete           'back 'forward 'word-back 'word-forward 'to-start: the selection, or that much
;;   field-move             'left 'right 'word-left 'word-right 'start 'end, #:extend? for Shift. In reading order:
;;                          'left is back. What an arrow key does in right-to-left text needs the text's layout
;;                          (elements/text-field.rkt's text-input-arrow)
;;   field-place            put the caret at a position (a click), #:extend? for Shift-click and drags
;;   field-select-all  field-set-text  field-undo  field-redo
;;
;; One line: a line break or tab in inserted text becomes a space, unless the caller passes
;; #:line-breaks 'keep to make-field-state and field-insert (a grid cell, whose text may hold them:
;; the cell editor draws them as symbols and keeps them, so an edit never changes text it did not touch). Positions are characters, and
;; the caret stops only between grapheme clusters (an accented letter, a family emoji): a step or a deletion takes a whole one. Typing and deleting within
;; 500 ms join one undo step, when the caller passes #:time.
(require racket/contract/base racket/list racket/string "text-lib.rkt")
(define pos/c exact-nonnegative-integer?)
(define breaks/c (or/c 'space 'keep))
(provide
 (contract-out
  [make-field-state (->* () (string? #:line-breaks breaks/c) editor-state?)]
  [field-text (-> editor-state? string?)]
  [field-caret (-> editor-state? pos/c)]
  [field-anchor (-> editor-state? pos/c)]
  [field-range (-> editor-state? (values pos/c pos/c))]
  [field-selected-text (-> editor-state? string?)]
  [field-insert (->* (editor-state? string?) (#:event symbol? #:time (or/c #f real?) #:line-breaks breaks/c) editor-state?)]
  [field-drop (->i ([st editor-state?] [s string?] [pos (st) (and/c pos/c (<=/c (string-length (field-text st))))])
                   (#:moved [moved (or/c #f (cons/c pos/c pos/c))] #:line-breaks [mode breaks/c])
                   #:pre/name (pos moved) "a place that is not inside what is moved"
                   (or (unsupplied-arg? moved) (not moved) (<= pos (car moved)) (>= pos (cdr moved)))
                   [_ editor-state?])]
  [field-delete (->* (editor-state? (or/c 'back 'forward 'word-back 'word-forward 'to-start)) (#:time (or/c #f real?)) editor-state?)]
  [field-move (->* (editor-state? (or/c 'left 'right 'word-left 'word-right 'start 'end)) (#:extend? any/c) editor-state?)]
  [field-place (->* (editor-state? exact-integer?) (#:extend? any/c) editor-state?)]
  [field-select-all (-> editor-state? editor-state?)]
  [field-set-text (-> editor-state? string? editor-state?)]
  [field-edits (-> editor-state? (hash/c symbol? boolean? #:immutable #t))]
  [field-undo (-> editor-state? editor-state?)]
  [field-redo (-> editor-state? editor-state?)]
  [field-word-left (-> string? pos/c pos/c)]
  [field-word-right (-> string? pos/c pos/c)]))

(define (make-field-state [s ""] #:line-breaks [mode 'space])
  (define t (one-line s mode))
  (make-editor-state t #:selection (selection-cursor (string-length t)) #:extensions (list history-field)))

(define (one-line s [mode 'space]) (if (eq? mode 'keep) s (regexp-replace* #rx"[\r\n\t]+" s " ")))

(define (field-text st) (editor-state-string st))
(define (main st) (selection-main (editor-state-selection st)))
(define (field-caret st) (sel-range-head (main st)))
(define (field-anchor st) (sel-range-anchor (main st)))
;; The selection as (values from to); from = to for a caret.
(define (field-range st) (let ([r (main st)]) (values (sel-range-from r) (sel-range-to r))))
(define (field-selected-text st)
  (define-values (from to) (field-range st))
  (substring (field-text st) from to))

(define (anns event time)
  (append (list (cons source-annotation 'person) (cons user-event-annotation event)) (if time (list (cons time-annotation time)) '())))

(define (select st anchor head)
  (state-dispatch st (make-transaction st #:selection (selection-single anchor head))))

;; Replaces [from, to) with s, the caret after it.
(define (replace st from to s event time [mode 'space])
  (define ins (one-line s mode))
  (state-dispatch st (make-transaction st #:changes (list (list from to ins))
                                       #:selection (selection-cursor (+ from (string-length ins)))
                                       #:annotations (anns event time))))

(define (field-insert st s #:event [event 'typing] #:time [time #f] #:line-breaks [mode 'space])
  (define-values (from to) (field-range st))
  (replace st from to s event time mode))

(define (field-drop st s pos #:moved [moved #f] #:line-breaks [mode 'space])
  (define ins (one-line s mode))
  (define at (if (and moved (>= pos (cdr moved))) (- pos (- (cdr moved) (car moved))) pos))
  (state-dispatch st (make-transaction st #:changes (cons (list pos pos ins) (if moved (list (list (car moved) (cdr moved) "")) '()))
                                       #:selection (selection-single at (+ at (string-length ins)))
                                       #:annotations (anns 'drop #f))))

;; ---- words: a run of letters and digits, as both platforms' Option/Ctrl-arrow step ----
(define (word-char? c) (or (char-alphabetic? c) (char-numeric? c) (memq (char-general-category c) '(mn mc me))))   ; marks belong to their letter
(define (field-word-left s pos)
  (let* ([p (let loop ([p pos]) (if (and (> p 0) (not (word-char? (string-ref s (sub1 p))))) (loop (sub1 p)) p))])
    (let loop ([p p]) (if (and (> p 0) (word-char? (string-ref s (sub1 p)))) (loop (sub1 p)) p))))
(define (field-word-right s pos)
  (define n (string-length s))
  (let* ([p (let loop ([p pos]) (if (and (< p n) (not (word-char? (string-ref s p)))) (loop (add1 p)) p))])
    (let loop ([p p]) (if (and (< p n) (word-char? (string-ref s p))) (loop (add1 p)) p))))

(define (target st where)
  (define s (field-text st)) (define c (field-caret st))
  (case where
    [(left) (grapheme-previous s c)]
    [(right) (grapheme-next s c)]
    [(word-left) (field-word-left s c)]
    [(word-right) (field-word-right s c)]
    [(start) 0]
    [(end) (string-length s)]
    [else (raise-argument-error 'field-move "(or/c 'left 'right 'word-left 'word-right 'start 'end)" where)]))

;; Without Shift, Left and Right on a selection go to its edge, as on both platforms.
(define (field-move st where #:extend? [extend? #f])
  (define-values (from to) (field-range st))
  (cond
    [extend? (select st (field-anchor st) (target st where))]
    [(and (< from to) (eq? where 'left)) (select st from from)]
    [(and (< from to) (eq? where 'right)) (select st to to)]
    [else (let ([p (target st where)]) (select st p p))]))

(define (field-place st pos #:extend? [extend? #f])
  (define s (field-text st))
  (define p (grapheme-floor s (max 0 (min pos (string-length s)))))
  (select st (if extend? (field-anchor st) p) p))

(define (field-delete st what #:time [time #f])
  (define-values (from to) (field-range st))
  (define s (field-text st)) (define c (field-caret st))
  (cond
    [(< from to) (replace st from to "" 'delete time)]
    [else
     (define-values (a b)
       (case what
         [(back) (values (grapheme-previous s c) c)]
         [(forward) (values c (grapheme-next s c))]
         [(word-back) (values (field-word-left s c) c)]
         [(word-forward) (values c (field-word-right s c))]
         [(to-start) (values 0 c)]
         [else (raise-argument-error 'field-delete "(or/c 'back 'forward 'word-back 'word-forward 'to-start)" what)]))
     (if (< a b) (replace st a b "" 'delete time) st)]))

(define (field-select-all st) (select st 0 (string-length (field-text st))))

;; A new text from outside (a caller's set-value): a fresh state, so undo never steps back across it.
(define (field-set-text st s) (make-field-state s))

;; The editing commands, each with whether there is anything for it to do. Paste: a look at the clipboard is the
;; system's to answer and may be slow, so it always may.
(define (field-edits st)
  (define-values (from to) (field-range st))
  (define h (state-history st))
  (hasheq 'copy (< from to) 'cut (< from to) 'paste #t 'select-all (positive? (string-length (field-text st)))
          'undo (history-can-undo? h) 'redo (history-can-redo? h)))
(define (field-undo st) (let ([tr (undo-transaction st)]) (if tr (or (state-dispatch st tr) st) st)))
(define (field-redo st) (let ([tr (redo-transaction st)]) (if tr (or (state-dispatch st tr) st) st)))
