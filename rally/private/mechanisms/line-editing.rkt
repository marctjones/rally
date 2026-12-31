#lang racket/base
;; Editing one line of text (layer 2; rally #469): text-editing.rkt's commands on a text that is one line, for the text field (elements/text-field.rkt) and a
;; grid's cell editor. What is edited is an editor state of the text package, whose own selection is the one there is, with undo. Every function takes a state
;; and gives the next one.
;;
;;   make-field-state       text -> a state, caret at the end, with undo
;;   field-text  field-caret  field-anchor  field-range  field-selected-text
;;   field-insert           replace the selection with text (typing, paste)
;;   field-drop             text put in at a position, and selected; #:moved: the range it was dragged from, which goes
;;                          in the same edit
;;   field-delete           'back 'forward 'word-back 'word-forward 'to-start: the selection, or that much
;;   field-move             'left 'right 'word-left 'word-right 'start 'end, #:extend? for Shift. In reading order:
;;                          'left is back. What an arrow key does in right-to-left text needs the text's layout (field-key)
;;   field-place            put the caret at a position (a click), #:extend? for Shift-click and drags
;;   field-select-all  field-undo  field-redo  field-edits
;;   field-command          any command of text-editing.rkt by its name: -> what comes of it, and the caret's affinity
;;   field-key              what a key does: the same two
;;                          Both take #:words, what a word is (base/text-words.rkt), for the keys that go by one
;;   field-composed         the text with an input method's composition in it, and where the caret and the composition are there
;;
;; What comes of a command or a key is the next state, #t where it was used with no change of state (a copy), 'paste where the element is to ask for the
;; clipboard's text, or #f where the key is none of a line's: Return, Tab, Escape and the shortcuts that it does not know are the element's.
;;
;; One line: a line break or tab in inserted text becomes a space, unless the caller passes
;; #:line-breaks 'keep to make-field-state and field-insert (a grid cell, whose text may hold them:
;; the cell editor draws them as symbols and keeps them, so an edit never changes text it did not touch). Positions are characters, and
;; the caret stops only between grapheme clusters (an accented letter, a family emoji): a step or a deletion takes a whole one. Typing and deleting within
;; 500 ms join one undo step, when the caller passes #:time.
(require "../base/contract.rkt" "../base/text-lib.rkt" (only-in "../base/text-words.rkt" word-rule/c) (only-in "../tree/keys.rkt" keymap-lookup more-keys? await-more-keys!) (only-in "../tree/key-profile.rkt" default-text-keymap) "../drawing/text-layout.rkt" "input.rkt" "text-geometry.rkt" "text-editing.rkt")
(define pos/c exact-nonnegative-integer?)
(define breaks/c (or/c 'space 'keep))
(define time/c (or/c #f real?))
(define laid/c (or/c #f (-> text-layout?)))
(provide
 (contract-out
  [make-field-state (->* () (string? #:line-breaks breaks/c) editor-state?)]
  [field-text (-> editor-state? string?)]
  [field-caret (-> editor-state? pos/c)]
  [field-anchor (-> editor-state? pos/c)]
  [field-range (-> editor-state? (values pos/c pos/c))]
  [field-selected-text (-> editor-state? string?)]
  [field-insert (->* (editor-state? string?) (#:event symbol? #:time time/c #:line-breaks breaks/c) editor-state?)]
  [field-drop (->i ([st editor-state?] [s string?] [pos (st) (and/c pos/c (<=/c (editor-state-length st)))])
                   (#:moved [moved (or/c #f (cons/c pos/c pos/c))] #:line-breaks [mode breaks/c])
                   #:pre/name (pos moved) "a place that is not inside what is moved"
                   (or (unsupplied-arg? moved) (not moved) (<= pos (car moved)) (>= pos (cdr moved)))
                   [_ editor-state?])]
  [field-delete (->* (editor-state? (or/c 'back 'forward 'word-back 'word-forward 'to-start)) (#:time time/c) editor-state?)]
  [field-move (->* (editor-state? (or/c 'left 'right 'word-left 'word-right 'start 'end)) (#:extend? any/c) editor-state?)]
  [field-place (->* (editor-state? exact-integer?) (#:extend? any/c) editor-state?)]
  [field-select-all (-> editor-state? editor-state?)]
  [field-edits (-> editor-state? (hash/c symbol? boolean? #:immutable #t))]
  [field-undo (-> editor-state? editor-state?)]
  [field-redo (-> editor-state? editor-state?)]
  [field-command (->* (editor-state? symbol?) (#:extend? any/c #:time time/c #:affinity affinity/c #:layout laid/c #:obscured? any/c #:words word-rule/c)
                      (values (or/c editor-state? #t 'paste #f) affinity/c))]
  [field-key (->* (editor-state? key-event?) (#:affinity affinity/c #:layout laid/c #:obscured? any/c #:words word-rule/c)
                  (values (or/c editor-state? #t 'paste #f) affinity/c))]
  [field-composed (-> editor-state? preedit? (values string? pos/c (cons/c pos/c pos/c)))]))

(define (make-field-state [s ""] #:line-breaks [mode 'space])
  (define t (one-line s mode))
  (make-editor-state t #:selection (selection-cursor (string-length t)) #:extensions (list history-field doing-field)))
;; What the last command leaves for the next one (text-editing.rkt's doing): only the commands here know it, and any other edit ends it.
(define doing-field (state-field 'doing #:init #f #:update (lambda (_value tr _s) (transaction-annotation tr doing-annotation))))
(define (doing-of st) (state-field-named st 'doing))
(define (one-line s mode) (if (eq? mode 'keep) s (regexp-replace* #rx"[\r\n\t]+" s " ")))

(define (field-text st) (editor-state-string st))
(define (main st) (selection-main (editor-state-selection st)))
(define (field-caret st) (sel-range-head (main st)))
(define (field-anchor st) (sel-range-anchor (main st)))
;; The selection as (values from to); from = to for a caret.
(define (field-range st) (let ([r (main st)]) (values (sel-range-from r) (sel-range-to r))))
(define (field-selected-text st)
  (define-values (from to) (field-range st))
  (rope-ref-string (editor-state-text st) from to))

;; ---- the core, on one line --------------------------------------------------------------------------

;; The state as a view of it, and where a command starts from. layout: as line-geometry's.
(define (view-of st affinity) (struct-copy text-view-state initial-text-view-state [selection (editor-state-selection st)] [affinity affinity] [doing (doing-of st)]))
(define (context st #:affinity [affinity 'after] #:extend? [extend? #f] #:time [time #f] #:layout [layout #f] #:words [words 'unicode])
  (view-context st (view-of st affinity) (line-geometry (editor-state-text st) layout) 1 extend? time #f '() words))
(define (select st sel [doing #f])
  (state-dispatch st (make-transaction st #:selection sel #:annotations (if doing (list (cons doing-annotation doing)) '()))))
(define (edited st tr) (or (state-dispatch st tr) st))   ; as it was, where the edit was refused

;; The commands that one line has. The rest, for several carets, tables, styles and a new line, leave their keys to the element.
(define line-commands
  '(left right up down word-back word-forward row-start row-end text-start text-end select-all select-sentence delete-back delete-forward delete-word-back delete-word-forward
    delete-to-row-start copy cut paste paste-plain undo redo set-mark swap-ends cancel cut-to-line-end cut-word-forward cut-word-back paste-earlier))
;; The words of a password are not shown by where the caret goes, and it is not given away.
(define (as-obscured name)
  (case name [(word-back) 'text-start] [(word-forward) 'text-end] [(delete-word-back) 'delete-to-row-start] [(delete-word-forward) 'delete-forward]
    [(select-sentence) 'select-all] [(copy cut) 'refused] [(cut-to-line-end cut-word-forward) 'delete-to-row-end] [(cut-word-back) 'delete-to-row-start] [else name]))
(define (field-command st name0 #:extend? [extend? #f] #:time [time #f] #:affinity [affinity 'after] #:layout [layout #f] #:obscured? [obscured? #f] #:words [words 'unicode])
  (define name (if obscured? (as-obscured name0) name0))
  (cond
    [(eq? name 'refused) (values #t affinity)]
    ;; what is cut from a password is not given away: it only goes
    [(eq? name 'delete-to-row-end)
     (define end (editor-state-length st))
     (values (if (= (field-caret st) end) #t (edited st (view-replace (context st #:time time) "" #:from (field-caret st) #:to end #:event 'delete))) 'before)]
    [(not (memq name line-commands)) (values #f affinity)]
    [else
     (define r ((hash-ref text-commands name) (context st #:affinity affinity #:extend? extend? #:time time #:layout layout #:words words)))
     (cond
       [(text-view-state? r) (values (select st (text-view-state-selection r) (text-view-state-doing r)) (text-view-state-affinity r))]
       [(transaction? r) (values (edited st r) 'before)]
       [(memq r '(paste paste-plain)) (values 'paste affinity)]     ; a line has no styles, so its paste is plain already
       [else (values r affinity)])]))
(define (field-key st e #:affinity [affinity 'after] #:layout [layout #f] #:obscured? [obscured? #f] #:words [words 'unicode])
  (define k (key-event-key e))
  (define-values (name extend?) (keymap-lookup (default-text-keymap) k (key-event-mods e)))
  (define-values (r side)
    (cond
      [(more-keys? name) (await-more-keys!) (values #t affinity)]
      [name
        (field-command st name #:extend? extend? #:time (event-time e) #:affinity affinity #:layout layout #:obscured? obscured? #:words words)]
      [else (values #f affinity)]))
  (cond [r (values r side)]
        [(and (eq? (key-event-type e) 'key-down) (char? k) (not (char-iso-control? k)) (not (mod? e 'control)) (not (mod? e 'meta))) (values (field-insert st (string k) #:time (event-time e)) 'before)]
        [else (values #f affinity)]))

;; ---- by name ----------------------------------------------------------------------------------------

;; What a command makes of the state; the state itself where it has nothing to do.
(define (after st name #:extend? [extend? #f] #:time [time #f])
  (define-values (r _affinity) (field-command st name #:extend? extend? #:time time))
  (if (editor-state? r) r st))
(define (field-insert st s #:event [event 'typing] #:time [time #f] #:line-breaks [mode 'space])
  (edited st (view-replace (context st #:time time) (one-line s mode) #:event event)))
(define (field-drop st s pos #:moved [moved #f] #:line-breaks [mode 'space])
  (edited st (view-drop (context st) (one-line s mode) pos #:moved moved)))
(define (field-delete st what #:time [time #f])
  (after st #:time time (case what [(back) 'delete-back] [(forward) 'delete-forward] [(word-back) 'delete-word-back] [(word-forward) 'delete-word-forward]
                          [(to-start) 'delete-to-row-start])))
(define (field-move st where #:extend? [extend? #f])
  (after st #:extend? extend? (case where [(word-left) 'word-back] [(word-right) 'word-forward] [(start) 'text-start] [(end) 'text-end] [else where])))
(define (field-place st pos #:extend? [extend? #f])
  (define s (field-text st))
  (define p (grapheme-floor s (max 0 (min pos (string-length s)))))
  (select st (selection-single (if extend? (field-anchor st) p) p)))
(define (field-select-all st) (after st 'select-all))
(define (field-undo st) (after st 'undo))
(define (field-redo st) (after st 'redo))

;; The editing commands, each with whether there is anything for it to do. Paste: a look at the clipboard is the
;; system's to answer and may be slow, so it always may.
(define (field-edits st)
  (define-values (from to) (field-range st))
  (define h (state-history st))
  (hasheq 'copy (< from to) 'cut (< from to) 'paste #t 'select-all (positive? (editor-state-length st))
          'undo (history-can-undo? h) 'redo (history-can-redo? h)))

;; -> the text as it is drawn while p is composed, the caret there, and the composition there as (cons from to)
(define (field-composed st p)
  (define c (view-composition (struct-copy text-view-state (view-of st 'after) [preedit p])))
  (values (rope->string (changes-apply (composed-changes c (editor-state-length st)) (editor-state-text st)))
          (composed-caret c) (cons (composed-from c) (composed-end c))))
