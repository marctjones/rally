#lang racket/base
;; Editing a cell: the draft, from its begin to its commit.
(require (only-in "../../base/words.rkt" word) "../../tree/element.rkt" "../../tree/action.rkt" "../paste.rkt" "../text-drag.rkt" "../../mechanisms/grid-source.rkt"
         "../../mechanisms/line-editing.rkt" "state.rkt" "table.rkt" "merges.rkt" "scroll.rkt" "selection.rkt" "choices.rkt")
(provide hand-in! edit grid-view-editing? grid-view-draft editable-at? grid-view-begin-edit! grid-view-set-draft! grid-view-cancel-edit! grid-view-commit!
  update-draft! paste-draft!)

;; The editor's state while a cell is being edited: a draft (state.rkt), or #f. A new row is typed in the
;; line after the last, wherever that has gone since: rows that come meanwhile do not take its text.
(define (edit el)
  (define e (kept-edit (kept-of el)))
  (if (and e (draft-new? e)) (struct-copy draft e [row (data-rows el)]) e))
(define (with-draft e st) (struct-copy draft e [field st] [problem #f]))
(define (grid-view-editing? el) (and (edit el) #t))
(define (grid-view-draft el) (let ([e (edit el)]) (and e (field-text (draft-field e)))))

(define (editable-at? el r c)
  (and (element-enabled? el) (grid-view-takes-text? el r c)))

(define (set-edit! el v)
  (define before (grid-view-draft el))
  (keep-edit! el v)
  (unless v (set-grid-state-view! (state el) #f) (set-grid-state-edit-scroll! (state el) #f) (forget-drags! el))
  (invalidate! el '(paint accessibility))
  (define after (grid-view-draft el))
  (unless (equal? before after)
    (run-callback! el 'on-draft after)))

;; Starts editing the active cell with text (what its source says it is edited from when #f), or opens what it may be; #t when it did.
(define (grid-view-begin-edit! el [text #f])
  (define s (current el))
  (cond
    [(grid-view-editing? el) #t]
    [(and s (editable-at? el (grid-selection-row s) (grid-selection-column s)))
     (define r (grid-selection-row s)) (define c (grid-selection-column s))
     (grid-view-scroll-to! el r c)
     (define new? (new-row? el r))
     (define choices (choices-at el r c))
     (cond [choices (open-choices! el r c choices (lambda (t) (hand-in! el (grid-range r c r c) t new?)))]
           [else (set-edit! el (draft r c (make-field-state (or text (grid-view-edit-text-at el r c)) #:line-breaks 'keep) new? #f)) #t])]
    [else #f]))

;; The editor's text from outside (a cell bar): starts editing when it is not, keeps the caret at the end.
(define (grid-view-set-draft! el text)
  (cond
    [(grid-view-editing? el)
     (define e (edit el))
     (unless (equal? text (field-text (draft-field e)))
       (set-edit! el (with-draft e (make-field-state text #:line-breaks 'keep))))
     #t]
    [else (grid-view-begin-edit! el text)]))

(define (grid-view-cancel-edit! el) (when (grid-view-editing? el) (set-edit! el #f)))

;; What is wrong with text for the cells of a range, in words, or #f: it is none of a cell's choices, or #:check-edit says so.
(define (problem-with el range text)
  (define check (property el 'check-edit))
  (define (wrong r c)
    (define choices (choices-at el r c))
    (if (and choices (not (member text choices)))
        (word 'choose-one)
        (and check (perform #:default #f #:element el #:name 'check-edit check r c text))))
  (and (or check (property el 'choices))
       (for*/or ([r (in-range (grid-range-top range) (add1 (grid-range-bottom range)))]
                 [c (in-range (grid-range-left range) (add1 (grid-range-right range)))]
                 #:when (and (grid-view-takes-text? el r c) (not (covered? el r c))))
         (wrong r c))))
;; Gives the application text for a range, or for a new row, unless there is something wrong with it. -> what is, or #f
(define (hand-in! el range text new?)
  (define r (grid-range-top range)) (define c (grid-range-left range))
  (or (problem-with el range text)
      (begin
        (if new?
            (when (adds-rows? el) (run-callback! el 'on-row-add c text))
            (let ([f (property el 'on-edit)]) (when f (perform #:element el #:name 'on-edit f (cell-edit range text)))))
        #f)))

;; Commits the draft: to the cell it was begun in, or with all? to every selected cell. An unchanged
;; single cell is no edit, and no text is no new row. Text with something wrong stays in the editor, which shows what. -> whether the edit is over
(define (grid-view-commit! el #:all? [all? #f])
  (define e (edit el))
  (define (commit!)
    (define r (draft-row e)) (define c (draft-column e))
    (define text (field-text (draft-field e)))
    (define s (grid-view-selection el))
    (define range (if (and all? s) (selected-range el s) (grid-range r c r c)))
    ;; a cell that went from under its editor (the rows changed, or it was merged into another), or may no longer be edited, takes no text:
    ;; the edit ends as a cancelled one does
    (define there? (and (not (draft-new? e)) (< r (data-rows el)) (< c (ncols el)) (grid-source-editable? (src el) r c)
                        (not (covered? el r c))))
    ;; the application has the edit before the draft ends, so on-draft's #f finds the new text
    (define wrong
      (cond
        [(and (property el 'on-edit) there? (or all? (not (string=? text (grid-source-cell-edit-text (src el) r c))))) (hand-in! el range text #f)]
        [(and (draft-new? e) (adds-rows? el) (< c (ncols el)) (not (string=? text ""))) (hand-in! el (grid-range r c r c) text #t)]
        [else #f]))
    (set-edit! el (and wrong (struct-copy draft e [problem wrong])))
    (not wrong))
  (or (not e) (commit!)))

;; side: the caret's affinity, where the text did not change; after an edit the caret stays by what was typed, the character before it.
(define (update-draft! el st [side 'after])
  (define e (edit el))
  (set-grid-state-affinity! (state el) (if (string=? (field-text st) (field-text (draft-field e))) side 'before))
  (set-edit! el (with-draft e st)))

(define (paste-draft! el)
  (define-values (row column) (let ([e (edit el)]) (values (draft-row e) (draft-column e))))
  (paste-clipboard! el (lambda (s)
                         (define e (edit el))
                         ;; only into the cell the paste was asked in
                         (when (and e (equal? (draft-row e) row) (equal? (draft-column e) column))
                           (update-draft! el (field-insert (draft-field e) s #:event 'paste #:line-breaks 'keep))))))
