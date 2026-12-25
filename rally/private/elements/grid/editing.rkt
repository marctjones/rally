#lang racket/base
;; Editing a cell: the draft, from its begin to its commit.
(require "../../tree/element.rkt" "../../tree/action.rkt" "../paste.rkt" "../text-drag.rkt" "../../mechanisms/grid-source.rkt"
         "../../mechanisms/line-editing.rkt" "state.rkt" "table.rkt" "merges.rkt" "scroll.rkt" "selection.rkt")
(provide edit grid-view-editing? grid-view-draft editable-at? grid-view-begin-edit! grid-view-set-draft! grid-view-cancel-edit! grid-view-commit!
  update-draft! paste-draft!)

;; The editor's state while a cell is being edited: a draft (state.rkt), or #f. A new row is typed in the
;; line after the last, wherever that has gone since: rows that come meanwhile do not take its text.
(define (edit el)
  (define e (kept-edit (kept-of el)))
  (if (and e (draft-new? e)) (struct-copy draft e [row (data-rows el)]) e))
(define (with-draft e st) (struct-copy draft e [field st]))
(define (grid-view-editing? el) (and (edit el) #t))
(define (grid-view-draft el) (let ([e (edit el)]) (and e (field-text (draft-field e)))))

(define (editable-at? el r c)
  (and (element-enabled? el) (grid-view-takes-text? el r c)))

(define (set-edit! el v)
  (define before (grid-view-draft el))
  (keep-edit! el v)
  (unless v (set-grid-state-composition! (state el) #f) (set-grid-state-edit-scroll! (state el) #f) (forget-drags! el))
  (invalidate! el '(paint accessibility))
  (define after (grid-view-draft el))
  (unless (equal? before after)
    (run-callback! el 'on-draft after)))

;; Starts editing the active cell with text (what its source says it is edited from when #f); #t when it started.
(define (grid-view-begin-edit! el [text #f])
  (define s (current el))
  (cond
    [(grid-view-editing? el) #t]
    [(and s (editable-at? el (grid-selection-row s) (grid-selection-column s)))
     (define r (grid-selection-row s)) (define c (grid-selection-column s))
     (grid-view-scroll-to! el r c)
     (set-edit! el (draft r c (make-field-state (or text (grid-view-edit-text-at el r c)) #:line-breaks 'keep) (new-row? el r)))
     #t]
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

;; Commits the draft: to the cell it was begun in, or with all? to every selected cell. An unchanged
;; single cell is no edit, and no text is no new row.
(define (grid-view-commit! el #:all? [all? #f])
  (define e (edit el))
  (when e
    (define r (draft-row e)) (define c (draft-column e))
    (define text (field-text (draft-field e)))
    (define s (grid-view-selection el))
    (define range (if (and all? s) (selected-range el s) (grid-range r c r c)))
    (define f (property el 'on-edit))
    ;; a cell that went from under its editor (the rows changed, or it was merged into another), or may no longer be edited, takes no text:
    ;; the edit ends as a cancelled one does
    (define there? (and (not (draft-new? e)) (< r (data-rows el)) (< c (ncols el)) (grid-source-editable? (src el) r c)
                        (not (covered? el r c))))
    ;; the application has the edit before the draft ends, so on-draft's #f finds the new text
    (when (and f there? (or all? (not (string=? text (grid-source-cell-edit-text (src el) r c)))))
      (perform #:element el #:name 'on-edit f (cell-edit range text)))
    (when (and (draft-new? e) (adds-rows? el) (< c (ncols el)) (not (string=? text "")))
      (run-callback! el 'on-row-add c text))
    (set-edit! el #f)))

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
