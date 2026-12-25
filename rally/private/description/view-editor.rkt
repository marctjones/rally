#lang racket/base
;; The editor of a view described as data (layer 4; docs/DESIGN.md §11, C3; rally #407): a text-view whose text the description's
;; author has too. text-sides.rkt keeps the two in step; this gives the element its arguments and tells the author.
;;
;;   (make-editing)                               what lives as long as the element
;;   (editing-arguments e el now before last tell) the arguments that a description's properties become. el: the element, or #f for
;;                                                a new one. before, last: the last description's properties and arguments, or #f.
;;                                                (tell id value) reports an event
;;   (editing-settle! e)                          tells what the last description made ready. Not during a layout
;;   (editing-leave! e)                           the view goes: what still waits is sent
;;
;; What the author changes is no step of the person's Undo, which goes on over it.
;; With #:properties the text is a rich one (rally #434): the person's edits then say which properties they set, and its paragraphs and
;; tables are edited as in any text view. With #:on-undo Undo and Redo are events, which come after every edit made before them.
(require racket/list "../base/text-lib.rkt" "../base/rich-text.rkt" "../tree/element.rkt" "../tree/text-decoration.rkt" "../elements/text-view.rkt" "../tree/text-sides.rkt" "../tree/view-values.rkt")
(provide make-editing editing-arguments editing-settle! editing-leave! editing-properties)

;; side: the view's side of the text. on-change, on-select, on-undo: ids of events, or #f. selected: (cons from to) not told yet, or #f:
;; its places would mean nothing to an author who has not got the edits before it.
(struct editing ([side #:mutable] [tell #:mutable] [on-change #:mutable] [on-select #:mutable] [on-undo #:mutable] [selected #:mutable]))
(define (make-editing) (editing #f void #f #f #f #f))
;; The description's properties that are dealt with here; the rest are the element's as they stand.
(define editing-properties '(text version edit styles line-numbers? on-change on-select on-undo read-only? properties))

(define (editing-arguments e el now before last tell)
  (define (given name default) (hash-ref now name default))
  (set-editing-tell! e tell)
  (set-editing-on-change! e (given 'on-change #f))
  (set-editing-on-select! e (given 'on-select #f))
  (set-editing-on-undo! e (given 'on-undo #f))
  (define-values (document change) (take-text! e el now before))
  (define same-styles? (and last (not change) (for/and ([n (in-list '(text version edit styles line-numbers? properties))]) (equal? (hash-ref now n #f) (hash-ref before n #f)))))
  (define args
    (hasheq 'document document
            'decorations (if same-styles? (hash-ref last 'decorations) (decorations e (given 'styles '()) (given 'line-numbers? #f)))
            'gutter (if (given 'line-numbers? #f) (list (cons 'numbers (digits (rope-line-count (editor-state-text document))))) '())
            'read-only? (or (given 'read-only? #f) (not (given 'on-change #f)))
            'on-change (or (and last (hash-ref last 'on-change)) (lambda (_document tr) (edited! e tr)))
            'on-undo (and (given 'on-undo #f) (or (and last (hash-ref last 'on-undo #f)) (lambda (command) (undo! e command))))
            'on-selection (or (and last (hash-ref last 'on-selection)) (lambda (from to) (selected! e from to)))))
  (define tr (or change (and last (hash-ref last 'change #f))))
  (if tr (hash-set args 'change tr) args))

(define (digits n) (max 3 (string-length (number->string n))))
(define numbers (line-number-source))
(define (decorations e styles numbers?)
  ;; checked against the text they came with, which is not the one in use when its version was no new one
  (define end (view-side-length (editing-side e)))
  (define given (decoration-set (for/list ([s (in-list styles)] #:when (<= (second s) end)) (style-range (first s) (second s) (third s)))))
  ;; they are for the author's text, and the person may be ahead of it
  (define moved (for/fold ([d given]) ([c (in-list (view-side-ahead (editing-side e)))]) (decoration-set-map d (rich-text-change-text c))))
  (if numbers? (list numbers moved) (list moved)))

;; -> the document to show, and the transaction that leads to it from the one on show, or #f
(define (take-text! e el now before)
  (define ranges (hash-ref now 'properties #f))
  (define (text) (data->rich-text (string->rope (hash-ref now 'text "")) (or ranges '())))
  (define version (hash-ref now 'version #f))
  (cond
    [(not el)
     (define d (text))
     (set-editing-side! e (view-side version d (hash-ref now 'edit 0) #:rich? (and ranges #t)))
     (values (make-editor-state (rich-text-rope d) #:properties (rich-text-properties d)
                                #:extensions (list (history-extension) (if ranges (rich-text-extension) '()) limit))
             #f)]
    ;; a text is of one version: with the version it had, it is the text it was
    [(and version (eqv? version (view-side-version (editing-side e)))) (values (text-view-document el) #f)]
    [(and (not version) (equal? (hash-ref now 'text "") (hash-ref before 'text "")) (equal? ranges (hash-ref before 'properties #f))) (values (text-view-document el) #f)]
    [else
     (define document (text-view-document el))
     (define-values (side change) (view-side-take (editing-side e) version (hash-ref now 'edit 0) (text)))
     (set-editing-side! e side)
     (cond
       [change
        (define tr (make-transaction document #:changes (rich-text-change-text change) #:effects (document-change-effects change)
                                     #:annotations (list (cons add-to-history-annotation #f) (cons source-annotation 'author))))
        (move-selected! e (rich-text-change-text change))
        (values (apply-transaction document tr) tr)]
       [else (values document #f)])]))

;; An edit that would make the text longer than a description may be, or give it more ranges, does nothing: no answer could hold it.
(define limit
  (transaction-filter 'described-text-limit
    (lambda (state tr)
      (define c (transaction-changes tr))
      (define styling (length (rich-text-change-steps (transaction-document-change tr))))
      (and (or (<= (changes-new-length c) (hash-ref description-limits 'characters)) (<= (changes-new-length c) (changes-length c)))
           ;; a step splits one range at most
           (or (zero? styling) (<= (+ (property-set-count (editor-state-properties state)) (* 2 styling)) (hash-ref description-limits 'styled-ranges)))
           tr))))

;; ---- telling the author ----------------------------------------------------------------------------------

(define (edited! e tr)
  (define change (transaction-document-change tr))
  (unless (change-empty? change)
    (set-editing-side! e (view-side-edit (editing-side e) change))
    (move-selected! e (transaction-changes tr))
    (send! e)))
(define (move-selected! e change)
  (define s (editing-selected e))
  (when s (set-editing-selected! e (cons (changes-map-pos change (car s)) (changes-map-pos change (cdr s))))))
;; Whatever was typed before it goes first, also when more edits are out than may be: the author undoes the last thing that was done.
(define (undo! e command)
  (send! e #:all? #t)
  ((editing-tell e) (editing-on-undo e) command))
(define (selected! e from to)
  (when (editing-on-select e)
    (set-editing-selected! e (cons from to))
    (tell-selection! e)))
(define (send! e #:all? [all? #f])
  (when (editing-on-change e)
    (define-values (side edit) (view-side-due (editing-side e) #:all? all?))
    (set-editing-side! e side)
    (when edit ((editing-tell e) (editing-on-change e) edit))))
(define (tell-selection! e)
  (define s (editing-selected e)) (define side (editing-side e))
  (when (and s (not (view-side-waiting? side)))
    (set-editing-selected! e #f)
    (when (editing-on-select e)
      ((editing-tell e) (editing-on-select e) (text-selected (or (view-side-version side) 0) (view-side-number side) (car s) (cdr s))))))
(define (editing-settle! e) (send! e) (tell-selection! e))
(define (editing-leave! e) (send! e #:all? #t) (tell-selection! e))
