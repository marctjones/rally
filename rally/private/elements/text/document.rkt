#lang racket/base
;; The document that a text view shows: as the program gives it, and as edits left it.
(require (only-in racket/list flatten) "../../tree/element.rkt" "../../base/text-lib.rkt" (only-in "../../base/rich-text.rkt" list-items-moved? state-rich-text) "../../tree/text-decoration.rkt" "../../mechanisms/text-view-state.rkt" "state.rkt")
(provide text-document text-view-document text-view-state-of text-view-selection carry-edits! change-between (struct-out dragged) moved! map-sources sources same-text?)

(define (text-document [text ""] #:extensions [extensions '()])
  ;; a history among the extensions, with queues or a limit of its own, takes the place of the usual one
  (define history? (for/or ([e (in-list (flatten extensions))]) (and (state-field? e) (eq? (state-field-name e) 'history))))
  (make-editor-state text #:extensions (if history? extensions (cons (history-extension) extensions))))

;; The document shown. When the property holds one this view did not make, the view's places move by what changed: what
;; #:change says, when it leads from the text held to the one given, and else what the two texts show.
(define (text-view-document el)
  (define given (property el 'document))
  (define held (kept-document el))
  (cond
    [(eq? given held) held]
    [(not held)
     (keep-document! el given)
     (set-text-state-taken! (state el) (property el 'change))   ; it led to the first document: there is nothing to move
     given]
    [(change-between el held given)
     => (lambda (tr)
          (keep-document! el given)
          (set-text-state-taken! (state el) tr)
          (moved! el (transaction-changes tr) held given)
          (define sel (transaction-selection tr))
          (when sel
            (keep-view! el (view-selecting (view el) sel 'before))
            (set-text-state-unsettled?! (state el) 'reveal))
          given)]
    [else
     (keep-document! el given)
     (define a (editor-state-text held)) (define b (editor-state-text given))
     (unless (eq? a b) (moved! el (changes-between a b) held given))
     given]))
;; For an element made in another's place (carry-state!). A program that says (text-view (text-document "...")) makes a new document each
;; time, equal to none. When it holds what the old one held before the person's edits, the edits stay, with their undo, and the extensions
;; are the new document's.
(define (carry-edits! old new)
  (define first-given (hash-ref (element-datum old 'touched (hasheq)) 'document #f))
  (define given (property new 'document))
  (when (and first-given (not (eq? first-given given)) (same-document? first-given given))
    (define edited (state-reconfigure (property old 'document) (editor-state-extensions given)))
    (set-uncontrolled! new 'document edited)
    (when (eq? (property new 'document) edited) (keep-document! new edited))))
(define (same-document? a b)
  (and (same-text? (editor-state-text a) (editor-state-text b)) (equal? (editor-state-properties a) (editor-state-properties b))))
;; The property's transaction when it leads from held to given, else #f. 'taken, in the element's data, is the last one
;; that did: it is used once.
(define (change-between el held given)
  (define tr (property el 'change))
  (and tr (not (eq? tr (text-state-taken (state el))))
       (same-text? (editor-state-text (transaction-start tr)) (editor-state-text held))
       (same-text? (changes-apply (transaction-changes tr) (editor-state-text held)) (editor-state-text given))
       tr))
;; c led from the document old to new
(define (moved! el c old new)
  (heights-moved! el c)
  (void (list-items-moved? (state-rich-text old) (state-rich-text new) c))    ; before any part of new is laid out, which asks for them
  (recognition-moved! el c)
  (keep-view! el (view-map (view el) c))
  (define g (text-state-dragged (state el)))
  (when g
    (define (to p side) (changes-map-pos c p #:side side))
    (set-text-state-dragged! (state el) (struct-copy dragged g [from (to (dragged-from g) 'after)] [to (to (dragged-to g) 'before)])))
  (define s (text-state-sources (state el)))
  (when s (set-text-state-sources! (state el) (cons (car s) (map-sources (cdr s) c)))))
(define (map-sources sources c) (for/list ([s (in-list sources)]) (if (decoration-set? s) (decoration-set-map s c) s)))
(define (same-text? a b) (or (eq? a b) (and (= (rope-length a) (rope-length b)) (changes-empty? (changes-between a b)))))

(define (text-view-state-of el) (text-view-document el) (view el))
(define (text-view-selection el) (let ([s (text-view-state-of el)]) (values (text-view-state-anchor s) (text-view-state-caret s))))
;; What is being dragged out, and where it is in the document; edits meanwhile move it.
(struct dragged (data from to))

;; The view's own sources, as given or as moved by the edits since, and what was recognized.
(define (sources el)
  (define k (text-state-recognition (state el)))
  (define own (given-sources el))
  (if (and k (> (decoration-set-count (recognition-shown k)) 0)) (append own (list (recognition-shown k))) own))
(define (given-sources el)
  (define given (property el 'decorations))
  (define held (text-state-sources (state el)))
  (cond [(and held (eq? (car held) given)) (cdr held)]
        [else (define s (if (list? given) given (list given))) (set-text-state-sources! (state el) (cons given s)) s]))
