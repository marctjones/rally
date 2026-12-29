#lang racket/base
;; What an extension's view and words may be, beyond what any description may (layer 4; docs/DESIGN.md section 9, rally #503). A description may
;; come from code that the application trusts and only keeps elsewhere; this one's author is trusted with nothing.
;;
;;   (view-problem d)            why a description that is good in itself is not shown, or #f. It would hold the window up, or pass for the application's own
;;   (sealed-view d tag->own)    d with the tags of what is dragged and dropped replaced: a drag of an extension's is taken by its own drops alone
;;   (question-ids d)            the events that only a person causes, by pressing, choosing or typing a key: a hasheq of ids to #t
;;   (extension-title? v)        whether v can be the name of an extension or the title of a command: one line that is what it looks like
(require racket/list "../tree/view-values.rkt" "view-kinds.rkt")
(provide view-problem sealed-view question-ids extension-title?)

;; ---- how much ---------------------------------------------------------------------------------------------
;; All parts are laid out at once, but not the rows of a list and a grid nor the lines of an editor, of which only those in view are.
(define most-parts 1000)
(define most-entries 5000)              ; choices, actions and columns, all together
(define most-letters 50000)             ; outside of rows, cells and editors
(define most-row-letters 10000)         ; in one string of a row, or of a cell

(define (view-problem d)
  (define parts 0) (define entries 0) (define letters 0)
  (define (count-letters! v)
    (cond [(string? v) (set! letters (+ letters (string-length v)))]
          [(pair? v) (count-letters! (car v)) (count-letters! (cdr v))]
          [(hash? v) (for ([(k x) (in-hash v)]) (count-letters! k) (count-letters! x))]
          [(vector? v) (for ([x (in-vector v)]) (count-letters! x))]
          [(prefab-struct-key v) (count-letters! (struct->vector v))]))
  (define (long? s) (and (string? s) (> (string-length s) most-row-letters)))
  (define (long-item? i)
    (or (long? (item-label i)) (long? (item-detail i)) (long? (item-text i)) (ormap long? (item-cells i)) (ormap long-item? (item-children i))))
  (define (long-cell? blocks)
    (for*/or ([b (in-list blocks)] [line (in-list (caddr b))] [c (in-list line)]) (long? (if (cell-data? c) (cell-data-text c) c))))
  (define (files? x) (and x (pair? (drag-description-files x))))
  (define (untagged? x) (and x (drag-description-value x) (not (tagged? (drag-description-value x)))))
  (define (any-value? x) (and x (memq 'value (drop-description-takes x)) #t))
  (define (presents? i) (or (item-presents i) (ormap presents? (item-children i))))
  (let look ([d d])
    (define p (description-properties d))
    (define (given name [default #f]) (hash-ref p name default))
    (define editor? (eq? (description-kind d) 'editor))
    (set! parts (add1 parts))
    (set! entries (+ entries (for/sum ([name (in-list '(choices actions columns))]) (define v (given name)) (if (list? v) (length v) 0))))
    (for ([(name v) (in-hash p)] #:unless (or (memq name '(items cells)) (and editor? (memq name '(text properties styles))))) (count-letters! v))
    (cond
      [(> parts most-parts) (format "an extension's view has at most ~a parts" most-parts)]
      [(> entries most-entries) (format "an extension's view has at most ~a choices, actions and columns" most-entries)]
      [(> letters most-letters) (format "an extension's view has at most ~a letters outside of its lists, grids and editors" most-letters)]
      [(or (ormap long-item? (given 'items '())) (long-cell? (given 'cells '()))) (format "a row or a cell of an extension's has at most ~a letters in one text" most-row-letters)]
      [(files? (given 'drag)) "an extension's view can't drag files, which the extension itself may not read"]
      [(untagged? (given 'drag)) "what an extension's view drags starts with a tag, as (tag value)"]
      [(or (given 'presents) (ormap presents? (given 'items '()))) "an extension's view can't present one of the application's things"]
      [(ormap (lambda (k) (any-value? (given k))) '(drop drop-row drop-cells)) "an extension's drop takes a value only by its tag, as (value tag)"]
      [else (ormap look (description-children d))])))

;; ---- drag and drop ----------------------------------------------------------------------------------------
;; A target knows a value by its tag, and an extension may choose the application's. So its tags are symbols that no other code has. They keep
;; their letters, and the extension reads those again in what is dropped.

(define (tagged? v) (and (pair? v) (symbol? (car v))))
(define (sealed-view d tag->own)
  (define (drag x)
    (define v (and x (drag-description-value x)))
    (if v
        (drag-description* (drag-description-text x) (drag-description-html x) (drag-description-files x) (cons (tag->own (car v)) (cdr v))
                           (drag-description-actions x) (drag-description-on-end x))
        x))
  (define (rows x) (and x (row-drag-description* (tag->own (row-drag-description-tag x)) (row-drag-description-actions x) (row-drag-description-on-end x))))
  (define (drop x)
    (define (own t) (if (pair? t) (list 'value (tag->own (cadr t))) t))
    (and x (drop-description* (drop-description-id x) (map own (drop-description-takes x)) (drop-description-actions x) (drop-description-places x))))
  (let seal ([d d])
    (define p
      (for*/fold ([p (description-properties d)]) ([names+f (in-list (list (cons '(drag) drag) (cons '(drag-row drag-cells) rows) (cons '(drop drop-row drop-cells) drop)))]
                                                   [name (in-list (car names+f))] #:when (hash-has-key? p name))
        (hash-update p name (cdr names+f))))
    (description (description-kind d) (description-key d) p (map seal (description-children d)))))

;; ---- what a person does -----------------------------------------------------------------------------------
;; An event may come without one: a grid asks for its cells as soon as it is shown. An id that stands for both counts as that.
(define (question-ids d)
  (define-values (by-person others)
    (let look ([d d] [by-person (hasheq)] [others (hasheq)])
      (define-values (b o)
        (for/fold ([b by-person] [o others]) ([(name v) (in-hash (description-properties d))])
          (define (add h ids) (for/fold ([h h]) ([id (in-list ids)]) (hash-set h id #t)))
          (case name
            [(action on-activate on-enter) (values (if v (hash-set b v #t) b) o)]
            [(actions) (values (add b (map action-data-id v)) o)]
            [(keys) (values (add b (hash-values v)) o)]
            [else (values b (if (and (symbol? v) (regexp-match? #rx"^on-" (symbol->string name))) (hash-set o v #t) o))])))
      (for/fold ([b b] [o o]) ([c (in-list (description-children d))]) (look c b o))))
  (for/fold ([b by-person]) ([id (in-hash-keys others)]) (hash-remove b id)))

;; ---- names ------------------------------------------------------------------------------------------------
;; Whose a command is stands after its title, in parentheses. So a title has none of its own, no line breaks, nothing that turns the order of
;; letters round, no room that would push the name away, and no letters that show as nothing. The question that asks has the name in quotation
;; marks, so it has none either; an apostrophe is fine, but not two in a row.
(define most-title 60)
(define (extension-title? s)
  (and (string? s) (<= 1 (string-length s) most-title)
       (not (regexp-match? #rx"^ | $|  " s))
       (not (regexp-match? #px"[\"“”„‟«»″‶＂ʺ❝❞]|['‘’‛′`´＇]{2}" s))
       (for/and ([c (in-string s)])
         (not (or (memq (char-general-category c) '(cc cf cs co cn zl zp ps pe)) (and (eq? (char-general-category c) 'zs) (not (eqv? c #\space))) (shows-nothing? c))))
       (not (regexp-match? #px"\\p{M}{3}" s))))      ; marks piled up over other lines
;; Those of Unicode's Default_Ignorable_Code_Point that are not of the categories above, and the empty Braille pattern
(define (shows-nothing? c)
  (define n (char->integer c))
  (or (memv n '(#x034F #x115F #x1160 #x17B4 #x17B5 #x3164 #xFFA0 #x2800)) (<= #x180B n #x180F) (<= #xFE00 n #xFE0F) (<= #xE0000 n #xE0FFF)))
