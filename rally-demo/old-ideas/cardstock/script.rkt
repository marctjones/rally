#lang racket/base
;; The script language of a stack, after HyperTalk: a line for each thing to do, in words that a person can read before they run.
;;
;;   set Status to "Closed"                          let left be Due - today
;;   if left < 0 then … else if … else … end         for each Cut where Done is no … end
;;   new Cut with Part = "Leg", Length = 40          delete this card
;;   go to next card    (previous, first, last, new; back; a card by its title: go to card "Leg")
;;   show "Due in " & left & " days"                 ask "How many?" into Count
;;   save Notes to file "notes.txt"                  read file "notes.txt" into Notes
;;   fetch "https://example.org/rate.txt" into Rate  stop            -- a remark
;;
;; What is worked out in a line is a formula (../base/formula.rkt). A button's script is such lines. A card's script has them in blocks,
;; each of which says when it runs: `when the card opens` or `when Due changes`, up to an `end`.
;;
;; This module reads scripts and changes names in them. It runs nothing (run.rkt does) and knows no store.
(require racket/contract/base racket/list racket/match racket/string "../base/formula.rkt")
(provide
 (contract-out
  [struct trouble ([line exact-positive-integer?] [words string?])]
  ;; a line that does something: kind is one of set let if each new delete go show ask save read fetch stop
  [struct act ([kind symbol?] [line exact-positive-integer?] [parts list?])]
  ;; field: the name whose change starts it, or #f
  [struct block ([event (or/c 'pressed 'opened 'changed)] [field (or/c #f string?)] [line exact-positive-integer?] [acts (listof act?)])]
  ;; a name in the text: where it is, what it names ('made and 'let: something that the script makes), and of what: 'own for the card that the script is on, the name of a kind of card, or 'other
  [struct use ([name string?] [start exact-nonnegative-integer?] [end exact-nonnegative-integer?] [line exact-positive-integer?] [role (or/c 'field 'kind 'made 'let)] [of (or/c 'own 'other string?)])]
  [struct script ([blocks (listof block?)] [uses (listof use?)] [reaches (listof (cons/c symbol? string?))])]
  [read-script (-> string? (or/c 'button 'card) (or/c script? trouble?))]
  [script-name (-> string? string?)]
  [formula-uses (-> formula? (listof use?))]
  [replace-uses (-> string? (listof use?) (-> use? (or/c #f string?)) string?)]))

(struct trouble (line words) #:transparent)
(struct act (kind line parts) #:transparent)
(struct block (event field line acts) #:transparent)
(struct use (name start end line role of) #:transparent)
;; reaches: what the script may ask for outside the stack, as it is written: (cons 'write "\"notes.txt\"")
(struct script (blocks uses reaches) #:transparent)

(struct line (n at words) #:transparent)       ; at: where its words begin in the whole text
(define (lines-of text)
  (define-values (all _)
    (for/fold ([done '()] [at 0]) ([l (in-list (regexp-split #rx"\n" text))] [n (in-naturals 1)])
      (define lead (- (string-length l) (string-length (string-trim l #:right? #f))))
      (values (cons (line n (+ at lead) (string-trim l)) done) (+ at (string-length l) 1))))
  (filter (lambda (l) (not (or (string=? "" (line-words l)) (string-prefix? (line-words l) "--")))) (reverse all)))

;; Where a mark such as " to " first is, outside of quotes and brackets, or #f
(define (find-mark words mark [from 0])
  (define n (string-length mark))
  (let loop ([i from] [closing #f])
    (cond [(> (+ i n) (string-length words)) #f]
          [closing (loop (add1 i) (if (char=? closing (string-ref words i)) #f closing))]
          [(string-ci=? mark (substring words i (+ i n))) i]
          [(char=? #\" (string-ref words i)) (loop (add1 i) #\")]
          [(char=? #\[ (string-ref words i)) (loop (add1 i) #\])]
          [else (loop (add1 i) #f)])))

(define (read-script text where)
  (define uses '())
  (define reaches '())
  (define left (lines-of text))
  (define last-line (length (regexp-split #rx"\n" text)))
  (define (stop! l words) (raise (trouble (if (line? l) (line-n l) last-line) words)))
  (define (use! l name start end role of) (set! uses (cons (use name start end (line-n l) role of) uses)))
  ;; a part of a line, by where it begins and ends in the line's words
  (define (piece l from to) (define s (substring (line-words l) from to)) (values (string-trim s) (+ (line-at l) from (- (string-length s) (string-length (string-trim s #:right? #f))))))
  (define (expression! l from to of)
    (define-values (words at) (piece l from to))
    (define f (parse-formula words))
    (when (wrong? f) (stop! l (wrong-words f)))
    (for ([u (in-list (formula-uses f))])
      (use! l (use-name u) (+ at (use-start u)) (+ at (use-end u)) 'field (if (eq? 'own (use-of u)) of 'other)))
    f)
  (define (name! l from to role of)
    (define-values (words at) (piece l from to))
    (define name (match words [(pregexp #px"^\\[([^]]+)\\]$" (list _ n)) (string-trim n)] [_ words]))
    (when (string=? "" name) (stop! l "A name is missing."))
    (when (regexp-match? #rx"[\"&=<>*/()]" name) (stop! l (format "~a is no name." words)))
    (use! l name at (+ at (string-length words)) role of)
    name)
  (define (len l) (string-length (line-words l)))
  (define (starts? l words) (let ([w (line-words l)]) (and (>= (string-length w) (string-length words)) (string-ci=? words (substring w 0 (string-length words))))))
  (define (is? l words) (string-ci=? words (string-normalize-spaces (line-words l))))
  ;; `begin A mark B`: where A and B are
  (define (halves l begin mark help)
    (define i (find-mark (line-words l) mark (max 0 (sub1 (string-length begin)))))
    (unless i (stop! l help))
    (values (string-length begin) i (+ i (string-length mark)) (len l)))
  (define (without-then l) (if (regexp-match? #px"(?i:\\sthen)$" (line-words l)) (- (len l) 5) (len l)))

  (define (acts of open)                       ; up to an end or an else, which stays; open: the line that began the block, or #f
    (let loop ([done '()])
      (cond
        [(null? left) (if open (stop! #f (format "“~a” on line ~a has no end." (line-words open) (line-n open))) (reverse done))]
        [(or (is? (car left) "end") (is? (car left) "else") (starts? (car left) "else if "))
         (if open (reverse done) (stop! (car left) (format "There is nothing here that “~a” belongs to." (line-words (car left)))))]
        [else (define l (car left)) (set! left (cdr left)) (loop (cons (one l of) done))])))
  (define (need-end! open) (unless (and (pair? left) (is? (car left) "end")) (stop! (if (pair? left) (car left) #f) (format "“~a” on line ~a needs an end here." (line-words open) (line-n open)))) (set! left (cdr left)))
  (define (choice l from of)
    (define test (expression! l from (without-then l) of))
    (define yes (acts of l))
    (define next (car left))
    (cond [(starts? next "else if ") (set! left (cdr left)) (act 'if (line-n l) (list test yes (list (choice next 8 of))))]
          [(is? next "else") (set! left (cdr left)) (define no (acts of l)) (need-end! l) (act 'if (line-n l) (list test yes no))]
          [else (need-end! l) (act 'if (line-n l) (list test yes '()))]))
  (define (reach! kind l from to) (define-values (words _) (piece l from to)) (set! reaches (cons (cons kind words) reaches)))
  (define (one l of)
    (define n (line-n l))
    (define (make kind . parts) (act kind n parts))
    (cond
      [(is? l "stop") (make 'stop)]
      [(is? l "delete this card") (make 'delete)]
      [(starts? l "set ")
       (define-values (a b c d) (halves l "set " " to " "It is written: set a field to a value."))
       (define e (expression! l c d of))
       (make 'set (name! l a b 'field of) e)]
      [(starts? l "let ")
       (define-values (a b c d) (halves l "let " " be " "It is written: let a name be a value."))
       (define e (expression! l c d of))
       (make 'let (name! l a b 'let of) e)]
      [(starts? l "if ") (choice l 3 of)]
      [(starts? l "for each ")
       (define i (find-mark (line-words l) " where "))
       (define kind (name! l 9 (or i (len l)) 'kind 'other))
       (define test (and i (expression! l (+ i 7) (len l) kind)))
       (define body (acts kind l))
       (need-end! l)
       (make 'each kind test body)]
      [(starts? l "new ")
       (define i (find-mark (line-words l) " with "))
       (define kind (name! l 4 (or i (len l)) 'kind 'other))
       (define values-of
         (if i
             (let loop ([from (+ i 6)])
               (define comma (find-mark (line-words l) "," from))
               (define to (or comma (len l)))
               (define eq (find-mark (line-words l) "=" from))
               (unless (and eq (< eq to)) (stop! l "After `with`, each field has its value: Name = \"Leg\", Length = 40."))
               (define e (expression! l (add1 eq) to of))
               (cons (cons (name! l from eq 'field kind) e) (if comma (loop (add1 comma)) '())))
             '()))
       (make 'new kind values-of)]
      [(is? l "go back") (make 'go 'back)]
      [(regexp-match #px"^(?i:go to (?:the )?(next|previous|first|last|new) card)$" (string-normalize-spaces (line-words l))) => (lambda (m) (make 'go (string->symbol (string-downcase (cadr m)))))]
      [(starts? l "go to card ") (make 'go (expression! l 11 (len l) of))]
      [(starts? l "show ") (make 'show (expression! l 5 (len l) of))]
      [(starts? l "ask ")
       (define-values (a b c d) (halves l "ask " " into " "It is written: ask a question into a name."))
       (define e (expression! l a b of))
       (make 'ask e (name! l c d 'made of))]
      [(starts? l "save ")
       (define-values (a b c d) (halves l "save " " to file " "It is written: save a value to file \"name.txt\"."))
       (reach! 'write l c d)
       (define e (expression! l a b of))
       (make 'save e (expression! l c d of))]
      [(starts? l "read file ")
       (define-values (a b c d) (halves l "read file " " into " "It is written: read file \"name.txt\" into a name."))
       (reach! 'read l a b)
       (define e (expression! l a b of))
       (make 'read e (name! l c d 'made of))]
      [(starts? l "fetch ")
       (define-values (a b c d) (halves l "fetch " " into " "It is written: fetch \"https://…\" into a name."))
       (reach! 'fetch l a b)
       (define e (expression! l a b of))
       (make 'fetch e (name! l c d 'made of))]
      [(starts? l "when ") (stop! l (if (eq? where 'button) "A button's script runs when it is pressed. `when` belongs in the card's script." "A `when` can't stand inside another block. Is an `end` missing before it?"))]
      [else (stop! l (format "“~a” is nothing that a script can do." (line-words l)))]))

  (define (card-blocks)
    (let loop ([done '()])
      (cond
        [(null? left) (reverse done)]
        [else
         (define l (car left)) (set! left (cdr left))
         (define words (line-words l))
         (define-values (event field)
           (cond [(is? l "when the card opens") (values 'opened #f)]
                 [(and (starts? l "when ") (regexp-match #px"(?i:\\schanges)$" words)) (values 'changed (name! l 5 (- (len l) 8) 'field 'own))]
                 [else (stop! l "A card's script has blocks that begin with `when the card opens` or `when a field changes`, and finish with `end`.")]))
         (define body (acts 'own l))
         (need-end! l)
         (loop (cons (block event field (line-n l) body) done))])))
  (with-handlers ([trouble? values])
    (define blocks (if (eq? where 'button) (list (block 'pressed #f 1 (acts 'own #f))) (card-blocks)))
    (script blocks (reverse uses) (reverse reaches))))

;; In `A of B`, B is a name here and A one of whatever B leads to.
(define (formula-uses f)
  (append* (for/list ([names (in-list (formula-paths f))])
             (define here (last names))
             (for/list ([n (in-list names)]) (use (name-at-name n) (name-at-start n) (name-at-end n) 1 'field (if (eq? n here) 'own 'other))))))

;; A name as it has to be written in a script: in brackets when it has a word in it that a line is divided by
(define (script-name name) (if (regexp-match? #px"(?i:\\b(to|be|into|with|where|changes|this|next|previous|first|last|new|back)\\b)" name) (format "[~a]" name) (name->text name)))

;; The text with other names in place of those for which new-name gives one
(define (replace-uses text uses new-name)
  (for/fold ([text text]) ([u (in-list (sort uses > #:key use-start))])
    (define new (new-name u))
    (if new (string-append (substring text 0 (use-start u)) (script-name new) (substring text (use-end u))) text)))
