#lang racket/base
;; Coloured #lang code (#353): a source of decorations for a text view, which colours a module by the lexer that its own
;; #lang names, as DrRacket does (syntax-color/module-lexer).
;;
;;   (text-view (text-document code) #:decorations (lang-source))
;;   (lang-source #:style (lambda (type text) (if (member text '("define" "let")) 'keyword (token-style type text))))
;;
;; A source remembers the text it last coloured. Make one for each document; its views may share it. Reading starts at the
;; top, since what a character means depends on all before it, and goes as far as the view asks.
;;
;; What it keeps is a run of chunks, each some tokens with the lexer's mode before and after them. Texts made from one
;; another by edits share what the edits left alone (rope-shared-ends), so after an edit it reads again from a little
;; before the change, until it comes to the start of an old chunk in the mode that chunk was read in. From there the old
;; chunks hold.
(require racket/contract/base racket/list racket/port syntax-color/module-lexer (only-in syntax-color/lexer-contract dont-stop? dont-stop-val)
         "../rally/editor.rkt")
(define style/c (or/c #f symbol? text-style?))
(provide
 (contract-out
  [lang-source (->* () (#:style (-> symbol? string? style/c)) decoration-source/c)]
  [token-style (-> symbol? string? style/c)]))

;; The style for a token, by the type its lexer gives it (syntax-color's names); #f leaves it as it is.
(define (token-style type text)
  (case type
    [(comment sexp-comment) 'comment]
    [(string constant) 'string]
    [(keyword hash-colon-keyword) 'keyword]
    [(parenthesis) 'dim]
    [(error) 'error]
    [else #f]))

;; ---- chunks -----------------------------------------------------------------------------------------

;; start, end: its place in the text. before, after: the lexer's mode there. tokens: (vector from to style), in order, from the
;; chunk's start, those with a style only. reach: the first place whose change alters a token of it, which may be before start
(struct chunk (start end before after tokens reach))
(define chunk-size 2000)
(define (shifted c by)
  (struct-copy chunk c [start (+ (chunk-start c) by)] [end (+ (chunk-end c) by)] [reach (+ (chunk-reach c) by)]))

;; text: the text that was read. done: chunks from its start on without a gap, the last first. later: chunks further on, in
;; order, that hold if they are come to in the mode they start in
(struct lexed (text done later))
(define nothing-lexed (lexed empty-rope '() '()))
(define (done-end l) (if (null? (lexed-done l)) 0 (chunk-end (car (lexed-done l)))))
(define (done-mode l) (if (null? (lexed-done l)) #f (chunk-after (car (lexed-done l)))))

;; What is still known of text t, given what was known of an earlier one.
(define (lexed-for l t)
  (define old (lexed-text l))
  (cond
    [(eq? t old) l]
    [else
     ;; the characters from .. to of the old text became others
     (define-values (from same-after) (rope-shared-ends old t))
     (define to (- (rope-length old) same-after))
     (define by (- (rope-length t) (rope-length old)))
     (define after
       (for/list ([c (in-list (append (reverse (lexed-done l)) (lexed-later l)))] #:when (and (>= (chunk-start c) to) (>= (chunk-reach c) to)))
         (shifted c by)))
     (define before (filter (lambda (c) (<= (chunk-end c) from)) (lexed-later l)))
     (lexed t (untouched (lexed-done l) from) (append (if (pair? before) (drop-right before 1) '()) after))]))
;; The chunks that a change at `from` leaves as they were. The one before the first it alters goes too: a lexer looks at what
;; follows a token to see where that ends.
(define (untouched done from)
  (let loop ([cs done] [floor from])
    (cond [(null? cs) '()]
          [(> (chunk-end (car cs)) floor) (loop (cdr cs) (min floor (chunk-reach (car cs))))]
          [else (cdr cs)])))

;; l, read on until the place `to`.
(define (lexed-until l to style-of)
  (define t (lexed-text l))
  (define goal (min to (rope-length t)))
  (let loop ([l l])
    (define at (done-end l))
    (cond
      [(>= at goal) l]
      [else
       (define later (from-place (lexed-later l) at))
       (define-values (next rest)
         (if (and (pair? later) (holds? (car later) at (done-mode l)))
             (values (car later) (cdr later))
             (values (read-chunk t at (done-mode l) later style-of) later)))
       (loop (lexed t (cons next (lexed-done l)) rest))])))
(define (from-place chunks at) (dropf chunks (lambda (c) (< (chunk-start c) at))))
(define (holds? c at mode) (and (= (chunk-start c) at) (equal? (chunk-before c) mode)))

;; The chunk that starts at `start` in `mode`. It ends early where one of `later` holds. A lexer that fails leaves the
;; rest of the text plain, until the next change.
(define (read-chunk t start mode later style-of)
  (define size (rope-length t))
  (define (plain-rest from tokens reach) (chunk start size mode #f (reverse tokens) (min reach from)))
  (define in (rope-port t start))
  (let loop ([at start] [now mode] [later later] [tokens '()] [reach start] [stop? #f])
    (cond
      [(or (>= at size) (and stop? (> at start) (or (>= (- at start) chunk-size) (and (pair? later) (holds? (car later) at now)))))
       (chunk start at mode now (reverse tokens) reach)]
      [else
       (define token (with-handlers ([exn:fail? (lambda (e) (log-warning "lang-source: ~a" (exn-message e)) #f)]) (read-token in start now)))
       (cond
         [(not token) (plain-rest at tokens reach)]
         [else
          (define-values (type text long backup next) (vector->values token))
          (define to (min size (+ at long)))
          (define style (style-of type text))
          (loop to (if (dont-stop? next) (dont-stop-val next) next) (from-place later to)
                (if style (cons (vector (- at start) (- to start) style) tokens) tokens)
                (min reach (- at backup)) (not (dont-stop? next)))])])))
;; (vector type text length backup mode), or #f at the end of what the lexer reads.
(define (read-token in offset mode)
  (define-values (text attributes _paren from to backup next) (module-lexer* in offset mode))
  (define type (if (hash? attributes) (hash-ref attributes 'type 'other) attributes))
  (cond
    [(eq? type 'eof) #f]
    [(<= to from) (error 'lang-source "the lexer gave an empty token")]
    [else (vector (if (and (hash? attributes) (hash-ref attributes 'comment? #f)) 'comment type) (if (string? text) text "")
                  (- to from) backup next)]))

;; The text from `start` on as a port, which reads the rope a piece at a time. A port that counts lines counts a return and
;; the newline after it as one place, and the rope as two; a lexer is given a space for the return.
(define (rope-port t start)
  (define at start) (define piece #"") (define used 0)
  (define (read-in! into)
    (when (and (= used (bytes-length piece)) (< at (rope-length t)))
      (define to (min (rope-length t) (+ at 4096)))
      (set! piece (regexp-replace* #rx#"\r" (string->bytes/utf-8 (rope-ref-string t at to)) #" "))
      (set! used 0)
      (set! at to))
    (define n (min (bytes-length into) (- (bytes-length piece) used)))
    (cond [(zero? n) eof]
          [else (bytes-copy! into 0 piece used (+ used n)) (set! used (+ used n)) n]))
  (define in (make-input-port/read-to-peek 'text read-in! #f void))
  (port-count-lines! in)
  in)

;; ---- the source -------------------------------------------------------------------------------------

(define (lang-source #:style [style-of token-style])
  (define known nothing-lexed)
  (lambda (t from to)
    (set! known (lexed-until (lexed-for known t) to style-of))
    (for*/fold ([found '()])
               ([c (in-list (lexed-done known))] #:break (< (chunk-end c) from) #:when (<= (chunk-start c) to)
                [token (in-list (reverse (chunk-tokens c)))])
      (define a (+ (chunk-start c) (vector-ref token 0)))
      (define b (+ (chunk-start c) (vector-ref token 1)))
      (if (and (<= a to) (>= b from)) (cons (style-range a b (vector-ref token 2)) found) found))))
