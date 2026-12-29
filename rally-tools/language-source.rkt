#lang racket/base
;; What a visual designer (rally #657) needs of a file in the language for interfaces (rally #597), in either notation: the controls written in it,
;; and changes to its text that touch nothing but what they change, so comments and layout stay. A proof, for the designer to grow from.
;;
;;   (read-pieces text)                 -> the calls in a program's text, as pieces: the outermost ones, in their order
;;   (find-piece pieces name [n])       -> the one called name, the nth, at any depth
;;   (set-option text piece 'gap "12")  -> text, with this option of the piece: changed, or added
;;   (without-option text piece 'gap)
;;   (with-child text piece "(text \"New\")" [before])    before: one of its children, or #f for the end
;;   (without-child text piece child)
;;   (move-child text child to [before])   into the piece to
;;
;; Each gives a new text, whose pieces are read again. A piece's options have the names that the file uses: 'enabled? here, 'enabled in Rhombus's.
(require racket/list racket/match racket/string)
(provide read-pieces find-piece piece-text (struct-out piece) set-option without-option with-child without-child move-child)

;; name: a symbol. start, end: its text. options: name -> (vector start end value-start value-end). children: pieces. notation: 'racket, or 'rhombus with
;; where things go: args, the end of what is in its parentheses, or #f without any; block, the end of its block, or #f. after: where an option goes
(struct piece (name start end options children notation args block after) #:transparent)
(define (piece-text text p) (substring text (piece-start p) (piece-end p)))
(define (find-piece pieces name [n 0])
  (define found (let all ([ps pieces]) (append* (for/list ([p ps]) (cons p (all (piece-children p)))))))
  (define named (filter (lambda (p) (eq? (piece-name p) name)) found))
  (and (< n (length named)) (list-ref named n)))

(define (read-pieces text)
  (if (regexp-match? #rx"^#lang rally/rhombus" text) (rhombus-pieces text) (racket-pieces text)))

;; ---- s-expressions ----------------------------------------------------------------------------------

(define (at s) (sub1 (syntax-position s)))
(define (past s) (+ (at s) (syntax-span s)))
(define (racket-pieces text)
  (define in (open-input-string text))
  (port-count-lines! in)
  (void (read-line in))      ; #lang, without which a reader reads what follows
  (define forms (let loop () (define s (read-syntax 'text in)) (if (eof-object? s) '() (cons s (loop)))))
  (filter-map racket-piece forms))
(define (racket-piece s)
  (define parts (syntax->list s))
  (and parts (pair? parts) (identifier? (car parts))
       (let loop ([ps (cdr parts)] [options (hasheq)] [children '()] [after (past (car parts))])
         (match ps
           ['() (piece (syntax-e (car parts)) (at s) (past s) options (reverse children) 'racket #f (sub1 (past s)) after)]
           [(list (? keyword-syntax? k) v more ...)
            (loop more (hash-set options (string->symbol (keyword->string (syntax-e k))) (vector (at k) (past v) (at v) (past v))) children (if (null? children) (past v) after))]
           [(cons x more)
            (define child (racket-piece x))
            (loop more options (if child (cons child children) children) (if (or child (pair? children)) after (past x)))]))))
(define (keyword-syntax? s) (keyword? (syntax-e s)))

;; ---- Rhombus's notation -----------------------------------------------------------------------------

(define (rhombus-pieces text)
  (define parse-all (dynamic-require 'shrubbery/parse 'parse-all))
  (define in (open-input-string text))
  (port-count-lines! in)
  (void (read-line in))
  (group-pieces (cdr (syntax->list (parse-all in)))))
(define (group-pieces groups) (append-map (lambda (g) (term-pieces (cdr (syntax->list g)))) groups))
(define (tag t) (define d (syntax-e t)) (and (pair? d) (syntax-e (car d))))
(define (inside t) (cdr (syntax->list t)))
;; the first and the last place of what t is written with
(define (span-of t)
  (define d (syntax->list t))
  (define own (and (syntax-position t) (not d) (list (at t) (past t))))
  (define tagged (and d (pair? d) (syntax-position (car d)) (list (at (car d)) (past (car d)))))
  (define all (append (or own '()) (or tagged '()) (if d (append-map span-of* d) '())))
  (if (null? all) #f (list (apply min all) (apply max all))))
(define (span-of* t) (or (span-of t) '()))
(define (term-pieces ts)
  (match ts
    ['() '()]
    [(list* (? identifier? name) (? (lambda (t) (eq? (tag t) 'parens)) args) more)
     (define block? (and (pair? more) (eq? (tag (car more)) 'block)))
     (cons (rhombus-piece name args (and block? (car more))) (term-pieces (if block? (cdr more) more)))]
    [(list (? identifier? name) (? (lambda (t) (eq? (tag t) 'block)) block)) (list (rhombus-piece name #f block))]
    [(list* (? identifier? name) t ... (? (lambda (t) (eq? (tag t) 'block)) block) '())     ; window "Title": ...
     (list (rhombus-piece name #f block))]
    ;; when done | button(...): a piece, as (when done (button ...)) is, with what its branches show in it
    [(list (? identifier? (app syntax-e (and name (or 'when 'unless 'if 'cond)))) t ... (? (lambda (t) (eq? (tag t) 'alts)) alts))
     (define end (apply max (span-of alts)))
     (list (piece name (at (car ts)) end (hasheq) (append-map (lambda (b) (group-pieces (inside b))) (inside alts)) 'rhombus #f #f end))]
    [(cons t more) (append (if (memq (tag t) '(parens brackets braces block)) (group-pieces (inside t))
                               (if (eq? (tag t) 'alts) (append-map (lambda (b) (group-pieces (inside b))) (inside t)) '()))
                           (term-pieces more))]))
(define (rhombus-piece name args block)
  (define groups (append (if args (inside args) '()) (if block (inside block) '())))
  (define (group-terms g) (cdr (syntax->list g)))
  (define-values (options children)
    (for/fold ([options (hasheq)] [children '()]) ([g groups])
      (match (group-terms g)
        [(list (? keyword-syntax? k) v ..1)
         (define value (if (eq? (tag (car v)) 'block) (inside (car v)) v))
         (define spans (append-map span-of* value))
         (values (hash-set options (string->symbol (keyword->string (syntax-e k))) (vector (at k) (apply max spans) (apply min spans) (apply max spans))) children)]
        [ts (values options (append children (term-pieces ts)))])))
  (define end (apply max (append (span-of* name) (if args (span-of* args) '()) (if block (span-of* block) '()))))
  (piece (syntax-e name) (at name) end options children 'rhombus
         (and args (sub1 (cadr (span-of args)))) (and block (cadr (span-of block))) (if block (add1 (at (car (syntax->list block)))) end)))      ; after the colon

;; ---- changes ----------------------------------------------------------------------------------------

(define (replaced text from to new) (string-append (substring text 0 from) new (substring text to)))
(define (line-start text p) (let loop ([i p]) (if (or (= i 0) (char=? (string-ref text (sub1 i)) #\newline)) i (loop (sub1 i)))))
(define (column-of text p) (- p (line-start text p)))
(define (first-on-line? text p) (string=? "" (string-trim (substring text (line-start text p) p))))
;; code, written to begin at one column, to begin at another
(define (moved-to code from to)
  (define lines (string-split code "\n" #:trim? #f))
  (string-join (cons (car lines)
                     (for/list ([l (cdr lines)])
                       (define blank (- (string-length l) (string-length (string-trim l #:right? #f))))
                       (if (= blank (string-length l)) l (string-append (make-string (max 0 (+ blank (- to from))) #\space) (substring l blank)))))
               "\n"))
;; The end of the line when there is only a comment before it
(define (past-comment text p) (define m (regexp-match-positions #px"^[ \t]*(;|//)[^\n]*" text p)) (if m (cdar m) p))
(define (blanks n) (make-string n #\space))

(define (set-option text p name value)
  (match (hash-ref (piece-options p) name #f)
    [(vector _ _ from to) (replaced text from to value)]
    [_ (case (piece-notation p)
         [(racket) (replaced text (piece-after p) (piece-after p) (format " #:~a ~a" name value))]
         [else
          (cond [(piece-args p)
                 => (lambda (end) (replaced text end end (format "~a~~~a: ~a" (if (regexp-match? #rx"[(][ \n]*$" (substring text 0 end)) "" ", ") name value)))]
                [else (define col (child-column text p))
                      (define at (past-comment text (piece-after p)))
                      (define inline (regexp-match-positions #px"^[ \t]*(?=[^ \t\n])" text at))      ; its block goes on in this line
                      (replaced text at (if inline (cdar inline) at) (format "\n~a~~~a: ~a~a" (blanks col) name value (if inline (string-append "\n" (blanks col)) "")))])])]))
(define (without-option text p name)
  (match (hash-ref (piece-options p) name #f)
    [(vector from to _ _) (cut text from to)]
    [_ text]))
;; Without from..to, and without the line they leave empty, or the space or the comma before them
(define (cut text from to)
  (define after (regexp-match-positions #px"^[ \t]*(\n|$)" text to))
  (cond [(and (first-on-line? text from) after) (replaced text (line-start text from) (cdar after) "")]
        [else (define before (cdar (or (regexp-match-positions #px"^.*?(?=,?[ \t]*$)" (substring text (line-start text from) from)) '((0 . 0)))))
              (define start (+ (line-start text from) before))
              ;; first among what is in parentheses: the comma after it goes
              (define comma (and (not (first-on-line? text from)) (not (regexp-match? #rx"," (substring text start from))) (regexp-match-positions #px"^,[ \t]*" text to)))
              (define line-before (and (first-on-line? text from) (regexp-match? #rx"^[])]" text to) (> (line-start text from) 0)
                                       (substring text (line-start text (sub1 (line-start text from))) (sub1 (line-start text from)))))
              (cond [(and line-before (not (regexp-match? #rx";|//" line-before))) (replaced text (sub1 (line-start text from)) to "")]      ; what closes goes up
                    [comma (replaced text from (cdar comma) "")]
                    [(first-on-line? text from) (replaced text from (+ to (let ([m (regexp-match-positions #px"^,?[ \t]*" text to)]) (- (cdar m) to))) "")]
                    [else (replaced text start to "")])]))

;; Where the children of p begin
(define (child-column text p)
  (define firsts (filter (lambda (c) (first-on-line? text (piece-start c))) (piece-children p)))
  (if (pair? firsts)
      (column-of text (piece-start (car firsts)))
      (+ 2 (column-of text (if (eq? (piece-notation p) 'racket) (piece-start p) (cdar (regexp-match-positions #px"^ *" text (line-start text (piece-start p)))))))))
(define (with-child text p code [before #f])
  (define col (child-column text p))
  (define new (moved-to code 0 col))
  (cond
    [before
     (define from (piece-start before))
     (cond [(first-on-line? text from) (replaced text from from (string-append new "\n" (blanks (column-of text from))))]
           [else (replaced text from from (string-append new (if (eq? (piece-notation p) 'racket) " " ", ")))])]
    [(eq? (piece-notation p) 'racket)
     ;; after what is last in it, and not in a comment that is there
     (define last-end (past-comment text (apply max (piece-after p) (map piece-end (piece-children p)))))
     (replaced text last-end last-end (string-append "\n" (blanks col) new))]
    [(piece-block p) => (lambda (block-end) (define end (past-comment text block-end)) (replaced text end end (string-append "\n" (blanks col) new)))]
    [else (replaced text (piece-end p) (piece-end p) (string-append ":\n" (blanks col) new))]))
(define (without-child text p child) (cut text (piece-start child) (piece-end child)))
(define (move-child text child to [before #f])
  (define code (moved-to (piece-text text child) (column-of text (piece-start child)) 0))
  (define added (with-child text to code before))
  ;; what was put in before it moved it on
  (define by (if (< (if before (piece-start before) (piece-end to)) (piece-end child)) (- (string-length added) (string-length text)) 0))
  (cut added (+ by (piece-start child)) (+ by (piece-end child))))
