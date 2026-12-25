#lang racket/base
;; The small language of an application's scripting prompt (rally #443; scripting.rkt has the prompt). It looks like Racket and is not: this
;; module reads and interprets it itself. A script has what is in the tables here and the commands that the application lists, and there is no
;; way from those to anything else: no module, no file, no process, no Racket value to look inside, no `eval`. Racket's own reader, expander
;; and compiler are not used, so an application that is packaged does not carry them for this.
;;
;;   (read-script s)            the expressions in a string; raises exn:fail:script, whose unfinished? says that more could complete it
;;   (make-world commands)      what a script sees: definitions stay in it from one run to the next
;;   (run-script world es call say)   evaluates each in turn, in tail position where Racket would: the last one's value
;;       call: (command arguments) -> what the application's procedure gave. say: gets each string that is displayed
;;   (value->text v)            a value as the prompt shows it, cut when it is long
;;   (struct command name proc arguments help)
;;
;; Values: numbers, strings, booleans, symbols, lists, void, the script's procedures, and what a command gave that is none of these: a thing. A
;; thing can be named, compared with eq and handed to a command, and nothing else. Its text has nothing of what is in it, unless the
;; application prints such a thing in a way of its own (prop:custom-write).
;;
;; What a script costs. It can loop for ever: whoever runs it breaks its thread, and gives it a custodian with a limit for its memory. So every
;; step here must be short, and what a single step makes is bounded: numbers to `most-bits`, strings to `most-characters`, lists that
;; are made at once to `most-elements`.
(require racket/contract/base racket/list racket/string)
(provide
 (contract-out
  [struct command ([name symbol?] [proc procedure?] [arguments (listof string?)] [help string?])]
  [struct (exn:fail:script exn:fail) ([message string?] [continuation-marks continuation-mark-set?] [unfinished? boolean?])]
  [read-script (-> string? list?)]
  [make-world (-> (listof command?) world?)]
  [world? (-> any/c boolean?)]
  [run-script (-> world? list? (-> command? list? any) (-> string? any) any)]
  [value->text (-> any/c string?)]
  [reserved-name? (-> symbol? boolean?)]
  [builtin-names (-> (listof symbol?))]))

(define most-bits 100000)
(define most-characters 1000000)
(define most-elements 1000000)
(define most-nesting 200)

(struct command (name proc arguments help))
(struct exn:fail:script exn:fail (unfinished?))
(define (fail message . vs) (raise (exn:fail:script (apply format message vs) (current-continuation-marks) #f)))
(define (unfinished) (raise (exn:fail:script "something is not closed yet" (current-continuation-marks) #t)))

;; ---- reading --------------------------------------------------------------------------------------

(define (read-script s)
  (define end (string-length s))
  (define (blank? c) (char-whitespace? c))
  (define (delimiter? c) (or (blank? c) (memv c '(#\( #\) #\[ #\] #\" #\; #\'))))
  (define (skip i)
    (cond [(>= i end) i]
          [(blank? (string-ref s i)) (skip (add1 i))]
          [(char=? (string-ref s i) #\;) (let to-end ([i i]) (if (or (>= i end) (char=? (string-ref s i) #\newline)) (skip i) (to-end (add1 i))))]
          [else i]))
  ;; -> the datum and where it ends
  (define (datum i depth)
    (when (> depth most-nesting) (fail "this is nested too deeply"))
    (define c (string-ref s i))
    (case c
      [(#\( #\[) (elements (add1 i) (if (char=? c #\() #\) #\]) depth)]
      [(#\) #\]) (fail "there is a ~a too many" c)]
      [(#\') (define j (skip (add1 i)))
             (when (>= j end) (unfinished))
             (define-values (v k) (datum j (add1 depth)))
             (values (list 'quote v) k)]
      [(#\") (text (add1 i) '())]
      [else (define j (let to-end ([j i]) (if (or (>= j end) (delimiter? (string-ref s j))) j (to-end (add1 j)))))
            (values (atom (substring s i j)) j)]))
  (define (elements i close depth)
    (let loop ([i i] [vs '()])
      (define j (skip i))
      (cond [(>= j end) (unfinished)]
            [(char=? (string-ref s j) close) (values (reverse vs) (add1 j))]
            [(memv (string-ref s j) '(#\) #\])) (fail "expected ~a, and there is ~a" close (string-ref s j))]
            [else (define-values (v k) (datum j (add1 depth)))
                  (loop k (cons v vs))])))
  (define (text i cs)
    (when (>= i end) (unfinished))
    (define c (string-ref s i))
    (cond
      [(char=? c #\") (values (string->immutable-string (list->string (reverse cs))) (add1 i))]
      [(char=? c #\\)
       (when (>= (add1 i) end) (unfinished))
       (define e (string-ref s (add1 i)))
       (text (+ i 2) (cons (case e [(#\n) #\newline] [(#\t) #\tab] [(#\" #\\) e] [else (fail "\\~a means nothing in a text; there are \\n, \\t, \\\" and \\\\" e)]) cs))]
      [else (text (add1 i) (cons c cs))]))
  (define (atom t)
    (cond
      [(number-in t)]
      [(member t '("#t" "#true")) #t]
      [(member t '("#f" "#false")) #f]
      [(regexp-match? #rx"[#|`,\\{}]" t) (fail "~a means nothing here" (shorten t 40))]
      [(regexp-match? #px"^[+-]?[0-9]" t) (fail "~a is no number" (shorten t 40))]
      [(equal? t ".") (fail "a dot alone means nothing here")]
      [else (string->symbol t)]))
  (let loop ([i 0] [vs '()])
    (define j (skip i))
    (cond [(>= j end) (reverse vs)]
          [else (define-values (v k) (datum j 0)) (loop k (cons v vs))])))

;; A number as it is written: whole, with a point, with an exponent, or a fraction. #f for anything else; Racket's own notation has more,
;; and some of it is large
(define (number-in t)
  (and (<= (string-length t) 1000)
       (cond
         [(regexp-match? #px"^[+-]?[0-9]+$" t) (string->number t 10)]
         [(regexp-match? #px"^[+-]?([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][+-]?[0-9]{1,3})?$" t)
          (define n (string->number t 10 'number-or-false 'decimal-as-inexact))
          (and (rational? n) n)]
         [(regexp-match? #px"^[+-]?[0-9]+/[0-9]+$" t) (string->number t 10)]
         [else #f])))

;; ---- values ---------------------------------------------------------------------------------------

;; A procedure of the script, or one that comes with the language. at-least, at-most: how many arguments (#f: any number more)
(struct procedure* (name at-least at-most run))
(struct thing (value))      ; what a command gave and a script cannot look into

(define (kind v)
  (cond [(number? v) "a number"] [(string? v) "a text"] [(boolean? v) "true or false"] [(symbol? v) "a symbol"] [(list? v) "a list"]
        [(or (procedure*? v) (command? v)) "a procedure"] [(void? v) "nothing"] [else "a thing"]))

(define (shorten s most) (if (> (string-length s) most) (string-append (substring s 0 most) "\u2026") s))

(define (value->text v)
  (define out (open-output-string))
  (define most 20000)
  (define (full?) (> (file-position out) most))
  (define (show v)
    (cond
      [(full?) (void)]
      [(number? v) (write-string (number->text v) out)]
      [(string? v) (write (shorten v most) out)]
      [(boolean? v) (write-string (if v "#t" "#f") out)]
      [(symbol? v) (write-string (symbol->string v) out)]
      [(null? v) (write-string "()" out)]
      [(pair? v) (write-string "(" out)
                 (let loop ([v v] [first? #t])
                   (when (and (pair? v) (not (full?)))
                     (unless first? (write-string " " out))
                     (show (car v))
                     (loop (cdr v) #f)))
                 (write-string (if (full?) " \u2026)" ")") out)]
      [(procedure*? v) (fprintf out "#<procedure ~a>" (procedure*-name v))]
      [(command? v) (fprintf out "#<command ~a>" (command-name v))]
      [(void? v) (write-string "#<nothing>" out)]
      [else (write-string (thing->text v) out)]))
  (show v)
  (get-output-string out))
;; What a thing prints as is the application's to say, and may raise. Racket itself prints a transparent struct, a vector or a hash with all
;; that is in it, which is not for a script to take apart (#525)
(define (thing->text wrapped)
  (define v (if (thing? wrapped) (thing-value wrapped) wrapped))
  (with-handlers ([exn:fail? (lambda (_) "#<thing>")])
    (define shown (parameterize ([error-print-width 200]) (format "~.v" v)))
    (cond [(or (custom-write? v) (char? v) (regexp-match? #rx"^#<" shown)) shown]
          [(struct? v) (format "#<~a>" (substring (symbol->string (vector-ref (struct->vector v) 0)) (string-length "struct:")))]
          [else "#<thing>"])))
(define (number->text n)
  (if (> (bits n) 40000) "a number of more than 12,000 digits" (number->string n)))

(define (bits n) (cond [(integer? n) (if (exact? n) (integer-length n) 0)] [(exact? n) (+ (integer-length (numerator n)) (integer-length (denominator n)))] [else 0]))
(define (bounded n) (if (and (number? n) (> (bits n) most-bits)) (fail "the number is too large") n))
(define (short-enough n) (when (> n most-characters) (fail "the text is too long: more than ~a characters" most-characters)))

;; What a command is given and gives. Data goes through as a copy that nobody can change; a thing comes out of its wrapping
(define (outward v)
  (cond [(thing? v) (thing-value v)]
        [(pair? v) (map outward v)]
        [(or (procedure*? v) (command? v)) (fail "a command takes no procedure")]
        [else v]))
(define (inward v)
  (cond [(string? v) (string->immutable-string v)]
        [(and (number? v) (real? v)) v]
        [(or (boolean? v) (symbol? v) (null? v) (void? v)) v]
        [(list? v) (map inward v)]
        [else (thing v)]))

;; ---- what comes with the language -----------------------------------------------------------------

(define-syntax-rule (check who ok? v what) (unless (ok? v) (fail "~a: expected ~a, and got ~a: ~a" who what (kind v) (shorten (value->text v) 60))))
(define (whole? v) (exact-nonnegative-integer? v))
(define (ordinary? v) (and (real? v) (rational? v)))

(define builtins (make-hasheq))
(define (add! name at-least at-most run) (hash-set! builtins name (procedure* name at-least at-most run)))
(define (builtin-names) (sort (hash-keys builtins) symbol<?))

(define (arithmetic! name at-least op)
  (add! name at-least #f
        (lambda vs
          (for ([v (in-list vs)]) (check name real? v "a number"))
          (cond [(null? vs) (op)]
                [(null? (cdr vs)) (bounded (op (car vs)))]
                [else (for/fold ([n (car vs)]) ([v (in-list (cdr vs))]) (bounded (op n v)))]))))
(arithmetic! '+ 0 +) (arithmetic! '- 1 -) (arithmetic! '* 0 *)
(arithmetic! 'max 1 max) (arithmetic! 'min 1 min)
(arithmetic! '/ 1 (case-lambda [(a) (divide / 1 a)] [(a b) (divide / a b)]))
(define (divide op a b) (if (and (zero? b) (exact? b)) (fail "nothing can be divided by 0") (op a b)))

(define (comparison! name op ok? what)
  (add! name 1 #f (lambda vs (for ([v (in-list vs)]) (check name ok? v what)) (or (null? (cdr vs)) (apply op vs)))))
(for ([p (list (cons '= =) (cons '< <) (cons '> >) (cons '<= <=) (cons '>= >=))]) (comparison! (car p) (cdr p) real? "a number"))
(for ([p (list (cons 'string=? string=?) (cons 'string<? string<?))]) (comparison! (car p) (cdr p) string? "a text"))

(define (numeric! name op [ok? real?] [what "a number"]) (add! name 1 1 (lambda (v) (check name ok? v what) (bounded (op v)))))
(numeric! 'abs abs)
(for ([p (list (cons 'round round) (cons 'floor floor) (cons 'ceiling ceiling) (cons 'truncate truncate))])
  (numeric! (car p) (lambda (v) (inexact->exact ((cdr p) v))) ordinary? "a number that is not infinite"))
(numeric! 'sqrt sqrt (lambda (v) (and (real? v) (>= v 0))) "a number from 0")
(numeric! 'exact->inexact exact->inexact)
(for ([p (list (cons 'quotient quotient) (cons 'remainder remainder) (cons 'modulo modulo))])
  (add! (car p) 2 2 (lambda (a b) (check (car p) exact-integer? a "a whole number") (check (car p) exact-integer? b "a whole number") (divide (cdr p) a b))))
(add! 'expt 2 2 (lambda (a b)
                  (check 'expt real? a "a number") (check 'expt real? b "a number")
                  (define n (if (and (exact? a) (exact-integer? b))
                                (begin (when (> (* (max 1 (bits a)) (abs b)) most-bits) (fail "the number is too large"))
                                       (if (and (zero? a) (negative? b)) (fail "nothing can be divided by 0") (expt a b)))
                                (expt (exact->inexact a) (exact->inexact b))))
                  (if (real? n) n (fail "expt: there is no such number"))))
(add! 'random 1 1 (lambda (n) (check 'random (lambda (v) (and (exact-integer? v) (<= 1 v 4294967087))) n "a whole number from 1") (random n)))

(define (predicate! name ok?) (add! name 1 1 (lambda (v) (and (ok? v) #t))))
(predicate! 'number? number?) (predicate! 'string? string?) (predicate! 'symbol? symbol?) (predicate! 'boolean? boolean?) (predicate! 'list? list?)
(predicate! 'null? null?) (predicate! 'empty? null?) (predicate! 'pair? pair?) (predicate! 'void? void?) (predicate! 'integer? integer?)
(predicate! 'procedure? (lambda (v) (or (procedure*? v) (command? v))))
(numeric! 'zero? zero?) (numeric! 'even? even? exact-integer? "a whole number") (numeric! 'odd? odd? exact-integer? "a whole number")
(numeric! 'positive? positive?) (numeric! 'negative? negative?)

;; Things are the same when the application's values are; the rest by what it holds. Its cost is that of the shorter one, and a break gets in
(define (same? a b)
  (cond [(and (pair? a) (pair? b)) (and (same? (car a) (car b)) (same? (cdr a) (cdr b)))]
        [(and (thing? a) (thing? b)) (eq? (thing-value a) (thing-value b))]
        [(or (thing? a) (thing? b) (pair? a) (pair? b)) #f]
        [else (equal? a b)]))
(add! 'equal? 2 2 same?)
(add! 'eq? 2 2 same?)
(add! 'not 1 1 not)
(add! 'void 0 #f void)

;; lists
(define (list! name at-least at-most run) (add! name at-least at-most run))
(define (check-list who v) (check who list? v "a list"))
(define (check-some who v) (check who pair? v "a list with something in it"))
(add! 'list 0 #f list)
(add! 'cons 2 2 (lambda (a l) (check-list 'cons l) (cons a l)))
(for ([name '(car first)]) (add! name 1 1 (lambda (l) (check-some name l) (car l))))
(for ([name '(cdr rest)]) (add! name 1 1 (lambda (l) (check-some name l) (cdr l))))
(add! 'second 1 1 (lambda (l) (list-item 'second l 1)))
(add! 'third 1 1 (lambda (l) (list-item 'third l 2)))
(add! 'last 1 1 (lambda (l) (check-some 'last l) (last l)))
(add! 'length 1 1 (lambda (l) (check-list 'length l) (length l)))
(add! 'reverse 1 1 (lambda (l) (check-list 'reverse l) (reverse l)))
(add! 'append 0 #f (lambda ls (for ([l (in-list ls)]) (check-list 'append l)) (apply append ls)))
(define (list-item who l n)
  (check-list who l) (check who whole? n "a whole number from 0")
  (if (< n (length l)) (list-ref l n) (fail "~a: the list has ~a" who (length l))))
(add! 'list-ref 2 2 (lambda (l n) (list-item 'list-ref l n)))
(for ([p (list (cons 'take take) (cons 'drop drop))])
  (add! (car p) 2 2 (lambda (l n) (check-list (car p) l) (check (car p) whole? n "a whole number from 0")
                      (if (<= n (length l)) ((cdr p) l n) (fail "~a: the list has ~a" (car p) (length l))))))
(add! 'member 2 2 (lambda (v l) (check-list 'member l) (let loop ([l l]) (cond [(null? l) #f] [(same? v (car l)) l] [else (loop (cdr l))]))))
(add! 'range 1 3 (case-lambda [(end) (range* 0 end 1)] [(start end) (range* start end 1)] [(start end step) (range* start end step)]))
(define (range* start end step)
  (for ([v (in-list (list start end step))]) (check 'range ordinary? v "a number"))
  (when (zero? step) (fail "range: the step is 0"))
  (when (> (/ (- end start) step) most-elements) (fail "range: that is more than ~a" most-elements))
  (range start end step))

;; texts
(define (check-text who v) (check who string? v "a text"))
(define (joined strings)
  (short-enough (for/sum ([s (in-list strings)]) (string-length s)))
  (string->immutable-string (string-append* strings)))
(define (text! name at-least at-most run)
  (add! name at-least at-most (lambda (s . more) (check-text name s) (let ([v (apply run s more)]) (if (string? v) (string->immutable-string v) v)))))
(add! 'string-append 0 #f (lambda vs (for ([v (in-list vs)]) (check-text 'string-append v)) (joined vs)))
(add! 'text 0 #f (lambda vs (joined (for/list ([v (in-list vs)]) (if (string? v) v (value->text v))))))
(text! 'string-length 1 1 string-length)
(text! 'string-upcase 1 1 string-upcase) (text! 'string-downcase 1 1 string-downcase)
(text! 'string-trim 1 1 (lambda (s) (string-trim s)))
(text! 'string->number 1 1 number-in)
(add! 'number->string 1 1 (lambda (n) (check 'number->string real? n "a number") (string->immutable-string (number->text n))))
(add! 'symbol->string 1 1 (lambda (v) (check 'symbol->string symbol? v "a symbol") (string->immutable-string (symbol->string v))))
(text! 'substring 2 3 (lambda (s from [to (string-length s)])
                        (check 'substring whole? from "a whole number from 0") (check 'substring whole? to "a whole number from 0")
                        (unless (<= from to (string-length s)) (fail "substring: the text has ~a characters" (string-length s)))
                        (substring s from to)))
(for ([p (list (cons 'string-contains? string-contains?) (cons 'string-prefix? string-prefix?) (cons 'string-suffix? string-suffix?))])
  (text! (car p) 2 2 (lambda (s part) (check-text (car p) part) (bounded-search s part) ((cdr p) s part))))
;; Looking for a long part in a long text takes their product, in one step
(define (bounded-search s part)
  (when (> (* (string-length s) (min (string-length part) 1000)) (* 100 most-characters)) (fail "the text to look for is too long")))
(text! 'string-split 1 2 (case-lambda [(s) (split s #px"\\s+")]
                                      [(s by) (check-text 'string-split by) (when (string=? by "") (fail "string-split: the text to split at is empty")) (bounded-search s by)
                                              (split s (regexp (regexp-quote by)))]))
(define (split s by) (for/list ([p (in-list (regexp-split by s))] #:unless (string=? p "")) (string->immutable-string p)))
(add! 'string-join 1 2 (lambda (l [by " "])
                         (check-list 'string-join l) (check-text 'string-join by)
                         (for ([v (in-list l)]) (check-text 'string-join v))
                         (short-enough (+ (* (length l) (string-length by)) (for/sum ([s (in-list l)]) (string-length s))))
                         (string->immutable-string (string-join l by))))
(text! 'string-replace 3 3 (lambda (s from to)
                             (check-text 'string-replace from) (check-text 'string-replace to)
                             (when (string=? from "") (fail "string-replace: the text to replace is empty"))
                             (bounded-search s from)
                             (define pieces (regexp-split (regexp (regexp-quote from)) s))
                             (short-enough (+ (string-length s) (* (sub1 (length pieces)) (string-length to))))
                             (string-join pieces to)))

;; ---- evaluating -----------------------------------------------------------------------------------

;; An expression is first made into a procedure of a frame, so that names are looked up once and a loop costs little. A frame: the
;; values of the names bound around the expression, innermost first, each in a box; names: the same as a list of symbols.
(struct world ([names #:mutable] commands))      ; names: a mutable table, symbol -> box; #f while a script has it
;; What a run has: the names are not in it, because Racket does not count what a parameter holds for its thread's custodian
(struct context (commands call say))
(define current-context (make-parameter #f))
(define nothing-yet (string->uninterned-symbol "nothing-yet"))

(define (make-world commands)
  (define seen (make-hasheq))
  (for ([c (in-list commands)])
    (define name (command-name c))
    (when (reserved-name? name) (raise-arguments-error 'make-world "a word of the language cannot be a command" "name" name))
    (when (hash-has-key? seen name) (raise-arguments-error 'make-world "two commands have the same name" "name" name))
    (hash-set! seen name #t))
  (world (command-names commands) commands))
(define (command-names commands)
  (define names (make-hasheq))
  (for ([c (in-list commands)]) (hash-set! names (command-name c) (box c)))
  names)

(define (run-script w es call say)
  ;; While it runs, its thread alone has the names, so that all they hold counts for the memory that the thread's custodian may have: held here too,
  ;; it would be the application's. A run that is killed never gives them back, and the next one starts with the commands.
  (define own (world (or (world-names w) (command-names (world-commands w))) (world-commands w)))
  (set-world-names! w #f)
  (define (give-back!) (set-world-names! w (world-names own)))
  (with-handlers ([(lambda (e) #t) (lambda (e) (give-back!) (raise e))])
    (begin0
      (parameterize ([current-context (context (world-commands w) call say)])
        (for/fold ([last (void)]) ([e (in-list es)])
          ((compile-form e '() own #t) '())))
      (give-back!))))

(define forms (make-hasheq))
(define (reserved-name? s) (hash-has-key? forms s))
(define-syntax-rule (define-form (name e names w) body ...) (hash-set! forms 'name (lambda (e names w) body ...)))
(define (shaped? e at-least [at-most at-least]) (and (list? e) (<= at-least (sub1 (length e)) (or at-most (length e)))))
(define (misused e how) (fail "~a is written ~a" (car e) how))

(define (compile e names w)
  (cond
    [(symbol? e) (compile-name e names w)]
    [(pair? e)
     (define form (and (symbol? (car e)) (not (memq (car e) names)) (hash-ref forms (car e) #f)))
     (if form (form e names w) (compile-call e names w))]
    [(null? e) (fail "() calls nothing; an empty list is '()")]
    [else (lambda (frame) e)]))

(define (compile-name s names w)
  (when (reserved-name? s) (unless (memq s names) (fail "~a is a word of the language, and has no value" s)))
  (define at (index-of names s eq?))
  (define (known v) (if (eq? v nothing-yet) (fail "~a has no value yet" s) v))
  (cond
    [at (lambda (frame) (known (unbox (list-ref frame at))))]
    [else
     (define table (world-names w))
     (define builtin (hash-ref builtins s #f))
     (lambda (_frame)
       (define b (hash-ref table s #f))
       (cond [b (known (unbox b))] [builtin] [else (fail "there is no ~a; (help) lists the commands" s)]))]))

(define (compile-call e names w)
  (define operator (compile (car e) names w))
  (define operands (map (lambda (a) (compile a names w)) (cdr e)))
  (lambda (frame)
    (define f (operator frame))
    (define vs (let loop ([os operands]) (if (null? os) '() (let ([v ((car os) frame)]) (cons v (loop (cdr os)))))))
    (call-value f vs)))

(define (call-value f vs)
  (cond
    [(procedure*? f)
     (define n (length vs))
     (unless (and (>= n (procedure*-at-least f)) (or (not (procedure*-at-most f)) (<= n (procedure*-at-most f))))
       (fail "~a takes ~a, and got ~a" (procedure*-name f) (how-many (procedure*-at-least f) (procedure*-at-most f)) n))
     (apply (procedure*-run f) vs)]
    [(command? f)
     (define n (length vs))
     (unless (procedure-arity-includes? (command-proc f) n)
       (fail "~a is called ~a" (command-name f) (command-usage f)))
     (define arguments (map outward vs))
     (inward ((context-call (current-context)) f arguments))]
    [else (fail "~a is ~a and cannot be called" (shorten (value->text f) 60) (kind f))]))
(define (how-many least most)
  (cond [(not most) (format "at least ~a arguments" least)] [(= least most) (format "~a argument~a" least (if (= least 1) "" "s"))] [else (format "~a to ~a arguments" least most)]))
(define (command-usage c) (string-append "(" (string-join (cons (symbol->string (command-name c)) (command-arguments c)) " ") ")"))

(define (true? v) (not (eq? v #f)))

;; A body: definitions in it are its own. Each name defined anywhere in it is there from its start, with no value yet
(define (compile-body es names w who)
  (when (null? es) (fail "~a: there is nothing in it" who))
  (define defined (remove-duplicates (append-map defined-by es) eq?))
  (define inner (append defined names))
  (define steps (map (lambda (e) (compile-form e inner w #f)) es))
  (define n (length defined))
  (lambda (frame)
    (define f (if (zero? n) frame (append (for/list ([_ (in-range n)]) (box nothing-yet)) frame)))
    (run-steps steps f)))
(define (run-steps steps f)
  (cond [(null? (cdr steps)) ((car steps) f)]
        [else ((car steps) f) (run-steps (cdr steps) f)]))
(define (defined-by e)
  (cond [(and (pair? e) (eq? (car e) 'define) (list? e) (pair? (cdr e)))
         (define what (cadr e))
         (define name (if (pair? what) (car what) what))
         (if (symbol? name) (list name) '())]
        [else '()]))

;; An expression or a definition. top?: at the prompt, where a definition is the world's
(define (compile-form e names w top?)
  (cond
    [(and (pair? e) (eq? (car e) 'define) (not (memq 'define names)))
     (define how "(define name value) or (define (name argument ...) body ...)")
     (unless (shaped? e 2 #f) (misused e how))
     (define what (cadr e))
     (define-values (name value)
       (cond [(symbol? what) (unless (shaped? e 2) (misused e how)) (values what (compile (caddr e) names w))]
             [(and (pair? what) (symbol? (car what))) (values (car what) (compile-lambda (car what) (cdr what) (cddr e) names w))]
             [else (misused e how)]))
     (when (reserved-name? name) (fail "~a is a word of the language" name))
     (define at (and (not top?) (index-of names name eq?)))
     (lambda (frame)
       (define v (value frame))
       (if at (set-box! (list-ref frame at) v) (hash-set! (world-names w) name (box v)))
       (void))]
    [else (compile e names w)]))

(define (compile-lambda name arguments body names w)
  (unless (and (andmap symbol? arguments) (not (check-duplicates arguments eq?))) (fail "~a: the arguments are names, each once" name))
  (define run (compile-body body (append arguments names) w name))
  (define n (length arguments))
  (lambda (frame) (procedure* name n n (lambda vs (run (append (map box vs) frame))))))

(define-form (define e names w) (fail "a definition stands at the prompt or directly in a body"))
(define-form (lambda e names w)
  (unless (and (shaped? e 2 #f) (list? (cadr e))) (misused e "(lambda (argument ...) body ...)"))
  (compile-lambda 'lambda (cadr e) (cddr e) names w))
(define-form (quote e names w)
  (unless (shaped? e 1) (misused e "'value"))
  (define v (cadr e))
  (lambda (_) v))
(define-form (if e names w)
  (unless (shaped? e 3) (misused e "(if test then else)"))
  (define-values (test then else) (apply values (map (lambda (e) (compile e names w)) (cdr e))))
  (lambda (frame) (if (true? (test frame)) (then frame) (else frame))))
(define (when-form e names w wanted)
  (unless (shaped? e 2 #f) (misused e (format "(~a test body ...)" (car e))))
  (define test (compile (cadr e) names w))
  (define body (compile-body (cddr e) names w (car e)))
  (lambda (frame) (if (eq? (true? (test frame)) wanted) (body frame) (void))))
(define-form (when e names w) (when-form e names w #t))
(define-form (unless e names w) (when-form e names w #f))
(define-form (cond e names w)
  (define clauses
    (for/list ([c (in-list (cdr e))])
      (unless (and (list? c) (pair? c) (pair? (cdr c))) (misused e "(cond [test body ...] ... [else body ...])"))
      (cons (if (eq? (car c) 'else) (lambda (_) #t) (compile (car c) names w)) (compile-body (cdr c) names w 'cond))))
  (lambda (frame)
    (let loop ([cs clauses]) (cond [(null? cs) (void)] [(true? ((caar cs) frame)) ((cdar cs) frame)] [else (loop (cdr cs))]))))
(define-form (else e names w) (fail "else stands last in a cond"))
(define-form (begin e names w)
  (when (null? (cdr e)) (misused e "(begin expression ...)"))
  (define steps (map (lambda (e) (compile e names w)) (cdr e)))
  (lambda (frame) (run-steps steps frame)))
(define-form (and e names w)
  (define steps (map (lambda (e) (compile e names w)) (cdr e)))
  (lambda (frame) (if (null? steps) #t (let loop ([s steps]) (cond [(null? (cdr s)) ((car s) frame)] [(true? ((car s) frame)) (loop (cdr s))] [else #f])))))
(define-form (or e names w)
  (define steps (map (lambda (e) (compile e names w)) (cdr e)))
  (lambda (frame) (if (null? steps) #f (let loop ([s steps]) (if (null? (cdr s)) ((car s) frame) (let ([v ((car s) frame)]) (if (true? v) v (loop (cdr s)))))))))
(define-form (set! e names w)
  (unless (and (shaped? e 2) (symbol? (cadr e))) (misused e "(set! name value)"))
  (define name (cadr e))
  (define at (index-of names name eq?))
  (define value (compile (caddr e) names w))
  (lambda (frame)
    (define b (if at (list-ref frame at) (hash-ref (world-names w) name (lambda () (fail "there is no ~a to set; define it first" name)))))
    (when (command? (unbox b)) (fail "~a is a command" name))
    (set-box! b (value frame))
    (void)))

(define (bindings e bs)
  (unless (and (list? bs) (andmap (lambda (b) (and (list? b) (= (length b) 2) (symbol? (car b)))) bs)) (misused e (format "(~a ([name value] ...) body ...)" (car e))))
  bs)
(define-form (let e names w)
  (unless (shaped? e 2 #f) (misused e "(let ([name value] ...) body ...)"))
  (cond
    [(and (symbol? (cadr e)) (shaped? e 3 #f))      ; a named let: a loop
     (define name (cadr e))
     (define bs (bindings e (caddr e)))
     (define values* (map (lambda (b) (compile (cadr b) names w)) bs))
     (define make (compile-lambda name (map car bs) (cdddr e) (cons name names) w))
     (lambda (frame)
       (define b (box nothing-yet))
       (define f (make (cons b frame)))
       (set-box! b f)
       (call-value f (map (lambda (v) (v frame)) values*)))]
    [else
     (define bs (bindings e (cadr e)))
     (when (check-duplicates (map car bs) eq?) (fail "let: each name once"))
     (define values* (map (lambda (b) (compile (cadr b) names w)) bs))
     (define body (compile-body (cddr e) (append (map car bs) names) w 'let))
     (lambda (frame) (body (append (map (lambda (v) (box (v frame))) values*) frame)))]))
(define-form (let* e names w)
  (unless (shaped? e 2 #f) (misused e "(let* ([name value] ...) body ...)"))
  (define bs (bindings e (cadr e)))
  (compile (if (or (null? bs) (null? (cdr bs))) `(let ,bs ,@(cddr e)) `(let (,(car bs)) (let* ,(cdr bs) ,@(cddr e)))) names w))
;; (for ([x list]) body ...) and (for/list ([x list]) body ...)
(define (for-form e names w keep?)
  (define how (format "(~a ([name list]) body ...)" (car e)))
  (unless (and (shaped? e 2 #f) (list? (cadr e)) (= (length (cadr e)) 1)) (misused e how))
  (define b (car (cadr e)))
  (unless (and (list? b) (= (length b) 2) (symbol? (car b))) (misused e how))
  (define over (compile (cadr b) names w))
  (define body (compile-body (cddr e) (cons (car b) names) w (car e)))
  (define who (car e))
  (lambda (frame)
    (define l (over frame))
    (check-list who l)
    (define (one v) (body (cons (box v) frame)))
    (if keep? (each one l) (let loop ([l l]) (unless (null? l) (one (car l)) (loop (cdr l)))))))
(define (each f l) (let loop ([l l] [done '()]) (if (null? l) (reverse done) (loop (cdr l) (cons (f (car l)) done)))))
(define-form (for e names w) (for-form e names w #f))
(define-form (for/list e names w) (for-form e names w #t))

;; those that call a procedure
(define (check-procedure who f) (check who (lambda (v) (or (procedure*? v) (command? v))) f "a procedure"))
(add! 'map 2 2 (lambda (f l) (check-procedure 'map f) (check-list 'map l) (each (lambda (v) (call-value f (list v))) l)))
(add! 'for-each 2 2 (lambda (f l) (check-procedure 'for-each f) (check-list 'for-each l) (let loop ([l l]) (unless (null? l) (call-value f (list (car l))) (loop (cdr l))))))
(add! 'filter 2 2 (lambda (f l)
                    (check-procedure 'filter f) (check-list 'filter l)
                    (let loop ([l l] [kept '()]) (if (null? l) (reverse kept) (loop (cdr l) (if (true? (call-value f (list (car l)))) (cons (car l) kept) kept))))))
(add! 'foldl 3 3 (lambda (f start l) (check-procedure 'foldl f) (check-list 'foldl l) (let loop ([v start] [l l]) (if (null? l) v (loop (call-value f (list (car l) v)) (cdr l))))))
(add! 'apply 2 2 (lambda (f l) (check-procedure 'apply f) (check-list 'apply l) (call-value f l)))
(add! 'sort 2 2 (lambda (l less?)
                  (check-list 'sort l) (check-procedure 'sort less?)
                  (sort l (lambda (a b) (true? (call-value less? (list a b)))))))

(define (say s) ((context-say (current-context)) s))
(add! 'display 1 #f (lambda vs (for ([v (in-list vs)]) (say (if (string? v) v (value->text v)))) (void)))
(add! 'displayln 0 #f (lambda vs (for ([v (in-list vs)]) (say (if (string? v) v (value->text v)))) (say "\n") (void)))
(add! 'error 1 #f (lambda vs (fail "~a" (string-join (map (lambda (v) (if (string? v) v (value->text v))) vs) " "))))
(add! 'help 0 1
      (lambda ([about #f])
        (define commands (context-commands (current-context)))
        (define (line c) (string-append "  " (command-usage c) (if (string=? (command-help c) "") "" (string-append "   " (command-help c))) "\n"))
        (cond
          [(not about)
           (say (if (null? commands) "There are no commands.\n" (string-append "The commands:\n" (string-append* (map line commands)))))
           (say (format "Besides: ~a, define, lambda, let, if, cond, when, unless, and, or, begin, set!, for, for/list\n" (string-join (map symbol->string (builtin-names)) ", ")))]
          [(command? about) (say (line about))]
          [(procedure*? about) (say (format "  ~a takes ~a\n" (procedure*-name about) (how-many (procedure*-at-least about) (procedure*-at-most about))))]
          [else (say "That is no command.\n")])
        (void)))
