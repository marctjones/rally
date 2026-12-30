#lang racket/base
;; A script (rally/scripts) in the small language of the scripting prompt (script.rkt): a definition whose arguments are what the script asks for. It is made
;; from the script's data, and does not load the language, since an application can show a script and have no prompt.
(require racket/list racket/string "../../rally/objects.rkt" "../../rally/scripts.rkt")
(provide script->text words-of-language)

;; What cannot be a name there: rally-tests/rally-script-maker-test.rkt compares it with script.rkt
(define words-of-language '(define lambda quote if when unless cond else begin and or set! let let* for for/list))

(define (script->text s commands)
  (define d (script->data s))
  (define steps (hash-ref d 'steps))
  (define parts (for/hash ([p (in-list (hash-ref d 'parts))]) (values (hash-ref p 'name) p)))
  (define taken (append words-of-language (map command-id commands)))
  (define (free name used) (for/first ([n (in-naturals 1)] #:do [(define t (string->symbol (if (= n 1) name (format "~a-~a" name n))))] #:unless (memq t used)) t))
  (define own (free (symbol->string (script-id s)) taken))
  ;; the names of what is asked for, and then of what a step gave that a later one takes
  (define-values (arguments used)
    (for/fold ([names (hash)] [used (cons own taken)]) ([p (in-list (hash-ref d 'parts))] #:when (hash-ref p 'ask))
      (define n (free (hash-ref p 'name) used))
      (values (hash-set names (hash-ref p 'name) n) (cons n used))))
  (define wanted (for*/hash ([st (in-list steps)] [v (in-hash-values (hash-ref st 'with (hasheq)))] #:when (and (hash? v) (hash-has-key? v 'step))) (values (hash-ref v 'step) #t)))
  (define gave (for/fold ([names (hash)]) ([i (in-list (sort (hash-keys wanted) <))]) (hash-set names i (free (format "made-~a" i) used))))
  ;; a line as (cons code comment), either of which can be empty
  (define (step-line st i)
    (define c (findf (lambda (c) (equal? (symbol->string (command-id c)) (hash-ref st 'command #f))) commands))
    (define title (one-line (hash-ref st 'title (lambda () (hash-ref st 'command "")))))
    (cond
      [(or (not c) (hash-has-key? st 'problem)) (cons "" (format "~a: ~a" title (or (for/first ([p (in-list (script-problems s commands))] #:when (= (car p) i)) (one-line (cdr p))) "")))]
      [else
       (define with (hash-ref st 'with (hasheq)))
       (define said (for/list ([in (in-list (command-inputs c))]) (hash-ref with (command-input-name in) #f)))
       (define given (reverse (dropf (reverse said) not)))
       (define call (format "(~a)" (string-join (cons (symbol->string (command-id c)) (map value-text given)) " ")))
       ;; whose key says little to a person
       (define called (for/list ([v (in-list given)] #:when (and (hash? v) (hash-has-key? v 'part)) [p (in-value (hash-ref parts (hash-ref v 'part)))] #:when (and (hash-has-key? p 'kind) (not (hash-ref p 'ask)) (not (string=? "" (hash-ref p 'shown)))))
                        (one-line (hash-ref p 'shown))))
       (cond [(or (memq #f given) (ormap unwritable? given)) (cons "" (format "this can't be written here: ~a" call))]
             [else (cons (cond [(hash-ref gave (add1 i) #f) => (lambda (n) (format "(define ~a ~a)" n call))] [else call]) (string-join called ", "))])]))
  (define (value-text v)
    (cond [(not (hash? v)) (datum-text v)]
          [(hash-has-key? v 'part) (define p (hash-ref parts (hash-ref v 'part)))
                                   (cond [(hash-ref arguments (hash-ref p 'name) #f) => symbol->string] [else (datum-text (hash-ref p 'value))])]
          [(hash-has-key? v 'step) (symbol->string (hash-ref gave (hash-ref v 'step)))]
          [else (datum-text v)]))
  (define (unwritable? v)
    (cond [(and (hash? v) (hash-has-key? v 'part)) (unwritable? (hash-ref (hash-ref parts (hash-ref v 'part)) 'value))]
          [(and (hash? v) (hash-has-key? v 'symbol)) (not (regexp-match? #px"^[^\\s()\\[\\]\"';#|`,\\\\{}0-9+.-][^\\s()\\[\\]\"';#|`,\\\\{}]*$" (hash-ref v 'symbol)))]
          [(list? v) (ormap unwritable? v)]
          [else #f]))
  (define lines (for/list ([st (in-list steps)] [i (in-naturals)]) (step-line st i)))
  ;; a body is no comment alone, and ends with something that gives a value
  (define body (if (regexp-match? #rx"^[(](?!define )" (car (last lines))) lines (append lines (list (cons "(void)" "")))))
  (define (written l end)
    (string-append "  " (car l) end (if (string=? (cdr l) "") "" (string-append (if (string=? (car l) "") "; " "   ; ") (cdr l)))))
  (string-append "; " (one-line (script-name s)) "\n"
                 (format "(define (~a)\n" (string-join (map symbol->string (cons own (for/list ([p (in-list (hash-ref d 'parts))] #:when (hash-ref p 'ask)) (hash-ref arguments (hash-ref p 'name))))) " "))
                 (string-join (append (map (lambda (l) (written l "")) (drop-right body 1)) (list (written (last body) ")"))) "\n")
                 "\n"))
(define (one-line s) (string-normalize-spaces s))
;; As data in JSON's form to what the prompt reads. A list or a symbol stands behind a quote
(define (datum-text v)
  (define (inner v)
    (cond [(list? v) (format "(~a)" (string-join (map inner v) " "))]
          [(string? v) (string-append "\"" (regexp-replaces v '([#rx"\\\\" "\\\\\\\\"] [#rx"\"" "\\\\\""] [#rx"\n" "\\\\n"] [#rx"\t" "\\\\t"])) "\"")]
          [(boolean? v) (if v "#t" "#f")]
          [(number? v) (number->string v)]
          [(hash-has-key? v 'symbol) (hash-ref v 'symbol)]
          [else (hash-ref v 'number)]))
  (if (or (list? v) (and (hash? v) (hash-has-key? v 'symbol))) (string-append "'" (inner v)) (inner v)))
