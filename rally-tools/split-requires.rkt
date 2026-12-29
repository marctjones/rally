#lang racket/base
;; Rally 0.42: `rally` gives up names to narrower public modules (rally #472). This puts a program's requires right.
;;
;;   racket split-requires.rkt [--dry-run] [--table moved-names.rktd] FILE-OR-FOLDER ...
;;
;; It changes only requires of `rally`, written as rally, rally/main or a path that ends in rally/main.rkt. A name in an only-in moves
;; to an only-in of its new module. Beside a require of the whole module, or an except-in, it writes an only-in for each new module of
;; which the program uses a name; that is decided by the words of the program, so a name of its own that is the same is taken too,
;; and the compiler says so. A prefix-in, a rename-in or a combine-in that would lose a name is left for a person, and named.
;; Everything else in the file stays as it is. Running it twice changes nothing more.
(require racket/cmdline racket/file racket/list racket/match racket/path racket/runtime-path racket/set racket/string)
(provide split-text)

(define-runtime-path default-table "moved-names.rktd")

;; text, name -> new module, name -> what to write instead  =>  the text, what was done, what a person has to look at
(define (split-text text moved gone)
  (define in (open-input-string text))
  (port-count-lines! in)
  (define forms (parameterize ([read-accept-reader #t] [read-accept-lang #t]) (read-syntax 'program in)))
  (define edits '())      ; (start end new)
  (define done '())
  (define look '())
  (define (edit! start end new) (set! edits (cons (list start end new) edits)))
  (define (start-of stx) (sub1 (syntax-position stx)))
  (define (end-of stx) (+ (start-of stx) (syntax-span stx)))
  (define (line-of stx) (syntax-line stx))

  (define words (mutable-seteq))
  (let walk ([v (syntax->datum forms)])
    (cond [(symbol? v) (set-add! words v)]
          [(pair? v) (walk (car v)) (walk (cdr v))]
          [(vector? v) (for ([x (in-vector v)]) (walk x))]
          [(hash? v) (for ([(k x) (in-hash v)]) (walk k) (walk x))]
          [(box? v) (walk (unbox v))]))

  ;; the new module's path as the program writes `rally`, or #f when stx is not `rally`
  (define (beside stx)
    (define d (syntax-e stx))
    (cond [(memq d '(rally rally/main)) symbol->string]
          [(and (string? d) (regexp-match #rx"^(.*rally/)main[.]rkt$" d))
           => (lambda (m) (lambda (module) (format "~s" (string-append (cadr m) (substring (symbol->string module) 6) ".rkt"))))]
          [else #f]))

  (define (only-in-of write-path module ids) (format "(only-in ~a ~a)" (write-path module) (string-join ids " ")))
  (define (by-module names+texts)   ; (listof (cons name text)) -> (listof (cons module texts)), modules in the order of their names
    (for/list ([g (in-list (sort (group-by (lambda (p) (hash-ref moved (car p))) names+texts) symbol<? #:key (lambda (g) (hash-ref moved (caar g)))))])
      (cons (hash-ref moved (caar g)) (map cdr g))))
  (define (source-of stx) (substring text (start-of stx) (end-of stx)))
  (define (space-before i) (if (and (positive? i) (char-whitespace? (string-ref text (sub1 i)))) (space-before (sub1 i)) i))

  (define (only-in! spec module-stx ids write-path)
    (define (name-of id) (match (syntax->datum id) [(list from _) from] [n n]))
    (define-values (move keep) (partition (lambda (id) (hash-has-key? moved (name-of id))) ids))
    (unless (null? move)
      (define specs
        (for/list ([g (in-list (by-module (for/list ([id (in-list move)]) (cons (name-of id) (source-of id)))))])
          (set! done (cons (format "~a: ~a" (car g) (string-join (cdr g) " ")) done))
          (only-in-of write-path (car g) (cdr g))))
      (define indent (string-append "\n" (make-string (syntax-column spec) #\space)))
      (define new (string-join specs indent))
      (cond [(null? keep) (edit! (start-of spec) (end-of spec) new)]
            [else (for ([id (in-list move)]) (edit! (space-before (start-of id)) (end-of id) ""))
                  (edit! (end-of spec) (end-of spec) (string-append indent new))])))

  (define (whole! spec except write-path)
    (define used (sort (for/list ([(n _) (in-hash moved)] #:when (and (set-member? words n) (not (memq n except)))) n) symbol<?))
    (define left-out (filter (lambda (n) (hash-has-key? moved n)) except))
    (unless (null? left-out) (set! look (cons (format "line ~a: take ~a out of the except-in" (line-of spec) (string-join (map symbol->string left-out) " ")) look)))
    (define already   ; what an only-in beside it takes by now, so that a second run adds nothing
      (for*/seteq ([l (in-list (only-ins))] [n (in-list l)]) n))
    (define new (filter (lambda (n) (not (set-member? already n))) used))
    (unless (null? new)
      (define indent (string-append "\n" (make-string (syntax-column spec) #\space)))
      (for ([g (in-list (by-module (for/list ([n (in-list new)]) (cons n (symbol->string n)))))])
        (set! done (cons (format "~a: ~a" (car g) (string-join (cdr g) " ")) done))
        (edit! (end-of spec) (end-of spec) (string-append indent (only-in-of write-path (car g) (cdr g))))))
    (for ([(n instead) (in-hash gone)] #:when (and (set-member? words n) (not (memq n except))))
      (set! look (cons (format "~a may be Rally's, which is gone; use ~a" n instead) look))))

  (define (only-ins)   ; the names of every only-in of the program
    (let walk ([d (syntax->datum forms)])
      (cond [(and (pair? d) (eq? (car d) 'only-in) (list? d) (pair? (cdr d))) (list (for/list ([i (in-list (cddr d))]) (if (pair? i) (last i) i)))]
            [(pair? d) (append (walk (car d)) (walk (cdr d)))]
            [else '()])))

  (define (gone! m ids)   ; a name that went, taken from any public module of Rally
    (when (regexp-match? #rx"(^|/)rally(/|$)" (format "~a" (syntax-e m)))
      (for ([id (in-list ids)])
        (define name (match (syntax->datum id) [(list from _) from] [n n]))
        (when (hash-has-key? gone name) (set! look (cons (format "line ~a: ~a is gone; use ~a" (line-of id) name (hash-ref gone name)) look))))))

  (define (spec! stx)
    (match (syntax->list stx)
      [(list (app syntax-e 'only-in) m ids ...) (gone! m ids)] [_ (void)])
    (match (syntax->list stx)
      [(list (app syntax-e 'only-in) m ids ...) #:when (beside m) (only-in! stx m ids (beside m))]
      [(list (app syntax-e 'except-in) m ids ...) #:when (beside m) (whole! stx (map syntax->datum ids) (beside m))]
      [(list (app syntax-e (and form (or 'prefix-in 'rename-in))) rest ...)
       #:when (for/or ([r (in-list rest)]) (let find ([r r]) (or (beside r) (let ([l (syntax->list r)]) (and l (ormap find l))))))
       (set! look (cons (format "line ~a: a ~a of rally, to be looked at by a person" (line-of stx) form) look))]
      [(list (app syntax-e (or 'for-label 'for-syntax 'for-template 'combine-in)) specs ...) (for-each spec! specs)]
      [(list (app syntax-e (or 'for-meta 'only-meta-in)) _ specs ...) (for-each spec! specs)]
      [#f #:when (beside stx) (whole! stx '() (beside stx))]
      [_ (void)]))

  (let walk ([stx forms])
    (define l (and (syntax? stx) (syntax->list stx)))
    (when (pair? l)
      (if (memq (syntax-e (car l)) '(require defmodule)) (for-each spec! (cdr l)) (for-each walk l))))

  ;; last first; of two at one place the one written first goes first
  (define in-order (sort (reverse edits) > #:key car))
  (values (for/fold ([text text]) ([e (in-list in-order)])
            (string-append (substring text 0 (car e)) (caddr e) (substring text (cadr e))))
          (reverse done) (reverse look)))

(module+ main
  (define dry? #f)
  (define table default-table)
  (define places
    (command-line #:once-each [("--dry-run") "say what would change, and write nothing" (set! dry? #t)]
                  [("--table") file "the table of names" (set! table file)]
                  #:args places places))
  (define t (call-with-input-file table read))
  (define moved (for*/hasheq ([m (in-list (cdr (assq 'moved t)))] [n (in-list (cdr m))]) (values n (car m))))
  (define gone (for/hasheq ([g (in-list (cdr (assq 'gone t)))]) (values (car g) (cadr g))))
  (define files
    (append* (for/list ([p (in-list places)])
               (if (directory-exists? p)
                   (find-files (lambda (f) (regexp-match? #rx"[.](rkt|scrbl)$" (path->string f))) p
                               #:skip-filtered-directory? #f)
                   (list (string->path p))))))
  (define changed 0)
  (for ([f (in-list files)])
    (define text (file->string f))
    (when (regexp-match? #rx"rally" text)
      (define-values (new done look)
        (with-handlers ([exn:fail?   ; a broken program, or one in a language that is not installed
                          (lambda (e) (values text '() (if (regexp-match? #rx"rally/main|[( ]rally[) \n]" text)
                                                           (list (format "not read: ~a" (car (string-split (exn-message e) "\n")))) '())))])
          (split-text text moved gone)))
      (unless (and (null? done) (null? look))
        (printf "~a\n" f)
        (for ([d (in-list done)]) (printf "  ~a\n" d))
        (for ([l (in-list look)]) (printf "  LOOK ~a\n" l)))
      (unless (equal? new text)
        (set! changed (add1 changed))
        (unless dry? (display-to-file new f #:exists 'truncate)))))
  (printf "~a of ~a files ~a\n" changed (length files) (if dry? "would change" "changed")))
