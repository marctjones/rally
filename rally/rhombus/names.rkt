#lang racket/base
;; The names of rally as Rhombus writes them: signal-set! is signal_set, dark-theme is dark_theme, and window-closed? is is_window_closed. Of two that
;; would have one name, the one with ! is ..._in_place. The modules beside this one, as grid.rhm, are rally's others, written so.
;; A procedure's options are read here, from the procedure, while Rally compiles this. So a call says before the program runs what is misspelt, an
;; option leaves its ? out, and a list of Rhombus's becomes one of Racket's: ~filters: [["Texts", ["txt"]]].
;; What makes an element, and what follows state, main.rhm defines for rally itself
(require (for-syntax racket/base racket/list "../private/base/option-names.rkt") rally/language (for-syntax (only-in rally/language)) (only-meta-in 1 "../private/language/syntax.rkt"))
(provide provide-renamed)
(define-syntax (provide-renamed stx)
  (syntax-case stx ()
    [(_ from makers? taken ...)
     (let ()
       (define module (syntax->datum #'from))
       (define-values (vars stxs) (begin (dynamic-require module (void)) (module->exports module)))
       (define skip (map syntax-e (syntax->list #'(taken ...))))
       (define (maker? n) (known-constructor? (syntax-local-value (datum->syntax stx n) (lambda () #f))))
       (define names
         (sort (for*/list ([phase (append vars stxs)] #:when (eqv? (car phase) 0) [e (cdr phase)] [n (in-value (car e))]
                           #:unless (or (memq n skip) (and (not (syntax-e #'makers?)) (maker? n))))
                 n)
               symbol<?))
       ;; not what keeps a value for the program, which stays as it was given
       (define (options-of n)
         (and (not (maker? n)) (not (regexp-match? #rx"^(signal|computed|items-|mutable-items|setting)" (symbol->string n)))
              (let ([v (with-handlers ([void (lambda (_) #f)]) (dynamic-require module n))])
                (and (procedure? v)
                     (let-values ([(_ all) (procedure-keywords v)])
                       (and all (for/list ([k all]) (string->symbol (keyword->string k)))))))))
       (define (words n) (regexp-replace* #rx"-" (regexp-replace #rx"^_" (regexp-replace #rx"[?!]$" (regexp-replace* #rx"->" (symbol->string n) "-to-") "") "") "_"))
       (define (renamed n)
         (define w (regexp-replace #rx"^_" (words n) ""))
         (define s (symbol->string n))
         (string->symbol
          (cond [(regexp-match? #rx"[?]$" s) (string-append "is_" w)]
                [(and (regexp-match? #rx"!$" s) (memq (string->symbol (substring s 0 (sub1 (string-length s)))) names)) (string-append w "_in_place")]
                [else w])))
       (define-values (procedures others) (partition options-of names))
       (with-syntax ([((n new) ...) (datum->syntax stx (for/list ([n others]) (list n (renamed n))))]
                     [((p its-new its) ...) (datum->syntax stx (for/list ([n procedures]) (list n (renamed n) (options-of n))))]
                     [(call ...) (generate-temporaries procedures)])
         #'(begin (define-syntax call (following #'p '() 'its)) ...
                  (provide (rename-out [n new] ... [call its-new] ...)))))]))
(provide-renamed rally #f icon action action-with items-filter items-sort open-window items-count items-ref items->list)
(provide-renamed rally/private/language/background #t)
(provide (rename-out [items-count items_count] [items-ref items_ref] [items->list items_to_list] [this-window this_window]))
