#lang racket/base
;; Where a program called a constructor (layer 0; rally #667), for what an error says. The call is marked while it runs
;; (base/option-names.rkt), and an element keeps the mark that it was made under. Rally's own calls have none, so the nearest is the program's.
;;
;;   (at-site line column e)     e, under the mark of this place in the module
;;   (site-now)                  the innermost mark of the calls going on, or #f
;;   (site->srcloc s)            line and column of the module's source
;;   (site->string s)            file:line:column, the file as from the current directory when it is below that
;;   (placed raising)            evaluates raising, and what it raises for a wrong argument says at its end where the innermost mark is
;;   (placed-at label s raising)     the same of site s, or #f, after label
;;
;; The language (../language/syntax.rkt) marks each expression that follows state in the same way, with a mark of its own: what such a one raises was
;; called by Rally, and nothing else tells where in the program it is.
;;   (followed-at-site line column e)    e, under that mark
;;   (with-place v)              v, an exception, whose message says at its end in which such expression it was raised; or v itself, where there was none, where
;;                               it says so already, and for a type of the program's own that Racket can't make another of
;;   (untold-place v text)       the same place as a string, or #f, also where text has it
(provide at-site site-now site->srcloc site->string placed placed-at followed-at-site with-place untold-place)

(define site-key (make-continuation-mark-key 'site))
;; A site is (cons variable-reference (cons line column)): the source's name is looked up only when somebody asks.
(define-syntax-rule (at-site line column e)
  (with-continuation-mark site-key (cons (#%variable-reference) '(line . column)) e))
(define (site-now) (continuation-mark-set-first #f site-key #f))

(define (site->srcloc s)
  (define source (variable-reference->module-source (car s)))
  (srcloc (if (pair? source) (car source) source) (cadr s) (cddr s) #f #f))
(define (site->string s)
  (define source (srcloc-source (site->srcloc s)))
  (define file (if (path? source) (path->string source) (format "~a" source)))
  (define here (path->string (path->directory-path (current-directory))))
  (define n (string-length here))
  (define below? (and (< n (string-length file)) (string=? here (substring file 0 n))))
  (format "~a:~a:~a" (if below? (substring file n) file) (cadr s) (cddr s)))

(define-syntax-rule (placed raising) (placed-at "called at" (site-now) raising))
(define-syntax-rule (placed-at label s raising) (raise-placed label s (with-handlers ([exn:fail:contract? values]) raising)))
(define (raise-placed label s e)
  (raise (if s
             (struct-copy exn:fail:contract e [message #:parent exn (format "~a\n  ~a: ~a" (exn-message e) label (site->string s))])
             e)))

(define followed-key (make-continuation-mark-key 'followed))
(define-syntax-rule (followed-at-site line column e)
  (with-continuation-mark followed-key (cons (#%variable-reference) '(line . column)) e))
(define (untold-place v text)
  (define s (and (exn? v) (continuation-mark-set-first (exn-continuation-marks v) followed-key #f)))
  (define place (and s (site->string s)))
  (and place (not (regexp-match? (regexp-quote place) text)) place))
(define (with-place v)
  (define place (and (exn:fail? v) (untold-place v (exn-message v))))
  (define-values (type hidden?) (if place (struct-info v) (values #f #t)))
  (define fields (if hidden? '() (cdr (vector->list (struct->vector v)))))
  (if (or hidden? (memq '... fields))
      v
      (with-handlers ([exn:fail? (lambda (_) v)])       ; a guard of the type may refuse it
        (apply (struct-type-make-constructor type) (format "~a\n  in the expression at: ~a" (exn-message v) place) (cdr fields)))))

(module+ test
  (require rackunit)
  (check-false (site-now))
  (define s (at-site 12 3 (car (list (site-now)))))
  (check-equal? (cons (srcloc-line (site->srcloc s)) (srcloc-column (site->srcloc s))) '(12 . 3))
  (check-regexp-match #rx"site.rkt:12:3$" (site->string s))
  (check-exn #rx"boom.*called at: .*site.rkt:4:5$"
             (lambda () (at-site 4 5 (values (placed (raise-arguments-error 'boom "no"))))))
  (define (raised thunk) (with-handlers ([void values]) (followed-at-site 7 2 (values (thunk)))))
  (struct own exn:fail (more))
  (struct shown-own exn:fail (more) #:transparent)
  (check-regexp-match #rx"^car: contract.*in the expression at: .*site.rkt:7:2$" (exn-message (with-place (raised (lambda () (car 1))))))
  (check-true (exn:fail:contract:divide-by-zero? (with-place (raised (lambda () (/ 1 0))))) "it stays what it is")
  (define told (with-place (raised (lambda () (raise (shown-own "no" (current-continuation-marks) 5))))))
  (check-equal? (shown-own-more told) 5)
  (check-eq? (with-place told) told "once is enough")
  (define hidden (raised (lambda () (raise (own "no" (current-continuation-marks) 5)))))
  (check-eq? (with-place hidden) hidden)
  (check-regexp-match #rx"site.rkt:7:2$" (untold-place hidden "no"))
  (check-equal? (with-place 'no-exception) 'no-exception))
