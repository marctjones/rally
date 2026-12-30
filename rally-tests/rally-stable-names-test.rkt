#lang racket/base
;; The stable names keep what was promised (rally #699, docs/DESIGN.md 13.2): each takes what it took when it was recorded, and a program of
;; stable names alone still works. A failure here is never put right by changing stable-program.rkt.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list racket/set (only-in "../rally-tools/surface.rkt" read-table stable-names stable-options promise-name promise-options surface public-name)
         "../rally-tools/stable.rkt" "../rally/main.rkt" "../rally/test.rkt" "stable-program.rkt")

(define rule "A stable name may only accept more. If this one does, record it: racket rally-tools/stable.rkt record. If not, the change breaks the promise.")
(test-case "each stable name takes what was promised"
  (define now (stable-signatures))
  (define then (recorded-signatures))
  (check-equal? (map car now) (map car then) "a stable name goes only when Rally's owner says so, and a new one is recorded")
  (for ([was (in-list then)])
    (check-equal? (assq (car was) now) was (format "~a: ~a" (car was) rule))))

;; ---- the program that is never changed --------------------------------------------------------------------------

(define table (read-table))
(define promised (for/hasheq ([p (in-list (stable-names table))]) (values (promise-name p) (append (promise-options p) (stable-options table)))))
(define program
  (call-with-input-file (build-path (collection-path "rally") 'up "rally-tests" "stable-program.rkt")
    (lambda (in) (read-line in) (for/list ([form (in-port read in)]) form))))

(test-case "the program uses nothing of Rally's that is not promised"
  (define-values (publics _problems) (surface table))
  (define all (for/seteq ([p (in-list publics)]) (public-name p)))
  (define used (list->seteq (filter symbol? (flatten (rest program)))))     ; without its requires
  (check-equal? (for/list ([name (in-set used)] #:when (and (set-member? all name) (not (hash-has-key? promised name)))) name) '())
  (check-true (> (count (lambda (name) (hash-has-key? promised name)) (set->list used)) 40) "it says something about the promise")
  (define (forms v) (if (pair? v) (cons v (append (forms (car v)) (forms (cdr v)))) '()))
  (check-equal? (for*/list ([form (in-list (forms (rest program)))] #:when (and (list? form) (hash-has-key? promised (car form)))
                            [k (in-list form)] #:when (keyword? k)
                            #:unless (memq (string->symbol (keyword->string k)) (hash-ref promised (car form))))
                  (list (car form) k))
                '()))

(test-case "the program still works"
  (define w (open-tasks))
  (check-true (window? w))
  (define add (find w #:role 'button #:name "Add"))
  (click! add)
  (check-equal? (items-count tasks) 3 "a button that is off does nothing")
  (click! (find w #:name "New task"))
  (type! w "Archive the file")
  (click! (find w #:name "Weight"))
  (press! w 'down)
  (press! w 'enter)
  (click! add)
  (check-equal? (items-count tasks) 4)
  (check-not-false (find-all w #:name "Archive the file"))
  (click! (find w #:role 'checkbox #:name "Archive the file"))
  (wait-until w (lambda () (pair? (find-all w #:role 'checkbox #:name "Archive the file" #:states '(checked)))))
  (click! (find w #:name "Only what is open"))
  (check-equal? (length (find-all w #:role 'checkbox)) 2 "two are done")
  (click! (find w #:name "Names"))
  (click! (find w #:name "Call the client"))
  (check-true (pair? (find-all w #:name "Call the client")))
  (click! (find w #:name "Look"))
  (click! (find w #:name "dark"))
  (window-close! w)
  (check-true (window-closed? w)))
