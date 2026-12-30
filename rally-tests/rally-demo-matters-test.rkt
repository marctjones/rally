#lang racket/base
;; Matters (rally-demo/apps/matters.rkt), a whole application made by `app`: by a person, by a script, and at a door.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list racket/string "../rally-demo/apps/matters.rkt" "../rally/app.rkt" "../rally/work.rkt" "../rally/documents.rkt" "../rally/main.rkt" "../rally/objects.rkt"
         "../rally/door.rkt" "../rally-kit/scripting.rkt"
         (only-in "../rally/test.rkt" [find found] find-all click! press! type! current-choice-answer current-file-choice run-host-step! window-run-frame!))
(define dir (make-temporary-file "rally-matters-~a" 'directory))
(define f (build-path dir "a.json"))
(define (write-file) (display-to-file "[{\"title\":\"Lease\",\"due\":\"2027-02-01\",\"open\":true},{\"title\":\"Licence\",\"due\":\"2027-01-15\",\"open\":true}]" f #:exists 'truncate))
(define (turns o) (for ([_ 8]) (run-host-step!) (unless (window-closed? (opened-window o)) (window-run-frame! (opened-window o)))))
(define (shown o) (for/list ([m (sort (hash-values (signal-peek (opened-value o))) string<? #:key matter-due)]) (list (matter-title m) (matter-open? m))))
(define (shut! o) (parameterize ([current-choice-answer (lambda (_m bs) (index-of bs "Don\u2019t Save"))]) (window-request-close! (opened-window o)) (turns o)))
(define (steps o) (map (lambda (s) (cons (work-step-label s) (work-step-author s))) (work-steps (signal-peek (opened-work o)))))

(test-case "from the menu bar on the chosen row, and back by its key"
  (write-file)
  (define o (app-open matters f)) (define w (opened-window o)) (turns o)
  (click! (found w #:role 'list-item #:name "Licence")) (turns o)
  (click! (found w #:role 'menu-item #:name "Commands")) (turns o)
  (click! (found (found w #:role 'menu) #:name "Close Matter")) (turns o)
  (check-equal? (shown o) '(("Licence" #f) ("Lease" #t)))
  (press! w '(meta #\z)) (turns o)
  (check-equal? (shown o) '(("Licence" #t) ("Lease" #t)))
  (shut! o))

(test-case "a script does it in the window in front, and the person takes it back"
  (write-file)
  (define o (app-open matters f)) (turns o)
  (define (front) (car (app-opened matters)))
  (define sc (make-scripting "Matters" (opened-commands o) (lambda () (list (opened-window (front)))) #:place front #:on? #t))
  (check-true (scripting-run! sc "(close 2) (new \"Will\" \"2027-03-01\")"))
  (for ([_ 400] #:unless (= 2 (length (steps o)))) (run-host-step! #:timeout 0.01))
  (check-equal? (shown o) '(("Licence" #f) ("Lease" #t) ("Will" #t)))
  (check-equal? (map car (steps o)) '("New Matter" "Close Matter"))
  (check-true (andmap (lambda (s) (author? (cdr s))) (steps o)))
  (press! (opened-window o) '(meta #\z)) (press! (opened-window o) '(meta #\z)) (turns o)
  (check-equal? (shown o) '(("Licence" #t) ("Lease" #t)))
  (shut! o))

(test-case "a door offers the same commands"
  (define o (app-open matters)) (turns o)
  (for ([c (opened-commands o)]) (check-true (door-operation? (door-operation (command-door-tool c #:kind 'act) c #:place (lambda () o)))))
  (shut! o))

(test-case "a file that is not one of matters is refused, and what is saved is read again"
  (display-to-file "[1]" f #:exists 'truncate)
  (define said #f)
  (define o (parameterize ([current-choice-answer (lambda (m bs) (set! said m) 0)]) (let ([o (app-open matters f)]) (turns o) o)))
  (check-regexp-match #rx"cannot be opened" said)
  (check-equal? (shown o) '())
  (define new (car (opened-commands o)))
  (command-run-with new o (hash 'title "Will" 'due "2027-03-01"))
  (define g (build-path dir "b.json"))
  (parameterize ([current-file-choice (lambda _ (list (path->string g)))]) (document-save-as! (opened-document o)) (turns o))
  (shut! o)
  (define again (app-open matters g))
  (check-equal? (shown again) '(("Will" #t)))
  (check-false (string-contains? (file->string g) "New Matter"))
  (shut! again))
