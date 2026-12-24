#lang racket/base
;; The programs of the manual's tutorial (rally-demo/tutorial/), each used on the headless host. The test that the tutorial
;; itself shows, for the last of them, runs here too.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list racket/runtime-path "../rally/private/windows/window.rkt" "../rally/private/entry/test-kit.rkt"
         (prefix-in one: "../rally-demo/tutorial/step-1.rkt") (prefix-in two: "../rally-demo/tutorial/step-2.rkt")
         (prefix-in three: "../rally-demo/tutorial/step-3.rkt") (prefix-in four: "../rally-demo/tutorial/step-4.rkt")
         (prefix-in five: "../rally-demo/tutorial/step-5.rkt")
         (only-in "../rally-demo/tutorial/tasks-test.rkt"))

(define-runtime-path programs "../rally-demo/tutorial")

(define (turns) (for ([_ 8]) (run-host-step!)))
(define (says? w what) (pair? (find-all w #:role 'label #:name what)))
(define (add! w title)
  (type! (find w #:name "New task") title)
  (press! w 'enter))
(define-syntax-rule (with-window (w open) body ...)
  (let ([w (open)])
    (turns)
    (dynamic-wind void (lambda () body ... (void)) (lambda () (window-close! w)))))
(define (row-count w) (length (find-all w #:role 'list-item)))
(define (choose! w menu item)
  (click! (find w #:role 'menu-item #:name menu))
  (click! (find (find w #:role 'menu) #:name item))
  (turns))

(test-case "step 1 says something"
  (with-window (w one:open-tasks) (check-true (says? w "Nothing to do"))))

(test-case "step 2 adds what is typed, and no blank"
  (with-window (w two:open-tasks)
    (add! w "  ")
    (check-true (says? w "Nothing to do"))
    (check-equal? (length (find-all w #:role 'button #:name "Add" #:states '(disabled))) 1)
    (add! w "Buy milk ")
    (check-true (says? w "1 to do, the last: Buy milk"))))

(for ([open (list three:open-tasks four:open-tasks five:open-tasks)] [step '(3 4 5)])
  (test-case (format "step ~a: tasks are added, done, done no more and removed" step)
    (with-window (w open)
      (add! w "Buy milk") (add! w "Buy milk") (add! w "Call Ada")
      (check-equal? (row-count w) 3)
      (check-true (says? w "3 to do"))
      (define milk (lambda () (first (find-all w #:role 'checkbox #:name "Buy milk"))))
      (click! (milk))
      (check-true (says? w "2 to do"))
      (click! (milk))
      (check-true (says? w "3 to do"))
      (click! (find w #:role 'button #:name "Remove Call Ada"))
      (check-equal? (row-count w) 2)
      (check-true (says? w "2 to do")))))

(for ([open (list four:open-tasks five:open-tasks)] [step '(4 5)])
  (test-case (format "step ~a: done tasks are hidden, shown and removed, from the menu and with keys" step)
    (with-window (w open)
      (add! w "Buy milk") (add! w "Call Ada")
      (check-equal? (length (find-all w #:role 'button #:name "Remove Done" #:states '(disabled))) 1)
      (click! (find w #:role 'checkbox #:name "Buy milk"))
      (choose! w "Tasks" "Hide Done")
      (check-equal? (row-count w) 1)
      (press! w '(meta shift #\h)) (turns)
      (check-equal? (row-count w) 2)
      (press! w '(meta shift #\k)) (turns)
      (check-equal? (map (lambda (h) (length (find-all h #:name "Call Ada"))) (find-all w #:role 'list-item)) '(1))
      (check-equal? (row-count w) 1))))

(define (answering answer thunk)
  (parameterize ([current-choice-answer (lambda (message buttons) (index-of buttons answer))]) (thunk) (turns)))
(define (choosing path thunk)
  (parameterize ([current-file-choice (lambda (mode title directory name filters multiple?) (and path (list (path->string path))))]) (thunk) (turns)))

(test-case "step 5 opens and saves a file, and says what is wrong with one"
  (define dir (make-temporary-file "rally-tutorial-~a" 'directory))
  (define file (build-path dir "Tasks.txt"))
  (define other (build-path dir "notes.txt"))
  (display-to-file "- Buy milk\nx Call Ada\n" file)
  (display-to-file "Dear Ada\n" other)
  (with-window (w five:open-tasks)
    (choosing file (lambda () (press! w '(meta #\o))))
    (check-equal? (row-count w) 2)
    (check-true (says? w "1 to do"))
    (click! (find w #:role 'checkbox #:name "Buy milk"))
    (press! w '(meta #\s)) (turns)
    (check-equal? (file->string file) "x Buy milk\nx Call Ada\n")
    ;; a file that holds no tasks changes nothing
    (define told #f)
    (parameterize ([current-choice-answer (lambda (message buttons) (set! told message) 0)])
      (choosing other (lambda () (press! w '(meta #\o)))))
    (check-equal? told "The file cannot be opened.")
    (check-equal? (row-count w) 2))
  (delete-directory/files dir))

(test-case "step 5: closing with changes can be cancelled, also by naming no file"
  (define w (five:open-tasks))
  (add! w "Buy milk")
  (answering "Cancel" (lambda () (headless-close-box! w)))
  (check-false (window-closed? w))
  (answering "Save" (lambda () (choosing #f (lambda () (headless-close-box! w)))))
  (check-false (window-closed? w))
  (answering "Don\u2019t Save" (lambda () (headless-close-box! w)))
  (check-true (window-closed? w)))

;; The manual shows the programs without wrapping their lines (rally/scribblings/program.rkt); a longer one leaves the page.
(test-case "every line fits the manual's page"
  (check-equal? (for*/list ([f (in-list (directory-list programs #:build? #t))] #:when (regexp-match? #rx"[.]rkt$" (path->string f))
                            [(line n) (in-indexed (file->lines f))] #:when (and (> (string-length line) 78) (not (= n 1)))) ; the comment is not shown
                  (list (path->string f) (add1 n)))
                '()))
