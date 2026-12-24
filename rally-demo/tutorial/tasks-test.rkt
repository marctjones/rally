#lang racket/base
;; Tasks, step 6: a test uses the program as a person does, by what is on the screen, in a window without a screen.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/file
         "../../rally/test.rkt" "../../rally/main.rkt"
         "../../rally/test.rkt"
         "step-5.rkt")

(define (add-task! window title)
  (type! (find window #:name "New task") title)
  (click! (find window #:role 'button #:name "Add")))
(define (says? window what)
  (pair? (find-all window #:role 'label #:name what)))
;; An answer to a dialog comes at the loop's next turn.
(define (turns) (for ([_ 5]) (run-host-step!)))

(test-case "a task is added, done and removed"
  (define w (open-tasks))
  (check-true (says? w "Nothing to do"))
  (add-task! w "Buy milk")
  (add-task! w "Call Ada")
  (check-true (says? w "2 to do"))
  (click! (find w #:role 'checkbox #:name "Buy milk"))
  (check-true (says? w "1 to do"))
  (click! (find w #:role 'button #:name "Remove Done"))
  (check-equal? (find-all w #:name "Buy milk") '())
  (window-close! w))

(test-case "closing asks about changes, and Save keeps them"
  (define file (make-temporary-file "tasks-~a.txt"))
  (define w (open-tasks))
  (add-task! w "Buy milk")
  (define (press-save message buttons) 0)      ; the first button
  (define (choose-that . asked) (list (path->string file)))
  (parameterize ([current-choice-answer press-save]
                 [current-file-choice choose-that])
    (headless-close-box! w)
    (turns))
  (check-true (window-closed? w))
  (check-equal? (file->lines file) '("- Buy milk"))
  (delete-file file))
