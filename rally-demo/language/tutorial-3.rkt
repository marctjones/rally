#lang rally
;; The third: a part for a task, and an element for each of them
(struct task (id title) #:transparent)
(state tasks '())
(state typed "")
(derived title (string-trim typed))
(derived has-text? (not (string=? title "")))

(define (add!)
  (when has-text?
    (set! tasks (append tasks (list (task (gensym) title))))
    (set! typed "")))
(define (remove! t) (set! tasks (remq t tasks)))

(part (task-row title #:on-remove on-remove)
  (state done? #f)
  (row #:gap 8 #:align 'center
    (checkbox title #:grow 1 #:checked? done?)
    (when done?
      (button "Remove" #:name (format "Remove ~a" title) #:action on-remove))))

(window "Tasks" #:width 360 #:height 260
  (column #:padding 12 #:gap 8
    (row #:gap 8
      (text-field typed #:grow 1 #:name "New task" #:on-enter (lambda (_) (add!)))
      (button "Add" #:enabled? has-text? #:action add!))
    (each ([t tasks]) #:key (task-id t) #:gap 4
      (task-row (task-title t) #:on-remove (lambda () (remove! t))))
    (text (if (empty? tasks) "Nothing to do" (format "Tasks: ~a" (length tasks))))))
