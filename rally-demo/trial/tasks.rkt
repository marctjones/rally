#lang rally-demo/trial/window
;; The tutorial's step 3
(struct task (id title done?) #:transparent)
(state tasks '())
(state typed "")
(derived has-text? (non-empty-string? (string-trim typed)))

(define (add!)
  (when has-text?
    (set! tasks (append tasks (list (task (gensym) (string-trim typed) #f))))
    (set! typed "")))
(define (set-done! t done?)
  (set! tasks (for/list ([o (in-list tasks)]) (if (eq? (task-id o) (task-id t)) (struct-copy task o [done? done?]) o))))
(define (remove! t)
  (set! tasks (filter (lambda (o) (not (eq? (task-id o) (task-id t)))) tasks)))
(define (summary all)
  (define left (count (lambda (t) (not (task-done? t))) all))
  (if (zero? left) "Nothing to do" (format "~a to do" left)))

(define (task-row t selected?)
  (row #:gap 8 #:align 'center
    (checkbox (task-title t) #:grow 1 #:checked? (task-done? t) #:on-change (lambda (done?) (set-done! t done?)))
    (button "Remove" #:name (format "Remove ~a" (task-title t)) #:action (lambda () (remove! t)))))

(window "Tasks" #:width 360 #:height 420
  (column #:padding 12 #:gap 8
    (row #:gap 8
      (text-field typed #:grow 1 #:name "New task" #:placeholder "What is to be done?" #:on-enter (lambda (_) (add!)))
      (button "Add" #:enabled? has-text? #:action add!))
    (list-view #:grow 1 #:name "Tasks" #:row-height 36 #:source (list-source tasks #:key task-id #:label task-title) #:row task-row)
    (text (summary tasks))))
