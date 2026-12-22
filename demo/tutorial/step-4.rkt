#lang racket/base
;; Tasks, step 4: commands in a menu bar, a toolbar and on keys.
(require racket/list
         racket/string
         "../../action.rkt"
         "../../controls/simple.rkt"
         "../../controls/toolbar.rkt"
         "../../edit-menu.rkt"
         "../../elements/list-view.rkt"
         "../../elements/text-field.rkt"
         "../../host/window.rkt"
         "../../item-source.rkt"
         "../../items.rkt"
         "../../layout.rkt"
         "../../menu-bar.rkt"
         "../../signal.rkt")
(provide open-tasks)

(struct task (id title done?) #:transparent)
(define (to-do? t) (not (task-done? t)))

(define (open-tasks)
  (define tasks (mutable-items))
  (define all-tasks          ; a signal of the list of them
    (signal-map (lambda (_) (items->list tasks)) (items-revision tasks)))
  (define typed (signal ""))
  (define hide-done? (signal #f))

  ;; ---- what can be done ----
  (define has-text?
    (signal-map (lambda (s) (non-empty-string? (string-trim s))) typed))
  (define (add!)
    (when (signal-peek has-text?)
      (define title (string-trim (signal-peek typed)))
      (items-append! tasks (task (gensym) title #f))
      (signal-set! typed "")))
  (define (index-of t)
    (for/first ([i (in-range (items-count tasks))]
                #:when (eq? (task-id (items-ref tasks i)) (task-id t)))
      i))
  (define (set-done! t done?)
    (items-set! tasks (index-of t) (struct-copy task t [done? done?])))
  (define (remove! t)
    (items-remove! tasks (index-of t)))

  (define remove-done
    (action 'remove-done "&Remove Done" #:icon 'delete
            #:keys '((meta shift #\k))
            #:enabled? (signal-map (lambda (all) (ormap task-done? all))
                                   all-tasks)
            #:run (lambda ()
                    (define left (filter to-do? (signal-peek all-tasks)))
                    (items-reset! tasks left))))
  (define hide-done
    (action 'hide-done "&Hide Done" #:icon 'eye-off
            #:keys '((meta shift #\h))
            #:checked? hide-done?
            #:run (lambda () (signal-update! hide-done? not))))

  ;; ---- what is shown ----
  (define shown
    (items-filter (signal-map (lambda (hide?) (if hide? to-do? task?))
                              hide-done?)
                  tasks))
  (define new-task
    (row #:gap 8
         (text-field typed #:grow 1
                     #:name "New task" #:placeholder "What is to be done?"
                     #:on-change (lambda (new) (signal-set! typed new))
                     #:on-enter (lambda (_) (add!)))
         (button "Add" #:enabled? has-text? #:action add!)))
  (define (task-row t selected?)
    (row #:gap 8 #:align 'center
         (checkbox (task-title t) #:grow 1 #:checked? (task-done? t)
                   #:on-change (lambda (done?) (set-done! t done?)))
         (button "Remove" #:name (format "Remove ~a" (task-title t))
                 #:action (lambda () (remove! t)))))
  (define task-list
    (list-view #:grow 1 #:name "Tasks" #:row-height 36
               #:source (list-source shown #:key task-id #:label task-title)
               #:row task-row))
  (define (summary all)
    (define left (count to-do? all))
    (if (zero? left) "Nothing to do" (format "~a to do" left)))

  (set-menu-bar!
   (menu-bar (bar-menu "&Edit" (edit-menu))
             (bar-menu "&Tasks" remove-done menu-separator hide-done)))
  (open-window (column (toolbar #:name "Tasks" remove-done hide-done)
                       (column #:grow 1 #:padding 12 #:gap 8
                               new-task
                               task-list
                               (text (signal-map summary all-tasks))))
               #:title "Tasks" #:width 360 #:height 420))

(module+ main
  (set-app-name! "Tasks")
  (void (open-tasks))
  (wait-for-windows))
