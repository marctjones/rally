#lang racket/base
;; Tasks, step 5: the tasks are kept in a file, and closing the window asks about changes.
(require racket/file
         racket/list
         racket/port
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

;; A line of a file: "- Buy milk", or "x Buy milk" when it is done.
(define (task->line t)
  (string-append (if (task-done? t) "x " "- ") (task-title t)))
(define (line->task line)
  (define parts (regexp-match #rx"^([-x]) (.+)$" line))
  (unless parts (error (format "This is not a task: ~a" line)))
  (task (gensym) (third parts) (equal? (second parts) "x")))

(define (open-tasks)
  (define tasks (mutable-items))
  (define all-tasks          ; a signal of the list of them
    (signal-map (lambda (_) (items->list tasks)) (items-revision tasks)))
  (define typed (signal ""))
  (define hide-done? (signal #f))
  (define path (signal #f))  ; the file, or #f until the tasks are in one
  (define saved (signal (signal-peek all-tasks)))  ; the tasks in the file
  (define unsaved?
    (signal-map (lambda (now before) (not (equal? now before)))
                all-tasks saved))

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

  ;; ---- files ----
  (define (tell! message e)
    (ask-choice window message '("OK") void #:detail (exn-message e)))
  (define (open-file! p)
    (with-handlers ([exn:fail? (lambda (e)
                                 (tell! "The file cannot be opened." e))])
      (items-reset! tasks (map line->task (file->lines p)))
      (signal-set! saved (signal-peek all-tasks))
      (signal-set! path p)))
  (define (write-file! p)    ; -> whether it was written
    (define all (signal-peek all-tasks))
    (with-handlers ([exn:fail? (lambda (e)
                                 (tell! "The tasks were not saved." e)
                                 #f)])
      (call-with-atomic-output-file p
        (lambda (out _) (display-lines (map task->line all) out)))
      (signal-set! saved all)
      (signal-set! path p)
      #t))

  ;; A dialog answers later, so what comes after it is a procedure: next.
  (define (save! [next void])
    (define (save-in! p) (when (write-file! p) (next)))
    (if (signal-peek path)
        (save-in! (signal-peek path))
        (choose-file window 'save #:name "Tasks.txt"
                     (lambda (paths)
                       (when paths (save-in! (first paths)))))))
  (define (once-kept next)
    (define (answered button)
      (case button
        [(0) (save! next)]
        [(1) (next)]
        [else (void)]))
    (if (signal-peek unsaved?)
        (ask-choice window "Save the changes to your tasks?"
                    '("Save" "Don\u2019t Save" "Cancel") #:default 0
                    answered)
        (next)))
  (define (choose-and-open!)
    (choose-file window 'open
                 (lambda (paths) (when paths (open-file! (first paths))))))

  (define open
    (action 'open "&Open\u2026" #:icon 'folder #:keys '((meta #\o))
            #:run (lambda () (once-kept choose-and-open!))))
  (define save
    (action 'save "&Save" #:icon 'save #:keys '((meta #\s))
            #:enabled? unsaved? #:run save!))

  (define (close!) (window-close! window))
  (define (can-close?)
    (cond [(signal-peek unsaved?) (once-kept close!) #f]
          [else #t]))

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
   (menu-bar (bar-menu "&File" open save)
             (bar-menu "&Edit" (edit-menu))
             (bar-menu "&Tasks" remove-done menu-separator hide-done)))
  (define window
    (open-window (column (toolbar #:name "Tasks"
                                  open save 'separator remove-done hide-done)
                         (column #:grow 1 #:padding 12 #:gap 8
                                 new-task
                                 task-list
                                 (text (signal-map summary all-tasks))))
                 #:title "Tasks" #:width 360 #:height 420
                 #:can-close? can-close?))
  window)

(module+ main
  (set-app-name! "Tasks")
  (void (open-tasks))
  (wait-for-windows))
