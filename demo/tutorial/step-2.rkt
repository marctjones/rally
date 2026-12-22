#lang racket/base
;; Tasks, step 2: a field and a button that change what the window says.
(require racket/string
         "../../controls/simple.rkt"
         "../../elements/text-field.rkt"
         "../../host/window.rkt"
         "../../layout.rkt"
         "../../signal.rkt")
(provide open-tasks)

(define (open-tasks)
  (define tasks (signal '()))     ; what there is to do, the newest first
  (define typed (signal ""))      ; what is in the field

  ;; ---- what can be done ----
  (define has-text?
    (signal-map (lambda (s) (non-empty-string? (string-trim s))) typed))
  (define (add!)
    (when (signal-peek has-text?)
      (define new (string-trim (signal-peek typed)))
      (signal-update! tasks (lambda (all) (cons new all)))
      (signal-set! typed "")))

  ;; ---- what is shown ----
  (define new-task
    (row #:gap 8
         (text-field typed #:grow 1
                     #:name "New task" #:placeholder "What is to be done?"
                     #:on-change (lambda (new) (signal-set! typed new))
                     #:on-enter (lambda (_) (add!)))
         (button "Add" #:enabled? has-text? #:action add!)))
  (define (summary all)
    (if (null? all)
        "Nothing to do"
        (format "~a to do, the last: ~a" (length all) (car all))))

  (open-window (column #:padding 12 #:gap 8
                       new-task
                       (text (signal-map summary tasks)))
               #:title "Tasks" #:width 360 #:height 420))

(module+ main
  (set-app-name! "Tasks")
  (void (open-tasks))
  (wait-for-windows))
