#lang rally
;; The second: state, and what follows from it
(state tasks '())
(state typed "")
(derived title (string-trim typed))
(derived has-text? (not (string=? title "")))

(define (add!)
  (when has-text?
    (set! tasks (append tasks (list title)))
    (set! typed "")))

(window "Tasks" #:width 360 #:height 120
  (column #:padding 12 #:gap 8
    (row #:gap 8
      (text-field typed #:grow 1 #:name "New task" #:on-enter (lambda (_) (add!)))
      (button "Add" #:enabled? has-text? #:action add!))
    (text (if (empty? tasks)
              "Nothing to do"
              (format "~a to do, the last: ~a" (length tasks) (last tasks))))))
