#lang rally
;; Each kind of expression that follows state, and an error in one of them at a time. rally-language-forms-test.rkt looks for the lines and columns.
(provide set-fault! open-main-window)
(state fault #f)
(state n 0)
(define (set-fault! f) (set! fault f))
(define (failing? here) (eq? fault here))
;; It fails in a function, whose own place is not the one that counts
(define (said here) (string-append "It is " (if (failing? here) 1 "well")))
(define (go! e) (when (failing? 'set) (set! n (add1 n))) e)



(derived words (said 'derived))
(window "Faults"
  (column
    (text words)
    (text  (said 'text))
    (text (if (string=? (said 'branch) "") "none" "some"))
    (text "bold" #:width (string-length (said 'option)))
    (button "Go" #:action  (go! void))))
