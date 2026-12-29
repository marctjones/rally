#lang rally
;; One program in both notations: this window and headed.rkt are s-expressions, stars.rhm is Rhombus. State and parts go both ways.
;; It needs Rhombus: raco pkg install rhombus-lib
(require "headed.rkt" "stars.rhm" racket/treelist)
(state food 3)
(state service 4)
(window "Dinner" #:width 420 #:height 320
  (column #:padding 12 #:gap 12
    (headed "Your stars" (column #:gap 4 (stars_row "Food" food) (stars_row "Service" service))
            #:note (if (= food service 5) "Thank you" #f))
    (votes_panel)
    (button "Vote" #:action (lambda () (set! votes (treelist-add votes (+ food service)))))))
