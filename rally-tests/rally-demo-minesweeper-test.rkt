#lang racket/base
;; Minesweeper (rally-demo/apps/minesweeper.rkt) in a window of the headless host: the field by mouse and by keyboard, the
;; clock, and the sizes. The rules of the game are tested in the module itself.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/set "../rally-demo/apps/minesweeper.rkt" "../rally/private/windows/window.rkt" "../rally/private/entry/test-kit.rkt" "../rally/private/mechanisms/accessibility.rkt")

;; mines at the two ends of the top row:  * 1 0 1 *
;;                                        1 1 0 1 1
(define small (new-field 5 2 0 #:mines (seteqv 0 4)))
(define-syntax-rule (with-game (w f) body ...)
  (let ([w (open-minesweeper f)])
    (dynamic-wind void (lambda () body ... (void)) (lambda () (window-close! w)))))
(define (says? w text) (pair? (find-all w #:role 'label #:name text)))
(define (square w row column) (find w #:role 'cell #:name (regexp (format "^Row ~a, column ~a:" row column))))
(define (shows? w row column what) (pair? (find-all w #:role 'cell #:name (format "Row ~a, column ~a: ~a" row column what))))
(define (choose! w item)
  (click! (find w #:role 'menu-item #:name "Game"))
  (click! (find (find w #:role 'menu) #:name item)))

(test-case "by mouse: open, flag, and win"
  (with-game (w small)
    (check-true (says? w "2 mines left"))
    (click! (square w 1 1) #:button 'right)
    (check-true (shows? w 1 1 "flag"))
    (check-true (says? w "1 mine left"))
    (click! (square w 1 1))
    (check-true (shows? w 1 1 "flag") "a flag holds its square shut")
    (click! (square w 1 3))
    (check-true (shows? w 1 3 "empty"))
    (check-true (shows? w 1 2 "1 mine near"))
    (check-true (shows? w 2 1 "covered"))
    (click! (square w 1 2))
    (check-true (shows? w 2 1 "1 mine near") "a number with its flags opens the rest around it")
    (click! (square w 2 5))
    (check-true (says? w "You found every mine."))))

(test-case "by keyboard, from the start: the arrows stop at the edges, F puts a flag, Space and Return open"
  (with-game (w small)
    (press! w 'left) (press! w 'up) (type! w "f")
    (check-true (shows? w 1 1 "flag"))
    (press! w 'right) (press! w 'right) (press! w #\space)
    (check-true (shows? w 1 3 "empty"))
    (press! w 'right) (press! w 'right) (press! w 'right) (press! w 'enter)
    (check-true (shows? w 1 5 "mine"))
    (check-true (shows? w 1 1 "flag") "a right one")
    (check-true (says? w "That was a mine."))))

(test-case "a lost game says where the mines were and which flags were wrong"
  (with-game (w small)
    (click! (square w 2 1) #:button 'right)
    (click! (square w 1 5))
    (check-true (shows? w 1 1 "mine, not opened"))
    (check-true (shows? w 2 1 "wrong flag"))))

(test-case "assistive technology opens a square too"
  (with-game (w small)
    (act! (square w 1 3) 'press)
    (check-true (shows? w 1 3 "empty"))))

(test-case "a press let go over another square opens neither"
  (with-game (w small)
    (drag! (square w 1 3) (square w 2 3))
    (check-equal? (length (find-all w #:role 'cell #:name #rx"covered$")) 10)))

(test-case "the clock runs while a game does; New Game puts it back"
  (with-game (w small)
    (check-true (says? w "Time 0:00"))
    (click! (square w 1 3))
    (wait-until w (lambda () (says? w "Time 0:01")) #:what "a second")
    (press! w '(meta #\n))
    (check-true (says? w "Time 0:00"))
    (check-equal? (length (find-all w #:role 'cell #:name #rx"covered$")) 10)
    (check-true (says? w "2 mines left"))))

(test-case "a size chosen in the menu is a new game of it, and is the one with the mark"
  (with-game (w (new-field 9 9 10))
    (click! (square w 5 5))
    (choose! w "Expert")
    (check-equal? (length (find-all w #:role 'cell #:name #rx"covered$")) 480)
    (check-true (says? w "99 mines left"))
    (click! (find w #:role 'menu-item #:name "Game"))
    (define (marked? name) (pair? (find-all w #:name name #:states '(checked))))
    (check-equal? (map marked? '("Beginner" "Intermediate" "Expert")) '(#f #f #t))))

(test-case "the window is as large as the field, and gets larger and smaller with it"
  (with-game (w (new-field 9 9 10))
    (define (extent) (run-host-step!) (list (placement-width (window-placement w)) (placement-height (window-placement w))))
    (define beginner (extent))
    (choose! w "Expert")
    (define expert (extent))
    (check-true (> (car expert) (* 28 30)))
    (check-= (- (cadr expert) (cadr beginner)) (* 28 7) 0)
    (choose! w "Beginner")
    (check-equal? (extent) beginner)))
