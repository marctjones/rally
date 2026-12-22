#lang racket/base
;; Minesweeper: three sizes of field, a clock, flags, and the whole game by mouse or by keyboard.
;; An example of an element of a program's own: the field is one element that draws its squares, says to assistive
;; technology (and to tests) what each one is, and takes the pointer and the keys. The game itself is pure functions.
;;
;;   racket demo/apps/minesweeper.rkt
;;
;; The first square opened is never a mine, nor next to one. Opening a number that has its flags opens the rest around it.
(require racket/contract/base racket/list racket/match racket/set
         "../../action.rkt" "../../accessibility.rkt" "../../element.rkt" "../../geom.rkt" "../../gfx.rkt" "../../host/window.rkt"
         "../../icon.rkt" "../../input.rkt" "../../layout.rkt" "../../look.rkt" "../../menu-bar.rkt" "../../root.rkt"
         "../../semantics.rkt" "../../signal.rkt" "../../theme.rkt" (only-in "../../controls/base.rkt" focused?) "../../controls/simple.rkt")
(define square/c exact-nonnegative-integer?)
(provide (contract-out
          [new-field (->* (exact-positive-integer? exact-positive-integer? exact-nonnegative-integer?)
                          (#:mines (or/c #f (set/c square/c)))
                          field?)]
          [field? (-> any/c boolean?)]
          [field-status (-> field? (or/c 'ready 'playing 'won 'lost))]
          [field-open (-> field? square/c field?)]
          [field-flag (-> field? square/c field?)]
          [open-minesweeper (->* () (field?) any/c)]))

;; ---- the game ---------------------------------------------------------------------------------------

;; Squares are numbered along the rows, from 0. mines: a set of them, or #f until the first is opened; shown and flags:
;; the sets that are open and that have a flag.
(struct field (columns rows count mines shown flags) #:transparent)
(define (new-field columns rows count #:mines [mines #f])
  (field columns rows (if mines (set-count mines) count) mines (seteqv) (seteqv)))
(define (squares f) (* (field-columns f) (field-rows f)))
(define (mine? f i) (and (field-mines f) (set-member? (field-mines f) i)))
(define (shown? f i) (set-member? (field-shown f) i))
(define (flag? f i) (set-member? (field-flags f) i))

(define (neighbours f i)
  (define-values (row column) (quotient/remainder i (field-columns f)))
  (for*/list ([r (in-range (max 0 (sub1 row)) (min (field-rows f) (+ row 2)))]
              [c (in-range (max 0 (sub1 column)) (min (field-columns f) (+ column 2)))]
              #:unless (and (= r row) (= c column)))
    (+ (* r (field-columns f)) c)))
(define (near f i) (count (lambda (n) (mine? f n)) (neighbours f i)))

(define (field-status f)
  (cond [(set-empty? (field-shown f)) 'ready]
        [(for/or ([m (in-set (field-mines f))]) (shown? f m)) 'lost]
        [(= (set-count (field-shown f)) (- (squares f) (field-count f))) 'won]
        [else 'playing]))
(define (over? f) (and (memq (field-status f) '(won lost)) #t))

(define (field-flag f i)
  (if (or (over? f) (shown? f i))
      f
      (struct-copy field f [flags ((if (flag? f i) set-remove set-add) (field-flags f) i)])))

(define (field-open f i)
  (cond [(or (over? f) (flag? f i)) f]
        [(not (field-mines f)) (uncover (struct-copy field f [mines (lay-mines f i)]) (list i))]
        [(not (shown? f i)) (uncover f (list i))]
        [(= (near f i) (count (lambda (n) (flag? f n)) (neighbours f i))) (uncover f (neighbours f i))]
        [else f]))
;; An open square with no mine near opens those around it, and so on.
(define (uncover f todo)
  (match todo
    ['() f]
    [(cons i rest) #:when (or (shown? f i) (flag? f i)) (uncover f rest)]
    [(cons i rest)
     (uncover (struct-copy field f [shown (set-add (field-shown f) i)])
              (if (or (mine? f i) (positive? (near f i))) rest (append (neighbours f i) rest)))]))
;; Away from the first square, as far as there is room.
(define (lay-mines f first)
  (define-values (close away) (partition (lambda (i) (memv i (neighbours f first))) (remv first (range (squares f)))))
  (define places (append (shuffle away) (shuffle close)))
  (list->seteqv (take places (min (field-count f) (length places)))))

;; ---- the field on the screen ------------------------------------------------------------------------

(define-element minefield
  #:properties (properties [game (new-field 1 1 0) measure paint accessibility #:contract field?]
                           [at 0 paint accessibility #:contract square/c]        ; the square the keys are on
                           [on-open void #:contract (takes/c (-> square/c any))]
                           [on-flag void #:contract (takes/c (-> square/c any))])
  #:intrinsic (lambda (el) (define f (property el 'game)) (size (* 28 (field-columns f)) (* 28 (field-rows f))))
  #:paint (lambda (el g w h) (draw-field g el (property el 'game)))
  #:damage-differences? #t       ; only the squares that look different are painted again
  #:hit (lambda (el x y) (and (square-at el x y) #t))
  #:on-event (lambda (el e) (hear el e))
  #:focusable? #t
  #:role 'grid
  #:semantics (lambda (el) (semantics #:role 'grid #:name "Minefield"))
  #:rows (lambda (el) (field-nodes el (property el 'game)))
  #:active-row (lambda (el) (property el 'at)))

;; The squares are as large as fits, up to a limit, in the middle of the element.
(define (square-size el)
  (define f (property el 'game))
  (define b (element-bounds el))
  (floor (min 40 (/ (rect-w b) (field-columns f)) (/ (rect-h b) (field-rows f)))))
(define (field-corner el)
  (define f (property el 'game))
  (define b (element-bounds el))
  (define s (square-size el))
  (values (floor (/ (- (rect-w b) (* s (field-columns f))) 2)) (floor (/ (- (rect-h b) (* s (field-rows f))) 2))))
(define (square-box el i)
  (define-values (x y) (field-corner el))
  (define-values (row column) (quotient/remainder i (field-columns (property el 'game))))
  (define s (square-size el))
  (rect (+ x (* s column)) (+ y (* s row)) s s))
(define (square-at el px py)
  (for/first ([i (in-range (squares (property el 'game)))] #:when (rect-contains? (square-box el i) px py)) i))

(define (hear el e)
  (define f (property el 'game))
  (define at (property el 'at))
  (define (go! i) (set-property! el 'at i) #t)
  (define (act! name i) ((property el name) i) #t)
  (match e
    [(pointer-event 'pointer-down x y button _ _ _)
     (define i (square-at el x y))
     (when i (go! i) (when (eq? button 'right) (act! 'on-flag i)))
     (eq? button 'right)]
    ;; a press that is let go over another square opens neither
    [(pointer-event 'click x y _ _ _ _) (and (eqv? (square-at el x y) at) (act! 'on-open at))]
    [(key-event 'key-down key '() _)
     (define-values (row column) (quotient/remainder at (field-columns f)))
     (match key
       ['left (go! (if (zero? column) at (sub1 at)))]
       ['right (go! (if (= (add1 column) (field-columns f)) at (add1 at)))]
       ['up (go! (if (zero? row) at (- at (field-columns f))))]
       ['down (go! (if (= (add1 row) (field-rows f)) at (+ at (field-columns f))))]
       [(or #\space 'space 'enter) (act! 'on-open at)]
       [#\f (act! 'on-flag at)]
       [_ #f])]
    [_ #f]))

(define (field-nodes el f)
  (define b (element-bounds el))
  (for/list ([r (in-range (field-rows f))])
    (define first (square-box el (* r (field-columns f))))
    (vnode (list 'row r) 'row #f #:row-index r #:bounds (rect 0 (rect-y first) (rect-w b) (rect-h first))
           #:children (for/list ([c (in-range (field-columns f))])
                        (define i (+ (* r (field-columns f)) c))
                        (vnode i 'cell (format "Row ~a, column ~a: ~a" (add1 r) (add1 c) (square-text f i))
                               #:row-index r #:column-index c #:bounds (square-box el i)
                               #:actions (hasheq 'press (lambda (_) ((property el 'on-open) i))))))))
;; What a person can see of it: once a game is lost, where the mines were and which flags were wrong.
(define (square-text f i)
  (define lost? (eq? (field-status f) 'lost))
  (cond [(shown? f i) (match (near f i) [_ #:when (mine? f i) "mine"] [0 "empty"] [1 "1 mine near"] [n (format "~a mines near" n)])]
        [(flag? f i) (if (and lost? (not (mine? f i))) "wrong flag" "flag")]
        [(and lost? (mine? f i)) "mine, not opened"]
        [else "covered"]))

(define number-colours '#(#f accent-text success error text caution accent-text text text-2))
(define (draw-field g el f)
  (define status (field-status f))
  (define current (and (focused? el) (property el 'at)))
  (for ([i (in-range (squares f))])
    (match-define (rect x y s _) (square-box el i))
    (call-with-clip g x y s s
      (lambda () (draw-square g (element-theme el) x y s f i status #:current? (eqv? i current))))))
(define (draw-square g theme x y s f i status #:current? current?)
  (define (colour role) (theme-color theme role))
  (define (box! ground edge)
    (fill-rounded-rect! g (colour ground) (+ x 1) (+ y 1) (- s 2) (- s 2) 3)
    (stroke-rounded-rect! g (colour edge) 1 (+ x 1.5) (+ y 1.5) (- s 3) (- s 3) 3))
  (cond
    [(and (shown? f i) (mine? f i)) (box! 'error 'error) (draw-mine! g x y s (colour 'on-accent))]
    [(shown? f i)
     (define n (near f i))
     (when (positive? n)
       (define font (theme-type theme (if (< s 32) 'body-strong 'subtitle)))
       (define-values (w h) (text-size (number->string n) font))
       (draw-label! g (number->string n) (+ x (/ (- s w) 2)) (+ y (/ (- s h) 2)) font (colour (vector-ref number-colours n))))]
    [else
     (box! 'control 'stroke-strong)
     (cond [(and (eq? status 'lost) (flag? f i) (not (mine? f i)))     ; a wrong flag
            (define mark (floor (* s 5/8)))
            (define in (floor (/ (- s mark) 2)))
            (draw-icon! g 'dismiss (+ x in) (+ y in) mark (colour 'text-2))]
           [(or (flag? f i) (and (eq? status 'won) (mine? f i))) (draw-flag! g x y s (colour 'error) (colour 'text))]
           [(and (eq? status 'lost) (mine? f i)) (draw-mine! g x y s (colour 'text))])])
  (when current? (stroke-rounded-rect! g (colour 'focus-outer) 2 (+ x 1) (+ y 1) (- s 2) (- s 2) 4)))

;; Drawn on a square of 16.
(define (draw-mine! g x y s ink)
  (define u (/ s 16))
  (define (line! x0 y0 x1 y1) (stroke-line! g ink u (+ x (* u x0)) (+ y (* u y0)) (+ x (* u x1)) (+ y (* u y1))))
  (gfx-set-smoothing! g 'smoothed)
  (fill-rounded-rect! g ink (+ x (* u 5)) (+ y (* u 5)) (* u 6) (* u 6) (* u 3))
  (line! 8 3 8 13) (line! 3 8 13 8) (line! 4.5 4.5 11.5 11.5) (line! 11.5 4.5 4.5 11.5)
  (gfx-set-smoothing! g 'aligned))
(define (draw-flag! g x y s cloth pole)
  (define u (/ s 16))
  (define p (make-path))
  (path-move-to! p (* u 6) (* u 3)) (path-line-to! p (* u 12) (* u 6)) (path-line-to! p (* u 6) (* u 9)) (path-close! p)
  (gfx-set-smoothing! g 'smoothed)
  (stroke-line! g pole u (+ x (* u 6)) (+ y (* u 3)) (+ x (* u 6)) (+ y (* u 13)))
  (stroke-line! g pole u (+ x (* u 4)) (+ y (* u 13)) (+ x (* u 9)) (+ y (* u 13)))
  (fill-path! g cloth p x y)
  (gfx-set-smoothing! g 'aligned))

;; ---- the window -------------------------------------------------------------------------------------

(define sizes
  (list (list 'beginner "&Beginner" (new-field 9 9 10))
        (list 'intermediate "&Intermediate" (new-field 16 16 40))
        (list 'expert "&Expert" (new-field 30 16 99))))

(define (open-minesweeper [first-field (new-field 9 9 10)])
  (define game (signal first-field))
  (define seconds (signal 0))

  ;; ---- the clock runs while a game does
  (define stop-clock! void)
  (define (start-clock!)
    (define from (current-inexact-milliseconds))
    (define (tick!)
      (signal-set! seconds (quotient (inexact->exact (floor (- (current-inexact-milliseconds) from))) 1000))
      (set! stop-clock! (call-after 1000 tick!)))
    (tick!))
  (define (play! step i)
    (define was (field-status (signal-peek game)))
    (signal-update! game (lambda (f) (step f i)))
    (define is (field-status (signal-peek game)))
    (unless (eq? was is)
      (stop-clock!)
      (when (eq? is 'playing) (start-clock!))))
  (define (new-game! f)
    (define fits? (= (squares f) (squares (signal-peek game))))
    (stop-clock!)
    (signal-set! seconds 0)
    (set-property! board 'at 0)
    (signal-set! game f)
    (unless fits? (window-resize! window #f #f)))   ; as large as the new field

  (define new-game
    (action 'new-game "&New Game" #:keys '((meta #\n))
            #:run (lambda ()
                    (define f (signal-peek game))
                    (new-game! (new-field (field-columns f) (field-rows f) (field-count f))))))
  (define size-actions
    (for/list ([s (in-list sizes)])
      (match-define (list id title f) s)
      (action id title #:run (lambda () (new-game! f))
              #:checked? (signal-map (lambda (now) (equal? (field-columns now) (field-columns f))) game))))

  ;; ---- the views
  (define board
    (minefield #:game game #:grow 1 #:on-open (lambda (i) (play! field-open i)) #:on-flag (lambda (i) (play! field-flag i))))
  (define window
    (open-window #:title "Minesweeper" #:width 560 #:height 420 #:min-width 360 #:min-height 300
      (column #:padding 12 #:gap 10
              (row #:align 'center
                   (text (signal-map mines-text game) #:grow 1 #:font 'subtitle)
                   (button #:action new-game)
                   (text (signal-map clock-text seconds) #:name (signal-map (lambda (s) (format "Time ~a" (clock-text s))) seconds)
                         #:grow 1 #:align 'end #:font 'subtitle))
              board
              (text (signal-map news game) #:align 'center #:live 'polite #:style-class 'secondary))))
  (while-attached! board (lambda () (lambda () (stop-clock!))))
  (set-menu-bar! (menu-bar (bar-menu "&Game" new-game menu-separator size-actions)))
  (root-focus! (window-root window) board)
  (window-resize! window #f #f)
  window)

(define (mines-text f)
  (define left (- (field-count f) (set-count (field-flags f))))
  (format "~a ~a left" left (if (= left 1) "mine" "mines")))
(define (clock-text s)
  (define-values (minutes rest) (quotient/remainder s 60))
  (format "~a:~a~a" minutes (if (< rest 10) "0" "") rest))
(define (news f)
  (match (field-status f)
    ['ready "Open a square with a click or Space. Put a flag on a mine with a right click or F."]
    ['playing ""]
    ['won "You found every mine."]
    ['lost "That was a mine."]))

(module+ main
  (set-app-name! "Minesweeper")
  (void (open-minesweeper))
  (wait-for-windows))

(module+ test
  (require rackunit)
  ;; mines at the two ends of the top row:  * 1 0 1 *
  ;;                                        1 1 0 1 1
  (define small (new-field 5 2 0 #:mines (seteqv 0 4)))
  (define (after f . steps) (for/fold ([f f]) ([s (in-list steps)]) (if (pair? s) (field-flag f (cdr s)) (field-open f s))))
  (define (flag i) (cons 'flag i))
  (define (opened f) (sort (set->list (field-shown f)) <))

  (test-case "a square with no mine near opens those around it, up to the numbers"
    (check-equal? (opened (after small 1)) '(1))
    (check-equal? (opened (after small 2)) '(1 2 3 6 7 8))
    (check-equal? (field-status (after small 2)) 'playing))
  (test-case "won when all but the mines are open; lost on a mine; nothing changes after"
    (define won (after small 2 5 9))
    (check-equal? (field-status won) 'won)
    (define lost (after small 0))
    (check-equal? (field-status lost) 'lost)
    (check-equal? (after lost 2 (flag 3)) lost))
  (test-case "a flag holds a square shut, until it is taken off"
    (check-equal? (field-status (after small (flag 0) 0)) 'ready)
    (check-equal? (field-status (after small (flag 0) (flag 0) 0)) 'lost)
    (check-equal? (after small 1 (flag 1)) (after small 1) "none goes on an open one"))
  (test-case "a number with its flags opens the rest around it, a mine too when the flag is wrong"
    (check-equal? (opened (after small 1 1)) '(1) "no flag yet")
    (check-equal? (opened (after small 1 (flag 0) 1)) '(1 2 3 5 6 7 8))
    (check-equal? (field-status (after small 1 (flag 5) 1)) 'lost))
  (test-case "the first square and those around it have no mine, where there is room"
    (for ([i (in-range 40)])
      (define f (field-open (new-field 9 9 10) i))
      (check-equal? (set-count (field-mines f)) 10)
      (check-equal? (near f i) 0)
      (check-not-equal? (field-status f) 'lost))
    (check-equal? (field-status (field-open (new-field 3 3 8) 4)) 'won "no room: only the first is free")))
