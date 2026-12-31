#lang racket/base
;; How a split view's panes share its room, and what moving a divider does to them (layer 2; rally #1017): the arithmetic of
;; elements/split-view.rkt, with no element in it, so property tests can cover it.
;;
;;   (pane id size min max collapsible? collapsed?)     size: points, or (fr n), a share of what the others leave
;;   (share-room panes room)            -> each pane's points: whole numbers that add up to the room, 0 for a collapsed one
;;   (move-divider panes points i by)   -> the points after the divider behind pane i went `by` points towards the end, from
;;                                         where all had `points`. A collapsible pane with 0 has collapsed
;;   (divider-range panes points i)     -> (values lo hi): what pane i can have while only its two neighbours change
;;   (panes-with panes points)          -> the panes with the sizes, and collapsed or not, that give these points
;;
;; A divider takes from the pane it goes towards, and from those behind that one only once it has its minimum. A collapsible
;; pane next to the divider holds its minimum until it is dragged to less than half of it, and then collapses.
(require "../base/contract.rkt" racket/list racket/math (only-in "layout.rkt" fr fr? fr-weight))
(define points/c (listof exact-nonnegative-integer?))
(provide pane-size/c
         (contract-out
          [struct pane ([id any/c] [size pane-size/c] [min (>=/c 0)] [max (>=/c 0)] [collapsible? any/c] [collapsed? any/c])]
          [share-room (-> (listof pane?) (>=/c 0) points/c)]
          [move-divider (-> (listof pane?) points/c exact-nonnegative-integer? exact-integer? points/c)]
          [divider-range (-> (listof pane?) points/c exact-nonnegative-integer? (values exact-nonnegative-integer? exact-nonnegative-integer?))]
          [panes-with (-> (listof pane?) points/c (listof pane?))]))
(define pane-size/c (or/c (>=/c 0) fr?))

(struct pane (id size min max collapsible? collapsed?) #:transparent)
(define (sum ns) (apply + ns))
(define (lesser a b) (if (<= a b) a b))      ; as `min`, which makes the whole number beside an infinity inexact
(define (greater a b) (if (>= a b) a b))
(define (whole n) (if (infinite? n) n (exact-round n)))
(define (least p) (if (pane-collapsed? p) 0 (whole (pane-min p))))
(define (most p) (if (pane-collapsed? p) 0 (greater (least p) (whole (pane-max p)))))
(define (within p n) (greater (least p) (lesser (most p) n)))
(define (shares? p) (and (fr? (pane-size p)) (not (pane-collapsed? p))))

;; ---- sharing ------------------------------------------------------------------------------------------

(define (share-room panes room*)
  (define room (exact-floor room*))
  (define fixed (for/list ([p (in-list panes)]) (if (shares? p) 0 (within p (if (fr? (pane-size p)) 0 (whole (pane-size p)))))))
  (define shared (share-weights (filter shares? panes) (- room (sum fixed))))
  (define wanted
    (for/fold ([out '()] [left shared] #:result (reverse out)) ([p (in-list panes)] [f (in-list fixed)])
      (if (shares? p) (values (cons (car left) out) (cdr left)) (values (cons f out) left))))
  (define missing (- (sum wanted) room))
  (define open (map (lambda (p) (not (pane-collapsed? p))) panes))
  (define (anything p) 0) (define (endless p) +inf.0)
  (cond
    ;; the last gives way first, to its minimum; where all have that, below it
    [(positive? missing) (let*-values ([(ps left) (give panes wanted missing least)] [(ps left) (give panes ps left anything)]) ps)]
    [(and (negative? missing) (ormap values open))
     (let*-values ([(ps left) (get panes wanted (- missing) most)]
                   ;; no pane may have more, and the room has to go to one
                   [(ps left) (get (for/list ([p (in-list panes)] [o? (in-list open)]) (and o? p)) ps left endless)])
       ps)]
    [else wanted]))

;; Takes n from the panes, the last first, down to `floor-of` each; and gives n to them. With what was not placed.
(define (give panes points n floor-of) (spread panes points n (lambda (p has) (greater 0 (- has (floor-of p)))) -))
(define (get panes points n ceiling-of) (spread panes points n (lambda (p has) (if p (greater 0 (- (ceiling-of p) has)) 0)) +))
(define (spread panes points n room-of op)
  (for/fold ([out '()] [left n]) ([p (in-list (reverse panes))] [has (in-list (reverse points))])
    (define d (lesser left (room-of p has)))
    (values (cons (op has d) out) (- left d))))

;; Points for panes that share `room` by weight, none past its limits: what one cannot take the others share (as CSS's flexible
;; lengths). Rounded where each ends, so they add up.
(define (share-weights panes room)
  (define (weight p) (inexact->exact (fr-weight (pane-size p))))
  (let loop ([held (hasheq)])
    (define free (filter (lambda (p) (not (hash-has-key? held p))) panes))
    (define left (- room (sum (hash-values held))))
    (define total (sum (map weight free)))
    (define (raw p) (* left (/ (weight p) total)))
    (define off (for/list ([p (in-list free)]) (- (within p (raw p)) (raw p))))
    (define over (sum off))
    (define stopped (for/list ([p (in-list free)] [o (in-list off)] #:when (if (negative? over) (negative? o) (positive? o))) p))
    (cond
      [(pair? stopped) (loop (for/fold ([h held]) ([p (in-list stopped)]) (hash-set h p (within p (raw p)))))]
      [else
       (define-values (out end exact-end)
         (for/fold ([out '()] [end 0] [exact-end 0]) ([p (in-list panes)])
           (define e (+ exact-end (hash-ref held p (lambda () (raw p)))))
           (values (cons (greater 0 (- (round e) end)) out) (greater end (round e)) e)))
       (reverse out)])))

;; ---- moving a divider -----------------------------------------------------------------------------------

;; Below this a collapsible pane collapses, and from this on a collapsed one opens.
(define (threshold p) (greater 1 (/ (pane-min p) 2)))
(define (floor-of p has) (if (and (pane-collapsible? p) (zero? has)) 0 (lesser has (whole (pane-min p)))))

(define (move-divider panes points i by)
  (define ps (list->vector panes)) (define had (list->vector points))
  (define grows (if (positive? by) i (add1 i)))
  (define behind (if (positive? by) (range (add1 i) (vector-length ps)) (range i -1 -1)))    ; from the divider on
  (define g (vector-ref ps grows))
  (define opens? (and (pane-collapsible? g) (zero? (vector-ref had grows))))
  (define can-take (greater 0 (- (whole (pane-max g)) (vector-ref had grows))))
  (define wants
    (let ([n (lesser (abs by) can-take)])
      (cond [(not opens?) n] [(< n (threshold g)) 0] [else (greater n (whole (pane-min g)))])))
  (define-values (left given)
    (for/fold ([left wants] [given (hasheqv)]) ([k (in-list behind)] [first? (in-sequences '(#t) (in-cycle '(#f)))])
      (define p (vector-ref ps k)) (define has (vector-ref had k))
      (define can (- has (floor-of p has)))
      (cond
        [(and first? (pane-collapsible? p) (positive? has) (> left can))
         ;; it holds what is behind it back until it has collapsed
         (define collapses? (and (< (- has left) (threshold p)) (<= has can-take)))
         (define d (if collapses? has can))
         (values (if collapses? (greater 0 (- left d)) 0) (hash-set given k d))]
        [else (define d (lesser left can)) (values (- left d) (hash-set given k d))])))
  (define total (sum (hash-values given)))
  (cond
    [(and opens? (< total (whole (pane-min g)))) points]        ; there is no room for it
    [else (for/list ([has (in-list points)] [k (in-naturals)])
            (if (= k grows) (+ has total) (- has (hash-ref given k 0))))]))

(define (divider-range panes points i)
  (define-values (p q) (values (list-ref panes i) (list-ref panes (add1 i))))
  (define-values (a b) (values (list-ref points i) (list-ref points (add1 i))))
  (define both (+ a b))
  (define (cap p) (whole (pane-max p)))
  (define lo (greater (floor-of p a) (if (infinite? (pane-max q)) 0 (- both (cap q)))))
  (define hi (lesser (- both (floor-of q b)) (cap p)))
  ;; where it stands is always within, whatever the limits say
  (values (greater 0 (lesser lo a)) (greater a (lesser hi both))))

;; Sizes change only where they must: what is as it was keeps its size, and shares stay shares, so that the window's next size
;; divides as before.
(define (panes-with panes points)
  (define room (sum points))
  (define had (share-room panes room))
  (define now
    (for/list ([p (in-list panes)] [n (in-list points)])
      (struct-copy pane p [collapsed? (and (pane-collapsible? p) (zero? n))])))
  (define sharing (for/list ([p (in-list now)] [n (in-list points)] #:when (shares? p)) (cons p n)))
  (define weights (sum (map (lambda (s) (inexact->exact (fr-weight (pane-size (car s))))) sharing)))
  (define total (max 1 (sum (map cdr sharing))))
  (define (sized all?)
    (for/list ([p (in-list now)] [n (in-list points)] [was (in-list had)])
      (cond [(pane-collapsed? p) p]
            [(shares? p) (if (and (pair? (cdr sharing)) (or all? (for/or ([p (in-list now)] [n (in-list points)] [was (in-list had)]) (and (shares? p) (not (= n was))))))
                             (struct-copy pane p [size (fr (* weights (/ (greater n 1/1000) total)))])
                             p)]
            [(or all? (not (= n was))) (struct-copy pane p [size n])]
            [else p])))
  (define few (sized #f))
  (if (equal? (share-room few room) points) few (sized #t)))
