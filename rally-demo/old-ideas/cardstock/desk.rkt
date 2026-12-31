#lang racket/base
;; The desk on the screen: slips of paper where a person put them, tables among them, and a mark round those that could be one.
;;
;; It draws and hears, and changes nothing itself: a press, a drag or a key ends in one call of what the program gave it. What is dragged comes
;; to rest under or beside a slip that is near, so lining some up takes no care. Its one child is the field in which a slip is written.
(require racket/contract/base racket/list racket/match racket/string "../../../rally/main.rkt" "../../../rally/element.rkt" "../../../rally/draw.rkt" (only-in "piles.rkt" slip-width))
(provide desk desk?
         (contract-out
          [struct slip-shape ([id any/c] [text string?] [left real?] [top real?] [marks (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))])]
          [struct tray-shape ([id any/c] [name string?] [columns (listof (cons/c string? boolean?))] [rows (listof (cons/c any/c (listof string?)))] [left real?] [top real?])]
          [struct pile-shape ([ids (listof any/c)] [words string?])]
          [slip-height (->* (string?) (theme?) real?)]
          [tray-size (->* (tray-shape?) (theme?) (values real? real?))]))

(struct slip-shape (id text left top marks) #:transparent)               ; marks: from and to, of the words that a proposed fact came from
;; columns: a name, and whether it holds amounts, which stand at the right. rows: a card's id and its cells
(struct tray-shape (id name columns rows left top) #:transparent)
;; Slips that could be a table, and what their mark says
(struct pile-shape (ids words) #:transparent)

(define pad 10)
(define row-high 24)
(define head-high 34)
(define most-rows 12)
(define (body theme) (theme-type theme 'body))
(define (slip-lines theme t [marks '()])
  (define ink (theme-color theme 'text))
  (define (marked? i) (for/or ([m (in-list marks)]) (and (<= (car m) i) (< i (cdr m)))))
  (define-values (lines _)
    (for/fold ([out '()] [at 0] #:result (values (reverse out) at)) ([l (in-list (string-split t "\n" #:trim? #f))])
      (define n (string-length l))
      ;; where a mark begins or ends in this line
      (define cuts (remove-duplicates (append (list 0) (filter (lambda (i) (< 0 i n)) (sort (append-map (lambda (m) (list (- (car m) at) (- (cdr m) at))) marks) <)) (list n))))
      (define runs (for/list ([a (in-list cuts)] [b (in-list (if (= n 0) '() (cdr cuts)))]) (if (marked? (+ at a)) (styled-run (substring l a b) (body theme) (theme-color theme 'accent-text) #:underline? #t) (styled-run (substring l a b) (body theme) ink))))
      (values (cons (lay-out-text (if (null? runs) (list (styled-run " " (body theme) ink)) runs) #:width (- slip-width (* 2 pad))) out) (+ at n 1))))
  lines)
(define (slip-height t [theme light-theme]) (max 36 (ceiling (+ 16 (for/sum ([l (in-list (slip-lines theme (if (string=? "" t) " " t)))]) (text-layout-height l))))))
(define (width-of t font) (let-values ([(w _) (text-size t font)]) w))
(define (tray-widths t theme)
  (for/list ([c (in-list (tray-shape-columns t))] [i (in-naturals)])
    (+ 20 (max 40 (min 190 (ceiling (for/fold ([m (width-of (car c) (theme-type theme 'caption))]) ([r (in-list (shown-rows t))]) (max m (width-of (one-line (list-ref (cdr r) i)) (body theme))))))))))
(define (one-line t) (string-replace t "\n" " "))
(define (shown-rows t) (define rows (tray-shape-rows t)) (if (> (length rows) most-rows) (take rows most-rows) rows))
(define (more-rows t) (max 0 (- (length (tray-shape-rows t)) most-rows)))
(define (tray-size t [theme light-theme])
  (values (max 200 (+ 8 (apply + (tray-widths t theme)))) (+ head-high 22 (* row-high (+ (max 1 (length (shown-rows t))) (if (> (more-rows t) 0) 1 0))) 6)))

;; What a held press does. kind: 'move with the ids that go along, 'row for one card of a table, or 'band. x, y: where it began
(struct held (kind ids x y) #:transparent)

(define-element desk
  #:properties (properties [slips '() measure paint accessibility #:contract (listof slip-shape?)]
                           [trays '() measure paint accessibility #:contract (listof tray-shape?)]
                           [piles '() paint accessibility #:contract (listof pile-shape?)]
                           [selected '() paint accessibility #:contract (listof any/c)]
                           [editing #f measure paint]                         ; the id of the slip that the child is over
                           [shift #f paint]                                   ; (cons dx dy) while something is dragged
                           [aim #f paint]                                     ; the table that would take it
                           [band #f paint]
                           [thing-of (lambda (_) #f)]
                           ;; ids; ids dx dy; ids and a table's id; a card's id with a place; a pile's ids; a place; an id; ids
                           [on-select void] [on-move void] [on-file void] [on-take-off void] [on-pile void] [on-new void] [on-open void] [on-remove void]
                           [on-show void])                                    ; a box that the keys went to, to be scrolled to
  #:focusable? #t
  #:repaint-boundary? #t
  #:intrinsic (lambda (el)
                (define boxes (map cdr (boxes-of el)))
                (size (+ 160 (for/fold ([m 400]) ([b (in-list boxes)]) (max m (+ (first b) (third b))))) (+ 200 (for/fold ([m 800]) ([b (in-list boxes)]) (max m (+ (second b) (fourth b)))))))
  #:layout (lambda (el c)
             (define own (intrinsic-size el))
             (define s (find-slip el (property el 'editing)))
             (for ([k (in-list (element-children el))])
               (cond [s (layout-child! k (tight slip-width (+ 28 (slip-high el s)))) (place-child! k (slip-shape-left s) (slip-shape-top s))]
                     [else (layout-child! k (tight 0 0)) (place-child! k 0 0)]))
             (constraints-clamp c (size (if (constraints-bounded-w? c) (max (size-w own) (constraints-max-w c)) (size-w own)) (size-h own))))
  #:paint (lambda (el g w h) (paint-desk el g w h))
  #:hit (lambda (_el _x _y) #t)
  #:cursor (lambda (el x y) (match (at el x y) [(list 'pile _) 'pointer] [(list (or 'slip 'tray 'row) _ ...) 'grab] [_ 'default]))
  #:on-event (lambda (el e) (hear el e))
  #:semantics (lambda (_) (semantics #:role 'list #:name "Desk"))
  #:rows (lambda (el)
           (define chosen (property el 'selected))
           (define (states id) (if (member id chosen) '(selected) '()))
           (define (press id) (hasheq 'press (lambda (_) (run-callback! el 'on-select (list id)))))
           (append
            (for/list ([s (in-list (property el 'slips))])
              (vnode (slip-shape-id s) 'list-item (if (string=? "" (slip-shape-text s)) "Empty slip" (string-replace (slip-shape-text s) "\n" ", ")) #:bounds (->rect (slip-box el s)) #:presents ((property el 'thing-of) (slip-shape-id s)) #:states (states (slip-shape-id s)) #:actions (press (slip-shape-id s))))
            (for/list ([p (in-list (shown-piles el))])
              (vnode (cons 'pile (pile-shape-ids p)) 'button (pile-shape-words p) #:bounds (->rect (tag-box el p)) #:states (states (cons 'pile (pile-shape-ids p))) #:actions (hasheq 'press (lambda (_) (run-callback! el 'on-pile (pile-shape-ids p))))))
            (append*
             (for/list ([t (in-list (property el 'trays))])
               (match-define (list x y w _) (tray-box el t))
               (cons (vnode (tray-shape-id t) 'list-item (format "Table ~a, ~a" (tray-shape-name t) (cards-in t)) #:bounds (rect x y w head-high) #:presents ((property el 'thing-of) (tray-shape-id t)) #:states (states (tray-shape-id t)) #:actions (press (tray-shape-id t)))
                     (for/list ([r (in-list (shown-rows t))] [i (in-naturals)])
                       (vnode (car r) 'list-item (format "~a, in ~a" (string-join (filter (lambda (c) (not (string=? "" c))) (map one-line (cdr r))) ", ") (tray-shape-name t))
                              #:bounds (rect x (+ y (row-top i)) w row-high) #:presents ((property el 'thing-of) (car r)) #:states (states (car r)) #:actions (press (car r)))))))))
  #:active-row (lambda (el) (define chosen (property el 'selected)) (and (pair? chosen) (last chosen))))

;; ---- where things are ----

(define (cards-in t) (define n (length (tray-shape-rows t))) (if (= n 1) "1 card" (format "~a cards" n)))
(define (row-top i) (+ head-high 22 (* i row-high)))
(define (slip-high el s) (slip-height (slip-shape-text s) (or (element-theme el) light-theme)))
(define (slip-box el s) (list (slip-shape-left s) (slip-shape-top s) slip-width (slip-high el s)))
(define (tray-box el t) (define-values (w h) (tray-size t (or (element-theme el) light-theme))) (list (tray-shape-left t) (tray-shape-top t) w h))
(define (->rect b) (apply rect b))
(define (find-slip el id) (and id (findf (lambda (s) (equal? id (slip-shape-id s))) (property el 'slips))))
(define (find-tray el id) (findf (lambda (t) (equal? id (tray-shape-id t))) (property el 'trays)))
;; In the order in which they are drawn: tables lie under slips
(define (boxes-of el) (append (for/list ([t (in-list (property el 'trays))]) (cons (tray-shape-id t) (tray-box el t))) (for/list ([s (in-list (property el 'slips))]) (cons (slip-shape-id s) (slip-box el s)))))
(define (box-by-id el id)
  (or (match id [(cons 'pile _) (define p (findf (lambda (p) (equal? (cdr id) (pile-shape-ids p))) (shown-piles el))) (and p (tag-box el p))] [_ #f])
      (let ([b (assoc id (boxes-of el))]) (and b (cdr b)))
      (for*/or ([t (in-list (property el 'trays))] [i (in-value (index-where (shown-rows t) (lambda (r) (equal? id (car r)))))]) (and i (match-let ([(list x y w _) (tray-box el t)]) (list x (+ y (row-top i)) w row-high))))))
(define (in-box? b x y) (match-define (list bx by w h) b) (and (<= bx x (+ bx w)) (<= by y (+ by h))))
(define (around boxes)
  (define-values (x y) (values (apply min (map first boxes)) (apply min (map second boxes))))
  (list x y (- (apply max (map (lambda (b) (+ (first b) (third b))) boxes)) x) (- (apply max (map (lambda (b) (+ (second b) (fourth b))) boxes)) y)))
(define (shown-piles el) (if (or (property el 'shift) (property el 'editing)) '() (filter (lambda (p) (andmap (lambda (id) (find-slip el id)) (pile-shape-ids p))) (property el 'piles))))
(define (pile-box el p) (match-define (list x y w h) (around (map (lambda (id) (slip-box el (find-slip el id))) (pile-shape-ids p)))) (list (- x 8) (- y 8) (+ w 16) (+ h 16)))
(define (tag-box el p)
  (match-define (list x y _ h) (pile-box el p))
  (list x (+ y h 4) (+ 34 (ceiling (width-of (pile-shape-words p) (theme-type (or (element-theme el) light-theme) 'caption)))) 24))
(define (at el x y)
  (or (for/first ([p (in-list (shown-piles el))] #:when (in-box? (tag-box el p) x y)) (list 'pile p))
      (for/last ([s (in-list (property el 'slips))] #:when (in-box? (slip-box el s) x y)) (list 'slip (slip-shape-id s)))
      (for/last ([t (in-list (property el 'trays))] #:when (in-box? (tray-box el t) x y))
        (define i (floor (/ (- y (tray-shape-top t) (row-top 0)) row-high)))
        (define rows (shown-rows t))
        (if (< -1 i (length rows)) (list 'row (car (list-ref rows (inexact->exact i))) (tray-shape-id t)) (list 'tray (tray-shape-id t))))))

;; What the keys go through, in the order in which it is read
(define (keys-of el)
  (append (map slip-shape-id (property el 'slips)) (for/list ([p (in-list (shown-piles el))]) (cons 'pile (pile-shape-ids p)))
          (append* (for/list ([t (in-list (property el 'trays))]) (cons (tray-shape-id t) (map car (shown-rows t)))))))

;; ---- presses and keys ----

;; Where a slip that is let go near another comes to rest: under it or beside it, a little apart
(define (at-rest el ids first-id dx dy)
  (define s (find-slip el first-id))
  (cond
    [(not s) (cons dx dy)]
    [else
     (match-define (list x y w h) (slip-box el s))
     (define-values (nx ny) (values (+ x dx) (+ y dy)))
     (define others (for/list ([o (in-list (property el 'slips))] #:unless (member (slip-shape-id o) ids)) (slip-box el o)))
     (define (close? a b) (<= (abs (- a b)) 12))
     (define to
       (for/or ([b (in-list others)])
         (match-define (list bx by bw bh) b)
         (cond [(and (close? nx bx) (or (close? ny (+ by bh 8)) (close? (+ ny h 8) by))) (cons bx (if (close? ny (+ by bh 8)) (+ by bh 8) (- by h 8)))]
               [(and (close? ny by) (or (close? nx (+ bx bw 8)) (close? (+ nx w 8) bx))) (cons (if (close? nx (+ bx bw 8)) (+ bx bw 8) (- bx w 8)) by)]
               [else #f])))
     (if to (cons (- (car to) x) (- (cdr to) y)) (cons dx dy))]))
(define (hear el e)
  (define data (element-data el))
  (define hold (hash-ref data 'held #f))
  (define (let-go!) (hash-remove! data 'held) (for ([k '(shift aim band)]) (set-property! el k #f)))
  (define chosen (property el 'selected))
  (cond
    [(key-event? e) (and (eq? 'key-down (event-type e)) (on-key el e hold let-go!))]
    ;; The area that this lies in would scroll to its lower end when it gets the focus, away from what was pressed (rally #743)
    [(eq? 'focus (event-type e)) #t]
    [(not (pointer-event? e)) #f]
    [else
     (define-values (x y) (values (event-x e) (event-y e)))
     (define what (at el x y))
     (case (event-type e)
       [(pointer-down)
        (define left? (eq? 'left (pointer-event-button e)))
        (define more? (pair? (pointer-event-mods e)))
        (define (choose! id) (cond [(and more? left?) (run-callback! el 'on-select (if (member id chosen) (remove id chosen) (append chosen (list id))))] [(member id chosen) (void)] [else (run-callback! el 'on-select (list id))]))
        (when left? (claim-press! el))
        (match what
          [(list 'pile p) (when left? (run-callback! el 'on-pile (pile-shape-ids p)))]
          [(list 'row id _) (choose! id) (when left? (hash-set! data 'held (held 'row (list id) x y)))]
          [(list _ id)
           (choose! id)
           (when (and left? (not more?)) (hash-set! data 'held (held 'move (cons id (filter (lambda (o) (or (find-slip el o) (find-tray el o))) (if (member id chosen) (remove id chosen) '()))) x y)))]
          [_ (run-callback! el 'on-select '()) (when left? (hash-set! data 'held (held 'band '() x y)))])
        left?]
       [(pointer-move)
        (when hold
          (define-values (dx dy) (values (- x (held-x hold)) (- y (held-y hold))))
          (when (or (property el 'shift) (property el 'band) (> (max (abs dx) (abs dy)) 3))
            (case (held-kind hold)
              [(band) (set-property! el 'band (list (min x (held-x hold)) (min y (held-y hold)) (abs dx) (abs dy)))]
              [(row) (set-property! el 'shift (cons dx dy))]
              [else
               (define ids (held-ids hold))
               (define into (and (andmap (lambda (id) (find-slip el id)) ids) (for/last ([t (in-list (property el 'trays))] #:when (in-box? (tray-box el t) x y)) (tray-shape-id t))))
               (set-property! el 'aim into)
               (set-property! el 'shift (if into (cons dx dy) (at-rest el ids (first ids) dx dy)))])))
        #f]
       [(pointer-cancel) (when hold (let-go!)) #f]
       [(pointer-up)
        (when hold
          (define-values (shift into band) (values (property el 'shift) (property el 'aim) (property el 'band)))
          (let-go!)
          (case (held-kind hold)
            [(band) (when band (run-callback! el 'on-select (for/list ([b (in-list (boxes-of el))] #:when (over? band (cdr b))) (car b))))]
            [(row) (when (and shift (not (for/or ([t (in-list (property el 'trays))]) (and (assoc (first (held-ids hold)) (tray-shape-rows t)) (in-box? (tray-box el t) x y))))) (run-callback! el 'on-take-off (first (held-ids hold)) (- x 20) (- y 12)))]
            [else (cond [into (run-callback! el 'on-file (held-ids hold) into)] [(and shift (not (equal? shift '(0 . 0)))) (run-callback! el 'on-move (held-ids hold) (car shift) (cdr shift))])]))
        #f]
       [(click)
        (when (and (= 2 (pointer-event-clicks e)) (eq? 'left (pointer-event-button e)))
          (match what [#f (run-callback! el 'on-new x y)] [(list 'pile _) (void)] [(list _ id _ ...) (run-callback! el 'on-open id)]))
        #t]
       [else #f])]))
(define (over? a b) (match-define (list ax ay aw ah) a) (match-define (list bx by bw bh) b) (and (< ax (+ bx bw)) (< bx (+ ax aw)) (< ay (+ by bh)) (< by (+ ay ah))))

;; Tab goes from one to the next, tables' rows and marks too; the arrows move what is chosen, and Shift with up or down takes the next along
(define (on-key el e hold let-go!)
  (define chosen (property el 'selected))
  (define all (keys-of el))
  (define last-one (and (pair? chosen) (last chosen)))
  (define at (and last-one (index-of all last-one)))
  (define movable (filter (lambda (id) (or (find-slip el id) (find-tray el id))) chosen))
  (define (select! ids) (run-callback! el 'on-select ids) (when (pair? ids) (show! (last ids))) #t)
  (define (show! id) (define b (box-by-id el id)) (when b (run-callback! el 'on-show b)))
  (define (go! i) (and (< -1 i (length all)) (select! (list (list-ref all i)))))
  (define (along! by) (define i (and at (+ at by))) (and i (< -1 i (length all)) (find-slip el (list-ref all i)) (select! (append (remove (list-ref all i) chosen) (list (list-ref all i))))))
  (define (step dx dy) (and (pair? movable) (begin (run-callback! el 'on-move movable dx dy) #t)))
  (match* ((key-event-key e) (key-event-mods e))
    [('escape '()) (cond [hold (let-go!) #t] [(or (property el 'editing) (pair? chosen)) (select! '())] [else #f])]
    [(_ _) #:when (property el 'editing) #f]
    [('tab '()) (go! (if at (add1 at) 0))]
    [('tab '(shift)) (and at (go! (sub1 at)))]
    [('left '()) (step -8 0)] [('right '()) (step 8 0)] [('up '()) (step 0 -8)] [('down '()) (step 0 8)]
    [('down '(shift)) (along! 1)] [('up '(shift)) (along! -1)]
    [((or 'delete 'backspace) '()) (and (pair? chosen) (begin (run-callback! el 'on-remove chosen) #t))]
    [((or 'enter 'return) '()) (match last-one [#f #f] [(cons 'pile ids) (run-callback! el 'on-pile ids) #t] [id (run-callback! el 'on-open id) #t])]
    [(_ _) #f]))

;; ---- painting ----

(define (paint-desk el g w h)
  (define theme (element-theme el))
  (define (color name) (theme-color theme name))
  (define shift (property el 'shift))
  (define chosen (property el 'selected))
  (define hold (hash-ref (element-data el) 'held #f))
  (define moving (if (and shift hold) (held-ids hold) '()))
  (define (place id x y) (if (and shift (member id moving)) (values (+ x (car shift)) (+ y (cdr shift))) (values x y)))
  (for* ([x (in-range 24 w 24)] [y (in-range 24 h 24)]) (fill-rect! g (color 'stroke) x y 1 1))
  (for ([p (in-list (shown-piles el))])
    (match-define (list x y pw ph) (pile-box el p))
    (fill-rounded-rect! g (color-with-alpha (color 'accent) 0.07) x y pw ph 10)
    (gfx-set-smoothing! g 'smoothed)
    (stroke-path! g (color 'accent) 1.5 (path `((move 0 0) (line ,pw 0) (line ,pw ,ph) (line 0 ,ph) (close))) x y #:dash '(5 4))
    (gfx-set-smoothing! g 'aligned))
  (for ([t (in-list (property el 'trays))])
    (define-values (x y) (place (tray-shape-id t) (tray-shape-left t) (tray-shape-top t)))
    (match-define (list _ _ tw th) (tray-box el t))
    (call-with-translation g x y (lambda () (paint-tray g theme t tw th chosen (equal? (tray-shape-id t) (property el 'aim))))))
  (define (paint-slip id t x y tilt? [marks '()])
    (define sh (slip-height t theme))
    (define on? (member id chosen))
    (draw-shadow! g (list (shadow #:y (if tilt? 6 1) #:blur (if tilt? 12 3) #:color (color-with-alpha (color 'text) (if tilt? 0.25 0.18)))) x y slip-width sh 3)
    (fill-rounded-rect! g (color 'surface) x y slip-width sh 3)
    (fill-rounded-rect! g (color-with-alpha (color 'caution) 0.10) x y slip-width sh 3)
    (stroke-rounded-rect! g (color (if on? 'accent 'stroke)) (if on? 2 1) (+ x 0.5) (+ y 0.5) (- slip-width 1) (- sh 1) 3)
    (void (for/fold ([ly (+ y 8)]) ([l (in-list (slip-lines theme t marks))]) (draw-text-layout! g l (+ x pad) ly) (+ ly (text-layout-height l)))))
  (define-values (lifted lying) (partition (lambda (s) (and shift (member (slip-shape-id s) moving))) (property el 'slips)))
  (for ([s (in-list (append lying lifted))] #:unless (equal? (slip-shape-id s) (property el 'editing)))
    (define-values (x y) (place (slip-shape-id s) (slip-shape-left s) (slip-shape-top s)))
    (paint-slip (slip-shape-id s) (slip-shape-text s) x y (and shift (member (slip-shape-id s) moving) #t) (slip-shape-marks s)))
  ;; a row on its way off its table
  (when (and shift hold (eq? 'row (held-kind hold)))
    (define cells (for/or ([t (in-list (property el 'trays))]) (assoc (first moving) (tray-shape-rows t))))
    (when cells (paint-slip #f (string-join (filter (lambda (c) (not (string=? "" c))) (cdr cells)) "\n") (+ (held-x hold) (car shift) -20) (+ (held-y hold) (cdr shift) -12) #t)))
  (for ([p (in-list (shown-piles el))])
    (match-define (list x y tw th) (tag-box el p))
    (fill-rounded-rect! g (color 'accent) x y tw th 12)
    (draw-icon! g 'table (+ x 8) (+ y 5) 14 (color 'on-accent))
    (define font (theme-type theme 'caption))
    (define-values (_ fh) (text-size "x" font))
    (draw-label! g (pile-shape-words p) (+ x 26) (+ y (/ (- th fh) 2)) font (color 'on-accent))
    (when (member (cons 'pile (pile-shape-ids p)) chosen) (stroke-rounded-rect! g (color 'accent) 2 (- x 3) (- y 3) (+ tw 6) (+ th 6) 15)))
  (define band (property el 'band))
  (when band (match-let ([(list x y bw bh) band]) (fill-rect! g (color-with-alpha (color 'accent) 0.12) x y bw bh) (stroke-rect! g (color 'accent) 1 x y bw bh))))

(define (paint-tray g theme t w h chosen aimed?)
  (define (color name) (theme-color theme name))
  (define font (body theme))
  (define small (theme-type theme 'caption))
  (define-values (_a fh) (text-size "x" font))
  (define-values (_b sh) (text-size "x" small))
  (define on? (or aimed? (member (tray-shape-id t) chosen)))
  (draw-shadow! g (list (shadow #:y 1 #:blur 4 #:color (color-with-alpha (color 'text) 0.18))) 0 0 w h 8)
  (fill-rounded-rect! g (color 'surface) 0 0 w h 8)
  (when aimed? (fill-rounded-rect! g (color-with-alpha (color 'accent) 0.12) 0 0 w h 8))
  (stroke-rounded-rect! g (color (if on? 'accent 'stroke)) (if on? 2 1) 0.5 0.5 (- w 1) (- h 1) 8)
  (define strong (theme-type theme 'body-strong))
  (define cards (cards-in t))
  (define cw (width-of cards small))
  (draw-label! g (fit-text (tray-shape-name t) (- w cw 32) strong) 12 (/ (- head-high fh) 2) strong (color 'text))
  (draw-label! g cards (- w cw 12) (/ (- head-high sh) 2) small (color 'text-2))
  (define widths (tray-widths t theme))
  (define (cells! texts y high font ink)
    (define-values (_ th) (text-size "x" font))
    (for/fold ([x 4]) ([c (in-list texts)] [cw (in-list widths)] [column (in-list (tray-shape-columns t))])
      (define words (fit-text (one-line c) (- cw 16) font))
      (draw-label! g words (if (cdr column) (- (+ x cw) 8 (width-of words font)) (+ x 8)) (+ y (/ (- high th) 2)) font ink)
      (+ x cw))
    (void))
  (cells! (map car (tray-shape-columns t)) head-high 22 small (color 'text-2))
  (fill-rect! g (color 'stroke) 0 (+ head-high 22) w 1)
  (for ([r (in-list (shown-rows t))] [i (in-naturals)])
    (when (member (car r) chosen) (fill-rect! g (color-with-alpha (color 'accent) 0.18) 1 (row-top i) (- w 2) row-high))
    (cells! (cdr r) (row-top i) row-high font (color 'text)))
  (when (null? (tray-shape-rows t)) (draw-label! g "Drop a slip here" 12 (+ (row-top 0) (/ (- row-high fh) 2)) font (color 'text-2)))
  (when (> (more-rows t) 0) (draw-label! g (format "and ~a more" (more-rows t)) 12 (+ (row-top most-rows) (/ (- row-high fh) 2)) font (color 'text-2))))
