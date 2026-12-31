#lang racket/base
;; A calendar and a date picker (#239): a month of days, and a button that shows one.
;;
;;   (calendar #:value due #:on-change (lambda (d) (signal-set! due d)))
;;   (date-picker #:name "Due" #:value due #:on-change (lambda (d) (signal-set! due d)))
;;
;; A date is a racket/base date, of which only the year, month and day count; (day 2026 12 22) makes one. The arrows go by
;; day and week, Page Up and Page Down by month, Home and End to the ends of the week, and Return or a click chooses. Weeks
;; start where the person's settings say, and a screen reader says each day as a whole date.
(require racket/contract/base racket/list "../rally/main.rkt" "../rally/element.rkt" "words.rkt" "private/parts.rkt")
(provide calendar date-picker
         (contract-out [day (-> exact-integer? (integer-in 1 12) (integer-in 1 31) date?)]))

(define (day y m d) (date 0 0 0 d m y 0 0 #f 0))

;; Days since 1 January 1970 and back (Howard Hinnant's days_from_civil and civil_from_days)
(define (date->days d)
  (define-values (year month) (values (date-year d) (date-month d)))
  (define y (if (<= month 2) (sub1 year) year))
  (define era (floor (/ y 400)))
  (define yoe (- y (* era 400)))
  (define doy (+ (quotient (+ (* 153 (+ month (if (> month 2) -3 9))) 2) 5) (sub1 (date-day d))))
  (+ (* era 146097) (* yoe 365) (quotient yoe 4) (- (quotient yoe 100)) doy -719468))
(define (days->date z0)
  (define z (+ z0 719468))
  (define era (floor (/ z 146097)))
  (define doe (- z (* era 146097)))
  (define yoe (quotient (- doe (quotient doe 1460) (- (quotient doe 36524)) (quotient doe 146096)) 365))
  (define doy (- doe (- (+ (* 365 yoe) (quotient yoe 4)) (quotient yoe 100))))
  (define mp (quotient (+ (* 5 doy) 2) 153))
  (define month (+ mp (if (< mp 10) 3 -9)))
  (day (+ yoe (* era 400) (if (<= month 2) 1 0)) month (add1 (- doy (quotient (+ (* 153 mp) 2) 5)))))

;; 0 is Sunday, as first-day-of-week counts
(define (weekday d) (modulo (+ (date->days d) 4) 7))
(define (next-month y m) (if (= m 12) (day (add1 y) 1 1) (day y (add1 m) 1)))
(define (month-length y m) (- (date->days (next-month y m)) (date->days (day y m 1))))
;; The same day so many months on, or the month's last
(define (add-months d by)
  (define at (+ (* 12 (date-year d)) (sub1 (date-month d)) by))
  (define-values (y m) (values (floor (/ at 12)) (add1 (modulo at 12))))
  (day y m (min (date-day d) (month-length y m))))

(define (today) (let ([now (seconds->date (current-seconds))]) (day (date-year now) (date-month now) (date-day now))))

(define month-words '(january february march april may june july august september october november december))
(define weekday-words '(sunday monday tuesday wednesday thursday friday saturday))

;; The month of days. current: the chosen date or #f; choose!: what a choice calls.
(define (month-view current choose!)
  (define at (signal (or (signal-peek current) (today))))   ; the day the keys are on
  (define month (computed (lambda () (let ([d (signal-ref at)]) (cons (date-year d) (date-month d))))))
  (define (make shown)
    (define-values (y m) (values (car shown) (cdr shown)))
    (define first (first-day-of-week))
    (define blanks (modulo (- (weekday (day y m 1)) first) 7))
    (define (cell i el) (row #:grid-row (quotient i 7) #:grid-column (remainder i 7) #:align 'center el))
    (grid #:columns (for/list ([_ (in-range 7)]) (px 34)) #:rows (for/list ([_ (in-range 7)]) auto)
          #:roving 'horizontal #:role 'group #:name (kit-word 'days)
          (for/list ([i (in-range 7)])
            (cell i (text (kit-word (list-ref weekday-words (modulo (+ first i) 7))) #:font 'caption #:foreground 'text-2)))
          (for/list ([n (in-range 1 (add1 (month-length y m)))] #:do [(define now (date->days (today)))])
            (define this (day y m n))
            (cell (+ 6 blanks n)
                  (button (number->string n) #:key n #:name (format-date this 'full) #:style 'icon-button #:min-width 0 #:states (if (= now (date->days this)) '(current) '())
                          #:padding-x 6 #:toggle? #t
                          #:checked? (signal-map (lambda (now) (and now (= (date->days now) (date->days this)))) current)
                          #:on-change (lambda (_) (signal-set! at this) (choose! this)))))))
  (define view (signal-view month make))
  ;; the keys go to a day, and the focus with them
  (define (go! d)
    (signal-set! at d)
    (element-after-layout! view (lambda ()
                                  (define r (element-root-of view))
                                  (define to (findf (lambda (e) (equal? (element-key e) (date-day d))) (element-descendants view)))
                                  (when to (root-focus! r to)))))
  (define (by days) (lambda () (go! (days->date (+ (date->days (signal-peek at)) days)))))
  (define (months n) (lambda () (go! (add-months (signal-peek at) n))))
  (define (into-week) (modulo (- (weekday (signal-peek at)) (first-day-of-week)) 7))
  (define (title shown) (kit-word 'month-year (kit-word (list-ref month-words (sub1 (cdr shown)))) (number->string (car shown))))
  (column #:gap 6 #:align 'start
          (row #:gap 6 #:align 'center
               (icon-button 'chevron-left #:name (kit-word 'previous-month) #:action (lambda () (signal-set! at (add-months (signal-peek at) -1))))
               (text (signal-map title month) #:style-class 'heading #:live 'polite #:width 160 #:align 'center)
               (icon-button 'chevron-right #:name (kit-word 'next-month) #:action (lambda () (signal-set! at (add-months (signal-peek at) 1)))))
          (column #:keys (hash 'left (by -1) 'right (by 1) 'up (by -7) 'down (by 7) 'page-up (months -1) 'page-down (months 1)
                               'enter (lambda () (choose! (signal-peek at)))   ; a day is a toggle, which only Space presses
                               'home (lambda () ((by (- (into-week))))) 'end (lambda () ((by (- 6 (into-week))))))
                  view)))

(define-control calendar stack-type #:without '(orientation gap align)
  (properties [value #f #:contract (or/c #f date? signal?)]
              [on-change #f #:contract (or/c #f (takes/c (-> date? any)))])
  (lambda (opts pass)
    (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
    (pass column #:role 'group #:name (kit-word 'calendar) (month-view current choose!))))

(define-control date-picker stack-type #:without '(orientation gap padding align)
  (properties [value #f #:contract (or/c #f date? signal?)]
              [on-change #f #:contract (or/c #f (takes/c (-> date? any)))]
              [name #f #:contract (or/c #f string?)])
  (lambda (opts pass)
    (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
    (define name (hash-ref opts '#:name))
    (define open? (signal #f))
    (define (close!) (signal-set! open? #f))
    (define shown (signal-map (lambda (d) (if d (format-date d 'medium) (kit-word 'choose-date))) current))
    (pass row #:align-self 'start #:role 'date-field #:name (or name (kit-word 'calendar))
          (button shown #:has-popup? #t #:expanded? open?
                  #:name (signal-map (lambda (s) (if name (string-append name ", " s) s)) shown)
                  #:action (lambda () (signal-set! open? #t)))
          (popup #:open? open? #:on-dismiss close!
                 (signal-view open?
                              (lambda (now)
                                (column #:padding 8 #:role 'dialog #:name (or name (kit-word 'calendar))
                                        #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 'radius-lg)
                                        (and now (month-view current (lambda (d) (choose! d) (close!)))))))))))
