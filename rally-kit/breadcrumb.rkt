#lang racket/base
;; A breadcrumb (#231): the way to the place that is shown, each place on it a button that goes there.
;;
;;   (breadcrumb folders #:label folder-name #:on-go open-folder!)
;;
;; places is a list, or a signal of one, from the outermost to the one shown, which is a text and not a button. Of more than
;; #:most, or more than there is width for, the first and the last ones show, and the others are in a menu between them.
(require racket/contract/base racket/list "../main.rkt" "../element.rkt" "words.rkt" "private/parts.rkt")
(provide breadcrumb)

;; Tells on-room how wide its child would be and how much room it has, after each layout. It says it is as wide as
;; the widest the child has been, so that a parent which sizes it by its content offers that room again.
(define-element fit
  #:properties (properties [on-room #f] [widest 0 measure])
  #:intrinsic (lambda (el)
                (define s (intrinsic-size (car (element-children el))))
                (size (max (property el 'widest) (size-w s)) (size-h s)))
  #:min-content (lambda (el) 0)
  #:layout (lambda (el c)
             (define child (car (element-children el)))
             (define natural (size-w (intrinsic-size child)))
             (define taken (layout-child! child c))
             (place-child! child 0 0)
             (define room (constraints-max-w c))
             (element-after-layout! el (lambda () ((property el 'on-room) el natural room)))
             taken))

(define breadcrumb
  (control-procedure 'breadcrumb fit-type #:without '(on-room widest)
    (properties [label values #:contract (takes/c (-> any/c string?))]
                [on-go #f #:contract (or/c #f (takes/c (-> any/c any)))]
                [most 4 #:contract (and/c exact-integer? (>=/c 2))]
                [name #f #:contract (or/c #f string?)])
    (lambda (opts pass places)
      (define label (hash-ref opts '#:label))
      (define on-go (hash-ref opts '#:on-go))
      (define most (hash-ref opts '#:most))
      (define (go! place) (when on-go (on-go place)))
      (define (crumb place) (button (label place) #:style-class 'subtle #:min-width 0 #:padding-x 6 #:action (lambda () (go! place))))
      (define all (->signal places))
      (define room-for (signal most))   ; how many places there is width for
      (define shown-count (computed (lambda () (min most (signal-ref room-for) (max 2 (length (signal-ref all)))))))
      ;; how wide it was with each number of places, for the places it has now
      (define widths (make-hash))
      (define measured #f)
      (define (on-room el natural room)
        (define now (signal-peek all))
        (define n (signal-peek shown-count))
        (unless (equal? now measured) (hash-clear! widths) (set! measured now))
        (hash-set! widths n natural)
        (define widest (for/fold ([m 0]) ([w (in-hash-values widths)]) (max m w)))
        (unless (= widest (property el 'widest)) (set-property! el 'widest widest))
        (cond [(and (> natural (+ room 0.5)) (> n 2)) (signal-set! room-for (sub1 n))]
              [(and (< n (min most (length now))) (<= (hash-ref widths (add1 n) +inf.0) room)) (signal-set! room-for (add1 n))]
              ;; other places: try them all again
              [(and (< n (min most (length now))) (not (hash-ref widths (add1 n) #f))) (signal-set! room-for (add1 n))]))
      (define (view key)
        (define-values (now count) (values (car key) (cdr key)))
        (define hidden (max 0 (- (length now) count)))
        (define-values (start others) (if (zero? hidden) (values '() now) (split-at now 1)))
        (define shown (drop others hidden))
        (define crumbs
          (append (map crumb start)
                  (if (zero? hidden) '() (list (more (take others hidden))))
                  (if (null? shown) '() (map crumb (drop-right shown 1)))
                  (if (null? shown) '() (let ([here (label (last shown))])
                                          (list (text here #:style-class 'heading #:name (kit-word 'current here)))))))
        ;; the chevrons turn by themselves where the direction is right to left
        (apply row #:role 'group #:name (or (hash-ref opts '#:name) (kit-word 'path)) #:gap 2 #:align 'center
               (add-between* crumbs (lambda () (icon 'chevron-right #:size 12 #:foreground 'text-2)))))
      (define (more places)
        (define open? (signal #f))
        (define (close!) (signal-set! open? #f))
        (row (icon-button 'more-horizontal #:name (kit-word 'more-places) #:has-popup? #t #:expanded? open?
                          #:action (lambda () (signal-set! open? #t)))
             (popup #:open? open? #:on-dismiss close!
                    (menu (for/list ([p (in-list places)] [i (in-naturals)])
                            (action (string->symbol (format "place-~a" i)) (regexp-replace* #rx"&" (label p) "\\&\\&")
                                    #:run (lambda () (go! p))))
                          #:on-close close!))))
      (pass fit #:on-room on-room
            (signal-view (computed (lambda () (cons (signal-ref all) (signal-ref shown-count)))) view)))))

;; Elements with a new one from (between) between each two
(define (add-between* els between)
  (if (null? els) '() (cons (car els) (append-map (lambda (e) (list (between) e)) (cdr els)))))
