#lang racket/base
;; A breadcrumb (#231): the way to the place that is shown, each place on it a button that goes there.
;;
;;   (breadcrumb folders #:label folder-name #:on-go open-folder!)
;;
;; places is a list, or a signal of one, from the outermost to the one shown, which is a text and not a button. Of more than
;; #:most the first and the last ones show, and the others are in a menu between them.
(require racket/contract/base racket/list "../main.rkt" "../element.rkt" "words.rkt" "private/parts.rkt")
(provide breadcrumb)

(define breadcrumb
  (control-procedure 'breadcrumb signal-view-type #:without '(value make keep?)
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
      (define (view now)
        (define hidden (max 0 (- (length now) most)))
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
      (pass signal-view (->signal places) view))))

;; Elements with a new one from (between) between each two
(define (add-between* els between)
  (if (null? els) '() (cons (car els) (append-map (lambda (e) (list (between) e)) (cdr els)))))
