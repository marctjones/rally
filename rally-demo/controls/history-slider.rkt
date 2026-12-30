#lang racket/base
;; The history slider (#362): drag back through the changes that led to what is shown, and see who made each one.
;;
;;   (define then (signal #f))     ; a moment, or #f for the present
;;   (history-slider document #:on-show (lambda (m) (signal-set! then m)))
;;   (text-view (signal-map (lambda (d m) (if m (history-moment-value m) d)) document then)
;;              #:read-only? (signal-map history-moment? then) ...)
;;
;; Its right end is the present and its left end the start. #:on-show is given the moment to show: its value is an editor
;; state, or whatever the history is of, and mark-places of the change-places of its history-moment-back marks what was done then.
;; It changes nothing itself: the past is to look at, and the application goes on with the present.
;;
;; A recorded undo is a change like another here, since what was shown then is what it left. While the past is shown others
;; may go on editing; the slider then stays at its change, and what is shown stays as it was given.
;;
;; Made of Rally's public names alone (rally #635): a program that wants it copies this file.
(require racket/contract/base racket/list racket/stream "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/element.rkt")
(provide history-slider)

(define (history-in v) (if (editor-state? v) (state-history v) (car v)))
(define (step-label h step) (format "~a" (or (history-node-label h step) "Edit")))
(define (source-name source) (if (eq? source 'person) "You" (format "~a" source)))

(define-control history-slider stack-type #:without '(orientation)
  (properties [on-show #f #:required #:contract (takes/c (-> (or/c #f history-moment?) any))]
              [who source-name #:contract (takes/c (-> any/c string?))]
              [when #f #:contract (or/c #f (takes/c (-> real? string?)))])
  (lambda (opts pass current)
    (define-values (on-show who time-of) (values (hash-ref opts '#:on-show) (hash-ref opts '#:who) (hash-ref opts '#:when)))
    (define now (if (signal? current) current (signal current)))
    (define path (signal-map (lambda (v) (history-path (history-in v))) now))     ; newest first, the start last
    (define at (signal #f))                                                       ; the step shown, #f for the present
    (define (last-place steps) (sub1 (length steps)))
    ;; how many changes back it is: 0 when the step is gone, as at the present
    (define (back-to steps step) (or (and step (index-of steps step eqv?)) 0))
    ;; the way back from the value it was last asked for, whose values are kept while that is the current one
    (define walked #f)
    (define way #f)
    (define (moment-back-by k)
      (define v (signal-peek now))
      (unless (eq? v walked)
        (set! walked v)
        (set! way (if (editor-state? v) (state-past v) (history-past (car v) (cdr v)))))
      ;; the last there is, where the way ends early
      (for/last ([_ (in-range (add1 k))] [m (in-stream way)]) m))
    (define (show! place)
      (define k (- (last-place (signal-peek path)) place))
      (define m (and (positive? k) (moment-back-by k)))
      (signal-set! at (and m (history-moment-step m)))
      (on-show m))
    ;; Who and what, for the change k back; no change made the start.
    (define (describe v steps k)
      (define h (history-in v))
      (define step (list-ref steps k))
      (cond
        [(= k (last-place steps)) "The beginning"]
        [else
         (define what (step-label h step))
         (string-append (let ([by (history-node-author h step)]) (if (author? by) (author-name by) (who (history-node-source h step)))) ": "
                        (if (pair? (history-node-undoes h step)) (string-append "Undo of " what) what)
                        (if time-of (string-append ", " (time-of (history-node-time h step))) ""))]))
    (define place (signal-map (lambda (steps step) (- (last-place steps) (back-to steps step))) path at))
    (define el
      (pass column #:role 'group #:name "History" #:gap 4
            (slider #:name "History" #:min 0 #:max (signal-map last-place path) #:step 1 #:value place
                    #:enabled? (signal-map (lambda (steps) (positive? (last-place steps))) path)
                    #:format (lambda (n)
                               (define steps (signal-peek path))
                               (describe (signal-peek now) steps (max 0 (- (last-place steps) (inexact->exact (round n))))))
                    #:on-change (lambda (n) (show! (inexact->exact (round n)))))
            (row #:gap 10
                 (text (signal-map (lambda (v steps step) (describe v steps (back-to steps step))) now path at) #:grow 1 #:wrap? #t)
                 (text (signal-map (lambda (steps place) (format "~a of ~a" place (last-place steps))) path place)
                       #:style-class 'secondary))))
    ;; a step that has left the way to the present, by an undo, cannot be shown any longer
    (while-attached! el
      (lambda ()
        (signal-observe! path (lambda (steps)
                                (define step (signal-peek at))
                                (when (and step (not (memv step steps))) (signal-set! at #f) (on-show #f))))))
    el))
