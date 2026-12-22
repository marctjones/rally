#lang racket/base
;; task-view (layer 4; docs/DESIGN.md §5, "Lifetimes"; rally #140): shows the result of slow work, and
;; what stands in for it until it is there. The window stays live meanwhile.
;;
;;   (task-view path read-summary
;;              #:pending (lambda () (text "Reading…"))
;;              #:done summary-view
;;              #:failed (lambda (e) (text (exn-message e))))
;;
;; (work input) runs on a thread of its own, a parallel one, for the value the signal holds. When that
;; changes, or the view leaves its root, the run is cancelled: its thread, ports and processes end, and
;; nothing it had to say arrives. A view that comes back runs the work again only if it had not
;; finished for the input there is.
;;
;; With #:keep-last? the last result stays until the next one is there, in place of the pending view:
;; for a preview that follows typing.
(require racket/contract/base
         "../private/element-author.rkt" (only-in "../private/element.rkt" own-signal!) "../signal.rkt" "../invoker.rkt" "../elements/signal-view.rkt" "base.rkt")
(provide task-view)

;; kind: 'pending, 'done (value: what the work gave) or 'failed (value: what it raised)
(struct outcome (kind value) #:transparent)
(define waiting (outcome 'pending #f))
(define no-input (string->uninterned-symbol "no-input"))

(define task-view
  (control-procedure 'task-view signal-view-type
    (properties [pending #f #:required #:contract (takes/c (-> (or/c element? inputs?)))]
                [done #f #:required #:contract (takes/c (-> any/c (or/c element? inputs?)))]
                [failed #f #:required #:contract (takes/c (-> any/c (or/c element? inputs?)))]
                [keep-last? #f])
    (lambda (opts pass input work)
      (unless (signal? input) (raise-argument-error 'task-view "signal?" 0 input work))
      (unless (and (procedure? work) (procedure-arity-includes? work 1))
        (raise-argument-error 'task-view "(-> any/c any/c)" 1 input work))
      (define pending (hash-ref opts '#:pending))
      (define done (hash-ref opts '#:done))
      (define failed (hash-ref opts '#:failed))
      (define keep-last? (hash-ref opts '#:keep-last? #f))
      ;; the last run that finished: (cons its input, its outcome)
      (define finished (signal (cons no-input waiting) #:equal? eq?))
      (define (current? last i) (eq? (car last) i))
      (define shown
        (signal-map (lambda (last i)
                      (if (or (current? last i) (and keep-last? (eq? (outcome-kind (cdr last)) 'done))) (cdr last) waiting))
                    finished input))
      (define ran #f)   ; the last run of this view's own that finished, as finished is
      (define el
       (pass signal-view shown
             (lambda (o)
               (case (outcome-kind o)
                 [(pending) (pending)]
                 [(done) (done (outcome-value o))]
                 [else (failed (outcome-value o))]))))
      ;; made again from changed code, it shows what the one before did until its own run, of the new work, is there
      (own-signal! el 'finished finished)
      (while-attached! el
       (lambda ()
         (define cancel! void)
         (define (run! i)
           (cancel!)
           (set! cancel! void)
           (unless (and ran (current? ran i))
             (set! cancel! (start-run work i (lambda (o) (set! ran (cons i o)) (signal-set! finished ran))))))
         (define stop (signal-observe! input run!))
         (invoke-callback (lambda () (run! (signal-peek input))))     ; an input that fails is reported
         (lambda () (stop) (cancel!)))))))

;; Runs (work i) under a custodian of its own and calls tell! with its outcome on the interface thread.
;; Gives the procedure that cancels it. What the work opened is closed when it ends, either way.
(define (start-run work i tell!)
  (define c (make-custodian))
  (define answer (signal #f #:equal? eq?))
  (define (end!) (stop) (custodian-shutdown-all c))
  (define stop (signal-observe! answer (lambda (o) (end!) (tell! o))))
  (parameterize ([current-custodian c] [current-subprocess-custodian-mode 'kill])
    (thread #:pool 'own
            (lambda ()
              (signal-post! answer (with-handlers ([void (lambda (e) (outcome 'failed e))])
                                     (outcome 'done (work i)))))))
  end!)
