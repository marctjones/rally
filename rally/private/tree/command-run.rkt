#lang racket/base
;; What was done: a command that ran, with the things it was given, as plain data (layer 1). A step of a work (work.rkt) keeps the runs that made it, a
;; command-log hears of every run, and a script is made of them afterwards (script.rkt). So there is no mode in which a program records.
;;
;;   (struct done number command title uses gave author time problem typed?)
;;       number    runs and the steps of works are counted together, in the order in which they began
;;       command   the command's id, or #f for a change that no command made
;;       uses      what it took: a `use` for each of its inputs (command-data.rkt)
;;       gave      the things that it gave, each as (cons kind-name key). It is known when the command is over
;;       problem   #f, or why a script can't do this again: 'by-hand, 'no-key for a thing that is known on the screen alone, 'kept-out for a command
;;                 that has #:recorded? #f
;;       typed?    a change that a program made by itself and calls this command's (call-as-command), so that one after the other comes to the last
;;   (struct use name prompt kind value shown)      kind: the name of a kind, whose key value is, or #f for what a person typed. shown: for a person
;;
;; Only the outermost command counts: what it runs in turn is its own doing, and running it again does that again. While one runs, current-runs has it.
;; What a timer or another thread does later belongs to no run, as with current-author.
;;
;;   (call-as-runs runs thunk)       what thunk changes was done by these
;;   (call-gathering-runs thunk)     what thunk gives, and a list of the runs in it, of which no log has heard
;;   (done->data r)  (data->done d author time)      as plain lists, for a step that is kept in a file
;;   (run-over! r)                   r ran to its end: whoever gathers has it now, or each log
(require racket/list racket/match "kind.rkt" "request.rkt" "signal.rkt" "owner.rkt")
(provide (struct-out done) (struct-out use) next-number done->data data->done current-runs call-as-runs call-gathering-runs run-over! tell-logs!
         (rename-out [make-log command-log]) command-log? command-log-runs command-log-clear!)

(struct use (name prompt kind value shown) #:transparent)
(struct done (number command title uses [gave #:mutable] author time problem typed?) #:transparent)

;; Without its number, author and time, which the step has or the reading gives
(define (done->data r)
  (list (done-command r) (done-title r) (for/list ([u (in-list (done-uses r))]) (list (use-name u) (use-prompt u) (use-kind u) (use-value u) (use-shown u)))
        (for/list ([g (in-list (done-gave r))]) (list (car g) (cdr g))) (done-problem r) (done-typed? r)))
;; Raises for anything else
(define (data->done d author time)
  (match d
    [(list (? symbol? id) (? string? title) (list (list (? symbol? names) (? string? prompts) (and kinds (or #f (? symbol?))) (? key-data? values) (? string? shown)) ...)
           (list (list (? symbol? gave) (? key-data? keys)) ...) (and problem (or #f 'no-key 'kept-out)) (? boolean? typed?))
     (done (next-number) id title (map use names prompts kinds values shown) (map cons gave keys) author time problem typed?)]))

(define last-number 0)
(define (next-number) (set! last-number (add1 last-number)) last-number)

;; ---- who hears of a run -------------------------------------------------------------------------------

;; gathered: a box with the runs so far, the newest first
(define (call-gathering-runs thunk)
  (define gathered (box '()))
  (define v (call-as-runs gathered thunk))
  (values v (reverse (unbox gathered))))
(define (run-over! r)
  (define around (current-gathering))
  (if around (set-box! around (cons r (unbox around))) (tell-logs! (list r))))

;; The last runs of the program's commands, the newest first, from when the log was made. here?: whether a run at this place is one of its. A log
;; that nobody holds is gone.
(struct log (runs here? limit)
  #:property prop:custom-write (lambda (l out _mode) (fprintf out "#<command-log>")))
(define command-log? log?)
(define command-log-runs log-runs)
(define logs (make-weak-hasheq))
(define (make-log #:limit [limit 200] #:here? [here? (lambda (_place) #t)])
  (define l (log (signal '() #:equal? eq?) here? limit))
  (hash-set! logs l #t)
  l)
(define (tell-logs! runs)
  (define place (current-place))
  (for ([l (in-list (hash-keys logs))])
    (run-as #f
      (lambda ()
        (when ((log-here? l) place)
          (signal-update! (command-log-runs l) (lambda (old) (let ([all (append (reverse runs) old)]) (if (> (length all) (log-limit l)) (take all (log-limit l)) all)))))))))
(define (command-log-clear! l) (signal-set! (command-log-runs l) '()))
