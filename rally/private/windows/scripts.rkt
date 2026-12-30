#lang racket/base
;; rally/scripts, for a program (layer 8): what was done in it, made into scripts, and scripts made into commands. What a script is and how it runs is in
;; tree/script.rkt; here is what needs an app's window or asks a person.
;;
;;   (steps-done opened)                  a signal: what was done in an app's window, the newest first
;;   (steps-done log state)               the same for a program that is no app: its command-log and its work, either of which can be #f
;;   (script->command s commands)         a command whose needs are what the script asks for. The first thing that it asks for is the thing that the
;;                                        keyboard is on, or that the command was chosen for, as with every command
;;   (script-result s commands opened)    the value that it would lead to, with nothing changed, for commands made by change-command
(require "../base/contract.rkt" racket/list "../base/record.rkt" "app.rkt" "../tree/action.rkt" "../tree/kind.rkt" "../tree/request.rkt" "../tree/signal.rkt" "../tree/work.rkt"
         "../tree/command-run.rkt" "../tree/command-data.rkt" "../tree/script.rkt" "../controls/commands.rkt" (only-in "../controls/ask-record.rkt" value-need as-said said->value)
         (only-in "../tree/command.rkt" need-conversions need-more kind-need-name kind-need? asked-need? asked-need-declaration command-ready? command-off-because)
         (only-in "../tree/keys.rkt" shortcut/c) (only-in "../drawing/icon.rkt" icon-name?))
(define work/c (or/c #f signal? (-> any/c (or/c #f signal?))))
(define given/c (hash/c symbol? any/c))
(define off/c (flat-named-contract 'off-because? off-because?))
(provide
 script? script-name script-id
 (contract-out
  [command-log (->* () (#:limit exact-positive-integer? #:here? (-> any/c any/c)) command-log?)]
  [command-log? (-> any/c boolean?)]
  [command-log-clear! (-> command-log? any)]
  [steps-done (->* ((or/c opened? command-log? #f)) ((or/c #f signal?)) signal?)]
  [rename done? done-step? (-> any/c boolean?)]
  [rename done-title done-step-title (-> done? string?)]
  [rename done-command done-step-command (-> done? (or/c #f symbol?))]
  [rename done-author done-step-author (-> done? any/c)]
  [rename done-time done-step-time (-> done? real?)]
  [done-step-shown (-> done? (listof string?))]
  [steps->script (-> string? (listof done?) script?)]
  [script-parts (-> script? (listof part?))]
  [rename part? script-part? (-> any/c boolean?)]
  [rename part-name script-part-name (-> part? symbol?)]
  [rename part-prompt script-part-prompt (-> part? string?)]
  [rename part-shown script-part-shown (-> part? string?)]
  [rename part-ask? script-part-ask? (-> part? boolean?)]
  [script-ask (-> script? symbol? boolean? script?)]
  [script-problems (-> script? (listof command?) (listof (cons/c exact-nonnegative-integer? string?)))]
  [rename script-run* script-run (->* (script? (listof command?) any/c) (#:with given/c #:work work/c #:author any/c) any)]
  [script->command (->* (script? (or/c (listof command?) (-> (listof command?))))
                        (#:id symbol? #:title string? #:keys (listof shortcut/c) #:icon (or/c #f icon-name?) #:help string? #:work work/c #:author (-> any/c))
                        command?)]
  [script-result (->* (script? (listof command?) opened?) (#:with given/c) any)]
  [script->data (-> script? hash?)]
  [data->script (-> any/c script?)]
  [commands->data (-> (listof command?) (listof hash?))]))

(define (steps-done where [state #f])
  (define-values (log s) (if (opened? where) (values (opened-log where) (opened-work where)) (values where state)))
  (computed (lambda () (work-done (and s (signal-ref s)) (if log (signal-ref (command-log-runs log)) '())))))
(define (done-step-shown d) (map use-shown (done-uses d)))

(define (work-at place) (let ([o (opened-at place)]) (and o (opened-work o))))
(define (work-for w place) (if (and (procedure? w) (not (signal? w))) (w place) w))
(define (script-run* s commands place #:with [with (hasheq)] #:work [w work-at] #:author [author (current-author)])
  (script-run s commands place #:with with #:work (work-for w place) #:author author))

(define (script-result s commands o #:with [with (hasheq)])
  (unless (opened-work o) (raise-arguments-error 'script-result "the app has no #:start, so there is no value to change" "window" o))
  (define other (for/first ([st (in-list (script-steps s))] #:do [(define c (command-called commands (step-command st)))] #:when (and c (not (change-command? c)))) c))
  (when other (raise-arguments-error 'script-result "one of its commands was not made by change-command, so nobody knows what it would do" "command" (command-id other) "script" s))
  (define trial (opened-on-trial o))
  (define-values (said _runs) (call-gathering-runs (lambda () (script-run s commands trial #:with with #:work (opened-work trial)))))
  (if (off-because? said) said (work-value (signal-peek (opened-work trial)))))

;; ---- a script as a command ------------------------------------------------------------------------------

;; What it asks for, the things before what is typed, so that the first can be the thing it is chosen for. Each is the need of the command that uses it
;; first, with the part's name. to-data: from what the need gives to what the script is given
(struct asked (part wants to-data))
(define (askings s commands)
  (define all
    (for/list ([p (in-list (script-parts s))] #:when (part-ask? p))
      (define-values (c input)
        (for*/fold ([c #f] [input #f]) ([st (in-list (script-steps s))] [(k v) (in-hash (step-with st))] #:when (equal? v (from-part (part-name p))) #:final #t)
          (values (command-called commands (step-command st)) k)))
      (and c (asking p c input))))
  (define-values (things typed) (partition (lambda (a) (kind-need? (asked-wants a))) (filter values all)))
  (append things typed))
(define (asking p c input)
  (define name (part-name p))
  (for/or ([n (in-list (command-takes c))])
    (cond
      [(and (kind-need? n) (eq? input (kind-need-name n)))
       (define k (need-kind n))
       (asked p (need k (part-prompt p) #:conversions (need-conversions n) #:more (need-more n) #:name name) (lambda (v) (kind-key k v)))]
      [(asked-need? n)
       (define field (findf (lambda (f) (eq? input (record-part-key f))) (record-declaration-fields (asked-need-declaration n))))
       (define k (and field (record-part-kind field)))
       (define last (and field (said->value k (part-value p))))
       (and field (asked p (value-need name (part-prompt p) k #:default (and last (lambda () (unbox last)))) (lambda (v) (as-said k v))))]
      [else #f])))

(define (script->command s commands #:id [id (script-id s)] #:title [title #f] #:keys [keys '()] #:icon [icon #f] #:help [help ""] #:work [w work-at] #:author [who current-author])
  (define (known) (if (procedure? commands) (commands) commands))
  (define now (known))
  (define problems (script-problems s now))
  (define asks (if (pair? problems) '() (askings s now)))
  (define said (or title (if (null? asks) (script-name s) (string-append (script-name s) "\u2026"))))
  (cond
    ;; one that was saved by another version of the program is still there, and says what is wrong with it
    [(pair? problems) (command id said #:keys keys #:icon icon #:help help #:enabled? (off-because (cdr (first problems))) #:run void)]
    [else
     (define needs (map asked-wants asks))
     (define begins (begins-with s now asks))
     (command id said #:takes needs #:keys keys #:icon icon #:help help #:gives (command-gives (command-called now (step-command (last (script-steps s)))))
              #:enabled? (if begins (lambda (thing) (or (command-off-because begins thing) (command-ready? begins thing))) #t)
              #:run (procedure-reduce-arity
                     (lambda things
                       (script-run* s (known) (current-place) #:work w #:author (who)
                                    #:with (for/hasheq ([a (in-list asks)] [v (in-list things)]) (values (part-name (asked-part a)) ((asked-to-data a) v)))))
                     (length needs)))]))
;; The command of the first step, when it works on the first thing that is asked for: it knows whether it can
(define (begins-with s commands asks)
  (define first-step (first (script-steps s)))
  (define c (command-called commands (step-command first-step)))
  (define n (and (pair? (command-takes c)) (first (command-takes c))))
  (and (pair? asks) (kind-need? (asked-wants (first asks))) (kind-need? n)
       (equal? (hash-ref (step-with first-step) (kind-need-name n) #f) (from-part (part-name (asked-part (first asks)))))
       c))
