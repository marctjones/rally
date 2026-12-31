#lang racket/base
;; A command declared once (rally #653; docs/DESIGN.md section 11): what it is called, what it takes and what it does. Given to an
;; element as one of its #:commands, it is in the menu of each thing that it works on, on its keys there, and on a click when it says
;; so. A menu bar, a toolbar and a palette take actions, and command-action makes one from it.
;;
;;   (command 'hand-over "Hand over…" #:takes (list (need matter? "Hand over which matter?") (need lawyer? "To whom?"))
;;            #:keys '((meta #\h)) #:run (lambda (m l) ...))
;;       what it is reached from is the first thing it takes, where it fits; the person points at the others (ask-object.rkt), one
;;       after the other. run gets them all, and is not called when the person gives up
;;       #:enabled? is an action's, or a procedure of the first thing: (lambda (i) (if (sent? i) (off-because "This invoice is already sent") #t))
;;   (need accepts? prompt #:conversions cs #:more a)     prompt: a string, or a procedure of the things so far that gives one
;;       accepts?: a test, or a kind (tree/kind.rkt)
;;   (conversion title from? to)      (to v) leads from a thing that from? takes to another, or to #f
;;   (command-action c where)         an action: on the thing that the keyboard is on, and else it asks. (where) gives the root
;;
;; A command that an owner's code declares is asked for as ask-for-object! is: only with tests and conversions that the program let it.
(require "../base/contract.rkt" racket/list "../tree/action.rkt" "../tree/owner.rkt" "../tree/request.rkt" (only-in "../tree/element.rkt" element?) "../tree/signal.rkt" (rename-in "../tree/command.rkt" [command command*] [need need*] [conversion conversion*])
         (only-in "../tree/kind.rkt" kind? kind-name kind-test) (only-in "../tree/keys.rkt" shortcut/c) (only-in "../drawing/icon.rkt" icon-name?) "../runtime/root.rkt" (only-in "../runtime/element-services.rkt" root-explain-here!) "../runtime/shown-objects.rkt" "ask-object.rkt")
(define accepts/c (procedure-arity-includes/c 1))    ; no wrapper: a test is known by eq?
(provide
 command? command-id command-title command-help command-takes command-press command-gives need? need-prompt (rename-out [need-kind* need-kind]) conversion? current-place
 (contract-out
  [command (->* (symbol? string? #:run procedure?)
                (#:takes (listof need?) #:keys (listof shortcut/c) #:enabled? (or/c enabled/c signal? (procedure-arity-includes/c 1)) #:press (or/c #f press/c) #:icon (or/c #f icon-name?) #:help string? #:gives (or/c #f kind?) #:recorded? boolean?)
                command?) #:called (id title)]
  [need (->* ((or/c accepts/c kind?) (or/c string? procedure?)) (#:conversions (listof conversion?) #:more (or/c #f action?) #:name symbol?) need?)]
  [conversion (-> (or/c string? accepts/c) accepts/c accepts/c conversion?)]
  [command-action (-> command? (-> root?) action?)]
  [call-as-command (-> command? list? (-> any) any)]))

(define (need accepts? prompt #:conversions [conversions '()] #:more [more #f] #:name [name #f])
  (define test (if (kind? accepts?) (kind-test accepts?) accepts?))
  (check-may-ask 'need test conversions)
  (if (kind? accepts?) (kind-need test prompt conversions more accepts? (or name (kind-name accepts?))) (need* test prompt conversions more)))
;; The kind that a need was given, or #f for one with a test alone
(define (need-kind* n) (and (kind-need? n) (kind-need-kind n)))
(define (conversion title from? to)
  (check-program 'conversion)
  (conversion* title from? to))

(define (command id title #:takes [takes '()] #:keys [keys '()] #:enabled? [enabled? #t] #:press [press #f] #:icon [icon #f] #:help [help ""] #:gives [gives #f] #:recorded? [recorded? #t] #:run run)
  (unless (procedure-arity-includes? run (length takes))
    (raise-arguments-error 'command "#:run has to take as many things as the command does" "command" id "things" (length takes) "run" run))
  (when (and press (or (null? takes) (asked-need? (first takes))))
    (raise-arguments-error 'command "a click runs a command on a thing, so one with #:press has to take one" "command" id))
  (when (and (procedure? enabled?) (not (signal? enabled?)))
    (when (or (null? takes) (asked-need? (first takes)))
      (raise-arguments-error 'command "a command whose #:enabled? is a procedure of a thing has to take one" "command" id))
    (check-program 'command))      ; it is asked of things that nobody chose
  (define (start r place given)
    (define n (length given))
    (define (say! why) (when r (root-explain-here! r why)))
    (cond
      [(and (pair? given) (not (command-ready? self (first given) place)))
       ;; a thing that the person chose, on which it can't run
       (define why (command-off-because self (first given) place))
       (when why (say! why))]
      [(= n (length takes)) (let ([said (run-command self place given)]) (when (off-because? said) (say! said)) said)]
      [(not r) (raise-arguments-error 'command "it takes more than it was given, and there is no window to ask in" "command" id "takes" (length takes) "given" n)]
      [else
       (define next (list-ref takes n))
       (define p (need-prompt next))
       (define title (if (procedure? p) (apply p given) p))
       (define (go-on v) (start r place (append given (list v))))
       (if (asked-need? next)
           ((asked-need-ask next) r title go-on)
           (ask-for-object! r (need-accepts? next) #:prompt title #:conversions (need-conversions next) #:more (need-more next)
                            #:on-answer (lambda (v) (when v (go-on v)))))]))
  (define self
   (command* id title (for/list ([k (in-list keys)]) (if (list? k) k (list k))) (if (and (procedure? enabled?) (not (signal? enabled?))) #t enabled?)
             (lambda () (let ([place (current-place)]) (go self (root-at place) place))) 'none icon #f (current-owner)
             takes press help enabled? start run gives recorded?))
  self)
;; The root that a place is in, or #f
(define (root-at place) (cond [(root? place) place] [(element? place) (element-root-of place)] [else #f]))
(define (go c r place)
  ;; an action that an owner's code can run by itself, with nobody choosing: that one always asks
  (define on (and r (command-on-things? c) (not (command-owner c)) (run-as #f (lambda () (focused-object r (lambda (v) (command-fits? c v)))))))
  ((command-start c) r place (if on (list (shown-object-value on)) '())))

(define (command-action c where)
  (define by (current-owner))
  (define (go r)
    ;; an action that an owner's code made it can run by itself, with nobody choosing: that one always asks
    (define on (and (not by) (command-on-things? c) (run-as #f (lambda () (focused-object r (lambda (v) (command-fits? c v)))))))
    ((command-start c) r r (if on (list (shown-object-value on)) '())))
  (run-as (command-owner c)
          (lambda ()
            (action (command-id c) (command-title c) #:keys (command-keys c) #:icon (command-icon c) #:enabled? (command-enabled c #f #f)
                    #:run (lambda () (go (where)))))))
