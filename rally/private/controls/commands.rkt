#lang racket/base
;; A command declared once (rally #653; docs/DESIGN.md section 11): what it is called, what it takes and what it does. Given to an
;; element as one of its #:commands, it is in the menu of each thing that it works on, on its keys there, and on a click when it says
;; so. A menu bar, a toolbar and a palette take actions, and command-action makes one from it.
;;
;;   (command 'hand-over "Hand over…" #:takes (list (need matter? "Hand over which matter?") (need lawyer? "To whom?"))
;;            #:keys '((meta #\h)) #:run (lambda (m l) ...))
;;       what it is reached from is the first thing it takes, where it fits; the person points at the others (ask-object.rkt), one
;;       after the other. run gets them all, and is not called when the person gives up
;;   (need accepts? prompt #:conversions cs #:more a)     prompt: a string, or a procedure of the things so far that gives one
;;   (conversion title from? to)      (to v) leads from a thing that from? takes to another, or to #f
;;   (command-action c where)         an action: on the thing that the keyboard is on, and else it asks. (where) gives the root
;;
;; A command that an owner's code declares is asked for as ask-for-object! is: only with tests and conversions that the program let it.
(require "../base/contract.rkt" racket/list "../tree/action.rkt" "../tree/owner.rkt" "../tree/signal.rkt" (rename-in "../tree/command.rkt" [command command*] [need need*] [conversion conversion*])
         (only-in "../tree/keys.rkt" key-spec/c) (only-in "../drawing/icon.rkt" icon-name?) "../runtime/root.rkt" "../runtime/shown-objects.rkt" "ask-object.rkt")
(define accepts/c (procedure-arity-includes/c 1))    ; no wrapper: a test is known by eq?
(define press-kind/c (or/c 'click 'double-click))
(define press/c (or/c #f press-kind/c (cons/c (or/c 'meta 'control 'alt 'shift) (listof (or/c 'meta 'control 'alt 'shift press-kind/c)))))
(provide
 command? command-id command-title need? conversion?
 (contract-out
  [command (->* (symbol? string? #:run procedure?)
                (#:takes (listof need?) #:keys (listof key-spec/c) #:enabled? (or/c boolean? signal?) #:press press/c #:icon (or/c #f icon-name?))
                command?)]
  [need (->* (accepts/c (or/c string? procedure?)) (#:conversions (listof conversion?) #:more (or/c #f action?)) need?)]
  [conversion (-> (or/c string? accepts/c) accepts/c accepts/c conversion?)]
  [command-action (-> command? (-> root?) action?)]))

(define (need accepts? prompt #:conversions [conversions '()] #:more [more #f])
  (check-may-ask 'need accepts? conversions)
  (need* accepts? prompt conversions more))
(define (conversion title from? to)
  (check-program 'conversion)
  (conversion* title from? to))

(define (command id title #:takes [takes '()] #:keys [keys '()] #:enabled? [enabled? #t] #:press [press #f] #:icon [icon #f] #:run run)
  (unless (procedure-arity-includes? run (length takes))
    (raise-arguments-error 'command "#:run has to take as many things as the command does" "command" id "things" (length takes) "run" run))
  (when (and (pair? press) (not (and (memq (last press) '(click double-click)) (andmap (lambda (m) (memq m '(meta control alt shift))) (drop-right press 1)))))
    (raise-argument-error 'command "modifiers and then 'click or 'double-click" press))
  (when (and press (null? takes))
    (raise-arguments-error 'command "a click runs a command on a thing, so one with #:press has to take one" "command" id))
  (define (start r given)
    (define n (length given))
    (cond
      [(= n (length takes)) (apply run given)]
      [else
       (define next (list-ref takes n))
       (define p (need-prompt next))
       (ask-for-object! r (need-accepts? next) #:prompt (if (procedure? p) (apply p given) p) #:conversions (need-conversions next) #:more (need-more next)
                        #:on-answer (lambda (v) (when v (start r (append given (list v))))))]))
  (command* id title takes (for/list ([k (in-list keys)]) (if (list? k) k (list k))) enabled? press icon (current-owner) start))

(define (command-action c where)
  (define by (current-owner))
  (define (go r)
    ;; an action that an owner's code made it can run by itself, with nobody choosing: that one always asks
    (define on (and (not by) (pair? (command-takes c)) (run-as #f (lambda () (focused-object r (lambda (v) (command-fits? c v)))))))
    ((command-start c) r (if on (list (shown-object-value on)) '())))
  (run-as (command-owner c)
          (lambda ()
            (action (command-id c) (command-title c) #:keys (command-keys c) #:icon (command-icon c) #:enabled? (command-enabled? c)
                    #:run (lambda () (go (where)))))))
