#lang racket/base
;; What a command is, declared once (layer 1; rally #653): what it is called, what it takes, and how it is reached. An element's
;; #:commands has a list of them, and the root offers each one on the things that are shown in the element: in their context menu, on
;; its keys and on a click (runtime/root/offers.rkt). controls/commands.rkt makes them, for an application.
;;
;;   takes      a list of needs, the first for what the command works on. '(): it works on nothing in particular
;;   press      #f, or the click that runs it on a thing: 'click, 'double-click, or modifiers ending in 'click, as '(meta click)
;;   start      (root given) runs it, given a list of the things that are known, and asks for the others
;;   enabled?   as an action's, or a procedure of the thing it works on that gives a boolean or an off-because: "already sent" is true of one
;;              invoice and not of another. Before there is a thing, such a command is on, and asks for one
;;   owner      whose code declared it (owner.rkt), which is whose code runs
;;
;;   (command-run-on c r given)     runs c on all the things it takes, which are checked first: for who finds them without a person
;;
;; An asked-need is no thing on the screen: (ask root title answer!) gets its value from the person, as from a dialog, and right? knows one.
;;
;; A need's accepts? says which things will do. A conversion leads from another thing to one: (to thing) gives it, or #f.
(require racket/contract/base racket/list racket/match "action.rkt" "owner.rkt" (only-in "signal.rkt" signal? signal-ref) (only-in "keys.rkt" current-key-os key-mods-on) (only-in "key-profile.rkt" keys-now))
(provide command-keys-now press/c press-is? (struct-out need) (struct-out asked-need) (struct-out conversion) (struct-out command) command-run-on command-on-things? command-ready? command-off-because command-enabled command-fits? command-on)

(struct need (accepts? prompt conversions more))
(struct asked-need need (ask right?))
(struct conversion (title from? to))
(struct command (id title takes keys enabled? press icon owner start))

(define press/c
  (flat-named-contract "'click or 'double-click, or a list of modifiers that ends in one"
                       (match-lambda
                         [(or 'click 'double-click (list (or 'shift 'control 'alt 'meta) ... (or 'click 'double-click))) #t]
                         [_ #f])))
;; Whether the click that a command names is this one: 'click or 'double-click, with these modifiers held
(define (press-is? press kind mods)
  (define all (if (pair? press) press (list press)))
  (define (on-this-system ms) (key-mods-on ms (current-key-os)))
  (and (eq? (last all) kind) (equal? (on-this-system (drop-right all 1)) (on-this-system mods))))

;; The keys that run c under the key profile in use, as action-keys-now has an action's
(define (command-keys-now c) (keys-now (and (not (command-owner c)) (command-id c)) #f (command-keys c)))
;; Whether c can run now, on a thing where there is one, and why it can't, where the program says
(define (command-ready? c [thing #f]) (enabled-value? (command-now c thing)))
(define (command-off-because c [thing #f]) (let ([v (command-now c thing)]) (and (off-because? v) v)))
(define (command-now c thing)
  (define e (command-enabled? c))
  (cond [(signal? e) (signal-ref e)]
        [(not (procedure? e)) e]
        [thing (or (perform #:default #f #:owner #f #:name 'enabled? e thing) #f)]
        [else #t]))
;; The same as what an action's #:enabled? takes
(define (command-enabled c thing) (if (procedure? (command-enabled? c)) (command-now c thing) (command-enabled? c)))
;; Whether c works on a thing that is shown, and not on nothing in particular
(define (command-on-things? c) (and (pair? (command-takes c)) (not (asked-need? (first (command-takes c))))))
;; Whether c works on this thing. The tests are asked as the program: an owner's command can only have one that the program let it use.
(define (command-fits? c thing)
  (and thing (command-on-things? c)
       (perform #:default #f #:owner #f #:name 'accepts? (need-accepts? (first (command-takes c))) thing) #t))
;; c as an action that runs it at the root r with the things given
(define (command-on c r given)
  (run-as (command-owner c)
          (lambda ()
            (action (command-id c) (command-title c) #:keys (command-keys c) #:icon (command-icon c) #:enabled? (command-enabled c (and (pair? given) (first given)))
                    #:run (lambda () ((command-start c) r given))))))
;; Raises when c is not to run now, or one of the things is not what it takes there. A conversion is a person's choice, so none is used.
(define (command-run-on c r given)
  (define takes (command-takes c))
  (define (refuse what . more) (apply raise-arguments-error 'command-run-on what "command" (command-id c) more))
  (unless (= (length given) (length takes)) (refuse "it takes another number of things" "takes" (length takes) "given" (length given)))
  (for ([n (in-list takes)] [v (in-list given)])
    (define ok? (if (asked-need? n) (asked-need-right? n) (need-accepts? n)))
    (unless (and v (run-as #f (lambda () (ok? v)))) (refuse "it does not take this thing" "given" v)))
  (define thing (and (pair? given) (first given)))
  (unless (command-ready? c thing)
    (define why (command-off-because c thing))
    (if why (refuse "it is off now" "because" (unquoted-printing-string (off-because-why why))) (refuse "it is not enabled now")))
  (perform (command-on c r given)))
