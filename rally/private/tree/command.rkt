#lang racket/base
;; What a command is, declared once (layer 1; rally #653): what it is called, what it takes, and how it is reached. An element's
;; #:commands has a list of them, and the root offers each one on the things that are shown in the element: in their context menu, on
;; its keys and on a click (runtime/root/offers.rkt). controls/commands.rkt makes them, for an application.
;;
;;   takes      a list of needs, the first for what the command works on. '(): it works on nothing in particular
;;   press      #f, or the click that runs it on a thing: 'click, 'double-click, or modifiers ending in 'click, as '(meta click)
;;   start      (root place given) runs it from place, given a list of the things that are known, and asks for the others at root
;;   do         what the program does with the things
;;   gives      #f, or the kind of the thing, or of the things in the list, that do gives: a script and a door's client get those by it
;;   enabled?   as an action's, or a procedure of the thing it works on that gives a boolean or an off-because: "already sent" is true of one
;;              invoice and not of another. Before there is a thing, such a command is on, and asks for one
;;   recorded?  whether a script may do it again with what it was given (command-run.rkt). #f for one that takes a secret, or that means nothing later
;;   owner      whose code declared it (owner.rkt), which is whose code runs
;;
;;   (command-run-on c place given)     runs c on all the things it takes, which are checked first: for who finds them without a person. It gives what
;;                                      the program's procedure gives, or an off-because when it did not run
;;   (run-command c place given)        the same, for things that are known to fit: the one way in which every command is run
;;
;; What is shown may be an old copy of a thing. So a thing of a kind that has keys (kind.rkt) is looked up again before a command asks whether it is on, and
;; before it runs. One that is gone is a reason not to run.
;;
;; An asked-need is no thing on the screen: (ask root title answer!) gets its value from the person, as from a dialog, and right? knows one. When
;; they give none, answer! is not called.
;;
;; A need's accepts? says which things will do. A conversion leads from another thing to one: (to thing) gives it, or #f.
(require racket/contract/base racket/list racket/match "action.rkt" "kind.rkt" "request.rkt" "../base/words.rkt" "owner.rkt" "command-run.rkt" (only-in "signal.rkt" signal? signal-ref) (only-in "keys.rkt" current-key-os key-mods-on))
(provide press/c press-is? (struct-out need) (struct-out kind-need) (struct-out asked-need) (struct-out conversion) (struct-out command) command-id command-title command-keys command-icon command-owner command-enabled? run-command command-run-on command-on-things? command-ready? command-off-because command-enabled command-fits? command-on gone command-recorded? call-as-command plain-title)

(struct need (accepts? prompt conversions more))
(struct kind-need need (kind name))      ; for a thing of a kind (kind.rkt), whose test is accepts?. name: what a script and a request call it
;; declaration: the record's (base/record.rkt) that is asked for, and check: as record-need's. (value record): what the command gets of it
;; uses: from what the command got, a `use` (command-run.rkt) for each part, in the words that command-run-with takes
(struct asked-need need (ask right? declaration check value uses))
(struct conversion (title from? to))
;; A command is an action (rally #706), so it goes wherever one goes. As one it works on the thing that the keyboard is on where it is run, and asks for
;; what else it takes. on?: its #:enabled? as it was given, since the action's is asked without a thing. run: the program's
(struct command action* (takes press help on? start do gives recorded?)
  #:property prop:custom-write (lambda (c out _mode) (fprintf out "#<command ~a ~s>" (action*-id c) (action*-title c))))
(define command-id action*-id) (define command-title action*-title) (define command-keys action*-keys)
(define command-icon action*-icon) (define command-owner action*-owner) (define command-enabled? command-on?)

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

;; Whether c can run now, on a thing where there is one, and why it can't, where the program says
(define (command-ready? c [thing #f] [place (current-place)]) (enabled-value? (command-now c thing place)))
(define (command-off-because c [thing #f] [place (current-place)]) (let ([v (command-now c thing place)]) (and (off-because? v) v)))
(define (command-now c thing place)
  (define e (command-enabled? c))
  (cond [(signal? e) (signal-ref e)]
        [(not (procedure? e)) e]
        [thing (define now (thing-now c thing place))
               (if now (or (call-at place (lambda () (perform #:default #f #:owner #f #:name 'enabled? e now))) #f) (gone))]
        [else #t]))
;; The first thing that c works on, as it is now, or #f when it is no more
(define (thing-now c thing place) (fresh (first (command-takes c)) thing place))
(define (fresh n thing place)
  (define k (and (kind-need? n) (kind-need-kind n)))
  ;; what a conversion led to is of the kind too
  (if (and k (kind-keyed? k) (kind-of? k thing)) (kind-find k (kind-key k thing) place) thing))
(define (gone) (off-because (word 'no-longer-there)))
;; The same as what an action's #:enabled? takes
(define (command-enabled c thing place) (if (procedure-of-thing? (command-enabled? c)) (command-now c thing place) (command-enabled? c)))
(define (procedure-of-thing? e) (and (procedure? e) (not (signal? e))))
;; Whether c works on a thing that is shown, and not on nothing in particular
(define (command-on-things? c) (and (pair? (command-takes c)) (not (asked-need? (first (command-takes c))))))
;; Whether c works on this thing. The tests are asked as the program: an owner's command can only have one that the program let it use.
(define (command-fits? c thing)
  (and thing (command-on-things? c)
       (perform #:default #f #:owner #f #:name 'accepts? (need-accepts? (first (command-takes c))) thing) #t))
;; c as an action that runs it at the root r with the things given
(define (command-on c r place given)
  (run-as (command-owner c)
          (lambda ()
            (action (command-id c) (command-title c) #:keys (command-keys c) #:icon (command-icon c) #:enabled? (command-enabled c (and (pair? given) (first given)) place)
                    #:run (lambda () ((command-start c) r place given))))))
;; What the program's procedure gives for the things, or an off-because. raise?: what the procedure raises is for the caller, who tells it to whoever
;; asked, and not for the invoker
(define (run-command c place given #:raise? [raise? #f])
  (define takes (command-takes c))
  (define things (for/list ([n (in-list takes)] [v (in-list given)]) (fresh n v place)))
  (define thing (and (command-on-things? c) (first things)))
  (cond
    [(for/or ([n (in-list takes)] [v (in-list things)]) (and (not v) (not (asked-need? n)))) (gone)]
    [(not (command-ready? c thing place)) (or (command-off-because c thing place) (off-because (word 'off-now)))]
    [else
     (define raised #f)
     (define run (and (not (current-runs)) (run-of c things)))
     (define gave #f)
     (define over? #f)
     (define (do) (set! gave (apply (command-do c) things)) (set! over? #t) gave)
     (define (tell) (with-handlers ([exn:fail? (lambda (e) (set! raised e) #f)]) (do)))
     (define (go) (perform #:owner (command-owner c) #:name (command-id c) (if raise? tell do)))
     (call-at place
       (lambda ()
         (begin0 (if run (call-as-runs (list run) go) (go))
                 (when raised (raise raised))
                 ;; one that was refused, or failed, was not done
                 (when (and run over? (not (off-because? gave))) (set-done-gave! run (things-in c gave)) (run-over! run)))))]))
;; What is written down of c with these things, before it runs, since it may take them away
(define (run-of c things [typed? #f])
  (define needs (command-takes c))
  (define problem
    (cond [(not (command-recorded? c)) 'kept-out]
          [(for/or ([n (in-list needs)]) (not (or (asked-need? n) (and (kind-need? n) (kind-keyed? (kind-need-kind n)))))) 'no-key]
          [else #f]))
  (define uses
    (if problem '()
        (append* (for/list ([n (in-list needs)] [v (in-list things)])
                   (if (asked-need? n)
                       ((asked-need-uses n) v)
                       (let ([k (kind-need-kind n)] [p (need-prompt n)]) (list (use (kind-need-name n) (if (string? p) p "") (kind-name k) (kind-key k v) (label-if-any k v)))))))))
  (done (next-number) (command-id c) (plain-title (command-title c)) uses '() (current-author) (current-seconds) problem typed?))
;; A label that fails is no reason for the command not to run
(define (label-if-any k v) (with-handlers ([exn:fail? (lambda (_) "")]) (kind-label k v)))
;; The things of the kind that c gives, in what it gave
(define (things-in c gave)
  (define k (command-gives c))
  (if (and k (kind-keyed? k))
      (for/list ([v (in-list (if (list? gave) gave (list gave)))] #:when (kind-of? k v)) (cons (kind-name k) (kind-key k v)))
      '()))
;; A title without the mark of its letter, and without the dots that say it asks
(define (plain-title s) (regexp-replace* #rx"\u2026|[.][.][.]$" (regexp-replace* #rx"&(.)" s "\\1") ""))
;; For a change that a program makes by itself and that a command would make too, such as typing in a field: thunk's changes are c's, with these things
(define (call-as-command c things thunk)
  (if (current-runs) (thunk) (call-as-runs (list (run-of c things #t)) thunk)))
;; Raises when one of the things is not what c takes there. A conversion is a person's choice, so none is used.
(define (command-run-on c place given)
  (define takes (command-takes c))
  (define (refuse what . more) (apply raise-arguments-error 'command-run-on what "command" (command-id c) more))
  (unless (= (length given) (length takes)) (refuse "it takes another number of things" "takes" (length takes) "given" (length given)))
  (for ([n (in-list takes)] [v (in-list given)])
    (define ok? (if (asked-need? n) (asked-need-right? n) (need-accepts? n)))
    (unless (and (or v (asked-need? n)) (run-as #f (lambda () (ok? v)))) (refuse "it does not take this thing" "given" v)))
  (run-command c place given))
