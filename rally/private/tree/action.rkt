#lang racket/base
;; Actions (layer 1; docs/DESIGN.md §11, rally #121): one value for a command, wherever it shows. A
;; menu bar, a context menu, a toolbar, a button and a key binding all take an action, so an
;; application says once what a command is called, which keys run it, whether it can run now and
;; what it does.
;;
;;   (action 'save "Save" #:keys '((meta #\s)) #:enabled? dirty? #:run save!)
;;       id        a symbol, how views written as data and tests name it
;;       title     what a person reads; "&" may mark a mnemonic, as in menu-bar.rkt
;;       keys      its shortcuts, each a key, a list of modifiers ending in one ('meta is Command
;;                 on macOS and Control elsewhere), or keys in sequence, '(sequence (control #\x) #\k); a menu shows the
;;                 first, and each runs it. Which of them count is the key profile's to say (key-profile.rkt): action-keys-now
;;       enabled?  a boolean, or a signal of one, which menus, buttons and keys follow. In place of #f it may be an off-because, which says
;;                 why the command is off
;;   (off-because "This invoice is already sent" #:offer reopen)     off, with the reason in the program's words (rally #697), and an action:
;;                 the step that would allow the command. Whatever takes #:enabled? takes one. A prefab, so that one without an offer is plain data
;;       checked?  for a command that is on or off (Show Toolbar): a boolean or a signal of one, which a
;;                 menu's check mark and a toolbar's toggle follow. 'none, the default: not a check item
;;       edit      #f, or which standard editing command it is: 'copy 'cut 'paste 'select-all 'undo 'redo. Chosen
;;                 from a menu or by its shortcut there, it goes first to the element with the focus, so Copy
;;                 copies from the text field the person is in; run is for when that has no use for it, and may be
;;                 left out: the command is then not enabled there
;;       icon      #f or an icon's name (icon.rkt), shown by a toolbar and in drawn menus
;;       run       a thunk
;;   (action-with save #:icon 'save #:title "Save Notes")   the same command with something changed; the rest is as it was
;;   (save)        an action is a procedure of no arguments: applying it runs it through the invoker
;;                 (invoker.rkt), or does nothing while it is not enabled, and gives the off-because then, if there is one
;;   (perform f arg ...)   calls f, an action or any procedure, through the invoker exactly once:
;;                 how Rally runs whatever was given as an #:action, a key binding or a callback. #:element, #:name and #:kind
;;                 are what the invoker is told; an action is run as whoever made it
;;
;; Two actions are equal? when their fields are, the procedure and an enabled? signal by identity:
;; giving an element the same action again is no change.
(require "../base/contract.rkt" "owner.rkt" "invoker.rkt" "request.rkt" "signal.rkt" (only-in "keys.rkt" shortcut/c) (only-in "key-profile.rkt" keys-now) (only-in "../drawing/icon.rkt" icon-name?))
(define reason/c (flat-named-contract "a string that says why" (lambda (v) (and (string? v) (regexp-match? #px"\\S" v)))))
;; Whether a value of an #:enabled? means on
(define (enabled-value? v) (and v (not (off-because? v)) #t))
(define enabled/c (or/c boolean? (flat-named-contract 'off-because? (lambda (v) (off-because? v)))))   ; off-because? is defined below
(define edit/c (or/c 'copy 'cut 'paste 'select-all 'undo 'redo))
(define edits/c (hash/c edit/c boolean? #:immutable #t #:flat? #t))
(provide
 (struct-out action*)      ; for command.rkt, whose commands are actions
 (contract-out
  [off-because (->* (reason/c) (#:offer (or/c #f action?)) off-because?)]
  [off-because? (-> any/c boolean?)]
  [off-because-why (-> off-because? string?)]
  [off-because-offer (-> off-because? (or/c #f action?))]
  [enabled-value? (-> any/c boolean?)]
  [enabled/c flat-contract?]
  [action (->* (symbol? string?)
               (#:run (-> any) #:keys (listof shortcut/c) #:enabled? (or/c enabled/c signal?)
                #:checked? (or/c 'none boolean? signal?) #:icon (or/c #f icon-name?)
                #:edit (or/c #f edit/c))
               action?) #:called (id title)]
  [action-with (->* (action?)
                    (#:id symbol? #:title string? #:run (-> any) #:keys (listof shortcut/c) #:enabled? (or/c enabled/c signal?)
                     #:checked? (or/c 'none boolean? signal?) #:icon (or/c #f icon-name?) #:edit (or/c #f edit/c))
                    action?)]
  [action? (-> any/c boolean?)]
  [action-id (-> action? symbol?)]
  [action-title (-> action? string?)]
  [action-keys (-> action? (listof (and/c pair? shortcut/c)))]
  [action-keys-now (-> action? (listof (and/c pair? shortcut/c)))]
  [action-enabled? (-> action? (or/c enabled/c signal?))]
  [action-enabled-now? (-> action? boolean?)]
  [action-off-because (->* (action?) (edits/c) (or/c #f off-because?))]
  [action-checked? (-> action? (or/c 'none boolean? signal?))]
  [action-check-now (-> action? (or/c #f 'off 'on))]
  [action-icon (-> action? (or/c #f icon-name?))]
  [action-edit (-> action? (or/c #f edit/c))]
  [action-offered? (-> action? boolean?)]
  [action-ready? (-> action? edits/c boolean?)]
  [edits/c flat-contract?]
  [edit/c flat-contract?]
  [perform (->* (procedure?) (#:default any/c #:kind invocation-kind/c #:name (or/c #f symbol?) #:element any/c #:owner (or/c #f owner?)) #:rest list? any)]))

;; A shape that anyone may make: one that came from elsewhere is looked at by off-because?
(struct off (why offer) #:prefab #:constructor-name make-off #:omit-define-syntaxes)
(define (off-because why #:offer [offer #f]) (make-off why offer))
(define (off-because? v) (and (off? v) (reason/c (off-why v)) (let ([o (off-offer v)]) (or (not o) (action? o)))))
(define off-because-why off-why)
(define off-because-offer off-offer)

;; owner: whose code made it (owner.rkt), which run then is, wherever the action is put
(struct action* (id title keys enabled? run checked? icon edit owner)
  #:transparent
  #:property prop:owned (list (lambda (a) (action*-owner a)) (lambda (a) #f) (lambda (a) #f))
  #:property prop:object-name (lambda (a) (action*-id a))
  #:property prop:custom-write (lambda (a out _mode) (fprintf out "#<action ~a ~s>" (action*-id a) (action*-title a)))
  #:property prop:procedure (lambda (a) (or (action-off-because a) (perform a))))

(define (action id title #:keys [keys '()] #:enabled? [enabled? #t] #:run [run #f]
                #:checked? [checked? 'none] #:icon [icon #f] #:edit [edit #f])
  (unless (or run edit)
    (raise-arguments-error 'action "needs #:run, or an #:edit for the element with the focus to do" "id" id "title" title))
  (action* id title (for/list ([k (in-list keys)]) (if (list? k) k (list k))) (and run enabled?) (or run void) checked? icon edit (current-owner)))
;; One made without #:run is not enabled; given one, it is, unless #:enabled? says otherwise.
(define (for-its-element? a) (and (action*-edit a) (not (action*-enabled? a)) (eq? (action*-run a) void)))
(define (action-with a #:id [id (action*-id a)] #:title [title (action*-title a)] #:keys [keys (action*-keys a)]
                     #:run [run #f] #:enabled? [enabled? (or (and run (for-its-element? a)) (action*-enabled? a))]
                     #:checked? [checked? (action*-checked? a)] #:icon [icon (action*-icon a)] #:edit [edit (action*-edit a)])
  (define new (action id title #:keys keys #:enabled? enabled? #:run (or run (action*-run a)) #:checked? checked? #:icon icon #:edit edit))
  (if run new (struct-copy action* new [owner (action*-owner a)])))   ; whose run it still is
(define (action? v) (action*? v))
(define action-id action*-id)
(define action-title action*-title)
(define action-keys action*-keys)
;; Those that run a under the key profile in use, which a computed signal follows. An owner's action (owner.rkt) has its own alone: its id is
;; its own word, and must not get it the key of a command of the program's.
(define (action-keys-now a)
  (define ours? (not (action*-owner a)))
  (for/list ([k (in-list (keys-now (and ours? (action*-id a)) (and ours? (action*-edit a)) (action*-keys a)))]) (if (pair? k) k (list k))))
(define action-enabled? action*-enabled?)
(define action-checked? action*-checked?)
(define action-icon action*-icon)
(define action-edit action*-edit)

;; Whether a can run now, and why it can't, where the program says. Inside a computed signal these follow a's enabled? signal.
(define (enabled-now a)
  (define e (action*-enabled? a))
  (if (signal? e) (signal-ref e) e))
(define (action-enabled-now? a) (enabled-value? (enabled-now a)))
;; edits as for action-ready?: what the element that hears an editing command says of it comes before the reason of the application's own
(define (action-off-because a [edits (hasheq)])
  (define v (enabled-now a))
  (and (off-because? v) (not (hash-has-key? edits (action-edit a))) v))

;; Whether a's shortcut in a menu bar, or its button, may run it now. An editing command always: the element with the
;; focus may take it when the application's own command cannot run.
(define (action-offered? a) (or (and (action-edit a) #t) (action-enabled-now? a)))

;; Whether a would do anything now, as a menu shows it, where the element that hears editing commands takes edits
;; (element-services.rkt's root-edits). One that no element takes is the application's.
(define (action-ready? a edits)
  (hash-ref edits (action-edit a) (lambda () (action-enabled-now? a))))

;; a's check as a menu shows one: #f when it is not a check item, else 'off or 'on. Inside a computed signal
;; this follows a's checked? signal.
(define (action-check-now a)
  (define c (action*-checked? a))
  (cond [(eq? c 'none) #f]
        [(if (signal? c) (signal-ref c) c) 'on]
        [else 'off]))

(define (perform #:default [default (void)] #:kind [kind 'callback] #:name [name #f] #:element [element #f]
                 #:owner [owner (or (owned-owner element) (current-owner))] f . args)
  (cond
    [(not (action*? f)) (invoke (lambda () (apply f args)) default kind name owner element f)]
    [(action-enabled-now? f)
     (invoke (if element (lambda () (call-at element (action*-run f))) (action*-run f)) default 'callback (or name (action*-id f)) (action*-owner f) element)]
    [else default]))

(module+ test
  (require rackunit)
  (define on? (signal #t))
  (define runs 0)
  (define save (action 'save "Save" #:keys '((meta #\s) f2) #:enabled? on? #:run (lambda () (set! runs (add1 runs)))))

  (test-case "an action is a thunk that runs while it is enabled"
    (check-true (procedure-arity-includes? save 0))
    (save)
    (check-equal? runs 1)
    (signal-set! on? #f)
    (save)
    (check-equal? runs 1 "not enabled, so nothing ran")
    (signal-set! on? #t))

  (test-case "one that is off says why, and gives that when it is called"
    (define reopen (action 'reopen "Reopen" #:run void))
    (define why (signal (off-because "This invoice is already sent" #:offer reopen)))
    (define ran 0)
    (define send (action 'send "Send" #:enabled? why #:run (lambda () (set! ran (add1 ran)))))
    (check-false (action-enabled-now? send))
    (check-equal? (off-because-why (action-off-because send)) "This invoice is already sent")
    (check-eq? (off-because-offer (send)) reopen)
    (check-equal? ran 0)
    (signal-set! why #t)
    (check-false (action-off-because send))
    (send)
    (check-equal? ran 1)
    (define copy (action 'copy "Copy" #:edit 'copy #:enabled? (off-because "Nothing is selected") #:run void))
    (check-false (action-off-because copy (hasheq 'copy #f)) "the element with the focus answers for it")
    (check-equal? (off-because "a") (off-because "a"))
    (check-false (off-because? '#s(off 1 #f))))

  (test-case "the invoker sees each run once, applied or performed"
    (define calls 0)
    (parameterize ([current-invoker (lambda (thunk default i) (set! calls (add1 calls)) (thunk))])
      (save)
      (perform save)
      (perform void 1 2))
    (check-equal? calls 3))

  (test-case "an editing command may leave what it does to the element with the focus"
    (define copy (action 'copy "Copy" #:edit 'copy))
    (check-equal? (map (lambda (edits) (action-ready? copy edits)) (list (hasheq) (hasheq 'copy #t) (hasheq 'copy #f))) '(#f #t #f))
    (check-true (action-offered? copy))
    (check-exn #rx"needs #:run" (lambda () (action 'nothing "Nothing"))))

  (test-case "keys are lists, and the name in a printed value or an error is the id"
    (check-equal? (action-keys save) '((meta #\s) (f2)))
    (check-equal? (object-name save) 'save))

  (test-case "equal by its fields, a procedure and a signal by identity"
    (define run void)
    (check-equal? (action 'a "A" #:run run) (action 'a "A" #:run run))
    (check-not-equal? (action 'a "A" #:run (lambda () (random))) (action 'a "A" #:run (lambda () (random))))
    (check-not-equal? (action 'a "A" #:run run) (action 'a "B" #:run run))
    (check-not-equal? (action 'a "A" #:enabled? (signal #t) #:run run) (action 'a "A" #:enabled? (signal #t) #:run run))
    (check-not-equal? (action 'a "A" #:run run) (action 'a "A" #:run run #:checked? #f))
    (check-not-equal? (action 'a "A" #:run run #:icon 'save) (action 'a "A" #:run run)))

  (test-case "an action with something changed keeps the rest"
    (define check? (signal #f))
    (define show (action 'show "Show" #:keys '(f3) #:enabled? on? #:checked? check? #:run void))
    (check-equal? (action-with show) show)
    (check-equal? (action-with show #:icon 'search) (action 'show "Show" #:keys '(f3) #:enabled? on? #:checked? check? #:icon 'search #:run void))
    (define copy (action 'copy "Copy" #:edit 'copy))
    (check-false (action-enabled-now? (action-with copy #:icon 'copy)))
    (check-true (action-enabled-now? (action-with copy #:run (lambda () 1))))
    (check-eq? (action-enabled? (action-with show #:run (lambda () 1))) on? "what it was given stays"))

  (test-case "a check item is off or on, by a value or a signal; a plain command is neither"
    (define shown? (signal #f))
    (define show (action 'show "Show Toolbar" #:checked? shown? #:icon 'search #:run void))
    (check-equal? (action-check-now save) #f)
    (check-equal? (action-check-now show) 'off)
    (signal-set! shown? #t)
    (check-equal? (action-check-now show) 'on)
    (check-equal? (action-check-now (action 'a "A" #:checked? #t #:run void)) 'on)
    (check-equal? (action-icon show) 'search)
    (check-equal? (action-icon save) #f)))
