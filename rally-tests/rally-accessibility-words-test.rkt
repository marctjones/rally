#lang racket/base
;; The one list of roles, states and actions (base/accessibility-words.rkt, rally #462): semantics are held to it, both hosts
;; say of every word what they make of it or that they pass it over, and a control says which one it is.
(require rackunit racket/list racket/set
         "../rally/private/base/accessibility-words.rkt" "../rally/private/base/geom.rkt" "../rally/private/host/cocoa/ax-words.rkt"
         "../rally/private/host/native/accesskit-words.rkt" (only-in "../rally/private/host/native/accesskit.rkt" update->json)
         (only-in "../rally/private/runtime/accessibility-bridge.rkt" accessibility-update)
         (except-in "../rally/private/mechanisms/accessibility.rkt" vnode) (only-in (submod "../rally/private/mechanisms/accessibility.rkt" checked) vnode) (except-in "../rally/private/tree/element-author.rkt" append-child! element-children element? inputs insert-child! invalidate! property remove-child! set-children! set-property! while-attached!) (only-in (submod "../rally/private/tree/semantics.rkt" checked) semantics)
         "../rally/main.rkt")

;; The words that a host was given no thought for, and those it has that are none.
(define (check-words who words . said)
  (define all (append* said))
  (check-equal? (remove* all words) '() (format "~a neither maps these nor says that it passes them over" who))
  (check-equal? (remove* words all) '() (format "~a has these, which are no words of the tree" who))
  (check-false (check-duplicates all) (format "~a says two things of one word" who)))

(test-case "macOS maps every word or says why not"
  (check-words "ax-words.rkt" roles (hash-keys ax-roles))
  (check-words "ax-words.rkt" (append states action-names) ax-states ax-actions (hash-keys ax-passed-over)))
(test-case "AccessKit is told every word or it is said why not"
  (check-words "accesskit-words.rkt" roles (hash-keys accesskit-roles))
  (check-words "accesskit-words.rkt" (append states action-names) accesskit-states (hash-keys accesskit-actions) (hash-keys accesskit-passed-over)))

(define (told role states actions #:value [value #f])
  (define n (accessibility-node 1 role "it" value states (rect 0 0 10 10) actions '() '() (hasheq) #f #f #f #f #f #f))
  (cadr (car (hash-ref (update->json (accessibility-update (list n) '() #f 2 '() (lambda (_) #f)) #t) 'nodes))))
(test-case "what AccessKit is said to be told does change what it is told"
  (for ([s (in-list accesskit-states)])
    (define role (case s [(multiline protected) 'text-input] [else 'slider])) (define value (case s [(horizontal vertical) 1] [else #f]))
    (check-not-equal? (told role (list s) '() #:value value) (told role '() '() #:value value) (symbol->string s)))
  (for ([a (in-hash-keys accesskit-actions)])
    (check-not-equal? (told 'button '() (list a)) (told 'button '() '()) (symbol->string a)))
  (for ([w (in-hash-keys accesskit-passed-over)])
    (check-equal? (if (memq w states) (told 'button (list w) '()) (told 'button '() (list w))) (told 'button '() '()) (symbol->string w))))
(test-case "a toggle button says that it can be on, also while it is off"
  (define (toggled n) (hash-ref (hash-ref n 'properties) 'toggled #f))
  (check-equal? (toggled (told 'toggle-button '() '())) "false")
  (check-equal? (toggled (told 'toggle-button '(checked) '())) "true")
  (check-false (toggled (told 'button '() '()))))

(test-case "a word that is not in the list is refused where it is written"
  (check-exn #rx"one of \\(window" (lambda () (semantics #:role 'buton)))
  (check-exn #rx"one of \\(focused" (lambda () (semantics #:role 'button #:states '(cheked))))
  (check-exn #rx"action-name/c" (lambda () (semantics #:role 'button #:actions (hasheq 'pres void))))
  (check-exn #rx"one of \\(window" (lambda () (vnode 'a 'rwo "a")))
  (check-exn exn:fail:contract? (lambda () (text "a" #:role 'heading)))
  (check-exn #rx"for #:role" (lambda () (define-element thing #:role 'thingy) thing))
  ;; an application's own actions keep their own ids
  (check-not-exn (lambda () (semantics #:role 'button #:actions (list (action 'archive "Archive" #:run void))))))

(test-case "a control says which one it is, whatever it is made of and whatever its style"
  (define (names el) (map accessibility-node-control (accessibility-nodes el)))
  (define ticked (checkbox "Wrap" #:style-class 'mine))
  (check-equal? (names ticked) '(checkbox))
  (check-pred checkbox? ticked)
  (check-equal? (names (switch "On")) '(switch))
  (check-equal? (names (button "OK")) '(button))
  (check-false (checkbox? (switch "On")))
  (define strip (tabs (list (tab 1 "One" (lambda () (text "1"))))))
  (check-equal? (car (names strip)) 'tabs)
  (check-pred tabs? strip)
  (check-equal? (names (text "plain")) '(text) "an element that is no control: its type"))

(test-case "macOS: how far work has come is said in steps, and its end always (#679)"
  (check-true (progress-said? '(0 . -inf.0) 25 0))
  (check-false (progress-said? '(0 . -inf.0) 5 0) "too little")
  (check-false (progress-said? '(25 . 1000.0) 50 3000.0) "too soon")
  (check-true (progress-said? '(25 . 1000.0) 50 6000.0))
  (check-true (progress-said? '(95 . 1000.0) 100 1100.0) "the end")
  (check-false (progress-said? '(100 . 1000.0) 100 9000.0) "once"))

(test-case "macOS: a dialog's title is said when the focus comes into it, and only then (#13)"
  (define (node id role name) (accessibility-node id role name #f '() (rect 0 0 1 1) '() '() '() (hash) #f #f #f #f #f #f))
  (define nodes (for/hasheqv ([n (list (node 1 'window "W") (node 2 'button "Open") (node 3 'dialog "New folder") (node 4 'text-input "Name")
                                       (node 5 'button "Create") (node 6 'dialog "") (node 7 'button "OK"))])
                  (values (accessibility-node-id n) n)))
  (define parents (hasheqv 2 1 3 1 4 3 5 3 6 1 7 6))
  (define (entered from to) (dialog-entered nodes parents from to))
  (check-equal? (entered 2 4) 3)
  (check-equal? (entered #f 4) 3)
  (check-false (entered 4 5) "inside it")
  (check-false (entered 5 2) "out of it")
  (check-false (entered 2 7) "one without a title")
  (check-false (entered 2 #f)))
