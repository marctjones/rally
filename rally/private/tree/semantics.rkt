#lang racket/base
;; Semantics (layer 1; docs/DESIGN.md §7 and §11, rally #120, #145, #150): what an element or a row
;; means, as one immutable value. An element type gives it through define-element's #:semantics
;; hook, a virtualised view gives one per row (accessibility.rkt's vnode), and one reading of it
;; feeds the accessibility tree, Copy and Select All, Find, and tests that name elements by role
;; and name.
;;
;;   (semantics #:role 'list-item #:name "Notes" ...)
;;     role       one of base/accessibility-words.rkt's roles, which has the lists of states and actions too
;;     name       a string or #f: what a person would call it. #f lets Rally find one: the element's
;;                #:name, the element that labels it, its text, or (merging) its children's names
;;     value      a string, a number or #f: a field's text, a slider's position
;;     states     symbols: 'selected 'checked 'expanded 'collapsed 'busy 'read-only 'multiselectable
;;                'invalid (what it holds is wrong; the extra `description` says why) ...
;;                'has-popup: activating it opens a menu (a submenu's row, a menu button, a menu bar's title);
;;                with it, 'expanded says the menu is open now and 'collapsed that it is not
;;     actions    what can be done to it: a hash from a name ('press 'toggle 'expand 'collapse 'select
;;                'set-value 'submit 'show-menu ...) to a procedure of one argument (a value, or #f), or a
;;                list of actions (action.rkt), each named by its id, which may be a name of the application's own
;;     presents   the value it stands for. Opaque: Rally carries it and never looks at it. #f: none
;;     text       its text as a string, a thunk giving one, or #f. A thunk runs only when something
;;                asks (Copy, Find, assistive technology, a test), never for a frame or a key
;;     relations  a hash from 'labelled-by 'described-by 'controls 'details 'flows-to 'member-of or
;;                'error-message to a list of targets: elements, or the #:key of an element nearby
;;     live       #f, 'polite or 'assertive: a change of its name or value is announced
;;     text-runs  a thunk giving a text-content, for text a person can move through, or #f
;;     text-bounds  (from to) -> the rectangles, in the element's coordinates, where that range of the text is
;;                drawn, as far as it is in view; for from = to, the caret's, of no width. #f: not known
;;     extras     further properties of the node: (row-count . n) (column-count . n) (shortcut . s)
;;                (level . n), of a heading or a tree's row; (description . s), more about it than its name says; (number . n) (min . n) (max . n), for a
;;                value that is shown as text
;;
;;   (text-content runs anchor caret length)   text in runs (a line, or a part of one with a single style),
;;       with the selection's ends as positions in the whole text, equal when nothing is selected, and
;;       the whole text's length: the runs may be only the part in view.
;;       An editor gives two actions with it: 'set-selection, whose argument is (cons anchor caret),
;;       and 'replace-selection, whose argument is a string.
;;   (text-content-with-ranges runs anchor caret length ranges)   the same for a text with several selections at once: ranges has each one
;;       as (cons from to), in the text's order, and the ends are the main one's. (text-content-ranges c) is them, or the one there is (rally #563)
;;   (text-run start text bounds)       a run: where it starts in the whole text, its characters, and
;;       its rectangle in the element's coordinates, or #f
(require "../base/contract.rkt" "action.rkt" "kind.rkt" (only-in "owner.rkt" current-owner) "../base/accessibility-words.rkt" "../base/geom.rkt")
(define relation/c
  (or/c 'labelled-by 'described-by 'controls 'details 'flows-to 'member-of 'error-message))
(define actions/c
  (or/c (and/c immutable? (hash/c action-name/c (procedure-arity-includes/c 1) #:flat? #t)) (listof action?)))
(define text/c (or/c #f string? (procedure-arity-includes/c 0)))
(define live/c (or/c #f 'polite 'assertive))
(define position/c exact-nonnegative-integer?)
(define text-bounds/c (or/c #f (procedure-arity-includes/c 2)))
(provide
 recognizer-where recognizer-thing recognizer-name recognizer-key recognizer-owner recognizer-index set-recognizer-index!    ; for mechanisms/recognizing.rkt
 semantics-with-extras semantics-with-actions   ; ready-made ones, an application's own ids among them: a merged element's
 (contract-out
  [semantics (->* (#:role role/c)
                  (#:name (or/c #f string?) #:value (or/c #f string? real?) #:states (listof state/c)
                   #:actions actions/c #:presents any/c #:text text/c
                   #:relations (and/c immutable? (hash/c relation/c list? #:flat? #t)) #:live live/c
                   #:text-runs (or/c #f (-> text-content?)) #:text-bounds text-bounds/c
                   #:extras (listof (cons/c symbol? any/c)))
                  semantics?)]
  [semantics? (-> any/c boolean?)]
  [semantics-role (-> semantics? symbol?)]
  [semantics-name (-> semantics? (or/c #f string?))]
  [semantics-value (-> semantics? (or/c #f string? real?))]
  [semantics-states (-> semantics? (listof symbol?))]
  [semantics-actions (-> semantics? (and/c hash? immutable?))]
  [semantics-presents (-> semantics? any/c)]
  [semantics-text (-> semantics? (or/c #f string?))]
  [semantics-text-source (-> semantics? text/c)]
  [semantics-relations (-> semantics? (and/c hash? immutable?))]
  [semantics-live (-> semantics? live/c)]
  [semantics-text-runs (-> semantics? (or/c #f (-> any)))]
  [semantics-text-bounds (-> semantics? text-bounds/c)]
  [semantics-extras (-> semantics? (listof pair?))]
  [struct object-mark ([value (not/c #f)] [name string?] [bounds rect?])]
  [recognizer (->* ((or/c regexp? (listof (and/c string? (not/c ""))) (procedure-arity-includes/c 1)) (or/c (procedure-arity-includes/c 1) keyed/c))
                   (#:name (or/c #f (procedure-arity-includes/c 1)) #:key (or/c #f (procedure-arity-includes/c 1))) recognizer?)]
  [recognizer? (-> any/c boolean?)]
  [struct text-run ([start position/c] [text string?] [bounds (or/c #f rect?)])]
  [struct text-content ([runs (listof text-run?)] [anchor position/c] [caret position/c] [length position/c])]
  [text-content-with-ranges (-> (listof text-run?) position/c position/c position/c (non-empty-listof (cons/c position/c position/c)) text-content?)]
  [text-content-ranges (-> text-content? (non-empty-listof (cons/c position/c position/c)))]
  [semantic-actions/c flat-contract?]
  [semantic-text/c flat-contract?]
  [live/c flat-contract?]
  [role/c flat-contract?]
  [state/c flat-contract?]
  [action-name/c flat-contract?]
  [normalize-actions (-> actions/c (and/c hash? immutable?))]
  [read-text (-> text/c (or/c #f string?))]))
(define semantic-actions/c actions/c)
(define semantic-text/c text/c)

;; What an element shows of the program's own things, for #:objects: a thing, what a person would call it, and where it is, in the element's
;; coordinates. Rally carries the value and never looks into it (runtime/shown-objects.rkt).
(struct object-mark (value name bounds) #:transparent)
;; What a program finds in the texts of an element, for #:recognizers (rally #698): where a name may be, a regular expression, a list of
;; names or (string) -> places, each (cons from to); and (thing letters) -> what they stand for, or #f. name: (value) -> what a person would
;; call it, or #f for the letters. Its procedures are called on another thread than the interface's (elements/text/recognition.rkt).
;; Or thing is a kind that has keys (kind.rkt, rally #714), and key (letters) -> the key they stand for, or #f. The kind finds the thing and has its
;; label, and is asked on the interface thread.
;; owner: whose code made it. index: the names as mechanisms/recognizing.rkt looks for them, once it has.
(struct recognizer* (where thing name key owner [index #:mutable]) #:reflection-name 'recognizer)
(define (recognizer where thing #:name [name #f] #:key [key #f])
  (when (and name (kind? thing)) (raise-arguments-error 'recognizer "#:name is for a procedure: what a thing of a kind is called is the kind's #:label" "kind" (kind-name thing)))
  (when (and key (not (kind? thing))) (raise-arguments-error 'recognizer "#:key is for a kind: a procedure gives the thing itself" "thing" thing))
  (recognizer* where thing name (and (kind? thing) (or key values)) (current-owner) #f))
(define recognizer? recognizer*?)
(define recognizer-where recognizer*-where) (define recognizer-thing recognizer*-thing) (define recognizer-name recognizer*-name)
(define recognizer-key recognizer*-key) (define recognizer-owner recognizer*-owner) (define recognizer-index recognizer*-index) (define set-recognizer-index! set-recognizer*-index!)
(struct semantics* (role name value states actions presents text relations live text-runs text-bounds extras))
(struct text-run (start text bounds) #:transparent)
(struct text-content (runs anchor caret length) #:transparent)
(struct text-content-with-ranges text-content (list) #:transparent)
(define (text-content-ranges c)
  (cond [(text-content-with-ranges? c) (text-content-with-ranges-list c)]
        [else (define-values (a b) (values (text-content-anchor c) (text-content-caret c)))
              (list (cons (min a b) (max a b)))]))

(define (semantics #:role role #:name [name #f] #:value [value #f] #:states [states '()]
                   #:actions [actions (hasheq)] #:presents [presents #f] #:text [text #f]
                   #:relations [relations (hasheq)] #:live [live #f] #:text-runs [text-runs #f] #:text-bounds [text-bounds #f]
                   #:extras [extras '()])
  (semantics* role name value states (normalize-actions actions) presents text relations live text-runs text-bounds extras))

;; One shape for actions: name -> procedure of one argument. A list's actions ignore the argument,
;; and one that is not enabled is not offered.
(define (normalize-actions as)
  (if (hash? as)
      as
      (for/hasheq ([a (in-list as)] #:when (action-enabled-now? a))
        (values (action-id a) (lambda (arg) (perform a))))))

(define (semantics-with-actions s actions) (struct-copy semantics* s [actions actions]))
(define (semantics-with-extras s extras) (struct-copy semantics* s [extras extras]))

(define semantics? semantics*?)
(define semantics-role semantics*-role)
(define semantics-name semantics*-name)
(define semantics-value semantics*-value)
(define semantics-states semantics*-states)
(define semantics-actions semantics*-actions)
(define semantics-presents semantics*-presents)
(define semantics-text-source semantics*-text)
(define semantics-relations semantics*-relations)
(define semantics-live semantics*-live)
(define semantics-text-runs semantics*-text-runs)
(define semantics-text-bounds semantics*-text-bounds)
(define semantics-extras semantics*-extras)

;; The text itself, asked for now.
(define (read-text t) (if (procedure? t) (t) t))
(define (semantics-text s) (read-text (semantics*-text s)))

(module+ test
  (require rackunit)
  (test-case "text is read only when asked"
    (define reads 0)
    (define s (semantics #:role 'list-item #:name "a" #:presents 'opaque
                         #:text (lambda () (set! reads (add1 reads)) "the text")))
    (check-equal? reads 0)
    (check-equal? (semantics-presents s) 'opaque)
    (check-equal? (semantics-text s) "the text")
    (check-equal? reads 1))
  (test-case "a list of actions is offered by id, without the disabled ones"
    (define ran '())
    (define (note n) (lambda () (set! ran (cons n ran))))
    (define s (semantics #:role 'button
                         #:actions (list (action 'open "Open" #:run (note 'open))
                                         (action 'delete "Delete" #:enabled? #f #:run (note 'delete)))))
    (check-equal? (hash-keys (semantics-actions s)) '(open))
    ((hash-ref (semantics-actions s) 'open) #f)
    (check-equal? ran '(open))))
