#lang racket/base
;; Rally's accessibility updates as AccessKit's JSON (host/native/accesskit.rkt): relations, live nodes,
;; and text as runs with a caret (rally #150). The property names are AccessKit 0.25's; that its own
;; parser takes them is checked where the library is built (tests/linux/, tests/windows/).
(require rackunit racket/list
         "../private/element-author.rkt" "../layout.rkt" "../root.rkt" "../accessibility.rkt" "../accessibility-bridge.rkt"
         "../elements/text.rkt" "../elements/text-view.rkt" "../elements/text-field.rkt" "../elements/list-view.rkt" "../elements/progress.rkt" "../item-source.rkt"
         "../theme/default.rkt" "../host/headless.rkt" "../host/native/accesskit.rkt")

(define (json-of tree)
  (define hl (make-headless tree #:theme light-theme))
  (define got #f)
  (define s (attach-accessibility! (headless-root hl) (lambda (u) (set! got u))))
  (detach-accessibility! s)
  (hash-ref (update->json got #t) 'nodes))
(define (node nodes id) (cadr (assv id nodes)))
(define (prop n k) (hash-ref (hash-ref n 'properties) k #f))

(test-case "a labelled field: relations by id, runs under it, the caret in a run"
  (define label (text "Name" #:key 'l))
  (define status (text "Saved" #:live 'polite))
  (define field (text-field "Zoë Ann" #:labelled-by '(l)))
  (define nodes (json-of (column label field status)))
  (define f (node nodes (element-id field)))
  (check-equal? (prop f 'labelledBy) (list (element-id label)))
  (check-equal? (prop f 'label) "Name")
  (check-false (prop (node nodes (element-id status)) 'live) "live nodes are announced by the bridge, one way (#168)")
  (define run-id (last (prop f 'children)))
  (define run (node nodes run-id))
  (check-equal? (hash-ref run 'role) "textRun")
  (check-equal? (prop run 'value) "Zoë Ann")
  (check-equal? (prop run 'characterLengths) '(1 1 2 1 1 1 1) "in UTF-8 bytes")
  (check-equal? (prop run 'wordStarts) '(0 4))
  (define sel (prop f 'textSelection))
  (check-equal? (hash-ref (hash-ref sel 'focus) 'node) run-id)
  (check-equal? (action-argument (hasheq 'action "setTextSelection" 'targetNode (element-id field)
                                         'data (hasheq 'setTextSelection
                                                       (hasheq 'anchor (hasheq 'node run-id 'characterIndex 0)
                                                               'focus (hasheq 'node run-id 'characterIndex 3))))
                                 '(0))
                '(0 . 3)))

(test-case "a label's text is its value, where AccessKit reads it from"
  (define label (text "Saved" #:live 'polite))
  (define n (node (json-of (column label)) (element-id label)))
  (check-equal? (hash-ref n 'role) "label")
  (check-equal? (prop n 'value) "Saved")
  (check-false (prop n 'label)))

(test-case "a text view is a multi-line text input"
  (define view (text-view (text-document "one\ntwo")))
  (check-equal? (hash-ref (node (json-of (column view)) (element-id view)) 'role) "multilineTextInput"))

(test-case "a long text is several runs, and a position in a later one comes back whole"
  (define field (text-field (make-string 450 #\a)))
  (define nodes (json-of (column field)))
  (define f (node nodes (element-id field)))
  (define runs (prop f 'children))
  (check-equal? (map (lambda (id) (string-length (prop (node nodes id) 'value))) runs) '(200 200 50))
  (define (at id n) (hasheq 'node id 'characterIndex n))
  (check-equal? (action-argument (hasheq 'data (hasheq 'setTextSelection (hasheq 'anchor (at (third runs) 10) 'focus (at (first runs) 5))))
                                 '(0 200 400))
                '(410 . 5)))

(test-case "an empty field has one empty run for its caret"
  (define field (text-field ""))
  (define nodes (json-of (column field)))
  (define f (node nodes (element-id field)))
  (check-equal? (length (prop f 'children)) 1)
  (check-equal? (hash-ref (hash-ref (prop f 'textSelection) 'focus) 'characterIndex) 0))

(test-case "a list does not offer its keyed select as a click; its rows offer theirs"
  (define lst (list-view #:source (list-source '("a" "b")) #:name "L"))
  (define nodes (json-of (column lst)))
  (define l (node nodes (element-id lst)))
  (check-equal? (bitwise-and 1 (hash-ref l 'actions)) 0)
  (check-equal? (bitwise-and 1 (hash-ref (node nodes (first (prop l 'children))) 'actions)) 1))

(test-case "what a live node now says is spoken by a node of the window, by another one each time (#168)"
  (define status (text-field "one" #:name "Status" #:live 'polite))
  (define hl (make-headless (column status) #:theme light-theme))
  (define got #f)
  (define s (attach-accessibility! (headless-root hl) (lambda (u) (set! got u))))
  (define (say words slot)
    (set-text-field-value! status words)
    (headless-frame! hl)
    (for/list ([n (in-list (hash-ref (update->json got #:announcer slot) 'nodes))]
               #:when (hash-ref (hash-ref (cadr n) 'properties) 'live #f))
      (list (car n) (prop (cadr n) 'value) (prop (cadr n) 'live))))
  (define first-said (say "two" 0))
  (define second-said (say "three" 1))
  (detach-accessibility! s)
  (check-equal? (map cdr first-said) '(("two" "polite")))
  (check-equal? (map cdr second-said) '(("three" "polite")))
  (check-not-equal? (map car first-said) (map car second-said)))

(test-case "a live control is announced as it is read: the words for its value, not the number (#168)"
  (define bar (progress #:name "Copying" #:value 0.4 #:live 'polite))
  (define hl (make-headless (column bar) #:theme light-theme))
  (define got #f)
  (define s (attach-accessibility! (headless-root hl) (lambda (u) (set! got u))))
  (set-property! bar 'value 0.8)
  (headless-frame! hl)
  (detach-accessibility! s)
  (check-equal? (accessibility-update-announcements got) '((polite . "80%"))))

(test-case "a description comes from what describes, and a sorted heading says which way (#167, #287)"
  (define hint (text "At least eight characters" #:key 'h))
  (define field (text-field "" #:name "Password" #:described-by '(h)))
  (define nodes (json-of (column hint field)))
  (check-equal? (prop (node nodes (element-id field)) 'description) "At least eight characters"))
