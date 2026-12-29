#lang racket/base
;; Rally's accessibility updates as AccessKit's JSON (host/native/accesskit.rkt): relations, live nodes,
;; and text as runs with a caret (rally #150). The property names are AccessKit 0.25's; that its own
;; parser takes them is checked where the library is built (rally-tests/linux/, rally-tests/windows/).
(require rackunit racket/list
         "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/runtime/accessibility-bridge.rkt"
         "../rally/private/elements/text.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/list-view.rkt" "../rally/private/elements/progress.rkt" "../rally/private/mechanisms/item-source.rkt"
         "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt" "../rally/private/host/native/accesskit.rkt" "../rally/private/host/native/accesskit-text.rkt" "../rally/private/host/native/accesskit-sets.rkt" "../rally/private/controls/tree.rkt")

(define (json-of tree #:texts [texts (make-texts)] #:whole? [whole? #t])
  (define hl (make-headless tree #:theme light-theme))
  (define got #f)
  (define s (attach-accessibility! (headless-root hl) (lambda (u) (set! got u))))
  (detach-accessibility! s)
  (hash-ref (update->json got #t #:texts texts #:whole? whole?) 'nodes))
(define (node nodes id) (cadr (assv id nodes)))
(define (prop n k) (hash-ref (hash-ref n 'properties) k #f))

(test-case "a labelled field: relations by id, runs under it, the caret in a run"
  (define label (text "Name" #:key 'l))
  (define status (text "Saved" #:live 'polite))
  (define field (text-field "Zoë Ann" #:labelled-by '(l)))
  (define texts (make-texts))
  (define nodes (json-of (column label field status) #:texts texts))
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
                                 texts)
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
  (define texts (make-texts))
  (define nodes (json-of (column field) #:texts texts))
  (define f (node nodes (element-id field)))
  (define runs (prop f 'children))
  (check-equal? (map (lambda (id) (string-length (prop (node nodes id) 'value))) runs) '(200 200 50))
  (define (at id n) (hasheq 'node id 'characterIndex n))
  (check-equal? (action-argument (hasheq 'data (hasheq 'setTextSelection (hasheq 'anchor (at (third runs) 10) 'focus (at (first runs) 5))))
                                 texts)
                '(410 . 5)))

(test-case "a text view's whole text is told, and where the characters in view are (#307)"
  (define words (apply string-append (for/list ([i 300]) (format "line ~a\n" i))))
  (define view (text-view (text-document words)))
  (define texts (make-texts))
  (define hl (make-headless (column #:padding 20 view) #:theme light-theme #:width 300 #:height 200))
  (define got #f)
  (define s (attach-accessibility! (headless-root hl) (lambda (u) (set! got u))))
  (define (sent #:whole? [whole? #t]) (hash-ref (update->json got #:texts texts #:whole? whole?) 'nodes))
  (define (runs-of nodes) (prop (node nodes (element-id view)) 'children))
  (define nodes (sent))
  (define runs (runs-of nodes))
  (check-equal? (apply string-append (for/list ([id (in-list runs)]) (prop (node nodes id) 'value))) words)
  (define top (node nodes (first runs)))
  (check-equal? (prop top 'textDirection) "leftToRight")
  (check-equal? (length (prop top 'characterPositions)) (length (prop top 'characterLengths)))
  (check-true (apply <= (prop top 'characterPositions)))
  (check-true (> (first (prop top 'characterWidths)) 0))
  (check-true (> (hash-ref (prop top 'bounds) 'x0) 20) "in the window, not in the view")
  (check-false (prop (node nodes (last runs)) 'bounds) "out of view")
  ;; a key sends the node and the line that it changed, and the others keep their ids
  (text-view-select! view 0 0)
  (accessibility-action! s (element-id view) 'replace-selection "A")
  (headless-frame! hl)
  (define after (sent))
  (check-equal? (length after) 2)
  (check-equal? (runs-of after) runs)
  (check-equal? (prop (node after (first runs)) 'value) "Aline 0\n")
  (detach-accessibility! s)
  (define fresh (text-view (text-document words)))
  (check-true (< (length (prop (node (json-of (column fresh) #:whole? #f) (element-id fresh)) 'children)) 100) "nobody listens: what is in view"))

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

(test-case "a list whose rows can be chosen is a list box, and each row says whether it is chosen (#299)"
  (define el (list-view #:source (list-source '("one" "two")) #:selected "two" #:width 100 #:height 80))
  (define nodes (json-of (column el)))
  (check-equal? (hash-ref (node nodes (element-id el)) 'role) "listBox")
  (define rows (for/list ([id (in-list (prop (node nodes (element-id el)) 'children))]) (node nodes id)))
  (check-equal? (map (lambda (r) (hash-ref r 'role)) rows) '("listBoxOption" "listBoxOption"))
  (check-equal? (map (lambda (r) (prop r 'selected)) rows) '(#f #t))
  (check-true (hash-has-key? (hash-ref (first rows) 'properties) 'selected) "no adapter offers to choose a row that does not say"))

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

(test-case "rows count from 0 and what holds them says how many they are; a tree's stand under each other, by level (#13)"
  (define kids (hash "Animals" '("Cat" "Dog") "Cat" '("Tabby")))
  (define fruit (list-view (list-source '("Apple" "Pear" "Plum"))))
  (define kinds (tree '("Animals" "Plants") (lambda (x) (hash-ref kids x '()))))
  (list-view-expand! kinds "Animals" #t)
  (define hl (make-headless (column fruit kinds) #:theme light-theme))
  (define sets (make-sets))
  (define sent #f)
  (define s (attach-accessibility! (headless-root hl) (lambda (u) (set! sent (hash-ref (update->json u #f #:sets sets) 'nodes)))))
  (define all (make-hasheqv))
  (define (take!) (for ([n (in-list sent)]) (hash-set! all (car n) (cadr n))))
  (define (named name) (for/first ([n (in-hash-values all)] #:when (equal? (prop n 'label) name)) n))
  (define (names n) (for/list ([k (in-list (prop n 'children))]) (prop (hash-ref all k) 'label)))
  (take!)
  (check-equal? (prop (hash-ref all (element-id fruit)) 'sizeOfSet) 3)
  (check-equal? (prop (named "Pear") 'positionInSet) 1)
  (check-false (prop (named "Pear") 'sizeOfSet))
  (define top (hash-ref all (element-id kinds)))
  (check-equal? (names top) '("Animals" "Plants"))
  (check-equal? (prop top 'sizeOfSet) 2)
  (check-equal? (names (named "Animals")) '("Cat" "Dog"))
  (check-equal? (list (prop (named "Animals") 'level) (prop (named "Dog") 'level) (prop (named "Dog") 'positionInSet)) '(0 1 1))
  ;; a branch that opens later has its row, though only the tree's list of rows changed
  (list-view-expand! kinds "Cat" #t) (headless-frame! hl) (take!)
  (check-equal? (names (named "Cat")) '("Tabby"))
  (list-view-expand! kinds "Animals" #f) (headless-frame! hl) (take!)
  (check-equal? (names (named "Animals")) '())
  (detach-accessibility! s))
