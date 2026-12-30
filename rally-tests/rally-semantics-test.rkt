#lang racket/base
;; Semantics (docs/DESIGN.md §7 and §11; rally #120, #145, #150): what elements and rows mean is
;; declared once and read once. Headless.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" (except-in "../rally/private/tree/semantics.rkt" semantics) (only-in (submod "../rally/private/tree/semantics.rkt" checked) semantics) "../rally/private/tree/action.rkt"
         "../rally/private/mechanisms/accessibility.rkt" "../rally/private/runtime/accessibility-bridge.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/grid-source.rkt"
         "../rally/private/elements/text.rkt" "../rally/private/elements/image.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/text-field.rkt"
         "../rally/private/elements/list-view.rkt" "../rally/private/elements/grid-view.rkt" "../rally/private/elements/popup.rkt" "../rally/private/elements/scroll-area.rkt"
         "../rally/private/elements/signal-view.rkt" "../rally/private/elements/split-pane.rkt" "../rally/private/elements/menu-strip.rkt" "../rally/private/elements/dock.rkt" "../rally/private/mechanisms/tooltip.rkt"
         "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt" "../rally/private/elements/text-view.rkt"
         (only-in "../rally/private/tree/text-decoration.rkt" line-decoration) (only-in racket/string string-join)
         (only-in "../rally/text.rkt" decoration-set apply-transaction rich-text-extension insert-table table-text state-rich-text rich-text-transaction rich-text-change property-step changes-empty)
         (only-in "../rally/private/mechanisms/dock-layout.rkt" dock-layout dock-tabs))

(define (nodes-with el #:role [role #f] #:name [name #f])
  (let loop ([ns (list (accessibility-root el))])
    (append* (for/list ([n (in-list ns)])
               (define rest (loop (accessibility-node-children n)))
               (if (and (or (not role) (eq? (accessibility-node-role n) role))
                        (or (not name) (equal? (accessibility-node-name n) name)))
                   (cons n rest)
                   rest)))))
(define (show el #:width [w 300] #:height [h 200]) (make-headless el #:width w #:height h #:theme light-theme))

;; The rule that keeps accessibility, Copy and Find from being forgotten: a type with text or rows
;; says what it means. Every element type Rally defines is required above, so all are registered.
(test-case "every element type that shows text or rows gives semantics"
  (define types (element-types))
  (check-true (>= (length types) 14) "the types are registered as define-element runs")
  (for ([t (in-list types)])
    (define names (element-type-properties t))
    (when (or (element-type-has-rows? t) (memq 'text names) (memq 'source names) (memq 'placeholder names))
      (check-true (element-type-has-semantics? t) (format "~a shows text or rows but has no #:semantics" (element-type-name t))))))

(test-case "a value the element's hook gives wrongly is refused with the field's name"
  (check-exn exn:fail:contract? (lambda () (semantics #:role "button")))
  (check-exn exn:fail:contract? (lambda () (semantics #:role 'button #:live 'loud)))
  (check-exn exn:fail:contract? (lambda () (semantics #:role 'group #:relations (hasheq 'near '())))))

(define-element card
  #:merge-children? #t
  #:semantics (lambda (el) (semantics #:role 'group #:actions (list (action 'open "Open" #:run void)))))
(define-element ornament #:exclude-children? #t)

(test-case "merged children name the element and add their actions; excluded ones are not nodes"
  (define c (card (text "Ada") (button "Call")))
  (define top (column c (ornament (text "hidden"))))
  (show top)
  (define n (car (nodes-with top #:name "Ada Call")))
  (check-equal? (accessibility-node-action-names n) '(open press))
  (check-equal? (accessibility-node-children n) '())
  (check-equal? (accessibility-node-read-text n) "Ada Call")
  (check-equal? (nodes-with top #:name "hidden") '()))

(test-case "a label names a field, by its key or itself"
  (define field (text-field "" #:labelled-by '(name-label) #:described-by '(hint)))
  (define top (column (text "Full name" #:key 'name-label) (row field) (text "As on your passport" #:key 'hint)))
  (show top)
  (define n (car (nodes-with top #:role 'text-input #:name "Full name")))
  (check-equal? (accessibility-node-id n) (element-id field))
  (define hint (car (nodes-with top #:name "As on your passport")))
  (check-equal? (hash-ref (accessibility-node-relations n) 'described-by) (list (accessibility-node-id hint)))
  ;; two that name each other end, and an own name wins
  (define a (text-field "" #:labelled-by '(b) #:key 'a)) (define b (text-field "" #:labelled-by '(a) #:key 'b #:name "B"))
  (define both (column a b))
  (show both)
  (check-equal? (length (nodes-with both #:name "B")) 2))

(test-case "a live element's change is announced once, and the first tree announces nothing"
  (define status (signal "Editing")) (define title (signal "Draft"))
  (define top (column (text title) (row #:live 'polite (text status))))
  (define hl (show top))
  (define updates '())
  (attach-accessibility! (headless-root hl) (lambda (u) (set! updates (cons u updates))))
  (check-equal? (accessibility-update-announcements (car updates)) '())
  (signal-set! status "Saved")
  (signal-set! title "Final")
  (headless-frame! hl)
  (check-equal? (accessibility-update-announcements (car updates)) '((polite . "Saved")))
  (headless-frame! hl)
  (check-equal? (length updates) 2))

(test-case "what a live element said before a dialog opened is no news when it closes; what changed meanwhile is (#13)"
  (define status (signal "Editing")) (define asking? (signal #f))
  (define hl (show (column (row #:live 'polite (text status)) (button "Ask") (popup #:kind 'modal #:open? asking? (column (button "OK"))))))
  (define said '())
  (attach-accessibility! (headless-root hl) (lambda (u) (set! said (append said (map cdr (accessibility-update-announcements u))))))
  (define (now! s v) (signal-set! s v) (headless-frame! hl))
  (now! status "Saved")
  (now! asking? #t)
  (now! asking? #f)
  (check-equal? said '("Saved"))
  (now! asking? #t)
  (now! status "Created")
  (now! asking? #f)
  (check-equal? said '("Saved" "Created")))

(test-case "what is wrong with a field is told as the focus leaves it, once, and not when a live text says it (#679)"
  (define (wrong s) (if (regexp-match? #rx"@" s) #f "An address has an @"))
  (define field (text-field "" #:name "Address" #:validate wrong)) (define next (button "Next"))
  (define hl (show (column field next)))
  (define said '())
  (attach-accessibility! (headless-root hl) (lambda (u) (set! said (append said (accessibility-update-announcements u)))))
  (define (go! el) (root-focus! (headless-root hl) el) (headless-frame! hl))
  (go! field)
  (headless-key! hl #\a) (headless-frame! hl)
  (go! next)
  (check-equal? said '((left . "An address has an @")))
  (go! field)
  (go! next)
  (check-equal? (length said) 1 "it was said as the person came back"))

(test-case "a caret that comes into a table in a text says which, and then its cell (#679)"
  (define d0 (text-document "Dear Ada\nYours" #:extensions (list (rich-text-extension))))
  (define-values (change _place) (insert-table (state-rich-text d0) 9 (table-text '(("a" "bb") ("c" "d")))))
  (define view (text-view (apply-transaction d0 (rich-text-transaction d0 change #f)) #:name "Letter"))
  (define hl (show (column view (button "Next"))))
  (define said '())
  (attach-accessibility! (headless-root hl) (lambda (u) (set! said (append said (map cdr (accessibility-update-announcements u))))))
  (root-focus! (headless-root hl) view) (headless-frame! hl)
  (check-equal? said '())
  (define (key! k) (set! said '()) (headless-key! hl k) (headless-frame! hl) said)
  (check-equal? (key! 'down) '("Table, 2 \u00D7 2" "Row 1, column 1"))
  (check-equal? (key! 'tab) '("Row 1, column 2"))
  (check-equal? (key! 'left) '() "to the start of what Tab chose")
  (check-equal? (key! 'left) '("Row 1, column 1") "the end of the cell before")
  (check-equal? (key! 'down) '("Row 2, column 1")))

(test-case "a caret that comes to a heading or a list's item says so, and typing in it doesn't again (#717)"
  (define words "Plan\nDear Ada\nBread\nSalt\nOther\nMore\nEnd\nLast\nWords")
  (define (at s) (caar (regexp-match-positions (regexp-quote s) words)))
  (define (line-end s) (+ (at s) (string-length s)))
  (define d0 (text-document words #:extensions (list (rich-text-extension))))
  (define steps
    (list (property-step (at "Plan") (line-end "Plan") 'heading 1) (property-step (at "Other") (line-end "Other") 'heading 2) (property-step (at "More") (line-end "More") 'heading 2)
          (property-step (line-end "Bread") (add1 (line-end "Bread")) 'list-level 1) (property-step (line-end "Bread") (add1 (line-end "Bread")) 'list-marker 'decimal)
          (property-step (line-end "Last") (add1 (line-end "Last")) 'list-level 1)
          (property-step (line-end "Salt") (add1 (line-end "Salt")) 'list-level 2)))
  (define view (text-view (apply-transaction d0 (rich-text-transaction d0 (rich-text-change (changes-empty (string-length words)) steps) #f)) #:name "Letter"))
  (define hl (show (column view)))
  (define said '())
  (attach-accessibility! (headless-root hl) (lambda (u) (set! said (append said (map cdr (accessibility-update-announcements u))))))
  (root-focus! (headless-root hl) view) (headless-frame! hl)
  (define (key! k) (set! said '()) (headless-key! hl k) (headless-frame! hl) said)
  (check-equal? (key! 'down) '())
  (check-equal? (key! 'down) '("1."))
  (check-equal? (key! 'right) '() "in the same line")
  (check-equal? (key! 'down) '("Bullet, level 2"))
  (check-equal? (key! 'down) '("Heading 2"))
  (check-equal? (key! 'down) '("Heading 2") "another one of the same level")
  (check-equal? (key! 'down) '())
  (check-equal? (key! 'down) '("Bullet") "the last but one line")
  (check-equal? (key! 'down) '()))

(test-case "of an item it is what is shown before it that is said, a program's own prefix too (#727)"
  ;; the prefixes of the program, none of them on the first item: what the text says of the markers is said nowhere
  (define prefixes '(#f "2. " "o" "\u2022" "(iv)" ""))
  (define words (string-join (for/list ([i (in-range 6)]) (format "Item ~a" i)) "\n" #:after-last "\nEnd"))
  (define ends (map car (regexp-match-positions* #rx"\n" words)))
  (define d0 (text-document words #:extensions (list (rich-text-extension))))
  (define steps (append (for/list ([e (in-list ends)]) (property-step e (add1 e) 'list-level 1)) (list (property-step (first ends) (add1 (first ends)) 'list-marker 'decimal))))
  (define d (apply-transaction d0 (rich-text-transaction d0 (rich-text-change (changes-empty (string-length words)) steps) #f)))
  (define own (decoration-set (for/list ([p (in-list prefixes)] [i (in-naturals)] #:when p) (line-decoration (* 7 i) #:prefix p))))
  (define view (text-view d #:name "Letter" #:decorations (list own)))
  (define hl (show (column view)))
  (define said '())
  (attach-accessibility! (headless-root hl) (lambda (u) (set! said (append said (map cdr (accessibility-update-announcements u))))))
  (root-focus! (headless-root hl) view) (headless-frame! hl)
  (define (key! k) (set! said '()) (headless-key! hl k) (headless-frame! hl) said)
  (key! 'down)
  (check-equal? (key! 'up) '("1."))
  (check-equal? (for/list ([_ 5]) (key! 'down)) '(("2.") ("Bullet") ("Bullet") ("(iv)") ("Bullet")))
  (check-equal? (key! 'down) '()))

(test-case "a list, a grid and a dock's tabs say what a person sees of them (#718)"
  (define (said-of el) (map accessibility-node-name (nodes-with el #:role 'label)))
  (define (description-of el) (let ([d (assq 'description (accessibility-node-extras (accessibility-root el)))]) (and d (cdr d))))
  (define none (list-view #:source (list-source '()) #:name "Commands" #:empty "No commands"))
  (define hl (show (column none)))
  (check-equal? (list (said-of none) (description-of none)) '(("No commands") "No commands"))
  (set-property! none 'source (list-source '("Cut"))) (headless-frame! hl)
  (check-equal? (list (said-of none) (description-of none)) '(() #f))
  (define cells (grid-view #:source (vector-grid-source (vector)) #:name "Hours" #:empty "No hours"))
  (show (column cells))
  (check-equal? (list (said-of cells) (description-of cells)) '(("No hours") "No hours"))
  (define panes (dock #:layout (dock-layout (dock-tabs '(a b))) #:pane (lambda (id) (text (symbol->string id)))))
  (show panes)
  (check-equal? (map accessibility-node-name (nodes-with panes #:role 'tab-list)) '("Open tabs")))

(test-case "a key in a cell of a long table does not read all of it for what is said of the caret's place (#694)"
  ;; what is allocated by a key, the least of some, in a table of so many rows
  (define (key-cost rows)
    (define d0 (text-document "Dear Ada\nYours" #:extensions (list (rich-text-extension))))
    (define-values (change _place) (insert-table (state-rich-text d0) 9 (table-text (for/list ([r (in-range rows)]) (list "a" "bb" "c")))))
    (define view (text-view (apply-transaction d0 (rich-text-transaction d0 change #f)) #:name "Letter"))
    (define hl (show (column view)))
    (define said '())
    (attach-accessibility! (headless-root hl) (lambda (u) (set! said (append said (map cdr (accessibility-update-announcements u))))))
    (root-focus! (headless-root hl) view) (headless-frame! hl)
    (headless-key! hl 'down) (headless-frame! hl)
    (check-equal? (car said) (format "Table, ~a \u00D7 3" rows))
    (set! said '())
    (define cost
      (for/fold ([least +inf.0]) ([_ 12])
        (define before (current-memory-use 'cumulative))
        (headless-key! hl #\x) (headless-frame! hl)
        (min least (- (current-memory-use 'cumulative) before))))
    (check-equal? said '() "the caret stays in its cell")
    (headless-key! hl 'tab) (headless-frame! hl)
    (check-equal? said '("Row 1, column 2"))
    cost)
  (define-values (short long) (values (key-cost 20) (key-cost 2000)))
  ;; to read the table took ten million more
  (check-true (< (- long short) 5000000) (format "~a bytes a key in 20 rows, ~a in 2,000" short long)))

(test-case "a field's text runs, caret and selection, and setting them"
  (define field (text-field "Ada Lovelace" #:name "Name"))
  (define hl (show (column field)))
  (define s (attach-accessibility! (headless-root hl) void))
  (define (content) (accessibility-node-content (accessibility-session-node s (element-id field))))
  (check-true (accessibility-action! s (element-id field) 'set-selection '(0 . 3)))
  (headless-frame! hl)
  (check-equal? (text-content-anchor (content)) 0)
  (check-equal? (text-content-caret (content)) 3)
  (check-equal? (map text-run-text (text-content-runs (content))) '("Ada Lovelace"))
  (accessibility-action! s (element-id field) 'replace-selection "Augusta")
  (headless-frame! hl)
  (check-equal? (text-field-value field) "Augusta Lovelace")
  (check-equal? (text-content-caret (content)) 7)
  (accessibility-action! s (element-id field) 'set-selection '(2 . 9999))
  (headless-frame! hl)
  (check-equal? (text-content-caret (content)) 16 "a position past the end is the end"))

(struct note (id title))
(test-case "10,000 rows: a row in view has its value and text; one out of view is selected by its key"
  (define notes (for/list ([i (in-range 10000)]) (note i (format "Note ~a" i))))
  (define reads 0)
  (define chosen #f)
  (define lst (list-view #:source (list-source notes #:key note-id #:label note-title
                                               #:text (lambda (n) (set! reads (add1 reads)) (string-append (note-title n) " body")))
                         #:name "Notes" #:on-select (lambda (n) (set! chosen n))))
  (define hl (show lst))
  (define s (attach-accessibility! (headless-root hl) void))
  (headless-frame! hl)
  (check-equal? reads 0 "no frame and no bridge update reads a row's text")
  (define row (car (nodes-with lst #:name "Note 1")))
  (check-eq? (accessibility-node-presents row) (cadr notes))
  (check-equal? (accessibility-node-read-text row) "Note 1 body")
  (check-equal? (nodes-with lst #:name "Note 9000") '())
  (check-true (accessibility-action! s (element-id lst) 'select 9000))
  (headless-frame! hl)
  (check-equal? (note-id chosen) 9000)
  (check-equal? (accessibility-node-states (car (nodes-with lst #:name "Note 9000"))) '(selected))
  (check-false (list-view-select! lst 'no-such-key)))

(test-case "a grid's cell and row are selected by key, and a row's text is its cells"
  (define g (grid-view #:source (grid-source #:rows (lambda () 1000) #:columns (lambda () 3)
                                             #:cell (lambda (r c) (format "~a,~a" r c))
                                             #:presents (lambda (r c) (cons r c)))))
  (show g)
  (check-true (grid-view-select! g '(cell 700 2)))
  (check-equal? (grid-view-active-cell g) '(700 . 2))
  (define cell (car (nodes-with g #:role 'cell #:name "700,2")))
  (check-equal? (accessibility-node-presents cell) '(700 . 2))
  (check-true (grid-view-select! g '(row 3)))
  (check-equal? (grid-selection-range (grid-view-selection g)) (grid-range 3 0 3 2))
  (check-equal? (accessibility-node-read-text (car (nodes-with g #:role 'row #:name "4"))) "3,0\t3,1\t3,2")
  (check-false (grid-view-select! g '(cell 1000 0))))

(test-case "presents is carried as it is, and #:role and #:name win over the type's"
  (define v (box 'opaque))
  (define t (text "Ada" #:presents v #:role 'link #:name "A person"))
  (check-eq? (semantics-presents (element-semantics t)) v)
  (check-equal? (semantics-role (element-semantics t)) 'link)
  (check-equal? (semantics-name (element-semantics t)) "A person")
  (check-equal? (semantics-text (element-semantics t)) "Ada"))
