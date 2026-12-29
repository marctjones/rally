#lang racket/base
;; Copying the rows selected in a list, a tree and a grid, those out of view too (rally #409), and the texts of rows (#466).
(require rackunit racket/set racket/string racket/list
         "../rally/private/elements/list-view.rkt" "../rally/private/elements/grid-view.rkt" "../rally/private/mechanisms/item-source.rkt"
         "../rally/private/mechanisms/grid-source.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/mechanisms/items.rkt"
         "../rally/private/tree/element-author.rkt" "../rally/private/tree/row-texts.rkt" "../rally/private/tree/clipboard.rkt" "../rally/private/tree/keys.rkt"
         "../rally/private/tree/action.rkt" "../rally/private/runtime/root.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")

(define (shown el) (make-headless (column el) #:width 240 #:height 100 #:theme light-theme))
;; What Copy puts on a clipboard that held "before": by the menu's command, or by the key.
(define (copied hl el [how 'menu])
  (parameterize ([current-clipboard (memory-clipboard "before")] [current-key-os 'macosx])
    (root-focus! (headless-root hl) el)
    (case how
      [(menu) (root-perform! (headless-root hl) (action 'copy "Copy" #:edit 'copy))]
      [(key) (headless-key! hl #\c #:mods '(meta))])
    (define got #f)
    (request-clipboard '(text) (lambda (form v) (set! got v)))
    got))
(define (offered hl el) (root-focus! (headless-root hl) el) (hash-ref (root-edits (headless-root hl)) 'copy 'none))

(define many (build-list 1000 (lambda (i) (format "row ~a" i))))

(test-case "a program's own clipboard passes everything on and sees each clip, all by public names (#517)"
  (define-values (make read-of write-of forms-of current)
    (apply values (for/list ([name '(clipboard clipboard-read clipboard-write clipboard-forms current-clipboard)]) (dynamic-require 'rally/transfer name))))
  (define seen '())
  (define usual (memory-clipboard "before"))
  (define own (make (read-of usual) (lambda (c) ((write-of usual) c) (set! seen (cons (clip-ref c 'text) seen))) (forms-of usual)))
  (check-eq? current current-clipboard)
  (define el (list-view (list-source many) #:grow 1 #:selection 'many #:selected-keys (set "row 3")))
  (define hl (shown el))
  (define (got) (define v #f) (request-clipboard '(text) (lambda (_form text) (set! v text))) v)
  (parameterize ([current own] [current-key-os 'macosx])
    (root-focus! (headless-root hl) el)
    (check-equal? (got) "before")
    (headless-key! hl #\c #:mods '(meta))
    (check-equal? (got) "row 3")
    (set-clipboard! (clip (as-text "from code")))
    (check-equal? (got) "from code"))
  (check-equal? seen '("from code" "row 3"))
  (check-exn exn:fail:contract? (lambda () (make 1 2 3))))

(test-case "a list copies the rows chosen, a line each and in their order, out of view or not"
  (define el (list-view (list-source many) #:grow 1 #:selection 'many #:selected-keys (set "row 900" "row 3" "row 500")))
  (define hl (shown el))
  (check-equal? (offered hl el) #t)
  (check-equal? (copied hl el) "row 3\nrow 500\nrow 900")
  (check-equal? (copied hl el 'key) "row 3\nrow 500\nrow 900"))

(test-case "one row, no row, and what is said for a row"
  (define el (list-view (list-source many #:text string-upcase) #:grow 1 #:selected "row 2"))
  (define hl (shown el))
  (check-equal? (copied hl el) "ROW 2")
  (define none (list-view (list-source many) #:grow 1 #:selection 'many))
  (define hl2 (shown none))
  (check-equal? (offered hl2 none) #f)
  (check-equal? (copied hl2 none 'key) "before" "nothing is chosen: the clipboard keeps what it had"))

(test-case "a list with columns copies its cells, unless the program says the row's text"
  (define (table . more) (apply list-source '(ada bo) #:label symbol->string #:cells (lambda (x) (list "36" "Paris")) more))
  (define el (list-view (table) #:columns '(("Name" #f) ("Age" 40) ("Town" 60)) #:grow 1 #:selection 'many #:selected-keys (set 'ada 'bo)))
  (check-equal? (copied (shown el) el) "ada\t36\tParis\nbo\t36\tParis")
  (define own (list-view (list-source '(ada) #:cells (lambda (x) '("36")) #:text (lambda (x) "Ada L.")) #:columns '(("Name" #f) ("Age" 40)) #:grow 1 #:selected 'ada))
  (check-equal? (copied (shown own) own) "Ada L."))

(test-case "a tree copies the rows chosen that its open branches show"
  (define el (list-view (tree-source '("src" "doc") (lambda (d) (if (equal? d "src") many '())))
                        #:expanded (hash "src" #t) #:selection 'many #:selected-keys (set "doc" "row 700") #:grow 1))
  (define hl (shown el))
  (check-equal? (copied hl el) "row 700\ndoc")
  (list-view-expand! el "src" #f)
  (check-equal? (copied hl el) "doc"))

(test-case "a grid copies its cells with tabs, out of view or not, and quotes what has a tab or a line break"
  (define source (grid-source #:rows (lambda () 1000) #:columns (lambda () 4)
                              #:cell (lambda (r c) (if (and (= r 1) (= c 1)) "two\n\"lines\"" (format "~a.~a" r c)))))
  (define el (grid-view #:source source #:selection (grid-selection 0 1 2 2) #:grow 1))
  (define hl (shown el))
  (check-equal? (copied hl el) "0.1\t0.2\n\"two\n\"\"lines\"\"\"\t1.2\n2.1\t2.2")
  (check-equal? (copied hl el 'key) (copied hl el))
  (define far (grid-view #:source source #:selection (grid-selection 990 0 991 3) #:grow 1))
  (check-equal? (copied (shown far) far) "990.0\t990.1\t990.2\t990.3\n991.0\t991.1\t991.2\t991.3"))

(test-case "a grid that is scrolled, with frozen rows and columns, copies the cells selected and not those in view"
  (define source (grid-source #:rows (lambda () 1000) #:columns (lambda () 40) #:cell (lambda (r c) (format "~a.~a" r c))))
  (define el (grid-view #:source source #:selection (grid-selection 0 0 1 3) #:frozen-rows 1 #:frozen-columns 1 #:grow 1))
  (define hl (shown el))
  (grid-view-scroll-to! el 600 30)
  (headless-frame! hl)
  (check-equal? (copied hl el) "0.0\t0.1\t0.2\t0.3\n1.0\t1.1\t1.2\t1.3")
  (grid-view-select! el '(cell 600 30))
  (check-equal? (copied hl el) "600.30"))

(test-case "a grid with no selection copies nothing; while a cell is edited Copy is of its text"
  (define el (grid-view #:source (vector-grid-source '(("abc" "d"))) #:on-edit void #:grow 1))
  (define hl (shown el))
  (check-equal? (offered hl el) #f)
  (check-equal? (copied hl el 'key) "before")
  (define chosen (grid-view #:source (vector-grid-source '(("abc" "d"))) #:selection (grid-selection 0 0 0 1) #:on-edit void #:grow 1))
  (define hl2 (shown chosen))
  (root-focus! (headless-root hl2) chosen)
  (grid-view-begin-edit! chosen)
  (check-equal? (offered hl2 chosen) #f "nothing is selected in the cell's text")
  (parameterize ([current-key-os 'macosx]) (headless-key! hl2 #\a #:mods '(meta)))
  (check-equal? (copied hl2 chosen) "abc"))

(test-case "#:copy: the program's own text or clip, nothing, or the command left to the program"
  (define given '())
  (define (one copy) (list-view (list-source '(a b c)) #:grow 1 #:selection 'many #:selected-keys (set 'c 'a) #:copy copy))
  (define el (one (lambda (items) (set! given items) (string-join (map symbol->string items) "+"))))
  (check-equal? (copied (shown el) el) "a+c")
  (check-equal? given '(a c) "the items, in the rows' order")
  (define two-forms (one (lambda (items) (clip (as-html "<b>a</b>") (as-text "a")))))
  (check-equal? (copied (shown two-forms) two-forms) "a")
  (define refused (one (lambda (items) #f)))
  (check-equal? (copied (shown refused) refused) "before")
  (define left (one #f))
  (define hl (shown left))
  (check-equal? (offered hl left) 'none "so an application's #:run gets the command")
  (define range #f)
  (define grid (grid-view #:source (vector-grid-source '(("a" "b"))) #:selection (grid-selection 0 1 0 0) #:copy (lambda (r) (set! range r) "x") #:grow 1))
  (check-equal? (copied (shown grid) grid) "x")
  (check-equal? range (grid-range 0 0 0 1)))

(test-case "a menu and a strip of tabs have no Copy, and an element that is disabled neither"
  (for ([el (list (list-view (list-source '(a)) #:role 'menu #:selected 'a) (list-view (list-source '(a)) #:role 'tab-list #:selected 'a)
                  (list-view (list-source '(a)) #:selected 'a #:enabled? #f))])
    (check-equal? (hash-ref (root-edits (headless-root (shown el)) #:from el) 'copy 'none) 'none)))

(test-case "the texts of all the rows, read one at a time"
  (define read 0)
  (define el (list-view (list-source many #:label (lambda (s) (set! read (add1 read)) s)) #:grow 1))
  (shown el)
  (set! read 0)
  (define texts (element-row-texts el 'all))
  (check-equal? (row-texts-count texts) 1000)
  (check-equal? read 0)
  (check-equal? (cons ((row-texts-key texts) 999) (row-texts-line texts 999)) '("row 999" . "row 999"))
  (check-equal? read 1)
  (check-false (element-row-texts (column) 'all))
  (define separated (list-view (list-source '(a - b) #:separator? (lambda (x) (eq? x '-)))))
  (check-equal? (row-texts->string (element-row-texts separated 'all)) "a\nb"))
