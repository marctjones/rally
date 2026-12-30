#lang racket/base
;; A whole window as one ordered text, with each control's range (rally #446).
(require rackunit racket/list racket/string racket/set
         "../rally/private/runtime/root-text.rkt" "../rally/private/runtime/kept-tree.rkt" "../rally/private/runtime/root.rkt" "../rally/private/tree/element-author.rkt"
         "../rally/private/tree/owner.rkt" "../rally/private/tree/action.rkt" "../rally/private/tree/text-decoration.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt"
         "../rally/private/mechanisms/accessibility.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/mechanisms/menu-bar.rkt"
         "../rally/private/controls/simple.rkt" "../rally/private/controls/choice.rkt" "../rally/private/controls/menu.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/text-field.rkt"
         "../rally/private/elements/list-view.rkt" "../rally/private/elements/grid-view.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/elements/menu-strip.rkt" "../rally/private/elements/progress.rkt" "../rally/private/elements/popup.rkt"
         (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless) "../rally/private/theme/default.rkt")

(define (shown el #:height [height 600]) (make-headless el #:width 500 #:height height #:theme light-theme))
(define (read hl #:rows [rows 'shown] #:limit [limit 1000000]) (root->text (headless-root hl) #:rows rows #:limit limit))
(define (part t range) (and range (substring (root-text-string t) (car range) (cdr range))))
(define (of t el) (part t (root-text-range t (element-id el))))

(test-case "a window with a menu bar, a form with a password, a table and a document is one text, with each control's range"
  (define name (text-field "Ada" #:name "Name"))
  (define secret (text-field "swordfish" #:name "Password" #:obscured? #t))
  (define keep (checkbox "Keep me signed in" #:checked? #t))
  (define plan (choice '("Free" "Paid") #:selected "Free" #:name "Plan"))
  (define ok (button "Sign in"))
  (define table (list-view (list-source '(bo cy) #:label symbol->string #:cells (lambda (x) '("36"))) #:columns '(("Who" #f) ("Age" 60)) #:height 90 #:name "People"))
  (define grid (grid-view #:source (vector-grid-source '(("a" "b") ("c" "d"))) #:height 90))
  (define document (text-view (text-document "Dear all,\nit works.") #:height 80 #:name "Letter"))
  (define frame
    (menu-bar-frame (column (row (text "Name") name) (row (text "Password") secret) keep plan ok table grid document)
                    #:bar (menu-bar (bar-menu "&File" (action 'open "Open" #:run void)) (bar-menu "&Edit" (action 'copy "Copy" #:run void))) #:os 'unix))
  (define t (read (shown frame)))
  (check-equal? (string-split (root-text-string t) "\n")
                '("Menu bar" "File" "Edit" "Name" "Ada" "Password" "[x] Keep me signed in" "Plan: Free" "Sign in" "People" "Who\tAge" "bo\t36" "cy\t36"
                  "A\tB" "a\tb" "c\td" "Letter" "Dear all," "it works."))
  (check-false (string-contains? (root-text-string t) "swordfish"))
  (check-false (regexp-match? #rx"\u2022" (root-text-string t)) "nor how long it is")
  (check-equal? (map (lambda (el) (of t el)) (list name keep ok document))
                '("Ada" "[x] Keep me signed in" "Sign in" "Letter\nDear all,\nit works."))
  (check-equal? (of t secret) "" "its name was read just before, and nothing else is told")
  (check-false (root-text-cut? t))
  ;; from a place in the text to the controls there, outermost first
  (define at (caar (regexp-match-positions #rx"cy" (root-text-string t))))
  (define here (root-text-at t at))
  (check-equal? (text-place-role (last here)) 'list-item)
  (check-not-false (member (element-id table) (map text-place-node here)))
  (define cell (last (root-text-at t (caar (regexp-match-positions #rx"d\nLetter" (root-text-string t))))))
  (check-equal? (list (text-place-role cell) (part t (cons (text-place-from cell) (text-place-to cell)))) '(cell "d"))
  ;; every node that assistive technology is given has a place, but for the numbers beside a grid's rows, and what is in a field with a password
  (check-equal? (for/list ([p (root-text-places t)] #:unless (<= 0 (text-place-from p) (text-place-to p) (string-length (root-text-string t)))) p) '())
  (check-equal? (check-duplicates (filter-map text-place-node (root-text-places t))) #f))

(define many (build-list 1000 (lambda (i) (format "row ~a" i))))

(test-case "a long list gives the rows in view, or all of them; those out of view have a key and no node"
  (define el (list-view (list-source many) #:grow 1 #:name "Rows"))
  (define hl (shown (column el) #:height 100))
  (define lines (string-split (root-text-string (read hl)) "\n"))
  (check-equal? (take lines 3) '("Rows" "row 0" "row 1"))
  (check-true (< (length lines) 12))
  (define all (read hl #:rows 'all))
  (check-equal? (string-split (root-text-string all) "\n") (cons "Rows" many))
  (define (place text) (for/first ([p (root-text-places all)] #:when (and (equal? (text-place-key p) text))) p))
  (check-true (exact-integer? (text-place-node (place "row 1"))))
  (check-false (text-place-node (place "row 900")))
  (check-equal? (part all (cons (text-place-from (place "row 900")) (text-place-to (place "row 900")))) "row 900"))

(test-case "a grid gives all its rows, and the cells in view keep their ranges"
  (define source (grid-source #:rows (lambda () 500) #:columns (lambda () 30) #:cell (lambda (r c) (format "~a/~a" r c))))
  (define el (grid-view #:source source #:grow 1))
  (define t (read (shown (column el) #:height 100) #:rows 'all))
  (define lines (string-split (root-text-string t) "\n"))
  (check-equal? (length lines) 501)
  (check-equal? (last lines) (string-join (build-list 30 (lambda (c) (format "499/~a" c))) "\t"))
  (define cells (filter (lambda (p) (and (text-place-node p) (eq? (text-place-role p) 'cell))) (root-text-places t)))
  (check-true (> (length cells) 4))
  (for ([p cells]) (check-equal? (part t (cons (text-place-from p) (text-place-to p))) (text-place-name p))))

(test-case "a limit ends the text, and says so"
  (define hl (shown (column (list-view (list-source many) #:grow 1))))
  (define t (read hl #:rows 'all #:limit 20))
  (check-equal? (root-text-string t) (substring (string-join many "\n") 0 20))
  (check-true (root-text-cut? t))
  (check-true (andmap (lambda (p) (<= (text-place-from p) (text-place-to p) 20)) (root-text-places t)))
  (check-equal? (root-text-string (read hl #:limit 0)) ""))

(test-case "what is in a document stands where it is in its text: an image, an element, a table's cells"
  (define plain (text-document "above\nbelow" #:extensions (list (rich-text-extension))))
  (define-values (change _sel) (insert-table (state-rich-text plain) 6 (table-text '(("one" "two") ("three" "four")))))
  (define-values (with-table _tr) (state-dispatch/filtered plain (rich-text-transaction plain change)))
  (define view (text-view with-table #:grow 1))
  (define t (read (shown (column view))))
  (for ([p (root-text-places t)] #:when (eq? (text-place-role p) 'cell))
    (check-equal? (part t (cons (text-place-from p) (text-place-to p))) (text-place-name p)))
  (check-equal? (length (filter (lambda (p) (eq? (text-place-role p) 'cell)) (root-text-places t))) 4)
  (check-equal? (length (regexp-match* #rx"three" (root-text-string t))) 1 "the cells are in the text once"))

(test-case "what is only named, a number, and what is hidden"
  (define hl (shown (column (progress #:value 0.25 #:name "Copying") (text "hidden" #:visible? #f) (button "X" #:name "Close") (column #:role 'group #:name "Colours" (text "red")))))
  (check-equal? (string-split (root-text-string (read hl)) "\n") '("Copying: 25" "Close" "Colours" "red")))

(test-case "an open popup is read after the window's content, and a modal one alone"
  (define (with modal?) (shown (column (text "behind") (popup #:open? #t #:kind (if modal? 'modal 'menu) (column #:role 'dialog #:name "Sure?" (button "Yes"))))))
  (check-equal? (root-text-string (read (with #f))) "behind\nSure?\nYes")
  (check-equal? (root-text-string (read (with #t))) "Sure?\nYes"))

(test-case "a view held to its own part may not read the window"
  (define hl (shown (text "secret")))
  (define o (make-owner 'guest))
  (check-exn #rx"reaches past" (lambda () (call-as-owner o (lambda () (read hl))))))
