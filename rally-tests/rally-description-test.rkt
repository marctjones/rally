#lang racket/base
;; Views as data (docs/DESIGN.md §11, C3; rally #127, #128, #146): a description draws the elements the
;; same view written with constructors makes, what happens comes back as data, and drawing an equal
;; description again does nothing.
(require rackunit racket/list racket/match (only-in racket/set list->set)
         "../rally/private/description/describe.rkt" "../rally/private/description/description-view.rkt" "../rally/private/description/view-kinds.rkt" "../rally/private/tree/property.rkt" (only-in "../rally/private/controls/menu.rkt" menu menu-entries menu-item-check menu-item-icon)
         (only-in "../rally/private/tree/view-values.rkt" [description forged])
         "../rally/private/tree/element-author.rkt" (only-in "../rally/private/tree/element.rkt" fresh-element-id element-host set-element-host! struct:tree-host tree-host tree-host-invalidated element-type-props) "../rally/private/base/geom.rkt"
         "../rally/private/tree/signal.rkt" "../rally/private/tree/action.rkt" "../rally/private/tree/invoker.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/tree/semantics.rkt"
         "../rally/private/controls/simple.rkt" "../rally/private/controls/choice.rkt" "../rally/private/elements/image.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/list-view.rkt"
         "../rally/private/elements/signal-view.rkt" "../rally/private/theme/default.rkt" (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless) "../rally/private/mechanisms/input.rkt" "../rally/private/tree/drag.rkt")

;; An element tree as a value: types, keys, every property's value and the children. A procedure is
;; compared only by being one, and a source by its rows.
(define (tree-of el)
  (list (element-type-name (element-type el)) (element-key el)
        (for/hasheq ([name (in-hash-keys (element-type-props (element-type el)))])
          (values name (let ([v (property el name)])
                         (cond [(item-source? v) (rows-of v)]
                               [(memq name '(keys actions)) (sort (hash-keys v) string<? #:key (lambda (k) (format "~s" k)))]
                               [(action? v) (action-id v)]
                               [(procedure? v) 'procedure]
                               [(list? v) (map (lambda (x) (if (action? x) (action-id x) x)) v)]
                               [else v]))))
        (map tree-of (element-children el))))
(define (rows-of s)
  (let loop ([items (source-roots s)])
    (for/list ([i (in-list items)])
      (list (source-key s i) (source-label s i) (source-cells s i) (source-detail s i) (source-icon s i) (source-enabled? s i)
            (source-text s i) (loop (source-children s i))))))

(define-check (check-same-tree described made)
  (define a (tree-of (render-view described))) (define b (tree-of made))
  (define d (difference a b))
  (when d (with-check-info (['difference d]) (fail-check))))
;; The first place two trees differ: the property or child, and both values.
(define (difference a b)
  (match-define (list type key props kids) a)
  (match-define (list type2 key2 props2 kids2) b)
  (cond [(not (equal? (list type key) (list type2 key2))) (list (list type key) (list type2 key2))]
        [(for/first ([(n v) (in-hash props)] #:unless (equal? v (hash-ref props2 n #f))) (list type n v (hash-ref props2 n #f)))]
        [(not (= (length kids) (length kids2))) (list type 'children (map car kids) (map car kids2))]
        [else (for/or ([x (in-list kids)] [y (in-list kids2)]) (difference x y))]))

;; Boxes and events for a description-view in a headless window.
(define (show description)
  (define events '())
  (define s (signal description #:equal? eq?))
  (define v (description-view s #:on-event (lambda (e) (set! events (append events (list e))))))
  (define hl (make-headless (column v) #:theme light-theme))
  (values s hl (lambda () (signal-view-child v)) (lambda () (begin0 events (set! events '())))))
(define (set hl s v) (signal-set! s v) (headless-frame! hl))
(define (focus! hl el) (root-focus! (headless-root hl) el))
(define (click! hl el)
  (define b (element-absolute-bounds el))
  (headless-click! hl (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))

;; ---- the same tree (#127's "done when") -----------------------------------------------------------------

(test-case "rows, columns, texts and buttons are the elements their constructors make"
  (check-same-tree
   (column/data #:gap 8 #:padding 12 #:key 'top
                (text/data "Settings" #:style-class 'subtitle)
                (row/data #:gap 6 #:align 'center #:grow 1
                          (button/data "Save" #:action 'save #:style-class 'accent #:tooltip "Save it")
                          (button/data "Delete" #:icon 'delete #:action 'delete #:enabled? #f)
                          (button/data #:icon 'delete #:name "Delete")
                          (button/data "Bold" #:toggle? #t #:checked? #t #:on-change 'bold)))
   (column #:gap 8 #:padding 12 #:key 'top
           (text "Settings" #:style-class 'subtitle)
           (row #:gap 6 #:align 'center #:grow 1
                (button "Save" #:action void #:style-class 'accent #:tooltip "Save it")
                (button (image 'delete #:size #f #:look-from 'parent) "Delete" #:action void #:enabled? #f)
                (button (image 'delete #:size #f #:look-from 'parent) #:name "Delete")
                (button "Bold" #:toggle? #t #:checked? #t #:on-change void)))))

(test-case "a form is a grid of labels and fields"
  (check-same-tree
   (form/data #:padding 4
              (field/data "Ada" #:label "Name" #:key 'name #:on-change 'renamed #:placeholder "Who")
              (field/data 36 #:label "Age" #:kind 'number)
              (field/data #t #:label "Active" #:kind 'check #:on-change 'active)
              (field/data 'b #:label "Plan" #:kind 'choice #:choices '((a . "Free") (b . "Paid"))))
   (grid #:columns (list auto (fr 1)) #:rows (list auto auto auto auto) #:column-gap 8 #:row-gap 6 #:padding 4
         (text "Name" #:grid-row 0 #:grid-column 0)
         (text-field "Ada" #:name "Name" #:key 'name #:on-change void #:placeholder "Who" #:grid-row 0 #:grid-column 1)
         (text "Age" #:grid-row 1 #:grid-column 0)
         (text-field "36" #:name "Age" #:grid-row 1 #:grid-column 1)
         (checkbox "Active" #:checked? #t #:name "Active" #:on-change void #:grid-row 2 #:grid-column 1)
         (text "Plan" #:grid-row 3 #:grid-column 0)
         (choice '("Free" "Paid") #:selected "Paid" #:name "Plan" #:grid-row 3 #:grid-column 1))))

(test-case "a list, a tree and a table are list views over their items"
  (check-same-tree
   (list/data (list (item 1 "Inbox" #:detail "3" #:icon 'folder) (item 2 "Sent" #:enabled? #f #:text "Sent mail"))
              #:selected 1 #:on-select 'chosen #:empty "No boxes" #:grow 1)
   (list-view (list-source '(1 2) #:label (lambda (i) (if (= i 1) "Inbox" "Sent")) #:detail (lambda (i) (and (= i 1) "3"))
                           #:icon (lambda (i) (and (= i 1) 'folder)) #:enabled? (lambda (i) (= i 1))
                           #:text (lambda (i) (if (= i 1) "Inbox" "Sent mail")))
              #:selected 1 #:on-select void #:empty "No boxes" #:grow 1))
  (check-same-tree
   (list/data (list (item "src" "src" #:children (list (item "a" "a.rkt")))) #:expanded (hash "src" #t) #:on-expand 'opened)
   (list-view (tree-source '("src") (lambda (d) (if (equal? d "src") '("a") '())) #:label (lambda (d) (if (equal? d "a") "a.rkt" d)))
              #:expanded (hash "src" #t) #:on-expand void))
  (check-same-tree
   (table/data (list (item 'ada "Ada" #:cells '("36"))) #:columns '("Name" ("Age" 60)) #:on-activate 'open
               #:actions (list (action-data 'remove "Remove" #:keys '(delete))))
   (list-view (list-source '(ada) #:label (lambda (_) "Ada") #:cells (lambda (_) '("36")))
              #:role 'table #:columns '(("Name" #f) ("Age" 60)) #:on-activate void
              #:keys (hash '(delete) void) #:context-menu (list (action 'remove "Remove" #:run void))))   ; an action's key is a list
  (check-same-tree
   (table/data (list (item 'ada "Ada")) #:columns '("Name") #:sorted '(0 . descending) #:on-sort 'sort
               #:selection 'many #:selected-keys '(ada) #:on-select-keys 'choose)
   (list-view (list-source '(ada) #:label (lambda (_) "Ada")) #:role 'table #:columns '(("Name" #f)) #:sorted '(0 . descending) #:on-sort void
              #:selection 'many #:selected-keys (list->set '(ada)) #:on-select-keys void)))

;; ---- events ------------------------------------------------------------------------------------------

(test-case "what happens comes back as the id the description gave, the element's key and the new value"
  (define-values (s hl child events)
    (show (column/data #:align 'start
                       (button/data "Save" #:key 'b #:action 'save #:keys (hash 'f2 'rename))
                       (field/data "Ad" #:key 'name #:on-change 'renamed #:on-enter 'entered)
                       (field/data 3 #:key 'n #:kind 'number #:on-change 'count)
                       (field/data #f #:key 'wrap #:kind 'check #:label "Wrap" #:on-change 'wrapped)
                       (field/data 'a #:key 'plan #:kind 'choice #:choices '((a . "Free") (b . "Paid")) #:on-change 'planned))))
  (match-define (list b name n wrap plan) (element-children (child)))
  (click! hl b)
  (headless-key! hl 'f2)
  (check-equal? (events) (list (view-event 'save 'b #f) (view-event 'rename 'b #f)))
  (focus! hl name) (headless-key! hl 'end) (headless-key! hl #\a) (headless-key! hl 'enter)
  (check-equal? (events) (list (view-event 'renamed 'name "Ada") (view-event 'entered 'name "Ada")))
  (focus! hl n) (headless-key! hl 'end)
  (for ([k '(#\5 #\. #\2 #\x)]) (headless-key! hl k))
  (check-equal? (map view-event-value (events)) '(35 35.0 35.2) "text that is not a number is not reported")
  (click! hl wrap)
  (check-equal? (events) (list (view-event 'wrapped 'wrap #t)))
  (focus! hl plan) (headless-key! hl 'down)
  (check-equal? (events) (list (view-event 'planned 'plan 'b)))
  (check-equal? (choice-selected plan) 'b))

(test-case "a list reports rows by key, and its actions run on the selection, by key and from its menu"
  (define-values (s hl child events)
    (show (list/data (list (item 'a "Apple") (item 'b "Pear" #:children (list (item 'c "Seed")))) #:key 'fruit #:height 100
                     #:on-select 'chosen #:on-activate 'open #:on-expand 'grown
                     #:actions (list (action-data 'eat "Eat" #:keys '((shift meta #\e))) (action-data 'buy "Buy" #:enabled? #f)))))
  (define v (child))
  (focus! hl v)
  (headless-key! hl 'down) (headless-key! hl 'down) (headless-key! hl 'right) (headless-key! hl 'enter)
  (check-equal? (events) (list (view-event 'chosen 'fruit 'a) (view-event 'chosen 'fruit 'b)
                               (view-event 'grown 'fruit '(b #t)) (view-event 'open 'fruit 'b)))
  (headless-key! hl #\e #:mods (list 'shift (shortcut-mod)))
  (check-equal? (events) (list (view-event 'eat 'fruit 'b)))
  (define b (element-absolute-bounds v))
  (headless-right-click! hl (+ (rect-x b) 40) (+ (rect-y b) 5))
  (headless-key! hl 'down) (headless-key! hl 'enter)
  (define got (events))
  (check-equal? (view-event-id (last got)) 'eat "the menu ran the action"))

;; #291: the description's author sorts the items and describes the table again.
(define people '((ada "Ada" 36) (bob "Bob" 7) (cy "Cy" 52)))
(define (people-table sorted)
  (define rows
    (match sorted
      [#f people]
      [(cons column direction)
       (define ascending (sort people (if (= column 0) string<? <) #:key (if (= column 0) second third)))
       (if (eq? direction 'ascending) ascending (reverse ascending))]))
  (table/data (for/list ([p (in-list rows)]) (item (first p) (second p) #:cells (list (number->string (third p)))))
              #:key 'people #:columns '("Name" ("Age" 60)) #:row-height 20 #:height 120 #:selected 'ada
              #:sorted sorted #:on-sort 'sort))

(test-case "a press on a table's heading reports the column and the direction; the next description has the rows in order (#291)"
  (define-values (s hl child events) (show (people-table #f)))
  (define v (child))
  (define (heading i) (list-ref (filter (lambda (n) (eq? (accessibility-node-role n) 'column-header))
                                        (accessibility-node-children (accessibility-root v)))
                                i))
  (define (rows) (map car (rows-of (property v 'source))))
  (define b (element-absolute-bounds v))
  (define (press-age!) (headless-click! hl (+ (rect-x b) (rect-w b) -30) (+ (rect-y b) 10)))
  (press-age!)
  (check-equal? (events) (list (view-event 'sort 'people '(1 . ascending))))
  (check-equal? (rows) '(ada bob cy) "the list sorts nothing itself")
  (set hl s (people-table '(1 . ascending)))
  (check-eq? (child) v)
  (check-equal? (rows) '(bob ada cy))
  (check-equal? (property v 'selected) 'ada "the selected row stays selected")
  (check-not-false (memq 'sorted-ascending (accessibility-node-states (heading 1))))
  (press-age!)
  (check-equal? (events) (list (view-event 'sort 'people '(1 . descending))))
  (set hl s (people-table '(1 . descending)))
  (check-equal? (rows) '(cy ada bob))
  ;; from the keyboard: Home, Up to the sorted heading, Left to the other
  (focus! hl v)
  (for ([k '(home up left enter)]) (headless-key! hl k))
  (check-equal? (last (events)) (view-event 'sort 'people '(0 . ascending))))

(test-case "a list of several reports the keys chosen, and its actions are about all of them (#291)"
  (define (boxes chosen)
    (list/data (list (item 'a "Apple") (item 'b "Pear") (item 'c "Fig")) #:key 'fruit #:height 100 #:row-height 20
               #:selection 'many #:selected-keys chosen #:on-select-keys 'chose
               #:actions (list (action-data 'eat "Eat" #:keys '((shift meta #\e))))))
  (define-values (s hl child events) (show (boxes '())))
  (define v (child))
  (define b (element-absolute-bounds v))
  (define (press! i . mods)
    (for ([what '(pointer-down pointer-up)])
      (root-pointer! (headless-root hl) what (+ (rect-x b) 40) (+ (rect-y b) (* 20 i) 10) #:mods mods)))
  (define (as-sets es) (for/list ([e (in-list es)]) (list (view-event-id e) (list->set (view-event-value e)))))
  (press! 0) (press! 2 (shortcut-mod))
  (check-equal? (as-sets (events)) (list (list 'chose (list->set '(a))) (list 'chose (list->set '(a c)))))
  ;; the answers, late and in an order of their own, undo nothing; another set is a request
  (set hl s (boxes '(a)))
  (check-equal? (property v 'selected-keys) (list->set '(a c)))
  (set hl s (boxes '(c a)))
  (set hl s (boxes '(a c)))
  (check-equal? (property v 'selected-keys) (list->set '(a c)))
  (focus! hl v)
  (headless-key! hl #\e #:mods (list 'shift (shortcut-mod)))
  (check-equal? (as-sets (events)) (list (list 'eat (list->set '(a c)))))
  (set hl s (boxes '(b)))
  (check-equal? (property v 'selected-keys) (list->set '(b))))

(test-case "a row carries the value it presents and its text"
  (define v (render-view (list/data (list (item 1 "Ada" #:presents '(person 1) #:text "Ada Lovelace")))))
  (void (make-headless (column v) #:theme light-theme))
  (define row (car (accessibility-node-children (accessibility-root v))))
  (check-equal? (accessibility-node-presents row) '(person 1))
  (check-equal? (accessibility-node-read-text row) "Ada Lovelace"))

;; ---- drawing again --------------------------------------------------------------------------------------

(define (panel name rows #:extra [extra '()])
  (apply column/data #:gap 4
         (append extra
                 (list (form/data (field/data name #:label "Name" #:key 'name #:on-change 'renamed)
                                  (field/data #t #:label "On" #:kind 'check #:on-change 'on)
                                  (field/data 1 #:label "Pick" #:kind 'choice #:choices '((1 . "One") (2 . "Two")) #:on-change 'picked))
                       (list/data (for/list ([r (in-list rows)]) (item r r)) #:key 'rows #:on-select 'chosen
                                  #:keys (hash 'f2 'edit) #:actions (list (action-data 'drop "Drop")))
                       (button/data "Save" #:action 'save #:key 'save)))))

(test-case "an equal description again makes, sets and lays out nothing (#146)"
  (define-values (s hl child events) (show (panel "Ada" '("a" "b"))))
  (define r (headless-root hl))
  (define top (root-element r))
  (define host (element-host top))
  (define marked '())
  (define v (child))
  (set-element-host! top (struct-copy tree-host host
                                      [invalidated (lambda (el kinds)
                                                     (set! marked (cons (element-type-name (element-type el)) marked))
                                                     ((tree-host-invalidated host) el kinds))]))
  (define id (fresh-element-id))
  (set hl s (panel (string-copy "Ada") (list "a" "b")))
  (check-equal? (- (fresh-element-id) id) 1 "nothing was made")
  (check-equal? marked '() "nothing was set")
  (check-eq? (child) v)
  ;; a change in one place touches that place
  (set! marked '())
  (define id2 (fresh-element-id))
  (set hl s (panel "Ada" '("a" "b" "c")))
  (check-equal? (- (fresh-element-id) id2) 1)
  (check-equal? (sort (remove-duplicates marked) symbol<?) '(list-view signal-view))
  (set-element-host! top host))

(test-case "elements stay by key, with the focus, the caret and what was typed"
  (define-values (s hl child events) (show (panel "Ada" '("a"))))
  (define (field-of) (findf (lambda (e) (equal? (element-key e) 'name)) (element-descendants (child))))
  (define f (field-of)) (define save (last (element-children (child))))
  (focus! hl f) (headless-key! hl 'end) (headless-key! hl #\!)
  (set hl s (panel "Ada" '("b") #:extra (list (text/data "Note" #:key 'note))))
  (check-eq? (last (element-children (child))) save "matched by key")
  (define f2 (field-of))
  (check-eq? f2 f "the form is the next child without a key")
  (check-eq? (root-focused (headless-root hl)) f)
  (check-equal? (text-field-value f) "Ada!" "a description that says what it said leaves what was typed")
  (set hl s (panel "Grace" '("b")))
  (check-equal? (text-field-value f) "Grace"))

(test-case "an answer that comes back late undoes nothing; one that asks for something else is done"
  (define (view text n on? [pick 'a] [sel #f])
    (column/data (field/data text #:on-change 'typed) (field/data n #:kind 'number #:on-change 'count)
                 (field/data on? #:kind 'check #:on-change 'on)
                 (field/data pick #:kind 'choice #:choices '((a . "A") (b . "B") (c . "C")) #:on-change 'picked)
                 (list/data (list (item 1 "one") (item 2 "two") (item 3 "three")) #:selected sel #:on-select 'chosen #:height 90)))
  (define-values (s hl child events) (show (view "" #f #f)))
  (match-define (list f n on pick rows) (element-children (child)))
  (focus! hl f) (for ([c "abc"]) (headless-key! hl c))
  (focus! hl n) (for ([c "4."]) (headless-key! hl c))
  (focus! hl on) (headless-key! hl #\space) (headless-key! hl #\space)
  (focus! hl pick) (headless-key! hl 'down) (headless-key! hl 'down)
  (focus! hl rows) (headless-key! hl 'down) (headless-key! hl 'down)
  (define (now) (list (text-field-value f) (text-field-value n) (property on 'checked?) (choice-selected pick) (property rows 'selected)))
  (define after '("abc" "4." #f c 2))
  (check-equal? (now) after)
  (set hl s (view "a" 4 #t 'b 1)) (check-equal? (now) after)
  (set hl s (view "ab" 4 #f 'c 2)) (check-equal? (now) after)
  (set hl s (view "abc" 4 #f 'c 2)) (check-equal? (now) after)
  (set hl s (view "ABC" 5 #t 'a 3)) (check-equal? (now) '("ABC" "5" #t a 3))
  (set hl s (view "a" 5 #t 'a 3)) (check-equal? (text-field-value f) "a" "nothing is waiting, so this is a request"))

(test-case "check and choice fields change in place; a new label or other choices make a new one"
  (define (view on? pick #:choices [choices '((1 . "One") (2 . "Two"))] #:enabled? [enabled? #t])
    (column/data (field/data on? #:kind 'check #:label "On" #:on-change 'on #:enabled? enabled?)
                 (field/data pick #:kind 'choice #:choices choices #:on-change 'picked)))
  (define-values (s hl child events) (show (view #f 1)))
  (match-define (list c p) (element-children (child)))
  (set hl s (view #t 2 #:enabled? #f))
  (check-equal? (element-children (child)) (list c p))
  (check-true (property c 'checked?))
  (check-false (element-enabled? c))
  (check-equal? (choice-selected p) 2)
  (set hl s (view #t 2 #:choices '((2 . "Two")) #:enabled? #f))
  (check-eq? (first (element-children (child))) c)
  (check-equal? (choice-selected (second (element-children (child)))) 2)
  (set hl s (view #t 2))
  (check-true (element-enabled? (first (element-children (child)))) "an argument no longer given"))

(test-case "a description of another kind takes the old one's place"
  (define-values (s hl child events) (show (text/data "a")))
  (check-true (text? (child)))
  (set hl s (button/data "a"))
  (check-true (button? (child))))

(test-case "a field is emptied by a description that comes together with the answers to what was typed"
  (define (view text n) (column/data (field/data text #:key 'f #:on-change 'typed) (text/data n)))
  (define-values (s hl child events) (show (view "" "1")))
  (define f (first (element-children (child))))
  (focus! hl f) (for ([c "Re"]) (headless-key! hl c))
  (for ([v (list (view "R" "1") (view "Re" "1") (view "" "2"))]) (signal-set! s v))
  (headless-frame! hl)
  (check-equal? (text-field-value f) "")
  (check-equal? (property (second (element-children (child))) 'text) "2")
  (for ([c "a"]) (headless-key! hl c))
  (for ([v (list (text/data "alone") (view "a" "2") (view "" "2"))]) (signal-set! s v))
  (headless-frame! hl)
  (check-equal? (text-field-value (first (element-children (child)))) "" "back to the view before the typing"))

;; ---- what is refused --------------------------------------------------------------------------------------

(test-case "a malformed description is reported and the last good view stays"
  (define-values (s hl child events) (show (text/data "good")))
  (define v (child))
  (define reported '())
  (parameterize ([current-invoker (lambda (thunk default _i)
                                    (with-handlers ([exn:fail? (lambda (e) (set! reported (cons (exn-message e) reported)) default)]) (thunk)))])
    (for ([bad (list "text" (forged 'canvas #f (hasheq) '()) (column/data (text/data "new") (column/data #:gap "x")))])
      (set hl s bad)
      (check-eq? (child) v))
    (set hl s (text/data "better")))
  (check-equal? (length reported) 3)
  (check-regexp-match #rx"not a value for #:gap.*in: '\\(column column\\)" (car reported))
  (check-equal? (property (child) 'text) "better"))

(test-case "check-view: what a forged description cannot hold"
  (define (raw kind props [children '()]) (forged kind #f props children))
  (define-syntax-rule (refused rx v) (check-exn rx (lambda () (check-view v))))
  (refused #rx"no property backdrop" (raw 'row (hasheq 'backdrop 1)))
  (refused #rx"no property background" (raw 'text (hasheq 'background "red")))
  (refused #rx"#:action" (raw 'button (hasheq 'action void)))
  (refused #rx"#:presents" (raw 'text (hasheq 'presents (box 1))))
  (refused #rx"#:width" (raw 'text (hasheq 'width +inf.0)))
  (refused #rx"#:keys" (raw 'text (hasheq 'keys (hash 'f2 void))))
  (refused #rx"no such children" (raw 'text (hasheq) (list (text/data "a"))))
  (refused #rx"immutable hash" (raw 'text (make-hasheq)))
  (refused #rx"children are fields" (form/data (text/data "a")))
  (refused #rx"two children have one key" (row/data (text/data #:key 1) (text/data #:key 1)))
  (refused #rx"two items have one key" (list/data (list (item 1 "a" #:children (list (item 1 "b"))))))
  (refused #rx"this kind of field" (field/data 'c #:kind 'choice #:choices '((a . "A"))))
  (refused #rx"this kind of field" (field/data 3))
  (refused #rx"#:sorted" (table/data '() #:sorted '(0 . up)))
  (refused #rx"no property sorted" (raw 'list (hasheq 'sorted '(0 . ascending))))
  (refused #rx"#:selected-keys" (list/data '() #:selected-keys 'a))
  (refused #rx"chooses one row" (list/data '() #:role 'menu #:selection 'many)))

(test-case "constructors take data: ids for callbacks, no procedure or element, and no other keyword"
  (check-exn #rx"button/data.*contract violation" (lambda () (button/data "a" #:action void)))
  (check-exn #rx"column/data" (lambda () (column/data (text "a"))))
  (check-exn #rx"#:backdrop" (lambda () (apply keyword-apply column/data '(#:backdrop) '(1) '(()))))
  (check-true (plain-data? (panel "a" '("b"))))
  (check-false (plain-data? (vector 1)))
  (check-false (plain-data? (list (signal 1)))))

(test-case "the vocabulary is closed, and follows the property tables"
  (check-equal? view-kinds '(row column text button field list table form editor grid))
  (define (callbacks k) (map property-spec-name (filter callback-property? (kind-properties k))))
  (check-equal? (for/list ([k view-kinds]) (cons k (callbacks k)))
                '((row) (column) (text) (button action on-change) (field on-change on-enter)
                        (list on-activate on-expand on-select on-select-keys)
                        (table on-activate on-select on-select-keys on-sort) (form)
                        (editor on-change on-select on-undo) (grid on-column-move on-column-resize on-edit on-need on-select on-sort))
                "a new callback of an element is a new event of its description: say what value it gives"))

(test-case "an action of a description may be a check item and have an icon (#190)"
  (define (fruit pinned?)
    (list/data (list (item 'a "Apple")) #:key 'fruit #:height 100
               #:actions (list (action-data 'pin "Pin" #:checked? pinned? #:icon 'eye) (action-data 'eat "Eat"))))
  (define-values (s hl child events) (show (fruit #f)))
  (define (entries)
    (define given (property (child) 'context-menu))
    (menu-entries (menu (if (procedure? given) (given) given))))
  (check-equal? (map menu-item-check (entries)) '(off #f))
  (check-equal? (map menu-item-icon (entries)) '(eye #f))
  (signal-set! s (fruit #t))
  (headless-frame! hl)
  (check-equal? (map menu-item-check (entries)) '(on #f) "a new description changes it")
  ;; what is not a check state or an icon's name is refused where it is written
  (check-exn exn:fail:contract? (lambda () (action-data 'pin "Pin" #:checked? 'on)))
  (check-exn exn:fail:contract? (lambda () (action-data 'pin "Pin" #:icon 'no-such-icon))))

(test-case "what a description drags and takes is data, and a drop is an event (#249)"
  (define takes (drop-description 'dropped '((value thing) text) #:actions '(copy)))
  (define-values (s hl child events)
    (show (column/data (text/data "Here" #:key 'here #:drop takes)
                       (text/data "This" #:key 'this #:drag (drag-description #:text "this" #:value '(thing 7) #:on-end 'ended)))))
  (match-define (list here this) (element-children (child)))
  (define (drop! data #:actions [actions '(move copy)])
    (define b (element-absolute-bounds here))
    (root-drop! (headless-root hl) (+ (rect-x b) 1) (+ (rect-y b) 1) data #:actions actions))
  (define given ((property this 'drag) 1 1))
  (check-equal? (drag-data-text (drag-dragged given)) "this")
  (check-equal? (drop! (drag-dragged given)) 'copy "only the actions it names")
  (check-equal? (events) (list (view-event 'dropped 'here (dropped 'value '(thing 7) 'copy #f #f))))
  ((drag-on-end given) 'copy)
  (check-equal? (events) (list (view-event 'ended 'this 'copy)))
  (drop! (drag-data #:text "from elsewhere" #:value '(other 7)))
  (check-equal? (events) (list (view-event 'dropped 'here (dropped 'text "from elsewhere" 'copy #f #f))))
  (check-false (drop! (drag-data #:value '(other 7))) "a value with another tag is not taken")
  (check-false (drop! (drag-data #:text "x") #:actions '(move)))
  (check-equal? (events) '()))

(test-case "the rows of a described list drag their keys, all the chosen ones together, and hear where a drop goes (#249)"
  (define-values (s hl child events)
    (show (list/data (list (item 1 "Milk") (item 2 "Bread") (item 3 "Eggs")) #:key 'list #:height 200
                     #:selection 'many #:selected-keys '(3 1)
                     #:drag-row (row-drag-description 'thing) #:drop-row (drop-description 'moved '((value thing))))))
  (define (dragged i) (drag-dragged ((property (child) 'drag-row) (list-ref (source-roots (property (child) 'source)) i))))
  (check-equal? (drag-data-value (dragged 0)) '(thing 1 3) "in the list's order")
  (check-equal? (drag-data-text (dragged 0)) "Milk\nEggs")
  (check-equal? (drag-data-value (dragged 1)) '(thing 2))
  (define b (element-absolute-bounds (child)))
  (check-equal? (root-drop! (headless-root hl) (+ (rect-x b) 20) (+ (rect-y b) 190) (dragged 1)) 'move)
  (check-equal? (events) (list (view-event 'moved 'list (dropped 'value '(thing 2) 'move 3 'after)))))

(test-case "a forged drag or drop is refused where the view is drawn (#249)"
  (for ([bad (list (hasheq 'drag 'anything) (hasheq 'drop (drag-description #:text "x")))])
    (check-exn exn:fail:contract? (lambda () (render-view (forged 'text #f (hash-set bad 'text "x") '()))))))
