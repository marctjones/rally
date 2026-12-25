#lang racket/base
;; Choosing several rows of a list or a tree (rally #218).
(require (only-in "../rally/private/elements/list/state.rkt" kept-anchor kept-of)
         rackunit "pixels.rkt" racket/list racket/set
         "../rally/private/tree/drag.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/tree/signal.rkt" "../rally/private/tree/keys.rkt" "../rally/private/mechanisms/items.rkt" "../rally/private/mechanisms/item-source.rkt"
         "../rally/private/mechanisms/accessibility.rkt" "../rally/private/runtime/accessibility-bridge.rkt" "../rally/private/tree/action.rkt" racket/class "../rally/private/elements/list-view.rkt" "../rally/private/elements/text.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")

(define (press! hl x y . mods)
  (headless-click! hl x y #:mods mods)
  (void (headless-frame! hl)))
(define (row-y i) (+ (* i 20) 10))
;; A list of several over a to f, with any other keywords of list-view.
(define make
  (make-keyword-procedure
   (lambda (kws vals)
     (define heard '())
     (define given (map cons kws vals))
     (define all (sort (append (if (assq '#:source given) '() (list (cons '#:source (list-source '(a b c d e f)))))
                               (list (cons '#:row-height 20) (cons '#:grow 1) (cons '#:selection 'many)
                                     (cons '#:on-select-keys (lambda (keys) (set! heard (cons keys heard)))))
                               given)
                       keyword<? #:key car))
     (define el (keyword-apply list-view (map car all) (map cdr all) '()))
     (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
     (values el hl (lambda () (if (null? heard) #f (car heard)))))))
(define (chosen el) (sort (set->list (property el 'selected-keys)) symbol<?))
(define-syntax-rule (on-mac body ...) (parameterize ([current-key-os 'macosx]) body ...))

(test-case "a click chooses one row; the shortcut modifier adds and takes away; Shift chooses from the anchor"
  (on-mac
   (define-values (el hl last-heard) (make))
   (press! hl 40 (row-y 1))
   (check-equal? (chosen el) '(b))
   (check-equal? (property el 'selected) 'b)
   (press! hl 40 (row-y 3) 'meta)
   (check-equal? (chosen el) '(b d))
   (check-equal? (property el 'selected) 'd "the row last pressed is the current one")
   (press! hl 40 (row-y 1) 'meta)
   (check-equal? (chosen el) '(d))
   (press! hl 40 (row-y 5) 'shift)                 ; from b, the row last added or taken away, as the systems have it
   (check-equal? (chosen el) '(b c d e f))
   (press! hl 40 (row-y 2) 'shift)                 ; the anchor stays: another range replaces the first
   (check-equal? (chosen el) '(b c))
   (check-equal? (last-heard) (set 'b 'c))
   (press! hl 40 (row-y 0))
   (check-equal? (chosen el) '(a))))

(test-case "the keyboard: an arrow chooses one row, Shift with one a range, Space adds or takes away, the shortcut with A all"
  (on-mac
   (define-values (el hl last-heard) (make #:source (list-source '(a b c d e f) #:enabled? (lambda (x) (not (eq? x 'e))))))
   (root-focus! (headless-root hl) el)
   (headless-key! hl 'down) (headless-key! hl 'down)
   (check-equal? (chosen el) '(b))
   (headless-key! hl 'down #:mods '(shift)) (headless-key! hl 'down #:mods '(shift))
   (check-equal? (chosen el) '(b c d))
   (headless-key! hl 'up #:mods '(shift))
   (check-equal? (chosen el) '(b c))
   (headless-key! hl 'end #:mods '(shift))
   (check-equal? (chosen el) '(b c d f) "a row that cannot be chosen is not among them")
   (headless-key! hl #\space)
   (check-equal? (chosen el) '(b c d))
   (check-equal? (property el 'selected) 'f)
   (headless-key! hl #\a #:mods '(meta))
   (check-equal? (chosen el) '(a b c d f))
   (headless-key! hl 'home)
   (check-equal? (chosen el) '(a))))

(test-case "a controlled set changes only when the application sets it"
  (on-mac
   (define keys (signal (set 'b)))
   (define asked '())
   (define el (list-view #:row-height 20 #:grow 1 #:selection 'many #:source (list-source '(a b c))
                         #:selected-keys keys #:on-select-keys (lambda (ks) (set! asked (cons ks asked)))))
   (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
   (press! hl 40 (row-y 2) 'meta)
   (check-equal? asked (list (set 'b 'c)))
   (check-equal? (chosen el) '(b))
   (signal-set! keys (set 'b 'c))
   (headless-frame! hl)
   (check-equal? (chosen el) '(b c))))

(test-case "what is told: the list can have several chosen, each chosen row is selected, and a row's element hears it"
  (on-mac
   (define-values (el hl last-heard)
     (make #:row (lambda (item selected?) (text (format "~a~a" item (if selected? "!" ""))))))
   (press! hl 40 (row-y 0)) (press! hl 40 (row-y 2) 'meta)
   (define tree (accessibility-tree el))
   (check-true (and (memq 'multiselectable (fourth tree)) #t))
   (check-equal? (for/list ([r (in-list (fifth tree))] #:when (memq 'selected (fourth r))) (second r)) '("a" "c"))
   (check-equal? (for/list ([k (in-list (element-children el))]) (property k 'text)) '("a!" "b" "c!" "d" "e" "f"))))

(test-case "assistive technology adds a row to the chosen and takes it away, and not in a list of one (#299)"
  (define-values (el hl last-heard) (make))
  (define (ask! n action) ((hash-ref (accessibility-node-actions (list-ref (accessibility-node-children (accessibility-root el)) n)) action) #f) (headless-frame! hl))
  (ask! 0 'select) (check-equal? (chosen el) '(a))
  (ask! 2 'toggle-selected) (check-equal? (chosen el) '(a c)) (check-equal? (property el 'selected) 'c)
  (ask! 0 'toggle-selected) (check-equal? (chosen el) '(c))
  (ask! 1 'select) (check-equal? (chosen el) '(b) "select lets go of the others")
  (define one (list-view #:source (list-source '(a b))))
  (make-headless (column one) #:width 200 #:height 200 #:theme light-theme)
  (check-false (memq 'toggle-selected (accessibility-node-action-names (car (accessibility-node-children (accessibility-root one)))))))

(test-case "a press on one of several chosen rows keeps them, so that they can all be dragged; its click chooses the one"
  (on-mac
   (define dragged #f)
   (define-values (el hl last-heard)
     (make #:drag-row (lambda (item)
                        (set! dragged (if (set-member? (property el 'selected-keys) item) (chosen el) (list item)))
                        (drag (drag-data #:value dragged)))))
   (press! hl 40 (row-y 1)) (press! hl 40 (row-y 3) 'shift)
   (check-equal? (chosen el) '(b c d))
   (headless-down! hl 40 (row-y 2)) (headless-move! hl 52 (row-y 2))
   (check-equal? dragged '(b c d))
   (headless-up! hl 52 (row-y 2))
   (check-equal? (chosen el) '(b c d) "a drag is no click")
   (root-pointer! (headless-root hl) 'pointer-down 40 (row-y 2))
   (check-equal? (chosen el) '(b c d))
   (root-pointer! (headless-root hl) 'pointer-up 40 (row-y 2))
   (check-equal? (chosen el) '(c))))

(test-case "a list of one is as before: no set, and the properties of several do nothing"
  (define el (list-view #:row-height 20 #:grow 1 #:source (list-source '(a b c))))
  (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
  (press! hl 40 (row-y 1) 'shift)
  (check-equal? (property el 'selected) 'b)
  (check-true (set-empty? (property el 'selected-keys)))
  (check-false (memq 'multiselectable (fourth (accessibility-tree el)))))

(test-case "in a tree a range is the rows that show between the two"
  (on-mac
   (define kids (hasheq 'a '(a1 a2) 'b '(b1)))
   (define-values (el hl last-heard)
     (make #:source (tree-source '(a b) (lambda (it) (hash-ref kids it '()))) #:expanded (hash 'a #t)))
   (press! hl 60 (row-y 1)) (press! hl 60 (row-y 3) 'shift)
   (check-equal? (chosen el) '(a1 a2 b))))

(test-case "a set the application changes reaches the rows' elements"
  (define keys (signal (set)))
  (define el (list-view #:row-height 20 #:grow 1 #:selection 'many #:source (list-source '(a b c)) #:selected-keys keys
                        #:row (lambda (item selected?) (text (format "~a~a" item (if selected? "!" ""))))))
  (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
  (signal-set! keys (set 'a 'c))
  (headless-frame! hl)
  (check-equal? (for/list ([k (in-list (element-children el))]) (property k 'text)) '("a!" "b" "c!")))

(test-case "elsewhere the shortcut modifier is Control"
  (parameterize ([current-key-os 'windows])
    (define-values (el hl last-heard) (make))
    (press! hl 40 (row-y 0)) (press! hl 40 (row-y 2) 'control)
    (check-equal? (chosen el) '(a c))
    (press! hl 40 (row-y 4) 'meta)
    (check-equal? (chosen el) '(e) "the other key is no modifier of the choice")
    (root-focus! (headless-root hl) el)
    (headless-key! hl #\a #:mods '(control))
    (check-equal? (length (chosen el)) 6)))

(test-case "Shift with nothing chosen yet ranges from the current row; in a tree Shift with Right goes on choosing"
  (on-mac
   (define kids (hasheq 'a '(a1 a2)))
   (define-values (el hl last-heard)
     (make #:source (tree-source '(a b) (lambda (it) (hash-ref kids it '()))) #:expanded (hash 'a #t) #:selected 'a))
   (root-focus! (headless-root hl) el)
   (headless-key! hl 'right #:mods '(shift))          ; an open branch: to its first child
   (check-equal? (chosen el) '(a a1))
   (headless-key! hl 'down #:mods '(shift))
   (check-equal? (chosen el) '(a a1 a2))
   ;; closing the branch hides two chosen rows: the list takes nothing away, and the branch is the current row
   (list-view-expand! el 'a #f)
   (headless-frame! hl)
   (check-equal? (chosen el) '(a a1 a2))
   (check-equal? (property el 'selected) 'a)))

(test-case "a press on a chosen row that is let go on another row chooses neither alone"
  (on-mac
   (define-values (el hl last-heard) (make))
   (press! hl 40 (row-y 1)) (press! hl 40 (row-y 3) 'shift)
   (root-pointer! (headless-root hl) 'pointer-down 40 (row-y 2))
   (root-pointer! (headless-root hl) 'pointer-move 42 (row-y 3))
   (root-pointer! (headless-root hl) 'pointer-up 42 (row-y 3))
   (check-equal? (chosen el) '(b c d))))

(test-case "Select All from a menu reaches a list of several, and no other"
  (on-mac
   (define-values (el hl last-heard) (make))
   (root-focus! (headless-root hl) el)
   (check-equal? (root-edits (headless-root hl)) (hasheq 'select-all #t 'copy #f) "nothing is chosen that could be copied")
   (root-perform! (headless-root hl) (action 'select-all "Select All" #:run void #:edit 'select-all))
   (check-equal? (length (chosen el)) 6)
   (define one (list-view #:row-height 20 #:grow 1 #:source (list-source '(a))))
   (define hl1 (make-headless (column one) #:width 200 #:height 200 #:theme light-theme))
   (root-focus! (headless-root hl1) one)
   (check-equal? (root-edits (headless-root hl1)) (hasheq 'copy #f))))

(test-case "a menu or a list with separators refuses several"
  (check-exn #rx"#:selection 'many is for a list or a tree"
             (lambda ()
               (make-headless (column (list-view #:role 'menu #:selection 'many #:source (list-source '(a b))))
                              #:width 200 #:height 200 #:theme light-theme))))

;; The set is made from the last one by what joins and leaves (rally #328): it has to be the one made from the rows alone.
(test-case "any run of ranges chooses what each range holds, over rows that cannot be chosen, other sets and changed rows"
  (on-mac
   (define n 40)
   (define (can? x) (not (zero? (modulo x 7))))
   (define items (mutable-items (range n)))
   (define keys (signal (set)))
   (define el (list-view #:row-height 20 #:grow 1 #:selection 'many #:source (list-source items #:enabled? can?)
                         #:selected-keys keys #:on-select-keys (lambda (ks) (signal-set! keys ks))))
   (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
   (root-focus! (headless-root hl) el)
   (define rnd (make-pseudo-random-generator))
   (parameterize ([current-pseudo-random-generator rnd])
     (random-seed 328)
     (for ([step (in-range 300)])
       (define at (random n))
       (define anchor (kept-anchor (kept-of el)))
       (define now (items->list items))
       (case (random 8)
         [(0) (list-view-select! el (list-ref now at))]
         [(1) (signal-set! keys (set 1 2 3))]
         [(2) (items-set! items at (list-ref now at)) (items-move! items at (random n))]
         [(3) (headless-key! hl #\a #:mods '(meta))
              (check-equal? (signal-ref keys) (for/set ([x (in-list now)] #:when (can? x)) x))]
         [else
          (when (and anchor (member anchor now))
            (headless-key! hl (list-ref '(up down home end page-up page-down) (random 6)) #:mods '(shift))
            (define a (index-of now anchor)) (define b (index-of now (property el 'selected)))
            (check-equal? (signal-ref keys)
                          (for/set ([x (in-list (take (drop now (min a b)) (add1 (abs (- a b)))))] #:when (can? x)) x)
                          (format "step ~a" step)))]))
     (void (headless-frame! hl)))))

(test-case "a range that grows by a row asks for that row, not for all of it"
  (on-mac
   (define asked 0)
   (define-values (el hl _heard) (make #:source (list-source (build-vector 5000 values) #:enabled? (lambda (x) (set! asked (add1 asked)) #t))))
   (root-focus! (headless-root hl) el)
   (headless-key! hl 'home) (headless-key! hl 'end #:mods '(shift))
   (check-equal? (set-count (property el 'selected-keys)) 5000)
   (set! asked 0)
   (headless-key! hl 'up #:mods '(shift))
   (check-equal? (set-count (property el 'selected-keys)) 4999)
   (check-true (< asked 200) (format "~a rows asked" asked))))

;; ---- the keyboard's way to a heading (rally #292) -----------------------------------------------------------

(define (sortable #:direction [direction 'ltr] #:on-sort? [on-sort? #t])
  (define sorted (signal #f))
  (define el (list-view #:row-height 20 #:grow 1 #:columns '(("Name" #f) ("" 20) ("Size" 60)) #:direction direction
                        #:source (list-source '(a b c) #:cells (lambda (s) (list "" "1")))
                        #:selected 'a #:sorted sorted
                        #:on-sort (and on-sort? (lambda (column direction) (signal-set! sorted (cons column direction))))))
  (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
  (root-focus! (headless-root hl) el)
  (values el hl sorted))
(define (focused-node el) (accessibility-focus-id el))
(define (heading-ids el) (for/list ([n (in-list (accessibility-node-children (accessibility-root el)))]
                                     #:when (eq? (accessibility-node-role n) 'column-header))
                           (accessibility-node-id n)))

(test-case "Up from the first row goes to the headings; Left and Right move, Space and Return press, Down comes back"
  (define-values (el hl sorted) (sortable))
  (headless-key! hl 'up)
  (check-equal? (focused-node el) (first (heading-ids el)) "assistive technology is told the heading")
  (check-equal? (property el 'selected) 'a "the selection stays")
  (headless-key! hl #\space)
  (check-equal? (signal-peek sorted) '(0 . ascending))
  (headless-key! hl 'right)                       ; over the column with no title
  (check-equal? (focused-node el) (second (heading-ids el)))
  (headless-key! hl 'right)                       ; there is no further
  (check-equal? (focused-node el) (second (heading-ids el)))
  (headless-key! hl 'enter)
  (check-equal? (signal-peek sorted) '(2 . ascending))
  (headless-key! hl 'enter)
  (check-equal? (signal-peek sorted) '(2 . descending))
  (headless-key! hl 'down)
  (check-false (member (focused-node el) (heading-ids el)))
  (check-equal? (property el 'selected) 'a "Down came back to the rows and moved nothing")
  (headless-key! hl 'down)
  (check-equal? (property el 'selected) 'b)
  ;; from a row that is not the first, Up moves among rows; from the first it goes to the sorted column's heading
  (headless-key! hl 'up)
  (check-equal? (property el 'selected) 'a)
  (headless-key! hl 'up)
  (check-equal? (focused-node el) (second (heading-ids el))))

(test-case "another key, a press on a row, or the focus going leaves the headings"
  (define-values (el hl sorted) (sortable))
  (headless-key! hl 'up)
  (headless-key! hl 'end)
  (check-equal? (property el 'selected) 'c "End does what it does among rows")
  (check-false (member (focused-node el) (heading-ids el)))
  (headless-key! hl 'home) (headless-key! hl 'up)
  (check-not-false (member (focused-node el) (heading-ids el)))
  (press! hl 40 50)
  (check-false (member (focused-node el) (heading-ids el)))
  (headless-key! hl 'home) (headless-key! hl 'up)
  (root-focus! (headless-root hl) #f)
  (root-focus! (headless-root hl) el)
  (check-false (member (focused-node el) (heading-ids el))))

(test-case "in a right-to-left list Left goes to the next heading; without #:on-sort Up at the first row does nothing"
  (define-values (el hl sorted) (sortable #:direction 'rtl))
  (headless-key! hl 'up)
  (headless-key! hl 'left)
  (check-equal? (focused-node el) (second (heading-ids el)))
  (define-values (plain hl2 sorted2) (sortable #:on-sort? #f))
  (headless-key! hl2 'up)
  (check-equal? (property plain 'selected) 'a)
  (headless-key! hl2 #\space)
  (check-false (signal-peek sorted2)))

(test-case "a host is told the heading as the focus when the keyboard goes there, and the row again when it comes back"
  (define-values (el hl sorted) (sortable))
  (headless-frame! hl)
  (define updates '())
  (attach-accessibility! (headless-root hl) (lambda (u) (set! updates (cons u updates))))
  (headless-key! hl 'up) (headless-frame! hl)
  (check-equal? (accessibility-update-focus (car updates)) (first (heading-ids el)))
  (headless-key! hl 'escape) (headless-frame! hl)
  (check-false (member (accessibility-update-focus (car updates)) (heading-ids el))))

(test-case "the focus ring is on the heading while the keyboard is there, and the row's is gone"
  (define-values (el hl sorted) (sortable))
  (define (strip y) (let ([px (make-bytes (* 4 200))]) (get-argb-pixels (headless-picture hl) 0 y 200 1 px) px))
  (headless-frame! hl)
  (define heading-before (strip 4)) (define row-before (strip 23))
  (headless-key! hl 'up) (headless-frame! hl)
  (check-false (equal? (strip 4) heading-before) "a ring at the heading")
  (check-false (equal? (strip 23) row-before) "the row's ring went")
  (headless-key! hl 'down) (headless-frame! hl)
  (check-equal? (strip 4) heading-before)
  (check-equal? (strip 23) row-before))

(test-case "with no row chosen, and in a list with no rows, Up goes to the headings; Down comes back to a row that shows"
  (define sorted (signal #f))
  (define (make-list rows selected)
    (define el (list-view #:row-height 20 #:grow 1 #:columns '(("Name" #f)) #:source (list-source rows) #:selected selected
                          #:on-sort (lambda (c d) (signal-set! sorted (cons c d)))))
    (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
    (root-focus! (headless-root hl) el)
    (values el hl))
  (define-values (none hl) (make-list '() #f))
  (headless-key! hl 'up) (headless-key! hl 'enter)
  (check-equal? (signal-peek sorted) '(0 . ascending))
  (define-values (long hl2) (make-list (build-list 100 values) 0))
  (headless-key! hl2 'up)
  (root-pointer! (headless-root hl2) 'wheel 40 100 #:dy 40) (headless-frame! hl2)
  (check-true (> (list-view-top long) 10))
  (headless-key! hl2 'down)
  (check-equal? (list-view-top long) 0 "the chosen row shows again"))

(test-case "a press on chosen rows that became a drag leaves nothing behind for a later click"
  (on-mac
   (define-values (el hl last-heard) (make #:drag-row (lambda (item) (drag (drag-data #:value item)))))
   (press! hl 40 (row-y 1)) (press! hl 40 (row-y 3) 'shift)
   (headless-down! hl 40 (row-y 2)) (headless-move! hl 52 (row-y 2)) (headless-up! hl 52 (row-y 2))
   (press! hl 40 (row-y 2) 'meta)
   (check-equal? (chosen el) '(b d) "the shortcut-click took c away, and chose nothing alone")))
