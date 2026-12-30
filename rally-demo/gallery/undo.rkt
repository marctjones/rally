#lang racket/base
;; The gallery's page of undo by source: one text that a person and a program both edit, each with an Undo and a Redo.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../rally/element.rkt" "../../rally/editor.rkt" "../../rally/main.rkt" "../../rally/grid.rkt" "../../rally/work.rkt" (only-in "../../rally-kit/main.rkt" history-list) (only-in "../../rally/test.rkt" find-all [click! press-found!] headless-key! root-focus! shortcut-mod))
(provide (contract-out [undo-pages (listof page?)]))

(define sample "Dear Ada,\n\nWe recieve your letter, and teh parcel came to the right adress.\nPlease write when teh next one is sent.\n")
(define spellings (hash "recieve" "received" "teh" "the" "adress" "address"))

;; One history, and two queues over it: each takes the steps whose source it wants.
(define helper-queue (undo-queue 'helper (lambda (source) (eq? source 'helper))))
(define (new-document)
  (make-editor-state sample #:extensions (list (history-extension #:queues (list person-queue helper-queue)))))

;; What the helper would change in d, as changes: each misspelt word, with the right one.
(define (corrections d)
  (define s (string-of d))
  (for/list ([m (in-list (regexp-match-positions* #px"\\b(?:recieve|teh|adress)\\b" s))])
    (list (car m) (cdr m) (hash-ref spellings (substring s (car m) (cdr m))))))
(define (string-of d) (define t (editor-state-text d)) (rope-ref-string t 0 (rope-length t)))
;; An edit of the helper's: signed with its source, and named for its Undo.
(define (helper-edit d label changes)
  (make-transaction d #:changes changes #:annotations (list (cons source-annotation 'helper) (cons label-annotation label))))

(define (undo-view)
  (define document (signal (new-document) #:equal? eq?))
  (define view
    (text-view document #:key 'text #:name "Letter" #:grow 1 #:on-change (lambda (d tr) (signal-set! document d))))
  (define (helper! label changes-of)
    (define d (text-view-document view))
    (text-view-dispatch! view (helper-edit d label (changes-of d))))
  (define (move! transaction-of queue)
    (define tr (transaction-of (text-view-document view) #:queue queue))
    (when tr (text-view-dispatch! view tr)))
  (define (can? test queue) (signal-map (lambda (d) (test (state-history d) #:queue queue)) document))
  ;; what a queue's Undo would take back
  (define (next-step queue)
    (signal-map (lambda (d)
                  (define h (state-history d))
                  (define id (history-undo-step h #:queue queue))
                  (if id (string-append "Next to undo: " (or (history-node-label h id) "what was typed")) "Nothing to undo"))
                document))
  (define (side name queue id before)
    (row #:key id #:gap 8 #:align 'center
         (text name #:style-class 'heading #:min-width 70)
         before
         (button "Undo" #:key (list id 'undo) #:name (string-append "Undo, " name) #:enabled? (can? history-can-undo? queue)
                 #:action (lambda () (move! undo-transaction queue)))
         (button "Redo" #:key (list id 'redo) #:name (string-append "Redo, " name) #:enabled? (can? history-can-redo? queue)
                 #:action (lambda () (move! redo-transaction queue)))
         (text (next-step queue) #:key (list id 'next) #:style-class 'secondary)))
  (column #:gap 10 #:grow 1 #:padding 4
          (text "Type in the letter, let the helper work on it, and undo either one's edits in any order." #:style-class 'secondary)
          (side "You" person-queue 'you (text "Type below."))
          (side "Helper" helper-queue 'helper
                (row #:gap 8
                     (button "Correct the spelling" #:key 'correct #:enabled? (signal-map (lambda (d) (pair? (corrections d))) document)
                             #:action (lambda () (helper! "Correct the spelling" corrections)))
                     (button "Add a line" #:key 'add
                             #:action (lambda () (helper! "Add a line" (lambda (d) (define end (editor-state-length d)) (list (list end end "Added by the helper.\n"))))))))
          view))

;; ---- what the checks do -----------------------------------------------------------------------------

(define (letter el) (string-of (text-view-document (part el 'text))))
(define (type-at! hl el at s)
  (define v (part el 'text))
  (focus-on! hl v) (text-view-select! v at at) (type! hl s))
(define (press-on! hl el . keys) (for ([k (in-list keys)]) (click! hl (part el k))))
(define corrected (for/fold ([s sample]) ([(wrong right) (in-hash spellings)]) (string-replace s wrong right)))
(define added "Added by the helper.\n")

(define undo-page
  (page 'undo "Undo by source" #:icon 'arrow-undo #:about "You and a program edit one text, and each has an Undo that leaves the other's edits alone."
        #:view undo-view
        #:exercise (exercise "Type a letter and undo it, with a program's edits between"
                             (lambda (el r)
                               (define v (part el 'text))
                               (root-focus! r v) (text-view-select! v 0 0)
                               (lambda (i)
                                 (case (modulo i 4)
                                   [(0) (press! r #\a)]
                                   [(1) (root-focus! r (part el 'add)) (press! r 'enter) (root-focus! r v)]
                                   [(2) (press! r #\z #:mods (list (shortcut-mod)))]
                                   [else (root-focus! r (part el '(helper undo))) (press! r 'enter) (root-focus! r v)]))))
        #:checks
        (list
         (check "the Undo key takes back what you typed, and leaves what the helper did since"
                (lambda (hl el)
                  (type-at! hl el 0 "My ")
                  (press-on! hl el 'correct 'add)
                  (focus-on! hl (part el 'text)) (headless-key! hl #\z #:mods (list (shortcut-mod)))
                  (expect "the letter" (letter el) (string-append corrected added))
                  (headless-key! hl #\z #:mods (list (shortcut-mod)))
                  (expect "the helper's is not the key's to undo" (letter el) (string-append corrected added))))
         (check "the helper's Undo takes back a whole run of corrections, and leaves what you typed since"
                (lambda (hl el)
                  (press-on! hl el 'correct)
                  (type-at! hl el 0 "My ")
                  (press-on! hl el '(helper undo))
                  (expect "the letter" (letter el) (string-append "My " sample))
                  (press-on! hl el '(helper redo))
                  (expect "corrected again" (letter el) (string-append "My " corrected))))
         (check "undone in any order, the edits give back the letter as it was"
                (lambda (hl el)
                  (type-at! hl el 0 "My ") (press-on! hl el 'correct)
                  (type-at! hl el 3 "very ") (press-on! hl el 'add)
                  (press-on! hl el '(helper undo) '(you undo) '(helper undo))
                  (let loop () (when (element-enabled? (part el '(you undo))) (press-on! hl el '(you undo)) (loop)))
                  (expect "the letter" (letter el) sample)))
         (check "typing after the helper's edit was undone leaves its Redo"
                (lambda (hl el)
                  (press-on! hl el 'add '(helper undo))
                  (type-at! hl el 0 "My ")
                  (press-on! hl el '(helper redo))
                  (expect "the letter" (letter el) (string-append "My " sample added))))
         (check "what you undid and did again is still yours: the helper's Undo leaves it"
                (lambda (hl el)
                  (type-at! hl el 0 "My ")
                  (press-on! hl el '(you undo) 'add '(you redo))
                  (expect "both" (letter el) (string-append "My " sample added))
                  (press-on! hl el '(helper undo))
                  (expect "yours alone" (letter el) (string-append "My " sample))))
         (check "each side's buttons say whether it has something to undo, and what"
                (lambda (hl el)
                  (define (enabled) (for/list ([k '((you undo) (you redo) (helper undo) (helper redo))]) (element-enabled? (part el k))))
                  (expect "at first" (enabled) '(#f #f #f #f))
                  (press-on! hl el 'correct)
                  (expect "after the helper's edit" (enabled) '(#f #f #t #f))
                  (expect "named" (said el '(helper next)) "Next to undo: Correct the spelling")
                  (type-at! hl el 0 "x")
                  (expect "after yours" (enabled) '(#t #f #t #f))
                  (press-on! hl el '(helper undo))
                  (expect "after its undo" (enabled) '(#t #f #f #t))))
         (check "your caret stays in its place in the words when the helper edits, undoes and redoes"
                (lambda (hl el)
                  (define v (part el 'text))
                  (define (before-caret) (define-values (_ c) (text-view-selection v)) (substring (letter el) (- c 6) c))
                  (define at (cdar (regexp-match-positions #rx"Please" sample)))
                  (text-view-select! v at at)
                  (for ([k '(correct (helper undo) (helper redo))])
                    (press-on! hl el k)
                    (expect (format "after ~a" k) (before-caret) "Please")))))))

;; ---- a table ----------------------------------------------------------------------------------------

;; Undo for data that is no text. The table is two values side by side: the rows, a list of numbers, and the cells, a hash
;; of a hash for each row. A row put in or taken out is a list change beside a keyed one, and an edited cell is a keyed
;; one, so an edit of one cell can be undone while others were edited, or rows moved, since.
(struct sheet (table history))
(define columns '#("Item" "Pieces" "Price"))
(define first-table
  (vector-immutable '(1 2 3) (hash 1 (hash 0 "Paper" 1 "10") 2 (hash 0 "Pencils" 1 "24") 3 (hash 0 "Rulers" 1 "3"))))
(define (record s change source label)
  (define-values (table _back) (change-apply change (sheet-table s)))
  (sheet table (history-record (sheet-history s) change (sheet-table s) #:source source #:label label)))
(define (move s go queue)
  (define-values (history change _selection) (go (sheet-history s) (sheet-table s) #:queue queue))
  (cond [history (define-values (table _back) (change-apply change (sheet-table s))) (sheet table history)]
        [else s]))

(define (table-view)
  (define state (signal (sheet first-table (make-history #:queues (list person-queue helper-queue)))))
  (define (rows) (vector-ref (sheet-table (signal-peek state)) 0))
  (define (cells) (vector-ref (sheet-table (signal-peek state)) 1))
  (define (do! change source label) (signal-update! state (lambda (s) (record s change source label))))
  (define (cell r c) (if (zero? r) (vector-ref columns c) (hash-ref (hash-ref (cells) (list-ref (rows) (sub1 r))) c "")))
  (define (put-cells range s)
    (apply keyed-change
           (for/list ([rc (in-list (grid-range-cells range))] #:when (positive? (car rc)))
             (keyed-set (list (list-ref (rows) (sub1 (car rc))) (cdr rc)) s))))
  (define grid
    (data-grid #:key 'table #:grow 1 #:name "Order" #:frozen-rows 1
               #:source (grid-source #:rows (lambda () (add1 (length (rows)))) #:columns (lambda () (vector-length columns)) #:cell cell
                                     #:cell-kind (lambda (r c) (if (zero? r) 'header 'plain))
                                     #:editable? (lambda (r c) (positive? r))
                                     #:revision state)
               #:on-edit (lambda (e) (do! (parts-change #f (put-cells (cell-edit-range e) (cell-edit-text e))) 'person "Change a cell"))
               #:on-clear (lambda (range) (do! (parts-change #f (put-cells range "")) 'person "Clear cells"))))
  (define (add-row!)
    (define id (add1 (apply max 0 (append (rows) (hash-keys (cells))))))
    (do! (parts-change (list-splice (rows) (length (rows)) (length (rows)) (list id)) (keyed-set (list id) (hash))) 'person "Add a row"))
  (define (delete-first!)
    (do! (parts-change (list-splice (rows) 0 1 '()) (keyed-remove (list (car (rows))))) 'person "Delete the first row"))
  (define (price!)
    (define prices
      (for/list ([id (in-list (rows))] #:when (string=? (hash-ref (hash-ref (cells) id) 2 "") "")) (keyed-set (list id 2) "1.50")))
    (when (pair? prices) (do! (parts-change #f (apply keyed-change prices)) 'helper "Fill in the prices")))
  (define (side name queue id . before)
    (define (can? test) (signal-map (lambda (s) (test (sheet-history s) #:queue queue)) state))
    (apply row #:key id #:gap 8 #:align 'center
           (append (list (text name #:style-class 'heading #:min-width 70)) before
                   (list (button "Undo" #:key (list id 'undo) #:name (string-append "Undo, " name) #:enabled? (can? history-can-undo?)
                                 #:action (lambda () (signal-update! state (lambda (s) (move s history-undo queue)))))
                         (button "Redo" #:key (list id 'redo) #:name (string-append "Redo, " name) #:enabled? (can? history-can-redo?)
                                 #:action (lambda () (signal-update! state (lambda (s) (move s history-redo queue)))))))))
  (column #:gap 10 #:grow 1 #:padding 4
          (text "Type in the cells, let the helper fill in prices, and undo either one's edits in any order." #:style-class 'secondary)
          (side "You" person-queue 'you
                (button "Add a row" #:key 'add-row #:action add-row!)
                (button "Delete the first row" #:key 'delete-row #:action delete-first!
                        #:enabled? (signal-map (lambda (s) (pair? (vector-ref (sheet-table s) 0))) state)))
          (side "Helper" helper-queue 'helper (button "Fill in the prices" #:key 'price #:action price!))
          (text (signal-map (lambda (s) (format "~a rows, ~a steps" (length (vector-ref (sheet-table s) 0)) (length (history-steps (sheet-history s))))) state)
                #:key 'count #:style-class 'secondary)
          grid))

(define table-page
  (page 'undo-table "Undo in a table" #:icon 'arrow-undo #:about "Undo for data that is no text: rows are changes to a list, cells to a hash."
        #:view table-view
        #:checks
        (list
         (check "a row taken out comes back with the price the helper put in it"
                (lambda (hl el)
                  (define (shown r c) (grid-source-cell (property (findf grid-view? (element-descendants el)) 'source) r c))
                  (press-on! hl el 'price 'delete-row)
                  (expect "the first row" (shown 1 0) "Pencils")
                  (press-on! hl el '(you undo))
                  (expect "it is back" (list (shown 1 0) (shown 1 2)) '("Paper" "1.50"))
                  (press-on! hl el 'add-row '(helper undo))
                  (expect "the prices are gone, the new row is not" (list (shown 1 2) (said el 'count)) '("" "4 rows, 1 steps")))))))

;; ---- a program's own value, with the steps that led to it (rally/work) ------------------------------------

(define matters (hash 'lease (hash 'name "Lease" 'state "Open") 'licence (hash 'name "Licence review" 'state "Open")))
(define assistant (author 'script "Assistant"))
(define (work-view)
  (define state (signal (work matters)))
  (define keep? (signal #f))
  (define (change! label id field v)
    (signal-update! state (lambda (w) (work-change w label (lambda (ms) (hash-set ms id (hash-set (hash-ref ms id) field v))) #:group (and (eq? field 'name) id)))))
  (define (part-of id field) (signal-map (lambda (w) (hash-ref (hash-ref (work-value w) id) field)) state))
  (define (matter id)
    (row #:gap 8 #:align 'center
         (text-field (part-of id 'name) #:key id #:name "Matter" #:width 200 #:on-change (lambda (s) (change! "Rename a matter" id 'name s)))
         (text (part-of id 'state) #:key (list id 'state) #:min-width 60)
         (button "Close" #:key (list id 'close) #:action (lambda () (change! "Close a matter" id 'state "Closed")))
         (button "Let the assistant close it" #:key (list id 'assistant)
                 #:action (lambda () (call-as-author assistant (lambda () (change! "Close a matter" id 'state "Closed")))))))
  (column #:gap 10 #:grow 1 #:padding 4
          (text "Undo takes back the last step, whoever made it. In the list any step can be taken back by itself." #:style-class 'secondary)
          (matter 'lease) (matter 'licence)
          (row #:gap 8 (button #:key 'undo #:action (work-undo-action state)) (button #:key 'redo #:action (work-redo-action state)))
          (history-list (signal-map (lambda (w) (cons (work-history w) (work-value w))) state) #:key 'steps #:grow 1
                        #:on-undo (lambda (step) (signal-update! state (lambda (w) (define r (work-take-back w step #:dependents 'with)) (if (work? r) r w)))))
          ;; what its file would hold beside the value, for whoever gets the file can read it
          (checkbox "Keep the steps in the file" #:checked? keep? #:key 'keep #:on-change (lambda (on?) (signal-set! keep? on?)))
          (text (computed (lambda ()
                            (define steps (work->steps-data (signal-ref state)))
                            (cond [(not (signal-ref keep?)) "The file holds the matters alone."]
                                  [(null? steps) "There are no steps yet."]
                                  [else (format "Whoever gets the file can read: ~a" (string-join (for/list ([s (in-list steps)]) (format "~a (~a)" (car s) (was-of s))) ", "))])))
                #:key 'file #:style-class 'secondary)))
;; What a step's data say was there before
(define (was-of s)
  (define what (cadddr s))
  (string-join (for/list ([d (in-list (cdr what))]) (format "it was \u201C~a\u201D" (cadr d))) ", "))
(define work-page
  (page 'undo-work "Undo for a program's data" #:icon 'arrow-undo #:about "A program's own value with every step that led to it: who did what, and taking back any one."
        #:view work-view
        #:checks
        (list
         (check "one step is taken back from the list, and what came after it stays"
                (lambda (hl el)
                  (define (state-of id) (said el (list id 'state)))
                  (press-on! hl el '(lease close) '(licence assistant))
                  (press-found! (cadr (find-all hl #:role 'list-item)))
                  (press-found! (last (find-all hl #:role 'button #:name "Undo")))
                  (expect "the lease alone is open again" (list (state-of 'lease) (state-of 'licence)) '("Open" "Closed"))
                  (press-on! hl el 'undo)
                  (expect "Undo goes on with the assistant's" (state-of 'licence) "Open")))
         (check "the file tells what was there before only where the steps are kept in it"
                (lambda (hl el)
                  (press-on! hl el '(lease close))
                  (expect "at first" (said el 'file) "The file holds the matters alone.")
                  (press-on! hl el 'keep)
                  (expect "with the steps" (said el 'file) "Whoever gets the file can read: Close a matter (it was \u201COpen\u201D)"))))))

(define undo-pages (list undo-page table-page work-page))
