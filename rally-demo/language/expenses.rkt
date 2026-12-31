#lang rally
;; A table of expenses, edited in place: racket expenses.rkt [NUMBER OF MADE-UP ROWS]
(require racket/match rally/grid "expenses-data.rkt")
(provide expenses)

;; tell!: given what a test looks at: the grid, all the expenses and those shown
(window (expenses start #:tell [tell! void]) "Expenses" #:width 670 #:height 480
        #:on-open (lambda () (tell! table items shown))
        #:menus (menu-bar (bar-menu "&Edit" undo redo menu-separator (edit-entries #:commands '(cut copy paste select-all)) menu-separator add delete))
  (define items (mutable-items start))
  (state sought "")
  (state order #f)          ; #f, or (cons column 'ascending or 'descending)
  (state message "")
  (state choosing #f)       ; the row whose category is being chosen
  (define shown (items-sort (expense-less? order) (items-filter (keeps? sought) items)))
  (derived total
    (format "~a ~a, total ~a" (items-count shown) (if (= (items-count shown) 1) "row" "rows")
            (cents->text (for/sum ([e (items->list shown)]) (expense-cents e)))))

  ;; ---- steps back and forward ----
  ;; A step is a list of (list index before after); before is #f for a row that came, after for one that went
  (state undos '())
  (state redos '())
  (define (do! step)
    (for ([c step])
      (match c
        [(list index #f after) (items-insert! items index after)]
        [(list index _ #f) (items-remove! items index)]
        [(list index _ after) (items-set! items index after)])))
  (define (backwards step) (for/list ([c (reverse step)]) (match c [(list i b a) (list i a b)])))
  (define (change! step)
    (unless (null? step)
      (with-transaction
        (do! step)
        (set! undos (cons step undos))
        (set! redos '())
        (set! message ""))))
  (define (replay! step) (with-transaction (do! step) (set! message "")) (select-expense! (ormap (lambda (c) (or (third c) (second c))) step)))
  (define undo (action 'undo "&Undo" #:edit 'undo #:keys '((meta #\z)) #:enabled? (pair? undos)
                       #:run (lambda () (define step (first undos)) (set! undos (rest undos)) (set! redos (cons step redos)) (replay! (backwards step)))))
  (define redo (action 'redo "&Redo" #:edit 'redo #:keys '((meta shift #\z) (meta #\y)) #:enabled? (pair? redos)
                       #:run (lambda () (define step (first redos)) (set! redos (rest redos)) (set! undos (cons step undos)) (replay! step))))

  ;; ---- what a person does ----
  (define (index-in xs e) (for/first ([i (items-count xs)] #:when (eq? (expense-id (items-ref xs i)) (expense-id e))) i))
  (define (select-expense! e [column #f])
    (define row (index-in shown e))
    (define at (grid-view-active-cell table))
    (when row (grid-view-select! table (list 'cell row (or column (if at (cdr at) 0))))))
  (define (put-text! edit)
    (define cells (grid-range-cells (cell-edit-range edit)))
    (define text (cell-edit-text edit))
    (define-values (step problem)
      (for/fold ([step '()] [problem #f]) ([row (group-by car cells)] #:break problem)
        (define before (items-ref shown (caar row)))
        (define after (for/fold ([e before]) ([c row] #:break (string? e)) (with-text e (cdr c) text)))
        (cond [(string? after) (values '() after)]
              [(equal? before after) (values step #f)]
              [else (values (cons (list (index-in items before) before after) step) #f)])))
    (cond [problem (refuse! problem text (first cells))]
          [else (change! step) (set! message "")]))
  ;; The wrong text goes back into its cell, to be corrected; Escape leaves the cell as it was
  (define reopening? #f)
  (define (refuse! problem text at)
    (set! message problem)
    (set! reopening? #t)
    (call-soon (lambda ()
                 (set! reopening? #f)
                 (when (grid-view-select! table (list 'cell (car at) (cdr at)))
                   (focus! table this-window)
                   (grid-view-begin-edit! table text)))))
  (define add
    (action 'add "&Add Row" #:keys '((meta #\n))
            #:run (lambda ()
                    (define e (expense (gensym) (today) "" "Other" 0))
                    (set! sought "")
                    (change! (list (list (items-count items) #f e)))
                    (focus! table this-window)
                    (select-expense! e 1))))
  (define delete
    (action 'delete "&Delete Row" #:keys '((meta backspace))
            #:run (lambda ()
                    (define range (grid-view-selected-range table))
                    (when range
                      (define ids (for/hasheq ([r (in-range (grid-range-top range) (add1 (grid-range-bottom range)))]) (values (expense-id (items-ref shown r)) #t)))
                      ;; from the last to the first, so that each index is right when its turn comes
                      (change! (for/fold ([step '()]) ([e (items->list items)] [i (in-naturals)] #:when (hash-ref ids (expense-id e) #f))
                                 (cons (list i e #f) step)))))))
  ;; The grid keeps its selection at an index; here it stays on its expense, if that is still shown
  (define (keeping-selection change)
    (define at (grid-view-active-cell table))
    (define e (and at (< (car at) (items-count shown)) (items-ref shown (car at))))
    (change)
    (when e (select-expense! e)))
  (define (sort-by! column)
    (keeping-selection (lambda () (set! order (cons column (if (equal? order (cons column 'ascending)) 'descending 'ascending))))))

  ;; ---- what is shown ----
  (define table
    (grid-view #:grow 1 #:name "Expenses" #:headings? #f #:empty "No expenses"
               #:column-widths (for/hash ([w widths] [i (in-naturals)]) (values i w))
               #:source (items-grid-source shown #:columns 4 #:cell cell-text #:column-label (lambda (c) (list-ref headings c))
                                           #:align (lambda (e c) (if (= c 3) 'end 'start)))
               #:on-edit put-text!
               #:on-clear (lambda (range) (delete))
               #:on-draft (lambda (text)
                            (define at (grid-view-active-cell table))
                            (unless (or text reopening?) (set! message ""))
                            (when (and text at (= (cdr at) 2))
                              (call-soon (lambda () (grid-view-cancel-edit! table) (set! choosing (car at))))))))
  (define (heading title column width)
    (define sorted (lambda () (and order (= (car order) column) (cdr order))))
    (button (string-append title (case (sorted) [(ascending) " ▲"] [(descending) " ▼"] [else ""]))
            #:name title #:value (and (sorted) (symbol->string (sorted)))
            #:width width #:style-class 'subtle #:center? #f #:focus-on-press? #f #:action (lambda () (sort-by! column))))
  (column #:padding 12 #:gap 8
    (row #:gap 8 #:align 'center
      (text-field sought #:grow 1 #:name "Filter" #:placeholder "Filter" #:on-change (lambda (s) (keeping-selection (lambda () (set! sought s)))))
      (button #:action add) (button #:action delete) (button #:action undo) (button #:action redo))
    (row (for/list ([h headings] [w widths] [c (in-naturals)]) (heading h c w)))
    (column #:grow 1
      table
      (popup #:open? (and choosing #t) #:anchor (and choosing (grid-view-cell-rect table choosing 2)) #:on-dismiss (lambda () (set! choosing #f))
        (list-view #:name "Categories" #:width 130 #:height 160 #:activate-on 'click #:source (list-source categories)
                   #:selected (if choosing (expense-category (items-ref shown choosing)) (first categories))
                   #:on-activate (lambda (c)
                                   (define row choosing)
                                   (set! choosing #f)
                                   (when row (put-text! (cell-edit (grid-range row 2 row 2) c)))))))
    (text message #:live 'assertive #:foreground 'error)
    (text total)))

(module+ main
  (set-app-name! "Expenses")
  (define n (match (current-command-line-arguments) [(vector (app string->number (? exact-nonnegative-integer? n))) n] [_ 12]))
  (void (call-now (lambda () (expenses (sample-expenses n)))))
  (wait-for-windows))
