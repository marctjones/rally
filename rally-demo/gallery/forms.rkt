#lang racket/base
;; The gallery's pages of controls: buttons and their kin, and a form.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../rally/element.rkt" "../../rally/main.rkt" "../../rally/forms.rkt" (only-in "../../rally/grid.rkt" grid-view-editing? grid-view-select! record-table record-table-current record-table-records) (only-in "../../rally/objects.rkt" command command-action) (only-in "../../rally/test.rkt" element-semantics semantics-states accessibility-node-children accessibility-node-name accessibility-nodes headless-key! headless-move! headless-root headless-tick! root-focus! root-overlays root-pointer! tooltip-delay))
(provide (contract-out [form-pages (listof page?)]))

;; ---- controls ---------------------------------------------------------------------------------------

(define fruit '("Apple" "Banana" "Cherry" "Damson" "Elderberry"))

(define (controls-view)
  (define presses (signal 0))
  (define on? (signal #t))
  (define bold? (signal #f))
  (define-values (letters? bills?) (values (signal #t) (signal #f)))
  (define picked (signal (car fruit)))
  (define (press!) (signal-update! presses add1))
  (define add (action 'add "Add one" #:icon 'add #:enabled? on? #:run press!))
  (define bold (action 'bold "Bold" #:icon 'text-bold #:checked? bold? #:run (lambda () (signal-update! bold? not))))
  (define zero (action 'zero "Start again" #:run (lambda () (signal-set! presses 0))))
  (scroll-area #:grow 1
    (column #:gap 16 #:padding 4
      (section "Buttons"
               (row #:gap 4 #:align 'center
                    (button "Press me" #:key 'press #:action press! #:tooltip "Counts how often it is pressed")
                    (button "Main action" #:style-class 'accent #:action press!)
                    (button "Quiet" #:style-class 'subtle #:action press!)
                    (button (icon 'save #:look-from 'parent) "With an icon" #:action press!)
                    (button "Cannot press" #:key 'dead #:enabled? #f #:action press!)
                    (text (signal-map (lambda (n) (format "Pressed ~a times" n)) presses) #:key 'presses)))
      (section "On or off"
               (row #:gap 12 #:align 'center
                    (checkbox "Allow Add one" #:key 'allow #:checked? on? #:on-change (lambda (v) (signal-set! on? v)))
                    (checkbox "Checked and disabled" #:checked? #t #:enabled? #f))
               (row #:gap 12 #:align 'center
                    (checkbox "All papers" #:key 'all #:checked? (signal-map (lambda (a b) (if (eq? a b) a 'mixed)) letters? bills?)
                              #:on-change (lambda (v) (signal-set! letters? v) (signal-set! bills? v)))
                    (checkbox "Letters" #:checked? letters? #:on-change (lambda (v) (signal-set! letters? v)))
                    (checkbox "Bills" #:key 'bills #:checked? bills? #:on-change (lambda (v) (signal-set! bills? v)))))
      (section "A choice"
               (row #:gap 12 #:align 'center
                    (choice fruit #:key 'fruit #:name "Fruit" #:selected picked #:on-change (lambda (f) (signal-set! picked f)))
                    (text (signal-map (lambda (f) (string-append "Chosen: " f)) picked) #:key 'picked)))
      (section "A toolbar, made of actions"
               (toolbar #:key 'toolbar #:name "Example" add bold menu-separator zero
                        (submenu "More" (action 'ten "Add ten" #:run (lambda () (signal-update! presses (lambda (n) (+ n 10))))) zero)))
      (section "Tabs"
               (tabs #:key 'tabs #:name "Example" #:min-width 420 #:min-height 90
                     (list (tab "First" (lambda () (column #:padding 8 (text "Each page is made when it is first shown."))) #:icon 'document)
                           (tab "Second" (lambda () (column #:padding 8 (text-field "" #:name "Kept" #:placeholder "Kept while you look at another"))) #:icon 'edit)
                           (tab "Third" (lambda () (column #:padding 8 (text "Left and Right move between tabs."))))))))))

(define controls
  (page 'controls "Controls" #:icon 'settings #:about "Buttons, check boxes, a choice, a toolbar and tabs."
        #:view controls-view
        #:exercise (exercise "Move the pointer from button to button"
                             (lambda (el r)
                               (define buttons (filter button? (element-children (element-parent (part el 'press)))))
                               (lambda (i)
                                 (define-values (x y) (middle (list-ref buttons (modulo i (length buttons)))))
                                 (root-pointer! r 'pointer-move x y))))
        #:checks
        (list
         (check "a click, Space and Return press a button; one that is disabled does nothing"
                (lambda (hl el)
                  (click! hl (part el 'press))
                  (focus-on! hl (part el 'press)) (headless-key! hl 'enter) (type! hl " ")
                  (click! hl (part el 'dead))
                  (expect "presses" (said el 'presses) "Pressed 3 times")))
         (check "an action that cannot run greys its button"
                (lambda (hl el)
                  (define add (car (element-children (part el 'toolbar))))
                  (click! hl add) (click! hl (part el 'allow)) (click! hl add)
                  (expect "greyed" (element-enabled? add) #f)
                  (expect "ran once" (said el 'presses) "Pressed 1 times")))
         (check "a check box over others is neither on nor off while they differ, and a click turns all on"
                (lambda (hl el)
                  (define (all) (semantics-states (element-semantics (part el 'all))))
                  (expect "a dash" (and (memq 'mixed (all)) #t) #t)
                  (click! hl (part el 'all))
                  (expect "on" (and (memq 'checked (all)) #t) #t)
                  (click! hl (part el 'bills))
                  (expect "a dash again" (and (memq 'mixed (all)) #t) #t)))
         (check "a choice opens, and the keyboard chooses"
                (lambda (hl el)
                  (define c (part el 'fruit))
                  (click! hl c) (expect "open" (choice-open? c) #t)
                  (headless-key! hl 'down) (headless-key! hl 'down) (headless-key! hl 'enter)
                  (expect "closed" (choice-open? c) #f)
                  (expect "chosen" (said el 'picked) "Chosen: Cherry")))
         (check "the arrows change tabs, and a page keeps what was typed in it"
                (lambda (hl el)
                  (define t (part el 'tabs))
                  (focus-on! hl (tabs-strip t)) (headless-key! hl 'right)
                  (define field (findf text-field? (element-descendants t)))
                  (focus-on! hl field) (type! hl "here")
                  (focus-on! hl (tabs-strip t)) (headless-key! hl 'right) (headless-key! hl 'left)
                  (expect "the text" (text-field-value (findf text-field? (element-descendants t))) "here")))
         (check "a button's tooltip shows after a rest"
                (lambda (hl el)
                  (define-values (x y) (middle (part el 'press)))
                  (headless-move! hl x y) (headless-tick! hl (+ tooltip-delay 100))
                  (expect "a tooltip" (length (root-overlays (headless-root hl))) 1))))))

;; ---- a form -----------------------------------------------------------------------------------------

(struct person (name email age country about news?) #:transparent)
(define nobody (person "" "" #f "France" "" #f))
(define countries '("France" "Germany" "Kenya" "Japan" "United States"))

(define ((needs ok? message) v) (and (not (ok? v)) message))
(define (email? s) (regexp-match? #px"^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$" s))
(define person-fields
  (list (record-field person name "Name"
                      (text-entry #:placeholder "As you would sign it"
                                  #:validate (needs (lambda (s) (non-empty-string? (string-trim s))) "Everyone has a name")))
        (record-field person email "Email" (text-entry #:placeholder "name@example.org" #:validate (needs email? "An address has an @ and a dot")))
        (record-field person age "Age"
                      (text-entry #:placeholder "In years" #:format (lambda (n) (if n (number->string n) ""))
                                  #:parse (parse-with string->number "A whole number")
                                  #:validate (needs (lambda (n) (and (exact-integer? n) (<= 1 n 130))) "A whole number, 1 to 130")))
        (record-field person country "Country" (choice-entry countries))
        (record-field person about "About you" (text-area-entry #:lines 3))
        (record-field person news? "Send me news" (check-entry))))

(define (form-view)
  (define who (signal nobody))
  (define saved (signal ""))
  (define fields
    (record-form person-fields who #:key 'person #:width 380 #:on-change (lambda (new) (signal-set! who new))))
  (define (save!)
    (when (null? (record-form-check! fields))
      (define p (signal-ref who))
      (signal-set! saved (format "Saved: ~a, ~a, ~a~a" (person-name p) (person-age p) (person-country p) (if (person-news? p) ", wants news" "")))))
  (define (clear!) (signal-set! who nobody) (record-form-reset! fields) (signal-set! saved ""))
  (column #:gap 12 #:align 'start #:padding 4 #:keys (hash 'enter save!)
          fields
          (row #:gap 8 #:align 'center
               (button "Save" #:key 'save #:action save! #:style-class 'accent)
               (button "Clear" #:key 'clear #:action clear!)
               (text saved #:key 'saved #:live 'polite))))

(define (control el key) (record-form-control (part el 'person) key))
(define (fill! hl el . texts)
  (for ([k '(name email age)] [t (in-list texts)]) (focus-on! hl (control el k)) (type! hl t)))
(define (problem el key) (text-field-problem (control el key)))

(define form
  (page 'forms "Forms" #:icon 'edit #:about "A form made from a record and a list of its fields. Each says what is wrong when you leave it."
        #:view form-view
        #:exercise (exercise "Type a letter"
                             (lambda (el r)
                               (root-focus! r (control el 'name))
                               (lambda (i) (press! r (if (= 29 (modulo i 30)) 'backspace (string-ref "a quiet morning by the sea " (modulo i 27)))))))
        #:checks
        (list
         (check "Save says what is missing, and goes to it"
                (lambda (hl el)
                  (fill! hl el "Ada" "ada@example.org") (click! hl (part el 'save))
                  (expect "the age" (problem el 'age) "A whole number")
                  (expect "not saved" (said el 'saved) "")
                  (type! hl "36")
                  (click! hl (control el 'news?)) (click! hl (part el 'save))
                  (expect "saved" (said el 'saved) "Saved: Ada, 36, France, wants news")))
         (check "a wrong value says why once it is left, and stops saying it when put right"
                (lambda (hl el)
                  (fill! hl el "Ada" "ada" "200")
                  (expect "the email" (problem el 'email) "An address has an @ and a dot")
                  (expect "the age, still being typed" (problem el 'age) #f)
                  (headless-key! hl 'enter)
                  (expect "the age" (problem el 'age) "A whole number, 1 to 130")
                  (headless-key! hl 'backspace)
                  (expect "20 is an age" (problem el 'age) #f)))
         (check "a field of several lines takes Return, and its text goes with the rest"
                (lambda (hl el)
                  (focus-on! hl (control el 'about))
                  (type! hl "one") (headless-key! hl 'enter) (type! hl "two")
                  (expect "the text" (text-area-text (control el 'about)) "one\ntwo")
                  (expect "not saved by Return" (said el 'saved) "")
                  (click! hl (part el 'clear))
                  (expect "cleared" (text-area-text (control el 'about)) "")))
         (check "Clear empties the form"
                (lambda (hl el)
                  (fill! hl el "Ada" "ada@example.org" "x") (click! hl (part el 'clear))
                  (expect "empty" (map (lambda (k) (text-field-text (control el k))) '(name email age)) '("" "" ""))))
         (check "a right press in a field opens a menu of the editing commands, which the field runs"
                (lambda (hl el)
                  (fill! hl el "Ada")
                  (define name (control el 'name))
                  (call-with-own-clipboard
                   (lambda ()
                     (define (after label) (choose-at! hl name label) (text-field-text name))
                     (expect "each command" (map after '("Select All" "Cut" "Paste" "Undo")) '("Ada" "" "Ada" ""))))))
         (check "undo takes back typing in a field"
                (lambda (hl el)
                  (fill! hl el "Ada") (headless-key! hl #\z #:mods '(meta))
                  (expect "before" (text-field-text (control el 'name)) ""))))))

;; ---- a record declared once ---------------------------------------------------------------------------

;; One declaration: the struct, what each part may be, and what a person reads of it
(define-record task
  [title "What" (text-value #:validate (needs (lambda (s) (non-empty-string? (string-trim s))) "Say what there is to do"))]
  [hours "Hours" (number-value #:min 0.5 #:max 40 #:step 0.5 #:decimals 1) #:help "Half an hour at least"]
  [who "Who" (choice-value '(ada ben clara) #:label (lambda (w) (string-titlecase (symbol->string w))))]
  [urgent? "Urgent" (boolean-value) #:help "Goes to the top of the list"])

(define (records-view)
  (define tasks (signal (list (task "Read the lease" 1.5 'ada #f) (task "Call the court" 0.5 'ben #t))))
  (define picked (signal 0))
  (define current (signal-map (lambda (ts i) (list-ref ts (min i (sub1 (length ts))))) tasks picked))
  (define (say t) (format "~a, ~a h, ~a~a" (task-title t) (task-hours t) (task-who t) (if (task-urgent? t) ", urgent" "")))
  ;; a command that needs a new one asks for it in a dialog, made from the same declaration
  (define add
    (command 'add "Add a task…" #:keys '((meta shift #\a))
             #:takes (list (record-need task-record "New task" #:done "Add"
                                        #:check (lambda (t) (and (task-urgent? t) (> (task-hours t) 8) "What takes more than a day is not urgent"))))
             #:run (lambda (t) (signal-update! tasks (lambda (ts) (append ts (list t)))) (signal-set! picked (sub1 (length (signal-ref tasks)))))))
  (define rows (list-view #:key 'tasks #:name "Tasks" #:width 260 #:height 170 #:source (signal-map (lambda (ts) (list-source ts #:label say)) tasks) #:selected current
                          #:on-select (lambda (t) (define i (index-where (signal-ref tasks) (lambda (x) (eq? x t)))) (when i (signal-set! picked i) (record-form-reset! fields)))))
  (define fields
    (record-form task-record current #:key 'task #:width 320
                 #:on-change (lambda (t) (signal-update! tasks (lambda (ts) (for/list ([old (in-list ts)] [i (in-naturals)]) (if (= i (signal-peek picked)) t old)))))))
  (column #:gap 12 #:padding 4 #:align 'start #:commands (list add)
          (row #:gap 24 #:align 'start rows fields)
          (button #:key 'add #:action (command-action add rows) #:style-class 'accent)))

(define (dialog-form hl) (for*/first ([o (in-list (root-overlays (headless-root hl)))] [e (in-list (element-descendants o))] #:when (record-form? e)) e))
(define records
  (page 'records "Records" #:icon 'document #:about "One declaration gives the struct, its checks, the form beside the list and the dialog that asks for a new one."
        #:view records-view
        #:exercise (exercise "Type a letter"
                             (lambda (el r)
                               (root-focus! r (record-form-control (part el 'task) 'title))
                               (lambda (i) (press! r (if (= 29 (modulo i 30)) 'backspace (string-ref "a quiet morning by the sea " (modulo i 27)))))))
        #:checks
        (list
         (check "the dialog says what is missing, and adds what is right"
                (lambda (hl el)
                  (click! hl (part el 'add))
                  (define asked (dialog-form hl))
                  (expect "what is missing" (map car (record-form-check! asked)) '("What" "Hours" "Who"))
                  (type! hl "Write to Clara")
                  (expect "still missing" (map car (record-form-check! asked)) '("Hours" "Who"))
                  (headless-key! hl 'escape)
                  (expect "closed" (dialog-form hl) #f)))
         (check "the form beside the list changes the task that is picked"
                (lambda (hl el)
                  (define title (record-form-control (part el 'task) 'title))
                  (focus-on! hl title) (headless-key! hl 'end) (type! hl " again")
                  (expect "the row" (list-ref (map (lambda (n) (accessibility-node-name n)) (accessibility-node-children (car (accessibility-nodes (part el 'tasks))))) 0)
                          "Read the lease again, 1.5 h, ada"))))))


;; ---- a table of records -------------------------------------------------------------------------------

(define matters '#("Lease" "Merger" "Patent" "Will" "Licence" "Dispute" "Audit" "Trademark"))
(define steps '#("read" "draft" "send" "file" "review"))
(define many-tasks
  (for/list ([i (in-range 400)])
    (task (format "~a ~a: ~a" (vector-ref matters (modulo (* i 5) 8)) (add1 (quotient i 8)) (vector-ref steps (modulo i 5)))
          (/ (add1 (modulo (* i 7) 24)) 2.0) (list-ref '(ada ben clara) (modulo (* i 11) 3)) (zero? (modulo i 9)))))

(define (table-view)
  (define tasks (signal many-tasks)) (define current (signal #f))
  (column #:gap 8 #:grow 1
          (text "Press a heading to sort. Return or a letter edits a cell, and Hours takes 0.5 to 40." #:style-class 'secondary)
          (record-table task-record tasks #:key 'table #:name "Tasks" #:grow 1 #:sorted '(title . ascending) #:column-widths (hasheq 'title 220)
                        #:on-select (lambda (t) (signal-set! current t))
                        #:on-change (lambda (old new) (signal-update! tasks (lambda (ts) (for/list ([t (in-list ts)]) (if (eq? t old) new t))))))
          (text (signal-map (lambda (t) (if t (format "~a: ~a hours" (task-title t) (task-hours t)) "No task chosen")) current) #:key 'current)))
(define records-table
  (page 'record-table "Table of records" #:icon 'document #:about "The same declaration as a table: headings sort, and each cell takes what its part may be."
        #:view table-view
        #:exercise (exercise "Sort by hours, up and down"
                             (lambda (el r)
                               (lambda (i) (press! r (if (zero? i) 'up 'enter)))))
        #:checks
        (list
         (check "a wrong number stays in its cell, a right one is taken"
                (lambda (hl el)
                  (define t (part el 'table))
                  (define (hours) (task-hours (record-table-current t)))
                  (root-focus! (headless-root hl) t)
                  (grid-view-select! t '(cell 2 1))
                  (define before (hours))
                  (for ([c "99"]) (headless-key! hl c)) (headless-key! hl 'enter)
                  (expect "refused" (list (grid-view-editing? t) (hours)) (list #t before))
                  (headless-key! hl 'escape)
                  (for ([c "7"]) (headless-key! hl c)) (headless-key! hl 'enter)
                  (expect "taken" (task-hours (caddr (record-table-records t))) 7.0))))))

(define form-pages (list controls form records records-table))
