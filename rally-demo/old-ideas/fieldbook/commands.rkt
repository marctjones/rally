#lang racket/base
;; What can be done with the things of a fieldbook, each said once: a record, a table, a field, a step and a proposal are kinds, and a
;; command says which of them it takes. From that come the menus on each thing wherever it shows, and what an assistant may propose.
;;
;; An assistant's proposal is a script (rally/scripts): a list of steps, {"command": "set-value", "with": {"record": ["Repairs", "New pegs"], ...}}. It
;; is tried by running it: in a book of its own, made of the file's value, which is then thrown away. After a yes it runs in the book of the file.
;;
;; What a person did with these commands can become a script too, and is a command then (saved-scripts). It is a thing in the file like a record, so
;; it is kept there, can be taken back, and is in a what-if.
(require racket/contract/base racket/list racket/string json (except-in "../../../rally/main.rkt" step-number) "../../../rally/objects.rkt" "../../../rally/forms.rkt" "../../../rally/work.rkt" "../../../rally/scripts.rkt"
         "../base/things.rkt" "../base/past.rkt" "../base/formula.rkt" "model.rkt" "making.rkt" "backwards.rkt" "book.rkt")
(define-record rule-form
  [rule "When is it so?" (text-value #:lines 3 #:placeholder "Due is before 2027-03-18 and Status is not Done")])

(provide
 (contract-out
  [book-commands (-> book? (listof command?))]
  [reading-commands (-> book? (listof command?))]                           ; for scripts
  [commands-of (-> book? (listof command?))]                                ; the same ones each time
  [command-called (-> (listof command?) symbol? command?)]
  [run-in (-> book? symbol? any/c ... any)]                                 ; by the toolbar and the keyboard
  [as-typed (-> book? thing? field? string? (-> any) any)]                  ; what a person types into a field is set-value
  [steps-to-pick (-> book? signal?)]
  [scripts-of (-> things? (listof thing?))]
  [saved-scripts (-> book? signal?)]                                        ; a list of (cons thing command), or of #f where it can't be read
  [commands-in (-> book? signal?)]                                          ; book-commands and the saved scripts, for the menus
  [keep-script! (-> book? script? any)]
  [for-assistants (-> (listof command?) (listof jsexpr?))]
  [runs->proposal (-> string? string? string? any/c proposal?)]             ; by: the assistant's name
  [came-and-went (-> things? things? (listof string?))]
  [struct cell ([record string?] [field field?] [old string?] [new string?])]
  [changed-cells (-> things? things? (listof cell?))]
  [rule-counts (-> things? things? (listof string?))]                      ; of new rules, for how many records each is so: no names
  [effects (->* (things? things?) (exact-nonnegative-integer?) (listof string?))]))

(define-record new-field-form
  [field "Name, or name = formula" (text-value #:placeholder "Deposit = Total / 2")]
  [holds "What it holds" (choice-value (map car types) #:label (lambda (t) (cdr (assoc t types)))) #:default "text"]
  [choices "For a list: a line for each" (text-value #:lines 3) #:default ""]
  [to "For another record: its table" (text-value) #:default ""])

(define-record reach-form
  [value "The result that is wanted" (text-value #:placeholder "400")]
  [by "By changing this field" (text-value #:placeholder "Hours") #:default ""])

(define (book-kinds b)
  ;; a thing by its id, or by the names that a person sees: a record as ["Repairs", "New frets"], a field as ["Repairs", "Hours"]
  (define (id-of key by-names)
    (cond [(string? key) key]
          [(and (list? key) (= 2 (length key)) (andmap string? key)) (define t (table-called (now b) (first key))) (and t (by-names t (second key)))]
          [else #f]))
  (define ((thing-of what) v) (and (thing? v) (eq? what (thing-kind v))))
  (define (find-thing what id) (define t (and id (store-thing (now b) id))) (and t (eq? what (thing-kind t)) t))
  (define a-record
    (kind 'record (thing-of 'record) #:key-help "[table, the record's name], as [\"Repairs\", \"New frets\"]" #:key thing-id #:label (lambda (r) (record-title (now b) (thing-id r)))
          #:find (lambda (key _) (find-thing 'record (id-of key (lambda (t name) (record-called (now b) t name)))))))
  (define a-table (kind 'table (thing-of 'table) #:key-help "The table's name" #:key thing-id #:label (lambda (t) (thing-field t 'name)) #:find (lambda (key _) (and (string? key) (or (find-thing 'table key) (find-thing 'table (table-called (now b) key)))))))
  (define a-field
    (kind 'field field? #:key-help "[table, the field's name], as [\"Repairs\", \"Hours\"]" #:key field-id #:label field-label
          #:find (lambda (key _) (define id (id-of key (lambda (t name) (let ([f (field-called (now b) t name)]) (and f (field-id f)))))) (and id (field-of (now b) id)))))
  (define a-step (kind 'step moment? #:key moment-id #:label moment-label #:find (lambda (id _) (findf (lambda (m) (eqv? id (moment-id m))) (work-past (signal-peek (book-state b)))))))
  (define a-proposal (kind 'proposal proposal? #:key proposal-title #:label proposal-title #:find (lambda (t _) (findf (lambda (x) (equal? t (proposal-title x))) (signal-peek (book-proposed b))))))
  (values a-record a-table a-field a-step a-proposal))

(define made (make-ephemeron-hasheq))
(define (commands-of b) (hash-ref! made b (lambda () (book-commands b))))
(define (run-in b id . things) (command-run-on (command-called (commands-of b) id) #f things))
(define (as-typed b r f words change) (call-as-command (command-called (commands-of b) 'set-value) (list r f words) change))

;; ---- scripts of what was done -----------------------------------------------------------------------

(define (steps-to-pick b) (signal-map (lambda (ds) (take ds (min 30 (length ds)))) (steps-done #f (book-state b))))
(define (scripts-of v) (store-things v 'script))
(define (thing->script t) (data->script (string->jsexpr (thing-field t 'steps))))
(define saved (make-ephemeron-hasheq))
;; A script can use those that were made before it, so none leads back to itself
(define (saved-scripts b)
  (define (who) (let ([a (current-author)]) (if (author? a) (author-name a) (book-author b))))        ; an assistant that runs it, or the person
  (define (as-command t before)
    (cons t (with-handlers ([exn:fail? (lambda (_) #f)])                    ; the file came from elsewhere
              (script->command (thing->script t) (append (commands-of b) (filter values (map cdr before))) #:id (string->symbol (thing-field t 'id)) #:work (book-state b) #:author who))))
  (hash-ref! saved b (lambda () (signal-map (lambda (ts) (for/fold ([all '()]) ([t (in-list ts)]) (append all (list (as-command t all))))) (signal-map scripts-of (book-value b) #:equal? equal?)))))
(define (commands-in b) (signal-map (lambda (made) (append (commands-of b) (filter values (map cdr made)))) (saved-scripts b)))
(define (keep-script! b s)
  (define id (script-id s))
  (cond [(or (memq id (map command-id (append (commands-of b) (reading-commands b)))) (ormap (lambda (t) (equal? (symbol->string id) (thing-field t 'id))) (scripts-of (now b))))
         (off-because (format "There is a command called ~a already." (script-name s)))]
        [else (change! b (format "Make the Script ~a" (script-name s))
                       (lambda (v) (define-values (v1 _) (add-thing v 'script (hasheq 'name (script-name s) 'id (symbol->string id) 'steps (jsexpr->string (script->data s))))) v1))]))

(define (words name title [default #f]) (value-need name title (text-value) #:default (and default (lambda () default))))
(define (book-commands b)
  (define-values (a-record a-table a-field a-step a-proposal) (book-kinds b))
  (define open? (open-to-change b))
  (define ((if-open [more (lambda (_) #t)]) v) (let ([o (signal-peek open?)]) (if (eq? o #t) (more v) o)))
  (define a-script (kind 'script (lambda (v) (and (thing? v) (eq? 'script (thing-kind v)))) #:key thing-id #:label (lambda (t) (thing-field t 'name))
                         #:find (lambda (id _) (define t (store-thing (now b) id)) (and t (eq? 'script (thing-kind t)) t))))
  (define (first-field? f) (equal? (field-id f) (field-id (title-field (now b) (store-value (now b) (field-id f) 'table)))))
  (list
   (command 'open-record "Go to Record" #:help "Shows a record." #:takes (list (need a-record "Which record?")) #:press '(meta click) #:run (lambda (r) (go-to! b (thing-id r))))
   (command 'new-record "New Record…" #:help "Makes a record in a table, called by a name." #:takes (list (need a-table "In which table?") (words 'name "What is it called?")) #:enabled? (if-open)
            #:gives a-record #:run (lambda (t name) (new-record! b (thing-id t) name) (signal-peek (book-current b))))
   (command 'set-value "Set a Field…" #:help "Puts a value into a field of a record, written as a person would type it: a date as 2027-03-18, yes or no, and for a link the name of the record it leads to. A name that is not there yet becomes a record."
            #:takes (list (need a-record "Of which record?") (need a-field "Which field? Point at its name.") (words 'value "What does it hold?")) #:enabled? (if-open)
            #:run (lambda (r f v) (write! b (thing-id r) f v)))
   (command 'reach-result "Make a Result Come Out As…" #:help "Changes one field so that a field that is worked out gives the wanted result, as a total of 400 by changing the hours. Say which field is to change. Without it, it is only done when no other could give that."
            #:takes (list (need a-record "Of which record?") (need a-field "Which result? Point at its name.") (record-need reach-form-record "What it should be" #:done "Change It"))
            #:enabled? (if-open (lambda (x) (cond [(not (field? x)) #t] [(equal? "rule" (field-type x)) (off-because "This goes by a rule: its field says what would make it so")] [(equal? "formula" (field-type x)) #t] [else (off-because "This field is typed, not worked out")])))
            #:run (lambda (r f wanted)
                    (define-values (v by) (values (reach-form-value wanted) (reach-form-by wanted)))
                    (define names (remove-duplicates (map cdr (inputs-of (now b) (thing-id r) f))))
                    (define g (and (not (string=? "" (string-trim by))) (findf (lambda (g) (string-ci=? (string-trim by) (field-label g))) names)))
                    (cond [(and (not g) (not (string=? "" (string-trim by)))) (off-because (format "~a doesn't go by ~a." (field-label f) by))]
                          [else (reach! b (thing-id r) f v g)])))
   (command 'change-all "Change in All Records…" #:help "Puts what a formula gives into one field of every record of its table, as Hourly rate * 1.1 into Hourly rate. Records for which the formula gives nothing stay as they are."
            #:takes (list (need a-field "Which field?") (words 'formula "What does it become? A formula, such as Hourly rate * 1.1"))
            #:enabled? (if-open (lambda (f) (if (worked-out? f) (off-because "This is worked out already") #t)))
            #:run (lambda (f text) (change-all! b (map thing-id (table-records (now b) (store-value (now b) (field-id f) 'table))) f text)))
   (command 'delete-record "Delete Record" #:help "Deletes a record." #:takes (list (need a-record "Delete which record?")) #:enabled? (if-open) #:icon 'delete #:run (lambda (r) (delete-record! b (thing-id r))))
   (command 'new-table "New Table…" #:help "Makes a table with one field, Name." #:takes (list (words 'name "What is the table called?")) #:enabled? open? #:run (lambda (name) (make-table! b name)))
   (command 'new-field "New Field…" #:help "Makes a field for all records of a table. Its name alone, or a name = a formula, such as Total = Hours * Rate or Spent = sum of Price of Parts, or a name if a rule, such as Late if Due is before 2027-03-18 and Status is not Done."
            #:takes (list (need a-table "In which table?") (record-need new-field-form-record "New field" #:done "Add")) #:enabled? (if-open)
            #:run (lambda (t n)
                    (define to (new-field-form-to n))
                    (define table (table-called (now b) to))
                    (cond [(and (not (string=? "" (string-trim to))) (not table)) (off-because (format "There is no table called ~a." to))]
                          [else (make-field! b (thing-id t) (new-field-form-field n) (new-field-form-holds n) #:to table
                                             #:choices (filter (lambda (l) (not (string=? l ""))) (map string-trim (string-split (new-field-form-choices n) "\n"))))])))
   (command 'set-rule "Change a Rule…" #:help "Says anew when a yes or no by rules is so."
            #:takes (list (need a-field "Which field?") (record-need rule-form-record "When it is so" #:done "Change It")) #:enabled? (if-open (lambda (f) (if (and (field? f) (not (equal? "rule" (field-type f)))) (off-because "This field has no rule") #t)))
            #:run (lambda (f r) (write-rule! b f (rule-form-rule r))))
   (command 'field-to-table "Make It a Table…" #:help "The names in a field become the records of a new table, each once, and the field leads to them."
            #:takes (list (need a-field "Which field?") (words 'name "What is the table called?")) #:enabled? (if-open (lambda (f) (if (first-field? f) (off-because "The records are called by this field") #t)))
            #:run (lambda (f name) (table-of-field! b f name)))
   (command 'remove-field "Remove Field" #:help "Takes a field out of its table, with what is in it." #:takes (list (need a-field "Which field?"))
            #:enabled? (if-open (lambda (f) (if (first-field? f) (off-because "The records are called by this field") #t))) #:run (lambda (f) (drop-field! b f)))
   (command 'look-back "See the File as It Was" #:help "Shows the whole file as it was after a step." #:takes (list (need a-step "After which step?")) #:icon 'clock #:run (lambda (m) (look-back! b m)))
   (command 'take-back "Take Back This Step" #:help "Takes back one step and leaves the later ones." #:takes (list (need a-step "Which step?")) #:icon 'arrow-undo
            #:enabled? (lambda (m) (if (moment-stands? m) #t (off-because "This was taken back already"))) #:run (lambda (m) (take-back! b m)))
   (command 'accept "Do It" #:help "Does what is proposed." #:takes (list (need a-proposal "Which proposal?")) #:run (lambda (x) (answer! b x #t)))
   (command 'refuse "No" #:help "Puts a proposal away." #:takes (list (need a-proposal "Which proposal?")) #:run (lambda (x) (answer! b x #f)))
   (command 'remove-script "Remove Script" #:help "Takes a script out of the file." #:takes (list (need a-script "Which script?")) #:enabled? (if-open) #:icon 'delete
            #:run (lambda (t) (change! b (format "Remove the Script ~a" (thing-field t 'name)) (lambda (v) (remove-thing v (thing-id t))))))))
;; What only a script needs, as it has no window to look at. They change nothing.
(define (reading-commands b)
  (define-values (a-record a-table _field _step _proposal) (book-kinds b))
  (list
   (command 'tables "Tables" #:help "Gives the names of all tables." #:run (lambda () (map (lambda (t) (thing-field t 'name)) (tables (now b)))))
   (command 'fields "Fields" #:help "Gives the names of a table's fields." #:takes (list (need a-table "Of which table?")) #:run (lambda (t) (map field-label (table-fields (now b) (thing-id t)))))
   (command 'records "Records" #:help "Gives the records of a table, or those for which a rule is so: (records \"Repairs\" \"Status is not Done\")." #:gives a-record
            #:takes (list (need a-table "Of which table?") (words 'where "Which? A rule, or nothing for all" ""))
            #:run (lambda (t where)
                    (define rs (if (string=? "" (string-trim where)) (table-records (now b) (thing-id t)) (records-where (now b) (thing-id t) where)))
                    (if (string? rs) (off-because rs) rs)))
   (command 'value-of "Value" #:help "Gives what a field, or any formula, comes to for a record: (value-of r \"Total\") or (value-of r \"Hours * 2\"). What is empty is \"\"."
            #:takes (list (need a-record "Of which record?") (words 'formula "Which field or formula?"))
            #:run (lambda (r formula)
                    (define v (how-value (reckon (now b) (thing-id r) formula)))
                    (cond [(problem? v) (off-because (problem-words v))] [(eq? v 'empty) ""] [(and (rational? v) (not (integer? v))) (exact->inexact v)] [(or (number? v) (boolean? v) (string? v)) v] [else (value->words v)])))))
(define (command-called commands id) (or (findf (lambda (c) (eq? id (command-id c))) commands) (raise-arguments-error 'command-called "there is no such command" "id" id)))

;; ---- what an assistant may propose ------------------------------------------------------------------

(define proposable '(new-record set-value reach-result change-all delete-record new-table new-field set-rule field-to-table remove-field))
(define (to-propose commands) (map (lambda (id) (command-called commands id)) proposable))
(define (for-assistants commands) (commands->data (to-propose commands)))

(define (runs->proposal title why by runs)
  ;; what is wrong with the steps, or a script of them, by a name
  (define (steps-as name) (with-handlers ([exn:fail:command-input? exn-message]) (data->script (hasheq 'name name 'steps runs))))
  (define (do! b name)
    (define s (steps-as name))
    (if (string? s) (off-because s) (script-run s (to-propose (commands-of b)) #f #:work (book-state b) #:author by)))
  (proposal title why by
            (lambda (v)
              (define b (make-book (work v) #:author "Nobody"))
              (define said (do! b title))
              (if (off-because? said) (off-because-why said) (now b)))
            do!))

;; What is another than before, in words: tables and fields that came, records that came or went, and results that changed. Of a new
;; rule, what it says and for which records it is so.
(define (effects before after [most 8])
  (define (rule? f) (equal? "rule" (field-type f)))
  (define came (append (came-and-went before after) (append-map (lambda (f) (rule-words after f)) (new-rules before after))))
  (define cells
    (for/list ([c (in-list (changed-cells before after))] #:unless (and (rule? (cell-field c)) (not (store-thing before (field-id (cell-field c))))))
      (define-values (old new) (values (cell-old c) (cell-new c)))
      (format "~a, ~a: ~a" (record-title after (cell-record c)) (field-label (cell-field c)) (if (string=? old "") new (format "~a, and was ~a" (if (string=? new "") "empty" new) old)))))
  (append came (shortened cells (max 1 (- most (length came))))))
;; Rules that were not there, or say something else
(define (new-rules before after)
  (for*/list ([t (in-list (tables after))] [f (in-list (table-fields after (thing-id t)))] #:when (equal? "rule" (field-type f))
              #:unless (let ([old (field-of before (field-id f))]) (and old (equal? (field-formula old) (field-formula f)))))
    f))
(define (rule-counts before after)
  (for/list ([f (in-list (new-rules before after))])
    (define rs (table-records after (store-value after (field-id f) 'table)))
    (format "~a: yes for ~a of ~a records." (field-label f) (count (lambda (r) (so? after (thing-id r) (field-id f))) rs) (length rs))))
(define (rule-words s f)
  (define table (store-value s (field-id f) 'table))
  (define rs (table-records s table))
  (define so (filter (lambda (r) (so? s (thing-id r) (field-id f))) rs))
  (list (format "~a, ~a: yes if ~a" (table-name s table) (field-label f) (string-replace (rule->text s (field-formula f)) "\n" " "))
        (or (rule-problem s f)
            (format "~a: yes for ~a of ~a~a" (field-label f) (length so) (length rs) (if (null? so) "" (format ": ~a" (string-join (shortened (map (lambda (r) (record-title s (thing-id r))) so) 12) ", ")))))))
;; One thing that a record says otherwise: what it was and what it is, as a person reads it
(struct cell (record field old new) #:transparent)
(define (changed-cells before after)
  (for*/list ([t (in-list (tables before))] [f (in-list (table-fields after (thing-id t)))] [r (in-list (table-records before (thing-id t)))]
              [now (in-value (store-thing after (thing-id r)))] #:when now
              [old (in-value (let ([g (findf (lambda (g) (equal? (field-id f) (field-id g))) (table-fields before (thing-id t)))]) (if g (record-text before r g) "")))]
              [new (in-value (record-text after now f))] #:unless (string=? old new))
    (cell (thing-id r) f old new)))
(define (came-and-went before after)
  (define (new-in things) (filter (lambda (t) (not (store-thing before (thing-id t)))) things))
  (define (some n) (if (= n 1) "" "s"))
  (append
     (for/list ([t (in-list (new-in (tables after)))])
       (define rs (map (lambda (r) (record-title after (thing-id r))) (table-records after (thing-id t))))
       (format "~a: a table~a" (thing-field t 'name) (if (null? rs) "" (format " of ~a: ~a" (length rs) (string-join (shortened (sort rs string-ci<?) 5) ", ")))))
     (for/list ([t (in-list (tables before))] #:do [(define n (length (new-in (table-records after (thing-id t)))))] #:when (positive? n)) (format "~a: ~a new record~a" (thing-field t 'name) n (some n)))
     (for*/list ([t (in-list (tables before))] [r (in-list (table-records before (thing-id t)))] #:unless (store-thing after (thing-id r))) (format "~a: ~a is deleted" (thing-field t 'name) (record-title before (thing-id r))))
     (for*/list ([t (in-list (tables before))] [f (in-list (table-fields before (thing-id t)))] #:unless (store-thing after (field-id f))) (format "~a: ~a is removed" (thing-field t 'name) (field-label f)))))
(define (shortened xs n) (if (<= (length xs) n) xs (append (take xs n) (list (format "and ~a more" (- (length xs) n))))))
