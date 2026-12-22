#lang racket/base
;; A card file: people on cards, in a list to search and sort beside a form for the chosen one, with undo for everything.
;; An example of a program over one immutable value, the list of cards: undo keeps the lists there were, whether there is
;; something to save is a comparison with the list in the file, and what the views show is computed from it.
;;
;;   racket demo/apps/cardfile.rkt [file]
;;
;; The file is JSON: a list of objects with a string for each field.
(require racket/contract/base racket/list racket/match racket/string json
         "files.rkt" "../../action.rkt" "../../edit-menu.rkt" "../../host/window.rkt" "../../item-source.rkt" "../../layout.rkt" "../../menu-bar.rkt"
         "../../root.rkt" "../../signal.rkt"
         "../../controls/choice.rkt" "../../controls/combo-box.rkt" "../../controls/record-form.rkt" "../../controls/simple.rkt" "../../controls/toolbar.rkt"
         "../../elements/list-view.rkt" "../../elements/split-pane.rkt" "../../elements/text-field.rkt")
(provide (contract-out [open-cardfile (->* () ((or/c #f path-string?)) any/c)]))

;; ---- cards ------------------------------------------------------------------------------------------

;; id tells two cards apart while the program runs, and is not saved. The others are strings.
(struct card (id name group phone email birthday note) #:transparent)
(define groups '("Family" "Friends" "Work" "Other"))
(define next-id (let ([n 0]) (lambda () (set! n (add1 n)) n)))
(define (new-card) (card (next-id) "New card" "Other" "" "" "" ""))
(define blank (new-card))       ; what the form shows while it is hidden

;; Each of these takes a text to what the card keeps, or to an `invalid` that says what is wrong with it.
(define (text->name s) (if (string=? (string-trim s) "") (invalid "A card needs a name") s))
(define (text->phone s) (if (regexp-match? #px"^[+]?[\\d ()/.-]*$" s) s (invalid "Digits, spaces and + ( ) - only")))
(define (text->email s) (if (regexp-match? #px"^([^@\\s]+@[^@\\s]+[.][^@\\s]+)?$" s) s (invalid "An address has an @ and a dot")))
;; A day as year-month-day, with its zeros: 1815-12-10. In that form days sort as texts do, and no day is the start of another.
(define (text->day s)
  (match (regexp-match #px"^(\\d{4})-(\\d\\d)-(\\d\\d)$" s)
    [(list _ year month day)
     (define-values (y m d) (apply values (map string->number (list year month day))))
     (if (and (<= 1 m 12) (<= 1 d (days-in y m))) s (invalid "There is no such day"))]
    [_ (if (string=? s "") s (invalid "Year-month-day, as 1815-12-10"))]))
(define (days-in y m)
  (case m
    [(2) (if (and (zero? (modulo y 4)) (or (positive? (modulo y 100)) (zero? (modulo y 400)))) 29 28)]
    [(4 6 9 11) 30]
    [else 31]))

(define fields
  (list (record-field card name "Name" (text-entry #:parse text->name))
        (record-field card group "Group" (choice-entry groups))
        (record-field card phone "Phone" (text-entry #:parse text->phone))
        (record-field card email "Email" (text-entry #:parse text->email))
        (record-field card birthday "Birthday" (text-entry #:parse text->day #:placeholder "Year-month-day"))
        (record-field card note "Note" (text-area-entry #:lines 4))))

(define orders (list (cons "Name" card-name) (cons "Group" card-group) (cons "Birthday" card-birthday)))

;; The cards with every word of query somewhere in them, by one of the orders and then by name. A card without
;; what they are ordered by comes last.
(define (cards-shown cards query order)
  (define (key c) (string-foldcase ((cdr order) c)))
  (define (before? a b) (and (not (string=? a "")) (or (string=? b "") (string<? a b))))
  (define found (filter (lambda (c) (has-the-words? query (string-join (card-texts c)))) cards))
  (sort (sort found string<? #:key (lambda (c) (string-foldcase (card-name c)))) before? #:key key))
(define (card-texts c) (cddr (vector->list (struct->vector c))))

;; ---- the file ---------------------------------------------------------------------------------------

(define (write-cards! path cards)
  (write-file! path
    (lambda (out)
      (write-json (for/list ([c (in-list cards)])
                    (match-define (card _ name group phone email birthday note) c)
                    (hasheq 'name name 'group group 'phone phone 'email email 'birthday birthday 'note note))
                  out #:indent 2)
      (newline out))))

;; Raises, with what is wrong and where, for a file that is not one of cards. A field that is not there is empty.
(define (read-cards path)
  (define v (with-handlers ([exn:fail:read? (lambda (e) (error "It is not a card file."))])
              (call-with-input-file path read-json)))
  (unless (and (list? v) (andmap hash? v)) (error "It is not a card file."))
  (for/list ([h (in-list v)] [n (in-naturals 1)])
    (define (field name [text->value values] [default ""])
      (define s (hash-ref h name default))
      (define value (if (string? s) (text->value s) (invalid "It is not a text")))
      (when (invalid? value) (error (format "Card ~a, ~a: ~a." n name (invalid-message value))))
      value)
    (card (next-id) (field 'name text->name) (field 'group (lambda (s) (if (member s groups) s "Other"))) (field 'phone text->phone)
          (field 'email text->email) (field 'birthday text->day) (field 'note))))

;; ---- undo -------------------------------------------------------------------------------------------

;; past and future: the lists of cards before and after now, nearest first. step: what the last change was of. One of
;; the same thing goes into the same step, so typing in a field is one.
(struct history (past now future step))
(define (change h cards step)
  (history (if (and step (equal? step (history-step h))) (history-past h) (cons (history-now h) (history-past h))) cards '() step))
(define (back h)
  (match-define (history (cons before past) now future _) h)
  (history past before (cons now future) #f))
(define (forth h)
  (match-define (history past now (cons after future) _) h)
  (history (cons now past) after future #f))

;; The first card of new that is not in old as it is, or #f when some only went.
(define (first-changed old new) (findf (lambda (c) (not (member c old))) new))
(define (changed-field old new) (index-where (map equal? (card-texts old) (card-texts new)) not))

;; ---- the window -------------------------------------------------------------------------------------

;; Opens a window on the cards in the file at path, or on none, and returns it.
(define (open-cardfile [path #f])
  (define state (signal (history '() '() '() #f)))
  (define saved (signal '()))                     ; the cards as the file has them
  (define chosen (signal #f))                     ; a card's id, or #f
  (define query (signal ""))
  (define order (signal 0))

  (define cards (signal-map history-now state))
  (define shown (signal-map (lambda (cs q i) (cards-shown cs q (list-ref orders i))) cards query order))
  (define current (signal-map (lambda (cs id) (findf (lambda (c) (equal? (card-id c) id)) cs)) cards chosen))
  (define chosen? (signal-map card? current))

  (define (focus! el) (root-focus! (window-root window) el))
  (define (choose! c)
    (signal-set! chosen (and c (card-id c)))
    (signal-update! state (lambda (h) (struct-copy history h [step #f]))))
  (define (change! new step) (signal-update! state (lambda (h) (change h new step))))

  ;; the form of the chosen card, and what is typed in it that is not right yet, which is in no card
  (define form
    (record-form fields (signal-map (lambda (c) (or c blank)) current) #:name "Card" #:visible? chosen? #:on-change (lambda (new) (edit! new))))
  (define unsaved?
    (signal-map (lambda (now saved typed) (not (and (equal? now saved) (null? typed)))) cards saved (record-form-pending form)))

  ;; ---- what a person can do
  (define (add!)
    (when (right?)
      (define c (new-card))
      (with-transaction
        (signal-set! query "")
        (change! (cons c (signal-peek cards)) #f)
        (choose! c))
      (define name (record-form-control form 'name))
      (focus! name)
      (text-field-select-all! name)))
  (define (edit! new)
    (define old (signal-peek current))
    (change! (map (lambda (c) (if (eq? c old) new c)) (signal-peek cards)) (cons (card-id new) (changed-field old new))))
  (define (delete!)
    (define c (signal-peek current))
    (define after (cond [(memq c (signal-peek shown)) => cdr] [else '()]))
    (define before (takef (signal-peek shown) (lambda (other) (not (eq? other c)))))
    (with-transaction
      (change! (remq c (signal-peek cards)) #f)
      (choose! (cond [(pair? after) (first after)] [(pair? before) (last before)] [else #f])))
    (record-form-reset! form))
  ;; back or forth, to the card that it changes. What is typed and not yet right goes first.
  (define ((step! go))
    (cond
      [(null? (signal-peek (record-form-pending form)))
       (define old (signal-peek cards))
       (with-transaction
         (signal-update! state go)
         (define c (first-changed old (signal-peek cards)))
         (when c (choose! c)))]
      [else (record-form-reset! form)]))
  ;; Whether every field of the form is right; the first that is not says why and has the focus.
  (define (right?) (or (null? (signal-peek (record-form-pending form))) (null? (record-form-check! form))))

  (define (show! cs)
    (with-transaction
      (signal-set! state (history '() cs '() #f))
      (signal-set! saved cs)
      (signal-set! query "")
      (signal-set! chosen (and (pair? cs) (card-id (first (signal-peek shown))))))
    (record-form-reset! form))
  (define files
    (document-files (lambda () window) #:unsaved? unsaved? #:untitled "Cards.json" #:ready? right?
                    #:new! (lambda () (show! '()))
                    #:read! (lambda (path) (show! (read-cards path)))
                    #:write! (lambda (path)
                               (define cs (signal-peek cards))
                               (write-cards! path cs)
                               (signal-set! saved cs))))

  (define add (action 'add "New &Card" #:icon 'add #:keys '((meta shift #\n)) #:run add!))
  (define delete (action 'delete "&Delete Card" #:icon 'delete #:enabled? chosen? #:run delete!))
  (define undo
    (action 'undo "&Undo" #:icon 'arrow-undo #:keys '((meta #\z)) #:enabled? (signal-map (lambda (h) (pair? (history-past h))) state) #:run (step! back)))
  (define redo
    (action 'redo "&Redo" #:icon 'arrow-redo #:keys '((meta shift #\z)) #:enabled? (signal-map (lambda (h) (pair? (history-future h))) state) #:run (step! forth)))
  (define find (action 'find "&Find" #:keys '((meta #\f)) #:run (lambda () (focus! search) (text-field-select-all! search))))

  ;; ---- the views
  (define search
    (text-field query #:name "Search" #:placeholder "Search" #:on-change (lambda (s) (signal-set! query s))
                #:keys (hash 'escape (lambda () (signal-set! query "")) 'down (lambda () (focus! people)))))
  (define people
    (list-view #:name "Cards" #:grow 1 #:columns '(("Name" #f) ("Group" 80)) #:empty "No cards"
               #:source (signal-map (lambda (cs) (list-source cs #:key card-id #:label card-name #:cells (lambda (c) (list (card-group c))))) shown)
               #:selected chosen #:keys (hash 'delete delete 'backspace delete)
               ;; a field that is not right yet keeps its card
               #:on-select (lambda (c) (when (right?) (choose! c)))
               #:on-activate (lambda (c) (focus! (record-form-control form 'name)))))
  (define status
    (toolbar #:name "Status" #:style-class 'status
             (text (signal-map (lambda (all some)
                                 (define n (length all))
                                 (if (= n (length some)) (format "~a card~a" n (if (= n 1) "" "s")) (format "~a of ~a cards" (length some) n)))
                               cards shown))))
  (define window
    (open-window
     (column (toolbar #:name "Cards" add delete menu-separator undo redo)
             (split-pane #:grow 1 #:position 270 #:min 200 #:max 420
                         (column #:padding 8 #:gap 8
                                 search
                                 people
                                 (row #:gap 8 #:align 'center
                                      (text "Sort by")
                                      (choice (map car orders) #:name "Sort by" #:selection order #:on-change (lambda (i) (signal-set! order i)))))
                         (column #:padding 16
                                 form
                                 (text "Choose a card, or make a new one." #:visible? (signal-map not chosen?))))
             status)
     #:title (files-name files) #:edited? unsaved? #:file (files-path files)
     #:width 760 #:height 480 #:can-close? (files-leave! files)))
  (set-menu-bar!
   (menu-bar (bar-menu "&File" (files-new files) (files-open files) menu-separator (files-save files) (files-save-as files) menu-separator
                       (files-close files))
             (bar-menu "&Edit" undo redo menu-separator (edit-menu #:commands '(cut copy paste select-all)) menu-separator find)
             (bar-menu "&Card" add delete)))
  (if path (files-open-path! files path) (focus! search))
  window)

(module+ main
  (require racket/cmdline)
  (define path (command-line #:program "cardfile" #:args ([file #f]) file))
  (set-app-name! "Cardfile")
  (void (open-cardfile path))
  (wait-for-windows))
