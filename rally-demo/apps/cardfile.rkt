#lang racket/base
;; A card file: people on cards, in a list to search and sort beside a form for the chosen one, with undo for everything.
;; An example of a program over one immutable value, the list of cards: undo is a history of whole values, whether there is
;; something to save is a comparison with the list in the file, and what the views show is computed from it.
;;
;;   racket rally-demo/apps/cardfile.rkt [file]
;;
;; The file is JSON: a list of objects with a string for each field.
(module configure-runtime racket/base (require "../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/list racket/match racket/string json
         "../../rally/main.rkt" "../../rally/forms.rkt" "../../rally/documents.rkt" "../../rally/editor.rkt")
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

;; cards: the list as it is now. history: the steps that led to it. group: what the last change was of, with a mark of its
;; own. The next change of the same thing gets the same group and so joins its step: typing in a field is one.
(struct kept (cards history group))
(define (keep cards) (kept cards empty-history #f))
(define (change k cards what)
  (match-define (kept now history group) k)
  (define group* (and what (if (and group (equal? (car group) what)) group (cons what (gensym)))))
  (kept cards (history-record history (value-change now cards) now #:group group*) group*))
;; go: history-undo or history-redo
(define ((moved go) k)
  (match-define (kept now history _) k)
  (define-values (after change _selection) (go history now))
  (cond [after (define-values (cards _back) (change-apply change now)) (kept cards after #f)]
        [else k]))

;; The first card of new that is not in old as it is, or #f when some only went.
(define (first-changed old new) (findf (lambda (c) (not (member c old))) new))
(define (changed-field old new) (index-where (map equal? (card-texts old) (card-texts new)) not))

;; ---- the window -------------------------------------------------------------------------------------

;; Opens a window on the cards in the file at path, or on none, and returns it.
(define (open-cardfile [path #f])
  (define state (signal (keep '())))
  (define chosen (signal #f))                     ; a card's id, or #f
  (define query (signal ""))
  (define order (signal 0))

  (define cards (signal-map kept-cards state))
  (define shown (signal-map (lambda (cs q i) (cards-shown cs q (list-ref orders i))) cards query order))
  (define current (signal-map (lambda (cs id) (findf (lambda (c) (equal? (card-id c) id)) cs)) cards chosen))
  (define chosen? (signal-map card? current))

  (define (choose! c)
    (signal-set! chosen (and c (card-id c)))
    (signal-update! state (lambda (h) (struct-copy kept h [group #f]))))
  (define (change! new step) (signal-update! state (lambda (h) (change h new step))))

  ;; the form of the chosen card, and what is typed in it that is not right yet, which is in no card
  (define form
    (record-form fields (signal-map (lambda (c) (or c blank)) current) #:name "Card" #:visible? chosen? #:on-change (lambda (new) (edit! new))))
  ;; ---- what a person can do
  (define (add!)
    (when (right?)
      (define c (new-card))
      (with-transaction
        (signal-set! query "")
        (change! (cons c (signal-peek cards)) #f)
        (choose! c))
      (define name (record-form-control form 'name))
      (focus! name window)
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
      (signal-set! state (keep cs))
      (signal-set! query "")
      (signal-set! chosen (and (pair? cs) (card-id (first (signal-peek shown))))))
    (record-form-reset! form))
  ;; what is typed and not right yet is something to save as well, though it is in no card and is not written
  (define file
    (document (signal-map cons cards (record-form-pending form))
              #:new (lambda () '()) #:read read-cards #:write (lambda (now path) (write-cards! path (car now))) #:show! show!
              #:same? (lambda (saved now) (and (equal? (car saved) (car now)) (null? (cdr now))))
              #:file-name "Cards.json" #:ready? right?))

  (define add (action 'add "New &Card" #:icon 'add #:keys '((meta shift #\n)) #:run add!))
  (define delete (action 'delete "&Delete Card" #:icon 'delete #:enabled? chosen? #:run delete!))
  (define undo
    (action 'undo "&Undo" #:icon 'arrow-undo #:keys '((meta #\z)) #:enabled? (signal-map (lambda (k) (history-can-undo? (kept-history k))) state) #:run (step! (moved history-undo))))
  (define redo
    (action 'redo "&Redo" #:icon 'arrow-redo #:keys '((meta shift #\z)) #:enabled? (signal-map (lambda (k) (history-can-redo? (kept-history k))) state) #:run (step! (moved history-redo))))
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
    (open-document-window file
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
     #:width 760 #:height 480))
  (set-menu-bar!
   (menu-bar (bar-menu "&File" (document-menu file))
             (bar-menu "&Edit" undo redo menu-separator (edit-menu #:commands '(cut copy paste select-all)) menu-separator find)
             (bar-menu "&Card" add delete)))
  (if path (document-open! file path) (focus! search))
  window)

(module+ main
  (require racket/cmdline)
  (define path (command-line #:program "cardfile" #:args ([file #f]) file))
  (set-app-name! "Cardfile")
  (void (call-now (lambda () (open-cardfile path))))
  (wait-for-windows))
