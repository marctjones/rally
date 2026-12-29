#lang racket/base
;; TRIAL. A small law office: the same lawyers, clients and matters in a grid, in a note and in a drawing.
(require racket/list racket/string racket/match
         "kinds.rkt" "../rally/main.rkt" "../rally/editor.rkt" "../rally/draw.rkt" (only-in "../rally/element.rkt" draw-text! invalidate!)
         "../rally/private/runtime/shown-objects.rkt")
(provide (all-defined-out))

(define person/c (lambda (v) (or (lawyer? v) (client? v))))
(define person-kind (make-kind 'person "person" person/c #:key (lambda (v) (if (lawyer? v) (lawyer-id v) (client-id v)))))
(define-object lawyer #:is-a person-kind #:noun "lawyer" #:title lawyer-name
  ([id "Number" exact-positive-integer?] [name "Name" string?] [room "Room" exact-nonnegative-integer?] [away? "Away" boolean?]))
(define-object client #:is-a person-kind #:noun "client" #:title client-name
  ([id "Number" exact-positive-integer?] [name "Name" string?] [terms "Terms" '("Hourly" "Fixed fee" "Retainer")]))
(define-object matter #:noun "matter" #:title matter-title
  ([id "Number" exact-positive-integer?] [title "Title" string?] [client "Client" exact-positive-integer?] [lawyer "Lawyer" exact-positive-integer?] [due "Due" string?]))

(define (key-of v) (match v [(? lawyer?) (lawyer-id v)] [(? client?) (client-id v)] [(? matter?) (matter-id v)]))
(define (name-of v) (match v [(? lawyer?) (lawyer-name v)] [(? client?) (client-name v)] [(? matter?) (matter-title v)]))

;; key -> value, by number; nobody's numbers are the same
(define start
  (for/hasheqv ([v (in-list (list (lawyer 1 "Ada Birch" 12 #f) (lawyer 2 "Ben Okafor" 14 #f) (lawyer 3 "Clara Voss" 9 #f)
                                  (client 11 "Harbor Foods" "Retainer") (client 12 "Linden Press" "Hourly") (client 13 "Marlow & Sons" "Fixed fee") (client 14 "Tern Robotics" "Hourly")
                                  (matter 21 "Lease renewal" 11 1 "12 Jan") (matter 22 "Trademark filing" 14 1 "15 Jan") (matter 23 "Supply contract" 11 2 "19 Jan")
                                  (matter 24 "License audit" 14 3 "20 Jan") (matter 25 "Author agreement" 12 2 "22 Jan") (matter 26 "Data request" 12 1 "26 Jan")
                                  (matter 27 "Estate sale" 13 3 "2 Feb")))])
    (values (key-of v) v)))
(define colors (hasheqv 1 "#4c8bf5" 2 "#e8833a" 3 "#3aa76d"))

(define note-text
  (string-append "Monday\n"
                 "Ada Birch is in court until noon. Ben Okafor covers the call with Harbor Foods.\n"
                 "Ask Clara Voss whether License audit can move, and tell Tern Robotics."))

(struct office (db view note grid said form say!))
(define (office-now o v) (hash-ref (signal-peek (office-db o)) (key-of v) #f))
(define (office-set! o v) (signal-update! (office-db o) (lambda (db) (hash-set db (key-of v) v))))
(define (office-remove! o v) (signal-update! (office-db o) (lambda (db) (hash-remove db (key-of v)))))

(define (make-office)
  (define db (signal start))
  (define said (signal "Right-click a name, wherever it is."))
  (define form (signal #f #:equal? eq?))
  (define (rows) (sort (filter matter? (hash-values (signal-peek db))) < #:key matter-id))
  (define table (signal-map (lambda (_) (list->vector (rows))) db))
  (define (cell-value r c)
    (define m (vector-ref (signal-peek table) r)) (define h (signal-peek db))
    (case c [(0) m] [(1) (hash-ref h (matter-client m) #f)] [(2) (hash-ref h (matter-lawyer m) #f)] [else #f]))
  (define source
    (grid-source #:rows (lambda () (vector-length (signal-peek table))) #:columns (lambda () 4)
                 #:cell (lambda (r c) (if (= c 3) (matter-due (vector-ref (signal-peek table) r)) (let ([v (cell-value r c)]) (if v (name-of v) "(gone)"))))
                 #:column-label (lambda (c) (list-ref '("Matter" "Client" "Lawyer" "Due") c))
                 #:editable? (lambda (r c) #f) #:presents cell-value #:revision table))
  (define grid (grid-view #:source source #:name "Matters" #:height 214 #:column-widths (hash 0 170 1 150 2 140 3 80) #:selection (cell-selection 0 0)))
  ;; the text holds the numbers of what it names, not the values: they move with the text as it is edited, and are saved with it
  (define document
    (let ([d (text-document note-text)])
      (state-dispatch d (make-transaction d #:effects
        (for*/list ([v (in-hash-values start)] [m (in-list (regexp-match-positions* (regexp-quote (name-of v)) note-text))])
          (effect set-property-effect (list (car m) (cdr m) 'object (key-of v))))))))
  (define text-signal (signal document #:equal? eq?))
  (define (named-in d) (for/list ([p (in-list (property-set->list (editor-state-properties d)))] #:when (eq? (caddr p) 'object)) p))
  (define note
    (text-view text-signal #:name "Note" #:grow 1 #:on-change (lambda (d _) (signal-set! text-signal d))
               #:decorations (signal-map (lambda (d) (decoration-set (for/list ([p (in-list (named-in d))]) (style-range (car p) (cadr p) (text-style #:color 'accent))))) text-signal)
               #:objects (lambda (el)
                           (for*/list ([p (in-list (named-in (text-view-document el)))] [v (in-value (hash-ref (signal-peek db) (cadddr p) #f))] #:when v
                                       [b (in-list (text-view-range-rects el (car p) (cadr p)))])
                             (list v (name-of v) b)))))
  ;; a bar for each lawyer, a block in it for each matter
  (define (blocks w h)
    (define h* (signal-peek db))
    (for*/list ([(l i) (in-indexed (sort (filter lawyer? (hash-values h*)) < #:key lawyer-id))]
                [b (in-list (let ([y (+ 8 (* i 46))])
                              (cons (list l (lawyer-name l) (rect 8 y 92 34))
                                    (for/list ([(m j) (in-indexed (filter (lambda (m) (= (matter-lawyer m) (lawyer-id l))) (rows)))])
                                      (list m (matter-title m) (rect (+ 108 (* j 112)) y 106 34))))))])
      b))
  (define drawing
    (canvas (signal-map
             (lambda (h*)
               (lambda (g w h look)
                 (for ([b (in-list (blocks w h))])
                   (match-define (list v name (rect x y bw bh)) b)
                   (when (matter? v) (fill-rounded-rect! g (hash-ref colors (matter-lawyer v)) x y bw bh 5))
                   (call-with-translation g (+ x 6) y (lambda () (draw-text! g (- bw 10) bh name (if (matter? v) (hash-set (hash-set look 'foreground "white") 'font-size 11) look)))))))
             db)
            #:name "Work by lawyer" #:height 146 #:on-pointer void
            #:objects (lambda (el) (blocks 0 0))))
  ;; what the canvas and the note show changes with the data
  (define (card title . children) (apply column #:gap 4 #:padding 8 (text title #:font 'body-strong) children))
  (define view
    (column #:padding 8 #:gap 4
            (card "Matters" grid)
            (row #:grow 1 (column #:grow 1 #:gap 4 #:padding 8 (text "Note" #:font 'body-strong) note))
            (card "Work by lawyer" drawing)
            (row #:padding 8 (text said #:live 'polite))))
  (define o (office db view note grid said form (lambda (s) (signal-set! said s))))
  (signal-observe! db (lambda (_) (for ([el (in-list (list note drawing))]) (invalidate-objects! el))))
  o)
(define (invalidate-objects! el) (invalidate! el (quote (paint accessibility))))

(define (office-commands o)
  (define say (office-say! o))
  (list
   (command 'hand-over "Hand over" matter-kind #:asks (list lawyer-kind)
            (lambda (m l) (office-set! o (struct-copy matter m [lawyer (lawyer-id l)])) (say (format "~a is now with ~a." (matter-title m) (lawyer-name l)))))
   (command 'write-to "Write a letter" person-kind (lambda (p) (say (format "A letter to ~a." (name-of p)))))
   (command 'move-all "Move all matters" lawyer-kind #:asks (list lawyer-kind)
            (lambda (from to)
              (define ms (filter (lambda (m) (and (matter? m) (= (matter-lawyer m) (lawyer-id from)))) (hash-values (signal-peek (office-db o)))))
              (with-transaction (for ([m (in-list ms)]) (office-set! o (struct-copy matter m [lawyer (lawyer-id to)]))))
              (say (format "~a matters moved to ~a." (length ms) (lawyer-name to)))))
   (command 'change-lawyer "Change details" lawyer-kind (lambda (l) (signal-set! (office-form o) l)))
   (command 'close-matter "Close" matter-kind (lambda (m) (office-remove! o m) (say (format "~a is closed." (matter-title m)))))))

;; An extension's: it knows the clients it is given, and nothing else of the window.
(define billing (make-owner "Billing add-on"))
(define (billing-commands o)
  (list (command 'invoice "Make an invoice" client-kind #:by billing #:gives string? (lambda (c) (format "Invoice for ~a, ~a." (client-name c) (string-downcase (client-terms c)))))
        (command 'broken "Send statement" client-kind #:by billing #:gives string? (lambda (c) 42))))

(define (office-attach! o r #:commands [commands (append (office-commands o) (billing-commands o))])
  (set-object-menu! r (object-menu r (lambda () commands) #:now (lambda (v) (office-now o v)) #:say (office-say! o)
                                   #:done (lambda (said) (when (string? said) ((office-say! o) said))))))
