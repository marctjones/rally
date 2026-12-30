#lang racket/base
;; A made-up file for the demo: a workshop that repairs guitars and fiddles, kept by two people for some days. Nobody and nothing in
;; it is real.
(require racket/contract/base racket/list "../../../rally/work.rkt" "../base/things.rkt" "model.rkt" "making.rkt")
(provide (contract-out [sample-fieldbook (-> work?)] [people (listof string?)] [sample-rows string?]))

(define people '("Ines Hollis" "Tom Arkwright"))
(define start-time 1804662000)      ; 10 March 2027, 07:00 UTC

(define customers '(("Dana Whitlock" "555 0141" "Millbrook") ("Oskar Lindqvist" "555 0177" "Harrow End") ("Priya Raman" "555 0102" "Millbrook") ("The Copper Kettles" "555 0166" "Saltby") ("Ellis Moreau" "555 0119" "Saltby")))
(define repairs
  ;; name, customer, instrument, maker, received, due, status, hours, rate, paid, notes
  '(("New frets" "Dana Whitlock" "Electric guitar" "Halden" "2027-03-01" "2027-03-15" "Doing" 3.5 45 #f "Frets 1 to 7 are worn through. She wants jumbo frets this time.")
    ("Loose neck" "Oskar Lindqvist" "Fiddle" "Marlowe" "2027-03-02" "2027-03-09" "Done" 2 45 #t "Glued and clamped for two days.")
    ("Buzzing on the low string" "Priya Raman" "Acoustic guitar" "Oriel" "2027-03-03" "2027-03-12" "Done" 1 45 #f "New nut, and the neck is set a little back.")
    ("Four sets of strings" "The Copper Kettles" "Several" "Halden" "2027-03-04" "2027-03-05" "Done" 1.5 40 #t "Every spring, before they go on tour.")
    ("Crack in the top" "Ellis Moreau" "Acoustic guitar" "Marlow" "2027-03-05" "2027-03-26" "Waiting" "" 50 #f "Waiting for the wood. The hours can't be told before.")
    ("No sound from the bridge pickup" "The Copper Kettles" "Electric guitar" "Halden" "2027-03-08" "2027-03-17" "Doing" 0.5 45 #f "A cold joint, perhaps more.")
    ("New pegs" "Oskar Lindqvist" "Fiddle" "Marlowe" "2027-03-09" "2027-03-19" "New" "" 45 #f "")
    ("Lower the strings" "Dana Whitlock" "Acoustic guitar" "Oriel" "2027-03-09" "2027-03-16" "New" 0.75 45 #f "It is hard to press. She plays mostly in the evening.")))
(define parts
  ;; name, repair, supplier, price
  '(("Fret wire, jumbo" "New frets" "Bellweather Tools" 18.4) ("Fret glue" "New frets" "Bellweather Tools" 6.25) ("Hide glue" "Loose neck" "Lutman" 9.5) ("Bone nut" "Buzzing on the low string" "Lutman" 7.8)
    ("Strings, light" "Four sets of strings" "Northcord" 9.95) ("Strings, light, second set" "Four sets of strings" "Northcord" 9.95) ("Strings, medium" "Four sets of strings" "Northcord" 11.2) ("Strings, bass" "Four sets of strings" "Northcord" 24.9)
    ("Spruce patch" "Crack in the top" "Lutman" 14) ("Pickup, bridge" "No sound from the bridge pickup" "Northcord" 62.5) ("Pegs, rosewood" "New pegs" "Lutman" 21.3)))

;; what: a list of (label kind row column width more); more: a list, a table's id, a formula, or #f
(define (fields-of s table what)
  (define layout (table-layout s table))
  (for/fold ([s s]) ([w (in-list what)])
    (define-values (label kind row column width more) (apply values w))
    (define-values (s1 id)
      (cond [(and (zero? row) (zero? column)) (define f (title-field s table)) (values (set-field s (field-id f) 'label label) (field-id f))]
            [else (add-field s table label kind #:choices (if (list? more) more '()) #:to (and (equal? kind "link") more) #:formula (if (equal? kind "formula") more ""))]))
    (define box (for/first ([p (in-list (layout-parts s1 layout))] #:when (equal? id (field-id (part-field p)))) (part-id p)))
    (cond [box (set-field (set-field s1 box 'width width) box 'lines 1)]
          [else (define-values (s2 _) (add-part s1 layout id row column #:width width #:lines (if (equal? kind "long") 2 1))) s2])))
(define (fill s table labels rows)
  (for/fold ([s s]) ([row (in-list rows)])
    (define-values (s1 id) (add-record s table))
    (for/fold ([s s1]) ([l (in-list labels)] [v (in-list row)] #:unless (equal? v ""))
      (define f (field-called s table l))
      (if (string? v) (put-text s id f v) (set-field s id (field-key f) v)))))

;; Work gives every step the time at which it is made, so the times of these days are written into the steps, as a file would have them
(define (sample-fieldbook)
  (define-values (ines tom) (values (first people) (second people)))
  (define times '())
  (define (at w day hour minute who label proc)
    (set! times (cons (+ start-time (* 86400 day) (* 3600 hour) (* 60 minute)) times))
    (work-change w label proc #:author who))
  (define ((put table record label words) s) (define t (table-called s table)) (put-text s (record-called s t record) (field-called s t label) words))
  (define s0
    (at (work no-things #:check problem-in) 0 0 0 ines "Begin the file"
        (lambda (s)
          (define-values (s1 r) (new-table s "Repairs"))
          (define-values (s2 c) (new-table s1 "Customers"))
          (define-values (s3 p) (new-table s2 "Parts"))
          (define s4 (fields-of s3 c '(("Name" "text" 0 0 12 #f) ("Phone" "text" 1 0 6 #f) ("Town" "text" 1 6 6 #f))))
          (define s5 (fields-of s4 r `(("Repair" "text" 0 0 12 #f) ("Customer" "link" 1 0 6 ,c) ("Status" "choice" 1 6 6 ("New" "Waiting" "Doing" "Done"))
                                       ("Instrument" "text" 2 0 6 #f) ("Maker" "text" 2 6 6 #f) ("Received" "date" 3 0 6 #f) ("Due" "date" 3 6 6 #f)
                                       ("Hours" "number" 4 0 3 #f) ("Hourly rate" "number" 4 3 3 #f) ("Paid" "yes-no" 4 6 6 #f) ("Notes" "long" 5 0 12 #f))))
          (define s6 (fields-of s5 p `(("Part" "text" 0 0 12 #f) ("Repair" "link" 1 0 12 ,r) ("Supplier" "text" 2 0 8 #f) ("Price" "number" 2 8 4 #f))))
          (define s7 (fill s6 c '("Name" "Phone" "Town") customers))
          (define s8 (fill s7 r '("Repair" "Customer" "Instrument" "Maker" "Received" "Due" "Status" "Hours" "Hourly rate" "Paid" "Notes") repairs))
          (fill s8 p '("Part" "Repair" "Supplier" "Price") parts))))
  (define (formula table label text width) (lambda (s) (define-values (s1 _) (new-field s (table-called s table) label "formula" #:formula text #:width width)) s1))
  (define (rule table label text width) (lambda (s) (define-values (s1 _) (new-field s (table-called s table) label "rule" #:formula text #:width width)) s1))
  (let* ([s (at s0 0 1 12 ines "New Field Parts used" (formula "Repairs" "Parts used" "sum of Price of Parts" 4))]
         [s (at s 0 1 15 ines "New Field Total" (formula "Repairs" "Total" "Hours * Hourly rate + Parts used" 4))]
         [s (at s 0 1 20 ines "New Field Owed" (formula "Repairs" "Owed" "if Paid then 0 else Total" 4))]
         [s (at s 0 2 5 ines "New Field Owes" (formula "Customers" "Owes" "sum of Owed of Repairs" 6))]
         [s (at s 1 2 30 tom "Edit Hours" (put "Repairs" "New frets" "Hours" "4"))]
         [s (at s 1 5 2 tom "Edit Hourly rate" (put "Repairs" "New frets" "Hourly rate" "48"))]
         [s (at s 1 8 41 ines "Edit Status" (put "Repairs" "Buzzing on the low string" "Status" "Done"))]
         [s (at s 2 1 4 tom "Edit Hours" (put "Repairs" "New frets" "Hours" "5.25"))]
         [s (at s 2 1 6 tom "Edit Notes" (put "Repairs" "New frets" "Notes" "Frets 1 to 7 are worn through. She wants jumbo frets this time. The board had to be levelled first."))]
         [s (at s 2 3 48 ines "Edit Due" (put "Repairs" "New frets" "Due" "2027-03-18"))]
         ;; what comes first: a repair that is due, and whatever stands in its way
         [s (at s 2 4 2 ines "New Field Waits for" (lambda (s) (define t (table-called s "Repairs")) (define-values (s1 _) (new-field s t "Waits for" "link" #:to t #:width 5)) s1))]
         [s (at s 2 4 5 ines "Edit Waits for" (put "Repairs" "No sound from the bridge pickup" "Waits for" "Crack in the top"))]
         [s (at s 2 4 6 ines "Edit Waits for" (put "Repairs" "Crack in the top" "Waits for" "New pegs"))]
         [s (at s 2 4 11 ines "New Field Urgent" (rule "Repairs" "Urgent" "Due is before 2027-03-18 and Status is not Done\nor if any Repairs is Urgent" 4))]
         [s (at s 2 5 20 tom "New Field Pays first" (rule "Customers" "Pays first" "Owes is over 100 and no Repairs is Paid" 6))]
         [s (at s 2 5 24 tom "New Field On hold" (rule "Repairs" "On hold" "Customer is Pays first and not Urgent" 3))])
    (work-restart s (work-value s) #:steps (for/list ([x (in-list (work->steps-data s))] [t (in-list times)]) (list-set x 2 t)))))

;; What a spreadsheet of a friend's workshop might give: a first line with names, one customer who is known and two who are not
(define sample-rows
  "Repair,Customer,Instrument,Maker,Received,Hours,Hourly rate,Colour\nWorn tuners,Dana Whitlock,Electric guitar,Halden,2027-03-11,1.25,$45.00,Sunburst\nNew bow hair,Magnus Teller,Fiddle,Marlowe,2027-03-11,0.5,$40.00,\n\"Broken headstock, long crack\",June Abara,Acoustic guitar,Oriel,2027-03-12,,$50.00,Natural\n")
