#lang racket/base
;; The window that a real screen reader reads (rally #13): a button, a text field, a check box, a slider, a choice, tabs, a list, a tree, a
;; text with a table, a grid with a merged cell, and a dialog. The program beside this one for each system presses Tab and arrow keys in it
;; and keeps what the reader says. With the argument `more` it is a second window: a switch, radio buttons, a number field, a field with a
;; mistake, a combo box, tabs, a list with columns, a grid with headings, a menu button, a progress bar,
;; a button that gets another name, an empty list and a text with a heading and a numbered list. It is no test by itself.
(require "../../rally/main.rkt" "../../rally/grid.rkt" "../../rally/editor.rkt")

(define-values (accepted loud colour folder asking? said) 
  (values (signal #f) (signal 20) (signal "Red") (signal "") (signal #f) (signal "Nothing yet")))

(define letter
  (let* ([before "Dear Ada,\nhere are the prices.\n"]
         [d0 (text-document (string-append before "\nYours, Grace") #:extensions (list (rich-text-extension)))])
    (define-values (change _selection)
      (insert-table (state-rich-text d0) (string-length before) (table-text '(("Part" "Price") ("Wheel" "12") ("Bell" "3")) #:column-widths '(120 80))))
    (apply-transaction d0 (rich-text-transaction d0 change #f))))

(define cells '#(#("Workshop plan" "" "") #("Bench" "Monday" "Tuesday") #("One" "Ada" "Grace") #("Two" "Alan" "Barbara")))
(define plan
  (grid-source #:rows (lambda () 4) #:columns (lambda () 3) #:cell (lambda (r c) (vector-ref (vector-ref cells r) c))
               #:merges (lambda (_range) (list (grid-range 0 0 0 2)))))

(define new-folder
  (dialog #:title "New folder" #:open? asking? #:on-dismiss (lambda () (signal-set! asking? #f))
          #:default (action 'create "Create" #:run (lambda () (signal-set! said "Folder created") (signal-set! asking? #f)))
          (text-field folder #:name "Folder name" #:on-change (lambda (s) (signal-set! folder s)))))

(define (open)
  (open-window
   #:title "Rally screen reader check" #:width 620 #:height 760
   (column
    #:gap 8 #:padding 10
    (button "Save letter" #:action (lambda () (signal-set! said "Letter saved")))
    (text-field "Ada" #:name "Your name")
    (checkbox "I accept the rules" #:checked? accepted #:on-change (lambda (v) (signal-set! accepted v)))
    (slider #:name "Loudness" #:min 0 #:max 100 #:step 10 #:value loud #:on-change (lambda (v) (signal-set! loud v)))
    (choice '("Red" "Green" "Blue") #:name "Colour" #:selected colour #:on-change (lambda (i) (signal-set! colour i)))
    (list-view (list-source '("Apple" "Pear" "Plum")) #:name "Fruit" #:height 80)
    (tree '("Animals") (lambda (x) (if (equal? x "Animals") '("Cat" "Dog") '())) #:name "Kinds" #:height 80)
    (text-view letter #:name "Letter" #:height 150)
    (button "New folder…" #:action (lambda () (signal-set! asking? #t)))
    (data-grid #:name "Plan" #:source plan #:height 130)
    (text said #:live 'polite)
    new-folder)))

(define-values (page size on? count part tab-at done) (values (signal 0) (signal "Small") (signal #f) (signal 3) (signal "") (signal 0) (signal 1/4)))
(define hours (vector (vector "Day" "Ada" "Grace") (vector "Monday" "3" "4") (vector "Tuesday" "5" "6")))
(define slide (signal 1))
; what stands before the last two lines is the program's: a mark in place of an item's number, and one before a line that is no item
(define own-marks (decoration-set (list (line-decoration 20 #:prefix "(c) ") (line-decoration 25 #:prefix "Note: "))))
(define notes
  (let ([d0 (text-document "Shopping\nBread\nSalt\nMilk\nThat is all" #:extensions (list (rich-text-extension)))])
    (apply-transaction d0 (rich-text-transaction d0 (rich-text-change (changes-empty 36)
                                                                      (append (list (property-step 0 8 'heading 1))
                                                                              (for*/list ([at '(14 19 24)] [said '((list-level 1) (list-marker decimal))]) (property-step at (add1 at) (car said) (cadr said)))))
                                                 #f))))
(define (open-more)
  (open-window
   #:title "Rally screen reader check" #:width 620 #:height 900
   (column
    #:gap 8 #:padding 10
    (button "Your order" #:role 'heading #:level 2 #:action void)      ; one that the focus comes to, as it is where a part opens and closes
    (switch "Dark mode" #:checked? on? #:on-change (lambda (v) (signal-set! on? v)))
    (radio-group '("Small" "Medium" "Large") #:name "Size" #:selected size #:on-change (lambda (i) (signal-set! size i)))
    (number-field count #:name "Copies" #:min 1 #:max 9 #:on-change (lambda (v) (signal-set! count v)))
    (text-field "" #:name "Address" #:required? #t #:validate (lambda (s) (if (regexp-match? #rx"@" s) #f "An address has an @")))
    (combo-box part '("Bell" "Saddle" "Wheel") #:name "Part" #:on-change (lambda (v) (signal-set! part v)))
    (tabs (list (tab "Letters" (text "Two letters")) (tab "Orders" (button "New order"))) #:selected tab-at #:on-change (lambda (i) (signal-set! tab-at i)) #:height 80)
    (list-view (list-source '(("Ada" . "London") ("Grace" . "New York")) #:label car #:cells (lambda (p) (list (cdr p))))
               #:name "People" #:columns '(("Name" 120) ("Town" 120)) #:height 90
               #:on-select (lambda (p) (eprintf "chosen: ~s\n" p)))
    (toolbar (submenu "More" (action 'more-print "Print" #:run void) (action 'more-share "Share" #:run void)))
    (progress #:name "Copied" #:value done)
    (button "Copy on" #:action (lambda () (signal-set! done 3/4)))
    (button (signal-map (lambda (n) (format "Slide ~a of 3. ~a" n (vector-ref #("The river" "The bridge" "The end") (sub1 n)))) slide)
            #:action (lambda () (signal-update! slide (lambda (n) (min 3 (add1 n))))))
    (list-view (list-source '()) #:name "Old plans" #:empty "Nothing was kept" #:height 40)
    (text-view notes #:name "Notes" #:height 120 #:decorations (list own-marks))
    (data-grid #:name "Hours" #:source (vector-grid-source hours #:header-rows 1) #:frozen-rows 1 #:height 110))))
(module+ main
  (define more? (equal? (current-command-line-arguments) (vector "more")))
  (void (run-application #:id "org.rally.screen-reader-check" #:name "Rally check" (lambda (_files) (if more? (open-more) (open))))))
