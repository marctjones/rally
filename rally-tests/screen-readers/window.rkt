#lang racket/base
;; The window that a real screen reader reads (rally #13): a button, a text field, a check box, a slider, a choice, tabs, a list, a tree, a
;; text with a table, a grid with a merged cell, and a dialog. The program beside this one for each system presses Tab and arrow keys in it
;; and keeps what the reader says. It is no test by itself.
(require "../../rally/main.rkt" "../../rally/grid.rkt" "../../rally/editor.rkt")

(define-values (accepted loud colour folder asking? said) 
  (values (signal #f) (signal 20) (signal 0) (signal "") (signal #f) (signal "Nothing yet")))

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
    (choice '("Red" "Green" "Blue") #:name "Colour" #:selection colour #:on-change (lambda (i) (signal-set! colour i)))
    (list-view (list-source '("Apple" "Pear" "Plum")) #:name "Fruit" #:height 80)
    (tree '("Animals") (lambda (x) (if (equal? x "Animals") '("Cat" "Dog") '())) #:name "Kinds" #:height 80)
    (text-view letter #:name "Letter" #:height 150)
    (button "New folder…" #:action (lambda () (signal-set! asking? #t)))
    (data-grid #:name "Plan" #:source plan #:height 130)
    (text said #:live 'polite)
    new-folder)))
(module+ main (void (run-application #:id "org.rally.screen-reader-check" #:name "Rally check" (lambda (_files) (open)))))
