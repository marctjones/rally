#lang racket/base
;; A stack to look at: a cut list for a small workshop, made by the same scripts and steps that a person has. All of it is invented.
(require racket/contract/base racket/list "../base/things.rkt" (only-in "../base/formula.rkt" date->days days->date) "model.rkt" "piles.rkt" "run.rkt")
(provide (contract-out [sample-stack (-> string? things?)] [sample-desk (-> things?)] [sample-shop (-> string? things?)]))

;; A desk with what someone wrote down at the timber yard and at the telephone. Nothing lies in a line yet.
(define (sample-desk)
  (for/fold ([s (new-stack)]) ([t (in-list '("Walnut board, 140 cm, $38" "Call Anna about the lathe" "Ash plank 90 cm $12.50" "Oak offcut, $9, 55 cm" "Glue, sandpaper, two clamps" "Cherry, 120 cm, $41\nsmall crack at one end" "Pine, 200 cm, $7" "Boards:"))])
    (define-values (s* _) (put-slip s t))
    s*))

(define (sample-stack today)
  (define s (new-stack "Cut"))
  (define cut (thing-id (first (sorts s))))
  (define (sort! what label x y w h #:type [type "text"] . more)
    (define-values (s1 id) (add-part s cut what x y w h #:type type))
    (set! s (if label (give-name s1 id label) s1))
    (for ([p (in-list more)]) (set! s (set-part s id (car p) (cdr p))))
    id)
  (sort! "words" "Cut list" 24 16 200 24)
  (sort! "field" "Part" 24 56 200 56)
  (sort! "field" "Wood" 232 56 184 56 #:type "choice" (cons 'choices '("Oak" "Ash" "Pine")))
  (sort! "field" "Ready by" 424 56 192 56 #:type "date")
  (sort! "field" "Length cm" 24 136 120 56 #:type "number")
  (sort! "field" "Width cm" 152 136 120 56 #:type "number")
  (sort! "field" "Pieces" 280 136 120 56 #:type "number")
  (sort! "field" "Square metres" 424 136 192 56 #:type "formula" (cons 'formula "Length cm * Width cm * Pieces / 10000"))
  (sort! "box" #f 8 120 624 88)
  (sort! "field" "Notes" 24 224 376 112 #:type "long")
  (sort! "field" "Sawn" 424 232 192 40 #:type "yes-no")
  (sort! "field" "All together" 424 280 192 56 #:type "formula" (cons 'formula "sum of Square metres of Cuts"))
  (sort! "button" "Next" 24 352 96 40 (cons 'script "go to next card"))
  (sort! "button" "Still to saw" 128 352 128 40 (cons 'script "let left be 0\nfor each Cut where Sawn is no\n  let left be left + Pieces\nend\nshow left & \" pieces are still to saw.\""))
  (sort! "button" "Save the list" 264 352 136 40 (cons 'script "let list be \"Part,Wood,Pieces\"\nfor each Cut\n  let list be list & newline & Part & \",\" & Wood & \",\" & Pieces\nend\nsave list to file \"cut list.csv\""))
  ;; a pencil stroke, as a hand would draw the edge of a board
  (define-values (drawn _) (add-part s cut "ink" 432 12 180 24 #:ink (append* (for/list ([i (in-range 0 181 4)]) (list i (+ 12 (* 8 (sin (/ i 14)))))))))
  (set! s drawn)
  (define after
    (run-lines s (thing-id (first (cards-of s cut)))
               (string-append "set Part to \"Leg\"\nset Wood to \"Oak\"\nset [Length cm] to 72\nset [Width cm] to 6\nset Pieces to 4\nset [Ready by] to today + 5\nset Notes to \"Straight grain, no knots near the top.\"\nset Sawn to yes\n"
                              "new Cut with Part = \"Table top\", Wood = \"Oak\", Length cm = 140, Width cm = 14, Pieces = 5, Ready by = today + 12\n"
                              "new Cut with Part = \"Rail\", Wood = \"Ash\", Length cm = 118, Width cm = 9, Pieces = 2, Ready by = today + 5\n"
                              "new Cut with Part = \"Wedge\", Wood = \"Pine\", Length cm = 5, Width cm = 3, Pieces = 8")
               today))
  (unless (done? after) (error 'sample-stack "~s" after))
  (done-stack after))

;; Customers and their repairs, in a shop that mends furniture. Nobody in it exists.
(define (sample-shop today)
  (define (kind s name fields rows)
    (define-values (s1 sort) (add-kind s name))
    (define s2 (for/fold ([s s1]) ([f (in-list fields)]) (define-values (s* _) (add-field s sort (first f) (second f) #:choices (if (pair? (cddr f)) (third f) '()))) s*))
    (for/fold ([s s2]) ([row (in-list rows)])
      (define-values (s* card) (add-card s sort))
      (for/fold ([s s*]) ([f (in-list fields)] [v (in-list row)]) (set-value s card (find-field s card (first f)) v))))
  (define (day n) (days->date (+ (date->days today) n)))
  (define with-customers
    (kind (new-stack "Note") "Customer" '(("Name" "text") ("Town" "text") ("Phone" "text"))
          '(("Ines Moreau" "Fernhill" "555 0142") ("Tomas Reed" "Fernhill" "555 0117") ("Bea Lindqvist" "Oakport" "555 0190") ("Omar Haddad" "Oakport" "555 0161"))))
  (define s
    (kind with-customers "Repair" '(("Item" "text") ("Customer" "text") ("Status" "choice" ("Waiting" "At work" "Done")) ("Promised" "date") ("Hours" "number"))
          `(("Rocking chair" "Ines Moreau" "Waiting" ,(day 3) 2.5) ("Oak table" "Ines Moreau" "Done" ,(day -9) 6) ("Drawer front" "Tomas Reed" "At work" ,(day -2) 1)
            ("Picture frame" "Bea Lindqvist" "Waiting" ,(day 12) 0.5) ("Bookcase" "Tomas Reed" "Waiting" ,(day -1) 8))))
  (define note (first (sorts s)))
  ;; two slips: one with labels, and one as it is written down on the telephone
  (for/fold ([s (remove-sort s (thing-id note))]) ([t (in-list (list (format "Item: Kitchen stool\nCustomer: Bea Lindqvist\nPromised: ~a" (day 9))
                                                                     "Tomas rang again. The bookcase wobbles, it still stands here waiting. Three hours at most. Wants it back Friday."))]
                                                  [left (in-list '(40 280))])
    (define-values (s* _) (put-slip s t left 60))
    s*))
