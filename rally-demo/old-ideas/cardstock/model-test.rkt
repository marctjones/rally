#lang racket/base
(require rackunit racket/list racket/match "../../../rally/work.rkt" (only-in "../../../rally/main.rkt" off-because-why) "../base/things.rkt" "script.rkt" "model.rkt" "run.rkt")
(define today "2026-12-30")
(define-syntax-rule (second-of e) (let-values ([(_ b) e]) b))
;; A stack with a kind Cut: Part, Length, Due, Done, Kind of wood, Double, and three cards
(define (field! s on name type) (define-values (s1 id) (add-part s on "field" 24 24 200 56 #:type type)) (values (give-name s1 id name) id))
(define s0 (new-stack "Cut"))
(define cut (thing-id (first (sorts s0))))
(define-values (s1 part) (field! s0 cut "Part" "text"))
(define-values (s2 length*) (field! s1 cut "Length" "number"))
(define-values (s3 due) (field! s2 cut "Due" "date"))
(define-values (s4 done*) (field! s3 cut "Done" "yes-no"))
(define-values (s5 double) (field! s4 cut "Double" "formula"))
(define s6 (set-part s5 double 'formula "Length * 2"))
(define a (thing-id (first (cards-of s6 cut))))
(define (go s card text #:answers [answers '()]) (run-lines s card text today #:answers answers))
(define base (done-stack (go s6 a "set Part to \"Leg\"\nset Length to 40\nset Due to today + 3\nnew Cut with Part = \"Top\", Length = 62.5\nnew Cut with Part = \"Rail\"")))
(define (get s card name) (stored (store-thing s card) (find-field s card name)))
(define (shows text [s base] [card a]) (define r (go s card text)) (if (done? r) (done-says r) r))
(define-check (check-stops text rx) (define r (go base a text)) (unless (and (stopped? r) (regexp-match? rx (stopped-words r))) (fail-check (format "~s" r))))

(test-case "a script sets fields, makes cards and is one step"
  (check-equal? (get base a "Due") "2027-01-02")
  (check-equal? (map (lambda (c) (card-title base (thing-id c))) (cards-of base cut)) '("Leg" "Top" "Rail"))
  (check-equal? (length (cards-of s6 cut)) 1))
(test-case "over all cards, with names of its own"
  (check-equal? (shows "let n be 0\nfor each Cut where Length is not empty\n let n be n + Length\nend\nshow n & \" of \" & count of Cuts") '("102.50 of 3"))
  (check-equal? (shows "show sum of Length of Cuts\nshow Double") '("102.50" "80"))
  (check-equal? (shows "if Due - today <= 7 then\n show \"Due in \" & (Due - today) & \" days\"\nend") '("Due in 3 days")))
(test-case "cards go and come"
  (define r (go base a "for each Cut where Length is empty\ndelete this card\nend\nnew Cut with Part = \"Shelf\"\ngo to new card"))
  (check-equal? (card-title (done-stack r) (done-go r)) "Shelf")
  (check-equal? (length (cards-of (done-stack r) cut)) 3)
  (check-equal? (card-title base (done-go (go base a "go to card \"rail\""))) "Rail"))
(test-case "what goes wrong is told, and nothing is changed"
  (check-stops "set Part to \"x\"\nset Length to \"long\"" #rx"Length takes a number")
  (check-stops "set Double to 1" #rx"worked out")
  (check-stops "set Colour to 1" #rx"no field called Colour")
  (check-stops "go to card \"Nowhere\"" #rx"no card")
  (check-stops "let Due be 1" #rx"is a field")
  (check-equal? (stopped-line (go base a "show 1\n\nshow 1 / 0")) 3))
(test-case "no script can run on and on, or fill the memory"
  (define many (for/fold ([s base]) ([_ 100]) (second-of (add-card s cut)) (define-values (s* _id) (add-card s cut)) s*))
  (define nested "for each Cut\nfor each Cut\nfor each Cut\nlet n be 1\nend\nend\nend")
  (check-true (stopped? (go many a nested)))
  (check-true (stopped? (go many a "let t be \"0123456789\"\nfor each Cut\nlet t be t & t\nend")))
  (check-true (stopped? (go many a "let t be 99\nfor each Cut\nlet t be t * t\nend"))))
(test-case "a question stops it, and the answer goes on"
  (define text "ask \"How long?\" into Length\nask \"Sure?\" into sure\nshow sure & Length")
  (check-equal? (go base a text) (asks "How long?"))
  (define one (list (cons (asks "How long?") "12")))
  (check-equal? (go base a text #:answers one) (asks "Sure?"))
  (check-equal? (done-says (go base a text #:answers (append one (list (cons (asks "Sure?") "yes "))))) '("yes 12")))
(test-case "files and addresses are asked for, and only plain ones"
  (check-equal? (go base a "save Part to file \"cuts.txt\"") (wants 'write "cuts.txt"))
  (check-equal? (done-saves (go base a "save Part to file \"cuts.txt\"" #:answers (list (cons (wants 'write "cuts.txt") #t)))) '(("cuts.txt" . "Leg")))
  (check-equal? (go base a "fetch \"https://example.org/a?b\" into x") (wants 'fetch "https://example.org/a?b"))
  (for ([name '("../a.txt" "/etc/a.txt" "a.sh" ".a.txt" "a/b.txt" "a\\\\b.txt" "con.txt" "C:a.txt")]) (check-stops (format "read file ~s into x" name) #rx"file"))
  (check-stops "fetch \"http://example.org\" into x" #rx"no address")
  (check-stops "fetch \"https://a@b/\" into x" #rx"no address"))
(test-case "a formula that leads to itself says so"
  (define s (set-part base double 'formula "Double + 1"))
  (define-values (words wrong?) (shown-text s a (find-field s a "Double") today))
  (check-true wrong?)
  (check-regexp-match #rx"from itself" words))

(define scripted
  (let*-values ([(s b) (add-part base cut "button" 24 200 144 40)]
                [(s) (set-part s b 'script "set Due to today\nshow \"Due\" & Due & sum of Length of Cuts\nfor each Cut where Due > today\n set Due to today\nend")])
    (set-part s cut 'script "when Due changes\n show Due\nend")))
(test-case "a name is changed everywhere that it is used, and in no text"
  (define s (give-name scripted due "Finish by"))
  (check-equal? (map (lambda (p) (thing-field p 'script)) (filter (lambda (p) (equal? "button" (part-what p))) (parts-of s cut)))
                '("set Finish by to today\nshow \"Due\" & Finish by & sum of Length of Cuts\nfor each Cut where Finish by > today\n set Finish by to today\nend"))
  (check-equal? (thing-field (store-thing s cut) 'script) "when Finish by changes\n show Finish by\nend")
  (check-equal? (troubles s) '()))
(test-case "a new name that would divide a line stands in brackets"
  (define s (give-name scripted due "Back to shop"))
  (check-equal? (troubles s) '())
  (check-regexp-match #rx"^set .Back to shop. to today" (thing-field (last (parts-of s cut)) 'script)))
(test-case "a kind of card gets another name, also where it stands for many"
  (define s (give-name scripted cut "Board"))
  (check-equal? (troubles s) '())
  (check-regexp-match #rx"sum of Length of Boards\nfor each Board where" (thing-field (last (parts-of s cut)) 'script)))
(test-case "another kind's field of the same name stays as it is"
  (define-values (t1 other) (add-sort scripted))
  (define shop (thing-id (last (sorts t1))))
  (define-values (t2 _) (field! t1 shop "Due" "date"))
  (define t3 (set-part t2 shop 'script "when Due changes\n show Due\nend"))
  (check-equal? (thing-field (store-thing (give-name t3 due "End date") shop) 'script) "when Due changes\n show Due\nend"))
(test-case "a script that names what isn't there is found"
  (check-equal? (map cdr (troubles (remove-part scripted due))) '("Line 1: There is no field called Due here." "Line 1: There is no field called Due here."))
  (check-equal? (name-trouble base (store-thing base part) "due") "Another one has this name")
  (check-equal? (name-trouble base (store-thing base part) "today") "This means something in scripts"))

(test-case "what an assistant proposes is nothing until it is accepted, and then a step"
  (define p1 (propose-part base cut "field" "Wood" "Boards differ" #:author "Helper" #:type "choice" #:choices '("Oak" "Ash")))
  (define p2 (propose-script p1 cut "" "when Wood changes\n show Wood\nend" "To see it" #:author "Helper"))
  (check-equal? (length (fields-of p2 cut)) 5)
  (match-define (list field rule) (proposals p2))
  (check-regexp-match #rx"no field called Wood" (proposal-trouble p2 rule))
  (check-true (string? (accept p2 (thing-id rule))))
  (define p3 (accept p2 (thing-id field)))
  (check-equal? (name-of (last (fields-of p3 cut))) "Wood")
  (define p4 (accept p3 (thing-id rule)))
  (check-equal? (troubles p4) '())
  (check-equal? (proposals p4) '())
  (check-equal? (thing-field (store-thing p4 cut) 'script) "when Wood changes\n show Wood\nend")
  (check-equal? (proposal-name p2 rule) "a script for Cut"))
(test-case "what can't be proposed is told in words"
  (check-regexp-match #rx"Line 1" (propose-part base cut "button" "Go" "" #:author "H" #:script "dance"))
  (check-regexp-match #rx"field with this name" (propose-part base cut "field" "part" "" #:author "H"))
  (check-regexp-match #rx"exactly once" (propose-script scripted cut "nowhere" "x" "" #:author "H")))
(test-case "a part gets a place that covers no other"
  (define boxes (map part-box (parts-of base cut)))
  (match-define (cons x y) (free-place base cut 200 56))
  (check-true (for/and ([b boxes]) (match-define (list bx by bw bh) b) (or (<= (+ x 200) bx) (<= (+ bx bw) x) (<= (+ y 56) by) (<= (+ by bh) y)))))
(test-case "a step that something stands on can't be taken back, and says what that is"
  (define w (for/fold ([w (work s0 #:check stack-fault)]) ([f (list (lambda (s) (let-values ([(s _) (add-sort s)]) s)) (lambda (s) (let-values ([(s _) (add-card s (thing-id (last (sorts s))))]) s)))] [label '("Kind" "Card")]) (work-change w label f)))
  (define kind-step (last (work-steps w)))
  (check-regexp-match #rx"belongs to something" (off-because-why (work-take-back w (work-step-id kind-step))))
  (check-equal? (work-value (work-take-back (work-undo w) (work-step-id kind-step))) s0))
(test-case "it is all in the file, and what is no stack is refused"
  (define back (work-value (jsexpr->work (work->jsexpr (work scripted)) #:check stack-fault)))
  (check-equal? back scripted)
  (check-equal? (troubles back) '())
  (check-regexp-match #rx"left of" (stack-fault (set-field scripted part 'left "far")))
  (check-regexp-match #rx"no stack" (stack-fault no-things)))
