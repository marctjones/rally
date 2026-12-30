#lang racket/base
(require rackunit racket/list "../rally-demo/old-ideas/cardstock/script.rkt")
(define (kinds text [where 'button]) (define s (read-script text where)) (if (trouble? s) s (map act-kind (block-acts (first (script-blocks s))))))
(define-check (check-trouble* text line rx where)
  (define s (read-script text where))
  (unless (and (trouble? s) (= line (trouble-line s)) (regexp-match? rx (trouble-words s))) (fail-check (format "~s" s))))

(define (check-trouble text line rx [where 'button]) (check-trouble* text line rx where))

(test-case "each thing that a script can do is read"
  (check-equal? (kinds "set Status to \"Closed\"\nlet left be Due - today\nnew Cut with Part = \"Leg, front\", Length = 40\ndelete this card\ngo to next card\ngo back\ngo to card \"Leg\"\nshow \"Hi\"\nask \"How many?\" into Count\nsave Notes to file \"notes.txt\"\nread file \"notes.txt\" into Notes\nfetch \"https://example.org/\" into Rate\n-- a remark\n\nstop")
                '(set let new delete go go go show ask save read fetch stop)))
(test-case "blocks in blocks, and else if"
  (check-equal? (kinds "if A > 1 then\n  show 1\nelse if A > 0\n  for each Cut where Done is no\n    set Done to yes\n  end\nelse\n  show 3\nend\nshow 4") '(if show))
  (check-equal? (map (lambda (b) (list (block-event b) (block-field b))) (script-blocks (read-script "when the card opens\nshow 1\nend\nwhen Due date changes\nshow 2\nend" 'card))) '((opened #f) (changed "Due date"))))
(test-case "marks inside quotes and brackets are no marks"
  (check-equal? (kinds "set [Back to shop] to \"go to work\"") '(set))
  (check-equal? (use-name (last (script-uses (read-script "set [Back to shop] to 1" 'button)))) "Back to shop"))
(test-case "what is wrong is told with its line"
  (check-trouble "show 1\ndance" 2 #rx"nothing that a script can do")
  (check-trouble "if 1 = 1\nshow 1" 2 #rx"no end")
  (check-trouble "show 1\nend" 2 #rx"nothing here")
  (check-trouble "set Status" 1 #rx"set a field to")
  (check-trouble "show 1 +" 1 #rx"missing")
  (check-trouble "when the card opens" 1 #rx"when it is pressed")
  (check-trouble "show 1" 1 #rx"begin with" 'card)
  (check-trouble "when the card opens\nwhen Due changes\nend\nend" 2 #rx"missing before" 'card))
(test-case "what a script may ask for outside the stack is known before it runs"
  (check-equal? (script-reaches (read-script "if 1 = 2\nsave 1 to file \"a.txt\"\nend\nfetch \"https://example.org/\" into R" 'button)) '((write . "\"a.txt\"") (fetch . "\"https://example.org/\""))))
(test-case "a name is changed where it names the same thing, and nowhere else"
  (define t "-- Due\nset Due to today + 7\nfor each Cut where Due > 1\n  show \"Due \" & Due\nend\nshow sum of Due of Cuts")
  (define s (read-script t 'button))
  (check-equal? (replace-uses t (script-uses s) (lambda (u) (and (equal? "Due" (use-name u)) (eq? 'own (use-of u)) "Due by?")))
                "-- Due\nset [Due by?] to today + 7\nfor each Cut where Due > 1\n  show \"Due \" & Due\nend\nshow sum of Due of Cuts")
  (check-equal? (replace-uses t (script-uses s) (lambda (u) (and (equal? "Due" (use-name u)) (equal? "Cut" (use-of u)) "End")))
                "-- Due\nset Due to today + 7\nfor each Cut where End > 1\n  show \"Due \" & End\nend\nshow sum of Due of Cuts"))
