#lang racket/base
(require rackunit racket/list racket/string "../rally-demo/old-ideas/card-file/store.rkt" "../rally-demo/old-ideas/card-file/file.rkt" "../rally-demo/old-ideas/card-file/filing.rkt" "../rally-demo/old-ideas/card-file/days.rkt" "../rally-demo/old-ideas/card-file/script.rkt" "../rally-demo/old-ideas/card-file/model.rkt" "../rally-demo/old-ideas/card-file/sample.rkt")
(define now "2026-12-30")                                ; a Wednesday
(define s0 (sample-store now #:time 1798600000))
(define (id-of s name) (thing-id (find-card s name)))
(define (guesses s text) (for/list ([g (file-words s text now)]) (list (guess-relation g) (object-text s (guess-object g)) (guess-state g))))
(define (facts-about s id) (for/list ([f (store-facts s #:from id)]) (list (fact-relation f) (object-text s (fact-object f)) (fact-state f))))
(define (names links) (map (lambda (l) (list (thing-text (second l)) (third l))) links))

(test-case "a line files itself, sure of what is written in full and asking about the rest"
  (check-equal? (guesses s0 "call Dana Tuesday about the Apache notice")
                '((about "Dana Reyes" proposed) (about "Apache License 2.0" proposed) (when "Tuesday, 5 January 2027" confirmed)))
  (check-equal? (guesses s0 "GPLv2 for Owen Marsh, 5 January") '((about "GNU GPL version 2" confirmed) (about "Owen Marsh" confirmed) (when "Tuesday, 5 January 2027" confirmed)))
  (check-equal? (guesses s0 "the general license is open") '()))

(test-case "yes to a word once, and it is certain the next time; no, and it is not asked again"
  (define-values (s1 line) (write-line s0 "call Dana about the Apache notice" now))
  (define (fact-to s name) (fact-id (findf (lambda (f) (equal? name (object-text s (fact-object f)))) (store-facts s #:from line))))
  (define s2 (answer (answer s1 (fact-to s1 "Dana Reyes") #t) (fact-to s1 "Apache License 2.0") #f))
  (check-equal? (facts-about s2 line) '((about "Dana Reyes" confirmed)))
  (check-equal? (guesses s2 "Dana and Apache") '((about "Dana Reyes" confirmed)))
  (check-equal? (map (compose1 thing-text cdr) (lines-about s2 (id-of s2 "Dana Reyes"))) '("Ask Dana Reyes for the nine Apache-2.0 notices by Monday" "call Dana about the Apache notice")))

(test-case "a name in a note is a link that both cards know"
  (define lena (id-of s0 "Lena Vogt"))
  (check-equal? (names (links-of s0 lena)) '(("GNU GPL version 2" from) ("MIT License" from) ("Packet Kite relicensing" from) ("Packet Kite relicensing" to)))
  (define owen (id-of s0 "Owen Marsh"))
  (define s1 (set-card s0 owen 'note "Lunch with Lena Vogt."))
  (check-equal? (names (links-of s1 owen)) '(("Lena Vogt" from) ("Fernhill firmware 3" to)))
  (check-not-false (member '("Owen Marsh" to) (names (links-of s1 lena)))))

(test-case "a link keeps its card when that is renamed, and a name written before its card is found"
  (define dana (id-of s0 "Dana Reyes"))
  (define matter (id-of s0 "Fernhill firmware 3"))
  (define s1 (link-again (set-card s0 dana 'name "Dana Okoro")))
  (check-not-false (member '("Dana Okoro" from) (names (links-of s1 matter))))
  (define s2 (set-card s1 matter 'note (string-append "Late. " (thing-field (store-thing s1 matter) 'note))))
  (check-not-false (member '("Dana Okoro" from) (names (links-of s2 matter))))
  (define-values (s3 radio) (add-card s0 'note "radio driver"))
  (check-equal? (names (links-of s3 radio)) '(("Call on parts" to))))

(test-case "two cards of one name are both proposed, and yes to one is no to the other"
  (define-values (s1 other) (add-card s0 'person "Owen Marsh"))
  (define matter (id-of s1 "Fernhill firmware 3"))
  (define s2 (set-card s1 matter 'note "Ask Owen Marsh."))
  (define asked (filter (lambda (f) (equal? matter (fact-subject f))) (proposals s2)))
  ;; the note had a link to the first one, whose passage went and came with the new text
  (check-equal? (length asked) 2)
  (define s3 (answer s2 (fact-id (second asked)) #t))
  (check-equal? (length (filter (lambda (f) (equal? matter (fact-subject f))) (proposals s3))) 0)
  (check-equal? (for/list ([l (links-of s3 matter)] #:when (eq? 'from (third l))) (thing-id (second l))) (list (ref-id (fact-object (second asked))))))

(test-case "a link that was refused stays refused while its text is written on"
  (define lena (id-of s0 "Lena Vogt"))
  (define mit (findf (lambda (f) (equal? "MIT License" (object-text s0 (fact-object f)))) (store-facts s0 #:from lena)))
  (define s1 (set-card (answer s0 (fact-id mit) #f) lena 'note (string-append "News: " (thing-field (store-thing s0 lena) 'note))))
  (check-false (member '("MIT License" from) (names (links-of s1 lena)))))

(test-case "an assistant can only propose, once, and not what was refused"
  (define call (id-of s0 "Call on parts"))
  (define lena (id-of s0 "Lena Vogt"))
  (define s1 (suggest s0 call 'see lena "Both speak of the library." "Helper"))
  (check-equal? (step-author (car (store-steps s1))) "Helper")
  (define f (last (proposals s1)))
  (check-equal? (list (fact-author f) (fact-why f)) '("Helper" "Both speak of the library."))
  (check-equal? (suggest s1 call 'see lena "Again" "Helper") "That is there already.")
  (check-equal? (suggest (answer s1 (fact-id f) #f) call 'see lena "Again" "Helper") "Somebody has said no to that.")
  (check-equal? (suggest s1 "nothing" 'see lena "?" "Helper") "There is no such card."))

(test-case "a button writes, changes and says, in one step; a mistake in its script changes nothing"
  (define dana (id-of s0 "Dana Reyes"))
  (define-values (s1 said to) (press-button s0 (thing-id (car (buttons-on s0 dana))) dana now))
  (check-equal? said "It is under Dana Reyes and under tomorrow.")
  (check-equal? (facts-about s1 (thing-id (last (store-things s1 'line)))) '((about "Dana Reyes" confirmed) (when "Thursday, 31 December 2026" confirmed)))
  (check-equal? (length (store-steps s1)) (add1 (length (store-steps s0))))
  (define b (thing-id (car (buttons-on s0 dana))))
  (define-values (s2 wrong _) (press-button (set-card s0 b 'script "write line \"x\"\ndelete everything") b dana now))
  (check-equal? wrong "Line 2 of the button's script: “delete everything” is not something a button can do.")
  (check-equal? (length (store-things s2 'line)) 3)
  (check-equal? (parse-script "go to card \"A\"\n-- no\ngo back") '((card "A") (go back))))

(test-case "it is the same after a file, and days that do not exist are none"
  (check-true (store-same? s0 (jsexpr->store (store->jsexpr s0))))
  (check-equal? (days-in "2027-02-30" now) '())
  (check-equal? (map cadr (days-in "in 3 days, or May 3, 2028" now)) '("2027-01-02" "2028-05-03")))
