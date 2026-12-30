#lang racket/base
;; A stand-in for an AI assistant, so that the way of working can be tried without one: it knows a few sentences, calls no service and needs
;; no key. It is a program of its own that comes in by the same door, with the same requests, as a real assistant (assistant.rkt).
;;
;;   racket helper.rkt FOLDER         FOLDER: where the program wrote its door's address
(require racket/contract/base racket/list racket/match racket/string "../../../rally/door-client.rkt" "../../../rally/door-tools.rkt" "tools.rkt" "script.rkt" (only-in "piles.rkt" read-slip piece-label piece-words))
(provide (contract-out [ideas (-> hash? (listof (cons/c (or/c 'part 'script) hash?)))]
                       [fact-ideas (-> hash? (listof hash?))]))

(define numbers '("one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten"))
(define (number-of w) (cond [(member w '("a" "an")) 1] [(index-of numbers w) => add1] [else (string->number w)]))
(define (capital w) (if (string=? w "") w (string-append (string-upcase (substring w 0 1)) (substring w 1))))
(define (clean w) (capital (string-trim (regexp-replace* #px"^(?:(?:for|called|named|the|a|an|its)\\s+)+|[.,:;!?\"“”]+$" (string-trim w) ""))))

;; stack: as read_stack gives it. What it makes of the request, for the first kind of card or for the one that is named in it: a list of requests to the door.
(define (ideas stack)
  (define said (string-normalize-spaces (hash-ref stack 'request "")))
  (define low (string-downcase said))
  (define kinds (hash-ref stack 'kinds))
  (define kind (or (findf (lambda (k) (regexp-match? (pregexp (format "\\b~a" (regexp-quote (string-downcase (hash-ref k 'name))))) low)) kinds) (first kinds)))
  (define on (hash-ref kind 'id))
  (define fields (for/list ([p (in-list (hash-ref kind 'parts))] #:when (equal? "field" (hash-ref p 'what))) p))
  (define (name f) (hash-ref f 'name))
  (define (named words) (findf (lambda (f) (string-ci=? (string-trim words) (name f))) fields))
  (define (of-type t) (findf (lambda (f) (equal? t (hash-ref f 'type #f))) fields))
  (define (field n type why . more) (cons 'part (apply hasheq 'on on 'what "field" 'name n 'type type 'why why more)))
  (define (button n script why) (cons 'part (hasheq 'on on 'what "button" 'name n 'script script 'why why)))
  (define (rule text why) (cons 'script (hasheq 'on on 'old "" 'new text 'why why)))
  (define (warning date)
    (match (regexp-match #px"(?:warn|remind|tell) me (?:(an?|\\d+|\\w+) )?(day|week|month)s? (?:before|ahead)" low)
      [(list _ n unit)
       (define days (* (or (number-of (or n "1")) 1) (case unit [("day") 1] [("week") 7] [else 30])))
       (define d (script-name date))
       (list (rule (format "when the card opens\n  if ~a is not empty and ~a - today <= ~a then\n    show \"~a: \" & ~a\n  end\nend" d d days date d)
                   (format "It looks each time that the card opens, and speaks up ~a days before." days)))]
      [_ '()]))
  (define with-list (regexp-match #px"^(?i:add |make |give (?:it|each card) )?(?i:an? |the )?(.+?)(?: that is| which is| field| list|:)+ ?:? ?(?:one of )?((?:[^,]+,)+[^,]+)$" said))
  (define plain (regexp-match #px"^(?:please )?(?:add|make|i need|i want|give (?:it|each card)) (?:an? |the )?(.+?)(?: and (?:warn|remind|tell) me.*)?[.]?$" low))
  (cond
    [(and (regexp-match? #px"\\b(due|deadline)\\b|\\bdate\\b" low) (not (regexp-match? #px"\\bbutton\\b" low)))
     (define wanted (cond [(regexp-match? #px"\\bdue\\b" low) "Due"] [(regexp-match? #px"deadline" low) "Deadline"] [plain (clean (regexp-replace* #px"\\b(field|date)\\b" (cadr plain) ""))] [else "Date"]))
     (define n (if (string=? "" wanted) "Date" wanted))
     (append (if (named n) '() (list (field n "date" "A date can be reckoned with, and shows in the calendar."))) (warning n))]
    [(and (of-type "date") (pair? (warning (name (of-type "date"))))) (warning (name (of-type "date")))]
    [(and with-list (not (regexp-match? #px"\\bbutton\\b" low)))
     (define choices (for/list ([c (in-list (regexp-split #px",| or | and " (third with-list)))] #:unless (string=? "" (clean c))) (clean c)))
     (list (field (clean (second with-list)) "choice" "With a list, the same thing is always written the same way." 'choices choices))]
    [(regexp-match #px"(?:total|sum|add up|adds up)(?: of)?(?: the| all)? ([\\w ]+?)[.]?$" low)
     => (lambda (m)
          (define f (or (named (cadr m)) (named (string-trim (cadr m) "s" #:left? #f))))
          (if f (list (field (format "All ~a" (string-downcase (name f))) "formula" (format "It adds up ~a of every ~a, and is never out of date." (name f) (hash-ref kind 'name)) 'formula (format "sum of ~a of ~a" (script-name (name f)) (script-name (string-append (hash-ref kind 'name) "s"))))) '()))]
    [(regexp-match #px"button (?:that|to|which) (?:goes?|leads?) to the (next|previous|first|last)" low)
     => (lambda (m) (list (button (capital (cadr m)) (format "go to ~a card" (cadr m)) "It goes through the cards one by one.")))]
    [(regexp-match #px"button .*?(?:set|sets|mark|marks|make|makes) (?:the )?([\\w ]+?) (?:to|as) ([\\w ]+?)[.]?$" low)
     => (lambda (m)
          (define f (named (cadr m)))
          (if f (list (button (capital (caddr m)) (format "set ~a to ~a" (script-name (name f)) (cond [(member (caddr m) '("yes" "no" "today")) (caddr m)] [else (format "\"~a\"" (capital (caddr m)))])) (format "It changes ~a, and nothing else." (name f)))) '()))]
    [(regexp-match? #px"button .*\\bnew\\b|button .*\\bcop(y|ies)\\b" low)
     (list (button (format "New ~a" (hash-ref kind 'name)) (format "new ~a\ngo to new card" (script-name (hash-ref kind 'name))) "It makes a card and goes there."))]
    [(and plain (not (regexp-match? #px"button" low)))
     (define words (cadr plain))
     (define type (cond [(regexp-match? #px"\\b(number|amount|price|cost|length|width|height|thickness|hours|count|quantity)\\b" words) "number"] [(regexp-match? #px"\\b(check ?box|yes or no|yes/no|done|finished)\\b" words) "yes-no"] [(regexp-match? #px"\\b(notes?|description|comments?|several lines)\\b" words) "long"] [else "text"]))
     (define n (clean (regexp-replace* #px"\\b(field|number field|text field|check ?box|yes or no|yes/no)\\b" words "")))
     (if (or (string=? n "") (named n) (> (length (string-split n)) 4)) '() (list (field n type (format "You asked for it. It holds ~a." (case type [("number") "a number"] [("yes-no") "yes or no"] [("long") "several lines"] [else "text"])))))]
    [else '()]))

;; What slips say in plain labels, such as "Customer: Ana", for the fields of those names. Loose sentences need a real assistant.
(define (fact-ideas stack)
  (define kinds (hash-ref stack 'kinds))
  (define (fields k) (filter (lambda (p) (and (equal? "field" (hash-ref p 'what)) (not (equal? "formula" (hash-ref p 'type #f))))) (hash-ref k 'parts)))
  (append*
   (for/list ([slip (in-list (hash-ref stack 'slips '()))])
     (define labelled (filter piece-label (read-slip (hash-ref slip 'text))))
     (define (said k) (for*/list ([p (in-list labelled)] [f (in-list (fields k))] #:when (string-ci=? (piece-label p) (hash-ref f 'name))) (hasheq 'slip (hash-ref slip 'id) 'field (hash-ref f 'id) 'value (piece-words p) 'words (piece-words p))))
     (if (null? kinds) '() (argmax length (map said kinds))))))

(module+ main
  (require racket/cmdline)
  (define folder (command-line #:args (folder) folder))
  (define c (door-connect door-name #:directory folder #:as "Helper"))
  (define (call tool input) (hash-ref (door-request c (door-tool-name tool) (hasheq 'input input)) 'result))
  (define stack (call read-tool (hasheq)))
  (for ([i (in-list (fact-ideas stack))]) (void (call fact-tool i)))
  (for ([i (in-list (if (string=? "" (hash-ref stack 'request "")) '() (ideas stack)))]) (void (call (if (eq? 'part (car i)) part-tool script-tool) (cdr i))))
  (door-disconnect! c))
