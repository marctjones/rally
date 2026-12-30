#lang racket/base
;; A stand-in for an AI assistant: a program of its own that comes in by the card file's door, reads the cards and proposes what goes
;; together. It only counts what cards have in common, calls no service and needs no key. A real assistant would use the same two requests.
;;
;;   racket helper.rkt FOLDER         FOLDER: where the card file wrote its door's address
(require racket/contract/base racket/list racket/string "../../../rally/door-client.rkt" "../../../rally/door-tools.rkt" "tools.rkt")
(provide (contract-out [ideas (-> hash? (listof (list/c string? string? string? string?)))]))

;; cards: a hash as read_cards gives it. An idea is (list from relation to why).
(define (ideas file)
  (define cards (hash-ref file 'cards))
  (define name-of (for/hash ([c (in-list cards)]) (values (hash-ref c 'id) (hash-ref c 'name))))
  (define goes-with
    (for*/fold ([h (hash)]) ([c (in-list cards)] [to (in-list (hash-ref c 'links))])
      (hash-update (hash-update h (hash-ref c 'id) (lambda (l) (cons to l)) '()) to (lambda (l) (cons (hash-ref c 'id) l)) '())))
  (define (with id) (remove-duplicates (hash-ref goes-with id '())))
  (define (and-of ids) (string-join (map (lambda (i) (hash-ref name-of i)) (take ids (min 2 (length ids)))) " and "))
  (append
   ;; a line about two things that one matter names is likely to be about that matter
   (for*/list ([l (in-list (hash-ref file 'lines))] #:unless (hash-ref l 'done)
               [m (in-list cards)] #:when (equal? "matter" (hash-ref m 'kind))
               [about (in-value (hash-ref l 'about))] #:unless (member (hash-ref m 'id) about)
               [both (in-value (filter (lambda (i) (member i (with (hash-ref m 'id)))) about))] #:when (>= (length both) 2))
     (list (hash-ref l 'id) "about" (hash-ref m 'id) (format "~a goes with ~a, and the line is about both." (hash-ref m 'name) (and-of both))))
   ;; two cards that have two others in common, and don't know of each other
   (for*/list ([rest (in-list (let loop ([l cards]) (if (null? l) '() (cons l (loop (cdr l))))))] [a (in-value (car rest))] [b (in-list (cdr rest))]
               [ia (in-value (hash-ref a 'id))] [ib (in-value (hash-ref b 'id))]
               #:unless (or (member ib (with ia)) (equal? "license" (hash-ref a 'kind)) (equal? "license" (hash-ref b 'kind)))
               [both (in-value (filter (lambda (i) (member i (with ib))) (with ia)))] #:when (>= (length both) 2))
     (list ia "see" ib (format "Both go with ~a." (and-of both))))))

(module+ main
  (require racket/cmdline)
  (define folder (command-line #:args (folder) folder))
  (define c (door-connect door-name #:directory folder #:as "Helper"))
  (define (call tool input) (hash-ref (door-request c (door-tool-name tool) (hasheq 'input input)) 'result))
  (for ([i (in-list (ideas (call read-cards-tool (hasheq))))])
    (void (call suggest-tool (for/hasheq ([k (in-list '(from relation to why))] [v (in-list i)]) (values k v)))))
  (door-disconnect! c))
