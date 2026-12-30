#lang racket/base
;; What can be done with a card file, without a window. Everything that changes something is one step with an author.
;;
;;   cards      things of the kinds person, matter, license and note, with a name, other names (also) and a note
;;   lines      things of the kind line: a text, and whether it is done. They are filed by facts, 'about a card and 'when a day
;;   buttons    things of the kind button: a title, a script, and what they are on: every card of a kind, or one card by its id
;;   links      facts 'mentions from a card to one that its note names, and 'see from a card to another that somebody thinks belongs to it
(require racket/contract/base racket/list racket/match racket/string "../base/store.rkt" "filing.rkt" "days.rkt" "script.rkt")
(provide
 (contract-out
  [kind-name (-> symbol? string?)] [kind-names (-> symbol? string?)] [kind-fields (-> symbol? (listof (cons/c symbol? string?)))]
  [thing-text (-> thing? string?)] [object-text (-> store? object/c string?)] [fact-sentence (-> store? fact? string?)]
  [add-card (->* (store? symbol? string?) (#:author string?) (values store? id/c))]
  [set-card (->* (store? id/c symbol? plain/c) (#:group any/c #:author string?) store?)]
  [link-again (-> store? store?)]
  [remove-card (-> store? id/c store?)]
  [write-line (->* (store? string? day/c) (#:author string?) (values store? id/c))]
  [set-done (-> store? id/c boolean? store?)]
  [answer (-> store? id/c boolean? store?)]
  [suggest (-> store? id/c (or/c 'about 'see) id/c string? string? (or/c store? string?))]
  [lines-about (-> store? id/c (listof (cons/c fact? thing?)))]
  [lines-when (-> store? day/c (listof (cons/c fact? thing?)))]
  [days-used (-> store? (listof day/c))]
  [links-of (-> store? id/c (listof (list/c fact? thing? (or/c 'from 'to))))]      ; to: another card's note names this one
  [proposals (-> store? (listof fact?))]
  [buttons-on (-> store? id/c (listof thing?))]
  [add-button (-> store? id/c store?)]
  [press-button (-> store? id/c id/c day/c (values store? (or/c #f string?) (listof list?)))]
  [find-card (-> store? string? (or/c #f thing?))]))

(define (kind-name k) (case k [(person) "Person"] [(matter) "Matter"] [(license) "License"] [(note) "Note"] [else (string-titlecase (symbol->string k))]))
(define (kind-names k) (case k [(person) "People"] [else (string-append (kind-name k) "s")]))
(define (kind-fields k)
  (append '((name . "Name") (also . "Also called"))
          (case k
            [(person) '((role . "Role") (phone . "Phone"))]
            [(matter) '((status . "Status") (due . "Due"))]
            [(license) '((kind-of . "Sort"))]
            [else '()])))

(define (thing-text t) (if (eq? 'line (thing-kind t)) (thing-field t 'text) (thing-field t (if (eq? 'button (thing-kind t)) 'title 'name))))
(define (object-text s o)
  (cond [(ref? o) (define t (store-thing s (ref-id o))) (if t (thing-text t) "something that is gone")]
        [(day/c o) (day-text o)]
        [else (format "~a" o)]))
(define (fact-sentence s f)
  (define from (object-text s (ref (fact-subject f))))
  (define to (object-text s (fact-object f)))
  (case (fact-relation f)
    [(about) (format "Is “~a” about ~a?" from to)]
    [(see) (format "Does ~a go with ~a?" from to)]
    [(mentions) (format "Does “~a” mean ~a?" from to)]
    [else (format "Is “~a” for ~a?" from to)]))
(define (find-card s name) (findf (lambda (t) (member name (card-names t))) (store-things s card-kinds)))

;; ---- cards ------------------------------------------------------------------------------------------

;; A new name may stand in notes that were written before, so all of them are looked through.
(define (add-card s kind name #:author [author "you"])
  (define new #f)
  (define after
    (store-change s (format "New ~a: ~a" (string-downcase (kind-name kind)) name) #:author author
      (lambda (s)
        (define-values (s* id) (add-thing s kind (for/fold ([h (hasheq 'name name 'note "")]) ([f (in-list (kind-fields kind))]) (if (hash-has-key? h (car f)) h (hash-set h (car f) "")))))
        (set! new id)
        (link-all-names s*))))
  (values after new))
(define (set-card s id field value #:group [group #f] #:author [author "you"])
  (define t (store-thing s id))
  (store-change s (format "Change ~a: ~a" (thing-text t) (string-downcase (cond [(assq field (kind-fields (thing-kind t))) => cdr] [else (symbol->string field)]))) #:author author #:group group
    (lambda (s) (define after (set-field s id field value)) (if (eq? field 'note) (link-names after id) after))))
;; After a name was changed: done once the person has left the field, since half a name would be found everywhere.
(define (link-again s) (store-change s "Link the new name where it is written" link-all-names #:author rules-author))
(define (remove-card s id) (store-change s (format "Delete ~a" (thing-text (store-thing s id))) (lambda (s) (remove-entry s id))))

;; ---- lines ------------------------------------------------------------------------------------------

(define (write-line s text today #:author [author "you"])
  (define new #f)
  (define after (store-change s (format "Write “~a”" text) #:author author (lambda (s) (define-values (s* id) (put-line s text today)) (set! new id) s*)))
  (values after new))
(define (put-line s text today)
  (define guesses (file-words s text today))
  (define-values (s* id) (add-thing s 'line (hasheq 'text text 'done #f)))
  (values (for/fold ([s s*]) ([g (in-list guesses)])
            (define-values (after _) (add-fact s id (guess-relation g) (guess-object g) #:state (guess-state g) #:why (guess-why g) #:author rules-author #:places (guess-passages g)))
            after)
          id))
(define (set-done s id on?) (store-change s (format "~a “~a”" (if on? "Done:" "Not done:") (thing-text (store-thing s id))) (lambda (s) (set-field s id 'done on?))))

;; Yes or no to what was proposed, or no to what the rules held for certain. Where a word could mean several cards, yes to one is no to the others.
(define (answer s id yes?)
  (define f (store-fact s id))
  (define rivals
    (if yes?
        (filter (lambda (g) (and (not (equal? id (fact-id g))) (pair? (fact-places f)) (equal? (fact-places f) (fact-places g))))
                (store-facts s #:from (fact-subject f) #:relation (fact-relation f) #:states '(proposed)))
        '()))
  (store-change s (format "~a: ~a" (if yes? "Yes" "No") (fact-sentence s f))
    (lambda (s) (for/fold ([s (set-fact-state s id (if yes? 'confirmed 'refused))]) ([g (in-list rivals)]) (set-fact-state s (fact-id g) 'refused)))))
;; What an assistant may do, and all that it may do: propose. The answer is a string where there is nothing to propose.
(define (suggest s subject relation object why author)
  (define from (store-thing s subject))
  (define to (store-thing s object))
  (define old (store-fact s (fact-id-of subject relation (ref object))))
  (cond
    [(not (and from to)) "There is no such card."]
    [(equal? subject object) "A card goes with itself already."]
    [(not (eq? (eq? relation 'about) (eq? 'line (thing-kind from)))) "Only a line is about something, and only a card goes with another."]
    [(memq (thing-kind to) '(line button)) "Only cards can be suggested."]
    [old (case (fact-state old) [(refused) "Somebody has said no to that."] [else "That is there already."])]
    [else
     (store-change s (format "Suggest ~a for “~a”" (thing-text to) (thing-text from)) #:author author
       (lambda (s) (define-values (s* _) (add-fact s subject relation (ref object) #:state 'proposed #:why why #:author author)) s*))]))

(define (line-pairs s facts) (for*/list ([f (in-list facts)] [t (in-value (store-thing s (fact-subject f)))] #:when (and t (eq? 'line (thing-kind t)))) (cons f t)))
(define (lines-about s id) (line-pairs s (store-facts s #:to id #:relation 'about)))
(define (lines-when s day) (line-pairs s (filter (lambda (f) (equal? day (fact-object f))) (store-facts s #:relation 'when))))
(define (days-used s) (sort (remove-duplicates (filter day/c (map fact-object (store-facts s #:relation 'when)))) string<?))
(define (links-of s id)
  (append (for*/list ([f (in-list (store-facts s #:from id))] #:when (memq (fact-relation f) '(mentions see)) [t (in-value (fact-target s f))] #:when t) (list f t 'from))
          (for*/list ([f (in-list (store-facts s #:to id))] #:when (memq (fact-relation f) '(mentions see)) [t (in-value (store-thing s (fact-subject f)))] #:when t) (list f t 'to))))
(define (proposals s) (store-facts s #:states '(proposed)))

;; ---- buttons ----------------------------------------------------------------------------------------

(define (buttons-on s id)
  (define t (store-thing s id))
  (if t (filter (lambda (b) (member (thing-field b 'on) (list id (symbol->string (thing-kind t))))) (store-things s 'button)) '()))
(define (add-button s id)
  (store-change s (format "New button on ~a" (thing-text (store-thing s id)))
    (lambda (s) (define-values (s* _) (add-thing s 'button (hasheq 'title "New button" 'on id 'script "show message \"This is {name}\""))) s*)))
;; Gives the store after the button, a message or #f, and where to go, which is for the window. What is wrong with the script is the message, and nothing changes.
(define (press-button s button-id card-id today)
  (define b (store-thing s button-id))
  (define script (parse-script (thing-field b 'script)))
  (cond
    [(problem? script) (values s (format "Line ~a of the button's script: ~a" (problem-line script) (problem-what script)) '())]
    [else
     (define after
       (store-change s (format "Button “~a” on ~a" (thing-text b) (thing-text (store-thing s card-id)))
         (lambda (s)
           (for/fold ([s s]) ([a (in-list script)])
             (define (fill t) (fill-in t (lambda (f) (define v (thing-field (store-thing s card-id) f)) (if (string? v) v (format "~a" v)))))
             (match a
               [(list 'write t) (define-values (s* _) (put-line s (fill t) today)) s*]
               [(list 'set f t) (if (string? (hash-ref (thing-fields (store-thing s card-id)) f #f)) (let ([s* (set-field s card-id f (fill t))]) (if (eq? f 'note) (link-names s* card-id) s*)) s)]
               [_ s])))))
     (define (fill t) (fill-in t (lambda (f) (format "~a" (thing-field (store-thing after card-id) f)))))
     (values after
             (for/last ([a (in-list script)] #:when (eq? 'message (car a))) (fill (cadr a)))
             (for/list ([a (in-list script)] #:when (memq (car a) '(card day go))) (if (string? (cadr a)) (list (car a) (fill (cadr a))) a)))]))
