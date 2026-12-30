#lang racket/base
;; What is found in the words that a person writes, without a window: the names of cards, and days. The rules are plain ones and say why.
;; What is written in full is certain. What is a guess, such as "Dana" for Dana Reyes, is proposed, and somebody has to say yes.
;; Once they did, the same word is certain the next time.
(require racket/contract/base racket/list racket/match racket/string "../base/store.rkt" "days.rkt")
(provide
 (contract-out
  [struct guess ([relation (or/c 'about 'when)] [object object/c] [state state/c] [why string?] [passages (listof passage?)])]
  [card-kinds (listof symbol?)]
  [card-names (-> thing? (listof string?))]
  [card-name (-> thing? string?)]
  [places-of (-> string? string? (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))]
  [file-words (-> store? string? day/c (listof guess?))]                     ; what a line would be filed under
  [link-names (-> store? id/c store?)]                                       ; the links of a card's note, after it was written in
  [link-all-names (-> store? store?)]
  [rules-author string?]))

(struct guess (relation object state why passages) #:transparent)
(define rules-author "Filing rules")
(define card-kinds '(person matter license note))

(define (card-name t) (thing-field t 'name))
;; What a card is called: its name, and the other names it goes by, with commas between them.
(define (card-names t)
  (remove-duplicates (filter (lambda (s) (> (string-length s) 1)) (map string-trim (cons (card-name t) (string-split (thing-field t 'also) ","))))))

;; Where the name stands in the text as whole words, with its letters as they are.
(define (places-of name text)
  (define (inside? i) (and (< -1 i (string-length text)) (let ([c (string-ref text i)]) (or (char-alphabetic? c) (char-numeric? c)))))
  (for/list ([p (in-list (regexp-match-positions* (regexp-quote name) text))] #:unless (or (inside? (sub1 (car p))) (inside? (cdr p)))) p))
(define (overlap? a b) (and (< (car a) (cdr b)) (< (car b) (cdr a))))

;; The cards that are named in full: a list of (cons place cards), where a longer name wins over one within it.
(define (named-in s text #:but [but #f])
  (define by-name
    (for*/fold ([h (hash)]) ([t (in-list (store-things s card-kinds))] #:unless (equal? but (thing-id t)) [n (in-list (card-names t))]) (hash-update h n (lambda (ts) (cons t ts)) '())))
  (for*/fold ([found '()] #:result (sort found < #:key caar))
             ([n (in-list (sort (hash-keys by-name) > #:key string-length))] [p (in-list (places-of n text))] #:unless (ormap (lambda (f) (overlap? p (car f))) found))
    (cons (cons p (reverse (hash-ref by-name n))) found)))
(define (written text p) (substring text (car p) (cdr p)))
(define (passage-at field text p) (passage field (car p) (cdr p) (written text p)))

;; ---- lines that file themselves ---------------------------------------------------------------------

;; Words that are in many names and say nothing about which one is meant.
(define common '("The" "And" "For" "License" "Licence" "Public" "General" "Open" "Source" "Version" "Project" "Matter" "Note" "New" "Review" "Agreement"))
(define (word-places text) (regexp-match-positions* #px"\\p{L}(?:\\p{L}|\\p{N}|-)+" text))
(define (telling? w) (and (char-upper-case? (string-ref w 0)) (> (string-length w) 2) (not (member w common))))

(define (file-words s text today)
  (define full (named-in s text))
  (define days (days-in text today))
  (define taken (append (map car full) (map car days)))
  ;; what was answered before about a word: word -> (cons card's id state)
  (define answers
    (for*/hash ([f (in-list (store-facts s #:relation 'about #:states '(confirmed refused)))] #:when (ref? (fact-object f)) [p (in-list (fact-places f))])
      (values (cons (passage-words p) (ref-id (fact-object f))) (fact-state f))))
  (define cards (store-things s '(person matter license)))       ; a word of a note's title, such as Call, says too little
  (define partly
    (for*/list ([p (in-list (word-places text))] #:unless (ormap (lambda (t) (overlap? p t)) taken)
                [w (in-value (written text p))] #:when (telling? w)
                [cs (in-value (filter (lambda (c) (ormap (lambda (n) (pair? (places-of w n))) (card-names c))) cards))]
                #:when (<= 1 (length cs) 3)
                [c (in-list cs)]
                #:unless (eq? 'refused (hash-ref answers (cons w (thing-id c)) #f)))
      (define-values (state why)
        (cond [(eq? 'confirmed (hash-ref answers (cons w (thing-id c)) #f)) (values 'confirmed (format "You said before that “~a” is ~a." w (card-name c)))]
              [(null? (cdr cs)) (values 'proposed (format "“~a” is in the name of one card only, ~a." w (card-name c)))]
              [else (values 'proposed (format "“~a” is in the names of ~a cards. This is one of them." w (length cs)))]))
      (guess 'about (ref (thing-id c)) state why (list (passage-at 'text text p)))))
  (define in-full
    (for*/list ([f (in-list full)] [c (in-list (cdr f))])
      (define w (written text (car f)))
      (if (null? (cddr f))
          (guess 'about (ref (thing-id c)) 'confirmed (if (equal? w (card-name c)) (format "The line names ~a in full." w) (format "The line says “~a”, which ~a is also called." w (card-name c)))
                 (list (passage-at 'text text (car f))))
          (guess 'about (ref (thing-id c)) 'proposed (format "~a cards are called “~a”. This is one of them." (length (cdr f)) w) (list (passage-at 'text text (car f)))))))
  (define on-days
    (for/list ([d (in-list days)]) (guess 'when (second d) 'confirmed (third d) (list (passage-at 'text text (car d))))))
  (join-guesses (append in-full partly on-days)))
;; A card named twice in a line is one fact with two passages; a certain one wins over a guess.
(define (join-guesses gs)
  (for/list ([same (in-list (group-by (lambda (g) (cons (guess-relation g) (guess-object g))) gs))])
    (define best (or (findf (lambda (g) (eq? 'confirmed (guess-state g))) same) (car same)))
    (struct-copy guess best [passages (append-map guess-passages same)])))

;; ---- names in a note --------------------------------------------------------------------------------

;; A name written in full is a link at once. A link that is there keeps its card, also when the card is called something else since,
;; and one that was refused stays refused. Where several cards have the name, each is proposed.
(define (link-names s id)
  (define t (store-thing s id))
  (define text (thing-field t 'note))
  (define old (store-facts s #:from id #:relation 'mentions #:states '(confirmed proposed refused)))
  (define (stands? p) (and (<= (passage-end p) (string-length text)) (member (cons (passage-start p) (passage-end p)) (places-of (passage-words p) text))))
  ;; the passages that every link still has
  (define kept (for/hash ([f (in-list old)]) (values (fact-id f) (filter stands? (fact-places f)))))
  (define settled (for*/list ([f (in-list old)] #:unless (eq? 'proposed (fact-state f)) [p (in-list (hash-ref kept (fact-id f)))]) (cons (passage-start p) (passage-end p))))
  (define found
    (for*/fold ([h (hash)]) ([f (in-list (named-in s text #:but id))] [c (in-list (cdr f))])
      (define fid (fact-id-of id 'mentions (ref (thing-id c))))
      (define p (passage-at 'note text (car f)))
      (cond [(or (member p (hash-ref kept fid '())) (ormap (lambda (x) (overlap? x (car f))) settled)) h]
            [else (hash-update h fid (lambda (old) (match old [(list c ps many) (list c (cons p ps) (max many (length (cdr f))))])) (list c '() 1))])))
  (define pruned
    (for/fold ([s s]) ([f (in-list old)])
      (define ps (hash-ref kept (fact-id f)))
      (cond [(equal? ps (fact-places f)) s]
            [(null? ps) (remove-entry s (fact-id f))]
            [else (define-values (s* _) (restate s f ps)) s*])))
  (for/fold ([s pruned]) ([e (in-list (sort (hash->list found) < #:key (lambda (e) (apply min (map passage-start (cadr (cdr e)))))))])
    (match-define (list fid c ps many) e)
    (define before (store-fact s fid))
    (define-values (s* _)
      (cond [before (restate s before (sort (append (fact-places before) ps) < #:key passage-start))]
            [else (add-fact s id 'mentions (ref (thing-id c)) #:state (if (= many 1) 'confirmed 'proposed) #:author rules-author #:places (sort ps < #:key passage-start)
                            #:why (if (= many 1) (format "The note says “~a”." (passage-words (car ps))) (format "~a cards are called “~a”. This is one of them." many (passage-words (car ps)))))]))
    s*))
(define (restate s f places)
  (add-fact s (fact-subject f) (fact-relation f) (fact-object f) #:state (fact-state f) #:why (fact-why f) #:author (fact-author f) #:places places))
(define (link-all-names s) (for/fold ([s s]) ([t (in-list (store-things s card-kinds))]) (link-names s (thing-id t))))
