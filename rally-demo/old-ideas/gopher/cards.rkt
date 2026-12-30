#lang racket/base
;; A card file as menus: what a visitor gets for each selector. It reads a store and changes nothing.
;;
;; Only what is confirmed is told. A card that is kept private is nowhere: not in a list or a count, not among what names another card,
;; not in a search, not in what follows by rules. Lines about it are left out as well.
;;   /kind/person   /card/ID   /note/ID   /days   /day/2027-01-05   /search   /follows   /why/RELATION/ID/ID
(require racket/contract/base racket/list racket/match racket/string
         "protocol.rkt" "../base/store.rkt" "../card-file/filing.rkt" "../card-file/model.rkt" "../card-file/days.rkt" "../rules/derive.rkt")
(provide (contract-out [cards-answer (-> store? (-> string? string? (or/c #f string? (listof item?))))]
                       [card-rules (listof rule?)]
                       [cards-port port/c]))
(define cards-port 7070)

;; ---- rules over the cards: what nobody wrote down, and still follows --------------------------------

(define-rule in-note "Whoever is named in a matter's note is in the matter."
  (involved P M) (kind M "matter") (kind P "person") (mentions M P))
(define-rule in-line "Whoever a line is about is in the matter that the same line is about."
  (involved P M) (kind M "matter") (kind P "person") (about X P) (about X M))
(define-rule license-in-note "A license that a matter's note names counts for the matter."
  (governs L M) (kind M "matter") (kind L "license") (mentions M L))
(define-rule through-other "What counts for a matter counts for another whose note names it, if that one is open."
  (governs L N) (kind N "matter") (status N "Open") (mentions N M) (governs L M))
(define-rule should-know "Who is in a matter should know the licenses that count for it."
  (should-know P L) (involved P M) (governs L M))
(define card-rules (list in-note in-line license-in-note through-other should-know))
(define sentences (hash 'involved "~a is in ~a" 'governs "~a counts for ~a" 'should-know "~a should know ~a"))
(define relations '(involved governs should-know))

;; ---- what is served ---------------------------------------------------------------------------------

(define (private? t) (eq? #t (thing-field t 'private #f)))
;; The store as a visitor may know it.
(define (open-part s)
  (define closed (map thing-id (filter private? (store-things s card-kinds))))
  (define lines (for/list ([id (in-list closed)] #:when #t [p (in-list (append (lines-about s id)))]) (thing-id (cdr p))))
  ;; a line can speak of a private card before anyone said yes to it, so guesses count here, and so does its name in the words
  (define names (append-map card-names (filter private? (store-things s card-kinds))))
  (define telling (for/list ([l (in-list (store-things s 'line))] #:when (ormap (lambda (n) (pair? (places-of n (thing-text l)))) names)) (thing-id l)))
  (for/fold ([s s]) ([id (in-list (remove-duplicates (append closed lines telling)))]) (remove-entry s id)))

(define ((cards-answer all) selector query)
  (define s (open-part all))
  (define (card id) (define t (store-thing s id)) (and t (memq (thing-kind t) card-kinds) t))
  (define (sure facts) (filter (lambda (p) (eq? 'confirmed (fact-state (car p)))) facts))
  (define (card-item t) (menu (card-name t) (string-append "/card/" (thing-id t))))
  (define (line-item l) (info (format "~a ~a" (if (thing-field l 'done #f) "[x]" "[ ]") (thing-text l))))
  (define (section title items) (if (null? items) '() (list* (info "") (info title) items)))
  (define (follows) (derive (for/list ([t (in-list (store-triples s))]) (list (second t) (first t) (third t))) card-rules))
  (define (found? f) (and (memq (car f) relations) (andmap card (cdr f))))
  (define (say f)
    (match f
      [(list r a b)
       (define (name x) (if (string? x) (let ([t (store-thing s x)]) (if t (thing-text t) x)) (format "~a" x)))
       (case r
         [(kind) (format "~a is a ~a" (name a) b)]
         [(status) (format "~a is ~a" (name a) (string-downcase (format "~a" b)))]
         [(mentions) (format "the note of ~a names ~a" (name a) (name b))]
         [(about) (format "the line “~a” is about ~a" (name a) (name b))]
         [else (format (hash-ref sentences r) (name a) (name b))])]))
  (define (why-item f) (document (say f) (format "/why/~a/~a/~a" (car f) (cadr f) (caddr f))))
  (match (string-split selector "/")
    [(list)
     (append (list (info "Cards that this program shares. They can be read and not changed.") (info ""))
             (for/list ([k (in-list card-kinds)] #:when (pair? (store-things s k))) (menu (format "~a (~a)" (kind-names k) (length (store-things s k))) (format "/kind/~a" k)))
             (list (menu "Days" "/days") (menu "What follows by rules" "/follows") (search "Search the cards" "/search")))]
    [(list "kind" k) (define kind (string->symbol k)) (and (memq kind card-kinds) (map card-item (sort (store-things s kind) string-ci<? #:key card-name)))]
    [(list "card" id)
     (define t (card id))
     (and t
          (append
           (list (info (format "~a: ~a" (kind-name (thing-kind t)) (card-name t))))
           (for/list ([f (in-list (cdr (kind-fields (thing-kind t))))] #:unless (string=? "" (thing-field t (car f)))) (info (format "~a: ~a" (cdr f) (thing-field t (car f)))))
           (if (string=? "" (thing-field t 'note)) '() (list (document "Note" (string-append "/note/" id))))
           (section "Goes with" (map card-item (remove-duplicates (map second (sure (links-of s id))) #:key thing-id)))
           (section "Lines" (map line-item (map cdr (sure (lines-about s id)))))
           (section "Follows by rules" (for/list ([f (in-list (derived-facts (follows)))] #:when (and (found? f) (member id (cdr f)))) (why-item f)))))]
    [(list "note" id) (define t (card id)) (and t (format "~a\n\n~a" (card-name t) (thing-field t 'note)))]
    [(list "days") (for/list ([d (in-list (days-used s))]) (menu (day-text d) (string-append "/day/" d)))]
    [(list "day" (? day/c d)) (cons (info (day-text d)) (map line-item (map cdr (sure (lines-when s d)))))]
    [(list "search")
     (define hits (if (string=? "" (string-trim query)) '()
                      (filter (lambda (t) (andmap (lambda (w) (string-contains? (string-foldcase (string-join (append (card-names t) (list (thing-field t 'note))))) (string-foldcase w))) (string-split query)))
                              (store-things s card-kinds))))
     (cons (info (format "~a card~a with “~a”" (length hits) (if (= 1 (length hits)) "" "s") query)) (map card-item hits))]
    [(list "follows")
     (define facts (filter found? (derived-facts (follows))))
     (append (list (info "Nobody wrote these down. They follow from confirmed links. Open one for the reasons."))
             (append* (for/list ([r (in-list relations)] [title '("Who is in what" "Which license counts" "Who should know what")])
                        (section title (for/list ([f (in-list facts)] #:when (eq? r (car f))) (why-item f))))))]
    [(list "why" r a b)
     (define f (list (string->symbol r) a b))
     (define d (follows))
     (and (found? f) (derived-fact? d f)
          (string-join
           (let loop ([f f] [deep 0])
             (define w (why d f))
             (define room (make-string (* 3 deep) #\space))
             (cons (format "~a~a~a" room (say f) (if w "" "   (in the cards)"))
                   (if w (cons (format "~a   because: ~a" room (rule-words (reason-rule w))) (append-map (lambda (g) (loop g (add1 deep))) (reason-from w))) '())))
           "\n"))]
    [_ #f]))
