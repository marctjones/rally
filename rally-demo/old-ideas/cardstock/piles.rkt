#lang racket/base
;; The desk: slips of paper that belong to no kind of card, and what lying together says about them. Spatial hypertext of the 1990s did this
;; (VIKI, by Catherine Marshall and Frank Shipman): one puts things down where they seem to belong, and the program reads the layout.
;;
;;   slip    a text at a place. Nothing has to be decided to write one.
;;   tray    a kind of card that lies on the desk as a table
;;   apart   slips that a person said are no table, so that it isn't asked again
;;
;; `notice` finds slips that lie together and say the same sorts of things, and works out the table that they would make. It counts and compares,
;; asks no service, and changes nothing. Every word of a slip is on its card: what fits no field goes into the notes.
(require racket/contract/base racket/list racket/match racket/string "../base/things.rkt" (only-in "../base/formula.rkt" date->days problem?) "model.rkt")
(provide
 slip-width
 (contract-out
  [struct piece ([label (or/c #f string?)] [type string?] [unit string?] [value any/c] [words string?])]
  [read-slip (-> string? (listof piece?))]
  [slips (-> things? (listof thing?))]
  [trays (-> things? (listof thing?))]
  ;; ---- noticing. A box is (list left top width height), and boxes answers one for a slip
  [struct col ([key any/c] [name string?] [type string?] [unit string?] [choices (listof string?)] [count exact-nonnegative-integer?])]
  [struct plan ([ids (listof id/c)] [heading (or/c #f id/c)] [name string?] [columns (listof col?)] [rows (listof hash?)])]
  [notice (->* (things?) ((-> thing? box/c)) (listof plan?))]
  [plan-for (->* (things? (listof id/c)) ((or/c #f id/c) (-> thing? box/c)) plan?)]
  [plan-why (-> plan? string?)]
  [plan-trouble (-> things? plan? (or/c #f string?))]
  ;; ---- changing
  [put-slip (->* (things? string?) ((or/c #f real?) (or/c #f real?)) (values things? id/c))]
  [set-slip (-> things? id/c string? things?)]
  [move-things (-> things? (listof id/c) real? real? things?)]
  [make-table (->* (things? plan?) (#:left real? #:top real?) (values things? id/c))]
  [leave-apart (-> things? plan? things?)]
  [lay-tray (-> things? id/c (values things? id/c))]
  [file-slip (-> things? id/c id/c (or/c things? string?))]
  [take-off (-> things? id/c real? real? (or/c (cons/c things? id/c) string?))]))

(define box/c (list/c real? real? real? real?))
(define slip-width 184)
(define (slips s) (store-things s 'slip))
(define (trays s) (store-things s 'tray))

;; ---- what a slip says -------------------------------------------------------------------------------

;; type: one of a field's: "text", "number", "date" or "yes-no". unit: what stands with a number, "" for nothing. words: as they are written
(struct piece (label type unit value words) #:transparent)

(define number-px "-?(?:[0-9]{1,3}(?:,[0-9]{3})+|[0-9]+)(?:[.][0-9]+)?")
(define money (pregexp (format "^([$€£]) ?(~a)$" number-px)))
(define amount (pregexp (format "^(~a)(?:( ?)((?:\\p{L}|[%°²³]){1,12}))?$" number-px)))
(define known-units '("cm" "mm" "m" "km" "ft" "in" "kg" "g" "lb" "l" "ml" "h" "min" "hours" "%" "days"))
(define at-end (pregexp (format "^(.*\\S)\\s+((?:[$€£] ?~a)|[0-9]{4}-[0-9]{2}-[0-9]{2}|(?:~a ?(?:~a)))$" number-px number-px (string-join known-units "|"))))
(define months '("jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec"))

(define (written-date w)
  (match (regexp-match #px"^([0-9]{1,2}) ([[:alpha:]]{3,9})[.]? ([0-9]{4})$" w)
    [(list _ d m y)
     (define at (index-where months (lambda (n) (string-prefix? (string-downcase m) n))))
     (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
     (and at (let ([iso (format "~a-~a-~a" y (two (add1 at)) (two (string->number d)))]) (and (date->days iso) iso)))]
    [_ (and (date->days w) w)]))
(define (plain t)                                       ; #f for what is no amount, such as 007 or the number of an account
  (define bare (string-replace t "," ""))
  (define n (string->number bare 10))
  (and n (<= (string-length bare) 15) (not (regexp-match? #px"^-?0[0-9]" bare)) (if (exact-integer? n) n (exact->inexact n))))
(define (read-words w label)
  (define (text) (piece label "text" "" w w))
  (cond
    [(written-date w) => (lambda (d) (piece label "date" "" d w))]
    [(member (string-downcase w) '("yes" "no")) (piece label "yes-no" "" (string-ci=? w "yes") w)]
    [(regexp-match money w) => (lambda (m) (define n (plain (third m))) (if n (piece label "number" (second m) n w) (text)))]
    [(regexp-match amount w)
     => (lambda (m)
          (define n (plain (second m)))
          (define unit (or (fourth m) ""))
          ;; 12 Elm is an address, and 3b is a name
          (if (and n (or (string=? "" unit) (member unit known-units) (and (string=? " " (third m)) (char-lower-case? (string-ref unit 0))))) (piece label "number" unit n w) (text)))]
    [else (text)]))
(define (read-line line)
  (match (regexp-match #px"^([^:]{1,40}?)\\s*:\\s+(\\S.*)$" line)
    [(list _ label value) (list (read-words value (string-trim label)))]
    [_
     (define parts (filter (lambda (p) (not (string=? "" p))) (map string-trim (regexp-split #px"[;|\t]|,\\s+|\\s+[-–—]\\s+" line))))
     (define (ends p) (match (regexp-match at-end p) [(list _ before end) (append (ends before) (list end))] [_ (list p)]))
     (if (ormap (lambda (p) (> (string-length p) 48)) parts) (list (piece #f "text" "" line line)) (map (lambda (p) (read-words p #f)) (append-map ends parts)))]))
(define (read-slip t) (append-map read-line (filter (lambda (l) (not (string=? "" l))) (map string-trim (string-split t "\n")))))

;; Each piece with the key of the column that it would stand in: its label, or else its type, its unit and how many of these came before it
(define (keyed pieces)
  (define-values (out _)
    (for/fold ([out '()] [seen (hash)]) ([p (in-list pieces)])
      (define base (if (piece-label p) (list 'label (string-foldcase (piece-label p))) (list (piece-type p) (piece-unit p))))
      (define n (add1 (hash-ref seen base 0)))
      (values (cons (cons (if (and (piece-label p) (= n 1)) base (append base (list n))) p) out) (hash-set seen base n))))
  (reverse out))
(define (label-key? k) (eq? 'label (car k)))
(define (text-key? k) (equal? "text" (car k)))
(define (slip-text t) (thing-field t 'text))

;; ---- what lies together -----------------------------------------------------------------------------

(define near 32)
(define level 10)
(define (usual-box t) (list (thing-field t 'left) (thing-field t 'top) slip-width (+ 16 (* 20 (max 1 (length (string-split (slip-text t) "\n")))))))
;; One lies on the other, right under it, or right beside it
(define (together? a b)
  (match-define (list ax ay aw ah) a)
  (match-define (list bx by bw bh) b)
  (define across (- (max ax bx) (min (+ ax aw) (+ bx bw))))        ; the room between them, less than 0 where they are over each other
  (define down (- (max ay by) (min (+ ay ah) (+ by bh))))
  (or (and (< across 0) (< down 0)) (and (<= (abs (- ax bx)) level) (<= down near)) (and (<= (abs (- ay by)) level) (<= across near))))
;; They say the same sorts of things: at least half of what either says, beside plain words, the other says too
(define (alike? a b)
  (define both (count (lambda (k) (member k b)) a))
  (and (> both 0) (>= (* 2 both) (- (+ (length a) (length b)) both))))

(define (notice s [boxes usual-box])
  (define all (slips s))
  (define box-of (for/hash ([t (in-list all)]) (values (thing-id t) (boxes t))))
  (define says (for/hash ([t (in-list all)]) (values (thing-id t) (filter (lambda (k) (not (text-key? k))) (map car (keyed (read-slip (slip-text t))))))))
  (define ids (map thing-id all))
  (define (by a) (hash-ref box-of a))
  (define (close? a b) (together? (by a) (by b)))
  (define beside (for/hash ([a (in-list ids)]) (values a (filter (lambda (b) (and (not (equal? a b)) (close? a b))) ids))))
  ;; also with one between them that says something else
  (define (reached a) (remove-duplicates (append* (hash-ref beside a) (map (lambda (b) (if (alike? (hash-ref says a) (hash-ref says b)) '() (hash-ref beside b))) (hash-ref beside a)))))
  (define groups
    (let loop ([left (filter (lambda (id) (pair? (hash-ref says id))) ids)] [out '()])
      (cond [(null? left) (reverse out)]
            [else (define-values (group rest)
                    (let grow ([edge (list (car left))] [in (list (car left))] [rest (cdr left)])
                      (if (null? edge) (values in rest)
                          (let-values ([(more rest) (let ([there (reached (car edge))] [say (hash-ref says (car edge))]) (partition (lambda (b) (and (member b there) (alike? say (hash-ref says b)))) rest))]) (grow (append (cdr edge) more) (append in more) rest)))))
                  (loop rest (if (>= (length group) 3) (cons group out) out))])))
  (define grouped (append* groups))
  (define alone (remove* grouped ids))
  (define (heading-of group)
    (define top (argmin (lambda (id) (second (by id))) group))
    (match-define (list tx ty _ _) (by top))
    (define (above? id)
      (match-define (list x y _ h) (by id))
      (and (<= (abs (- x tx)) 40) (< y ty) (<= (- ty (+ y h)) 48) (match (read-slip (slip-text (store-thing s id))) [(list (piece #f "text" _ _ w)) (<= (string-length w) 40)] [_ #f])))
    (define found (filter above? alone))
    (and (pair? found) (argmax (lambda (id) (second (by id))) found)))
  (define left-apart (map (lambda (t) (thing-field t 'ids '())) (store-things s 'apart)))
  (for/list ([group (in-list groups)] #:unless (for/or ([a (in-list left-apart)]) (< (count (lambda (id) (not (member id a))) group) 2)))
    (define heading (heading-of group))
    ;; one that says something else and lies in the middle of them was put there too
    (define odd (filter (lambda (id) (and (not (equal? id heading)) (>= (count (lambda (g) (close? id g)) group) 2))) alone))
    (plan-for s (append group odd) heading boxes)))

;; ---- the table that they would make -----------------------------------------------------------------

;; key: as `keyed` gives it, or 'notes. count: how many of the slips say it
(struct col (key name type unit choices count) #:transparent)
;; rows: for each slip, a hash of a column's key to its value
(struct plan (ids heading name columns rows) #:transparent)

(define (plan-for s given [heading #f] [boxes usual-box])
  (define (at id) (match-define (list x y _ _) (boxes (store-thing s id))) (cons y x))
  (define ids (sort given (lambda (a b) (match-define (cons ay ax) (at a)) (match-define (cons by bx) (at b)) (or (< ay by) (and (= ay by) (< ax bx))))))
  (define n (length ids))
  (define said (merge-labels (for/list ([id (in-list ids)]) (keyed (read-slip (slip-text (store-thing s id)))))))
  (define keys (remove-duplicates (map car (append* said))))
  (define (pieces-of k) (filter-map (lambda (r) (define p (assoc k r)) (and p (cdr p))) said))
  (define first-words '("text" "" 1))
  (define (kept? k) (or (equal? k first-words) (>= (length (pieces-of k)) (if (label-key? k) 2 (max 2 (/ n 2))))))
  (define-values (in out) (partition kept? keys))
  (define order (if (member first-words in) (cons first-words (remove first-words in)) in))
  (define-values (columns _names)
    (for/fold ([cs '()] [names '()] #:result (values (reverse cs) names)) ([k (in-list order)])
      (define ps (pieces-of k))
      (define one (first ps))
      (define same? (andmap (lambda (p) (and (equal? (piece-type p) (piece-type one)) (equal? (piece-unit p) (piece-unit one)))) ps))
      (define words (remove-duplicates (map piece-words ps)))
      (define type
        (cond [(and same? (not (equal? "text" (piece-type one)))) (piece-type one)]
              [(ormap (lambda (w) (> (string-length w) 48)) words) "long"]
              [(and (not (equal? k first-words)) (>= (length ps) 4) (<= 2 (length words) (/ (length ps) 2))) "choice"]
              [else "text"]))
      (define unit (if (equal? type "number") (piece-unit one) ""))
      (define name (free-name names (sound-name (cond [(piece-label one) => values] [else (usual-name k type unit)]))))
      (values (cons (col k name type unit (if (equal? type "choice") words '()) (length ps)) cs) (cons name names))))
  (define rest-key (and (pair? out) 'notes))
  (define rows
    (for/list ([r (in-list said)])
      (define row (for*/hash ([c (in-list columns)] [p (in-value (assoc (col-key c) r))] #:when p) (values (col-key c) (if (member (col-type c) '("text" "long" "choice")) (piece-words (cdr p)) (piece-value (cdr p))))))
      (define rest (for/list ([p (in-list r)] #:when (member (car p) out)) (as-written (cdr p))))
      (if (pair? rest) (hash-set row 'notes (string-join rest "\n")) row)))
  (define title (and heading (string-trim (string-trim (slip-text (store-thing s heading))) #px"[:\\s]+" #:left? #f)))
  (plan ids heading (free-name (map name-of (sorts s)) (if (and title (not (string=? "" title))) (sound-name (one-of title)) "Item"))
        (if rest-key (append columns (list (col 'notes (free-name (map col-name columns) "Notes") "long" "" '() (count (lambda (r) (hash-has-key? r 'notes)) rows)))) columns)
        rows))
(define (as-written p) (if (piece-label p) (format "~a: ~a" (piece-label p) (piece-words p)) (piece-words p)))
;; A date without a label is the due date where all others that have one call it that, and no slip has both
(define (merge-labels said)
  (define keys (remove-duplicates (map car (append* said))))
  (define (sorts-of k) (remove-duplicates (for*/list ([r (in-list said)] [p (in-list r)] #:when (equal? k (car p))) (list (piece-type (cdr p)) (piece-unit (cdr p))))))
  (define into
    (for*/hash ([k (in-list keys)] #:when (match k [(list (not "text") _ 1) #t] [_ #f]) #:unless (member (list (first k) (second k) 2) keys)
                [labels (in-value (filter (lambda (l) (and (label-key? l) (equal? (sorts-of l) (list (take k 2))))) keys))] #:when (= 1 (length labels))
                #:unless (for/or ([r (in-list said)]) (and (assoc k r) (assoc (first labels) r))))
      (values k (first labels))))
  (define called (for*/hash ([r (in-list said)] [p (in-list r)] #:when (piece-label (cdr p))) (values (car p) (piece-label (cdr p)))))
  (for/list ([r (in-list said)])
    (for/list ([p (in-list r)]) (define to (hash-ref into (car p) #f)) (if to (cons to (struct-copy piece (cdr p) [label (hash-ref called to)])) p))))

(define (usual-name k type unit)
  (cond [(equal? k '("text" "" 1)) "Name"]
        [(equal? type "date") "Date"]
        [(member unit '("$" "€" "£")) (format "Price in ~a" unit)]
        [(member unit '("cm" "mm" "m" "km" "ft" "in")) (format "Size in ~a" unit)]
        [(member unit '("kg" "g" "lb")) (format "Weight in ~a" unit)]
        [(member unit '("h" "hours")) "Hours"]
        [(equal? unit "min") "Minutes"] [(equal? unit "%") "Percent"]
        [(equal? type "number") (if (string=? "" unit) "Number" (string-titlecase unit))]
        [(equal? type "yes-no") "Yes"]
        [else "Detail"]))
(define (sound-name n)
  (define words (string-normalize-spaces (regexp-replace* #px"[]\\[\"\n]" n " ")))
  (cond [(string=? "" words) "Field"] [(member (string-downcase words) '("today" "empty" "this card" "newline")) (string-append "The " (string-downcase words))] [else words]))
(define (free-name taken name) (let loop ([n 2] [now name]) (if (member now taken string-ci=?) (loop (add1 n) (format "~a ~a" name n)) now)))
;; Boards are cards of the kind Board
(define (one-of n)
  (cond [(regexp-match? #px"[^aeiou]ies$" n) (string-append (substring n 0 (- (string-length n) 3)) "y")] [(regexp-match? #px"[^su]s$" n) (substring n 0 (sub1 (string-length n)))] [else n]))

;; Why these, in words
(define (plan-why p)
  (define n (length (plan-ids p)))
  (define told (filter (lambda (c) (not (member (col-key c) '(notes ("text" "" 1))))) (plan-columns p)))
  (define (what c)
    (define k (col-key c))
    (cond [(label-key? k) (format "“~a”" (col-name c))]
          [else (case (col-type c)
                  [("date") "a date"] [("yes-no") "a yes or no"]
                  [("number") (cond [(member (col-unit c) '("$" "€" "£")) (format "a price in ~a" (col-unit c))] [(string=? "" (col-unit c)) "a number"] [else (format "a number of ~a" (col-unit c))])]
                  [else "a detail"])]))
  (define-values (all some) (partition (lambda (c) (= n (col-count c))) told))
  (string-join
   (append (if (pair? all) (list (format "All ~a have ~a." n (and-list (map what all)))) '())
           (for/list ([cs (in-list (group-by col-count some))]) (format "~a of ~a have ~a." (col-count (car cs)) n (and-list (map what cs))))
           (if (and (null? all) (null? some)) (list "They have nothing in common but their words.") '()))
   " "))
(define (and-list l) (match l [(list a) a] [(list a ... z) (format "~a and ~a" (string-join a ", ") z)]))

;; Why it can't be made with these names
(define (plan-trouble s p)
  (define names (map col-name (plan-columns p)))
  (cond [(for/or ([id (in-list (plan-ids p))]) (not (store-thing s id))) "One of these slips is gone."]
        [(null? names) "There is nothing written on them."]
        [(name-trouble s (thing "new" 'sort (hasheq 'name "")) (plan-name p)) => (lambda (w) (format "The name of the table: ~a." w))]
        [(check-duplicates names string-ci=?) => (lambda (n) (format "Two columns are called ~a." n))]
        [else (for/or ([n (in-list names)]) (define w (name-trouble s (thing "new" 'part (hasheq 'what "field" 'on "new")) n)) (and w (format "The column ~a: ~a." n w)))]))

;; ---- changing ---------------------------------------------------------------------------------------

(define (whole v) (max 0 (inexact->exact (round v))))
;; Without a place, the first free one. These are never under or beside each other in a line, since only a person's hand says what belongs together.
(define (put-slip s t [x #f] [y #f])
  (define taken (append (map usual-box (slips s)) (for/list ([t (in-list (trays s))]) (list (thing-field t 'left) (thing-field t 'top) 420 (+ 72 (* 24 (min 12 (length (cards-of s (thing-field t 'sort))))))))))
  (define (free? x y) (for/and ([b (in-list taken)]) (match-define (list bx by bw bh) b) (and (not (together? b (list x y slip-width 56))) (or (<= (+ x slip-width 16) bx) (<= (+ bx bw 16) x) (<= (+ y 56 8) by) (<= (+ by bh 8) y)))))
  (match-define (cons left top)
    (if x (cons x y)
        (or (for*/first ([r (in-range 60)] [c (in-range 4)] [at (in-value (cons (+ 24 (* c 236) (vector-ref #(0 28 12) (modulo (+ r c) 3))) (+ 24 (* r 92) (vector-ref #(0 22 8 30) c))))] #:when (free? (car at) (cdr at))) at)
            (cons 24 24))))
  (add-thing s 'slip (hasheq 'text t 'left (whole left) 'top (whole top))))
(define (set-slip s id t) (set-field s id 'text t))
(define (move-things s ids dx dy)
  (define there (filter values (map (lambda (id) (store-thing s id)) ids)))
  (define (least k d) (for/fold ([d d]) ([t (in-list there)]) (max d (- (thing-field t k)))))        ; together, so that none is moved against the others
  (define-values (x y) (values (least 'left dx) (least 'top dy)))
  (for/fold ([s s]) ([t (in-list there)]) (set-field (set-field s (thing-id t) 'left (whole (+ x (thing-field t 'left)))) (thing-id t) 'top (whole (+ y (thing-field t 'top))))))

;; What a field takes from later slips, kept with it: its type, its unit and its place among those
(define (reads-of c) (match (col-key c) [(list (? string? t) u n) (format "~a:~a:~a" t u n)] [_ (if (member (col-type c) '("number" "date")) (format "~a:~a:1" (col-type c) (col-unit c)) "")]))
(define (make-table s p #:left [left #f] #:top [top #f])
  (define firsts (map (lambda (id) (store-thing s id)) (plan-ids p)))
  (define-values (s1 sort) (add-kind s (string-trim (plan-name p))))
  (define-values (s2 fields)
    (for/fold ([s s1] [fields (hash)]) ([c (in-list (plan-columns p))])
      (define-values (s* id) (add-field s sort (string-trim (col-name c)) (col-type c) #:choices (col-choices c) #:reads (reads-of c)))
      (values s* (hash-set fields (col-key c) (store-thing s* id)))))
  (define s3
    (for/fold ([s s2]) ([row (in-list (plan-rows p))])
      (define-values (s* card) (add-card s sort))
      (for/fold ([s s*]) ([(k v) (in-hash row)]) (set-value s card (hash-ref fields k) v))))
  (define s4 (for/fold ([s s3]) ([id (in-list (append (if (plan-heading p) (list (plan-heading p)) '()) (plan-ids p)))]) (remove-thing s id)))
  (define (least k) (apply min (map (lambda (t) (thing-field t k)) firsts)))
  (add-thing s4 'tray (hasheq 'sort sort 'left (whole (or left (least 'left))) 'top (whole (or top (least 'top))))))
(define (leave-apart s p) (define-values (s* _) (add-thing s 'apart (hasheq 'ids (plan-ids p)))) s*)
;; A kind of card that is there already, on the desk
(define (lay-tray s sort)
  (define low (for/fold ([m 24]) ([t (in-list (slips s))]) (match-define (list _ y _ h) (usual-box t)) (max m (+ y h 32))))
  (define lower (for/fold ([m low]) ([t (in-list (trays s))]) (max m (+ (thing-field t 'top) 104 (* 24 (min 12 (length (cards-of s (thing-field t 'sort)))))))))
  (add-thing s 'tray (hasheq 'sort sort 'left 24 'top lower)))

(define (field-reads f) (match (string-split (thing-field f 'reads "") ":" #:trim? #f) [(list t u n) (list t u (string->number n))] [_ #f]))
;; A slip that is dropped on a table is a card of it. Answers why not when a word of it would have no place there.
(define (file-slip s id tray)
  (define t (store-thing s tray))
  (define sort (and t (store-thing s (thing-field t 'sort))))
  (define fields (if sort (filter (lambda (f) (not (equal? "formula" (part-type f)))) (reading-order (fields-of s (thing-id sort)))) '()))
  (define notes (findf (lambda (f) (equal? "long" (part-type f))) fields))
  (define pieces (keyed (read-slip (slip-text (store-thing s id)))))
  (define (unit-of f) (match (field-reads f) [(list _ u _) u] [_ ""]))
  (define (fits? f p) (or (member (part-type f) '("text" "long" "choice")) (and (equal? (part-type f) (piece-type p)) (member (piece-unit p) (list "" (unit-of f))))))
  (define (place-of k p free)
    (define (only l) (and (pair? l) (null? (cdr l)) (car l)))
    (cond [(piece-label p) (findf (lambda (f) (and (string-ci=? (piece-label p) (name-of f)) (fits? f p))) free)]
          [(findf (lambda (f) (equal? k (field-reads f))) free) => values]
          [(text-key? k) (and (= 1 (third k)) (let ([f (findf (lambda (f) (member (part-type f) '("text" "choice"))) fields)]) (and (member f free) f)))]
          [else (only (filter (lambda (f) (and (equal? (piece-type p) (part-type f)) (fits? f p))) free))]))
  (cond
    [(not sort) "This table is gone."]
    [(null? pieces) "Nothing is written on it."]
    [else
     (define-values (placed rest _free)
       (for/fold ([placed '()] [rest '()] [free (remove notes fields)] #:result (values (reverse placed) (reverse rest) free)) ([kp (in-list pieces)])
         (define f (or (place-of (car kp) (cdr kp) free) (and notes (piece-label (cdr kp)) (string-ci=? (piece-label (cdr kp)) (name-of notes)) 'notes)))
         (cond [(eq? f 'notes) (values placed (cons (piece-words (cdr kp)) rest) free)]
               [f (values (cons (cons f (cdr kp)) placed) rest (remove f free))]
               [else (values placed (cons (as-written (cdr kp)) rest) free)])))
     (cond
       [(and (pair? rest) (not notes)) (format "~a has no field for “~a”. Give it one that holds several lines, or a field for this." (name-of sort) (first rest))]
       [else
        (define-values (s1 card) (add-card s (thing-id sort)))
        (define s2
          (for/fold ([s s1]) ([fp (in-list placed)])
            (match-define (cons f p) fp)
            (define words (piece-words p))
            (define choices (thing-field f 'choices '()))
            (cond [(member (part-type f) '("text" "long")) (set-value s card f words)]
                  [(equal? "choice" (part-type f))
                   (define known (findf (lambda (c) (string-ci=? c words)) choices))
                   (set-value (if known s (set-part s (thing-id f) 'choices (append choices (list words)))) card f (or known words))]
                  [else (set-value s card f (piece-value p))])))
        (remove-thing (if (pair? rest) (set-value s2 card notes (string-join rest "\n")) s2) id)])]))

;; The other way: a row that is taken off its table is a slip again, which finds its fields when it is dropped back
(define (take-off s card x y)
  (define c (store-thing s card))
  (define own (and c (filter (lambda (p) (equal? card (thing-field p 'on))) (parts-of s card))))
  (cond
    [(not c) "This card is gone."]
    [(pair? own) (format "~a has something drawn on it, which a slip can't hold." (card-title s card))]
    [else
     (define-values (lines _)
       (for/fold ([out '()] [first? #t] #:result (values (reverse out) first?)) ([f (in-list (reading-order (fields-of s card)))])
         (define v (stored c f))
         (define words (cond [(equal? "formula" (part-type f)) ""] [(boolean? v) (if v "yes" "")] [else (string-trim (regexp-replace* #px"\\s*\n\\s*" (format "~a" v) "; "))]))
         (cond [(string=? "" words) (values out first?)]
               [(and first? (match (read-slip words) [(list (piece #f "text" _ _ _)) #t] [_ #f])) (values (cons words out) #f)]
               [else (values (cons (format "~a: ~a" (name-of f) words) out) #f)])))
     (if (null? lines) "Nothing is written on it." (let-values ([(s* id) (put-slip (remove-card s card) (string-join lines "\n") x y)]) (cons s* id)))]))
