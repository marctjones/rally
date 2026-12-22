#lang racket/base
;; Layer 2 of the text engine (docs/TEXT-ENGINE-DESIGN.md §4.2): a change set says, for the whole
;; document, which ranges are kept and which are replaced with what text. It can be applied to a
;; text, inverted against the text it was applied to, composed with the next one, and used to map a
;; position, with a side.
;;
;; Encoding (recorded in §4.2): a vector of sections over the old document, in order. A section is
;; either a kept run (a positive integer, its length) or a replacement (`rep`: how many old characters
;; it deletes and the string it inserts). The form is canonical: no empty section, no two kept runs
;; side by side and no two replacements side by side (they merge), so two change sets that keep the
;; same characters and insert the same text are equal?.
;;
;; A replacement does not say where its new text stands among the characters it deletes. By default that is before
;; them. Undo needs it exactly: an insertion that is undone and redone has to come back on its own side of what
;; someone else deleted beside it. So the operations keep the order too, as `placed`, where it is not the default;
;; it is no part of equal?, and nothing but these operations can tell.
;;
;; Mapping a position: a position before a replacement stays, one after it moves by the difference,
;; and one at either edge of a replacement or inside it goes to the start of the new text ('before)
;; or its end ('after). That is a deletion followed by an insertion at the same place. A pure insertion keeps a 'before position before it and moves an 'after one
;; past it: Emacs's marker insertion type.
;;
;; Composition is exact for the text (applying a then b is applying their composition), and so for
;; undo. For mapping it is exact only off the composition's replaced ranges: the canonical form
;; merges replacements that touch, so a composition loses the boundary between a's replacement and
;; b's where they meet, and a position at or inside the merged range goes to its start or end
;; (§4.2 has the example, and the trade: separate touching sections would narrow this, at the cost
;; of equal? change sets). So anything that lives through edits (markers, selections, properties,
;; decorations) is mapped through each change in turn, and composition is used for text and undo.
(require racket/list "rope.rkt" "change.rkt")
(provide changes? changes changes-single changes-empty
         changes-between changes-length changes-new-length changes-empty?
         changes-apply changes-invert changes-compose changes-compose* changes-compose-undo changes-rebase
         changes-map-pos changes-touches? changes-replacements changes-sections
         prop:mapped (struct-out rep))

;; What a struct that change sets carry along (markers.rkt's selection) says of itself: how, given it and one.
(define-values (prop:mapped mapped? mapped-ref) (make-struct-type-property 'mapped-by-changes))

(struct rep (del ins ilen) #:transparent)
(struct changes (secs len new-len placed)
  #:methods gen:equal+hash
  [(define (equal-proc a b rec) (rec (changes-secs a) (changes-secs b)))
   (define (hash-proc a rec) (rec (changes-secs a)))
   (define (hash2-proc a rec) (rec (changes-secs a)))]
  #:constructor-name make-changes
  #:omit-define-syntaxes
  #:property prop:custom-write
  (lambda (c port mode)
    (fprintf port "#<changes ~a->~a ~a>" (changes-len c) (changes-new-len c)
             (for/list ([s (in-vector (changes-secs c))])
               (if (rep? s) (list (rep-del s) (rep-ins s)) s))))
  ;; a text's kind of change, for undo (change.rkt)
  #:methods gen:change
  [(define (change-apply c t) (values (changes-apply c t) (changes-invert c t)))
   (define (change-rebase a b [back #f]) (if (changes? b) (changes-rebase a b) (values #f #f)))
   (define (change-compose a b [undone #f])
     (and (changes? b) (if undone (changes-compose-undo a b undone) (changes-compose a b))))
   (define (change-empty? c) (changes-empty? c))
   (define (change-map-selection c sel) (if (mapped? sel) ((mapped-ref sel) sel c) sel))])

(define (changes-length c) (changes-len c))
(define (changes-new-length c) (changes-new-len c))
(define (changes-empty? c) (for/and ([s (in-vector (changes-secs c))]) (not (rep? s))))

;; ---- building, with the canonical merging ---------------------------------------------------------

;; A builder is a list of sections, newest first. A string port for the replacement being built
;; would be quicker for long compositions; lists of strings are enough here.
(define (add-keep acc n)
  (cond [(zero? n) acc]
        [(and (pair? acc) (exact-integer? (car acc))) (cons (+ n (car acc)) (cdr acc))]
        [else (cons n acc)]))
(define (add-rep acc del ins)
  (cond [(and (zero? del) (string=? ins "")) acc]
        [(and (pair? acc) (rep? (car acc)))
         (define r (car acc))
         (cons (rep (+ del (rep-del r)) (string-append (rep-ins r) ins) (+ (rep-ilen r) (string-length ins))) (cdr acc))]
        [else (cons (rep del ins (string-length ins)) acc)]))
(define (finish acc [placed #f])
  (define v (list->vector (reverse acc)))
  (make-changes v
                (for/sum ([s (in-vector v)]) (if (rep? s) (rep-del s) s))
                (for/sum ([s (in-vector v)]) (if (rep? s) (rep-ilen s) s))
                placed))

;; ---- parts: the sections with each replacement's insertions and deletions in their order --------------

;; A part is a kept run (its length), an insertion (a string) or a deletion (del, its length). Parts are built newest
;; first; only two of one sort that touch merge.
;; A trace (its text) takes no room on either side. It marks where characters were that neither document has, while an
;; undo is worked out (changes-compose-undo): a step still to be passed may have put them back, and only the trace
;; says on which side of its neighbours. Nothing else looks at one.
(struct del (length) #:transparent)
(struct trace (text) #:transparent)
(define (put-trace acc str)
  (cond [(string=? str "") acc] [(and (pair? acc) (trace? (car acc))) (cons (trace (string-append (trace-text (car acc)) str)) (cdr acc))]
        [else (cons (trace str) acc)]))
(define (put-keep acc n)
  (cond [(zero? n) acc] [(and (pair? acc) (exact-integer? (car acc))) (cons (+ n (car acc)) (cdr acc))] [else (cons n acc)]))
(define (put-ins acc str)
  (cond [(string=? str "") acc] [(and (pair? acc) (string? (car acc))) (cons (string-append (car acc) str) (cdr acc))] [else (cons str acc)]))
(define (put-del acc n)
  (cond [(zero? n) acc] [(and (pair? acc) (del? (car acc))) (cons (del (+ n (del-length (car acc)))) (cdr acc))] [else (cons (del n) acc)]))

(define (parts/traces c) (or (changes-placed c) (default-parts (in-vector (changes-secs c)))))
(define (parts c)
  (define all (parts/traces c))
  (if (ormap trace? all) (reverse (for/fold ([acc '()]) ([p (in-list all)]) (put-part acc p))) all))
(define (put-part acc p)      ; but a trace
  (cond [(string? p) (put-ins acc p)] [(del? p) (put-del acc (del-length p))] [(trace? p) acc] [else (put-keep acc p)]))
(define (default-parts secs)
  (for/fold ([acc '()] #:result (reverse acc)) ([s secs])
    (if (rep? s) (put-del (put-ins acc (rep-ins s)) (rep-del s)) (put-keep acc s))))
(define (finish-parts acc)
  (define placed (reverse acc))
  (define secs (for/fold ([acc '()]) ([p (in-list placed)])
                 (cond [(string? p) (add-rep acc 0 p)] [(del? p) (add-rep acc (del-length p) "")] [(trace? p) acc] [else (add-keep acc p)])))
  (finish secs (if (equal? placed (default-parts (in-list (reverse secs)))) #f placed)))
;; How much of the document it is for, and of the one it gives, a part takes up.
(define (before-length p) (cond [(or (string? p) (trace? p)) 0] [(del? p) (del-length p)] [else p]))
(define (after-length p) (cond [(string? p) (string-length p)] [(or (del? p) (trace? p)) 0] [else p]))

(define (changes-empty len)
  (unless (exact-nonnegative-integer? len) (raise-argument-error 'changes-empty "exact-nonnegative-integer?" len))
  (finish (add-keep '() len)))

;; specs: a list of (list from to string) in the document's coordinates, in any order, none
;; overlapping another (two may touch; several insertions at one place keep their order, and come before
;; a replacement that starts there).
(define (changes len specs)
  (unless (exact-nonnegative-integer? len) (raise-argument-error 'changes "exact-nonnegative-integer?" len))
  (for ([s (in-list specs)])
    (unless (and (list? s) (= (length s) 3) (exact-nonnegative-integer? (car s))
                 (exact-nonnegative-integer? (cadr s)) (string? (caddr s)))
      (raise-argument-error 'changes "a list of (list from to string)" specs)))
  (define sorted
    (sort specs (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cadr a) (cadr b)))))))
  (let loop ([specs sorted] [at 0] [acc '()])
    (cond
      [(null? specs) (when (> at len) (bad len sorted)) (finish (add-keep acc (- len at)))]
      [else
       (define-values (from to ins) (apply values (car specs)))
       (unless (and (<= at from) (<= from to) (<= to len)) (bad len sorted))
       (loop (cdr specs) to (add-rep (add-keep acc (- from at)) (- to from) ins))])))
(define (bad len specs)
  (raise-arguments-error 'changes "the ranges overlap or are not inside the document" "length" len "ranges" specs))

(define (changes-single len from to ins) (changes len (list (list from to ins))))

;; One replacement that makes the text new of the text old, as small as it can be, for a client that has only the two:
;; a second view of a text that someone else edited. Several edits at once are covered by one.
(define (changes-between old new)
  (define-values (start end) (text-shared-ends old new))
  (define a (text-ref-string old start (- (text-length old) end)))
  (define b (text-ref-string new start (- (text-length new) end)))
  (define room (min (string-length a) (string-length b)))
  (define p (let loop ([i 0]) (if (and (< i room) (char=? (string-ref a i) (string-ref b i))) (loop (add1 i)) i)))
  (define s (let loop ([i 0])
              (if (and (< i (- room p)) (char=? (string-ref a (- (string-length a) i 1)) (string-ref b (- (string-length b) i 1)))) (loop (add1 i)) i)))
  (changes-single (text-length old) (+ start p) (+ start (- (string-length a) s)) (substring b p (- (string-length b) s))))

;; The replacements, as (list from to string) in the old document's coordinates.
(define (changes-replacements c)
  (let loop ([i 0] [at 0] [acc '()])
    (cond
      [(= i (vector-length (changes-secs c))) (reverse acc)]
      [else
       (define s (vector-ref (changes-secs c) i))
       (if (rep? s)
           (loop (add1 i) (+ at (rep-del s)) (cons (list at (+ at (rep-del s)) (rep-ins s)) acc))
           (loop (add1 i) (+ at s) acc))])))

(define (changes-sections c) (vector->list (changes-secs c)))
(define changes-sections-vec changes-secs)

;; ---- apply and invert -----------------------------------------------------------------------------

(define (check-len who c t)
  (unless (= (changes-len c) (text-length t))
    (raise-arguments-error who "the change set is for a document of another length"
                           "change set" (changes-len c) "text" (text-length t))))

;; Replacements are applied from the last to the first, so each one's offsets are still those of
;; the old document.
(define (changes-apply c t)
  (check-len 'changes-apply c t)
  (for/fold ([t t]) ([r (in-list (reverse (changes-replacements c)))])
    (text-replace t (car r) (cadr r) (caddr r))))

;; The change set that undoes c, given the text c was applied to.
(define (changes-invert c t)
  (check-len 'changes-invert c t)
  (finish-parts
   (for/fold ([acc '()] [at 0] #:result acc) ([p (in-list (parts c))])
     (values (cond [(string? p) (put-del acc (string-length p))]
                   [(del? p) (put-ins acc (text-ref-string t at (+ at (del-length p))))]
                   [else (put-keep acc p)])
             (+ at (before-length p))))))

;; ---- compose --------------------------------------------------------------------------------------

;; a, then b (b is for the document a gives). Walks a's output against b's input: a character a
;; keeps and b keeps is kept; one a keeps and b deletes is deleted; one a inserts and b keeps is
;; inserted; one a inserts and b deletes never appears. a's deletions and b's insertions are added
;; where they fall, at one place a's deletions first: what is typed there later comes after what was deleted.
(define (changes-compose a b)
  (check-compose a b)
  (finish-parts (compose-parts (parts a) (parts b) #f)))
(define (check-compose a b)
  (unless (= (changes-new-len a) (changes-len b))
    (raise-arguments-error 'changes-compose "the second change set is not for the document the first gives"
                           "first gives" (changes-new-len a) "second is for" (changes-len b))))
;; undo?: b, and its traces, come first at one place, and what a inserts and b deletes leaves a trace.
(define (compose-parts as bs undo?)
  (define (less p n) (if (string? p) (substring p n) (if (del? p) (del (- (del-length p) n)) (- p n))))
  (define (rest-of l n size) (if (= n size) (cdr l) (cons (less (car l) n) (cdr l))))
  (let loop ([as as] [bs bs] [acc '()])
    (define a (and (pair? as) (car as)))
    (define b (and (pair? bs) (car bs)))
    (cond
      [(trace? b) (loop as (cdr bs) (put-trace acc (trace-text b)))]
      [(and undo? (string? b)) (loop as (cdr bs) (put-ins acc b))]
      [(del? a) (loop (cdr as) bs (put-del acc (del-length a)))]
      [(string? b) (loop as (cdr bs) (put-ins acc b))]
      [(not a) acc]
      [else
       (define-values (asize bsize) (values (after-length a) (before-length b)))
       (define n (min asize bsize))
       (loop (rest-of as n asize) (rest-of bs n bsize)
             (cond [(and (string? a) (del? b)) (if undo? (put-trace acc (substring a 0 n)) acc)]
                   [(string? a) (put-ins acc (substring a 0 n))]
                   [(del? b) (put-del acc n)]
                   [else (put-keep acc n)]))])))

;; undo, then b, where undo takes back `undone`. As the text goes this is changes-compose. It differs in what it says
;; stays: what undo deletes, undone had put in, so where b puts the same characters in again at that place they are
;; kept, and a change made inside them since keeps its place. And what b puts in was there before undone put anything
;; beside it, so at one place it comes first.
(define (changes-compose-undo undo b undone)
  (check-compose undo b)
  (define-values (known _at)     ; (cons start string), what undone put in, in the document it gave
    (for/fold ([known '()] [at 0] #:result (values (reverse known) at)) ([p (in-list (parts undone))])
      (values (if (string? p) (cons (cons at p) known) known) (+ at (after-length p)))))
  ;; waiting: the insertions and traces, newest first, since the last part that is neither
  (let loop ([ps (reverse (compose-parts (parts undo) (parts/traces b) #t))] [at 0] [known known] [waiting '()] [acc '()])
    (define ahead (dropf known (lambda (k) (<= (+ (car k) (string-length (cdr k))) at))))
    (define p (and (pair? ps) (car ps)))
    (cond
      [(not p) (finish-parts (append waiting acc))]
      [(or (string? p) (trace? p)) (loop (cdr ps) at ahead (cons p waiting) acc)]
      [else
       (define end (+ at (before-length p)))
       (loop (cdr ps) end ahead '()
             (if (and (del? p) (pair? waiting) (pair? ahead) (< (caar ahead) end))
                 (keep-same acc (known-text ahead at end) (reverse waiting))
                 (put-part (append waiting acc) p)))])))

;; The characters of [from, to), #f for one that is not known.
(define (known-text known from to)
  (define v (make-vector (- to from) #f))
  (for ([k (in-list known)] #:break (>= (car k) to))
    (for ([i (in-range (max from (car k)) (min to (+ (car k) (string-length (cdr k)))))])
      (vector-set! v (- i from) (string-ref (cdr k) (- i (car k))))))
  v)

;; Deleting the characters old where the insertions and traces new stand before them: each old character that new
;; still has further on is that one. An inserted one is kept, one with a trace is deleted at its place.
(define (keep-same acc old new)
  (define text (apply string-append (map (lambda (p) (if (trace? p) (trace-text p) p)) new)))
  (define traced (for/fold ([l '()] [at 0] #:result (reverse l)) ([p (in-list new)])   ; (cons from to) of each trace
                   (define end (+ at (string-length (if (trace? p) (trace-text p) p))))
                   (values (if (trace? p) (cons (cons at end) l) l) end)))
  (define places (make-hasheqv))       ; a character -> where it is in text, those already passed left out
  (for ([k (in-range (sub1 (string-length text)) -1 -1)]) (hash-update! places (string-ref text k) (lambda (l) (cons k l)) '()))
  (define (find ch from)
    (define l (dropf (hash-ref places ch '()) (lambda (k) (< k from))))
    (hash-set! places ch l)
    (and (pair? l) (car l)))
  (define (traced? k) (for/or ([t (in-list traced)]) (and (<= (car t) k) (< k (cdr t)))))
  ;; [from, to) of text, as the insertions and traces it is
  (define (put-new acc from to)
    (define-values (acc* at)
      (for/fold ([acc acc] [at from]) ([t (in-list traced)] #:when (and (< at (cdr t)) (< (car t) to)))
        (define-values (start end) (values (max at (car t)) (min to (cdr t))))
        (values (put-trace (put-ins acc (substring text at start)) (substring text start end)) end)))
    (put-ins acc* (substring text at to)))
  ;; gone: characters of old to delete, once what new has before the next one it knows is in
  (for/fold ([acc acc] [j 0] [gone 0] #:result (put-del (put-new acc j (string-length text)) gone)) ([ch (in-vector old)])
    (define k (find ch j))
    (cond
      [k (define here (put-del (put-new acc j k) gone))
         (values (if (traced? k) (put-del here 1) (put-keep here 1)) (add1 k) 0)]
      [else (values acc j (add1 gone))])))

(define (changes-compose* len cs) (for/fold ([acc (changes-empty len)]) ([c (in-list cs)]) (changes-compose acc c)))

;; ---- rebase ---------------------------------------------------------------------------------------

;; a and b are two changes of one document. a as a change of the document b gives, and b as a change of the
;; document a gives: b then a* and a then b* give the same text. What both delete is deleted once, what either
;; inserts is kept, also inside what the other deletes, and of two insertions at one place a's comes first.
;; Walks the document both start from, by the characters each keeps or deletes.
(define (changes-rebase a b)
  (unless (= (changes-len a) (changes-len b))
    (raise-arguments-error 'changes-rebase "the change sets are for documents of different lengths"
                           "first" (changes-len a) "second" (changes-len b)))
  (define (less l n)     ; l without the first n characters of its first part
    (define left (- (before-length (car l)) n))
    (cond [(zero? left) (cdr l)] [(del? (car l)) (cons (del left) (cdr l))] [else (cons left (cdr l))]))
  (let loop ([as (parts/traces a)] [bs (parts b)] [a* '()] [b* '()])
    (cond
      [(and (pair? as) (trace? (car as))) (loop (cdr as) bs (put-trace a* (trace-text (car as))) b*)]
      [(and (pair? as) (string? (car as)))
       (loop (cdr as) bs (put-ins a* (car as)) (put-keep b* (string-length (car as))))]
      [(and (pair? bs) (string? (car bs)))
       (loop as (cdr bs) (put-keep a* (string-length (car bs))) (put-ins b* (car bs)))]
      [(null? as) (values (finish-parts a*) (finish-parts b*))]
      [else
       (define n (min (before-length (car as)) (before-length (car bs))))
       (define a-del? (del? (car as))) (define b-del? (del? (car bs)))
       (loop (less as n) (less bs n)
             (cond [b-del? a*] [a-del? (put-del a* n)] [else (put-keep a* n)])
             (cond [a-del? b*] [b-del? (put-del b* n)] [else (put-keep b* n)]))])))

;; ---- mapping --------------------------------------------------------------------------------------

;; Where pos (in the old document) is in the new one.
(define (changes-map-pos c pos #:side [side 'before])
  (unless (and (exact-nonnegative-integer? pos) (<= pos (changes-len c)))
    (raise-arguments-error 'changes-map-pos "the position is not inside the document" "position" pos
                           "length" (changes-len c)))
  (unless (memq side '(before after)) (raise-argument-error 'changes-map-pos "(or/c 'before 'after)" side))
  (define v (changes-sections-vec c))
  (define before? (eq? side 'before))
  (let loop ([i 0] [o 0] [n 0])
    (cond
      [(= i (vector-length v)) n]
      [else
       (define s (vector-ref v i))
       (cond
         [(rep? s)
          (define end (+ o (rep-del s)))
          (cond [(and before? (<= pos end)) n]
                [(and (not before?) (< pos end)) (+ n (rep-ilen s))]
                [else (loop (add1 i) end (+ n (rep-ilen s)))])]
         [else
          (define end (+ o s))
          (if (if before? (<= pos end) (< pos end)) (+ n (- pos o)) (loop (add1 i) end (+ n s)))])])))

;; Whether pos is inside, or at an edge of, a range c replaces.
(define (changes-touches? c pos)
  (for/or ([r (in-list (changes-replacements c))]) (<= (car r) pos (cadr r))))
