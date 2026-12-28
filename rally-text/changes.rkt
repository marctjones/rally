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
(require racket/list (only-in racket/vector vector-append vector-copy) "rope.rkt" "change.rkt")
(provide changes? changes changes-single changes-empty
         changes-between changes-alike? changes-length changes-new-length changes-empty?
         changes-apply changes-invert changes-compose changes-compose* changes-compose-undo changes-rebase changes/any changes-invert/slice
         changes-map-pos changes-replaced-from? changes-replaced-to? changes-touches? changes-depend? changes-replacements changes-sections
         changes-plain changes-ranges changes-same-shape? text-string-max     ; for this package
         prop:mapped (struct-out rep))

;; What a struct that change sets carry along (markers.rkt's selection) says of itself: how, given it and one.
(define-values (prop:mapped mapped? mapped-ref) (make-struct-type-property 'mapped-by-changes))

(struct rep (del ins ilen) #:transparent)
;; ends: where each section ends in the old document and in the new, two vectors, once a position was asked for
;; (section-ends); no part of equal? either.
(struct changes (secs len new-len placed [ends #:mutable])
  #:methods gen:equal+hash
  [(define (equal-proc a b rec)
     (and (changes-same-shape? a b)
          (for/and ([x (in-vector (changes-secs a))] [y (in-vector (changes-secs b))] #:when (rep? x))
            (rec (as-string (rep-ins x)) (as-string (rep-ins y))))))
   (define (hash-proc a rec) (rec (changes-sections a)))
   (define (hash2-proc a rec) (rec (changes-sections a)))]
  #:constructor-name make-changes
  #:omit-define-syntaxes
  #:property prop:custom-write
  (lambda (c port mode)
    (fprintf port "#<changes ~a->~a ~a>" (changes-len c) (changes-new-len c)
             (for/list ([s (in-list (changes-sections c))])
               (if (rep? s) (list (rep-del s) (rep-ins s)) s))))
  #:property prop:named-as (lambda (c original) (changes-plain original))
  ;; a text's kind of change, for undo (change.rkt)
  #:methods gen:change
  [(define (change-apply c t) (values (changes-apply c t) (changes-invert c t)))
   (define (change-rebase a b [back #f]) (if (changes? b) (changes-rebase a b) (values #f #f)))
   (define (change-compose a b [undone #f])
     (and (changes? b) (if undone (changes-compose-undo a b undone) (changes-compose a b))))
   (define (change-depends? c back) (and (changes? back) (changes-depend? c back)))
   (define (change-joins? a b) (and (changes? b) (changes-alike? a b)))
   (define (change-empty? c) (changes-empty? c))
   (define (change-map-selection c sel) (if (mapped? sel) ((mapped-ref sel) sel c) sel))])

(define (changes-length c) (changes-len c))
(define (changes-new-length c) (changes-new-len c))
;; Whether both only insert or both only delete. Then their composition maps a position as the two do.
(define (changes-alike? a b)
  (define (only? c none?) (for/and ([s (in-vector (changes-secs c))]) (or (not (rep? s)) (none? s))))
  (for/or ([none? (in-list (list (lambda (s) (zero? (rep-del s))) (lambda (s) (zero? (rep-ilen s)))))])
    (and (only? a none?) (only? b none?))))
(define (changes-empty? c) (for/and ([s (in-vector (changes-secs c))]) (not (rep? s))))

;; ---- building, with the canonical merging ---------------------------------------------------------

;; The new text of a replacement is a string. For a list (data-changes.rkt) it is a vector of items, each of which is to
;; the list what a character is to a text; nothing below but these few tells them apart. "" is no items either.
;;
;; A string that would grow past text-string-max is kept as a rope, and so is a longer stretch taken from the document:
;; a step of undo that holds thousands of keys then takes the next one in without copying them (rally #427). Outside this
;; file and the package's own use a replacement's text is always a string (changes-replacements, changes-sections).
(define text-string-max (make-parameter 500))     ; a parameter so that tests reach ropes with short strings
(define (size-of s) (cond [(string? s) (string-length s)] [(rope? s) (rope-length s)] [else (vector-length s)]))
(define (join-text a b)
  (cond [(zero? (size-of a)) b]
        [(zero? (size-of b)) a]
        [(vector? a) (vector-append a b)]
        [(and (rope? a) (rope? b)) (rope-append a b)]
        [(rope? a) (rope-insert a (rope-length a) b)]
        [(rope? b) (rope-insert b 0 a)]
        [(<= (+ (string-length a) (string-length b)) (text-string-max)) (string-append a b)]
        [else (rope-append (string->rope a) (string->rope b))]))
;; Many of them, in order, at one go: strings side by side are copied once, however many they are.
(define (join-texts texts)
  (define some (filter (lambda (s) (not (none-of? s))) texts))
  (cond [(null? some) ""]
        [(null? (cdr some)) (car some)]
        [(vector? (car some)) (apply vector-append some)]
        [else
         (let loop ([some some] [all ""])
           (define-values (strings others) (splitf-at some string?))
           (define joined (join-text all (apply string-append strings)))
           (if (null? others) joined (loop (cdr others) (join-text joined (car others)))))]))
(define (part-of s from [to (size-of s)])
  (cond [(string? s) (substring s from to)] [(rope? s) (rope-part s from to)] [else (vector-copy s from to)]))
(define (rope-part t from to) (if (<= (- to from) (text-string-max)) (rope-ref-string t from to) (rope-slice t from to)))
(define (none-of? s) (zero? (size-of s)))
(define (as-string s) (if (rope? s) (rope->string s) s))

;; A builder is a list of sections, newest first. A string port for the replacement being built
;; would be quicker for long compositions; lists of strings are enough here.
(define (add-keep acc n)
  (cond [(zero? n) acc]
        [(and (pair? acc) (exact-integer? (car acc))) (cons (+ n (car acc)) (cdr acc))]
        [else (cons n acc)]))
(define (add-rep acc del ins)
  (cond [(and (zero? del) (none-of? ins)) acc]
        [(and (pair? acc) (rep? (car acc)))
         (define r (car acc))
         (cons (rep (+ del (rep-del r)) (join-text (rep-ins r) ins) (+ (rep-ilen r) (size-of ins))) (cdr acc))]
        [else (cons (rep del (if (none-of? ins) "" ins) (size-of ins)) acc)]))
(define (finish acc [placed #f])
  (define v (list->vector (reverse acc)))
  (make-changes v
                (for/sum ([s (in-vector v)]) (if (rep? s) (rep-del s) s))
                (for/sum ([s (in-vector v)]) (if (rep? s) (rep-ilen s) s))
                placed #f))

;; ---- parts: the sections with each replacement's insertions and deletions in their order --------------

;; A part is a kept run (its length), an insertion or a deletion. Parts are built newest first; only two of one sort
;; that touch merge.
;; A trace (its characters) takes no room on either side. It marks where characters were that neither document has,
;; while an undo is worked out (changes-compose-undo): a step still to be passed may have put them back, and only the
;; trace says on which side of its neighbours. Nothing else looks at one.
;;
;; Which characters those of an insertion or a deletion are is said by ids, a list of runs in order that covers them
;; all. A run is so many characters of one token from a place on, or of #f: characters nobody has taken out yet. The
;; inverse of a deletion names what it puts in again, and every operation carries the names along, so a character put
;; back is known by its name. What it says would not do: of two equal ones side by side the wrong one could come back.
(struct run (token start length) #:transparent)
(struct token ())
(struct ins (text ids) #:transparent)
(struct del (length ids) #:transparent)
(struct trace (text ids) #:transparent)
(define (nameless n) (if (zero? n) '() (list (run #f 0 n))))
(define (join-ids a b)
  (cond [(null? a) b] [(null? b) a]
        [else
         (define-values (front l) (split-at-right a 1))
         (define-values (x y) (values (car l) (car b)))
         (if (and (eq? (run-token x) (run-token y)) (or (not (run-token x)) (= (+ (run-start x) (run-length x)) (run-start y))))
             (append front (cons (run (run-token x) (run-start x) (+ (run-length x) (run-length y))) (cdr b)))
             (append a b))]))
(define (run-from r n) (run (run-token r) (if (run-token r) (+ (run-start r) n) 0) (- (run-length r) n)))
(define (run-to r n) (run (run-token r) (run-start r) n))
;; the first n characters' ids, and the others'
(define (split-ids ids n)
  (let loop ([ids ids] [n n] [front '()])
    (cond [(zero? n) (values (reverse front) ids)]
          [(<= (run-length (car ids)) n) (loop (cdr ids) (- n (run-length (car ids))) (cons (car ids) front))]
          [else (values (reverse (cons (run-to (car ids) n) front)) (cons (run-from (car ids) n) (cdr ids)))])))

(define (put-text acc make is? text ids text-of ids-of)
  (cond [(none-of? text) acc]
        [(and (pair? acc) (is? (car acc)))
         (cons (make (join-text (text-of (car acc)) text) (join-ids (ids-of (car acc)) ids)) (cdr acc))]
        [else (cons (make text ids) acc)]))
(define (put-ins acc text ids) (put-text acc ins ins? text ids ins-text ins-ids))
(define (put-trace acc text ids) (put-text acc trace trace? text ids trace-text trace-ids))
(define (put-keep acc n)
  (cond [(zero? n) acc] [(and (pair? acc) (exact-integer? (car acc))) (cons (+ n (car acc)) (cdr acc))] [else (cons n acc)]))
(define (put-del acc n ids)
  (cond [(zero? n) acc]
        [(and (pair? acc) (del? (car acc)))
         (cons (del (+ (del-length (car acc)) n) (join-ids (del-ids (car acc)) ids)) (cdr acc))]
        [else (cons (del n ids) acc)]))

(define (parts/traces c) (or (changes-placed c) (default-parts (in-vector (changes-secs c)))))
(define (parts c)
  (define all (parts/traces c))
  (if (ormap trace? all) (reverse (for/fold ([acc '()]) ([p (in-list all)] #:unless (trace? p)) (put-part acc p))) all))
;; c without its traces
(define (changes-plain c)
  (if (ormap trace? (or (changes-placed c) '())) (finish-parts (reverse (parts c))) c))
(define (put-part acc p)
  (cond [(ins? p) (put-ins acc (ins-text p) (ins-ids p))] [(del? p) (put-del acc (del-length p) (del-ids p))]
        [(trace? p) (put-trace acc (trace-text p) (trace-ids p))] [else (put-keep acc p)]))
(define (default-parts secs)
  (for/fold ([acc '()] #:result (reverse acc)) ([s secs])
    (if (rep? s)
        (put-del (put-ins acc (rep-ins s) (nameless (rep-ilen s))) (rep-del s) (nameless (rep-del s)))
        (put-keep acc s))))
(define (finish-parts acc)
  (define placed (reverse acc))
  ;; out and texts: what is deleted, and what is put in, newest first, since the last kept run
  (define secs
    (let loop ([ps placed] [acc '()] [out 0] [texts '()])
      (define p (and (pair? ps) (car ps)))
      (cond [(ins? p) (loop (cdr ps) acc out (cons (ins-text p) texts))]
            [(del? p) (loop (cdr ps) acc (+ out (del-length p)) texts)]
            [(trace? p) (loop (cdr ps) acc out texts)]
            [else
             (define done (add-rep acc out (join-texts (reverse texts))))
             (if p (loop (cdr ps) (add-keep done p) 0 '()) done)])))
  (finish secs (if (equal? placed (default-parts (in-list (reverse secs)))) #f placed)))
;; How much of the document it is for, and of the one it gives, a part takes up.
(define (before-length p) (cond [(or (ins? p) (trace? p)) 0] [(del? p) (del-length p)] [else p]))
(define (after-length p) (cond [(ins? p) (size-of (ins-text p))] [(or (del? p) (trace? p)) 0] [else p]))
;; The first n characters of p, and p without them, #f when that is all of it.
(define (split-part p n)
  (define size (max (before-length p) (after-length p)))
  (cond
    [(= n size) (values p #f)]
    [(ins? p) (define-values (a b) (split-ids (ins-ids p) n))
              (values (ins (part-of (ins-text p) 0 n) a) (ins (part-of (ins-text p) n) b))]
    [(del? p) (define-values (a b) (split-ids (del-ids p) n)) (values (del n a) (del (- size n) b))]
    [else (values n (- size n))]))
(define (cons-rest p l) (if p (cons p l) l))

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
  (changes/any len specs))
;; The same for a list, with vectors for the strings; the caller has checked the specs' form.
(define (changes/any len specs)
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
  (define-values (start end) (rope-shared-ends old new))
  (define a (rope-ref-string old start (- (rope-length old) end)))
  (define b (rope-ref-string new start (- (rope-length new) end)))
  (define room (min (string-length a) (string-length b)))
  (define p (let loop ([i 0]) (if (and (< i room) (char=? (string-ref a i) (string-ref b i))) (loop (add1 i)) i)))
  (define s (let loop ([i 0])
              (if (and (< i (- room p)) (char=? (string-ref a (- (string-length a) i 1)) (string-ref b (- (string-length b) i 1)))) (loop (add1 i)) i)))
  (changes-single (rope-length old) (+ start p) (+ start (- (string-length a) s)) (substring b p (- (string-length b) s))))

;; The replacements, as (list from to string) in the old document's coordinates.
(define (changes-replacements c) (for/list ([r (in-list (raw-replacements c))]) (list (car r) (cadr r) (as-string (caddr r)))))
;; As (list from to size), size how much is put in there, which costs nothing however much that is.
(define (changes-ranges c) (for/list ([r (in-list (raw-replacements c))]) (list (car r) (cadr r) (size-of (caddr r)))))
(define (raw-replacements c)
  (let loop ([i 0] [at 0] [acc '()])
    (cond
      [(= i (vector-length (changes-secs c))) (reverse acc)]
      [else
       (define s (vector-ref (changes-secs c) i))
       (if (rep? s)
           (loop (add1 i) (+ at (rep-del s)) (cons (list at (+ at (rep-del s)) (rep-ins s)) acc))
           (loop (add1 i) (+ at s) acc))])))

(define (changes-sections c)
  (for/list ([s (in-vector (changes-secs c))])
    (if (and (rep? s) (rope? (rep-ins s))) (rep (rep-del s) (as-string (rep-ins s)) (rep-ilen s)) s)))
;; Whether a and b keep and delete the same and put as much in at the same places. Two changes from one text to one
;; other that do are equal.
(define (changes-same-shape? a b)
  (define-values (xs ys) (values (changes-secs a) (changes-secs b)))
  (and (= (vector-length xs) (vector-length ys))
       (for/and ([x (in-vector xs)] [y (in-vector ys)])
         (if (and (rep? x) (rep? y)) (and (= (rep-del x) (rep-del y)) (= (rep-ilen x) (rep-ilen y))) (eqv? x y)))))

;; ---- apply and invert -----------------------------------------------------------------------------

(define (check-len who c t)
  (unless (= (changes-len c) (rope-length t))
    (raise-arguments-error who "the change set is for a document of another length"
                           "change set" (changes-len c) "text" (rope-length t))))

;; Replacements are applied from the last to the first, so each one's offsets are still those of
;; the old document.
(define (changes-apply c t)
  (check-len 'changes-apply c t)
  (for/fold ([t t]) ([r (in-list (reverse (raw-replacements c)))])
    ((if (rope? (caddr r)) rope-put rope-replace) t (car r) (cadr r) (caddr r))))

;; The change set that undoes c, given the text c was applied to.
(define (changes-invert c t)
  (check-len 'changes-invert c t)
  (changes-invert/slice c (lambda (from to) (rope-part t from to))))
;; slice: gives what the old document has from one place to another.
(define (changes-invert/slice c slice)
  (define fresh (token))
  (finish-parts
   (for/fold ([acc '()] [at 0] #:result acc) ([p (in-list (parts c))])
     (values (cond [(ins? p) (put-del acc (after-length p) (ins-ids p))]
                   [(del? p) (put-ins acc (slice at (+ at (del-length p))) (named (del-ids p) fresh at))]
                   [else (put-keep acc p)])
             (+ at (before-length p))))))
;; ids with those of no token given names of `fresh`, by where they are in the document.
(define (named ids fresh at)
  (for/fold ([l '()] [at at] #:result (reverse l)) ([r (in-list ids)])
    (values (cons (if (run-token r) r (run fresh at (run-length r))) l) (+ at (run-length r)))))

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
  (let loop ([as as] [bs bs] [acc '()])
    (define a (and (pair? as) (car as)))
    (define b (and (pair? bs) (car bs)))
    (cond
      [(or (trace? b) (and undo? (ins? b))) (loop as (cdr bs) (put-part acc b))]
      [(del? a) (loop (cdr as) bs (put-part acc a))]
      [(ins? b) (loop as (cdr bs) (put-part acc b))]
      [(not a) acc]
      [else
       (define n (min (after-length a) (before-length b)))
       (define-values (a1 a2) (split-part a n))
       (define-values (b1 b2) (split-part b n))
       (loop (cons-rest a2 (cdr as)) (cons-rest b2 (cdr bs))
             (cond [(and (ins? a) (del? b)) (if undo? (put-trace acc (ins-text a1) (ins-ids a1)) acc)]
                   [(ins? a) (put-part acc a1)]
                   [else (put-part acc b1)]))])))      ; a deletion, or kept by both

;; undo, then b, where undo takes back `undone`. As the text goes this is changes-compose. It differs in what it says
;; stays: what undo deletes, undone had put in, so where b puts the same characters in again (the same by name) they are
;; kept, and a change made inside them since keeps its place. And what b puts in was there before undone put anything
;; beside it, so at one place it comes first.
(define (changes-compose-undo undo b undone)
  (check-compose undo b)
  (define-values (known _at)     ; (cons start ids), what undone put in, in the document it gave
    (for/fold ([known '()] [at 0] #:result (values (reverse known) at)) ([p (in-list (parts undone))])
      (values (if (ins? p) (cons (cons at (ins-ids p)) known) known) (+ at (after-length p)))))
  (define (end-of k) (+ (car k) (for/sum ([r (in-list (cdr k))]) (run-length r))))
  ;; waiting: the insertions and traces, newest first, since the last part that is neither
  (let loop ([ps (reverse (compose-parts (parts undo) (parts/traces b) #t))] [at 0] [known known] [waiting '()] [acc '()])
    (define ahead (dropf known (lambda (k) (<= (end-of k) at))))
    (define p (and (pair? ps) (car ps)))
    (cond
      [(not p) (finish-parts (append waiting acc))]
      [(or (ins? p) (trace? p)) (loop (cdr ps) at ahead (cons p waiting) acc)]
      [else
       (define end (+ at (before-length p)))
       (loop (cdr ps) end ahead '()
             (if (and (del? p) (pair? waiting) (pair? ahead) (< (caar ahead) end))
                 (keep-same acc (known-ids ahead at end) (reverse waiting))
                 (put-part (append waiting acc) p)))])))

;; The ids of the characters of [from, to), nameless where they are not known.
(define (known-ids known from to)
  (let loop ([known known] [from from])
    (define start (if (pair? known) (min to (max from (caar known))) to))
    (cond
      [(>= from to) '()]
      [(< from start) (append (nameless (- start from)) (loop known start))]
      [else
       (define-values (_ rest) (split-ids (cdar known) (- from (caar known))))
       (define size (for/sum ([r (in-list rest)]) (run-length r)))
       (define-values (here _2) (split-ids rest (min size (- to from))))
       (append here (loop (cdr known) (+ from size)))])))

;; Deleting the characters `old` (ids) where the insertions and traces `new` stand before them: each old one that new
;; still has further on is that one. An inserted one is kept, one with a trace is deleted at its place.
(define (keep-same acc old new)
  ;; the part of `new` that has the first characters of r there are, and which: those of r before them, how many
  (define (meets r p)
    (for/fold ([at 0] [found #f] #:result found) ([q (in-list (if (ins? p) (ins-ids p) (trace-ids p)))])
      (define from (max (run-start r) (run-start q)))
      (define to (min (+ (run-start r) (run-length r)) (+ (run-start q) (run-length q))))
      (values (+ at (run-length q))
              (if (and (eq? (run-token r) (run-token q)) (< from to) (or (not found) (< (- from (run-start r)) (car found))))
                  (list (- from (run-start r)) (+ at (- from (run-start q))) (- to from))
                  found))))
  (define (split p n)
    (cond [(zero? n) (values #f p)]
          [(ins? p) (split-part p n)]
          [(= n (size-of (trace-text p))) (values p #f)]
          [else (define-values (a b) (split-ids (trace-ids p) n))
                (values (trace (part-of (trace-text p) 0 n) a) (trace (part-of (trace-text p) n) b))]))
  (define (put-gone acc gone) (for/fold ([acc acc]) ([r (in-list (reverse gone))]) (put-del acc (run-length r) (list r))))
  (define (put-all acc l) (for/fold ([acc acc]) ([p (in-list l)]) (if p (put-part acc p) acc)))
  ;; gone: characters of old to delete, newest first, once what new has before the next one it knows is in
  (let loop ([acc acc] [old old] [new new] [gone '()])
    (cond
      [(null? old) (put-gone (put-all acc new) gone)]
      [else
       (define r (car old))
       (define-values (passed p found)
         (if (run-token r)
             (for/fold ([passed '()] [part #f] [found #f] #:result (values (reverse passed) part found)) ([p (in-list new)] #:break found)
               (define m (meets r p))
               (if m (values passed p m) (values (cons p passed) #f #f)))
             (values '() #f #f)))
       (cond
         [(not found) (loop acc (cdr old) new (cons r gone))]
         [else
          (define-values (skip at n) (apply values found))
          (define-values (before from-there) (split p at))
          (define-values (same after) (split from-there n))
          (define gone* (if (zero? skip) gone (cons (run-to r skip) gone)))
          (define here (put-gone (put-all acc (append passed (list before))) gone*))
          (define left (- (run-length r) skip n))
          (loop (if (ins? same) (put-keep here n) (put-del here n (trace-ids same)))
                (if (zero? left) (cdr old) (cons (run-from r (+ skip n)) (cdr old)))
                (cons-rest after (drop new (add1 (length passed))))
                '())])])))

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
  (let loop ([as (parts/traces a)] [bs (parts b)] [a* '()] [b* '()])
    (cond
      [(and (pair? as) (trace? (car as))) (loop (cdr as) bs (put-part a* (car as)) b*)]
      [(and (pair? as) (ins? (car as))) (loop (cdr as) bs (put-part a* (car as)) (put-keep b* (after-length (car as))))]
      [(and (pair? bs) (ins? (car bs))) (loop as (cdr bs) (put-keep a* (after-length (car bs))) (put-part b* (car bs)))]
      [(null? as) (values (finish-parts a*) (finish-parts b*))]
      [else
       (define n (min (before-length (car as)) (before-length (car bs))))
       (define-values (a1 a2) (split-part (car as) n))
       (define-values (b1 b2) (split-part (car bs) n))
       (loop (cons-rest a2 (cdr as)) (cons-rest b2 (cdr bs))
             (if (del? b1) a* (put-part a* a1))
             (if (del? a1) b* (put-part b* b1)))])))

;; ---- mapping --------------------------------------------------------------------------------------

;; Where pos (in the old document) is in the new one.
(define (changes-map-pos c pos #:side [side 'before])
  (unless (and (exact-nonnegative-integer? pos) (<= pos (changes-len c)))
    (raise-arguments-error 'changes-map-pos "the position is not inside the document" "position" pos
                           "length" (changes-len c)))
  (unless (memq side '(before after)) (raise-argument-error 'changes-map-pos "(or/c 'before 'after)" side))
  (define ends (section-ends c))
  (define before? (eq? side 'before))
  ;; the first section that ends at pos or after it; for 'after, only after it
  (define i
    (let loop ([low 0] [high (vector-length (car ends))])
      (cond [(= low high) low]
            [else (define mid (quotient (+ low high) 2))
                  (define end (vector-ref (car ends) mid))
                  (if (if before? (<= pos end) (< pos end)) (loop low mid) (loop (add1 mid) high))])))
  (define (start v) (if (zero? i) 0 (vector-ref v (sub1 i))))
  (define s (and (< i (vector-length (changes-secs c))) (vector-ref (changes-secs c) i)))
  (cond [(not s) (changes-new-len c)]
        [(not (rep? s)) (+ (start (cdr ends)) (- pos (start (car ends))))]
        [before? (start (cdr ends))]
        [else (vector-ref (cdr ends) i)]))
;; Whether text of the old document that the changes take away starts at pos; whether some ends there.
(define (changes-replaced-from? c pos) (taken-away? c pos (lambda (old end) (> end old)) (lambda (start _end) (= start pos))))
(define (changes-replaced-to? c pos) (taken-away? c pos (lambda (old end) (>= end old)) (lambda (_start end) (= end pos))))
;; past?: whether a section that ends at end may be the one; the first such is asked by at?, with where it starts and ends.
(define (taken-away? c pos past? at?)
  (define olds (car (section-ends c)))
  (define i
    (let loop ([low 0] [high (vector-length olds)])
      (cond [(= low high) low]
            [else (define mid (quotient (+ low high) 2))
                  (if (past? pos (vector-ref olds mid)) (loop low mid) (loop (add1 mid) high))])))
  (and (< i (vector-length olds))
       (let ([s (vector-ref (changes-secs c) i)])
         (and (rep? s) (positive? (rep-del s))
              (at? (if (zero? i) 0 (vector-ref olds (sub1 i))) (vector-ref olds i))))))
(define (section-ends c)
  (or (changes-ends c)
      (let* ([secs (changes-secs c)] [olds (make-vector (vector-length secs))] [news (make-vector (vector-length secs))])
        (for/fold ([o 0] [n 0] #:result (void)) ([s (in-vector secs)] [i (in-naturals)])
          (define-values (o* n*) (if (rep? s) (values (+ o (rep-del s)) (+ n (rep-ilen s))) (values (+ o s) (+ n s))))
          (vector-set! olds i o*) (vector-set! news i n*)
          (values o* n*))
        (define ends (cons olds news))
        (set-changes-ends! c ends)
        ends)))

;; Whether pos is inside, or at an edge of, a range c replaces.
(define (changes-touches? c pos)
  (for/or ([r (in-list (raw-replacements c))]) (<= (car r) pos (cadr r))))

;; Whether c builds on what `back`, a change of the same document, takes back: it deletes some of what back deletes (what
;; was put in), types inside that, or deletes the text on both sides of a place where back only puts text in again.
;; What c types at the edge of either does not count.
(define (changes-depend? c back)
  (define (meets? x y from to)
    (cond [(and (< x y) (< from to)) (< (max x from) (min y to))]
          [(< from to) (< from x to)]
          [(< x y) (< x from y)]
          [else #f]))
  (let loop ([cs (raw-replacements c)] [bs (raw-replacements back)])
    (cond
      [(or (null? cs) (null? bs)) #f]
      [(meets? (caar cs) (cadar cs) (caar bs) (cadar bs)) #t]
      [(< (cadar cs) (cadar bs)) (loop (cdr cs) bs)]
      [else (loop cs (cdr bs))])))
