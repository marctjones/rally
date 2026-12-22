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
(require racket/list "rope.rkt")
(provide changes? changes changes-single changes-empty
         changes-between changes-length changes-new-length changes-empty?
         changes-apply changes-invert changes-compose changes-compose* changes-rebase
         changes-map-pos changes-touches? changes-replacements changes-sections
         (struct-out rep))

(struct rep (del ins ilen) #:transparent)
(struct changes (secs len new-len)
  #:transparent
  #:constructor-name make-changes
  #:omit-define-syntaxes
  #:property prop:custom-write
  (lambda (c port mode)
    (fprintf port "#<changes ~a->~a ~a>" (changes-len c) (changes-new-len c)
             (for/list ([s (in-vector (changes-secs c))])
               (if (rep? s) (list (rep-del s) (rep-ins s)) s)))))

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
(define (finish acc)
  (define v (list->vector (reverse acc)))
  (make-changes v
                (for/sum ([s (in-vector v)]) (if (rep? s) (rep-del s) s))
                (for/sum ([s (in-vector v)]) (if (rep? s) (rep-ilen s) s))))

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
  (finish
   (for/fold ([acc '()] [at 0] #:result acc) ([s (in-vector (changes-sections-vec c))])
     (if (rep? s)
         (values (add-rep acc (rep-ilen s) (text-ref-string t at (+ at (rep-del s)))) (+ at (rep-del s)))
         (values (add-keep acc s) (+ at s))))))

;; ---- compose --------------------------------------------------------------------------------------

;; a, then b (b is for the document a gives). Walks a's output against b's input: a character a
;; keeps and b keeps is kept; one a keeps and b deletes is deleted; one a inserts and b keeps is
;; inserted; one a inserts and b deletes never appears. a's deletions and b's insertions are added
;; where they fall, and the canonical merging puts everything that touches into one replacement.
(define (changes-compose a b)
  (unless (= (changes-new-len a) (changes-len b))
    (raise-arguments-error 'changes-compose "the second change set is not for the document the first gives"
                           "first gives" (changes-new-len a) "second is for" (changes-len b)))
  (define av (changes-sections-vec a))
  (define bv (changes-sections-vec b))
  ;; ai: a's section; aoff: how much of its output is used (for a rep, -1 until its deletion is out).
  ;; bi, boff likewise for b's input.
  (let loop ([ai 0] [aoff -1] [bi 0] [boff -1] [acc '()])
    (define as (and (< ai (vector-length av)) (vector-ref av ai)))
    (define bs (and (< bi (vector-length bv)) (vector-ref bv bi)))
    (cond
      ;; a's deletion, before anything of b at that place.
      [(and (rep? as) (= aoff -1)) (loop ai 0 bi boff (add-rep acc (rep-del as) ""))]
      ;; b's insertion.
      [(and (rep? bs) (= boff -1)) (loop ai aoff bi 0 (add-rep acc 0 (rep-ins bs)))]
      ;; A section used up.
      [(and as (= aoff (if (rep? as) (rep-ilen as) as))) (loop (add1 ai) -1 bi boff acc)]
      [(and bs (= boff (if (rep? bs) (rep-del bs) bs))) (loop ai aoff (add1 bi) -1 acc)]
      [(and (not as) (not bs)) (finish acc)]
      [else
       (define aoff* (max aoff 0))
       (define boff* (max boff 0))
       (define n (min (- (if (rep? as) (rep-ilen as) as) aoff*) (- (if (rep? bs) (rep-del bs) bs) boff*)))
       (define acc*
         (cond
           [(and (not (rep? as)) (not (rep? bs))) (add-keep acc n)]
           [(not (rep? as)) (add-rep acc n "")]
           [(not (rep? bs)) (add-rep acc 0 (substring (rep-ins as) aoff* (+ aoff* n)))]
           [else acc]))
       (loop ai (+ aoff* n) bi (+ boff* n) acc*)])))

(define (changes-compose* len cs) (for/fold ([acc (changes-empty len)]) ([c (in-list cs)]) (changes-compose acc c)))

;; ---- rebase ---------------------------------------------------------------------------------------

;; a and b are two changes of one document. a as a change of the document b gives, and b as a change of the
;; document a gives: b then a* and a then b* give the same text. What both delete is deleted once, what either
;; inserts is kept, also inside what the other deletes, and of two insertions at one place a's comes first.
;; Walks the document both start from, by the characters each keeps or deletes; a replacement's insertion is
;; taken before its deletion.
(define (changes-rebase a b)
  (unless (= (changes-len a) (changes-len b))
    (raise-arguments-error 'changes-rebase "the change sets are for documents of different lengths"
                           "first" (changes-len a) "second" (changes-len b)))
  ;; The sections left, with every insertion a section of its own (a string), and a deletion (rep n "" 0).
  (define (parts c)
    (for/fold ([acc '()] #:result (reverse acc)) ([s (in-vector (changes-sections-vec c))])
      (cond [(not (rep? s)) (cons s acc)]
            [else (define acc* (if (string=? (rep-ins s) "") acc (cons (rep-ins s) acc)))
                  (if (zero? (rep-del s)) acc* (cons (rep (rep-del s) "" 0) acc*))])))
  (define (size s) (if (rep? s) (rep-del s) s))
  (define (less l n)     ; l without the first n characters of its first section
    (define left (- (size (car l)) n))
    (cond [(zero? left) (cdr l)] [(rep? (car l)) (cons (rep left "" 0) (cdr l))] [else (cons left (cdr l))]))
  (let loop ([as (parts a)] [bs (parts b)] [a* '()] [b* '()])
    (cond
      [(and (pair? as) (string? (car as)))
       (loop (cdr as) bs (add-rep a* 0 (car as)) (add-keep b* (string-length (car as))))]
      [(and (pair? bs) (string? (car bs)))
       (loop as (cdr bs) (add-keep a* (string-length (car bs))) (add-rep b* 0 (car bs)))]
      [(null? as) (values (finish a*) (finish b*))]
      [else
       (define n (min (size (car as)) (size (car bs))))
       (define a-del? (rep? (car as))) (define b-del? (rep? (car bs)))
       (loop (less as n) (less bs n)
             (cond [b-del? a*] [a-del? (add-rep a* n "")] [else (add-keep a* n)])
             (cond [a-del? b*] [b-del? (add-rep b* n "")] [else (add-keep b* n)]))])))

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
