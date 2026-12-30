#lang racket/base
;; Layer 1 of the text engine: a text is a balanced tree of
;; immutable chunks of UTF-8. Every node caches its length in characters, its number of line
;; breaks and its length in bytes, so finding offset n or line k is O(log n). An edit builds a new
;; tree that shares every untouched node with the old one, so a snapshot is just the old value, and
;; any thread may read it while another edits.
;;
;; Choices (recorded in §4.1):
;; - The tree is an AVL tree of leaves (a leaf is one chunk). Concatenation is the AVL join, which
;;   costs the difference of the two heights, so splitting at an offset and joining pieces back are
;;   O(log n), and an edit is two splits and two joins.
;; - Chunks hold between (rope-chunk-min) and (rope-chunk-max) bytes, except a text of one chunk,
;;   which may be shorter. An edit re-chunks only the bytes it touches together with the two
;;   chunks at its edges, so chunks never fragment. A chunk never splits a UTF-8 sequence.
;; - Offsets are code points. Lines are numbered from 1. A line break is
;;   a #\newline; a "\r\n" is kept as the file has it, counts as one break (its \n), and the end
;;   of the line it closes is before the \r. A lone \r is not a break (classic Mac files are not
;;   supported as lines; their text is kept).
;; - Bytes that are not UTF-8 are replaced by U+FFFD when a text is made from bytes, chunk by chunk,
;;   unless #:invalid 'error is given.
(require racket/list racket/unsafe/ops)
(provide rope? empty-rope string->rope bytes->rope
         rope-length rope-byte-length rope-line-count
         rope->string rope->bytes rope-ref-string rope-char-ref
         rope-replace rope-insert rope-delete rope-append
         rope-offset->line rope-line->offset rope-line-end rope-line-string rope-lines-in
         rope-offset->byte rope-chunks rope-for-each-chunk rope-shared-ends
         rope-chunk-max rope-chunk-min
         rope-slice rope-put     ; for change sets (changes.rkt): a stretch as a text of its own, and putting one in
         ;; for tests and benchmarks
         rope-depth rope-leaf-count rope-invariant-errors)

;; The largest chunk, in bytes. A parameter so tests can use tiny chunks and reach every split,
;; merge and rotation with short strings; it applies to texts built or edited while it is in force.
(define rope-chunk-max
  (make-parameter 1024 (lambda (n)
                         (unless (and (exact-integer? n) (>= n 16))
                           (raise-argument-error 'rope-chunk-max "an integer of at least 16" n))
                         n)))
;; The smallest chunk: re-chunking cuts a run into near-equal pieces of at most max - 4 bytes, each
;; moved back to a character boundary (at most 3 bytes), so no piece is shorter than this.
(define (rope-chunk-min) (max 1 (- (quotient (rope-chunk-max) 2) 6)))

;; ---- nodes --------------------------------------------------------------------------------------

;; A leaf holds one chunk. bs is never mutated after the leaf is made.
(struct leaf (bs chars lines) #:authentic)
(struct node (left right chars lines bytes height) #:authentic)
;; A text wraps the root, so a text is never confused with a bare node.
(struct rope (root)
  #:authentic
  #:property prop:custom-write
  (lambda (t port mode) (fprintf port "#<rope ~a chars>" (t-chars (rope-root t)))))

(define (t-chars t) (if (leaf? t) (leaf-chars t) (node-chars t)))
(define (t-lines t) (if (leaf? t) (leaf-lines t) (node-lines t)))
(define (t-bytes t) (if (leaf? t) (bytes-length (leaf-bs t)) (node-bytes t)))
(define (t-height t) (if (leaf? t) 0 (node-height t)))
(define (t-empty? t) (and (leaf? t) (zero? (bytes-length (leaf-bs t)))))

(define empty-leaf (leaf #"" 0 0))
(define empty-rope (rope empty-leaf))

(define (mk l r)
  (node l r (+ (t-chars l) (t-chars r)) (+ (t-lines l) (t-lines r)) (+ (t-bytes l) (t-bytes r))
        (add1 (max (t-height l) (t-height r)))))

;; ---- bytes helpers ----------------------------------------------------------------------------

(define (start-byte? b) (not (unsafe-fx= (unsafe-fxand b #xC0) #x80)))

;; The scans below read bytes inside bounds they have checked (start <= end <= length), so they
;; use unsafe fixnum operations: these loops are most of what a lookup costs.
(define (count-newlines bs start end)
  (let loop ([i start] [n 0])
    (if (unsafe-fx= i end) n (loop (unsafe-fx+ i 1) (if (unsafe-fx= (unsafe-bytes-ref bs i) 10) (unsafe-fx+ n 1) n)))))

(define (count-chars bs start end)
  (let loop ([i start] [n 0])
    (if (unsafe-fx= i end) n (loop (unsafe-fx+ i 1) (if (start-byte? (unsafe-bytes-ref bs i)) (unsafe-fx+ n 1) n)))))

;; The byte index of the k-th character of bs (k may be the character count).
(define (char->byte bs k)
  (define len (bytes-length bs))
  (let loop ([i 0] [c 0])
    (cond [(unsafe-fx= i len) i]
          [(start-byte? (unsafe-bytes-ref bs i)) (if (unsafe-fx= c k) i (loop (unsafe-fx+ i 1) (unsafe-fx+ c 1)))]
          [else (loop (unsafe-fx+ i 1) c)])))
;; The same in a leaf; a chunk with as many characters as bytes is ASCII and needs no scan.
(define (leaf-char->byte lf k) (if (= (leaf-chars lf) (bytes-length (leaf-bs lf))) k (char->byte (leaf-bs lf) k)))

(define (make-leaf bs)
  (leaf bs (count-chars bs 0 (bytes-length bs)) (count-newlines bs 0 (bytes-length bs))))

;; Cut valid UTF-8 into chunks of near-equal size, none longer than (rope-chunk-max).
(define (chunkify bs)
  (define len (bytes-length bs))
  (define mx (rope-chunk-max))
  (cond
    [(zero? len) '()]
    [(<= len mx) (list (make-leaf bs))]
    [else
     (define n (ceiling (/ len (- mx 4))))
     (define (boundary i) (let back ([i i]) (if (or (= i 0) (= i len) (start-byte? (bytes-ref bs i))) i (back (sub1 i)))))
     (define cuts (append (for/list ([k (in-range n)]) (boundary (round (* k (/ len n))))) (list len)))
     (for/list ([a (in-list cuts)] [b (in-list (cdr cuts))] #:unless (= a b))
       (make-leaf (subbytes bs a b)))]))

;; A perfectly balanced tree over a vector of leaves (heights differ by at most one).
(define (build-leaves vec)
  (let build ([lo 0] [hi (vector-length vec)])
    (case (- hi lo)
      [(0) empty-leaf]
      [(1) (vector-ref vec lo)]
      [else (define mid (quotient (+ lo hi) 2)) (mk (build lo mid) (build mid hi))])))

;; ---- making texts -------------------------------------------------------------------------------

(define (string->rope s) (rope (build-leaves (list->vector (chunkify (string->bytes/utf-8 s))))))

;; bs: a file's bytes. Built bottom-up in one pass, never through a string of the whole file:
;; cut into near-equal pieces of at most max - 4 bytes at bytes that start a character (a run of
;; more than 3 continuation bytes is invalid anyway and is cut where it falls), each piece checked.
(define (bytes->rope bs #:invalid [invalid 'replace])
  (define len (bytes-length bs))
  (define n (max 1 (ceiling (/ len (- (rope-chunk-max) 4)))))
  (define (boundary target)
    (let back ([i target])
      (cond [(or (= i 0) (= i len) (start-byte? (bytes-ref bs i))) i]
            [(> (- target i) 3) target]
            [else (back (sub1 i))])))
  (define cuts (append (for/list ([k (in-range n)]) (boundary (round (* k (/ len n))))) (list len)))
  (define leaves
    (for*/list ([(a b) (in-parallel (in-list cuts) (in-list (cdr cuts)))]
                #:unless (= a b)
                [lf (in-list
                     (let ([piece (subbytes bs a b)])
                       (cond
                         [(bytes-utf-8-length piece #f) (list (make-leaf piece))]
                         [(eq? invalid 'error) (error 'bytes->rope "the bytes are not UTF-8 at about byte ~a" a)]
                         ;; Replacing invalid bytes can make the piece longer than a chunk.
                         [else (chunkify (string->bytes/utf-8 (bytes->string/utf-8 piece #\uFFFD)))])))])
      lf))
  (rope (build-leaves (list->vector leaves))))

;; ---- join and split -------------------------------------------------------------------------------

;; Join two trees of any heights into one AVL tree: descend the taller one's spine to a subtree
;; of about the other's height, join there and rotate on the way back up.
(define (join l r)
  (cond
    [(t-empty? l) r]
    [(t-empty? r) l]
    [else
     (define hl (t-height l))
     (define hr (t-height r))
     (cond
       [(> hl (add1 hr)) (bal (node-left l) (join (node-right l) r))]
       [(> hr (add1 hl)) (bal (join l (node-left r)) (node-right r))]
       [else (mk l r)])]))

;; mk with at most one single or double rotation, for heights that differ by up to 2.
(define (bal l r)
  (define hl (t-height l))
  (define hr (t-height r))
  (cond
    [(> hl (add1 hr))
     (define ll (node-left l))
     (define lr (node-right l))
     (if (>= (t-height ll) (t-height lr))
         (mk ll (mk lr r))
         (mk (mk ll (node-left lr)) (mk (node-right lr) r)))]
    [(> hr (add1 hl))
     (define rl (node-left r))
     (define rr (node-right r))
     (if (>= (t-height rr) (t-height rl))
         (mk (mk l rl) rr)
         (mk (mk l (node-left rl)) (mk (node-right rl) rr)))]
    [else (mk l r)]))

;; Split at character k: the characters before k and those from k on.
(define (split t k)
  (cond
    [(leaf? t)
     (define bs (leaf-bs t))
     (cond
       [(= k 0) (values empty-leaf t)]
       [(= k (leaf-chars t)) (values t empty-leaf)]
       [else
        (define i (leaf-char->byte t k))
        (define nl (count-newlines bs 0 i))
        (values (leaf (subbytes bs 0 i) k nl)
                (leaf (subbytes bs i) (- (leaf-chars t) k) (- (leaf-lines t) nl)))])]
    [else
     (define l (node-left t))
     (define lc (t-chars l))
     (cond
       [(<= k lc)
        (define-values (a b) (split l k))
        (values a (join b (node-right t)))]
       [else
        (define-values (a b) (split (node-right t) (- k lc)))
        (values (join l a) b)])]))

;; The last leaf and the rest, and the first leaf and the rest.
(define (pop-last t)
  (cond [(leaf? t) (values empty-leaf t)]
        [else (let-values ([(rest lst) (pop-last (node-right t))]) (values (join (node-left t) rest) lst))]))
(define (pop-first t)
  (cond [(leaf? t) (values t empty-leaf)]
        [else (let-values ([(fst rest) (pop-first (node-left t))]) (values fst (join rest (node-right t))))]))

;; ---- editing --------------------------------------------------------------------------------------

(define (check-range who t from to)
  (define n (t-chars (rope-root t)))
  (unless (and (exact-nonnegative-integer? from) (exact-nonnegative-integer? to) (<= from to n))
    (raise-arguments-error who "the range is not inside the text" "from" from "to" to "length" n)))

;; A new text with from..to replaced by str. t is unchanged.
(define (rope-replace t from to str) (replace-range 'rope-replace t from to str))
(define (replace-range who t from to str)
  (check-range who t from to)
  (if (and (= from to) (string=? str "")) t (rope (splice (rope-root t) from to (string->bytes/utf-8 str)))))

;; The tree with from..to replaced by the bytes new. The chunks at both edges are re-chunked with
;; the new bytes, so a run of edits never leaves small chunks behind; if that is still too little,
;; one more neighbour joins it.
(define (splice root from to new)
  (define-values (left rest) (split root from))
  (define-values (_gone right) (split rest (- to from)))
  (define-values (left* lst) (pop-last left))
  (define-values (fst right*) (pop-first right))
  (define mn (rope-chunk-min))
  (let grow ([left* left*] [mid (bytes-append (leaf-bs lst) new (leaf-bs fst))] [right* right*])
    (cond
      [(and (< (bytes-length mid) mn) (not (t-empty? left*)))
       (define-values (l2 lst2) (pop-last left*))
       (grow l2 (bytes-append (leaf-bs lst2) mid) right*)]
      [(and (< (bytes-length mid) mn) (not (t-empty? right*)))
       (define-values (fst2 r2) (pop-first right*))
       (grow left* (bytes-append mid (leaf-bs fst2)) r2)]
      [else (join (join left* (build-leaves (list->vector (chunkify mid)))) right*)])))

(define (rope-insert t pos str) (replace-range 'rope-insert t pos pos str))
(define (rope-delete t from to) (replace-range 'rope-delete t from to ""))
;; a then b; the two chunks where they meet are re-chunked like an edit's.
(define (rope-append a b)
  (define at (rope-length a))
  (rope (splice (join (rope-root a) (rope-root b)) at at #"")))

;; The stretch from..to as a text of its own, which shares t's chunks but for those at its two ends; and t with from..to
;; replaced by the text new, whose chunks it shares so. Both cost about the height of the trees, whatever the length.
(define (rope-slice t from to)
  (check-range 'rope-slice t from to)
  (define-values (_before rest) (split (rope-root t) from))
  (define-values (stretch _after) (split rest (- to from)))
  (rope (seamed (seamed stretch 0) (- to from))))
(define (rope-put t from to new)
  (check-range 'rope-put t from to)
  (define-values (before rest) (split (rope-root t) from))
  (define-values (_gone after) (split rest (- to from)))
  (define middle (seamed (join before (rope-root new)) from))
  (rope (seamed (join middle after) (+ from (rope-length new)))))
;; root with the chunks that meet at `at` re-chunked, as splitting may have left them too short.
(define (seamed root at) (splice root at at #""))

;; ---- reading --------------------------------------------------------------------------------------

(define (rope-length t) (t-chars (rope-root t)))
(define (rope-byte-length t) (t-bytes (rope-root t)))
(define (rope-line-count t) (add1 (t-lines (rope-root t))))

;; Calls (f bs start end) for each leaf's byte slice inside from..to, in order.
(define (for-each-slice t from to f)
  (let walk ([n (rope-root t)] [from from] [to to])
    (when (< from to)
      (cond
        [(leaf? n)
         (define bs (leaf-bs n))
         (f bs (leaf-char->byte n from) (leaf-char->byte n to))]
        [else
         (define lc (t-chars (node-left n)))
         (when (< from lc) (walk (node-left n) from (min to lc)))
         (when (> to lc) (walk (node-right n) (max 0 (- from lc)) (- to lc)))]))))

(define (rope-ref-string t from to)
  (check-range 'rope-ref-string t from to)
  (define s
    (let within ([n (rope-root t)] [from from] [to to])
      (cond
        ;; most of what is asked for is a line or a character, in one chunk
        [(leaf? n) (bytes->string/utf-8 (leaf-bs n) #f (leaf-char->byte n from) (leaf-char->byte n to))]
        [(<= to (t-chars (node-left n))) (within (node-left n) from to)]
        [(>= from (t-chars (node-left n))) (within (node-right n) (- from (t-chars (node-left n))) (- to (t-chars (node-left n))))]
        [else
         (define out (open-output-bytes))
         (for-each-slice (rope n) from to (lambda (bs a b) (write-bytes bs out a b)))
         (bytes->string/utf-8 (get-output-bytes out #t))])))
  (unsafe-string->immutable-string! s))   ; it is new, so nobody else holds it

(define (rope->string t) (rope-ref-string t 0 (rope-length t)))
(define (rope->bytes t)
  (define out (open-output-bytes))
  (for-each-slice t 0 (rope-length t) (lambda (bs a b) (write-bytes bs out a b)))
  (get-output-bytes out #t))

;; Calls (f bs) with each chunk's own bytes, in order: no copy, so f must not change them, and they stay in this package
;; and Rally (main.rkt leaves the name out). A chunk splits no character.
(define (rope-for-each-chunk t f)
  (let walk ([n (rope-root t)])
    (cond [(leaf? n) (f (leaf-bs n))]
          [else (walk (node-left n)) (walk (node-right n))])))

;; The chunks' bytes in order (fresh copies), for a writer or a renderer that wants them.
(define (rope-chunks t)
  (define acc '())
  (for-each-slice t 0 (rope-length t) (lambda (bs a b) (set! acc (cons (subbytes bs a b) acc))))
  (reverse acc))

;; How many characters at the start and at the end a and b hold in the same chunks: (values start end), the two not
;; overlapping in either. Texts made from one another by edits share all but the chunks they changed, so this finds
;; where they differ without reading them. It goes down only where the two trees are not one and the same, so for a few
;; edits it costs about the height of the tree, and not the length of the text (rally #391).
(define (rope-shared-ends a b)
  ;; near, far: a node's halves, from the end that is walked from. as and bs: the subtrees still to compare, in order.
  (define (shared near far room)
    (define (opened ts) (list* (near (car ts)) (far (car ts)) (cdr ts)))
    (let loop ([as (list (rope-root a))] [bs (list (rope-root b))] [n 0])
      (cond
        [(or (null? as) (null? bs)) n]
        [else
         (define x (car as)) (define y (car bs))
         (define hx (t-height x)) (define hy (t-height y))
         (cond
           [(and (eq? x y) (<= (+ n (t-chars x)) room)) (loop (cdr as) (cdr bs) (+ n (t-chars x)))]
           [(and (leaf? x) (leaf? y)) n]
           ;; the taller one is opened first, since the other may be a part of it
           [else (loop (if (>= hx hy) (opened as) as) (if (>= hy hx) (opened bs) bs) n)])])))
  (define room (min (rope-length a) (rope-length b)))
  (define start (shared node-left node-right room))
  (values start (shared node-right node-left (- room start))))

(define (rope-char-ref t pos)
  (unless (and (exact-nonnegative-integer? pos) (< pos (rope-length t)))
    (raise-argument-error 'rope-char-ref "a position before the end of the text" pos))
  (string-ref (rope-ref-string t pos (add1 pos)) 0))

(define (rope-offset->byte t off)
  (check-range 'rope-offset->byte t off off)
  (let walk ([n (rope-root t)] [off off] [acc 0])
    (cond
      [(leaf? n) (+ acc (leaf-char->byte n off))]
      [else
       (define l (node-left n))
       (if (<= off (t-chars l)) (walk l off acc) (walk (node-right n) (- off (t-chars l)) (+ acc (t-bytes l))))])))

;; The line (from 1) that offset off is on.
(define (rope-offset->line t off)
  (check-range 'rope-offset->line t off off)
  (let walk ([n (rope-root t)] [off off] [acc 1])
    (cond
      [(leaf? n) (+ acc (count-newlines (leaf-bs n) 0 (leaf-char->byte n off)))]
      [else
       (define l (node-left n))
       (if (<= off (t-chars l)) (walk l off acc) (walk (node-right n) (- off (t-chars l)) (+ acc (t-lines l))))])))

(define (check-line who t line)
  (unless (and (exact-positive-integer? line) (<= line (rope-line-count t)))
    (raise-arguments-error who "no such line" "line" line "lines" (rope-line-count t))))

;; The offset where line (from 1) starts.
(define (rope-line->offset t line)
  (check-line 'rope-line->offset t line)
  (if (= line 1)
      0
      ;; Just after the (line - 1)-th newline.
      (let walk ([n (rope-root t)] [k (sub1 line)] [acc 0])
        (cond
          [(leaf? n)
           ;; The byte just after the k-th newline, then its character offset.
           (define bs (leaf-bs n))
           (define len (bytes-length bs))
           (define i (let scan ([i 0] [k k])
                       (unless (unsafe-fx< i len) (error 'rope-line->offset "a chunk's line count is wrong"))
                       (if (unsafe-fx= (unsafe-bytes-ref bs i) 10)
                           (if (unsafe-fx= k 1) (unsafe-fx+ i 1) (scan (unsafe-fx+ i 1) (unsafe-fx- k 1)))
                           (scan (unsafe-fx+ i 1) k))))
           (+ acc (if (= (leaf-chars n) (bytes-length bs)) i (count-chars bs 0 i)))]
          [else
           (define l (node-left n))
           (if (<= k (t-lines l)) (walk l k acc) (walk (node-right n) (- k (t-lines l)) (+ acc (t-chars l))))]))))

;; The offset where line ends: before its "\n" or "\r\n", or the end of the text on the last line.
(define (rope-line-end t line)
  (check-line 'rope-line-end t line)
  (cond
    [(= line (rope-line-count t)) (rope-length t)]
    [else
     (define nl (sub1 (rope-line->offset t (add1 line))))
     ;; a "\r" before the "\n" is on this line: the character there would be a "\n" were the line empty
     (if (and (> nl 0) (char=? (rope-char-ref t (sub1 nl)) #\return)) (sub1 nl) nl)]))

;; The lines that meet [from, to], as (vector line start end): what rope-offset->line, rope-line->offset and
;; rope-line-end say of each, for one reading of the stretch (not of the first line's start, which may be far back).
(define (rope-lines-in t from to)
  (check-range 'rope-lines-in t from to)
  (define first-line (rope-offset->line t from))
  (define first-start (rope-line->offset t first-line))
  ;; the lines whose break is in the stretch, the last one first, and the line and start of the one after them
  (define at from) (define line first-line) (define start first-start)
  (define return? (and (> from first-start) (char=? (rope-char-ref t (sub1 from)) #\return)))
  (define broken '())
  (for-each-slice t from to
                  (lambda (bs a b)
                    (for ([i (in-range a b)])
                      (define c (unsafe-bytes-ref bs i))
                      (when (unsafe-fx= c 10)
                        (set! broken (cons (vector line start (if return? (sub1 at) at)) broken))
                        (set! line (add1 line))
                        (set! start (add1 at)))
                      (set! return? (unsafe-fx= c 13))
                      (unless (unsafe-fx= (unsafe-fxand c #xC0) #x80) (set! at (unsafe-fx+ at 1))))))
  (reverse (cons (vector line start (rope-line-end t line)) broken)))

(define (rope-line-string t line)
  (rope-ref-string t (rope-line->offset t line) (rope-line-end t line)))

;; ---- checks for tests -----------------------------------------------------------------------------

(define (rope-depth t) (t-height (rope-root t)))
(define (rope-leaf-count t)
  (let count ([n (rope-root t)]) (if (leaf? n) (if (t-empty? n) 0 1) (+ (count (node-left n)) (count (node-right n))))))

;; Every broken invariant, as a list of strings; '() when the tree is sound. The bounds are those
;; of the chunk size in force.
(define (rope-invariant-errors t)
  (define errs '())
  (define (err! fmt . args) (set! errs (cons (apply format fmt args) errs)))
  (define root (rope-root t))
  (define single? (leaf? root))
  (let check ([n root])
    (cond
      [(leaf? n)
       (define bs (leaf-bs n))
       (unless (bytes-utf-8-length bs #f) (err! "a chunk is not UTF-8: ~e" bs))
       (unless (= (leaf-chars n) (count-chars bs 0 (bytes-length bs))) (err! "a chunk's character count is wrong"))
       (unless (= (leaf-lines n) (count-newlines bs 0 (bytes-length bs))) (err! "a chunk's line count is wrong"))
       (when (> (bytes-length bs) (rope-chunk-max)) (err! "a chunk of ~a bytes is too long" (bytes-length bs)))
       (when (and (not single?) (< (bytes-length bs) (rope-chunk-min)))
         (err! "a chunk of ~a bytes is too short" (bytes-length bs)))]
      [else
       (define l (node-left n))
       (define r (node-right n))
       (when (or (t-empty? l) (t-empty? r)) (err! "a node has an empty child"))
       (unless (<= (abs (- (t-height l) (t-height r))) 1) (err! "a node is out of balance: ~a ~a" (t-height l) (t-height r)))
       (unless (= (node-height n) (add1 (max (t-height l) (t-height r)))) (err! "a node's height is wrong"))
       (unless (= (node-chars n) (+ (t-chars l) (t-chars r))) (err! "a node's character count is wrong"))
       (unless (= (node-lines n) (+ (t-lines l) (t-lines r))) (err! "a node's line count is wrong"))
       (unless (= (node-bytes n) (+ (t-bytes l) (t-bytes r))) (err! "a node's byte count is wrong"))
       (check l)
       (check r)]))
  (remove-duplicates (reverse errs)))
