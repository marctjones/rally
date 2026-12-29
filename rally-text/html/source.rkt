#lang racket/base
;; The characters of an HTML page: names, attributes and entities read from an index on. None of it matches a regexp from the middle of the
;; page, which would cost as much as the rest of it is long.
(require racket/string "../text-runs.rkt")
(provide letter? starts? after-string after-element read-name read-attributes decoded read-entity)

;; ---- the source's characters ----------------------------------------------------------------------------------------

(define (letter? ch) (or (char<=? #\a ch #\z) (char<=? #\A ch #\Z)))
(define (blank? ch) (memv ch '(#\space #\tab #\newline #\return #\page)))
(define (starts? s at n what)
  (define end (+ at (string-length what)))
  (and (<= end n) (for/and ([a (in-string s at end)] [b (in-string what)]) (char=? (char-downcase a) b))))
;; The index after the next `what` from at on, or the end.
(define (after-string s at n what)
  (define first-char (string-ref what 0))
  (let loop ([i at])
    (cond [(>= i n) n]
          [(and (char=? (string-ref s i) first-char) (starts? s i n what)) (+ i (string-length what))]
          [else (loop (add1 i))])))
(define (after-element s at n name) (after-string s (after-string s at n (string-append "</" name)) n ">"))

(define (read-name s at n)
  (define end (let loop ([i at]) (if (and (< i n) (not (blank? (string-ref s i))) (not (memv (string-ref s i) '(#\> #\/)))) (loop (add1 i)) i)))
  (values (string-downcase (substring s at end)) end))

;; The attributes that matter, by name; whether the tag closes itself; and the index after it.
(define (read-attributes s at n)
  (let loop ([at at] [found (hasheq)] [slash? #f])
    (cond
      [(>= at n) (values found slash? n)]
      [else
       (define ch (string-ref s at))
       (cond
         [(char=? ch #\>) (values found slash? (add1 at))]
         [(char=? ch #\/) (loop (add1 at) found #t)]
         [(blank? ch) (loop (add1 at) found slash?)]
         [else
          (define name-end
            (let name ([i (add1 at)]) (if (and (< i n) (not (blank? (string-ref s i))) (not (memv (string-ref s i) '(#\= #\> #\/)))) (name (add1 i)) i)))
          (define (skip i) (if (and (< i n) (blank? (string-ref s i))) (skip (add1 i)) i))
          (define equals (skip name-end))
          (define key (for/first ([key (in-list '(href dir style start value type colspan rowspan span width height align valign bgcolor
                                                  list-level list-marker list-format list-start indent-start))]
                                  [word (in-list '("href" "dir" "style" "start" "value" "type" "colspan" "rowspan" "span" "width" "height" "align" "valign" "bgcolor"
                                                   "data-list-level" "data-list-marker" "data-list-format" "data-list-start" "data-indent-start"))]
                                  #:when (and (= (- name-end at) (string-length word)) (starts? s at n word)))
                        key))
          (define (keep from to) (if (and key (not (hash-has-key? found key))) (hash-set found key (decoded s from to)) found))
          (cond
            [(and (< equals n) (char=? (string-ref s equals) #\=))
             (define start (skip (add1 equals)))
             (define quote-char (and (< start n) (memv (string-ref s start) '(#\" #\')) (string-ref s start)))
             (define from (if quote-char (add1 start) start))
             (define to (let value ([i from])
                          (cond [(>= i n) n]
                                [(if quote-char (char=? (string-ref s i) quote-char) (or (blank? (string-ref s i)) (char=? (string-ref s i) #\>))) i]
                                [else (value (add1 i))])))
             (loop (if quote-char (min n (add1 to)) to) (keep from to) #f)]
            [else (loop name-end found #f)])])])))
;; s from from to to, with its entities replaced.
(define (decoded s from to)
  (define out (open-output-string))
  (let loop ([at from])
    (when (< at to)
      (define ch (string-ref s at))
      (cond [(char=? ch #\&) (define-values (ch after) (read-entity s at to)) (write-char ch out) (loop after)]
            [else (write-char ch out) (loop (add1 at))])))
  (get-output-string out))

;; The character that the & at `at` starts, and the index after it. An & that starts none stands for itself.
(define (read-entity s at n)
  (define (literal) (values #\& (add1 at)))
  (define (digits from radix)
    (define end (let loop ([i from]) (if (and (< i n) (< i (+ from 8)) (string->number (string (string-ref s i)) radix)) (loop (add1 i)) i)))
    (if (= end from)
        (literal)
        (values (code->char (string->number (substring s from end) radix)) (after-semicolon s end n))))
  (define from (add1 at))
  (cond
    [(starts? s from n "#x") (digits (+ from 2) 16)]
    [(starts? s from n "#") (digits (add1 from) 10)]
    [else
     (define end (let loop ([i from]) (if (and (< i n) (< i (+ from 8)) (let ([ch (string-ref s i)]) (or (letter? ch) (char<=? #\0 ch #\9)))) (loop (add1 i)) i)))
     (define code (hash-ref entities (substring s from end) #f))
     (if code (values (integer->char code) (after-semicolon s end n)) (literal))]))
(define (after-semicolon s at n) (if (and (< at n) (char=? (string-ref s at) #\;)) (add1 at) at))
(define (code->char code)
  (cond [(<= 128 code 159) (windows-1252 code)]
        [(or (= code 0) (<= #xD800 code #xDFFF) (> code #x10FFFF)) #\uFFFD]
        [else (integer->char code)]))

;; Those of Latin-1, from 160 on, and the ones that word processors write besides. Any other stays as it is written.
(define latin-1-names
  (string-split
   (string-append
    "nbsp iexcl cent pound curren yen brvbar sect uml copy ordf laquo not shy reg macr deg plusmn sup2 sup3 acute micro para middot cedil "
    "sup1 ordm raquo frac14 frac12 frac34 iquest Agrave Aacute Acirc Atilde Auml Aring AElig Ccedil Egrave Eacute Ecirc Euml Igrave Iacute "
    "Icirc Iuml ETH Ntilde Ograve Oacute Ocirc Otilde Ouml times Oslash Ugrave Uacute Ucirc Uuml Yacute THORN szlig agrave aacute acirc "
    "atilde auml aring aelig ccedil egrave eacute ecirc euml igrave iacute icirc iuml eth ntilde ograve oacute ocirc otilde ouml divide "
    "oslash ugrave uacute ucirc uuml yacute thorn yuml")))
(define entities
  (for/fold ([table (hash "amp" 38 "lt" 60 "gt" 62 "quot" 34 "apos" 39
                          "OElig" 338 "oelig" 339 "Scaron" 352 "scaron" 353 "Yuml" 376 "fnof" 402 "circ" 710 "tilde" 732
                          "ensp" 8194 "emsp" 8195 "thinsp" 8201 "zwnj" 8204 "zwj" 8205 "lrm" 8206 "rlm" 8207 "ndash" 8211 "mdash" 8212
                          "lsquo" 8216 "rsquo" 8217 "sbquo" 8218 "ldquo" 8220 "rdquo" 8221 "bdquo" 8222 "dagger" 8224 "Dagger" 8225
                          "bull" 8226 "hellip" 8230 "permil" 8240 "prime" 8242 "Prime" 8243 "lsaquo" 8249 "rsaquo" 8250 "euro" 8364
                          "trade" 8482 "larr" 8592 "uarr" 8593 "rarr" 8594 "darr" 8595 "harr" 8596 "minus" 8722 "infin" 8734
                          "ne" 8800 "le" 8804 "ge" 8805)])
            ([name (in-list latin-1-names)] [code (in-naturals 160)])
    (hash-set table name code)))
