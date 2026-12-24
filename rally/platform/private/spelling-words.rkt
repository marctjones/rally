#lang racket/base
;; The words of a text for the spelling service, split in one way on every system (rally #97): at the word boundaries of
;; Unicode's UAX #29, of which these are the words to look up in a dictionary.
;;
;;   (word-spans text)          -> their places, (cons start end) in string positions, in order
;;   (check-words text check)   for a system's checker, which splits text in its own way: (check blanked) gets the text with
;;                              all that is in no word turned into spaces, so that nothing has moved, and answers a list of
;;                              (list start end suggestions). -> the same for whole words, one for each that it found
;;                              something in
;;   (repeated-spans text)      each word that repeats the one before it on its line ("the the"), whatever the case
;;
;; - An apostrophe or a middle dot between letters is in the word (don't, paral·lel), quotes around it are not, and a hyphen
;;   parts two. Marks and invisible format characters belong to the letter before them. A colon parts words too, as in
;;   Unicode's own locale data; only Swedish and Finnish would have it otherwise.
;; - Not looked up, though the boundaries are the same: a word with a digit, a full stop or an underscore in it (x2, example.com,
;;   e.g, file_name), and scripts written without spaces between words (Chinese, Japanese, Thai, Lao, Khmer, Burmese), whose
;;   words only a dictionary of the language could tell apart.
(require racket/contract/base racket/list racket/string)
(define position/c exact-nonnegative-integer?)
(define found/c (list/c position/c position/c (listof string?)))
(provide (contract-out
          [word-spans (-> string? (listof (cons/c position/c position/c)))]
          [check-words (-> string? (-> string? (listof found/c)) (listof found/c))]
          [repeated-spans (-> string? (listof (cons/c position/c position/c)))]
          [plain-apostrophes (-> string? string?)]
          [language->underscore (-> string? string?)]
          [language->hyphen (-> string? string?)]))

;; ---- the classes of characters ----------------------------------------------------------------------

(define unspaced-ranges
  '((#x0E00 . #x0EFF) (#x1000 . #x109F) (#x1780 . #x17FF) (#x1950 . #x19FF) (#x1A20 . #x1AAF) (#x2E80 . #x312F) (#x3190 . #x31FF)
    (#x3400 . #x4DBF) (#x4E00 . #x9FFF) (#xA9E0 . #xA9FF) (#xAA60 . #xAADF) (#xF900 . #xFAFF) (#xFF66 . #xFF9F)
    (#x1AFF0 . #x1B16F) (#x20000 . #x3FFFF)))
(define (unspaced? c)
  (define n (char->integer c))
  (and (>= n #x0E00) (for/or ([r (in-list unspaced-ranges)]) (<= (car r) n (cdr r)))))
(define (joins-before? c)      ; Extend and Format: not a character of its own
  (case (char-general-category c) [(mn mc me) #t] [(cf) (not (char=? c #\u200B))] [else #f]))
(define (letter? c)
  (and (or (char-alphabetic? c) (char=? c #\u05F3)) (not (joins-before? c)) (not (unspaced? c))))
(define (digit? c) (eq? (char-general-category c) 'nd))
(define (hebrew? c) (and (char<=? #\u05D0 c #\uFB4F) (or (char<=? c #\u05F2) (char>=? c #\uFB1D)) (letter? c)))
(define (between-letters? c) (memv c '(#\' #\u2018 #\u2019 #\. #\uFF07 #\uFF0E #\u00B7 #\u0387 #\u05F4 #\u2024 #\u2027 #\uFE52)))
(define (full-stop? c) (memv c '(#\. #\uFF0E #\u2024 #\uFE52)))
(define (joiner? c) (eq? (char-general-category c) 'pc))      ; the underscore and its like

;; ---- the words --------------------------------------------------------------------------------------

;; Where the word that starts at i ends.
(define (word-end text i)
  (define n (string-length text))
  (define (at j) (and (< j n) (string-ref text j)))
  (define (past-marks j) (let ([c (at j)]) (if (and c (joins-before? c)) (past-marks (add1 j)) j)))
  (let on ([last (at i)] [j (past-marks (add1 i))])
    (define c (at j))
    (define after (and c (past-marks (add1 j))))
    (define next (and after (at after)))
    (cond
      [(not c) j]
      [(or (letter? c) (digit? c) (joiner? c)) (on c after)]
      [(and (between-letters? c) next (letter? last) (letter? next)) (on next (past-marks (add1 after)))]
      [(and (char=? c #\") next (hebrew? last) (hebrew? next)) (on next (past-marks (add1 after)))]
      [(and (char=? c #\') (hebrew? last)) after]
      [else j])))

(define (word-spans text)
  (define n (string-length text))
  (define (looked-up? from to)
    (for/and ([c (in-string text from to)]) (not (or (digit? c) (joiner? c) (full-stop? c)))))
  (let loop ([i 0])
    (cond
      [(>= i n) '()]
      [(let ([c (string-ref text i)]) (or (letter? c) (digit? c) (joiner? c)))
       (define end (word-end text i))
       (if (looked-up? i end) (cons (cons i end) (loop end)) (loop end))]
      [else (loop (add1 i))])))

(define (repeated-spans text)
  (define spans (word-spans text))
  (define (word s) (string-foldcase (plain-apostrophes (substring text (car s) (cdr s)))))
  (define (beside? a b)
    (for/and ([c (in-string text (cdr a) (car b))]) (and (char-blank? c) #t)))
  (if (null? spans) '()
      (for/list ([a (in-list spans)] [b (in-list (cdr spans))] #:when (and (< (cdr a) (car b)) (beside? a b) (string=? (word a) (word b)))) b)))

;; ---- a system's checker -----------------------------------------------------------------------------

(define (check-words text check)
  (define spans (word-spans text))
  (define blanked (make-string (string-length text) #\space))
  (for ([s (in-list spans)]) (string-copy! blanked (car s) text (car s) (cdr s)))
  ;; the words and what was found both go from left to right
  (let loop ([spans spans] [found (if (null? spans) '() (sort (check blanked) < #:key first))])
    (cond
      [(or (null? spans) (null? found)) '()]
      [else
       (define s (car spans)) (define f (car found))
       (cond
         [(<= (second f) (car s)) (loop spans (cdr found))]
         [(<= (cdr s) (first f)) (loop (cdr spans) found)]
         [else (cons (list (car s) (cdr s) (for-word text s f)) (loop (cdr spans) found))])])))
;; What was found, as suggestions for the whole word: where it is a part of one, the rest of the word stays around each.
(define (for-word text s f)
  (if (<= (car s) (first f) (second f) (cdr s))
      (for/list ([r (in-list (third f))]) (string-append (substring text (car s) (first f)) r (substring text (second f) (cdr s))))
      '()))

(define (plain-apostrophes w) (string-replace w "\u2019" "'"))

;; "en-US" and "en_US" are the same language: BCP 47 spells it with a hyphen (Windows), Enchant and
;; macOS with an underscore.
(define (language->underscore tag) (string-replace tag "-" "_"))
(define (language->hyphen tag) (string-replace tag "_" "-"))

(module+ test
  (require rackunit)
  (define (words s) (for/list ([sp (word-spans s)]) (substring s (car sp) (cdr sp))))
  (check-equal? (words "I saw teh cat.") '("I" "saw" "teh" "cat"))
  (check-equal? (words "don't 'quoted' it’s") '("don't" "quoted" "it’s"))
  (check-equal? (words "Grüße, teh x2 a-b") '("Grüße" "teh" "a" "b"))
  (check-equal? (words "well-known paral·lel either/or yes:no") '("well" "known" "paral·lel" "either" "or" "yes" "no"))
  (check-equal? (words "see example.com, e.g. file_name 3.14 end.") '("see" "end"))
  (check-equal? (words "cafe\u0301 co\u00ADop") '("cafe\u0301" "co\u00ADop") "marks and soft hyphens are the word's")
  (check-equal? (words "日本語 text カタカナ ไทย 한국어") '("text" "한국어"))
  (check-equal? (words "צה\"ל ג'") '("צה\"ל" "ג'"))
  (check-equal? (word-spans "Grüße, teh") '((0 . 5) (7 . 10)))
  (check-equal? (repeated-spans "The the cat, cat sat\nsat 10 10 that  that") '((4 . 7) (37 . 41)))
  (check-equal? (check-words "a-teh x2" (lambda (s) (check-equal? s "a teh   ") '((2 5 ("the"))))) '((2 5 ("the"))))
  (check-equal? (check-words "o'teh ab cd" (lambda (_) '((2 5 ("the")) (6 11 ("x"))))) '((0 5 ("o'the")) (6 8 ()) (9 11 ())))
  (check-equal? (check-words "12 34" (lambda (_) (error "nothing to check"))) '())
  (check-equal? (language->hyphen "en_US") "en-US"))
