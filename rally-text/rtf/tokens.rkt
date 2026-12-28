#lang racket/base
;; RTF as tokens: braces, control words, characters and bytes, and the code pages that bytes are of.
(require "../text-runs.rkt")
(provide page-table charset-page next-token)

;; ---- code pages -----------------------------------------------------------------------------------------------------

;; A code page as the characters of its bytes from 128 on, or #f for one of several bytes a character and one unknown.
(define (page-table name)
  (cond
    [(equal? name "CP1252") (for/vector ([b (in-range 128 256)]) (if (< b 160) (windows-1252 b) (integer->char b)))]
    [(member name '("CP932" "CP936" "CP949" "CP950" "CP1361" "CP65001")) #f]
    [(bytes-open-converter name "UTF-8")
     => (lambda (converter)
          (begin0 (for/vector ([b (in-range 128 256)])
                    (define-values (converted _used status) (bytes-convert converter (bytes b)))
                    (define s (bytes->string/utf-8 converted #\uFFFD))
                    (if (and (eq? status 'complete) (= (string-length s) 1)) (string-ref s 0) #\uFFFD))
                  (bytes-close-converter converter)))]
    [else #f]))
;; A font's \fcharset as a code page's name; #f: the document's own.
(define (charset-page charset)
  (case charset
    [(0 2) "CP1252"] [(77) "MACINTOSH"] [(128) "CP932"] [(129) "CP949"] [(130) "CP1361"] [(134) "CP936"] [(136) "CP950"]
    [(161) "CP1253"] [(162) "CP1254"] [(163) "CP1258"] [(177) "CP1255"] [(178) "CP1256"] [(186) "CP1257"] [(204) "CP1251"]
    [(222) "CP874"] [(238) "CP1250"]
    [else #f]))

;; ---- reading: tokens ------------------------------------------------------------------------------------------------

;; What stands at `at` in s, which has n characters: its kind, up to two values, and the index after it, which is never more than n.
;;   'open, 'close     a brace                    'star     \*: what the next word is of may be passed over
;;   'word word num    a control word, with its number or #f      'char ch    a character
;;   'byte b           a character as a byte of a code page       'line      a line's end, written as a backslash and a line break
;;   'data             bytes that are no RTF      'blank    nothing      'unknown    an escape that is none
(define (next-token s at n)
  (define ch (string-ref s at))
  (define next (if (< (add1 at) n) (string-ref s (add1 at)) #\nul))
  (define after (min n (+ at 2)))
  (case ch
    [(#\{) (values 'open #f #f (add1 at))]
    [(#\}) (values 'close #f #f (add1 at))]
    [(#\return #\newline #\nul) (values 'blank #f #f (add1 at))]
    [(#\\)
     (case next
       [(#\')
        (define-values (high low) (if (<= (+ at 4) n) (values (hex-digit (string-ref s (+ at 2))) (hex-digit (string-ref s (+ at 3)))) (values #f #f)))
        (if (and high low) (values 'byte (+ (* 16 high) low) #f (+ at 4)) (values 'unknown #f #f after))]
       [(#\*) (values 'star #f #f after)]
       [(#\\ #\{ #\}) (values 'char next #f after)]
       [(#\~) (values 'char #\u00A0 #f after)]
       [(#\_) (values 'char #\u2011 #f after)]
       [(#\newline #\return) (values 'line #f #f after)]
       [else (if (letter? next) (word-token s at n) (values 'unknown #f #f after))])]
    [else (values 'char ch #f (add1 at))]))
(define (word-token s at n)
  (define word-end (let scan ([i (add1 at)]) (if (and (< i n) (letter? (string-ref s i))) (scan (add1 i)) i)))
  (define-values (num num-end) (read-number s word-end n))
  (define after (if (and (< num-end n) (char=? (string-ref s num-end) #\space)) (add1 num-end) num-end))
  (define word (if (<= (- word-end at) 33) (substring s (add1 at) word-end) ""))
  (if (string=? word "bin")
      (values 'data #f #f (min n (+ after (max 0 (or num 0)))))
      (values 'word word num after)))

(define (letter? ch) (or (char<=? #\a ch #\z) (char<=? #\A ch #\Z)))
(define (digit? ch) (char<=? #\0 ch #\9))
(define (hex-digit ch)
  (cond [(digit? ch) (- (char->integer ch) 48)]
        [(char<=? #\a (char-downcase ch) #\f) (- (char->integer (char-downcase ch)) 87)]
        [else #f]))
;; The number of a control word that starts at `at`, or #f, and the index after it. No word has more than ten digits.
(define (read-number s at n)
  (define minus? (and (< (add1 at) n) (char=? (string-ref s at) #\-) (digit? (string-ref s (add1 at)))))
  (define from (if minus? (add1 at) at))
  (define end (let scan ([i from]) (if (and (< i n) (< (- i from) 10) (digit? (string-ref s i))) (scan (add1 i)) i)))
  (if (= end from)
      (values #f at)
      (let ([num (string->number (substring s from end) 10)]) (values (if minus? (- num) num) end))))
