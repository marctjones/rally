#lang racket/base
;; What the readers of HTML and RTF share (html.rkt, rtf.rkt; rally #380): text gathered run by run, and what is let in.
;; Both read what another program put on the clipboard, which may be broken or made to do harm. So nothing is ever
;; fetched, only links of a few kinds are kept, and past these limits a reader answers #f: whoever pastes takes the plain
;; text then.
;;
;;   (make-runs)  (runs-char! r ch style)  (runs-string! r s style)  (runs-length r)  (runs-style r)
;;   (runs-result r)    a styled-text, or #f when it has too many ranges
;;   (pieces-result pieces)    several styled texts as one, or #f when they have too many ranges
;;   a style is an immutable hasheq of styled-text.rkt's names
(require racket/math "styled-text.rkt")
(provide make-runs runs-char! runs-string! runs-length runs-style runs-result pieces-result plain-style
         length-value rgb->string solid-color paragraph-ground
         input-limit depth-limit
         allowed-link fixed-family? windows-1252)

(define input-limit 4000000)   ; characters read
(define depth-limit 256)       ; elements or groups inside one another
(define range-limit 20000)     ; ranges with a property: each item of a list has some of its own
;; Of a text with tables, where each cell is a piece of its own. The tables' breaks are not counted: cell-limit bounds those.
(define pieces-range-limit 50000)
(define link-limit 8192)       ; characters of a link

(define plain-style (hasheq))
;; style: of the characters put last. open: key -> where its range began. ranges: the closed ones, newest first
(struct runs (out [length #:mutable] [style #:mutable] [open #:mutable] [ranges #:mutable] [count #:mutable]))
(define (make-runs) (runs (open-output-string) 0 plain-style (hasheq) '() 0))

(define (switch! r style)
  (define old (runs-style r))
  (unless (eq? old style)
    (define at (runs-length r))
    (for ([(key value) (in-hash old)] #:unless (equal? value (hash-ref style key #f)))
      (when (<= (runs-count r) range-limit)
        (set-runs-ranges! r (cons (list (hash-ref (runs-open r) key) at key value) (runs-ranges r))))
      (set-runs-count! r (add1 (runs-count r)))
      (set-runs-open! r (hash-remove (runs-open r) key)))
    (for ([(key value) (in-hash style)] #:unless (equal? value (hash-ref old key #f)))
      (set-runs-open! r (hash-set (runs-open r) key at)))
    (set-runs-style! r style)))
(define (runs-char! r ch style)
  (switch! r style)
  (write-char ch (runs-out r))
  (set-runs-length! r (add1 (runs-length r))))
(define (runs-string! r s style)
  (unless (string=? s "")
    (switch! r style)
    (write-string s (runs-out r))
    (set-runs-length! r (+ (runs-length r) (string-length s)))))
(define (runs-result r)
  (switch! r plain-style)
  (and (<= (runs-count r) range-limit)
       (styled-text (get-output-string (runs-out r)) (reverse (runs-ranges r)))))

(define (pieces-result pieces)
  (define st (styled-text-join pieces))
  (and (<= (for/sum ([r (in-list (styled-text-properties st))]) (if (eq? (caddr r) 'ends) 0 1)) pieces-range-limit) st))

;; What another program says of a paragraph or a column, in logical pixels: no more than most, and to a hundredth.
(define (length-value x [most 2000])
  (define hundredths (exact-round (* 100 (max (- most) (min most x)))))
  (if (zero? (remainder hundredths 100)) (quotient hundredths 100) (/ hundredths 100.0)))

;; A link as it may be kept, or #f: to a web page, a mail address or a telephone number. One that runs a script, opens a
;; file or means nothing outside the page it was on is left out, and its words stay.
(define (allowed-link s)
  (and (<= (string-length s) link-limit)
       (let ([link (regexp-replace* #px"^\\s+|\\s+$" s "")])
         (and (regexp-match? #rx"^(?i:https?|mailto|tel):." link)
              (not (for/or ([ch (in-string link)]) (char-iso-control? ch)))
              link))))

;; Whether a font's name, or CSS's list of them, is of one with characters of one width.
(define (fixed-family? names) (regexp-match? #rx"(?i:monospace|courier|menlo|monaco|consolas|mono(?:$|[^a-z]))" names))

;; Three numbers from 0 as "#rrggbb"; one over 255 is that.
(define (rgb->string numbers)
  (apply string-append "#" (for/list ([n (in-list numbers)]) (let ([s (number->string (min n 255) 16)]) (if (< n 16) (string-append "0" s) s)))))

;; A colour of a text as "#rrggbb", or #f for a program's own value, such as a name in its theme. One that is seen through is what it is on
;; white paper: "#aarrggbb" means another colour in CSS, and nothing in RTF.
(define (solid-color v)
  (cond
    [(not (string? v)) #f]
    [(regexp-match? #px"^#[0-9A-Fa-f]{6}$" v) (string-downcase v)]
    [(regexp-match? #px"^#[0-9A-Fa-f]{8}$" v)
     (define-values (alpha parts) (let ([parts (parts-of v 1 9)]) (values (/ (car parts) 255) (cdr parts))))
     (rgb->string (for/list ([part (in-list parts)]) (exact-round (+ (* alpha part) (* (- 1 alpha) 255)))))]
    [else #f]))
(define (parts-of s from to) (for/list ([i (in-range from to 2)]) (string->number (substring s i (+ i 2)) 16)))
;; What another program puts behind a paragraph, "#rrggbb", if it is kept: white is the page's own, and on a dark one its letters are
;; light, which styled text doesn't say.
(define (paragraph-ground color)
  (define-values (r g b) (apply values (parts-of color 1 7)))
  (and (not (string=? color "#ffffff")) (>= (+ (* 0.3 r) (* 0.59 g) (* 0.11 b)) 128) color))

;; The character of a byte from 128 to 159 in Windows' Western code page, which both formats use for them; U+FFFD for none.
(define (windows-1252 n)
  (integer->char
   (vector-ref #(8364 65533 8218 402 8222 8230 8224 8225 710 8240 352 8249 338 65533 381 65533
                 65533 8216 8217 8220 8221 8226 8211 8212 732 8482 353 8250 339 65533 382 376)
               (- n 128))))
