#lang racket/base
;; Paper size (rally #50, #96): the size a new document or a print starts with, from the user's own
;; settings. The print system is asked first: PrintCore on macOS, the default printer's options in CUPS on Linux and the
;; default printer's settings on Windows. Where it says nothing: the region on macOS; the locale's LC_PAPER on Linux
;; (glibc), then /etc/papersize, then the country; the region's paper size on Windows. Sizes are in PostScript points
;; (1/72 inch).
(require racket/contract/base racket/list racket/string racket/lazy-require "private/os.rkt")

(provide
 (struct-out paper-size)
 (contract-out
  [default-paper-size (-> paper-size?)]
  [paper-a4 paper-size?] [paper-a3 paper-size?] [paper-a5 paper-size?]
  [paper-letter paper-size?] [paper-legal paper-size?]
  [known-paper-sizes (listof paper-size?)]
  [paper-size-from-points (-> (>/c 0) (>/c 0) paper-size?)]
  [paper-size-by-name (-> (or/c symbol? string?) (or/c #f paper-size?))]
  [media-paper-size (-> string? (or/c #f paper-size?))]
  [country-paper-size (-> string? paper-size?)]
  [paper-backend? (-> any/c boolean?)]
  [make-paper-backend (-> #:name symbol? #:default-paper-size (-> paper-size?) paper-backend?)]
  [paper-backend-name (-> paper-backend? symbol?)]
  [current-paper-backend (parameter/c (or/c #f paper-backend?))]
  [system-paper-backend (-> paper-backend?)]
  [make-test-paper-backend (-> paper-size? paper-backend?)]))

(lazy-require ["private/paper-macos.rkt" (macos-paper-backend)]
              ["private/paper-windows.rkt" (windows-paper-backend)]
              ["private/paper-unix.rkt" (unix-paper-backend)])

;; name: a symbol such as 'a4 or 'letter, or 'custom; width and height in points, portrait.
(struct paper-size (name width height) #:transparent)

(define (mm n) (* n 72 (/ 1 25.4)))
(define paper-a4 (paper-size 'a4 (mm 210) (mm 297)))
(define paper-a3 (paper-size 'a3 (mm 297) (mm 420)))
(define paper-a5 (paper-size 'a5 (mm 148) (mm 210)))
(define paper-letter (paper-size 'letter 612 792))
(define paper-legal (paper-size 'legal 612 1008))
(define known-paper-sizes (list paper-a4 paper-letter paper-legal paper-a3 paper-a5))

;; The known size within 2 points (0.7 mm) of width x height, either way round, else a custom one.
;; Locales give whole millimetres: Letter is 216 x 279 mm in glibc, 1.1 points short of 792.
(define (paper-size-from-points w h)
  (define-values (pw ph) (if (<= w h) (values w h) (values h w)))
  (or (for/first ([k (in-list known-paper-sizes)]
                  #:when (and (< (abs (- (paper-size-width k) pw)) 2) (< (abs (- (paper-size-height k) ph)) 2)))
        k)
      (paper-size 'custom pw ph)))

;; By name, any case: "a4", 'Letter. /etc/papersize and CUPS spell them this way.
(define (paper-size-by-name n)
  (define s (string-downcase (string-trim (if (symbol? n) (symbol->string n) n))))
  (for/first ([k (in-list known-paper-sizes)] #:when (equal? (symbol->string (paper-size-name k)) s)) k))

;; By the name a print system has for it: "A4", "Letter", or as PWG 5101.1 writes them, which ends in the size:
;; "iso_a4_210x297mm", "na_letter_8.5x11in". CUPS may name the tray and the kind of paper too, after commas.
(define (media-paper-size s)
  (for/or ([name (in-list (string-split s ","))])
    (or (paper-size-by-name name)
        (let ([m (regexp-match #px"_([0-9]+(?:[.][0-9]+)?)x([0-9]+(?:[.][0-9]+)?)(mm|in)$" name)])
          (and m
               (let ([w (string->number (cadr m) 10 'number-or-false 'decimal-as-exact)] [h (string->number (caddr m) 10 'number-or-false 'decimal-as-exact)]
                     [points (if (equal? (cadddr m) "mm") mm (lambda (n) (* n 72)))])
                 (and (positive? w) (positive? h) (paper-size-from-points (points w) (points h)))))))))

;; Letter where CLDR's supplemental data says so (paperSize "US-Letter"), A4 everywhere else.
(define letter-countries '("BZ" "CA" "CL" "CO" "CR" "GT" "MX" "NI" "PA" "PH" "PR" "SV" "US" "VE"))
(define (country-paper-size code)
  (if (member (string-upcase code) letter-countries) paper-letter paper-a4))

(struct paper-backend (name default-paper-size))
(define (make-paper-backend #:name name #:default-paper-size f) (paper-backend name f))

(define system-backend #f)
(define (system-paper-backend)
  (unless system-backend
    (set! system-backend
          (case (platform-os)
            [(macos) (macos-paper-backend)]
            [(windows) (windows-paper-backend)]
            [else (unix-paper-backend)])))
  system-backend)

(define current-paper-backend (make-parameter #f))
(define (default-paper-size)
  ((paper-backend-default-paper-size (or (current-paper-backend) (system-paper-backend)))))

(define (make-test-paper-backend size)
  (make-paper-backend #:name 'test #:default-paper-size (lambda () size)))

(module+ test
  (require rackunit)
  (check-equal? (paper-size-from-points 595 842) paper-a4)
  (check-equal? (paper-size-from-points 792 612) paper-letter)
  (check-equal? (paper-size-name (paper-size-from-points 500 500)) 'custom)
  (check-equal? (paper-size-by-name "Letter\n") paper-letter)
  (check-false (paper-size-by-name "tabloid"))
  (check-equal? (media-paper-size "iso_a4_210x297mm") paper-a4)
  (check-equal? (media-paper-size "tray-1,na_letter_8.5x11in") paper-letter)
  (check-equal? (paper-size-name (media-paper-size "custom_x_100x150mm")) 'custom)
  (check-false (media-paper-size "auto"))
  (check-equal? (country-paper-size "us") paper-letter)
  (check-equal? (country-paper-size "DE") paper-a4))
