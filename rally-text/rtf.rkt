#lang racket/base
;; Styled text to RTF and back (rally #380), as word processors and TextEdit put it on the clipboard.
;;
;;   (styled-text->rtf st)   a document, all of it ASCII
;;   (rtf->styled-text rtf)  a styled-text, or #f for what is no RTF, is past the limits of text-runs.rkt, or has text in
;;                           an East Asian code page with no Unicode beside it: the plain text says that better
;;
;; RTF is groups in braces, control words that hold to the end of their group, and characters. A group may be a
;; "destination", such as a font table or a picture, whose characters are not the document's text. Only the font table is
;; read, for which fonts have characters of one width, and a field's instruction, for where a link goes. Pictures and
;; embedded objects are passed over.
(require "styled-text.rkt" "text-runs.rkt")
(provide styled-text->rtf rtf->styled-text)

;; ---- writing --------------------------------------------------------------------------------------------------------

(define heading-sizes #(40 32 28 26 24 24))   ; in half points, by level

(define (styled-text->rtf st)
  (define out (open-output-string))
  (write-string "{\\rtf1\\ansi\\ansicpg1252\\deff0{\\fonttbl{\\f0\\fswiss\\fcharset0 Arial;}{\\f1\\fmodern\\fcharset0 Courier New;}}\\uc1\n" out)
  (for ([line (in-list (styled-text-lines st))] [i (in-naturals)])
    (unless (= i 0) (write-string "\\par\n" out))
    (define level (and (pair? line) (hash-ref (cdar line) 'heading #f)))
    (write-string "\\pard" out)
    (if level
        (fprintf out "\\outlinelevel~a{\\b\\fs~a " (sub1 level) (vector-ref heading-sizes (sub1 level)))
        (write-string "{" out))
    (for ([run (in-list line)]) (write-run (car run) (cdr run) out))
    (write-string "}" out))
  (write-string "}" out)
  (get-output-string out))

(define (write-run s style out)
  (define link (hash-ref style 'link #f))
  (when link
    (write-string "{\\field{\\*\\fldinst{HYPERLINK \"" out)
    ;; a quote or a backslash would end the address
    (for ([ch (in-string link)] #:unless (char-iso-control? ch))
      (case ch [(#\") (write-string "%22" out)] [(#\\) (write-string "%5C" out)] [else (write-rtf-char ch out)]))
    (write-string "\"}}{\\fldrslt " out))
  (write-string "{" out)
  (define words
    (for/list ([key+word (in-list '((bold . "\\b") (italic . "\\i") (underline . "\\ul") (strike . "\\strike") (code . "\\f1")))]
               #:when (hash-ref style (car key+word) #f))
      (cdr key+word)))
  (for ([word (in-list words)]) (write-string word out))
  (when (pair? words) (write-string " " out))   ; it ends the last word; with none it would be text
  (for ([ch (in-string s)]) (write-rtf-char ch out))
  (write-string "}" out)
  (when link (write-string "}}" out)))
(define (write-rtf-char ch out)
  (define code (char->integer ch))
  ;; a UTF-16 unit as the signed number RTF has it as, and what a reader without Unicode shows for it
  (define (unit n) (fprintf out "\\u~a?" (if (> n 32767) (- n 65536) n)))
  (cond [(memv ch '(#\\ #\{ #\})) (write-char #\\ out) (write-char ch out)]
        [(char=? ch #\tab) (write-string "\\tab " out)]
        [(char-iso-control? ch) (void)]
        [(< code 128) (write-char ch out)]
        [(< code 65536) (unit code)]
        [else (define above (- code 65536))
              (unit (+ #xD800 (quotient above 1024)))
              (unit (+ #xDC00 (remainder above 1024)))]))

;; ---- what holds in a group --------------------------------------------------------------------------------------------

;; into: where characters go: 'text, 'fonts (the font table), 'instruction (a field's) or 'nowhere.
;; fallback: how many characters follow a Unicode one for readers without Unicode. font: its number.
;; link: a box shared by the groups of one field, with where it goes or #f; result?: this is the field's text.
(struct group (into style hidden? fallback font link result?))
(define document-group (group 'text plain-style #f 1 #f #f #f))

;; Destinations that are not the document's text and that older programs do not mark as ones to pass over.
(define skipped-words
  (for/hash ([word (in-list '("colortbl" "stylesheet" "info" "pict" "object" "nonshppict" "header" "headerl" "headerr" "headerf" "footer" "footerl"
                              "footerr" "footerf" "footnote" "ftnsep" "ftnsepc" "ftncn" "aftnsep" "aftnsepc" "aftncn" "listtable"
                              "listoverridetable" "rsidtbl" "generator" "themedata" "colorschememapping" "latentstyles" "datastore"
                              "xmlnstbl" "filetbl" "revtbl" "private" "tc" "tcn" "xe" "txe" "rxe" "do"))])
    (values word #t)))

(define word-characters
  (hash "emdash" #\u2014 "endash" #\u2013 "bullet" #\u2022 "lquote" #\u2018 "rquote" #\u2019 "ldblquote" #\u201C "rdblquote" #\u201D
        "emspace" #\u2003 "enspace" #\u2002 "qmspace" #\u2005 "zwj" #\u200D "zwnj" #\u200C "ltrmark" #\u200E "rtlmark" #\u200F))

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

;; ---- reading --------------------------------------------------------------------------------------------------------

;; What the font table says of a font.
(struct font (fixed? charset))
(define no-font (font #f #f))

(define (rtf->styled-text s)
  (unless (string? s) (raise-argument-error 'rtf->styled-text "string?" s))
  (define start (let skip ([i 0]) (if (and (< i (string-length s)) (char-whitespace? (string-ref s i))) (skip (add1 i)) i)))
  (define head "{\\rtf")
  (and (<= (string-length s) input-limit)
       (<= (+ start (string-length head)) (string-length s))
       (string=? (substring s start (+ start (string-length head))) head)
       (read-document s start)))

(define (read-document s start)
  (define n (string-length s))
  (define runs (make-runs))
  (define fonts (make-hash))
  (define font-name (open-output-string))      ; of the font whose entry is being read
  (define instruction (open-output-string))    ; of the field whose instruction is being read
  (define document-page "CP1252")
  (define tables (make-hash))                  ; a code page's name -> its table
  (define cells 0)                             ; cells ended since the last text: a tab each, unless the row ends
  (define high #f)                             ; the first half of a character written as two UTF-16 units
  (define fall 0)                              ; characters still to pass over after a Unicode one

  (define (font-of g) (hash-ref fonts (group-font g) no-font))
  (define (style-of g)
    (define style (group-style g))
    (define coded (if (font-fixed? (font-of g)) (hash-set style 'code #t) style))
    (define link (and (group-result? g) (group-link g) (unbox (group-link g))))
    (if link (hash-set coded 'link link) coded))
  ;; the style a group had last, made once: its characters come one at a time
  (define styled-group #f)
  (define styled-link #f)
  (define styled plain-style)
  (define (text-style g)
    (define link (and (group-link g) (unbox (group-link g))))
    (unless (and (eq? g styled-group) (eq? link styled-link))
      (set! styled-group g)
      (set! styled-link link)
      (set! styled (style-of g)))
    styled)

  (define (put-char! g ch)
    (case (group-into g)
      [(text)
       (unless (or (group-hidden? g) (and (char-iso-control? ch) (not (memv ch '(#\tab #\newline)))))
         (runs-string! runs (make-string cells #\tab) plain-style)
         (set! cells 0)
         (runs-char! runs ch (if (char=? ch #\newline) plain-style (text-style g))))]
      [(fonts)
       (cond [(char=? ch #\;)
              (define name (get-output-string font-name))
              (open-font-name!)
              (when (fixed-family? name) (update-font! g (lambda (f) (font #t (font-charset f)))))]
             [else (write-char ch font-name)])]
      [(instruction) (write-char ch instruction)]
      [else (void)]))
  (define (open-font-name!) (set! font-name (open-output-string)))
  (define (update-font! g f) (when (group-font g) (hash-set! fonts (group-font g) (f (font-of g)))))
  ;; A character that a reader without Unicode shows is passed over after the Unicode one that it stands for.
  (define (character! g ch)
    (cond [(> fall 0) (set! fall (sub1 fall))]
          [else (put-char! g ch)]))
  (define (unicode-unit! g unit)
    (define first-half high)
    (set! high #f)
    (cond [(<= #xD800 unit #xDBFF) (set! high unit)]
          [(<= #xDC00 unit #xDFFF)
           (when first-half (put-char! g (integer->char (+ 65536 (* 1024 (- first-half #xD800)) (- unit #xDC00)))))]
          [else (put-char! g (integer->char unit))])
    (set! fall (group-fallback g)))
  ;; Whether the byte could be read.
  (define (byte! g b)
    (cond
      [(> fall 0) (set! fall (sub1 fall)) #t]
      [(not (eq? (group-into g) 'text)) (when (< b 128) (put-char! g (integer->char b))) #t]
      [(< b 128) (put-char! g (integer->char b)) #t]
      [(and (= b #xB7) (eqv? (font-charset (font-of g)) 2)) (put-char! g #\u2022) #t]   ; the Symbol font's bullet
      [else
       (define name (or (charset-page (font-charset (font-of g))) document-page))
       (define table (hash-ref! tables name (lambda () (page-table name))))
       (and table (begin (put-char! g (vector-ref table (- b 128))) #t))]))
  (define (new-line! g) (unless (group-hidden? g) (put-char! g #\newline)))

  ;; g after the control word, with its number or #f. starred?: \* stood before it, so what is not known is passed over.
  (define (control g word num starred?)
    (define on? (not (eqv? num 0)))
    (define (with key value) (struct-copy group g [style (if value (hash-set (group-style g) key value) (hash-remove (group-style g) key))]))
    (case (group-into g)
      [(nowhere) g]
      [(fonts)
       (case word
         [("f") (open-font-name!) (let ([in-font (struct-copy group g [font num])]) (update-font! in-font values) in-font)]
         [("fmodern") (update-font! g (lambda (f) (font #t (font-charset f)))) g]
         [("fprq") (when (eqv? num 1) (update-font! g (lambda (f) (font #t (font-charset f))))) g]
         [("fcharset") (update-font! g (lambda (f) (font (font-fixed? f) num))) g]
         [else (if starred? (struct-copy group g [into 'nowhere]) g)])]
      [else
       (case word
         [("par" "line" "sect" "page" "column") (new-line! g) g]
         [("tab") (put-char! g #\tab) g]
         [("cell" "nestcell") (set! cells (add1 cells)) g]
         [("row" "nestrow") (set! cells 0) (new-line! g) g]
         [("u") (when num (unicode-unit! g (bitwise-and num #xFFFF))) g]
         [("uc") (struct-copy group g [fallback (max 0 (min 100 (or num 1)))])]
         [("b") (with 'bold on?)]
         [("i") (with 'italic on?)]
         [("strike" "striked") (with 'strike on?)]
         [("ulnone") (with 'underline #f)]
         [("ul" "uld" "uldb" "ulw" "ulth" "uldash" "uldashd" "uldashdd" "ulwave") (with 'underline on?)]
         [("v" "deleted") (struct-copy group g [hidden? on?])]
         [("plain")
          (define level (hash-ref (group-style g) 'heading #f))
          (struct-copy group g [style (if level (hasheq 'heading level) plain-style)] [hidden? #f] [font #f])]
         [("f") (struct-copy group g [font num])]
         [("pard") (with 'heading #f)]
         [("outlinelevel") (with 'heading (and num (<= 0 num 5) (add1 num)))]
         [("ansicpg") (when num (set! document-page (format "CP~a" num))) g]
         [("mac") (set! document-page "MACINTOSH") g]
         [("pc") (set! document-page "CP437") g]
         [("pca") (set! document-page "CP850") g]
         [("fonttbl") (struct-copy group g [into 'fonts])]
         [("field") (struct-copy group g [link (box #f)] [result? #f])]
         [("fldinst") (set! instruction (open-output-string)) (struct-copy group g [into 'instruction])]
         [("fldrslt") (struct-copy group g [result? #t])]
         [else
          (define ch (hash-ref word-characters word #f))
          (cond [ch (put-char! g ch) g]
                [(or starred? (hash-ref skipped-words word #f)) (struct-copy group g [into 'nowhere])]
                [else g])])]))
  ;; What is left when inner ends inside outer.
  (define (close! inner outer)
    (when (and (eq? (group-into inner) 'instruction) (not (eq? (group-into outer) 'instruction)) (group-link inner))
      (define m (regexp-match #rx"HYPERLINK +\"([^\"]*)\"" (get-output-string instruction)))
      (set-box! (group-link inner) (and m (allowed-link (cadr m))))))

  ;; at: the index in s. g: what holds there, in the groups `around`, the innermost first, depth of them
  (let loop ([at start] [g document-group] [around '()] [depth 0] [starred? #f])
    (define (finish) (runs-result runs))
    (cond
      [(> depth depth-limit) #f]
      [(>= at n) (finish)]
      [else
       (define ch (string-ref s at))
       (define next (if (< (add1 at) n) (string-ref s (add1 at)) #\nul))
       (define (on [after (add1 at)] [g g]) (loop after g around depth #f))
       (case ch
         [(#\{) (set! fall 0) (loop (add1 at) g (cons g around) (add1 depth) #f)]
         [(#\})
          (set! fall 0)
          (cond [(null? around) (finish)]
                [else
                 (close! g (car around))
                 (if (null? (cdr around)) (finish) (loop (add1 at) (car around) (cdr around) (sub1 depth) #f))])]
         [(#\return #\newline #\nul) (loop (add1 at) g around depth starred?)]
         [(#\\)
          (cond
            [(letter? next)
             (define word-end (let scan ([i (add1 at)]) (if (and (< i n) (letter? (string-ref s i))) (scan (add1 i)) i)))
             (define-values (num num-end) (read-number s word-end n))
             (define after (if (and (< num-end n) (char=? (string-ref s num-end) #\space)) (add1 num-end) num-end))
             (define word (if (<= (- word-end at) 33) (substring s (add1 at) word-end) ""))
             (set! fall 0)
             (if (equal? word "bin")
                 (on (min n (+ after (max 0 (or num 0)))))   ; bytes that are no RTF
                 (on after (control g word num starred?)))]
            [else
             (define after (min n (+ at 2)))
             (case next
               [(#\')
                (define b (and (<= (+ at 4) n) (hex-digit (string-ref s (+ at 2))) (hex-digit (string-ref s (+ at 3)))
                               (+ (* 16 (hex-digit (string-ref s (+ at 2)))) (hex-digit (string-ref s (+ at 3))))))
                (cond [(not b) (on after)]
                      [(byte! g b) (on (+ at 4))]
                      [else #f])]
               [(#\*) (loop after g around depth #t)]
               [(#\\ #\{ #\}) (character! g next) (on after)]
               [(#\~) (character! g #\u00A0) (on after)]
               [(#\_) (character! g #\u2011) (on after)]
               [(#\newline #\return) (when (eq? (group-into g) 'text) (new-line! g)) (on after)]
               [else (on after)])])]
         [else (character! g ch) (on)])])))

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
