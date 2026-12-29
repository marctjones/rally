#lang racket/base
;; An RTF document read into styled text, a token at a time.
(require racket/list "../text-runs.rkt" "../lists.rkt"
         "tokens.rkt" "group.rkt" "lists.rkt" "body.rkt")
(provide (struct-out font) rtf->styled-text read-rtf)

;; ---- reading --------------------------------------------------------------------------------------------------------

;; What the font table says of a font.
(struct font (fixed? charset))
(define no-font (font #f #f))

(define (rtf->styled-text s #:rich? [rich? #f]) (read-rtf s rich?))
(define (read-rtf s rich?)
  (unless (string? s) (raise-argument-error 'rtf->styled-text "string?" s))
  (define start (let skip ([i 0]) (if (and (< i (string-length s)) (char-whitespace? (string-ref s i))) (skip (add1 i)) i)))
  (define head "{\\rtf")
  (and (<= (string-length s) input-limit)
       (<= (+ start (string-length head)) (string-length s))
       (string=? (substring s start (+ start (string-length head))) head)
       (or (and rich? (let ([st (let/ec stop (read-document s start (lambda () (stop #f))))]) (and st (without-needless-starts st))))
           (read-document s start #f))))

;; ---- reading: the document --------------------------------------------------------------------------------------------

(define (read-document s start too-large)
  (define n (string-length s))
  (define b (new-body too-large))
  (define colors '())                          ; the colour table, the last one first
  (define color #f)                            ; the entry that is read: a list of red, green and blue, or #f
  (define fonts (make-hash))
  (define font-name (open-output-string))      ; of the font whose entry is being read
  (define instruction (open-output-string))    ; of the field whose instruction is being read
  (define document-page "CP1252")
  (define lists (new-list-table))
  (define counted (new-counting))
  (define level-text '())                      ; of the level of a list that is read, the last character first
  (define tables (make-hash))                  ; a code page's name -> its table
  (define tabs 0)                              ; cells ended since the last text: a tab each, unless the row ends
  (define high #f)                             ; the first half of a character written as two UTF-16 units
  (define fall 0)                              ; characters still to pass over after a Unicode one

  (define (font-of g) (hash-ref fonts (group-font g) no-font))
  ;; the style a group had last, made once: its characters come one at a time
  (define styled-group #f)
  (define styled-link #f)
  (define styled plain-style)
  (define (text-style g)
    (define link (and (group-link g) (unbox (group-link g))))
    (unless (and (eq? g styled-group) (eq? link styled-link))
      (define coded (if (font-fixed? (font-of g)) (hash-set (group-style g) 'code #t) (group-style g)))
      (set! styled-group g)
      (set! styled-link link)
      (set! styled (if (and link (group-result? g)) (hash-set coded 'link link) coded)))
    styled)

  (define (plain-of g) (without (group-attributes g) reading-keys))
  ;; line?: of a line break, that the paragraph goes on after it
  (define (put-char! g ch [line? #f])
    (case (group-into g)
      [(text)
       (unless (or (group-hidden? g) (and (char-iso-control? ch) (not (memv ch '(#\tab #\newline)))))
         (define style (cond [(not (char=? ch #\newline)) (text-style g)] [too-large (settled! (group-attributes g) lists counted line?)] [else plain-style]))
         (body-char! b ch tabs style (plain-of g) (group-in-table? g))
         (set! tabs 0))]
      [(colors)
       (when (char=? ch #\;)
         (when (< (length colors) 1000) (set! colors (cons (and color (rgb->string color)) colors)))
         (set! color #f))]
      [(fonts)
       (cond [(char=? ch #\;)
              (define name (get-output-string font-name))
              (open-font-name!)
              (when (fixed-family? name) (fix-font! g))]
             [else (write-char ch font-name)])]
      [(instruction) (write-char ch instruction)]
      [(level) (when (< (length level-text) 100) (set! level-text (cons ch level-text)))]
      [else (void)]))
  (define (open-font-name!) (set! font-name (open-output-string)))
  (define (update-font! g f) (when (group-font g) (hash-set! fonts (group-font g) (f (font-of g)))))
  (define (fix-font! g) (update-font! g (lambda (f) (font #t (font-charset f)))))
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
  (define (byte! g byte)
    (cond
      [(> fall 0) (set! fall (sub1 fall)) #t]
      [(not (eq? (group-into g) 'text)) (when (< byte 128) (put-char! g (integer->char byte))) #t]
      [(< byte 128) (put-char! g (integer->char byte)) #t]
      [(and (= byte #xB7) (eqv? (font-charset (font-of g)) 2)) (put-char! g #\u2022) #t]   ; the Symbol font's bullet
      [else
       (define name (or (charset-page (font-charset (font-of g))) document-page))
       (define table (hash-ref! tables name (lambda () (page-table name))))
       (and table (begin (put-char! g (vector-ref table (- byte 128))) #t))]))
  (define (new-line! g [line? #f]) (unless (group-hidden? g) (put-char! g #\newline line?)))

  ;; g after the control word, with its number or #f. starred?: \* stood before it, so what is not known is passed over.
  (define (control g word num starred?)
    (case (group-into g)
      [(nowhere) g]
      [(colors) (color-word! word num) g]
      [(lists) (case word
                 [("leveltext") (set! level-text '()) (struct-copy group g [into 'level])]
                 [("levelnumbers" "listname" "liststylename" "listpicture") (struct-copy group g [into 'nowhere])]
                 [else (list-word! lists word num) g])]
      [(level) (when (string=? word "u") (text-word! g word num)) g]
      [(fonts) (font-word g word num starred?)]
      [else
       (when too-large (cell-line-word! b word num (lambda () (color-at num))))
       (cond [(formatted g word num)]
             [(member word '("brdrcf" "cbpat")) (colored g word (color-at num))]
             [(into-word g word)]
             [(text-word! g word num) g]
             [(or starred? (hash-ref skipped-words word #f)) (struct-copy group g [into 'nowhere])]
             [else g])]))
  (define (color-at num) (and num (< 0 num (length colors)) (list-ref colors (- (length colors) num 1))))
  (define (colored g word color)
    (define a (group-attributes g))
    (define ground (and color (paragraph-ground color)))
    (cond [(string=? word "brdrcf") (borders g (lambda (width _color) (and width (bordered width color))))]
          [else (struct-copy group g [attributes (if ground (hash-set a 'background ground) (hash-remove a 'background))])]))
  (define (color-word! word num)
    (define at (case word [("red") 0] [("green") 1] [("blue") 2] [else #f]))
    (when at (set! color (list-set (or color '(0 0 0)) at (max 0 (min 255 (or num 0)))))))
  (define (font-word g word num starred?)
    (case word
      [("f") (open-font-name!) (let ([in-font (struct-copy group g [font num])]) (update-font! in-font values) in-font)]
      [("fmodern") (fix-font! g) g]
      [("fprq") (when (eqv? num 1) (fix-font! g)) g]
      [("fcharset") (update-font! g (lambda (f) (font (font-fixed? f) num))) g]
      [else (if starred? (struct-copy group g [into 'nowhere]) g)]))
  ;; A word that says what the group's characters are, or #f.
  (define (into-word g word)
    (case word
      [("colortbl") (struct-copy group g [into (if too-large 'colors 'nowhere)])]
      [("listtable" "listoverridetable") (struct-copy group g [into (if too-large 'lists 'nowhere)])]
      [("listtext") (and too-large (struct-copy group g [into 'nowhere]))]
      [("fonttbl") (struct-copy group g [into 'fonts])]
      [("field") (struct-copy group g [link (box #f)] [result? #f])]
      [("fldinst") (set! instruction (open-output-string)) (struct-copy group g [into 'instruction])]
      [("fldrslt") (struct-copy group g [result? #t])]
      [else #f]))
  ;; Whether it is a word that stands for text, or says something of a row or of the document.
  (define (text-word! g word num)
    (case word
      [("par" "sect" "page" "column") (new-line! g) #t]
      [("line") (new-line! g #t) #t]
      [("tab") (put-char! g #\tab) #t]
      [("u") (when num (unicode-unit! g (bitwise-and num #xFFFF))) #t]
      [("cell" "nestcell")
       (cond [(not (and too-large (string=? word "cell"))) (set! tabs (add1 tabs))]
             [else (set! tabs 0)
                   (unless (group-hidden? g)
                     (open-table! b (plain-of g))
                     (close-cell! b (settled! (group-attributes g) lists counted #f)))])
       #t]
      [("row" "nestrow")
       (set! tabs 0)
       (cond [(not (and too-large (string=? word "row"))) (new-line! g)]
             [(body-rows b) (close-row! b (plain-of g))])
       #t]
      [("trowd" "trhdr" "trpaddt" "trpaddr" "trpaddb" "trpaddl" "trrh" "trleft" "trgaph" "trqc" "trqr") (row-word! b word num) #t]
      [("clvertalt" "clvertalc" "clvertalb" "clpadt" "clpadr" "clpadb" "clpadl") (cell-word! b word num) #t]
      [("clvmgf" "clmgf") #t]
      [("clvmrg") (set-body-below?! b #t) #t]
      [("clmrg") (set-body-beside?! b #t) #t]
      [("clcbpat") (cell-fill! b (and num (>= num 0) (< num (length colors)) (list-ref colors (- (length colors) num 1)))) #t]
      [("cellx") (edge! b (or num 0)) #t]
      [("ansicpg") (when num (set! document-page (format "CP~a" num))) #t]
      [("mac") (set! document-page "MACINTOSH") #t]
      [("pc") (set! document-page "CP437") #t]
      [("pca") (set! document-page "CP850") #t]
      [else
       (define ch (hash-ref word-characters word #f))
       (when ch (put-char! g ch))
       (and ch #t)]))
  ;; What is left when inner ends inside outer.
  (define (close! inner outer)
    (case (group-into inner)
      [(level) (level-shows! lists (reverse level-text)) (set! level-text '())]
      [(lists) (when (eq? (group-into outer) 'lists) (list-done! lists))]
      [else (void)])
    (when (and (eq? (group-into inner) 'instruction) (not (eq? (group-into outer) 'instruction)) (group-link inner))
      (define m (regexp-match #rx"HYPERLINK +\"([^\"]*)\"" (get-output-string instruction)))
      (set-box! (group-link inner) (and m (allowed-link (cadr m))))))

  ;; at: the index in s. g: what holds there, in the groups `around`, the innermost first, depth of them
  (let loop ([at start] [g document-group] [around '()] [depth 0] [starred? #f])
    (define (finish) (body-result b (plain-of g)))
    (cond
      [(> depth depth-limit) #f]
      [(>= at n) (finish)]
      [else
       (define-values (kind value num after) (next-token s at n))
       (define (on [g g]) (loop after g around depth #f))
       (case kind
         [(char) (character! g value) (on)]
         [(word) (set! fall 0) (on (control g value num starred?))]
         [(open) (set! fall 0) (loop after g (cons g around) (add1 depth) #f)]
         [(close)
          (set! fall 0)
          (when (pair? around) (close! g (car around)))
          (if (or (null? around) (null? (cdr around)))
              (finish)
              (loop after (car around) (cdr around) (sub1 depth) #f))]
         [(byte) (and (byte! g value) (on))]
         [(line) (when (eq? (group-into g) 'text) (new-line! g)) (on)]
         [(star) (loop after g around depth #t)]
         [(blank) (loop after g around depth starred?)]
         [(data) (set! fall 0) (on)]
         [else (on)])])))
