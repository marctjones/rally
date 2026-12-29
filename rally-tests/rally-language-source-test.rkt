#lang racket/base
;; A visual designer's changes to a program in the language, in the text of either notation (rally-tools/language-source.rkt, rally #597, #657):
;; what is not changed stays as it is written, comments and layout too
(require "temp.rkt" rackunit racket/file racket/list racket/runtime-path racket/string "../rally-tools/language-source.rkt")
(define-runtime-path demos "../rally-demo")
(define rhombus? (and (collection-path "rhombus" #:fail (lambda (_) #f)) #t))
(define-check (check-lines text lines)
  (unless (equal? text (string-join lines "\n")) (with-check-info (['text (unquoted-printing-string text)]) (fail-check))))
(define (find text name [n 0]) (find-piece (read-pieces text) name n))

(define s-text (string-join '("#lang rally" ";; A window" "(state n 1)   ; how many" "(window \"A\"  #:width 300" "  (column #:gap 8 ; close" "    ;; the first" "    (text   \"One\")  ; one" "    (row (text \"a\") (text \"b\"))))") "\n"))
(test-case "s-expressions"
  (define column (find s-text 'column))
  (check-equal? (map piece-name (piece-children column)) '(text row))
  (check-equal? (hash-keys (piece-options (find s-text 'window))) '(width))
  (define-values (top bottom) (split-at (string-split s-text "\n") 4))
  (check-lines (set-option s-text column 'gap "12") (append top (list "  (column #:gap 12 ; close") (cdr bottom)))
  (check-lines (set-option s-text column 'padding "4") (append top (list "  (column #:gap 8 #:padding 4 ; close") (cdr bottom)))
  (check-lines (set-option s-text (find s-text 'text 0) 'name "\"N\"") (append top (list (car bottom) (cadr bottom) "    (text   \"One\" #:name \"N\")  ; one" (last bottom))))
  (check-lines (without-option s-text column 'gap) (append top (list "  (column ; close") (cdr bottom)))
  (check-lines (with-child s-text column "(row\n  (text \"x\"))" (car (piece-children column)))
               (append top (list (car bottom) (cadr bottom) "    (row" "      (text \"x\"))" (caddr bottom) (last bottom))))
  (check-lines (with-child s-text column "(text \"end\")") (append top (take bottom 3) (list "    (row (text \"a\") (text \"b\"))" "    (text \"end\")))")))
  (check-lines (without-child s-text (find s-text 'row) (find s-text 'text 1)) (append top (take bottom 3) (list "    (row (text \"b\"))))")))
  ;; the last goes in front, and into another
  (check-lines (move-child s-text (find s-text 'row) column (find s-text 'text 0))
               (append top (list (car bottom) (cadr bottom) "    (row (text \"a\") (text \"b\"))" "    (text   \"One\")  ; one" "    ))")))      ; what closes doesn't go into the comment
  (define plain "(column\n  (text \"a\")\n  (text \"b\"))")
  (define two (string-append "#lang rally\n" plain))
  (check-equal? (without-child two (find two 'column) (find two 'text 1)) "#lang rally\n(column\n  (text \"a\"))"))

(define r-text (string-join '("#lang rally/rhombus" "// A window" "state n = 1   // how many" "window \"A\":" "  ~width: 300" "  column: // close" "    ~gap: 8" "    // the first" "    text(\"One\",   ~width: 90)  // one" "    row(text(\"a\"), text(\"b\"))") "\n"))
(when rhombus?
  (test-case "Rhombus's notation"
    (define column (find r-text 'column))
    (define all (string-split r-text "\n"))
    (define (with n . lines) (append (take all n) lines (drop all (add1 n))))
    (check-equal? (map piece-name (piece-children column)) '(text row))
    (check-lines (set-option r-text column 'gap "12") (with 6 "    ~gap: 12"))
    (check-lines (set-option r-text column 'padding "4") (with 5 "  column: // close" "    ~padding: 4"))
    (check-lines (set-option r-text (find r-text 'text 0) 'name "\"N\"") (with 8 "    text(\"One\",   ~width: 90, ~name: \"N\")  // one"))
    (check-lines (without-option r-text (find r-text 'text 0) 'width) (with 8 "    text(\"One\")  // one"))
    (check-lines (without-option r-text column 'gap) (with 6))
    (check-lines (with-child r-text column "text(\"end\")") (append all '("    text(\"end\")")))
    (check-lines (with-child r-text (find r-text 'text 0) "row()") (with 8 "    text(\"One\",   ~width: 90):" "      row()  // one"))
    (check-lines (without-child r-text (find r-text 'row) (find r-text 'text 1)) (with 9 "    row(text(\"b\"))"))
    (check-lines (move-child r-text (find r-text 'row) column (find r-text 'text 0)) (append (take all 8) (list (last all) (list-ref all 8) "")))))

;; Every program there is: each option of every piece set to what it is, and each piece taken out and put back
(define (comments text) (length (regexp-match* #rx";;|; |// " text)))
(define programs
  (for/list ([f (in-directory demos (lambda (d) #f))]) f))
(define files (append (find-files (lambda (p) (regexp-match? #rx"[.]rkt$" (path->string p))) (build-path demos "language"))
                      (if rhombus? (find-files (lambda (p) (regexp-match? #rx"[.]rhm$" (path->string p))) (build-path demos "rhombus")) '())))
(test-case "the programs of the demos"
  (for ([f files])
    (define text (file->string f))
    (when (regexp-match? #rx"^#lang rally" text)
      (let all ([ps (read-pieces text)])
        (for ([p ps])
          (for ([(name spot) (piece-options p)])
            (check-equal? (set-option text p name (substring text (vector-ref spot 2) (vector-ref spot 3))) text (format "~a ~a" f name))
            (check-equal? (comments (without-option text p name)) (- (comments text) (comments (substring text (vector-ref spot 0) (vector-ref spot 1)))) (format "~a ~a" f name)))
          (all (piece-children p)))))))
