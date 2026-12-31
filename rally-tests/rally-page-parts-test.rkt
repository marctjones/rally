#lang racket/base
;; What a page says that its parts are (drawing/page-structure.rkt, rally #766), which a PDF tells screen readers, and photos in it as their files (#763).
;; That the file says it is tested in native/rally-skia/src/tests.rs.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list racket/match racket/string "../rally/main.rkt" "../rally/draw.rkt" "../rally/print.rkt"
         (only-in "../rally/grid.rkt" grid-view grid-source) "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt" (only-in "../rally-text/table-text.rkt" styled-text-document)
         (only-in "../rally/private/windows/pages.rkt" paginate-text) "../rally/private/tree/floating.rkt" "../rally/private/tree/text-decoration.rkt" "../rally/private/mechanisms/page-layout.rkt" (only-in "../rally/private/drawing/print-page.rkt" marked-page-parts)
         "../rally/private/drawing/page-structure.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) (only-in "../rally/private/drawing/gfx.rkt" current-picture-decoder read-picture-apart)
         (only-in "../rally/private/drawing/shaped-text.rkt" shaped-text-runs))

;; What the pages say, as (kind child ...): a child is a part or the words in it, each on its own; alt and spans are after the kind when there are any.
;; -> that, and the words that are only decoration
(define (told pages)
  (define words (make-hasheq)) (define aside '())
  (define (say! p s) (unless (string=? (string-trim s) "") (if p (hash-update! words p (lambda (l) (cons (string-trim s) l)) '()) (set! aside (cons s aside)))))
  (for ([p (in-list pages)])
    (define g (make-gfx (print-page-width p) (print-page-height p) 1 #:marking (make-marking)))
    ((print-page-draw p) g)
    (let walk ([ops (recorded g)] [now #f] [letters '()])
      (for ([op (in-list ops)])
        (match op
          [(vector 'part 'decoration inner) (walk inner #f '())]
          [(vector 'part of inner) (walk inner of '())]
          [(vector 'letters l inner) (walk inner now l)]
          [(vector 'text shaped _ ...)
           (define s (string-append* (map styled-run-text (shaped-text-runs shaped))))
           (define ends (append (map car letters) (list (string-length s))))
           (say! now (substring s 0 (car ends)))
           (for ([l (in-list letters)] [to (in-list (cdr ends))]) (say! (or (cdr l) now) (substring s (car l) (max to (car l)))))]
          [(vector _ ... (? list? inner)) #:when (andmap vector? inner) (walk inner now letters)]
          [_ (void)]))))
  (define numbered (parts-numbered (append-map marked-page-parts pages)))
  (define (inside over) (filter (lambda (p) (eq? (part-over p) over)) (map car numbered)))
  (define (tree p)
    (append (list (part-kind p)) (if (part-alt p) (list (list 'alt (part-alt p))) '()) (if (part-scope p) (list (part-scope p)) '())
            (if (= 1 (part-columns p)) '() (list (part-columns p))) (remove-duplicates (reverse (hash-ref words p '()))) (map tree (inside p))))
  (values (map tree (inside #f)) (reverse aside)))
(define (parts-of pages) (define-values (tree _aside) (told pages)) tree)

(define (flatten-parts t) (cons t (append-map flatten-parts (filter (lambda (x) (and (pair? x) (not (eq? (car x) 'alt)))) (cdr t)))))
(define red (render-picture 20 20 (lambda (g) (fill-rect! g "red" 0 0 20 20))))

(test-case "a tree's titles, words, pictures and lists are what they are"
  (define pages
    (paginate #:paper '(300 . 500) #:margins 40 #:footer (lambda (n _count) (text (format "page ~a" n)))
      (column #:gap 8 (text "Report" #:style-class 'title) (text "Part" #:style-class 'subtitle) (text "Some words")
              (image red #:name "A red square") (image red) (checkbox "Agreed" #:checked? #t)
              (list-view #:source (list-source '("one" "two") #:key values) #:row (lambda (i _chosen?) (text i)) #:height 80))))
  (define-values (tree aside) (told pages))
  (check-equal? (take tree 4) '((H1 "Report") (H2 "Part") (P "Some words") (Figure (alt "A red square"))))
  (check-match tree (list _ _ _ _ `(P (alt ,(? (lambda (s) (string-contains? s "Agreed")))) "Agreed") `(L (LI (LBody . ,_)) (LI (LBody . ,_)))))
  (check-equal? aside '("page 1")))

(define (rich html)
  (define d (styled-text-document (html->styled-text html #:rich? #t)))
  (make-editor-state (rope->string (rich-text-rope d)) #:properties (rich-text-properties d) #:extensions (list (rich-text-extension))))
(define paper (page-setup #:paper '(300 . 200) #:margins 40 #:header (lambda (n _count) (format "head ~a" n))))

(test-case "a document's headings, lists and links"
  (define-values (tree aside)
    (told (paginate-text (rich (string-append "<h1>The <a href='https://example.com/x'>first</a> one</h1><p>Read <a href='https://example.com/'>this</a> <a href='javascript:x'>not</a></p>"
                                              "<ul><li>One<ul><li>Inner</li></ul></li><li>Two</li></ul><p>Between</p><ol><li>Again</li></ol>")) paper)))
  (check-match tree
    `((H1 (Span "The") (Link "first") (Span "one")) (P "Read" "not" (Link "this"))
      (L (LI (Lbl ,_) (LBody "One" (L (LI (Lbl ,_) (LBody "Inner"))))) (LI (Lbl ,_) (LBody "Two")))
      (P "Between") (L (LI (Lbl "1.") (LBody "Again")))))
  (check-equal? (remove-duplicates (map string-trim aside)) (for/list ([n (in-range 1 (add1 (length aside)))]) (format "head ~a" n))))

(test-case "a paragraph that goes over pages is one, and so is a table, whose first rows are read once"
  (define many (string-append* (for/list ([_ 200]) "words ")))
  (define rows (string-append* (for/list ([i 20]) (format "<tr><td>a~a</td><td>b~a</td></tr>" i i))))
  (define pages (paginate-text (rich (format "<p>~a</p><table><thead><tr><th>Name</th><th>Age</th></tr></thead>~a<tr><td colspan=2>All</td></tr></table><p>End</p>" many rows)) paper))
  (check-true (> (length pages) 3))
  (define-values (tree aside) (told pages))
  (check-match tree (list `(P . ,_) `(Table (TR (TH column (P "Name")) (TH column (P "Age"))) (TR (TD (P "a0")) (TD (P "b0"))) . ,_) '(P "End")))
  (check-equal? (length (cadr tree)) 23)
  (check-equal? (last (cadr tree)) '(TR (TD 2 (P "All"))))
  (check-not-false (member "Name" (map string-trim aside)) "the row that stands again is decoration"))

(test-case "a note at a page's foot, a picture in the line and one beside the text"
  (define noted (make-editor-state "Words\nMore\uFFFC\n" #:extensions (list (rich-text-extension))
                                   #:properties (property-set-put (property-set-put empty-property-set 0 1 'foot 'one) 10 11 'floating 'side)))
  (define pages
    (paginate-text noted (page-setup #:paper '(300 . 300) #:margins 40 #:foot (lambda (_name) "The note"))
                   #:floating (lambda (_name) (floating (inline-image red #:description "Beside") #:stands 'beside))
                   #:decorations (list (decoration-set (list (replace-range 2 3 (inline-image red #:description "Inside")) (replace-range 7 8 (inline-image red #:description "")))))))
  (define tree (parts-of pages))
  (define all (append-map flatten-parts tree))
  (check-not-false (member '(Figure (alt "Beside")) tree))
  (check-match (findf (lambda (p) (eq? (car p) 'P)) tree) `(P ,_ ... (Figure (alt "Inside"))))
  (check-equal? (count (lambda (p) (eq? (car p) 'Figure)) all) 2 "one without a description is decoration")
  (check-not-false (member '(Note (P "The note")) tree)))

(test-case "a grid is a table"
  (define tree (parts-of (paginate (grid-view #:source (grid-source #:rows (lambda () 2) #:columns (lambda () 2) #:cell (lambda (r c) (if (and (= r 0) (= c 1)) "" (format "~a~a" r c)))) #:height 120) #:paper '(400 . 300) #:margins 20)))
  (check-equal? tree '((Table (TR (TD) (TH column "A") (TH column "B")) (TR (TH row "1") (TD "00") (TD)) (TR (TH row "2") (TD "10") (TD "11"))))))
(test-case "a list with columns is a table, its headings first and a cell for each column"
  (define tree (parts-of (paginate (list-view #:source (list-source '(("one" "1") ("two" "")) #:label car #:cells cdr #:key car) #:columns '(("Name" #f) ("Count" 80)) #:height 120) #:paper '(400 . 300) #:margins 20)))
  (check-equal? tree '((Table (TR (TH column "Name") (TH column "Count")) (TR (TD "one") (TD "1")) (TR (TD "two") (TD))))))

(test-case "a page of a program's own is a paragraph beside others, and nothing is marked in a document of such alone"
  (define own (print-page 100 100 (lambda (g) (draw-text-layout! g (lay-out-text (list (styled-run "Own" (font #:size 12) "black"))) 10 10))))
  (check-regexp-match #rx#"/S /P" (pages->pdf (list own (car (paginate (text "Words")))) #:title "T"))
  (check-false (regexp-match? #rx#"StructTreeRoot" (pages->pdf (list own)))))

(test-case "what a PDF says of itself"
  (define file (pages->pdf (paginate (text "Words")) #:title "Title" #:author "Someone" #:subject "Why" #:language "en-CA" #:created (seconds->date 0 #f)))
  (for ([s '(#"/Title (Title)" #"/Author (Someone)" #"/Subject (Why)" #"/Lang (en-CA)" #"/CreationDate (D:1970")]) (check-regexp-match (regexp-quote s) file)))

(test-case "a photo is in a PDF as its file, and a stranger's as a new one"
  (define noise (pixels->picture 200 200 (apply bytes (for*/list ([i 40000] [c 4]) (if (= c 3) 255 (quotient (* 255 (modulo (* i (+ c 3)) 97)) 97))))))
  (define file (write-picture noise 'jpeg))
  (define (pdf-of p) (pages->pdf (paginate (image p #:name "A photo"))))
  (check-regexp-match (byte-regexp (regexp-quote file)) (pdf-of (read-picture file)))
  (check-equal? (read-picture file) (read-picture file))
  (define asked 0)
  (define apart (parameterize ([current-picture-decoder (lambda (bs _most) (set! asked (add1 asked)) (read-picture bs))]) (read-picture-apart file)))
  (check-equal? asked 1)
  (define page (pdf-of apart))
  (check-false (regexp-match? (regexp-quote file) page))
  (check-regexp-match #rx#"/DCTDecode" page)
  (check-false (regexp-match? #rx#"/DCTDecode" (pdf-of noise)) "a picture that was no photo loses nothing"))
