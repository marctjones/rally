#lang racket/base
;; A shelf of a few Wikipedia articles with their history, and what Wikidata says of the same things. An UNOFFICIAL copy: what is signed is
;; that this shelf hands on what the API gave it, and not that Wikipedia, its authors or the Wikimedia Foundation said so.
;; The articles are not in this repository. They are read from a folder: rev/*.json, the API's answers with several revisions of an article
;; each (prop=revisions, formatversion=2), and wikidata.json, a short form of the Wikidata items.
;;
;;   sections-site   each section of an article is an item by itself, with a new version only when that section changed
;;   pages-site      the same words as whole articles, each revision a version of the page, as a website or its Markdown gives them
(require racket/contract/base racket/file racket/list racket/match racket/string json "item.rkt" "sign.rkt" "library.rkt" "publish.rkt" "wikitext.rkt")
(provide (contract-out [sections-site (-> path-string? secret? library?)] [pages-site (-> path-string? secret? library?)] [wikipedia-name string?]
                       [differences (-> (listof string?) (listof string?) (listof string?))]))
(define wikipedia-name "wikipedia-copy.example")
(define about
  "This is an unofficial copy of a few articles of the English Wikipedia, made for a trial. It is not run, checked or approved by the Wikimedia Foundation or by Wikipedia's authors. The signature says only that the copy was not changed after this shelf made it.\nThe articles are by their authors, whom each article's history names, under CC BY-SA 4.0. Each item's Source is the revision it was made from. The copy leaves out pictures, layout and links to other articles.\nWhat comes from Wikidata is in the public domain (CC0).\n")

(struct revision (id date user comment size sections sources) #:transparent)
(struct article (title path revisions facts) #:transparent)      ; the oldest revision first

(define (slug s) (string-trim (regexp-replace* #px"[^a-z0-9]+" (string-downcase s) "-") "-"))
(define (read-articles folder)
  (define facts (call-with-input-file (build-path folder "wikidata.json") read-json))
  (for/list ([f (in-list (sort (directory-list (build-path folder "rev") #:build? #t) string<? #:key path->string))])
    (define page (first (hash-ref (hash-ref (call-with-input-file f read-json) 'query) 'pages)))
    (define title (hash-ref page 'title))
    (article title (string-append "/" (slug title))
             (reverse (for/list ([r (in-list (hash-ref page 'revisions))])
                        (define-values (sections sources) (read-article (hash-ref (hash-ref (hash-ref r 'slots) 'main) 'content)))
                        (revision (hash-ref r 'revid) (hash-ref r 'timestamp) (hash-ref r 'user "a hidden name") (string-normalize-spaces (show-hidden (hash-ref r 'comment ""))) (hash-ref r 'size) sections sources)))
             (hash-ref facts (string->symbol title)))))

(define (source-of r) (format "https://en.wikipedia.org/w/index.php?oldid=~a" (revision-id r)))
(define (comment-of r) (if (equal? "" (revision-comment r)) "none" (revision-comment r)))
(define (one-line s [most 150]) (define t (string-normalize-spaces (regexp-replace* #px"\\[\\d+\\]|\uE000\\d+\uE001|(?m:^- .*$)|(?m:^#+ )" s ""))) (cond [(equal? t "") "A list."] [(> (string-length t) most) (string-append (string-trim (substring t 0 most)) "…")] [else t]))
(define (text-of r s)
  (define-values (text sources) (number-sources (section-text s) (revision-sources r)))
  (if (null? sources) text (string-append text "\n\nSources:\n" (string-join sources "\n"))))
(define (whole r)
  (define marked (string-join (for/list ([s (in-list (revision-sections r))]) (if (equal? "Beginning" (section-title s)) (section-text s) (format "# ~a\n~a" (section-title s) (section-text s)))) "\n\n"))
  (define-values (text sources) (number-sources marked (revision-sources r)))
  (string-append text "\n\n# References\n" (string-join sources "\n")))

;; What went and what came, line by line. Of a long line only the part that differs is given, with a little around it.
(define (differences old new)
  (define a (list->vector old)) (define b (list->vector new)) (define n (vector-length a)) (define m (vector-length b))
  (define table (make-vector (* (add1 n) (add1 m)) 0))
  (define (at i j) (vector-ref table (+ j (* i (add1 m)))))
  (for* ([i (in-range (sub1 n) -1 -1)] [j (in-range (sub1 m) -1 -1)])
    (vector-set! table (+ j (* i (add1 m))) (if (equal? (vector-ref a i) (vector-ref b j)) (add1 (at (add1 i) (add1 j))) (max (at (add1 i) j) (at i (add1 j))))))
  (define (out went came)
    (define k (min (length went) (length came)))
    (append (append* (for/list ([o (in-list (take (reverse went) k))] [c (in-list (take (reverse came) k))]) (shorten o c)))
            (for/list ([o (in-list (drop (reverse went) k))]) (string-append "- " o)) (for/list ([c (in-list (drop (reverse came) k))]) (string-append "+ " c))))
  (let loop ([i 0] [j 0] [went '()] [came '()])
    (cond [(and (= i n) (= j m)) (out went came)]
          [(and (< i n) (< j m) (equal? (vector-ref a i) (vector-ref b j))) (append (out went came) (loop (add1 i) (add1 j) '() '()))]
          [(and (< i n) (or (= j m) (>= (at (add1 i) j) (at i (add1 j))))) (loop (add1 i) j (cons (vector-ref a i) went) came)]
          [else (loop i (add1 j) went (cons (vector-ref b j) came))])))
(define (shorten o c)
  (define around 80)
  (define least (min (string-length o) (string-length c)))
  (define before (for/first ([i (in-range (add1 least))] #:when (or (= i least) (not (char=? (string-ref o i) (string-ref c i))))) i))
  (define after (for/first ([i (in-range (add1 (- least before)))] #:when (or (= i (- least before)) (not (char=? (string-ref o (- (string-length o) i 1)) (string-ref c (- (string-length c) i 1)))))) i))
  (define (part s) (define from (max 0 (- before around))) (define to (min (string-length s) (+ (- (string-length s) after) around)))
    (string-append (if (> from 0) "…" "") (substring s from to) (if (< to (string-length s)) "…" "")))
  (list (string-append "- " (part o)) (string-append "+ " (part c))))
(define (lines-of r) (append* (for/list ([s (in-list (revision-sections r))]) (cons (string-append "# " (section-title s)) (filter non-empty-string? (string-split (sources-inline (section-text s) (revision-sources r)) "\n"))))))
(define (change-text r before)
  (define d (differences (lines-of before) (lines-of r)))
  (format "Revision ~a of ~a, by ~a.\nEdit summary: ~a\nThe revision before: ~a of ~a, by ~a.\n\n~a\n" (revision-id r) (revision-date r) (revision-user r) (comment-of r) (revision-id before) (revision-date before) (revision-user before)
          (if (null? d) "No word that this copy keeps was changed: only markup, templates, links, pictures or the list of further reading." (string-join d "\n"))))
(define (history-line r before more) (format "- ~a  ~a  ~a  ~a bytes~a. Edit summary: ~a~a" (revision-id r) (revision-date r) (revision-user r) (revision-size r)
                                             (if before (let ([d (- (revision-size r) (revision-size before))]) (format " (~a~a)" (if (> d 0) "+" "") d)) "") (comment-of r) more))

(define (copy-site folder secret sections?)
  (define lib (new-library wikipedia-name secret))
  (define (add! path type title abstract body date source #:facts? [facts? #f] #:own? [own? #f])
    (set! lib (put lib secret path type title abstract (show-hidden body) #:date date #:author (cond [own? "The demo that made this copy"] [facts? "Wikidata's contributors"] [else "Wikipedia's authors, named in the article's history"])
                   #:license (if (or own? facts?) "CC0-1.0" "CC-BY-SA-4.0")
                   #:origin (if (or own? (equal? "menu" type)) "operator" "third-party") #:source source #:usage "train-ai=y, search=y")))
  (define articles (read-articles folder))
  (define now "2026-12-30T11:50:00Z")
  (for ([a (in-list articles)])
    (match-define (article title path revisions facts) a)
    (define newest (last revisions))
    (define (place s) (string-append path "/" (slug (section-title s))))
    ;; each section by itself: a version for each revision that changed it. told: which revision made which versions
    (define told
      (for/fold ([told (hash)] [texts (hash)] #:result told) ([r (in-list revisions)])
        (define here (for/hash ([s (in-list (revision-sections r))]) (values (place s) (cons (section-title s) (text-of r s)))))
        (define changed
          (append (for/list ([s (in-list (revision-sections r))] #:unless (equal? (hash-ref here (place s)) (hash-ref texts (place s) #f))) (cons (place s) (hash-ref here (place s))))
                  (for/list ([(p old) (in-hash texts)] #:unless (or (hash-has-key? here p) (not (cdr old)))) (cons p (cons (car old) #f)))))
        (when sections?
          (for ([c (in-list changed)])
            (match-define (list* p t text) c)
            (add! p "text" (format "~a: ~a" title t) (if text (one-line text) "No longer a section of the article.") (or text (format "Since revision ~a the article has no section with this name. The versions before are still here." (revision-id r))) (revision-date r) (source-of r))))
        (values (hash-set told (revision-id r) (for/list ([c (in-list changed)]) (format "~a version ~a" (substring (car c) (add1 (string-length path))) (if sections? (item-version (edition-item (library-newest lib (car c)))) 0))))
                (for/fold ([texts texts]) ([c (in-list changed)]) (hash-set texts (car c) (cdr c))))))
    (unless sections? (for ([r (in-list revisions)]) (add! (string-append path "/article") "text" title (one-line (section-text (first (revision-sections r)))) (whole r) (revision-date r) (source-of r))))
    (define pairs (for/list ([r (in-list (cdr revisions))] [before (in-list revisions)]) (cons r before)))
    (define (change-place r) (format "~a/changes/~a" path (revision-id r)))
    (for ([p (in-list pairs)]) (add! (change-place (car p)) "text" (format "~a: what revision ~a changed" title (revision-id (car p))) (format "~a, by ~a: ~a" (substring (revision-date (car p)) 0 10) (revision-user (car p)) (one-line (comment-of (car p)) 100)) (change-text (car p) (cdr p)) (revision-date (car p)) (source-of (car p))))
    (define (more r n) (if sections? (match (hash-ref told (revision-id r)) ['() ". No section here changed"] [l (format ". Made: ~a" (string-join l ", "))]) (format ". Here version ~a of the article" n)))
    (add! (string-append path "/history") "text" (format "~a: history" title) (format "The last ~a revisions: when, by whom and why." (length revisions))
          (string-append (format "The newest first. What a revision changed is at ~a/changes/ID, but for the oldest here.\n" path)
                         (string-join (reverse (for/list ([r (in-list revisions)] [before (in-list (cons #f revisions))] [n (in-naturals 1)]) (history-line r before (more r n)))) "\n"))
          (revision-date newest) (format "https://en.wikipedia.org/w/index.php?title=~a&action=history" (string-replace title " " "_")))
    (add! (string-append path "/wikidata") "record" (format "~a in Wikidata" title) (hash-ref facts 'description)
          (record-of* (hash-ref facts 'lines)) (hash-ref facts 'modified) (format "https://www.wikidata.org/w/index.php?title=~a&oldid=~a" (hash-ref facts 'id) (hash-ref facts 'revision)) #:facts? #t)
    (add! path "menu" title (one-line (section-text (first (revision-sections newest))))
          (apply menu-of (append (if sections? (map place (revision-sections newest)) (list (string-append path "/article"))) (list '(head . "About it") (string-append path "/history") (string-append path "/wikidata"))))
          (revision-date newest) (source-of newest)))
  (add! "/about" "text" "About this copy" "Unofficial, made for a trial. Whose words these are, and under which license." about now #f #:own? #t)
  (add! "/" "menu" "A few Wikipedia articles (unofficial copy)" "Five articles about licenses, with their last revisions and their Wikidata items."
        (apply menu-of (append (map article-path articles) (list "/about"))) now #f #:own? #t)
  lib)
(define (record-of* lines) (apply record-of (for/list ([l (in-list lines)]) (list (first l) "text" (show-hidden (second l))))))
(define (sections-site folder secret) (copy-site folder secret #t))
(define (pages-site folder secret) (copy-site folder secret #f))
;; racket wikipedia.rkt FOLDER    serves both on this computer, and prints the key of each
(module+ main
  (require racket/cmdline "action.rkt" "doors.rkt")
  (define folder (command-line #:program "wikipedia" #:args (folder) folder))
  (define no-desk (new-desk (lambda (_) "Nothing can be asked for here.")))
  (for ([make (in-list (list sections-site pages-site))] [port '(7084 7085)] [what '("by sections" "whole pages")])
    (define secret (new-secret))
    (define lib (make folder secret))
    (open-http (lambda (token) (and (not token) lib)) no-desk port)
    (printf "~a: http://127.0.0.1:~a/  key ~a\n" what port (public-key secret)))
  (flush-output)
  (with-handlers ([exn:break? void]) (sync never-evt)))
