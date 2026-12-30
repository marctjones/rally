#lang racket/base
;; Plain text out of an article's wikitext, enough for reading and quoting: its sections, and the sources beside the words that rest on them.
;; It is no full parser. What it doesn't know it leaves out or leaves as it stands.
(require racket/contract/base racket/list racket/match racket/string)
(provide (contract-out [struct section ([title string?] [text string?])]                       ; text: a source stands in it as MARK number MARK
                       [read-article (-> string? (values (listof section?) (vectorof string?)))]  ; the first section is the beginning
                       [number-sources (-> string? (vectorof string?) (values string? (listof string?)))]
                       [sources-inline (-> string? (vectorof string?) string?)]))
(struct section (title text) #:transparent)
(define mark #px"\uE000(\\d+)\uE001")

(define (read-article wikitext)
  (define-values (body raw) (take-sources (regexp-replace* #rx"<!--.*?-->" wikitext "")))
  (define parts (regexp-split #px"\n(?===[^=])" (string-append "\n" body)))
  (define sections
    (for/list ([p (in-list parts)] [i (in-naturals)])
      (match (regexp-match #px"^==\\s*([^\n]*?)\\s*==[^\n]*(?:\n|$)" p)
        [(list all title) (section (plain title) (plain (substring p (string-length all))))]
        [_ (section "Beginning" (plain p))])))
  (values (filter (lambda (s) (and (non-empty-string? (section-text s)) (not (member (section-title s) '("References" "External links" "See also"))))) sections)
          (for/vector ([r (in-list raw)]) (string-replace (plain r) "\n" " "))))

;; Each <ref> becomes a mark with its number. One with a name is told once and used in several places.
(define (take-sources s)
  (define ref #px"<ref([^>]*?)/>|<ref([^>]*)>(.*?)</ref>")
  (define (name-of attributes) (match (regexp-match #px"name\\s*=\\s*(?:\"([^\"]*)\"|'([^']*)'|([^\\s/>]+))" (or attributes "")) [(list _ a b c) (or a b c)] [_ #f]))
  (define all (regexp-match* ref s #:match-select values))
  (define told (for/hash ([m (in-list all)] #:when (and (fourth m) (name-of (third m)))) (values (name-of (third m)) (fourth m))))
  (define (text-of m) (or (fourth m) (hash-ref told (name-of (second m)) "a source that the article names and doesn't give")))
  (define texts (remove-duplicates (map text-of all)))
  (values (regexp-replace* ref s (lambda m (format "\uE000~a\uE001" (index-of texts (text-of m))))) texts))

(define (plain s)
  (let* ([s (until-same (lambda (s) (regexp-replace* #px"\\[\\[([^\\[\\]]*)\\]\\]" s link)) s)]
         [s (until-same (lambda (s) (regexp-replace* #px"\\{\\{([^{}]*)\\}\\}" s template)) s)]
         [s (regexp-replace* #px"\\[(https?://[^\\s\\]]+)\\s+([^\\]]+)\\]" s "\\2 (\\1)")]
         [s (regexp-replace* #px"'{2,}" s "")]
         [s (regexp-replace* #px"</?[a-zA-Z][^>]*>" s "")]
         [s (for/fold ([s s]) ([e '(("&nbsp;" . " ") ("&ndash;" . "–") ("&mdash;" . "—") ("&amp;" . "&") ("&lt;" . "<") ("&gt;" . ">") ("&quot;" . "\"") ("\t" . " ") ("\uE002" . "|"))]) (string-replace s (car e) (cdr e)))]
         [s (regexp-replace* #px"(?m:^===+\\s*(.*?)\\s*===+\\s*$)" s "## \\1")]
         [s (regexp-replace* #px"\\p{Cf}|\r" s "")]
         [s (regexp-replace* #px"(?m:[ \u00A0]+$)" s "")])
    (string-trim (regexp-replace* #px"\n\\s*\n+" s "\n\n"))))
(define (until-same f s) (define n (f s)) (if (equal? n s) s (until-same f n)))
(define (link _ inside)
  (define parts (string-split inside "|" #:trim? #f))
  (cond [(null? parts) ""] [(regexp-match? #px"^(?i:file|image|category):" (car parts)) ""] [else (string-trim (last parts) ":" #:right? #f)]))
(define (template _ inside)
  (define parts (map string-trim (string-split inside "|" #:trim? #f)))
  (define name (if (null? parts) "" (string-downcase (car parts))))
  (define-values (named plain-ones) (partition (lambda (p) (regexp-match? #px"^[\\w -]+\\s*=" p)) (if (null? parts) '() (cdr parts))))
  (define fields (for/list ([p (in-list named)]) (match (regexp-match #px"^([^=]*?)\\s*=\\s*(.*)$" p) [(list _ k v) (cons k v)] [_ (cons "" "")])))
  (define (field . ks) (for/or ([k (in-list ks)]) (match (assoc k fields) [(cons _ (? non-empty-string? v)) v] [_ #f])))
  (define first-one (if (pair? plain-ones) (car plain-ones) ""))
  (cond
    [(equal? name "!") "\uE002"]
    [(regexp-match? #rx"^cite|^citation$" name)
     (string-join (filter values (list (and (equal? name "cite q") (format "The source that Wikidata has as ~a" first-one)) (field "last" "last1" "author" "author1") (field "title") (field "website" "work" "journal" "magazine" "publisher") (field "date" "year") (field "url")
                                       (and (field "quote") (format "It says: ~a" (field "quote"))))) ". ")]
    [(string-prefix? name "infobox")
     (string-append* (for/list ([f (in-list fields)] #:when (and (non-empty-string? (cdr f)) (not (regexp-match? #rx"logo|image|caption" (car f))))) (format "- ~a: ~a\n" (car f) (string-replace (cdr f) "\n" "; "))))]
    [(regexp-match? #rx"^start date" name) (string-join plain-ones "-")]
    [(member name '("snd" "spaced ndash")) " – "] [(member name '("yes" "no" "partial")) (if (equal? first-one "") name first-one)]
    [(member name '("url" "refn" "nowrap" "which" "dubious span" "efn" "lang")) (if (null? plain-ones) "" (last plain-ones))]
    [(equal? name "as of") (string-append "As of " (string-join plain-ones "-"))]
    [(member name '("citation needed" "better source needed" "primary sources" "primary source inline" "dead link")) (format "[~a]" name)]
    [else ""]))

(define (number-sources text sources)
  (define used (remove-duplicates (regexp-match* mark text #:match-select cadr)))
  (values (regexp-replace* mark text (lambda (_ n) (format "[~a]" (add1 (index-of used n)))))
          (for/list ([n (in-list used)] [i (in-naturals 1)]) (format "[~a] ~a" i (vector-ref sources (string->number n))))))
(define (sources-inline text sources) (regexp-replace* mark text (lambda (_ n) (format " [source: ~a]" (vector-ref sources (string->number n))))))
