#lang racket/base
;; The same items as each kind of reader wants them. All of it is made from the items, and none of it is signed: whoever wants to be sure
;; takes the item itself, at PATH@VERSION.item, and its signature, at PATH@VERSION.minisig.
(require racket/contract/base racket/date racket/list racket/match racket/string "item.rkt" "library.rkt" "action.rkt")
(provide
 (contract-out
  [gemtext (-> library? item? string?)] [markdown (-> library? item? string?)] [html (-> library? item? string?)]
  [list-gemtext (-> string? string? (listof item?) string?)] [list-markdown (-> string? string? (listof item?) string?)] [list-html (-> string? string? (listof item?) string?)]
  [gopher-menu (-> library? item? port/c string?)] [gopher-list (-> (listof item?) port/c string?)] [gopher-text (-> item? string?)]
  [gopher-attributes (-> item? port/c string?)] [gopher-all-attributes (-> library? item? port/c string?)]
  [page-links (parameter/c (listof (cons/c string? string?)))]                               ; address and words, at the top of each page beside Start
  [full-html (-> item? bytes? string?)] [page (-> string? string? string?)] [escape (-> string? string?)]
  [size-words (-> item? string?)]))
(define port/c (integer-in 1 65535))

(define (field i n) (item-field i n))
(define (day i) (substring (field i "Date") 0 10))
(define (size-words i) (define n (bytes-length (item-bytes i))) (if (< n 1024) (format "~a bytes" n) (format "~a KB" (quotient (+ n 1023) 1024))))
;; what a line tells before it is followed
(define (what i)
  (string-join (append (list (item-type i) (size-words i) (format "version ~a" (item-version i)) (day i))
                       (if (equal? "third-party" (field i "Origin")) (list "passed on from somebody else") '())
                       (if (field i "Full") (list (format "PAID, the whole is ~a bytes" (field i "Full-size"))) '())
                       (if (equal? "retracted" (field i "State")) (list "RETRACTED") '())
                       (if (equal? "action" (item-type i)) (list (format "effect: ~a" (field i "Effect"))) '()))
               ", "))
(define (about i)
  (append (list (cons "Author" (field i "Author")) (cons "Origin" (if (equal? "operator" (field i "Origin")) "this site" "somebody else; this site only passes it on"))
                (cons "Version" (format "~a, ~a" (item-version i) (field i "Date"))) (cons "License" (field i "License")))
          (for/list ([n '("Usage" "Quote" "Offer" "Full" "Source" "Previous" "Correction" "Effect" "Goes-to" "Undo")] #:when (field i n)) (cons n (field i n)))
          (if (equal? "current" (field i "State")) '() (list (cons "State" (string-upcase (field i "State")))))
          (list (cons "Digest" (item-digest i)))))
(define page-links (make-parameter '()))
;; an older version says so, wherever it is read, and what was wrong with it
(define (newer lib i)
  (define n (library-newest lib (item-path i)))
  (and n (> (item-version (edition-item n)) (item-version i))
       (format "THIS IS AN OLD VERSION. Version ~a took its place on ~a.~a" (item-version (edition-item n)) (day (edition-item n))
               (string-append* (for/list ([e (in-list (reverse (library-history lib (item-path i))))] #:when (and (> (item-version (edition-item e)) (item-version i)) (field (edition-item e) "Correction")))
                                 (format " Corrected: ~a" (field (edition-item e) "Correction")))))))
(define (body i) (show-hidden (item-body i)))
(define (exact i) (format "~a@~a" (item-path i) (item-version i)))

;; ---- gemtext and Markdown. A menu in Markdown is an llms.txt
(define ((lined title-of entry-of) lib i)
  (string-join
   (append (list (title-of (field i "Title") (field i "Abstract"))) (cond [(newer lib i) => list] [else '()])
           (if (equal? "menu" (item-type i))
               (append* (for/list ([l (in-list (menu-lines lib i))])
                          (match l [(heading w) (list "" (format "## ~a" w) "")] [(note w) (list w)] [(entry e) (list (entry-of e))] [(outside a w) (list (entry-of l))])))
               (list (body i)))
           (list "" (string-join (for/list ([p (in-list (about i))]) (format "~a: ~a" (car p) (cdr p))) "\n") ""))
   "\n"))
(define gem-entry (match-lambda [(outside a w) (format "=> ~a ~a" a w)] [e (format "=> ~a ~a (~a)\n~a" (item-path e) (field e "Title") (what e) (field e "Abstract"))]))
(define (md-words s) (regexp-replace* #rx"[][\\\\<>`*_]" s "\\\\&"))
(define (md-path i) (if (equal? "/" (item-path i)) "/llms.txt" (string-append (item-path i) ".md")))
(define md-entry (match-lambda [(outside a w) (format "- [~a](~a)" (md-words w) a)] [e (format "- [~a](~a): ~a. ~a" (md-words (field e "Title")) (md-path e) (what e) (md-words (field e "Abstract")))]))
(define (gem-title t a) (format "# ~a\n\n~a\n" t a))
(define (md-title t a) (format "# ~a\n\n> ~a\n" (md-words t) (md-words a)))
(define gemtext (lined gem-title gem-entry))
(define markdown (lined md-title md-entry))
(define (list-gemtext title a items) (string-append (gem-title title a) "\n" (string-join (map (lambda (i) (format "=> ~a ~a ~a (~a)\n~a" (item-path i) (day i) (field i "Title") (what i) (field i "Abstract"))) items) "\n") "\n"))
(define (list-markdown title a items) (string-append (md-title title a) "\n" (string-join (map md-entry items) "\n") "\n"))

;; ---- a page for people. It has no script, asks for nothing else, and looks as the reader's own settings have it
(define (escape s) (for/fold ([s s]) ([p '(("&" "&amp;") ("<" "&lt;") (">" "&gt;") ("\"" "&quot;") ("'" "&#39;"))]) (string-replace s (first p) (second p))))
(define (page title inside)
  (format "<!DOCTYPE html>\n<html lang=\"en\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width\"><title>~a</title>\n<style>:root{color-scheme:light dark}body{font:1rem/1.5 system-ui,sans-serif;max-width:42rem;margin:2rem auto;padding:0 1rem}li{margin:.6rem 0}small,dl{opacity:.8;font-size:.85rem}pre{white-space:pre-wrap;font:inherit}dt{float:left;margin-right:.5rem}dd{overflow-wrap:anywhere}th{text-align:left;padding-right:1rem}label{display:block;margin:.6rem 0}</style></head><body>\n~a\n</body></html>\n" (escape title) inside))
(define (html-entry i) (format "<li><a href=\"~a\">~a</a> <small>~a</small><br>~a</li>" (item-path i) (escape (field i "Title")) (escape (what i)) (escape (field i "Abstract"))))
(define (html-head t a) (format "<form action=\"/.find\"><input name=\"q\" aria-label=\"Search\"> <button>Search</button> <a href=\"/\">Start</a>~a</form>\n<h1>~a</h1>\n<p>~a</p>" (string-append* (for/list ([l (in-list (page-links))]) (format " <a href=\"~a\">~a</a>" (car l) (escape (cdr l))))) (escape t) (escape a)))
(define (list-html title a items) (page title (string-append (html-head title a) "<ul>" (string-append* (map html-entry items)) "</ul>")))
(define (html lib i)
  (define inside
    (match (item-type i)
      ["menu"
       (string-append* (for/list ([l (in-list (menu-lines lib i))])
         (match l [(heading w) (format "<h2>~a</h2>\n" (escape w))] [(note w) (format "<p>~a</p>\n" (escape w))]
                [(outside a w) (format "<ul><li><a href=\"~a\">~a</a> <small>~a</small></li></ul>\n" (escape a) (escape w) (escape a))]
                [(entry e) (format "<ul>~a</ul>\n" (html-entry e))])))]
      ["record"
       (format "<table>~a</table>" (string-append* (for/list ([l (in-list (record-lines i))])
         (match-define (record-line n k v) l)
         (format "<tr><th>~a</th><td>~a</td></tr>\n" (escape n) (if (equal? k "item") (format "<a href=\"~a\">~a</a>" v v) (escape (show-hidden v)))))))]
      ["action"
       (format "<pre>~a</pre><form method=\"post\" action=\"~a\"><input type=\"hidden\" name=\".action\" value=\"~a\">~a<button>Show me the plan</button> <small>Nothing is done yet.</small></form>"
               (escape (string-join (filter (lambda (l) (not (string-prefix? l "? "))) (string-split (body i) "\n" #:trim? #f)) "\n")) (item-path i) (item-digest i)
               (string-append* (for/list ([q (in-list (action-questions i))])
                 (match-define (question n k w) q)
                 (format "<label>~a<br>~a</label>\n" (escape w)
                         (match k
                           [(regexp #rx"^one of: (.*)$" (list _ cs)) (format "<select name=\"~a\">~a</select>" n (string-append* (for/list ([c (string-split cs ", ")]) (format "<option>~a</option>" (escape c)))))]
                           [_ (format "<input name=\"~a\" required>" n)])))))]
      [_ (format "<pre>~a</pre>~a" (escape (body i))
                 (if (field i "Full")
                     (format "<form method=\"post\" action=\"~a\"><p><b>This is the beginning.</b> The whole is for: ~a.</p><label>Your sign-in<br><input type=\"password\" name=\"reader\" required></label><button>Read it all</button> <a href=\"/.passes\">A pass for an assistant</a></form>"
                             (item-path i) (escape (field i "Offer")))
                     ""))]))
  (page (field i "Title")
        (string-append (html-head (field i "Title") (field i "Abstract")) (cond [(newer lib i) => (lambda (w) (format "<p><b>~a</b> <a href=\"~a\">Read the newest</a></p>" (escape w) (item-path i)))] [else ""]) inside
          "\n<hr><dl>" (string-append* (for/list ([p (in-list (about i))]) (format "<dt>~a</dt><dd>~a</dd>\n" (car p) (escape (cdr p)))))
          (if (= 1 (item-version i)) "" (format "<dt>Earlier</dt><dd>~a</dd>" (string-join (for/list ([v (in-range (sub1 (item-version i)) 0 -1)]) (format "<a href=\"~a@~a\">version ~a</a>" (item-path i) v v)) ", ")))
          (format "<dt>Check it</dt><dd><a href=\"~a.item\">what was signed</a>, <a href=\"~a.minisig\">its signature</a></dd></dl>" (exact i) (exact i)))))

(define (full-html i full)
  (page (field i "Title") (string-append (html-head (field i "Title") (field i "Abstract")) (format "<pre>~a</pre><hr><p><a href=\"~a\">About this text</a></p>" (escape (show-hidden (bytes->string/utf-8 full #\?))) (item-path i)))))

;; ---- Gopher, where every client can read a menu. What is told of an item in more words is in the attributes of Gopher+
(define (gopher-line i port) (format "~a~a (~a)\t~a\t127.0.0.1\t~a\t+" (if (equal? "menu" (item-type i)) 1 0) (field i "Title") (what i) (item-path i) port))
(define (info-line w) (format "i~a\t\t127.0.0.1\t1" w))
(define (crlf ls) (string-append* (map (lambda (l) (string-append l "\r\n")) ls)))
(define (gopher-list items port) (crlf (map (lambda (i) (gopher-line i port)) items)))
(define (gopher-menu lib i port)
  (crlf (append (list (info-line (field i "Title")) (info-line (field i "Abstract")))
                (append* (for/list ([l (in-list (menu-lines lib i))])
                           (match l [(heading w) (list (info-line "") (info-line w))] [(note w) (list (info-line w))] [(entry e) (list (gopher-line e port))]
                                  [(outside a w) (list (format "h~a\tURL:~a\t127.0.0.1\t~a" w a port))])))
                (list (info-line "") (format "7Search below this menu\t/.find~a\t127.0.0.1\t~a" (item-path i) port)))))
(define (gopher-text i)
  (string-append (field i "Title") "\n" (field i "Abstract") "\n\n" (body i)
                 (if (equal? "action" (item-type i)) "\nThis can't be asked for over Gopher, where nothing is protected. Use the web address.\n" "")
                 (if (field i "Full") "\nThis is the beginning. The whole is not given out over Gopher, where nothing is protected. Use the web address.\n" "")
                 "\n" (string-join (for/list ([p (in-list (about i))]) (format "~a: ~a" (car p) (cdr p))) "\n")))
(define (gopher-attributes i port)
  (match-define (list _ y mo d h m s) (map string->number (cons "0" (cdr (regexp-match #px"(\\d+)-(\\d+)-(\\d+)T(\\d+):(\\d+):(\\d+)" (field i "Date"))))))
  (define when (parameterize ([date-display-format 'rfc2822]) (date->string (seconds->date (find-seconds s m h d mo y #f) #f) #t)))
  (define k (max 1 (quotient (+ (bytes-length (item-bytes i)) 512) 1024)))
  (define (file kind end) (format "9~a\t~a.~a\t127.0.0.1\t~a\t+" kind (exact i) end port))
  (crlf (append (list (format "+INFO: ~a" (gopher-line i port))
                      "+ADMIN:" (format " Admin: ~a" (field i "Author")) (format " Mod-Date: ~a <~a>" when (regexp-replace* #px"\\D" (field i "Date") ""))
                      "+VIEWS:" (format " ~a: <~ak>" (if (equal? "menu" (item-type i)) "application/gopher-menu" "text/plain") k)
                      "+ABSTRACT:" (format " ~a" (field i "Abstract"))
                      "+ITEM:")
                (for/list ([p (in-list (about i))] #:unless (equal? "Author" (car p))) (format " ~a: ~a" (car p) (cdr p)))
                (list (format "+SIGNED: ~a" (file "what was signed" "item")) (format "+SIGNATURE: ~a" (file "signature" "minisig"))))))
(define (gopher-all-attributes lib i port)
  (string-append* (for/list ([l (in-list (menu-lines lib i))] #:when (entry? l)) (gopher-attributes (entry-item l) port))))
