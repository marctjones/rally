#lang racket/base
;; The copy of Wikipedia articles, tried on an invented article. No real one is in this repository.
(require rackunit racket/file racket/list racket/string json "../../../rally-tests/temp.rkt" "item.rkt" "sign.rkt" "library.rkt" "doors.rkt" "action.rkt" "client.rkt" "bridge.rkt" "wikitext.rkt" "wikipedia.rkt"
         (only-in "../../../rally/private/base/mcp.rkt" tool-name tool-run))

(define first-text "{{Short description|A plant}}\n{{Infobox plant\n| name = Fern\n| height = {{nowrap|2 m}}\n| image = x.png\n}}\nThe '''fern''' is a [[Plant (biology)|plant]].<ref name=\"a\">{{cite web |title=Ferns |url=https://a.example/ |website=A}}</ref><!-- no -->\n\n== Uses ==\nIt is eaten.<ref name=a/> &ndash; often{{Citation needed|date=May 2026}}\n\n== References ==\n{{Reflist}}")
(define second-text (string-replace first-text "It is eaten" "It is not eaten"))
(define third-text (string-replace second-text "== References ==" "== References ==\n[[Category:Ferns]]"))

(test-case "wikitext becomes text, with its sources beside it"
  (define-values (sections sources) (read-article first-text))
  (check-equal? (map section-title sections) '("Beginning" "Uses"))
  (check-equal? (vector-length sources) 1)
  (define-values (top top-sources) (number-sources (section-text (first sections)) sources))
  (check-equal? top "- name: Fern\n- height: 2 m\n\nThe fern is a plant.[1]")
  (check-equal? top-sources '("[1] Ferns. A. https://a.example/"))
  (define-values (uses _) (number-sources (section-text (second sections)) sources))
  (check-equal? uses "It is eaten.[1] – often[citation needed]"))

(test-case "differences give what went and what came"
  (check-equal? (differences '("a" "b" "c") '("a" "x" "c" "d")) '("- b" "+ x" "+ d"))
  (check-equal? (differences '("a") '("a")) '()))

(define folder (make-temporary-file "callslip-wiki-~a" 'directory))
(make-directory* (build-path folder "rev"))
(define (revision id day text comment) (hasheq 'revid id 'timestamp (format "2026-05-0~aT10:00:00Z" day) 'user "Somebody" 'comment comment 'size (string-length text) 'slots (hasheq 'main (hasheq 'content text))))
(define (save file value) (call-with-output-file (build-path folder file) (lambda (out) (write-json value out))))
(save "rev/fern.json" (hasheq 'query (hasheq 'pages (list (hasheq 'title "Fern" 'revisions (list (revision 13 3 third-text "category") (revision 12 2 second-text "wrong") (revision 11 1 first-text "new")))))))
(save "wikidata.json" (hasheq 'Fern (hasheq 'id "Q1" 'revision 5 'modified "2026-05-01T10:00:00Z" 'description "plant" 'lines '(("height P2048" "2 m")))))

(define secret (new-secret))
(define by-section (sections-site folder secret))
(define (item-at lib path [v #f]) (edition-item (library-edition lib path v)))
(test-case "a section gets a new version only when it changed, and keeps its credits"
  (check-equal? (item-version (item-at by-section "/fern/uses")) 2)
  (check-equal? (item-version (item-at by-section "/fern/beginning")) 1)
  (check-true (string-contains? (item-body (item-at by-section "/fern/uses" 1)) "It is eaten"))
  (define i (item-at by-section "/fern/uses"))
  (check-equal? (item-field i "Source") "https://en.wikipedia.org/w/index.php?oldid=12")
  (check-equal? (item-field i "License") "CC-BY-SA-4.0")
  (check-equal? (item-field i "Origin") "third-party")
  (check-equal? (item-field (item-at by-section "/fern/wikidata") "License") "CC0-1.0")
  (check-true (string-contains? (item-body (item-at by-section "/about")) "unofficial")))
(test-case "a change says what it changed, or that no word was"
  (check-true (string-contains? (item-body (item-at by-section "/fern/changes/12")) "It is not eaten"))
  (check-true (string-contains? (item-body (item-at by-section "/fern/changes/13")) "No word that this copy keeps was changed")))
(test-case "as whole pages, each revision is a version"
  (check-equal? (item-version (item-at (pages-site folder secret) "/fern/article")) 3))
(test-case "an agent is told that older versions can be read"
  (define door (open-http (lambda (_) by-section) (new-desk (lambda (_) "no")) 0))
  (define look (findf (lambda (t) (equal? "look" (tool-name t))) (bridge-tools (site (format "http://127.0.0.1:~a" (door-port door)) (public-key secret) #f) '("/") folder)))
  (check-true (string-contains? (string-join ((tool-run look) (hasheq 'path "/fern/uses") #f)) "by number: 1 to 2"))
  ((door-close! door)))
