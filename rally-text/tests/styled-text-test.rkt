#lang racket/base
;; Styled text, and HTML and RTF read and written (rally #380).
(require rackunit racket/string "../main.rkt")

(define (st s . ranges) (styled-text s ranges))
(define (same? a b)
  (and a (equal? (styled-text-string a) (styled-text-string b))
       (equal? (sort-ranges a) (sort-ranges b))))
(define (sort-ranges a) (sort (map (lambda (r) (format "~s" r)) (styled-text-properties a)) string<?))
(define-check (check-styled got want) (unless (same? got want) (fail-check (format "got ~s" got))))

(define examples
  (list (st "") (st "plain") (st "a\nb\n\nc") (st "a\n") (st "\n") (st "\ta  b & <c> \"d\"")
        (st "Read this" '(5 9 bold #t))
        (st "one two" '(0 7 italic #t) '(4 7 underline #t) '(4 7 strike #t))
        (st "a link here" '(2 6 link "https://example.org/?a=1&b=\"2\"") )
        (st "f(x) \u00E9 \u4E2D \U1F600" '(0 4 code #t))))

(test-case "what is written is read again"
  (for ([e (in-list examples)])
    (check-styled (html->styled-text (styled-text->html e)) e))
  (for ([e (in-list examples)] #:unless (regexp-match? #rx"link" (styled-text-string e)))
    (check-styled (rtf->styled-text (styled-text->rtf e)) e))
  (check-styled (rtf->styled-text (styled-text->rtf (st "go" '(0 2 link "https://example.org/")))) (st "go" '(0 2 link "https://example.org/")))
  (check-styled (html->styled-text (styled-text->html (st "Title\nText" '(0 5 heading 2)))) (st "Title\nText" '(0 5 heading 2))))

(test-case "HTML as programs write it"
  (check-styled (html->styled-text "<b style='font-weight:normal'><p><span style='font-weight:700'>Hi</span> you</p></b>") (st "Hi you" '(0 2 bold #t)))
  (check-styled (html->styled-text "<p class=MsoNormal>One<o:p></o:p></p>\n\n<p class=MsoNormal><o:p>&nbsp;</o:p></p>\n<p>Two</p>") (st "One\n\nTwo"))
  (check-styled (html->styled-text "<ol><li>a<li>b<ul><li>c</ul></ol>d") (st "1. a\n2. b\n\t\u2022 c\nd"))
  (check-styled (html->styled-text "<table><tr><td>a</td><td><p>b</p></td></tr><tr><td></td><td>c</td></tr></table>") (st "a\tb\n\tc"))
  (check-styled (html->styled-text "<pre>\na\n  b</pre>") (st "a\n  b" '(0 1 code #t) '(2 5 code #t)))
  (check-styled (html->styled-text "a &amp; b &eacute; &#8217; &#146; &unknown; & c") (st "a & b \u00E9 \u2019 \u2019 &unknown; & c")))

(test-case "what is not let in"
  (check-styled (html->styled-text "<a href='javascript:alert(1)'>x</a><script>alert('</p>')</script><img src=http://example.org/a.png>y") (st "xy"))
  (check-styled (html->styled-text "a<span style='display:none'>secret</span>b<!-- c --><style>p{}</style>") (st "ab"))
  (check-false (html->styled-text (string-append* (for/list ([_ (in-range 1000)]) "<span>"))))
  (check-false (html->styled-text (make-string 4000001 #\a)))
  (check-false (rtf->styled-text "no rtf"))
  (check-false (rtf->styled-text (string-append "{\\rtf1 " (make-string 1000 #\{))))
  (for ([broken (in-list '("<" "<a" "<a href" "<a href=" "<a href='" "</" "</a" "<!--" "&" "&#" "&#x" "&#99999999;" "<li>" "</li>" "<td><td>"))])
    (check-not-false (html->styled-text broken) broken))
  (for ([broken (in-list '("{\\rtf" "{\\rtf1\\" "{\\rtf1\\'" "{\\rtf1\\'z" "{\\rtf1\\u" "{\\rtf1\\bin99999999 a" "{\\rtf1}}}" "{\\rtf1{\\field{\\*\\fldinst"))])
    (check-not-false (rtf->styled-text broken) broken)))

(test-case "RTF as programs write it"
  (check-styled (rtf->styled-text "{\\rtf1\\ansi{\\fonttbl\\f0\\fswiss Helvetica;\\f1\\fnil Menlo-Regular;}\n\\pard\\f0\\b Hi\\b0  you\\\n\\f1 x}")
                (st "Hi you\nx" '(0 2 bold #t) '(7 8 code #t)))
  (check-styled (rtf->styled-text "{\\rtf1\\uc1 \\u8217\\'92s \\'e9{\\pict 0123}{\\*\\unknown z}}") (st "\u2019s \u00E9"))
  (check-styled (rtf->styled-text "{\\rtf1 a\\cell b\\cell\\row c}") (st "a\tb\nc")))

(test-case "pasted into a state, it brings its own style and undo takes it back"
  (define s (state-dispatch (make-editor-state "abcd" #:extensions (list history-field))
                            (make-transaction (make-editor-state "abcd") #:effects (list (effect set-property-effect '(0 4 bold #t))))))
  (define note (st "xy" '(0 1 italic #t)))
  (define pasted (state-dispatch s (make-transaction s #:changes '((2 2 "xy")) #:effects (styled-text-effects note 2))))
  (check-equal? (property-set-at (editor-state-properties pasted) 2) (hash 'italic #t))
  (check-equal? (property-set-at (editor-state-properties pasted) 3) (hash))
  (check-equal? (property-set-at (editor-state-properties pasted) 4) (hash 'bold #t))
  (define undone (state-dispatch pasted (undo-transaction pasted)))
  (check-equal? (property-set->list (editor-state-properties undone)) '((0 4 bold #t))))

(test-case "split and join"
  (define two (st "ab\ncd" '(1 4 bold #t)))
  (check-equal? (map styled-text-string (styled-text-split two)) '("ab" "cd"))
  (check-equal? (map styled-text-properties (styled-text-split two)) '(((1 2 bold #t)) ((0 1 bold #t))))
  (check-styled (styled-text-join (styled-text-split two) "\n") (st "ab\ncd" '(1 2 bold #t) '(3 4 bold #t))))
