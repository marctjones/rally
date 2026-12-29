#lang racket/base
;; Paragraphs of a rich text (rally #363): a paragraph is a line, and what is said of it is a property of the line break
;; that ends it (breaks.rkt).
;;
;;   'align           'start, 'center, 'end or 'justify
;;   'indent-start 'indent-end    a number from 0: room at the side where lines start, and at the other
;;   'indent-first    a number, below 0 for a first line that hangs out: what the first line has beyond 'indent-start
;;   'space-before 'space-after   a number from 0: room above and below
;;   'line-spacing    a number from 1: how many times its own height each of its rows is, in place of the view's spacing for all of the text
;;   'tab-stops       a list of stops, each (list place align leader), place above 0, from where rows without an indent start. align: what of the
;;                    text up to the next tab stands there, its 'start, 'center, 'end or its 'decimal sign. leader: what fills the way there,
;;                    #f, 'dots or 'line
;;   'border-top 'border-end 'border-bottom 'border-start    a line on that side: how wide it is, a number above 0, or (list width color), a
;;                    colour as a string. Paragraphs that follow one another with the same borders, background and indents have one box
;;   'background      a colour as a string, or a name that a program gives a meaning: what is behind the paragraph
;;   'list-level 'list-marker 'list-format 'list-start    the paragraph is an item of a list (lists.rkt)
;;   'page-break-before 'keep-with-next 'keep-together    #t: on pages (rally #436) it starts a new one, ends on the page where the
;;                    next paragraph starts, or is not divided between two. No page breaks inside a table go by these
;;   'section         a symbol, a string or an integer from 0: a section of the text starts with it, and goes on to the next paragraph that
;;                    has one. The name says which: on pages, a view has paper, margins, headers and page numbers for it (rally #621)
;;
;; Choices:
;; - The numbers are in whatever unit the program shows them in; nothing here measures.
;; - A program's own keys are kept with these. One that is not here, or has a value that is not listed, stays on the break
;;   and is given back by text-paragraph-properties; text-paragraph-attributes leaves it out.
;; - The last paragraph has no break when the text does not end with one, and then has no attributes. Setting one gives it
;;   a break, and so the text an empty plain line after it. The other ways do not hold. A property of the paragraph's
;;   characters is lost on an empty one, and typing at its end is outside it. A value beside the text is not copied, not
;;   undone with the text, and nothing a program that keeps text and properties would know of. A break that every text
;;   must have would make plain texts and rich ones two things. Word and a table here do the same: something plain always
;;   follows the last break.
(require racket/list "rope.rkt" "changes.rkt" "properties.rkt" "document-changes.rkt" "breaks.rkt")
(provide text-paragraph? text-paragraph-from text-paragraph-to text-paragraph-break text-paragraph-ends text-paragraph-properties
         text-paragraph-attributes text-paragraphs set-paragraph-attributes)

;; from, to: its text, without the break. break: where that is, or #f. ends: 'paragraph, or what else the break ends.
(struct text-paragraph (from to break ends properties) #:transparent)

;; Those of the paragraph's properties that are attributes, with a value they can have.
(define (text-paragraph-attributes p)
  (for/hash ([(key value) (in-hash (text-paragraph-properties p))] #:when (paragraph-attribute? key value)) (values key value)))

;; The paragraphs that from..to is in or has something of, first to last: at least one. One that only starts at to is not
;; among them, unless from is there too.
(define (text-paragraphs d from to)
  (define start (line-start d from))
  (define last-break (break-after d (if (< from to) (sub1 to) to)))
  (define end (if last-break (add1 (line-break-pos last-break)) (rope-length (document-text d))))
  (define-values (paragraphs at)
    (for/fold ([l '()] [at start]) ([b (in-list (breaks-in d start end))])
      (define properties (line-break-properties b))
      (values (cons (text-paragraph at (line-break-end b) (line-break-pos b) (or (break-kind properties) 'paragraph) properties) l)
              (add1 (line-break-pos b)))))
  (reverse (if last-break paragraphs (cons (text-paragraph at end #f 'paragraph (hash)) paragraphs))))

;; The change that sets attributes, a hash, on the paragraphs of from..to; the value #f takes one away. A key may be a
;; program's own. Every place in the text stays where it is: at most a break is put in at the end. #f when it would do
;; nothing.
(define (set-paragraph-attributes d from to attributes)
  (for ([(key value) (in-hash attributes)])
    (when (or (memq key table-keys) (and value (memq key paragraph-keys) (not (paragraph-attribute? key value))))
      (raise-arguments-error 'set-paragraph-attributes "not an attribute of a paragraph, or not with this value" "key" key "value" value)))
  (define length (rope-length (document-text d)))
  (define paragraphs (filter (lambda (p) (memq (text-paragraph-ends p) '(paragraph cell-paragraph cell))) (text-paragraphs d from to)))
  (define steps
    (for*/list ([p (in-list paragraphs)]
                [at (in-value (or (text-paragraph-break p) length))]
                [(key value) (in-hash attributes)]
                #:unless (equal? value (hash-ref (text-paragraph-properties p) key #f)))
      (pstep at (add1 at) key value (and value #t))))
  (define break? (for/or ([s (in-list steps)]) (= (pstep-from s) length)))
  (and (pair? steps) (document-change (changes length (if break? (list (list length length "\n")) '())) steps)))
