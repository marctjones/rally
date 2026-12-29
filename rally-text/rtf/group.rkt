#lang racket/base
;; What holds in a group of RTF, and the control words that change nothing but that: how letters and paragraphs look.
(require "../text-runs.rkt"
         "units.rkt")
(provide (struct-out group) document-group skipped-words word-characters formatted borders bordered shown-ink reading-keys without)

;; ---- what holds in a group --------------------------------------------------------------------------------------------

;; into: where characters go: 'text, 'fonts (the font table), 'colors (the colour table), 'lists (the tables of lists), 'level (what a list's
;; level shows), 'instruction (a field's) or 'nowhere.
;; attributes: the paragraph's, and what is read of it under names of this module's own, reading-keys, until it ends. in-table?: it is in a table's cell.
;; fallback: how many characters follow a Unicode one for readers without Unicode. font: its number.
;; link: a box shared by the groups of one field, with where it goes or #f; result?: this is the field's text.
(struct group (into style hidden? fallback font link result? attributes in-table?))
(define document-group (group 'text plain-style #f 1 #f #f #f plain-style #f))

;; Destinations that are not the document's text and that older programs do not mark as ones to pass over.
(define skipped-words
  (for/hash ([word (in-list '("stylesheet" "info" "pict" "object" "nonshppict" "header" "headerl" "headerr" "headerf" "footer" "footerl"
                              "footerr" "footerf" "footnote" "ftnsep" "ftnsepc" "ftncn" "aftnsep" "aftnsepc" "aftncn" "rsidtbl" "generator" "themedata" "colorschememapping" "latentstyles" "datastore"
                              "xmlnstbl" "filetbl" "revtbl" "private" "tc" "tcn" "xe" "txe" "rxe" "do"))])
    (values word #t)))

(define word-characters
  (hash "emdash" #\u2014 "endash" #\u2013 "bullet" #\u2022 "lquote" #\u2018 "rquote" #\u2019 "ldblquote" #\u201C "rdblquote" #\u201D
        "emspace" #\u2003 "enspace" #\u2002 "qmspace" #\u2005 "zwj" #\u200D "zwnj" #\u200C "ltrmark" #\u200E "rtlmark" #\u200F))

;; ---- reading: words that say how text looks ---------------------------------------------------------------------------

;; g after such a word, with its number or #f; or #f for another word. Nothing else is changed by one.
(define (formatted g word num)
  (define on? (not (eqv? num 0)))
  (define (with key value) (struct-copy group g [style (if value (hash-set (group-style g) key value) (hash-remove (group-style g) key))]))
  (define (paragraph key value) (struct-copy group g [attributes (if value (hash-set (group-attributes g) key value) (hash-remove (group-attributes g) key))]))
  (define (indent key [negative? #f])
    (define pixels (length-value (/ (or num 0) twips)))
    (paragraph key (and (not (zero? pixels)) (or negative? (> pixels 0)) pixels)))
  (case word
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
    [("uc") (struct-copy group g [fallback (max 0 (min 100 (or num 1)))])]
    [("outlinelevel") (with 'heading (and num (<= 0 num 5) (add1 num)))]
    [("pard") (struct-copy group (with 'heading #f) [attributes plain-style] [in-table? #f])]
    [("intbl") (struct-copy group g [in-table? #t])]
    [("itap") (struct-copy group g [in-table? (and num (> num 0))])]
    [("ql") (paragraph 'align #f)]
    [("qr") (paragraph 'align 'end)]
    [("qc") (paragraph 'align 'center)]
    [("qj") (paragraph 'align 'justify)]
    [("li" "lin") (indent 'indent-start)]
    [("ri" "rin") (indent 'indent-end)]
    [("fi") (indent 'indent-first #t)]
    [("sb") (indent 'space-before)]
    [("sa") (indent 'space-after)]
    [("sl") (paragraph 'sl num)]
    [("slmult")
     (define spacing (length-value (/ (hash-ref (group-attributes g) 'sl 0) one-line)))
     (paragraph 'line-spacing (and (eqv? num 1) (< 1 spacing 10) spacing))]
    [("tqc") (paragraph 'tab-align 'center)]
    [("tqr") (paragraph 'tab-align 'end)]
    [("tqdec") (paragraph 'tab-align 'decimal)]
    [("tldot") (paragraph 'tab-leader 'dots)]
    [("tlul") (paragraph 'tab-leader 'line)]
    [("tx")
     (define a (group-attributes g))
     (define stops (hash-ref a 'tab-stops '()))
     (define at (length-value (/ (or num 0) twips)))
     (define next
       (if (and (> at 0) (< (length stops) 50) (not (hash-ref a 'list-tab #f)))
           (sort (cons (list at (hash-ref a 'tab-align 'start) (hash-ref a 'tab-leader #f)) (filter (lambda (stop) (not (= (car stop) at))) stops)) < #:key car)
           stops))
     (struct-copy group (paragraph 'tab-stops (and (pair? next) next))
                  [attributes (without (if (pair? next) (hash-set a 'tab-stops next) a) '(tab-align tab-leader list-tab))])]
    [("jclisttab") (paragraph 'list-tab #t)]     ; the stop after it is of the item's number
    [("ls") (paragraph 'ls (and num (> num 0) num))]
    [("ilvl") (paragraph 'ilvl (and num (<= 0 num 8) num))]
    [("brdrt") (paragraph 'edges '(border-top))]
    [("brdrr") (paragraph 'edges '(border-end))]
    [("brdrb") (paragraph 'edges '(border-bottom))]
    [("brdrl") (paragraph 'edges '(border-start))]
    [("box") (paragraph 'edges '(border-top border-end border-bottom border-start))]
    ;; what follows these is of a cell, a row or a page
    [("clbrdrt" "clbrdrl" "clbrdrb" "clbrdrr" "trbrdrt" "trbrdrl" "trbrdrb" "trbrdrr" "trbrdrh" "trbrdrv" "brdrbtw" "brdrbar" "pgbrdrt" "pgbrdrl" "pgbrdrb" "pgbrdrr")
     (paragraph 'edges #f)]
    [("brdrs" "brdrth" "brdrdb" "brdrdot" "brdrdash" "brdrhair" "brdrdashsm" "brdrtriple") (borders g (lambda (_width color) (bordered 1 color)))]
    [("brdrw") (borders g (lambda (_width color) (let ([n (length-value (/ (or num 0) twips))]) (and (> n 0) (bordered n color)))))]
    [("brdrnone" "brdrnil") (borders g (lambda (_width _color) #f))]
    [else #f]))

;; g with the borders that it is read of as proc says, a procedure of their width and colour, each #f when it isn't known.
(define (borders g proc)
  (define a (group-attributes g))
  (struct-copy group g [attributes (for/fold ([a a]) ([key (in-list (hash-ref a 'edges '()))])
                                     (define old (hash-ref a key #f))
                                     (define new (if (pair? old) (proc (car old) (cadr old)) (proc old #f)))
                                     (if new (hash-set a key new) (hash-remove a key)))]))
;; Black is what most programs write for the colour of the text, which on a dark window is another.
(define (shown-ink color) (and color (not (string=? color "#000000")) color))
(define (bordered width color) (if (shown-ink color) (list width color) width))
(define reading-keys '(sl tab-align tab-leader list-tab ls ilvl edges))
(define (without attributes keys) (for/fold ([a attributes]) ([key (in-list keys)]) (hash-remove a key)))
