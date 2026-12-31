#lang racket/base
;; The gallery's page of paragraphs in a text view (rally #405): where their rows stand, and the space above and below them.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/draw.rkt" "../../rally/element.rkt"
         (only-in "../../rally/test.rkt" headless-frame! headless-key!))
(provide (contract-out [paragraph-pages (listof page?)]))

(define hebrew "שלום עולם. זאת פסקה שנקראת מימין לשמאל.")
;; Its long words say where they may be divided, with soft hyphens (rally #762).
(define divided
  (string-replace
   (string-append "Words that say where they may be di|vid|ed get a hy|phen where a row ends in one: in|ter|na|tion|al|i|za|tion, "
                  "un|der|stand|ing, rep|re|sen|ta|tion, com|mu|ni|ca|tion, re|spon|si|bil|i|ty, ad|min|is|tra|tion, doc|u|men|ta|tion, "
                  "trans|for|ma|tion, con|sid|er|a|tion and char|ac|ter|is|tics.")
   "|" "\u00AD"))
(define paragraphs
  (list "A heading"
        (string-append "This paragraph is long enough to wrap, so that each of its rows can be seen to stand at the start, in the middle or "
                       "at the end by itself. The space above is over its first row only, and the space below is under its last. Type in it, "
                       "click in it and select some of it: the caret and the selection stay with the letters.")
        hebrew
        "مرحبا بالعالم. تُقرأ هذه الفقرة من اليمين إلى اليسار."
        divided
        "A short last line."))
(define sample (string-join paragraphs "\n"))
(define heading-at 0)
(define hebrew-at (add1 (string-length (string-join (take paragraphs 2) "\n"))))

(define alignments '((start . "Start") (center . "Centre") (end . "End") (justify . "Justified")))

;; A look for each line in view, asked for again after every edit, so a new paragraph has it too.
(define ((looks align before after) t from to)
  (for/list ([line (in-list (rope-lines-in t from to))])
    (line-decoration (vector-ref line 1) #:align align #:space-before before #:space-after after)))

(define (paragraphs-view)
  (define document (signal (text-document sample) #:equal? eq?))
  (define alignment (signal 'start)) (define before (signal 0)) (define after (signal 8))
  (define (space-slider key name value)
    (section name
             (row #:gap 8 #:align 'center
                  (slider #:key key #:name name #:width 160 #:min 0 #:max 40 #:step 4 #:value value
                          #:on-change (lambda (v) (signal-set! value v)))
                  (text (signal-map (lambda (v) (format "~a" v)) value) #:min-width 24))))
  (column #:gap 8 #:grow 1
          (row #:gap 32 #:align 'start
               (section "Alignment"
                        (radio-group (map car alignments) #:label (lambda (a) (cdr (assq a alignments))) #:key 'alignment #:name "Alignment" #:selected alignment
                                     #:on-change (lambda (a) (signal-set! alignment a))))
               (space-slider 'before "Space above" before)
               (space-slider 'after "Space below" after))
          (text "Justified widens the spaces of each row but the last. The start of Hebrew and Arabic is on the right."
                #:style-class 'secondary)
          (text-view document #:key 'view #:name "Paragraphs" #:grow 1
                     #:decorations (signal-map looks alignment before after)
                     #:on-change (lambda (d tr) (signal-set! document d)))))

(define (align! hl el i) (click! hl (list-ref (element-children (part el 'alignment)) i)) (headless-frame! hl))
(define (x-of el pos) (rect-x (text-view-position-rect (part el 'view) pos)))
(define (y-of el pos) (rect-y (text-view-position-rect (part el 'view) pos)))

(define paragraphs-page
  (page 'paragraphs "Paragraphs" #:icon 'document
        #:about "Paragraphs at their start, in the middle, at their end or justified, with space above and below, in text of either direction."
        #:view paragraphs-view
        #:checks
        (list
         (check "a paragraph moves to the middle and to its end, which for Hebrew is on the left"
                (lambda (hl el)
                  (define places
                    (for/list ([i (in-range 3)]) (align! hl el i) (list (x-of el heading-at) (x-of el hebrew-at))))
                  (expect "left to right" (apply < (map first places)) #t)
                  (expect "right to left" (apply > (map second places)) #t)))
         (check "the rows of a justified paragraph fill the width, but for the last"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define from (add1 (string-length (first paragraphs)))) (define to (sub1 hebrew-at))
                  ;; the left and right ends of each row of the long paragraph
                  (define (ends i)
                    (align! hl el i)
                    (for/list ([row (in-list (group-by rect-y (text-view-range-rects v from to)))])
                      (cons (apply min (map rect-x row)) (apply max (map (lambda (r) (+ (rect-x r) (rect-w r))) row)))))
                  (define at-start (ends 0)) (define at-end (ends 2)) (define justified (ends 3))
                  (define (near? a b) (< (abs (- a b)) 1.5))
                  (expect "more than one row" (> (length justified) 1) #t)
                  (expect "as many rows" (length justified) (length at-start))
                  (expect "all start at the start" (andmap near? (map car justified) (map car at-start)) #t)
                  (expect "all but the last end at the end" (andmap near? (map cdr (drop-right justified 1)) (map cdr (drop-right at-end 1))) #t)
                  (expect "the last is as it was" (near? (cdr (last justified)) (cdr (last at-start))) #t)))
         (check "a word divided at the end of a row has a hyphen there, and elsewhere none"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define from (caar (regexp-match-positions (regexp-quote divided) sample)))
                  (define wide
                    (for/list ([c (in-string divided)] [i (in-naturals from)] #:when (char=? c #\u00AD))
                      (for/sum ([r (in-list (text-view-range-rects v i (add1 i)))]) (rect-w r))))
                  (expect "some are drawn" (pair? (filter (lambda (w) (> w 2)) wide)) #t)
                  (expect "most are not" (> (count (lambda (w) (< w 1)) wide) 30) #t)))
         (check "a click finds the letter it is on, however the paragraph is aligned"
                (lambda (hl el)
                  (define v (part el 'view))
                  (for* ([i (in-range 4)] [pos (in-list (list (+ heading-at 4) (+ hebrew-at 3)))])
                    (align! hl el i)
                    (define r (text-view-position-rect v pos))
                    (expect (format "at ~a, ~a" pos (list-ref (map cdr alignments) i))
                            (text-view-position-at v (rect-x r) (+ (rect-y r) (/ (rect-h r) 2))) pos))))
         (check "the space above and below moves the lines apart, and the caret stays as high as it was"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define next (add1 (string-length (first paragraphs))))
                  (define apart (- (y-of el next) (y-of el heading-at)))
                  (define high (rect-h (text-view-position-rect v next)))
                  ;; from 0 and 8 to 40 each: between two lines there is one of both
                  (for ([key (in-list '(before after))])
                    (focus-on! hl (part el key)) (headless-key! hl 'end) (headless-frame! hl))
                  (expect "further apart" (- (y-of el next) (y-of el heading-at)) (+ apart 40 32))
                  (expect "the caret's height" (rect-h (text-view-position-rect v next)) high))))))

(define paragraph-pages (list paragraphs-page))
