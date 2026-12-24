#lang racket/base
;; The gallery's page of paragraphs in a text view (rally #405): where their rows stand, and the space above and below them.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../main.rkt" "../../editor.rkt" "../../draw.rkt" "../../element.rkt"
         (only-in "../../test.rkt" headless-frame! headless-key!))
(provide (contract-out [paragraph-pages (listof page?)]))

(define hebrew "שלום עולם. זאת פסקה שנקראת מימין לשמאל.")
(define paragraphs
  (list "A heading"
        (string-append "This paragraph is long enough to wrap, so that each of its rows can be seen to stand at the start, in the middle or "
                       "at the end by itself. The space above is over its first row only, and the space below is under its last. Type in it, "
                       "click in it and select some of it: the caret and the selection stay with the letters.")
        hebrew
        "مرحبا بالعالم. تُقرأ هذه الفقرة من اليمين إلى اليسار."
        "A short last line."))
(define sample (string-join paragraphs "\n"))
(define heading-at 0)
(define hebrew-at (add1 (string-length (string-join (take paragraphs 2) "\n"))))

(define alignments '(start center end justify))
(define alignment-names '("Start" "Centre" "End" "Justified"))

;; A look for each line in view, asked for again after every edit, so a new paragraph has it too.
(define ((looks align before after) t from to)
  (for/list ([line (in-list (rope-lines-in t from to))])
    (line-decoration (vector-ref line 1) #:align align #:space-before before #:space-after after)))

(define (paragraphs-view)
  (define document (signal (text-document sample) #:equal? eq?))
  (define alignment (signal 0)) (define before (signal 0)) (define after (signal 8))
  (define (space-slider key name value)
    (section name
             (row #:gap 8 #:align 'center
                  (slider #:key key #:name name #:width 160 #:min 0 #:max 40 #:step 4 #:value value
                          #:on-change (lambda (v) (signal-set! value v)))
                  (text (signal-map (lambda (v) (format "~a" v)) value) #:min-width 24))))
  (column #:gap 8 #:grow 1
          (row #:gap 32 #:align 'start
               (section "Alignment"
                        (radio-group alignment-names #:key 'alignment #:name "Alignment" #:selection alignment
                                     #:on-change (lambda (i) (signal-set! alignment i))))
               (space-slider 'before "Space above" before)
               (space-slider 'after "Space below" after))
          (text "Justified is not drawn yet: such a paragraph stands at its start. The start of Hebrew and Arabic is on the right."
                #:style-class 'secondary)
          (text-view document #:key 'view #:name "Paragraphs" #:grow 1
                     #:decorations (signal-map (lambda (i b a) (looks (list-ref alignments i) b a)) alignment before after)
                     #:on-change (lambda (d tr) (signal-set! document d)))))

(define (align! hl el i) (click! hl (list-ref (element-children (part el 'alignment)) i)) (headless-frame! hl))
(define (x-of el pos) (rect-x (text-view-position-rect (part el 'view) pos)))
(define (y-of el pos) (rect-y (text-view-position-rect (part el 'view) pos)))

(define paragraphs-page
  (page 'paragraphs "Paragraphs" #:icon 'document
        #:about "Paragraphs at their start, in the middle or at their end, with space above and below, in text of either direction."
        #:view paragraphs-view
        #:checks
        (list
         (check "a paragraph moves to the middle and to its end, which for Hebrew is on the left"
                (lambda (hl el)
                  (define places
                    (for/list ([i (in-range 3)]) (align! hl el i) (list (x-of el heading-at) (x-of el hebrew-at))))
                  (expect "left to right" (apply < (map first places)) #t)
                  (expect "right to left" (apply > (map second places)) #t)))
         (check "a justified paragraph stands at its start until it can be drawn"
                (lambda (hl el)
                  (define start (x-of el heading-at))
                  (align! hl el 3)
                  (expect "its place" (x-of el heading-at) start)))
         (check "a click finds the letter it is on, however the paragraph is aligned"
                (lambda (hl el)
                  (define v (part el 'view))
                  (for* ([i (in-range 4)] [pos (in-list (list (+ heading-at 4) (+ hebrew-at 3)))])
                    (align! hl el i)
                    (define r (text-view-position-rect v pos))
                    (expect (format "at ~a, ~a" pos (list-ref alignment-names i))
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
                  (expect "the caret's height" (rect-h (text-view-position-rect v next)) high))))
        #:gaps (list (gap 405 "Justified paragraphs, drawn"))))

(define paragraph-pages (list paragraphs-page))
