#lang racket/base
;; What is shown of a range of the text: the units that stand in the place of some of it, the string shown with its styled runs, and which of
;; its characters stand for which in the text.
(require racket/list "../../base/text-lib.rkt" "../../drawing/text-layout.rkt" "../../drawing/text-style.rkt"
         "../../tree/text-decoration.rkt" "flow.rkt" "tables.rkt")
(provide breaks-in units-in unit-over shown text->shown shown->text visible-unit?)

(define (units-in f from to) (cut-units f (whole-units f from to)))

;; A table's rows and cells stay what they are: of a fold that has a part of a table, that part shows, with the line break
;; before the table, and in a cell the fold goes no further than the cell. One that has all of a table hides it.
(define (cut-units f units)
  (cond
    [(null? units) '()]
    [(text-flow-range f)
     => (lambda (range)
          (for*/list ([u (in-list units)] [a (in-value (max (car range) (unit-from u)))] [b (in-value (min (cdr range) (unit-to u)))] #:when (< a b))
            (unit a b (and (= a (unit-from u)) (unit-spec u)))))]
    [(no-tables? f) units]
    [else
     (for*/list ([u (in-list units)]
                 [first-in (in-value (table-at f (unit-from u)))]
                 [last-in (in-value (or (table-at f (sub1 (unit-to u)))
                                        (let ([next (table-at f (unit-to u))]) (and next (= (table-from next) (unit-to u)) next))))]
                 [a (in-value (if (and first-in (not (hides? u first-in))) (table-to first-in) (unit-from u)))]
                 [b (in-value (if (and last-in (not (hides? u last-in))) (sub1 (table-from last-in)) (unit-to u)))]
                 #:when (< a b))
       (unit a b (and (= a (unit-from u)) (unit-spec u))))]))

;; The unit that holds the character at pos, or #f.
(define (unit-over f pos)
  (for/first ([u (in-list (units-in f pos (min (add1 pos) (rope-length (text-flow-text f)))))]
              #:when (and (<= (unit-from u) pos) (< pos (unit-to u))))
    u))

;; ---- breaks in a line ------------------------------------------------------------------------------

;; Where the text goes on in a new row, and on pages on a new page, behind characters in [from, to) that have 'page-break (rally #611), the first one first.
;; Not behind one inside a fold: what stands for it goes on over it.
(define (breaks-in f from to)
  (define properties (text-flow-properties f))
  (if (or (>= from to) (= 0 (property-set-count properties)))
      '()
      (sort (for*/list ([r (in-list (property-set-in properties from to))] #:when (and (eq? (third r) 'page-break) (eq? (fourth r) #t))
                        [p (in-range (max from (first r)) (min to (second r)))]
                        #:when (let ([u (unit-over f p)]) (or (not u) (= (unit-to u) (add1 p)))))
              (add1 p))
            <)))

;; ---- what is shown --------------------------------------------------------------------------------

;; Characters a paragraph cannot hold, each shown as one that it can.
(define (showable s)
  (if (regexp-match? #rx"[\r\u2028\u2029]" s)
      (list->string (for/list ([c (in-string s)]) (case c [(#\return) #\u240D] [(#\u2028 #\u2029) #\u23CE] [else c])))
      s))

;; What is shown of [start, end], as it is put together: str is that part of the text, and the lists have the last one first. at: how many characters
;; are shown so far. styles: what style-runs gave, from the one that the next letters are in. set-tabs?: whether a tab gets a width of its own, and
;; mark: what stands on both its sides then, or #f.
(struct showing (f str start line-style width set-tabs? mark
                   [styles #:mutable] [segs #:mutable] [runs #:mutable] [paints #:mutable] [spots #:mutable] [tabs #:mutable] [at #:mutable]))

;; since: what was shown when it began
(define (add-segment! w kind from to since) (set-showing-segs! w (cons (seg kind from to since (showing-at w)) (showing-segs w))))
(define (add-letters! w s st) (let ([f (showing-f w)]) (add-run! w (styled-run s (font-of f st) (ink-of f st)) st)))
(define (add-run! w run st)
  (define at (showing-at w))
  (define end (+ at (string-length (styled-run-text run))))
  (set-showing-runs! w (cons run (showing-runs w)))
  (when (or (text-style-background st) (memq (text-style-underline st) '(line wavy)) (eq? (text-style-strike st) 'line))
    (set-showing-paints! w (cons (paint at end st (styled-run-ink run)) (showing-paints w))))
  (set-showing-at! w end))
(define (add-spot! w sp) (set-showing-spots! w (cons sp (showing-spots w))))

;; What stands in the text's place, or is beside it: a string, an image or an element.
(define (add-shown! w kind from to spec)
  (define f (showing-f w))
  (define a (showing-at w))
  (when (visible? spec)
    (define st (merge-text-styles (showing-line-style w) (style-of f (shown-as-style spec))))
    (define c (shown-as-content spec))
    (cond
      [(string? c) (add-letters! w c st) (add-spot! w (spot c from to a (showing-at w) #f 0 0 0))]
      [else (define-values (wide ascent h) (box-place f c (showing-width w)))
            (add-spot! w (spot c from to a (add1 a) #t wide ascent h))
            (add-run! w (make-box-run (font-of f st) (ink-of f st) wide ascent (- h ascent)) st)]))
  (add-segment! w (if (and (eq? kind 'replaced) (= a (showing-at w))) 'hidden kind) from to a))

;; The text's own characters.
(define (add-text! w from to)
  (define start (showing-start w))
  (define tab (and (showing-set-tabs? w)
                   (for/first ([c (in-string (showing-str w) (- from start) (- to start))] [p (in-naturals from)] #:when (char=? c #\tab)) p)))
  (cond
    [tab
     (when (< from tab) (add-plain-text! w from tab))
     (add-tab! w tab)
     (when (< (add1 tab) to) (add-text! w (add1 tab) to))]
    [else (add-plain-text! w from to)]))
(define (add-plain-text! w from to)
  (define a (showing-at w))
  (define start (showing-start w))
  (set-showing-styles! w
    (let loop ([rs (showing-styles w)])
      (define r (car rs))
      (define x (max from (vector-ref r 0))) (define y (min to (vector-ref r 1)))
      (when (< x y) (add-letters! w (showable (substring (showing-str w) (- x start) (- y start))) (vector-ref r 2)))
      (if (and (< (vector-ref r 1) to) (pair? (cdr rs))) (loop (cdr rs)) rs)))
  (add-segment! w 'text from to a))
(define (add-tab! w pos)
  (define f (showing-f w))
  (define st (or (for/last ([v (in-list (showing-styles w))] #:when (<= (vector-ref v 0) pos)) (vector-ref v 2)) (showing-line-style w)))
  (define ln (car (text-layout-lines (lay-plain f " " st))))
  (define up (- (layout-line-baseline ln) (layout-line-top ln)))
  (add-tab-mark! w pos)
  (define a (showing-at w))
  (set-showing-tabs! w (cons (cons a st) (showing-tabs w)))
  (add-run! w (make-box-run (font-of f st) (ink-of f st) 0 up (- (layout-line-height ln) up)) st)
  (add-segment! w 'text pos (add1 pos) a)
  (add-tab-mark! w pos))
(define (add-tab-mark! w pos)
  (when (showing-mark w)
    (define a (showing-at w))
    (add-letters! w (showing-mark w) plain-text-style)
    (add-segment! w 'virtual pos pos a)))

;; The object replacement characters by which something stands at a place of its own (rally #537) take no room either.
(define (without-anchors f start s)
  (define fl (text-flow-floats f))
  (cond
    [(not (and fl (for/or ([c (in-string s)]) (char=? c #\uFFFC)))) s]
    [else
     (define those (for/hasheqv ([a (in-list (floats-all fl))]) (values (float-at a) #t)))
     (list->string (for/list ([c (in-string s)] [p (in-naturals start)]) (if (and (char=? c #\uFFFC) (hash-ref those p #f)) #\u200B c)))]))

;; The strings, images and elements shown beside the text's own characters in [start, end], in the order they are shown.
(define (extras-in decorations start end)
  (sort (for/list ([d (in-list decorations)]
                   #:when (and (eq? (decoration-kind d) 'widget) (shown-as? (decoration-spec d)) (<= start (decoration-from d) end)))
          d)
        (lambda (a b) (or (< (decoration-from a) (decoration-from b))
                          (and (= (decoration-from a) (decoration-from b)) (eq? (decoration-side a) 'before) (eq? (decoration-side b) 'after))))))

;; -> segments, styled runs (at least one), paints, spots and tabs, for the text in [start, end], in rows of width.
;; set-tabs?: #f for tabs as the layout has them, or the direction of a line whose tabs get a width of their own (tab-stops.rkt). Each is a box
;; then, which unlike a tab goes the way of the letters around it; so among letters of the other direction it stands between two marks.
(define (shown f start end decorations line-style width #:set-tabs? [set-tabs? #f])
  (define str
    (let ([s (rope-ref-string (text-flow-text f) start end)])
      ;; the character of a page break is the last of its row, and takes no room
      (without-anchors f start (if (pair? (breaks-in f (max start (sub1 end)) end)) (string-append (substring s 0 (sub1 (string-length s))) "\u200B") s))))
  (define mark (and set-tabs? (or (eq? set-tabs? 'rtl) (for/or ([c (in-string str)]) (right-to-left? c))) (if (eq? set-tabs? 'rtl) "\u200F" "\u200E")))
  (define w (showing f str start line-style width set-tabs? mark (style-runs f start end decorations line-style) '() '() '() '() '() 0))
  (let loop ([p start]
             [units (for/list ([u (in-list (units-in f start end))] #:when (and (< (unit-from u) end) (> (unit-to u) start)))
                      (unit (max start (unit-from u)) (unit-to u) (unit-spec u)))]
             [extras (extras-in decorations start end)])
    (define u (and (pair? units) (car units)))
    (define x (and (pair? extras) (car extras)))
    (cond
      [(and x (<= (decoration-from x) p))
       ;; one inside what is not shown is not shown either
       (when (= (decoration-from x) p) (add-shown! w 'virtual p p (decoration-spec x)))
       (loop p units (cdr extras))]
      [(and u (<= (unit-from u) p))
       (add-shown! w 'replaced (unit-from u) (unit-to u) (unit-spec u))
       (loop (unit-to u) (cdr units) extras)]
      [(< p end)
       (define stop (min end (if u (unit-from u) end) (if x (decoration-from x) end)))
       (add-text! w p stop)
       (loop stop units extras)]))
  (values (reverse (showing-segs w))
          (if (null? (showing-runs w)) (let ([st (break-style f start end decorations line-style)]) (list (styled-run "" (font-of f st) (ink-of f st)))) (reverse (showing-runs w)))
          (reverse (showing-paints w))
          (reverse (showing-spots w))
          (reverse (showing-tabs w))))
;; The style of a line that shows nothing: an empty one's is what its line break has, as if letters stood there (rally #531).
(define (break-style f start end decorations line-style)
  (if (and (= start end) (< end (rope-length (text-flow-text f))))
      (vector-ref (car (style-runs f end (add1 end) decorations line-style)) 2)
      line-style))
(define (visible? spec) (and spec (not (equal? (shown-as-content spec) ""))))
;; -> width, how far it stands over the baseline, height. No wider than a row; an image keeps its proportions.
(define (box-place f c width)
  (cond
    [(inline-image? c)
     (define w (inline-image-width c)) (define h (inline-image-height c))
     (define k (if (and width (> w width)) (/ width w) 1))
     (values (* k w) (* k h) (* k h))]
    [else
     (define-values (w h) ((text-flow-view-size f) c))
     (define ln (text-flow-base f))
     (define up (- (layout-line-baseline ln) (layout-line-top ln)))
     (values (max 1 (if width (min w width) w)) (+ up (/ (- h (layout-line-height ln)) 2)) (max 1 h))]))

;; The styles of [start, end): a list of (vector from to style) that covers it, each place's marks merged from the
;; lowest priority to the highest, and in the sources' order where that is equal.
(define (style-runs f start end decorations line-style)
  (define marks
    (for/list ([d (in-list decorations)] [i (in-naturals)]
               #:when (and (eq? (decoration-kind d) 'mark) (styled? (decoration-spec d))
                           (< (decoration-from d) end) (> (decoration-to d) start)))
      (vector (max start (decoration-from d)) (min end (decoration-to d)) (styled-priority (decoration-spec d)) i
              (styled-style (decoration-spec d)))))
  (cond
    [(null? marks) (list (vector start (max end start) line-style))]
    [else
     (define by-start (sort marks < #:key (lambda (m) (vector-ref m 0))))
     (define stops (sort (remove-duplicates (append (list start end) (map (lambda (m) (vector-ref m 0)) marks) (map (lambda (m) (vector-ref m 1)) marks)) =) <))
     (define merged (make-hash))
     (define (merge active)
       (define names (map (lambda (m) (vector-ref m 4))
                          (sort active (lambda (a b) (or (< (vector-ref a 2) (vector-ref b 2))
                                                         (and (= (vector-ref a 2) (vector-ref b 2)) (< (vector-ref a 3) (vector-ref b 3))))))))
       (hash-ref! merged names
                  (lambda () (for/fold ([s line-style]) ([n (in-list names)]) (merge-text-styles s (style-of f n))))))
     (for/fold ([out '()] [active '()] [rest by-start] #:result (reverse out)) ([a (in-list stops)] [b (in-list (cdr stops))])
       (define-values (starting later) (splitf-at rest (lambda (m) (= (vector-ref m 0) a))))
       (define now (filter (lambda (m) (> (vector-ref m 1) a)) (append starting active)))
       (values (cons (vector a b (if (null? now) line-style (merge now))) out) now later))]))

;; ---- between the text and what is shown -------------------------------------------------------------

;; A position of the text as one of the string shown. What is not in the text lies between 'before and 'after.
(define (text->shown segs start pos affinity)
  (define (inside s)
    (case (seg-kind s) [(text) (+ (seg-shown-from s) (- pos (seg-from s)))] [else (seg-shown-from s)]))
  (define after (for/first ([s (in-list segs)] #:when (and (not (eq? (seg-kind s) 'virtual)) (<= (seg-from s) pos) (< pos (seg-to s)))) (inside s)))
  (define before (for/last ([s (in-list segs)] #:when (and (not (eq? (seg-kind s) 'virtual)) (< (seg-from s) pos) (<= pos (seg-to s))))
                   (if (= pos (seg-to s)) (seg-shown-to s) (inside s))))
  (or (if (eq? affinity 'after) (or after before) (or before after))
      0))

;; And back. Inside something that is not the text's own characters, the nearer end of it.
(define (shown->text segs start at affinity)
  (define (side s) (if (< (- at (seg-shown-from s)) (- (seg-shown-to s) at)) (values (seg-from s) 'after) (values (seg-to s) 'before)))
  (define (within s)
    (cond [(eq? (seg-kind s) 'virtual)   ; beside it, on the nearer side
           (values (seg-from s) (if (< (- at (seg-shown-from s)) (- (seg-shown-to s) at)) 'before 'after))]
          [(eq? (seg-kind s) 'text) (values (+ (seg-from s) (- at (seg-shown-from s))) affinity)]
          [(= at (seg-shown-from s)) (values (seg-from s) affinity)]
          [(= at (seg-shown-to s)) (values (seg-to s) affinity)]
          [else (side s)]))
  (define visible (filter (lambda (s) (< (seg-shown-from s) (seg-shown-to s))) segs))
  (define s
    (if (eq? affinity 'after)
        (or (findf (lambda (s) (and (<= (seg-shown-from s) at) (< at (seg-shown-to s)))) visible)
            (findf (lambda (s) (= at (seg-shown-to s))) (reverse visible)))
        (or (findf (lambda (s) (and (< (seg-shown-from s) at) (<= at (seg-shown-to s)))) (reverse visible))
            (findf (lambda (s) (= at (seg-shown-from s))) visible))))
  (if s (within s) (values start 'after)))
(define (visible-unit? u) (visible? (unit-spec u)))
