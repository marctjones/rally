#lang racket/base
;; Styled text (rally #380): the names that text properties have for how a text looks, and a stretch of text with its
;; properties as one value, which is what is copied, pasted and converted (html.rkt, rtf.rkt).
;;
;;   'bold 'italic 'underline 'strike 'code    #t
;;   'link       a string, where it goes
;;   'heading    1 to 6, on the words of a line that is a heading of that level
;;
;;   (styled-text "Read this" '((5 9 bold #t)))      its properties are as property-set-slice gives them
;;
;; Choices:
;; - What a word is, and not what it looks like: no colours, fonts or sizes. Text from another program then takes the look
;;   of the text it is put into, and a theme can draw all of it.
;; - A plain symbol is the key and there is no table to register one in. A program's own properties have other keys. They
;;   stay with the text inside the program and are left out of HTML and RTF.
;; - A property that is not there is absent, so none of these has the value #f.
(require racket/list "rope.rkt" "properties.rkt" "state.rkt" (only-in "breaks.rkt" table-keys) (only-in "paragraphs.rkt" paragraph-attribute?))
(provide (struct-out styled-text) styled-text-keys styled-text-property? styled-text-plain? styled-text-split styled-text-join
         state-styled-text styled-text-effects
         styled-text-lines)   ; for the writers: main.rkt leaves it out

(define styled-text-keys '(bold italic underline strike code link heading))
;; Whether key is one of the names, with a value it can have.
(define (styled-text-property? key value)
  (case key
    [(bold italic underline strike code) (eq? value #t)]
    [(link) (string? value)]
    [(heading) (and (exact-integer? value) (<= 1 value 6))]
    [else #f]))

(struct styled-text (string properties)
  #:transparent
  #:guard (lambda (s properties who)
            (unless (string? s) (raise-argument-error who "string?" s))
            (define n (string-length s))
            (unless (and (list? properties) (andmap (lambda (r) (range-in? r n)) properties))
              (raise-argument-error who "a list of (list from to key value), each inside the string" properties))
            (values (string->immutable-string s) properties)))
(define (range-in? r n)
  (and (list? r) (= (length r) 4) (exact-nonnegative-integer? (car r)) (exact-nonnegative-integer? (cadr r)) (<= (car r) (cadr r) n)))

;; Whether none of its properties is one of the names above, or a paragraph's or a table's (rich-text.rkt): HTML and RTF would
;; say no more than the string.
(define (styled-text-plain? st)
  (not (for/or ([r (in-list (styled-text-properties st))])
         (define-values (key value) (values (caddr r) (cadddr r)))
         (or (styled-text-property? key value) (paragraph-attribute? key value) (and (memq key table-keys) #t)))))

;; Its lines, without the line breaks: at least one.
(define (styled-text-split st)
  (define s (styled-text-string st))
  (define ends (append (for/list ([ch (in-string s)] [i (in-naturals)] #:when (char=? ch #\newline)) i) (list (string-length s))))
  (define ps (list->property-set (styled-text-properties st)))
  (for/list ([from (in-list (cons 0 (map add1 ends)))] [to (in-list ends)])
    (styled-text (substring s from to) (property-set-slice ps from to))))
(define (list->property-set slice) (property-set-paste empty-property-set 0 slice))

;; Several, one after another, with the string `between` them, which has no properties.
(define (styled-text-join sts [between ""])
  (define out (open-output-string))
  (define gap (string-length between))
  (define-values (_at slices)
    (for/fold ([at 0] [slices '()]) ([st (in-list sts)] [i (in-naturals)])
      (define start (if (= i 0) at (+ at gap)))
      (unless (= i 0) (write-string between out))
      (write-string (styled-text-string st) out)
      (values (+ start (string-length (styled-text-string st)))
              (cons (for/list ([r (in-list (styled-text-properties st))]) (list* (+ start (car r)) (+ start (cadr r)) (cddr r))) slices))))
  (styled-text (get-output-string out) (append* (reverse slices))))

;; from..to of a state's text, with all of its properties.
(define (state-styled-text s from to)
  (styled-text (rope-ref-string (editor-state-text s) from to) (property-set-slice (editor-state-properties s) from to)))

;; The effects of a transaction that puts st's string in at `at`, a position after the edit: st's properties, and nothing
;; of the names above that the text around it has.
(define (styled-text-effects st at)
  (define n (string-length (styled-text-string st)))
  (if (= n 0)
      '()
      (append (for/list ([key (in-list styled-text-keys)]) (effect remove-property-effect (list at (+ at n) key)))
              (for/list ([r (in-list (styled-text-properties st))] #:when (< (car r) (cadr r)))
                (effect set-property-effect (list* (+ at (car r)) (+ at (cadr r)) (cddr r)))))))

;; For a writer: a list of lines, each a list of (cons string style), where a style is a hash of the names above and holds
;; for the whole string. A line with nothing in it is '().
(define (styled-text-lines st)
  (define s (styled-text-string st))
  (define n (string-length s))
  (define ranges
    (sort (filter (lambda (r) (and (< (car r) (cadr r)) (styled-text-property? (caddr r) (cadddr r)))) (styled-text-properties st)) < #:key car))
  (define stops
    (sort (remove-duplicates
           (append (list 0 n) (map car ranges) (map cadr ranges)
                   (for/fold ([breaks '()]) ([ch (in-string s)] [i (in-naturals)] #:when (char=? ch #\newline)) (list* i (add1 i) breaks))))
          <))
  (define-values (lines line _active _rest)
    (for/fold ([lines '()] [line '()] [active '()] [rest ranges]) ([a (in-list stops)] [b (in-list (cdr stops))])
      (define-values (starting later) (splitf-at rest (lambda (r) (<= (car r) a))))
      (define now (filter (lambda (r) (> (cadr r) a)) (append active starting)))
      (if (char=? (string-ref s a) #\newline)
          (values (cons (reverse line) lines) '() now later)
          (values lines
                  (cons (cons (substring s a b) (for/hasheq ([r (in-list now)]) (values (caddr r) (cadddr r)))) line)
                  now later))))
  (reverse (cons (reverse line) lines)))
