#lang racket/base
;; A font picker (#588): the families this program can draw, found by typing, and a sample of the one chosen. For a value that
;; is a font of rally/draw, its size, weight and slant are chosen too.
;;
;;   (font-picker #:value family #:on-change (lambda (name) (signal-set! family name)))
;;   (font-picker #:value (font #:family "Inter" #:size 14) #:on-change (lambda (f) ...))
;;
;; #:value is a family name, a font, or a signal of one or the other, and #:on-change gets what #:value is: a name or a font. The families
;; are font-names of rally/draw. A family that has not the weight or the slant asked for is drawn in the nearest that it has, as the sample shows.
(require racket/contract/base racket/list racket/string "../rally/main.rkt" "../rally/draw.rkt" "../rally/element.rkt" "words.rkt" "private/parts.rkt")
(provide font-picker)

(define weights '((300 . light) (400 . regular) (500 . medium) (600 . semibold) (700 . bold) (900 . heavy)))
(define (weight-word w) (let ([known (assv w weights)]) (if known (kit-word (cdr known)) (number->string w))))

(define-control font-picker stack-type #:without '(orientation)
  (properties [value "Inter" #:contract (or/c string? font? signal?)]
              [on-change #f #:contract (or/c #f (takes/c (-> (or/c string? font?) any)))]
              [gap 8 #:contract (>=/c 0)])
  (lambda (opts pass)
    (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
    (define whole? (font? (signal-peek current)))
    (define names (font-names))
    (define typed (signal ""))
    (define shown
      (signal-map (lambda (q)
                    (define s (string-downcase q))
                    (if (string=? s "") names
                        (filter (lambda (n) (string-contains? (string-downcase n) s)) names)))
                  typed))
    ;; the name of the family, or #f for one of the system's kinds, which has none
    (define (family-of v) (if (string? v) v (let ([first-one (car (font-families v))]) (and (string? first-one) first-one))))
    (define (now) (signal-peek current))
    (define (choose-family! name) (choose! (if whole? (font-with (now) #:family name) name)))
    (pass column #:role 'group #:name (kit-word 'fonts) #:gap (hash-ref opts '#:gap)
          (text-field typed #:name (kit-word 'find-font) #:placeholder (kit-word 'find-font)
                      #:on-change (lambda (s) (signal-set! typed s)))
          (list-view #:grow 1 #:name (kit-word 'fonts) #:height 160
                     #:source (signal-map list-source shown)
                     #:selected (signal-map family-of current)
                     #:on-select (lambda (name) (when name (choose-family! name))))
          (if whole? (details current choose!) #f)
          (text (signal-map (lambda (v) (string-join (cons (kit-word 'sample) (let ([name (family-of v)]) (if name (list name) '()))) " \u2014 ")) current)
                #:font (signal-map (lambda (v) (if (string? v) (font #:family v #:size 16) v)) current)))))

;; The size, the weight and the slant of a signal of a font
(define (details current choose!)
  (define first-weight (font-weight (signal-peek current)))
  (define offered (sort (remove-duplicates (cons first-weight (map car weights))) <))   ; one that is none of the usual ones stays to be chosen again
  (define (index-of-weight f) (or (index-of offered (font-weight f)) (index-of offered (argmin (lambda (w) (abs (- w (font-weight f)))) offered))))
  (wrap-row #:gap 8 #:line-gap 8
            (number-field (signal-map font-size current) #:name (kit-word 'font-size) #:min 1 #:max 999 #:decimals 1 #:width 84
                          #:on-change (lambda (n) (choose! (font-with (signal-peek current) #:size n))))
            (choice (map weight-word offered) #:name (kit-word 'font-weight) #:width 116 #:selection (signal-map index-of-weight current)
                    #:on-change (lambda (i) (choose! (font-with (signal-peek current) #:weight (list-ref offered i)))))
            (checkbox (kit-word 'italic) #:checked? (signal-map (lambda (f) (not (eq? (font-slant f) 'normal))) current)
                      #:on-change (lambda (on?) (choose! (font-with (signal-peek current) #:slant (if on? 'italic 'normal)))))))
