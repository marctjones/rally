#lang racket/base
;; A font picker (#588): the families this program can draw, found by typing, and a sample of the one chosen.
;;
;;   (font-picker #:value family #:on-change (lambda (name) (signal-set! family name)))
;;
;; #:value is a family name or a signal of one. #:on-change gets the name. The list is font-names of rally/draw.
(require racket/contract/base racket/string "../rally/main.rkt" "../rally/draw.rkt" "../rally/element.rkt" "words.rkt" "private/parts.rkt")
(provide font-picker)

(define-control font-picker stack-type #:without '(orientation)
  (properties [value "Inter" #:contract (or/c string? signal?)]
              [on-change #f #:contract (or/c #f (takes/c (-> string? any)))]
              [gap 8 #:contract (>=/c 0)])
  (lambda (opts pass)
    (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
    (define names (font-names))
    (define typed (signal ""))
    (define shown
      (signal-map (lambda (q)
                    (define s (string-downcase q))
                    (if (string=? s "") names
                        (filter (lambda (n) (string-contains? (string-downcase n) s)) names)))
                  typed))
    (pass column #:role 'group #:name (kit-word 'fonts) #:gap (hash-ref opts '#:gap)
          (text-field typed #:name (kit-word 'find-font) #:placeholder (kit-word 'find-font)
                      #:on-change (lambda (s) (signal-set! typed s)))
          (list-view #:grow 1 #:name (kit-word 'fonts) #:height 160
                     #:source (signal-map list-source shown)
                     #:selected current
                     #:on-select (lambda (name) (when name (choose! name))))
          (text (signal-map (lambda (name) (string-append (kit-word 'sample) " — " name)) current)
                #:font (signal-map (lambda (name) (font #:family name #:size 16)) current)))))
