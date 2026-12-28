#lang racket/base
;; A font as a value (layer 0; docs/DESIGN.md §6 "Drawing values"): what a text asks for, which a drawing backend finds
;; or stands in for. Immutable, and equal to another that says the same. Pure.
;;
;;   (font #:family '("Inter" system) #:size 14 #:weight 'normal #:slant 'normal #:features (hash))
;;       family     a name, a kind ('system, the interface's own; 'monospace, for code; 'serif; 'sans-serif), or a list of
;;                  these, the one to prefer first: a character the first has not is looked for in the next
;;       size       in logical pixels
;;       weight     100 (thin) to 1000, or a name: 'light is 300, 'normal 400, 'semibold 600, 'bold 700
;;       features   OpenType features by their tags, as (hash "tnum" 1) for figures of one width
;;   (font-with f #:weight 'bold)   f, but for what is given
(require "../base/contract.rkt" racket/list)
(define weights (hasheq 'thin 100 'ultralight 200 'light 300 'semilight 350 'book 380 'normal 400 'medium 500 'semibold 600
                        'bold 700 'ultrabold 800 'heavy 900 'ultraheavy 1000))
(define kind/c (or/c 'system 'monospace 'serif 'sans-serif))
;; A list of families is written with commas between them, for Skia's library and in CSS: no family has one in its name.
(define name/c (and/c string? #px"^[^,\0]+$"))
(define family/c (or/c name/c kind/c))
(define families/c (or/c family/c (non-empty-listof family/c)))
(define size/c (and/c rational? (>/c 0)))
(define weight/c (or/c (integer-in 100 1000) 'thin 'ultralight 'light 'semilight 'book 'normal 'medium 'semibold 'bold 'ultrabold 'heavy 'ultraheavy))
(define slant/c (or/c 'normal 'slant 'italic))
(define features/c (hash/c (and/c string? #px"^[ -~]{4}$") exact-nonnegative-integer? #:immutable #t #:flat? #t))
(provide
 (contract-out
  [rename new-font font (->* () (#:family families/c #:size size/c #:weight weight/c #:slant slant/c #:features features/c) font?)]
  [font? (-> any/c boolean?)]
  [font-families (-> font? (non-empty-listof family/c))]
  [font-size (-> font? size/c)]
  [font-weight (-> font? (integer-in 100 1000))]
  [font-slant (-> font? slant/c)]
  [font-features (-> font? features/c)]
  [font-with (->* (font?) (#:family families/c #:size size/c #:weight weight/c #:slant slant/c #:features features/c) font?)]
  [weight/c flat-contract?]
  [slant/c flat-contract?]))

;; The size is inexact and the weight a number, so two fonts that say the same are equal.
(struct font (families size weight slant features) #:transparent)
;; Named as it is called, for what an error says (rally #404).
(define new-font
  (procedure-rename
   (lambda (#:family [family 'system] #:size [size 14] #:weight [weight 'normal] #:slant [slant 'normal] #:features [features (hash)])
     (font (if (pair? family) (remove-duplicates family) (list family)) (exact->inexact size)
           (if (symbol? weight) (hash-ref weights weight) weight) slant features))
   'font))
(define (font-with f #:family [family (font-families f)] #:size [size (font-size f)] #:weight [weight (font-weight f)]
                   #:slant [slant (font-slant f)] #:features [features (font-features f)])
  (new-font #:family family #:size size #:weight weight #:slant slant #:features features))
