#lang racket/base
;; Rules for open source licenses in products: a SAMPLE, much simpler than the licenses, and not legal advice. Each rule says in words what
;; it takes to be so. What a license asks for is no rule: it is a record that a person can read and change.
;;
;; What the rules read, by the fields of the records:
;;   product   handed-out: copies go to others     served: others use it over a network
;;   component product, license, use: how it is part of the product, changed: whether you changed it
;;   license   reach: how far its source terms go  notice: its text goes with copies  mark: changes have to be marked
;;             clash: a license that it can't be joined with in one program
(require racket/contract/base "derive.rkt")
(provide (contract-out [license-rules (listof rule?)]
                       [uses (listof string?)]
                       [reaches (listof string?)]))

(define uses '("Linked in" "Runs beside it" "Only builds it"))
(define reaches '("Nothing" "Its files" "The library" "The whole program" "The whole program, also over a network" "Not known"))

(define-rule goes-out-linked "A component that is linked into a product goes out with it when the product is given to others."
  (goes-out P C) (product C P) (handed-out P #t) (use C "Linked in"))
(define-rule goes-out-beside "A component that runs beside a product goes out with it too. One that only builds the product does not."
  (goes-out P C) (product C P) (handed-out P #t) (use C "Runs beside it"))

(define-rule keep-notice "When a component goes out and its license asks for it, the copyright notice and the license text go along."
  (must P C "Include its copyright notice and license text") (goes-out P C) (license C L) (notice L #t))
(define-rule mark-changes "When a changed component goes out and its license asks for it, the changes are marked."
  (must P C "Say that you changed it") (goes-out P C) (changed C #t) (license C L) (mark L #t))

(define-rule strong "A license that reaches the whole program is a strong copyleft license."
  (strong L) (reach L "The whole program"))
(define-rule strong-network "So is one that reaches the whole program also over a network."
  (strong L) (reach L "The whole program, also over a network"))

(define-rule source-of-files "When a component goes out whose license reaches its files, the source of those files is available."
  (must P C "Make the source of its files available") (goes-out P C) (license C L) (reach L "Its files"))
(define-rule source-of-library "When a library goes out whose license reaches the library, its source is available, and people can use a changed version of it."
  (must P C "Offer the library's source, and let people use their own version of it") (goes-out P C) (license C L) (reach L "The library"))
(define-rule source-of-component "When a component under a strong copyleft license goes out, its complete source is offered."
  (must P C "Offer its complete source") (goes-out P C) (license C L) (strong L))
(define-rule source-over-network
  "When others use a product over a network, and a component in it was changed whose license reaches that far, they are offered the changed source."
  (must P C "Offer the changed source to those who use it over the network")
  (product C P) (served P #t) (changed C #t) (license C L) (reach L "The whole program, also over a network"))

(define-rule ask-whole "When a strong copyleft component is linked into a product that goes out, a person has to judge whether the whole product comes under its license."
  (ask P C "Does the whole product come under its license?") (goes-out P C) (use C "Linked in") (license C L) (strong L))
(define-rule ask-clash "When two components are linked into one product that goes out, and their licenses are said not to go together, a person has to look at it."
  (clash P C D) (goes-out P C) (goes-out P D) (use C "Linked in") (use D "Linked in") (license C L) (license D M) (clash-with L M))
(define-rule ask-unknown "When a component goes out whose license is not known, that has to be found out first."
  (ask P C "Under which license is it? Find out before the product goes out.") (goes-out P C) (license C L) (reach L "Not known"))

(define license-rules
  (list goes-out-linked goes-out-beside keep-notice mark-changes strong strong-network source-of-files source-of-library source-of-component
        source-over-network ask-whole ask-clash ask-unknown))
