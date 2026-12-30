#lang racket/base
;; The register of records as menus: each record as its form, with links as lines to follow, and what follows from it by the license rules.
;; It reads a store and changes nothing. What is only proposed is not told.
;;   /table/ID   /record/ID   /search   /follows   /why/KEY of a fact that follows
(require racket/contract/base racket/list racket/match racket/string
         "protocol.rkt" "../base/store.rkt" "../records/model.rkt" "../records/conclusions.rkt" "reasons.rkt")
(provide (contract-out [records-answer (-> store? (-> string? string? (or/c #f string? (listof item?))))]
                       [records-port port/c]))
(define records-port 7071)

(define ((records-answer s) selector query)
  (define (record-item r) (menu (record-title s (thing-id r)) (string-append "/record/" (thing-id r))))
  (define (records-of table) (define fs (table-fields s table)) (define rs (table-records s table)) (if (pair? fs) (sort-records s rs (first fs)) rs))
  (define (section title items) (if (null? items) '() (list* (info "") (info title) items)))
  (define (all) (define d (what-follows s)) (values d (sort (map (lambda (f) (cons (fact-words s f) f)) (conclusions d #f)) string<? #:key car)))
  (define (why-items among found) (for/list ([p (in-list among)] #:when (member (cdr p) found)) (document (car p) (string-append "/why/" (fact-key (cdr p))))))
  (define (table-of id) (findf (lambda (t) (equal? id (thing-id t))) (tables s)))
  (match (string-split selector "/")
    [(list)
     (append (list (info "Records that this program shares. They can be read and not changed.") (info ""))
             (for/list ([t (in-list (tables s))]) (menu (format "~a (~a)" (thing-field t 'name) (length (table-records s (thing-id t)))) (string-append "/table/" (thing-id t))))
             (list (menu "What follows by rules" "/follows") (search "Search the records" "/search")))]
    [(list "table" id) (and (table-of id) (map record-item (records-of id)))]
    [(list "record" id)
     (define table (record-table-id s id))
     (define r (store-thing s id))
     (define-values (d among) (if table (all) (values #f '())))
     (and table
          (append
           (for/list ([p (in-list (layout-parts s (table-layout s table)))])
             (define f (part-field p))
             (define to (and (equal? "link" (field-type f)) (store-thing s (thing-field r (field-key f) ""))))
             (define line (format "~a: ~a" (field-label f) (record-text s r f)))
             (boxed (if to (menu line (string-append "/record/" (thing-id to))) (info line)) (part-row p) (part-column p) (part-width p) (part-lines p)))
           (append* (for/list ([p (in-list (leading-here s id))]) (section (format "~a that name this" (thing-field (table-of (record-table-id s (thing-id (cadr p)))) 'name)) (map record-item (cdr p)))))
           (section "What follows" (why-items among (conclusions d id)))))]
    [(list "search")
     (define words (string-split (string-foldcase query)))
     (define hits
       (if (null? words) '()
           (for*/list ([t (in-list (tables s))] [fs (in-value (table-fields s (thing-id t)))] [r (in-list (records-of (thing-id t)))]
                       #:when (let ([all (string-foldcase (string-join (map (lambda (f) (record-text s r f)) fs)))]) (andmap (lambda (w) (string-contains? all w)) words)))
             r)))
     (cons (info (format "~a record~a with “~a”" (length hits) (if (= 1 (length hits)) "" "s") query)) (map record-item hits))]
    [(list "follows")
     (define-values (d among) (all))
     (define-values (musts asks) (partition (lambda (p) (eq? 'must (cadr p))) among))
     (append (list (info "A sample, not legal advice. The rules are much simpler than the licenses."))
             (section "For a person to judge" (why-items among (map cdr asks)))
             (section "What has to be done" (why-items among (map cdr musts))))]
    [(list "why" key)
     (define-values (d among) (all))
     (define p (findf (lambda (p) (equal? key (fact-key (cdr p)))) among))
     (and p (reasons-text d (cdr p) (lambda (f) (fact-words s f)) "typed in the records"))]
    [_ #f]))
