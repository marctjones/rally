#lang racket/base
;; What Rally asks of an open or save panel, as a value, and what becomes of its answer; no AppKit, so it is tested
;; on every OS and with no panel on anybody's screen (panels.rkt sets a panel from it, and shows it).
;;
;;   (make-panel-request mode title directory name filters multiple?) -> panel-request
;;       mode: 'open, 'save or 'folder (an open panel that chooses one folder); title, directory, name: strings or #f
;;       filters: (listof (list label (listof glob))); only "*.ext" globs restrict the panel, and "*" or "*.*" in any
;;       filter allows every type
;;   (panel-answer response paths) -> a list of path strings, or #f when the panel was cancelled or named none
;;       response: NSModalResponse; paths: a thunk for what it named, called only after OK
(require racket/contract/base racket/list)
(provide
 (contract-out
  [struct panel-request ([save? boolean?] [files? boolean?] [folders? boolean?] [multiple? boolean?]
                         [types (listof string?)] [any-type? boolean?]
                         [message (or/c #f string?)] [directory (or/c #f string?)] [name (or/c #f string?)])]
  [make-panel-request (-> (or/c 'open 'save 'folder) (or/c #f string?) (or/c #f string?) (or/c #f string?)
                          (listof (list/c string? (listof string?))) any/c panel-request?)]
  [panel-answer (-> exact-integer? (-> (listof (or/c #f string?))) (or/c #f (non-empty-listof string?)))]
  [filter-extensions (-> (listof (list/c string? (listof string?))) (values (listof string?) boolean?))]))

;; types: extensions without the dot; none for no restriction. message: above the files. name: what a save panel offers.
(struct panel-request (save? files? folders? multiple? types any-type? message directory name) #:transparent)

(define (make-panel-request mode title directory name filters multiple?)
  (define-values (types any?) (filter-extensions filters))
  (panel-request (eq? mode 'save) (eq? mode 'open) (eq? mode 'folder) (and multiple? (eq? mode 'open)) types any?
                 (and title (not (string=? title "")) title) directory (and (eq? mode 'save) name)))

(define NSModalResponseOK 1)
(define (panel-answer response paths)
  (define named (if (= response NSModalResponseOK) (filter values (paths)) '()))
  (and (pair? named) named))

(define (filter-extensions filters)
  (define globs (append* (map cadr filters)))
  (values (remove-duplicates
           (for*/list ([g (in-list globs)]
                       [m (in-value (regexp-match #rx"^[*][.]([^.*?]+)$" g))]
                       #:when m)
             (cadr m)))
          (and (for/or ([g (in-list globs)]) (member g '("*" "*.*"))) #t)))
