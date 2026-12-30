#lang racket/base
;; One question that no shelf can answer alone: may we ship this library in our product, and what has to go along?
;;
;;   racket ask.rkt [--pass-file FILE] [--request WHY] FOLDER        FOLDER is where shelves.rkt wrote what the shelves are
;;
;; There is no model in it: it follows menus and reads records, as an assistant would, so that the answer can be tested. Every statement names
;; the exact items that it rests on, each with its version and digest, and check.rkt looks each of them up again.
(require racket/contract/base racket/cmdline racket/file racket/list racket/match racket/string json "item.rkt" "client.rkt")
(provide
 (contract-out
  [struct shelf ([name string?] [at site?])]
  [read-shelves (->* (path-string?) ((or/c #f string?)) (hash/c symbol? shelf?))]
  [struct answer ([verdict string?] [statements (listof (cons/c string? (listof item?)))] [include (listof (cons/c string? (listof item?)))] [request (or/c #f (hash/c symbol? string?))])]
  [may-we-ship (-> shelf? shelf? (or/c #f shelf?) answer?)]             ; the project, the table of licenses, and the company's shelf for who has a pass
  [answer->string (-> answer? string?)]
  [cite (-> item? string?)]))
(struct shelf (name at))
(struct answer (verdict statements include request))
(define (cite i) (format "~a@~a ~a" (item-field i "Item") (item-version i) (item-digest i)))

(define (read-shelves folder [pass #f])
  (for/hash ([(k v) (in-hash (call-with-input-file (build-path folder "shelves.json") read-json))])
    (values k (shelf (hash-ref v 'title) (site (hash-ref v 'address) (hash-ref v 'key) (and (eq? k 'company) pass))))))

(define (value i name) (for/or ([l (in-list (record-lines i))]) (and (equal? name (record-line-name l)) (record-line-value l))))
(define (yes? i name) (equal? "yes" (value i name)))
(define (records-in s path) (filter (lambda (i) (equal? "record" (item-type i))) (get-items (shelf-at s) path)))
(define (listed names) (string-join names ", "))

(define (may-we-ship project table company)
  ;; the newest release is the first that the menu names
  (define releases (get-items (shelf-at project) "/releases"))
  (define release (second releases))
  (define version (last (string-split (item-field release "Title") " ")))
  (define parts (records-in project "/parts"))
  (define terms (for/hash ([i (in-list (records-in table "/licenses"))]) (values (value i "SPDX") i)))
  (define-values (rules allowed approvals)
    (if company
        (values (get-item (shelf-at company) "/open-source/policy") (get-item (shelf-at company) "/open-source/allowed") (records-in company "/open-source/approvals"))
        (values #f #f '())))
  (define (may id) (or (and allowed (value allowed id)) "not said"))
  (define better '("yes" "ask the desk" "not said" "no"))
  ;; "A OR B" is a choice, and "A AND B" is both
  (define (chosen part)
    (define choices (map (lambda (c) (string-split c " AND ")) (string-split (value part "License") " OR ")))
    (define (worst ids) (apply max (map (lambda (id) (index-of better (may id))) ids)))
    (argmin worst choices))
  (define used (remove-duplicates (append-map chosen parts)))
  (define (parts-under id) (filter (lambda (p) (member id (chosen p))) parts))
  (define unknown (filter (lambda (id) (not (hash-ref terms id #f))) used))
  (define (those what) (filter (lambda (id) (equal? what (may id))) used))
  (define for-this (filter (lambda (a) (and (equal? "Rally" (value a "Library")) (equal? version (value a "Library version")) (equal? "a product" (value a "For")))) approvals))
  (define approved (findf (lambda (a) (equal? "approved" (value a "Decision"))) for-this))
  (define refused (findf (lambda (a) (equal? "refused" (value a "Decision"))) for-this))
  (define waiting (findf (lambda (a) (equal? "waiting" (value a "Decision"))) for-this))
  (define others (filter (lambda (a) (and (equal? "Rally" (value a "Library")) (not (memq a for-this)))) approvals))
  (define copyleft (filter (lambda (id) (define t (hash-ref terms id #f)) (and t (yes? t "Source to be offered"))) used))
  (define statements
    (append
     (list (cons (format "The newest version is Rally ~a, with ~a parts under ~a licenses." version (length parts) (length used)) (list release)))
     (if (null? copyleft) (list (cons "None of these licenses asks for source to be offered." (filter values (map (lambda (id) (hash-ref terms id #f)) used))))
         (map (lambda (id) (cons (format "~a asks for source to be offered." id) (list (hash-ref terms id)))) copyleft))
     (if (null? unknown) '() (list (cons (format "The table says nothing about ~a." (listed unknown)) '())))
     (if allowed
         (append
          (for/list ([w '("no" "not said" "ask the desk")] [say '("We don't allow" "Our list says nothing about" "Our list says to ask the desk about")] #:unless (null? (those w)))
            (cons (format "~a ~a. It is in ~a." say (listed (those w)) (listed (map (lambda (p) (item-field p "Title")) (append-map parts-under (those w))))) (cons allowed (append-map parts-under (those w)))))
          (list (cons "All other licenses in it are allowed." (list allowed)))
          (for/list ([a (in-list (append for-this others))])
            (cons (format "Rally ~a for ~a: ~a." (value a "Library version") (value a "For") (value a "Decision")) (list a)))
          (list (cons "Our policy wants an approval for the version and the use, before it is shipped." (list rules))))
         '())))
  (define verdict
    (cond [(not company) "We can't tell: without a pass to our own shelf there is nothing to say what we allow. What has to go along is below."]
          [refused (format "No. The desk refused Rally ~a for a product." version)]
          [(pair? (those "no")) (format "No. ~a is not allowed in our products." (listed (those "no")))]
          [approved (format "Yes. Rally ~a is approved for a product. What is below has to go along." version)]
          [waiting (format "Not yet. The request for Rally ~a waits for the open source desk." version)]
          [else (format "Not yet. Rally ~a has no approval for a product, and somebody has to ask for it." version)]))
  (define with-notices (filter (lambda (p) (value p "Notices")) parts))
  (define include
    (append (for/list ([id (in-list used)] #:do [(define t (hash-ref terms id #f))] #:when t)
      (cons (format "~a: ~a For ~a." id (value t "What goes with a binary") (listed (map (lambda (p) (item-field p "Title")) (parts-under id)))) (cons t (parts-under id))))
            (for/list ([p (in-list with-notices)]) (cons (format "~a: its file of notices, at ~a." (item-field p "Title") (value p "Notices")) (list p)))))
  (answer verdict statements include
          (and company (not approved) (not refused) (not waiting) (null? (those "no"))
               (hasheq 'library "Rally" 'version version 'for "a product"
                       'why (format "~a parts. Licenses: ~a.~a" (length parts) (listed used) (if (null? (those "ask the desk")) "" (format " To be asked about: ~a." (listed (those "ask the desk")))))))))

(define (answer->string a)
  (define cited (remove-duplicates (append-map cdr (append (answer-statements a) (answer-include a))) equal? #:key cite))
  (define (marks is) (if (null? is) "" (string-append " [" (string-join (map (lambda (i) (number->string (add1 (index-of cited i (lambda (x y) (equal? (cite x) (cite y))))))) is) ", ") "]")))
  (define (lines xs) (map (lambda (x) (string-append "- " (car x) (marks (cdr x)))) xs))
  (string-join (append (list "May we ship Rally in our product, and what has to go along?" "" (answer-verdict a) "" "Why") (lines (answer-statements a))
                       (list "" "What has to go along, by license. A part's own text is at its address with /license after it.") (lines (answer-include a))
                       (list "" "What this rests on. Each signature was checked; racket check.rkt looks them up again.")
                       (for/list ([i (in-list cited)] [n (in-naturals 1)]) (format "[~a] ~a" n (cite i))) '(""))
               "\n"))

(module+ main
  (define pass #f) (define why #f)
  (define folder (command-line #:program "ask" #:once-each [("--pass-file") f "A file with your pass to the company's shelf, for /open-source" (set! pass (string-trim (file->string f)))]
                               [("--request") w "Where an approval is missing: ask for it, and why. It waits for you in the browser" (set! why w)] #:args (folder) folder))
  (define shelves (read-shelves folder pass))
  (define a (may-we-ship (hash-ref shelves 'project) (hash-ref shelves 'table) (and pass (hash-ref shelves 'company))))
  (display (answer->string a))
  (when (and why (answer-request a))
    (define at (shelf-at (hash-ref shelves 'company)))
    (define r (ask-plan at "/open-source/approve" (item-digest (get-item at "/open-source/approve")) (hash-update (answer-request a) 'why (lambda (w) (format "~a ~a" why w)))))
    (if (string? r) (raise-user-error r)
        (printf "\nNothing has been done yet. This request waits for you at ~a~a:\n\n~a" (site-base at) (hash-ref r 'waits) (hash-ref r 'plan)))))
