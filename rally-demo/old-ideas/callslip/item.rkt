#lang racket/base
;; Callslip: what is published, as signed items that go out over Gopher, Gemini, HTTP and MCP.
;; An item: a few lines that say what it is, an empty line, and its text. What is signed is these bytes, so that every way of serving
;; them, and every copy, can be checked.
;;
;;   Item: fernhill.example/licenses/mit      the site and the path, so that it can't be passed off as another
;;   Version: 2                               1, 2, 3 ... and Previous: sha256:... from the second on
;;   Date: 2026-12-30T10:00:00Z
;;   Type: record                             menu, text, record or action, and no other
;;   Title: ...      Abstract: ...            one line each
;;   Author: ...     Origin: operator         or third-party: words that the site passes on from somebody else
;;   License: CC0-1.0   Usage: train-ai=n     what is granted (SPDX), and what is asked for (AIPREF): two different things
;;   State: current                           or retracted (it still can be read) or removed (nothing of it can)
;;   Readers: staff                           only where not everybody may read it
;;   Effect: send   Undo: none   Goes-to: ... an action's, all three
;;   Full: sha256:...   Full-size: 5210   Offer: ...   a paid text's: here is only its beginning. The whole is given out by itself, and is checked by this digest
;;   Correction: ...   Source: ...           what was wrong in the version before, and what this was made from
;;   Quote: 100                               how many words in a row the author agrees to have quoted
;;
;; A name that is not known here is kept and shown, and means nothing.
(require racket/contract/base racket/list racket/match racket/string file/sha1)
(provide
 (contract-out
  [struct item ([bytes bytes?] [fields (listof (cons/c string? string?))] [body string?])]
  [read-item (-> bytes? item?)]                                 ; raises where a rule is broken
  [write-item (-> (listof (cons/c string? string?)) string? item?)]
  [item-field (->* (item? string?) (any/c) any/c)]
  [item-site (-> item? string?)] [item-path (-> item? path/c)] [item-version (-> item? exact-positive-integer?)] [item-type (-> item? string?)]
  [item-digest (-> item? string?)]
  [digest-of (-> bytes? string?)]
  [show-hidden (-> string? string?)]
  [record-lines (-> item? (listof record-line?))]
  [struct record-line ([name string?] [kind string?] [value string?])])
 path/c)

(struct item (bytes fields body) #:transparent)
(struct record-line (name kind value) #:transparent)
(define (path/c s) (and (string? s) (regexp-match? #px"^(?:/|(?:/[a-z0-9][a-z0-9._-]*)+)$" s)))
(define types '("menu" "text" "record" "action"))
(define needed '("Item" "Version" "Date" "Type" "Title" "Abstract" "Author" "Origin" "License" "State"))

(define (item-field i name [default #f]) (match (assoc name (item-fields i)) [(cons _ v) v] [_ default]))
(define (item-place i) (regexp-match #px"^([a-z0-9.-]+)(/.*)$" (item-field i "Item")))
(define (item-site i) (second (item-place i)))
(define (item-path i) (third (item-place i)))
(define (item-version i) (string->number (item-field i "Version")))
(define (item-type i) (item-field i "Type"))
(define (digest-of bytes) (string-append "sha256:" (bytes->hex-string (sha256-bytes bytes))))
(define (item-digest i) (digest-of (item-bytes i)))

(define (write-item fields body)
  (read-item (string->bytes/utf-8 (string-append (string-append* (for/list ([f (in-list fields)]) (format "~a: ~a\n" (car f) (cdr f)))) "\n" body))))

(define (read-item bytes)
  (define (wrong why . more) (raise-user-error 'item (apply format why more)))
  (define s (with-handlers ([exn:fail:contract? (lambda (_) (wrong "it is not UTF-8"))]) (bytes->string/utf-8 bytes)))
  ;; one way to write a thing: line feeds, and no other control character
  (when (regexp-match? #px"\\p{Cc}" (string-replace s "\n" "")) (wrong "it has a control character"))
  (unless (string-suffix? s "\n") (wrong "its last line does not end"))
  (define cut (or (regexp-match-positions #rx"\n\n" s) (wrong "no empty line ends the fields")))
  (define fields
    (for/list ([l (in-list (string-split (substring s 0 (caar cut)) "\n" #:trim? #f))])
      (match (regexp-match #px"^([A-Z][A-Za-z-]*): (\\S|\\S.*\\S)$" l) [(list _ k v) (cons k v)] [_ (wrong "this is no field: ~a" l)])))
  (define twice (check-duplicates (map car fields)))
  (when twice (wrong "~a is there twice" twice))
  (define i (item bytes fields (substring s (cdar cut))))
  (define (must name rx) (unless (regexp-match? rx (item-field i name "")) (wrong "~a is missing or wrong" name)))
  (for ([n (in-list needed)]) (must n #rx"."))
  ;; what stands in a menu is one plain line: nothing in it may be hidden
  (for ([f (in-list fields)]) (unless (equal? (cdr f) (show-hidden (cdr f))) (wrong "~a has a hidden character" (car f))))
  (unless (and (item-place i) (path/c (item-path i))) (wrong "Item is wrong"))
  (must "Version" #px"^[1-9]\\d{0,8}$")
  (must "Date" #px"^\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ$")
  (must "Origin" #rx"^(operator|third-party)$")
  (must "State" #rx"^(current|retracted|removed)$")
  (unless (member (item-type i) types) (wrong "there is no type ~a" (item-type i)))
  (unless (= 1 (item-version i)) (must "Previous" #px"^sha256:[0-9a-f]{64}$"))
  (when (equal? "action" (item-type i))
    (must "Effect" #rx"^(create|change|delete|send|pay)$")
    (for ([n '("Undo" "Goes-to")]) (must n #rx".")))
  (when (equal? "record" (item-type i)) (record-lines i))
  (when (item-field i "Quote") (must "Quote" #px"^\\d{1,5}$"))
  (when (item-field i "Full")
    (unless (equal? "text" (item-type i)) (wrong "only a text has more of it elsewhere"))
    (must "Full" #px"^sha256:[0-9a-f]{64}$") (must "Full-size" #px"^[1-9]\\d{0,8}$") (must "Offer" #rx"."))
  i)

;; A record's line: Name (kind): value. A kind that can say little, such as a date or one of a few words, can be trusted with more than
;; free text can, so what is wrong for its kind is no record.
(define (record-lines i)
  (for/list ([l (in-list (string-split (item-body i) "\n"))])
    (match (regexp-match #px"^([^():]+) \\(([^()]+)\\): (.*)$" l)
      [(list _ name kind value)
       (unless (fits? kind value) (raise-user-error 'item "~a does not fit ~a" value kind))
       (record-line name kind value)]
      [_ (raise-user-error 'item "this is no line of a record: ~a" l)])))
(define (fits? kind value)
  (match kind
    ["text" #t]
    ["date" (regexp-match? #px"^\\d{4}-\\d\\d-\\d\\d$" value)]
    ["number" (and (regexp-match? #px"^-?\\d+(\\.\\d+)?$" value) #t)]
    ["yes/no" (and (member value '("yes" "no")) #t)]
    ["item" (path/c value)]
    [(regexp #rx"^one of: (.*)$" (list _ choices)) (and (member value (string-split choices ", ")) #t)]
    [_ #f]))

;; What a reader would not see is written out. Letters that join others, as in emoji and some scripts, are marked too: rather too much
;; than something that only a model reads.
(define (show-hidden s)
  (regexp-replace* #px"\\p{Cf}|\\p{Co}|[\uFE00-\uFE0F\U000E0100-\U000E01EF]|(?!\n)\\p{Cc}" s
                   (lambda (c) (format "[U+~a]" (string-upcase (number->string (char->integer (string-ref c 0)) 16))))))
