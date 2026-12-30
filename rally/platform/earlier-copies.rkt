#lang racket/base
;; Earlier copies of a file, for a program that saves by itself: it saves a mistake as readily as anything else, and Undo ends with
;; the program. Each copy is a whole file, named by when it was made, in a folder that the program chooses.
;;
;;   (keep-earlier-copy! folder file)    a copy of file as it is now, after it was saved: a document's #:on-saved is the place
;;   (earlier-copies folder)             those there are, the newest first
;;
;; Not every copy stays: of the last hour one a minute, of the last day one an hour, of the last 60 days one a day, and before that one
;; a month, always the newest of its time. So there are never many, and what was lost lately is found with little missing.
(require racket/contract/base racket/file racket/list racket/path "disk.rkt")
(provide
 (contract-out
  [struct earlier-copy ([file path?] [time exact-nonnegative-integer?])]
  [keep-earlier-copy! (->* (path-string? path-string?) (#:now exact-nonnegative-integer?) void?)]
  [earlier-copies (-> path-string? (listof earlier-copy?))]))

(struct earlier-copy (file time) #:transparent)
(define-values (minute hour day) (values 60 3600 86400))

(define (keep-earlier-copy! folder file #:now [now (current-seconds)])
  (make-directory* folder)
  (define extension (path-get-extension file))
  (define to (build-path folder (string-append (number->string now) (if extension (bytes->string/locale extension #\_) ""))))
  (define part (build-path folder "part"))
  (copy-file file part #t)
  (put-in-place! part to)
  (define kept (stay (earlier-copies folder) now))
  (for ([c (in-list (earlier-copies folder))] #:unless (member c kept)) (delete-file (earlier-copy-file c))))

(define (earlier-copies folder)
  (define found
    (for*/list ([p (in-list (if (directory-exists? folder) (directory-list folder #:build? #t) '()))]
                [m (in-value (regexp-match #px#"^(\\d{1,15})(?:[.][^.]*)?$" (path->bytes (file-name-from-path p))))]
                #:when m)
      (earlier-copy p (string->number (bytes->string/latin-1 (cadr m))))))
  (sort found > #:key earlier-copy-time))

;; Those that stay: the first of each span, and copies are the newest first. A clock that was set back makes no copy go.
(define (stay copies now)
  (define (span c)
    (define t (earlier-copy-time c))
    (define age (- now t))
    (cond [(< age 0) (list 'later t)]
          [(< age hour) (list 'minute (quotient t minute))]
          [(< age day) (list 'hour (quotient t hour))]
          [(< age (* 60 day)) (list 'day (quotient t day))]
          [else (list 'month (quotient t (* 30 day)))]))
  (remove-duplicates copies equal? #:key span))
