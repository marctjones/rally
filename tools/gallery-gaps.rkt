#lang racket/base
;; Keeps what the gallery says is missing (demo/gallery.rkt) in step with the issues. Run by hand; it asks GitHub's gh.
;;
;;   racket tools/gallery-gaps.rkt
;;
;; Writes the gaps whose issue is closed, which are to go, and the open issues no page names, to decide on: many
;; of those are about the code and not about what a person using an application lacks. Exits with 1 for the first kind.
(require racket/list racket/port racket/system json "../demo/gallery.rkt" "../demo/gallery/page.rkt")

(define (open-issues)
  (define gh (or (find-executable-path "gh") (raise-user-error "gallery-gaps: GitHub's gh is not installed")))
  (define out
    (with-output-to-string
      (lambda ()
        (unless (system* gh "issue" "list" "-R" "marctjones/rally" "--state" "open" "--limit" "1000" "--json" "number,title")
          (raise-user-error "gallery-gaps: gh could not list the issues")))))
  (for/hasheqv ([i (in-list (string->jsexpr out))]) (values (hash-ref i 'number) (hash-ref i 'title))))

(module+ main
  (define open (open-issues))
  (define gaps (all-gaps gallery-pages))
  (define gone (filter (lambda (g) (not (hash-ref open (gap-issue g) #f))) gaps))
  (define named (map gap-issue gaps))
  (printf "Listed as missing, and closed:\n")
  (for ([g (in-list gone)]) (printf "  #~a ~a\n" (gap-issue g) (gap-what g)))
  (printf "Open, and not listed:\n")
  (for ([n (in-list (sort (remove* named (hash-keys open)) <))]) (printf "  #~a ~a\n" n (hash-ref open n)))
  (exit (if (null? gone) 0 1)))
