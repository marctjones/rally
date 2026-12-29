#lang racket/base
;; Copies of unsaved work with no window (rally #415): kept, found by the next program, taken by one of two, and thrown away.
;; What rally's document does with them is in rally's own tests.
(require "temp.rkt" rackunit racket/file racket/list rally/platform/paths rally/platform/recovery)

(define dir (make-temporary-file "rally-platform-recovery-~a" 'directory))
(current-paths-backend (make-test-paths-backend dir))
(define file (build-path dir "own.txt"))
(define (keep! s text #:path [path #f] #:stamp [stamp #f])
  (slot-write! s #:extension #".txt" #:path path #:stamp stamp (lambda (p) (display-to-file text p))))
(define (texts name) (sort (map (lambda (r) (file->string (recovery-file r))) (recoveries name)) string<?))
(define (folders name) (directory-list (build-path (app-dirs-data (app-paths name)) "Recovery") #:build? #t))

(test-case "rally is not loaded"
  (check-false (for/or ([m '(rally rally/editor rally/draw)]) (module-declared? m #f)) "none is declared in this process"))

(test-case "a copy is found once its process let go of it, with what it is a copy of"
  (define program (make-custodian))
  (define s (parameterize ([current-custodian program]) (take-slot "One")))
  (keep! s "first" #:path file #:stamp '(12 34))
  (keep! s "second" #:path file #:stamp '(12 34))
  (check-equal? (recoveries "One") '() "it is still held")
  (custodian-shutdown-all program)
  (define left (recoveries "One"))
  (check-equal? (length left) 1)
  (define r (first left))
  (check-equal? (list (file->string (recovery-file r)) (recovery-path r) (recovery-stamp r)) (list "second" file '(12 34)))
  (check-true (<= 0 (- (current-seconds) (recovery-time r)) 60)))

(test-case "a copy follows its file to another name, and a copy with another ending takes its place"
  (define program (make-custodian))
  (define s (parameterize ([current-custodian program]) (take-slot "Moved")))
  (define other (build-path dir "other.md"))
  (slot-moved! s #:path other #:stamp '(1 2))      ; nothing is kept yet
  (keep! s "text" #:path file #:stamp '(12 34))
  (slot-moved! s #:path other #:stamp '(56 78))
  (define (left) (define all (recoveries "Moved")) (for/list ([r all]) (list (file->string (recovery-file r)) (recovery-path r) (recovery-stamp r))))
  (slot-write! s #:extension #".md" #:path other #:stamp '(56 78) (lambda (p) (display-to-file "newer" p)))
  (check-equal? (map path->string (sort (for/list ([p (directory-list (first (folders "Moved")))]) p) path<?)) '("about.rktd" "copy.md" "lock"))
  (slot-moved! s #:path file #:stamp #f)
  (custodian-shutdown-all program)
  (check-equal? (left) (list (list "newer" file #f))))

(test-case "one program takes a copy and goes on with it; it is there until it is deleted"
  (define r (first (recoveries "One")))
  (define s (recovery-slot r))
  (check-pred slot? s)
  (check-false (recovery-slot r) "another took it")
  (recovery-discard! r)
  (check-true (file-exists? (recovery-file r)) "and what another holds is not thrown away")
  (keep! s "third" #:path file)
  (slot-release! s)
  (check-equal? (texts "One") '("third"))
  (define again (recovery-slot (first (recoveries "One"))))
  (slot-delete! again)
  (check-equal? (list (recoveries "One") (folders "One")) '(() ())))

(test-case "a document may have several copies"
  (define slots (for/list ([text '("a" "b" "c")]) (define s (take-slot "Many")) (keep! s text #:path file) s))
  (for-each slot-release! slots)
  (check-equal? (texts "Many") '("a" "b" "c"))
  (for-each recovery-discard! (recoveries "Many"))
  (check-equal? (folders "Many") '()))

(test-case "a copy that does not say whose it is, is found; a folder without a whole copy is not"
  (define s (take-slot "Lost"))
  (keep! s "all of it" #:path file)
  (define folder (first (folders "Lost")))
  (for ([about (list "" "(\"copy.t")])
    (display-to-file about (build-path folder "about.rktd") #:exists 'truncate)
    (when (slot? s) (slot-release! s))
    (define left (recoveries "Lost"))
    (check-equal? (map recovery-path left) '(#f) (format "with ~s" about))
    (check-equal? (texts "Lost") '("all of it")))
  (recovery-discard! (first (recoveries "Lost")))
  (define half (take-slot "Lost"))
  (check-exn #rx"no room" (lambda () (slot-write! half #:extension #".txt" #:path #f #:stamp #f
                                                 (lambda (p) (display-to-file "hal" p) (error "no room")))))
  (slot-release! half)
  (check-equal? (recoveries "Lost") '())
  (check-equal? (length (folders "Lost")) 1 "a young one may be another program's that is just being made"))

(delete-directory/files dir)
