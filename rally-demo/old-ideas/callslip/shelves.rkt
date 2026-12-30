#lang racket/base
;; Three shelves on this computer: an open source project, a nonprofit's open data and a company's own.   racket shelves.rkt [FOLDER]
;; It writes into FOLDER what ask.rkt and check.rkt need: where each shelf is and its key. The keys are new each time.
(require racket/contract/base racket/cmdline racket/file json "sign.rkt" "action.rkt" "doors.rkt" "project.rkt" "open-data.rkt" "company.rkt")
(provide (contract-out [struct shelves ([project door?] [table door?] [company door?] [keys (listof string?)] [close! (-> any)])]
                       [open-shelves (->* () ((listof exact-nonnegative-integer?)) shelves?)]
                       [write-shelves (-> shelves? path-string? void?)]))
(struct shelves (project table company keys close!))

(define (open-shelves [ports '(0 0 0)])
  (define keys (list (new-secret) (new-secret) (new-secret)))
  (define no-desk (new-desk (lambda (_) "Nothing can be asked for here.")))
  (define (public lib port) (open-http (lambda (token) (and (not token) lib)) no-desk port))
  (define c (open-company (caddr keys)))
  (define doors
    (list (public (project-site (car keys)) (car ports)) (public (open-data-site (cadr keys)) (cadr ports))
          (open-http (lambda (_) #f) (company-desk c) (caddr ports) #:passes (company-passes c) #:seen-by (company-seen-by c))))
  (shelves (car doors) (cadr doors) (caddr doors) (map public-key keys) (lambda () (for ([d (in-list doors)]) ((door-close! d))))))
(define (write-shelves s folder)
  (make-directory* folder)
  (define (one name door key) (hasheq 'title name 'address (format "http://127.0.0.1:~a" (door-port door)) 'key key))
  (call-with-output-file (build-path folder "shelves.json") #:exists 'truncate
    (lambda (out) (write-json (hasheq 'project (one project-name (shelves-project s) (car (shelves-keys s))) 'table (one open-data-name (shelves-table s) (cadr (shelves-keys s)))
                                      'company (one company-name (shelves-company s) (caddr (shelves-keys s)))) out)))
  (void))
(module+ main
  (define folder (command-line #:program "shelves" #:args ([folder (build-path (find-system-path 'temp-dir) "callslip-shelves")]) folder))
  (define s (open-shelves '(7081 7082 7083)))
  (write-shelves s folder)
  (printf "An open source project:  http://127.0.0.1:7081/\nA nonprofit's open data: http://127.0.0.1:7082/\nA company's own:         http://127.0.0.1:7083/   sign in as priya-sample (engineering) or tomas-sample (legal)\n\nThe keys are in ~a. Then:\n  racket ask.rkt ~a\n" (build-path folder "shelves.json") folder)
  (flush-output)
  (with-handlers ([exn:break? void]) (sync never-evt)))
