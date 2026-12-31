#lang racket/base
;; Speed and resource use, measured the same way every time, and saved so a later run can compare.
;; Headless: it opens no window. It measures with rally-tools/start-bench.rkt, rally-tools/component-bench.rkt and
;; rally-tools/text-keys-bench.rkt, and holds
;; a figure only to a saved budget: those of rally-tests/rally-start-budget-test.rkt and of
;; rally-tools/component-bench.rktd. A time is written and compared, and never fails a check.
;;
;;   racket rally-tools/speed-suite.rkt                         start, every control, every gallery page, the text keys; write the figures
;;   racket rally-tools/speed-suite.rkt --compare FILE          beside an earlier saved file
;;   racket rally-tools/speed-suite.rkt --only button,kit       some controls, pages or text scenarios; start is still measured
;;   racket rally-tools/speed-suite.rkt --no-check              write the figures and do not hold them to a budget
;;
;; The saved file is rally-tools/speed-suite.rktd. It has the date, the commit, the machine and the Racket version.
;; Start: MB allocated until the first frame, modules loaded, MB Racket holds at rest, and the times.
;; A control: elements, KB allocated to make and show it, KB held, KB allocated by one change, and the times.
;; A gallery page: the time of its exercise and the KB that one step allocates.
;; A text scenario (a key in a text view or a field): the time and the KB of a key, and the painter runs for it.
(require racket/contract/base racket/list racket/format racket/string racket/runtime-path racket/pretty
         racket/cmdline racket/date racket/system racket/port racket/os
         "start-bench.rkt" "component-bench.rkt" "text-keys-bench.rkt")
(provide (contract-out [measure-suite (->* () ((or/c #f (listof symbol?)) exact-positive-integer?) hash?)]
                       [saved-metrics (->* () ((or/c #f path-string?)) (or/c #f list?))]
                       [write-metrics! (->* (hash?) ((or/c #f path-string?)) void?)]
                       [check-metrics (-> hash? (listof string?))]
                       [metrics-file path?]))
(define-runtime-path metrics-file "speed-suite.rktd")
(define-runtime-path here ".")

;; Those of rally-tests/rally-start-budget-test.rkt: a tenth more than was measured (macOS arm64, Racket 9.3, 2026-12-22).
(define start-budget (hasheq 'allocated 415 'modules 495 'memory 167))
(define start-runs 5)

;; Headless, and neither of the settings that put a window on a screen.
(define (headless-environment)
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RALLY_HOST" #"headless")
  (environment-variables-set! env #"RALLY_ON_SCREEN" #f)
  (environment-variables-set! env #"RALLY_HIDDEN" #f)
  (putenv "RALLY_HOST" "headless")
  env)

(define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))
(define (rounded v) (if (exact-integer? v) v (/ (round (* v 100)) 100.0)))
(define (number v [digits 1] [width 10])
  (~a (~r (if (zero? digits) (inexact->exact (round v)) v) #:precision (if (zero? digits) 0 (list '= digits)))
      #:min-width width #:align 'right))

(define (this-commit)
  (define git (find-executable-path "git"))
  (if (not git) ""
      (string-trim
       (with-output-to-string
         (lambda ()
           (parameterize ([current-directory (simplify-path (path->complete-path here))])
             (unless (system* git "rev-parse" "HEAD") (error 'speed-suite "git rev-parse failed"))))))))

(define (when-now)
  (parameterize ([date-display-format 'iso-8601])
    (date->string (seconds->date (current-seconds) #f) #t)))

;; Median of start-runs launches, on the headless host.
(define (measure-start-figures)
  (define env (headless-environment))
  (define all (parameterize ([current-environment-variables env])
                (for/list ([_ start-runs]) (measure-start))))
  (for/hasheq ([k '(wall cpu allocated modules memory)])
    (values k (median (map (lambda (h) (hash-ref h k)) all)))))

(define (wanted? only name) (or (not only) (memq name only)))

;; -> a hash with 'when 'commit 'machine 'host 'racket 'start 'controls 'pages 'text
(define (measure-suite [only #f] [runs start-runs])
  (set! start-runs runs)
  (parameterize ([current-environment-variables (headless-environment)])
    (putenv "RALLY_HOST" "headless")
    (printf "start\n")
    (flush-output)
    (define start (measure-start-figures))
    (printf "~a~a\n" (~a "figure" #:width 17)
            (string-append* (for/list ([h '("allocated MB" "modules" "memory MB" "wall ms" "cpu ms")]) (~a h #:min-width 12 #:align 'right))))
    (printf "~a~a~a~a~a~a\n" (~a "start" #:width 17)
            (number (hash-ref start 'allocated) 1 12) (number (hash-ref start 'modules) 0 12)
            (number (hash-ref start 'memory) 1 12) (number (hash-ref start 'wall) 1 12) (number (hash-ref start 'cpu) 1 12))
    (flush-output)
    (define controls
      (for/hasheq ([name (in-list control-names)] #:when (wanted? only name))
        (printf "control ~a\n" name)
        (flush-output)
        (values name (measure-control name))))
    (printf "~a~a\n" (~a "control" #:width 17)
            (string-append* (for/list ([h '("held KB" "alloc KB" "change ms")]) (~a h #:min-width 10 #:align 'right))))
    (for ([name (in-list control-names)] #:when (hash-has-key? controls name))
      (define f (hash-ref controls name))
      (printf "~a~a~a~a\n" (~a name #:width 17) (number (hash-ref f 'held)) (number (hash-ref f 'alloc)) (number (hash-ref f 'change) 2))
      (flush-output))
    (define pages
      (for/hasheq ([id (in-list (page-names))] #:when (wanted? only id))
        (printf "page ~a\n" id)
        (flush-output)
        (values id (measure-page id))))
    (printf "~a~a\n" (~a "page" #:width 16)
            (string-append* (for/list ([h '("median ms" "alloc KB")]) (~a h #:min-width 10 #:align 'right))))
    (for ([id (in-list (page-names))] #:when (hash-has-key? pages id))
      (define f (hash-ref pages id))
      (printf "~a~a~a  ~a\n" (~a id #:width 16) (number (hash-ref f 'change) 2) (number (hash-ref f 'alloc)) (hash-ref f 'what))
      (flush-output))
    (define text
      (for/hasheq ([r (in-list (measure-text only))])
        (values (car r) (cdr r))))
    (hash 'when (when-now) 'commit (this-commit) 'machine this-machine 'host (gethostname)
          'racket (version) 'start start 'controls controls 'pages pages 'text text)))

(define (hash->alist h keys)
  (for/list ([k (in-list keys)] #:when (hash-has-key? h k)) (cons k (rounded (hash-ref h k)))))

(define (metrics->datum m)
  (define start (hash-ref m 'start))
  (define controls (hash-ref m 'controls))
  (define pages (hash-ref m 'pages))
  (define text (hash-ref m 'text))
  `((when ,(hash-ref m 'when))
    (commit ,(hash-ref m 'commit))
    (machine ,(hash-ref m 'machine) ,(hash-ref m 'host))
    (racket ,(hash-ref m 'racket))
    (start ,@(hash->alist start '(allocated modules memory wall cpu)))
    (controls ,@(for/list ([name (in-list control-names)] #:when (hash-has-key? controls name))
                  (cons name (hash->alist (hash-ref controls name)
                                          '(elements new held alloc make first change slowest cpu)))))
    (pages ,@(for/list ([id (in-list (page-names))] #:when (hash-has-key? pages id))
               (cons id (hash->alist (hash-ref pages id) '(change p95 slowest cpu alloc)))))
    (text ,@(for/list ([name (in-list text-scenario-names)] #:when (hash-has-key? text name))
              (cons name (hash->alist (hash-ref text name) '(ms alloc paints keys)))))))

(define (saved-metrics [file #f])
  (define path (or file metrics-file))
  (and (file-exists? path) (call-with-input-file path read)))

(define (write-metrics! m [file #f])
  (define path (or file metrics-file))
  (call-with-output-file path #:exists 'truncate
    (lambda (out)
      (fprintf out ";; Written by racket rally-tools/speed-suite.rkt. A later run compares with this file.\n")
      (fprintf out ";; KB are 1,000 bytes. Times are of the machine named here.\n")
      (pretty-write (metrics->datum m) out))))

;; A saved line is either (key value) or a dotted pair (key . value).
(define (alist-ref data key [default #f])
  (cond [(assq key data) => (lambda (p) (if (list? p) (cadr p) (cdr p)))]
        [else default]))

(define (figures-of entry keys)
  (for/fold ([h (hasheq)]) ([k (in-list keys)])
    (define v (alist-ref (cdr entry) k #f))
    (if v (hash-set h k v) h)))

;; Earlier saved figures, as hashes, or #f
(define (earlier-of saved)
  (and saved
       (hash 'when (alist-ref saved 'when "")
             'commit (alist-ref saved 'commit "")
             'machine (let ([m (alist-ref saved 'machine "")]) (if (pair? m) (car m) m))
             'start (figures-of (assq 'start saved) '(allocated modules memory wall cpu))
             'controls (for/hasheq ([e (in-list (cdr (assq 'controls saved)))])
                         (values (car e) (figures-of e '(elements new held alloc make first change slowest cpu))))
             'pages (for/hasheq ([e (in-list (cdr (assq 'pages saved)))])
                      (values (car e) (figures-of e '(change p95 slowest cpu alloc))))
             ;; a file saved before the text scenarios has none
             'text (for/hasheq ([e (in-list (cdr (or (assq 'text saved) '(text))))])
                     (values (car e) (figures-of e '(ms alloc paints keys)))))))

(define (show-change what now old)
  (when (and now old (not (zero? old)))
    (define d (- now old))
    (printf "  ~a: ~a was ~a (~a~a)\n" what (rounded now) (rounded old) (if (d . > . 0) "+" "") (rounded d))))

(define (compare-metrics m earlier)
  (printf "beside ~a, commit ~a, ~a\n" (hash-ref earlier 'when) (hash-ref earlier 'commit) (hash-ref earlier 'machine))
  (define start (hash-ref m 'start))
  (define old-start (hash-ref earlier 'start))
  (for ([k '(allocated memory modules wall cpu)])
    (show-change (format "start ~a" k) (hash-ref start k #f) (hash-ref old-start k #f)))
  (define controls (hash-ref m 'controls))
  (define old-controls (hash-ref earlier 'controls))
  (for ([(name f) (in-hash controls)])
    (define old (hash-ref old-controls name #f))
    (when old
      (for ([k '(held alloc change)])
        (show-change (format "~a ~a" name k) (hash-ref f k #f) (hash-ref old k #f)))))
  (define pages (hash-ref m 'pages))
  (define old-pages (hash-ref earlier 'pages))
  (for ([(id f) (in-hash pages)])
    (define old (hash-ref old-pages id #f))
    (when old
      (for ([k '(change alloc)])
        (show-change (format "page ~a ~a" id k) (hash-ref f k #f) (hash-ref old k #f)))))
  (define old-text (hash-ref earlier 'text))
  (for ([(name f) (in-hash (hash-ref m 'text))])
    (define old (hash-ref old-text name #f))
    (when old
      (for ([k '(ms alloc paints)])
        (show-change (format "text ~a ~a" name k) (hash-ref f k #f) (hash-ref old k #f))))))

;; Failures, as strings. Times are not among them.
(define (check-metrics m)
  (define failed '())
  (define (over! what v most)
    (when (> v most) (set! failed (cons (format "~a: ~a, and the budget is ~a" what v most) failed))))
  (define start (hash-ref m 'start))
  (for ([(what most) (in-hash start-budget)])
    (over! (format "start ~a" what) (hash-ref start what) most))
  (define saved (saved-figures))
  (define here? (equal? this-machine (saved-machine)))
  (for ([(name f) (in-hash (hash-ref m 'controls))])
    (define old (hash-ref saved name #f))
    (cond
      [(not old) (set! failed (cons (format "~a has no saved figures" name) failed))]
      [here?
       (for ([what (in-list counted)])
         (over! (format "~a ~a" name what) (hash-ref f what) (+ (* 1.25 (hash-ref old what)) 1)))]
      [else
       (over! (format "~a elements" name) (hash-ref f 'elements) (+ (* 1.25 (hash-ref old 'elements)) 1))]))
  (reverse failed))

(module+ main
  (define only #f) (define compare-with #f) (define check? #t) (define runs start-runs)
  (command-line #:program "speed-suite"
                #:once-each
                ["--only" names "these controls, pages or text scenarios, with commas between" (set! only (map string->symbol (string-split names ",")))]
                ["--compare" file "an earlier saved metrics file" (set! compare-with file)]
                ["--no-check" "write the figures and do not hold them to a budget" (set! check? #f)]
                ["--runs" n "launches of the start" (set! runs (string->number n))])
  (define previous (or (and compare-with (saved-metrics compare-with)) (saved-metrics)))
  (define measured (measure-suite only runs))
  (when previous
    (define earlier (earlier-of previous))
    (when earlier (compare-metrics measured earlier)))
  (write-metrics! measured)
  (printf "wrote ~a\n" metrics-file)
  (when check?
    (define failed (check-metrics measured))
    (cond
      [(null? failed) (printf "within the saved budgets\n")]
      [else
       (for ([line (in-list failed)]) (printf "over budget: ~a\n" line))
       (exit 1)])))
