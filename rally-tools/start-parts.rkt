#lang racket/base
;; Where the time and the memory of a program's start go (rally #429): what rally-tools/start-bench.rkt measures as one figure, in parts.
;; It opens that tool's window, on the host RALLY_HOST names.
;;
;;   RALLY_HOST=headless racket rally-tools/start-parts.rkt [runs]
;;   RALLY_HOST=cocoa RALLY_HIDDEN=1 racket rally-tools/start-parts.rkt [runs]        a window that nobody sees
;;
;; Each run is a process of its own. Prints for each part the median ms, the ms of it that were garbage collection, the MB
;; allocated, and the MB that Racket and the whole process hold after it:
;;   boot      from the launch until the first line of the program: Racket, and racket/base
;;   declare   the code of Rally and of what it needs, read from the compiled files
;;   run       the bodies of those modules, each after those it needs
;;   window    the window opened, with the host's own modules, until its first frame
;; Holding is read after a collection, which is not in the times. Then the modules whose body takes the longest or allocates the
;; most, and the same added up by where they come from, and an S-expression of all.
(require racket/runtime-path racket/system racket/port racket/list racket/format racket/string compiler/find-exe)
(define-runtime-path here "start-parts.rkt")
(define-runtime-path start-bench "start-bench.rkt")
(define-runtime-path rally "..")

(module child racket/base
  (provide run)
  (define (run launched bench)
    (define at (current-inexact-milliseconds))
    (define (mark) (vector (current-inexact-milliseconds) (current-gc-milliseconds) (current-memory-use 'cumulative)))
    (define (part t0) (define t (mark))
      (define spent (list (- (vector-ref t 0) (vector-ref t0 0)) (- (vector-ref t 1) (vector-ref t0 1)) (/ (- (vector-ref t 2) (vector-ref t0 2)) 1e6)))
      (collect-garbage) (collect-garbage)
      (append spent (list (/ (current-memory-use) 1e6) (footprint))))
    (define boot (let ([gc (current-gc-milliseconds)] [all (/ (current-memory-use 'cumulative) 1e6)])
                   (collect-garbage) (collect-garbage)
                   (list (- at launched) gc all (/ (current-memory-use) 1e6) (footprint))))
    ;; every module file that was read, with its ms
    (define names '())
    (define load (current-load/use-compiled))
    (define inside 0)   ; ms of the reads within the one that runs
    (define target `(submod ,bench window))
    (define t1 (mark))
    (parameterize ([current-load/use-compiled
                    (lambda (path name)
                      (define t (current-inexact-milliseconds)) (define outer inside)
                      (set! inside 0)
                      (begin0 (load path name)
                              (let ([all (- (current-inexact-milliseconds) t)])
                                (set! names (cons (list (path->string path) (- all inside)) names))
                                (set! inside (+ outer all)))))])
      (dynamic-require target (void)))
    (define declare (part t1))
    (define ordered (in-order target))
    (define t2 (mark))
    (define bodies
      (for/list ([m (in-list ordered)])
        (define t (mark))
        (dynamic-require (as-path m) #f)
        (define e (mark))
        (list (name-of m) (- (vector-ref e 0) (vector-ref t 0)) (/ (- (vector-ref e 2) (vector-ref t 2)) 1e6))))
    (define show (dynamic-require target 'run))
    (define run-bodies (part t2))
    (define t3 (mark))
    (define-values (in out) (make-pipe))
    (parameterize ([current-output-port out])
      (show (lambda () (length names)) ))
    (define r (read in))
    (define window (list (- (hash-ref r 'first-frame-at) (vector-ref t3 0)) 0 (- (hash-ref r 'allocated) (/ (vector-ref t3 2) 1e6)) (hash-ref r 'memory) 0))
    (write (list (list 'boot boot) (list 'declare declare) (list 'run run-bodies) (list 'window window) (list 'files names) (list 'bodies bodies))))
  ;; the names of the modules whose bodies run when target's does, each after those it needs
  (define (in-order target)
    (define seen (make-hash))
    (define order '())
    (let visit ([name (resolved-module-path-name (module-path-index-resolve (module-path-index-join target #f)))])
      (unless (or (symbol? name) (hash-ref seen name #f))   ; a symbol: built in, or a primitive
        (hash-set! seen name #t)
        (for* ([phase (in-list (module->imports (as-path name)))] #:when (eqv? (car phase) 0) [i (in-list (cdr phase))])
          (visit (resolved-module-path-name (module-path-index-resolve (from i (make-resolved-module-path name))))))
        (set! order (cons name order))))
    (reverse order))
  ;; index, whose innermost base is the module it was found in
  (define (from index module)
    (define-values (path base) (module-path-index-split index))
    (cond [(not path) module]
          [else (module-path-index-join path (cond [(not base) module] [(module-path-index? base) (from base module)] [else base]))]))
  (define (as-path name) (if (pair? name) (cons 'submod name) name))
  (define (name-of name) (if (pair? name) (format "~a ~a" (car name) (cdr name)) (path->string name)))
  (require racket/os racket/system racket/port)
  ;; macOS says what the process holds by its own count, and Linux what of it is in memory
  (define (footprint)
    (case (system-type 'os)
      [(macosx)
       (define said (with-output-to-string (lambda () (system* "/usr/bin/footprint" "-f" "bytes" "-p" (number->string (getpid))))))
       (/ (string->number (cadr (regexp-match #px"phys_footprint: (\\d+)" said))) 1e6)]
      [(unix)
       (define said (call-with-input-file "/proc/self/status" port->string))
       (/ (* 1024 (string->number (cadr (regexp-match #px"VmRSS:\\s+(\\d+)" said)))) 1e6)]
      [else 0])))

(module+ main
  (define runs (let ([a (current-command-line-arguments)]) (if (positive? (vector-length a)) (string->number (vector-ref a 0)) 5)))
  (define all
    (for/list ([_ runs])
      (define out (open-output-string))
      (define launched (current-inexact-milliseconds))
      (define ok? (parameterize ([current-output-port out] [current-input-port (open-input-string "")])
                    (system* (find-exe) "-l" "racket/base" "-e"
                             (format "~s" `((dynamic-require '(submod (file ,(path->string here)) child) 'run) ,launched (string->path ,(path->string start-bench)))))))
      (unless ok? (error 'start-parts "the program failed"))
      (read (open-input-string (get-output-string out)))))
  (define (median l) (list-ref (sort l <) (quotient (length l) 2)))
  (define (num x [w 10]) (~r x #:precision '(= 1) #:min-width w))
  (printf "~a~a\n" (~a "part" #:width 10) (string-append* (for/list ([h '("ms" "gc ms" "alloc MB" "Racket MB" "process MB")]) (~a h #:min-width 11 #:align 'right))))
  (for ([p '(boot declare run window)])
    (define rows (for/list ([r all]) (cadr (assq p r))))
    (printf "~a~a\n" (~a p #:width 10) (string-append* (for/list ([i 5]) (num (median (for/list ([row rows]) (list-ref row i))) 11)))))
  ;; a body's figures, medians over the runs
  (define bodies
    (for/list ([b (in-list (cadr (assq 'bodies (car all))))])
      (define each (for/list ([r all]) (assoc (car b) (cadr (assq 'bodies r)))))
      (list (car b) (median (map cadr each)) (median (map caddr each)))))
  (define root (path->string (simplify-path rally)))
  (define (origin path)
    (cond [(string-prefix? path root) (let ([rest (substring path (string-length root))]) (if (regexp-match? #rx"^rally-text" rest) "rally-text" "rally"))]
          [(regexp-match #rx"/collects/([^/]+)" path) => (lambda (m) (string-append "collects/" (cadr m)))]
          [(regexp-match #rx"/pkgs/([^/]+)" path) => (lambda (m) (string-append "pkgs/" (cadr m)))]
          [else "other"]))
  (define (short p) (if (string-prefix? p root) (substring p (string-length root)) (last (regexp-split #rx"/(?:collects|pkgs)/" p))))
  (define (table title rows) (printf "\n~a\n" title) (for ([r rows]) (printf "~a~a  ~a\n" (num (cadr r)) (num (caddr r)) (car r))))
  ;; what was read: the files whose bodies run, and those that are there only to compile with
  (define files (for/list ([f (in-list (cadr (assq 'files (car all))))])
                  (list (car f) (median (for*/list ([r all] [g (in-value (assoc (car f) (cadr (assq 'files r))))] #:when g) (cadr g))) 0)))
  (define runs? (for/hash ([b bodies]) (values (regexp-replace #rx" [(][^/]*[)]$" (car b) "") #t)))
  (define-values (needed other) (partition (lambda (f) (hash-ref runs? (car f) #f)) files))
  (define (sum fs) (apply + (map cadr fs)))
  (printf "\nread: ~a files whose bodies run, ~a ms, and ~a whose bodies never do, ~a ms\n"
          (length needed) (num (sum needed) 1) (length other) (num (sum other) 1))
  (define (origins fs)
    (sort (for/list ([g (group-by (lambda (b) (origin (car b))) fs)]) (list (format "~a (~a)" (origin (caar g)) (length g)) (apply + (map cadr g)) (apply + (map caddr g))))
          > #:key cadr))
  (table "      ms            files read, whose bodies run, by origin" (origins needed))
  (table "      ms            files read, whose bodies never run, by origin" (origins other))
  (table "      ms        MB  slowest bodies" (for/list ([b (take (sort bodies > #:key cadr) 20)]) (cons (short (car b)) (cdr b))))
  (table "      ms        MB  bodies that allocate the most" (for/list ([b (take (sort bodies > #:key caddr) 12)]) (cons (short (car b)) (cdr b))))
  (table "      ms        MB  bodies by origin" (origins bodies))
  (newline)
  (writeln (for/list ([r all]) (filter (lambda (p) (not (memq (car p) '(bodies files)))) r))))
