#lang racket/base
;; What a program costs before anybody uses it (rally #367): the time from launch to the first frame, and the memory of a
;; window at rest. Each run is a process of its own that opens one ordinary window, on the host RALLY_HOST names.
;;
;;   RALLY_HOST=headless racket rally-tools/start-bench.rkt [runs]          no window; what every host has to do
;;   RALLY_HOST=cocoa RALLY_ON_SCREEN=1 racket rally-tools/start-bench.rkt [runs]
;;
;; Prints the median of each figure over the runs, and one S-expression of them all for a record:
;;   wall        ms from the launch of the process to its first frame. Noisy: give the machine's load with it
;;   cpu         ms of processor time until then
;;   allocated   MB allocated until then, which hardly changes from run to run, so the budget is on it
;;   modules     how many module files were loaded
;;   memory      MB that Racket holds once the window is at rest, after collections
;; rally-tests/rally-start-budget-test.rkt holds the last three on the headless host.
(require racket/contract/base racket/runtime-path racket/system racket/port racket/list racket/format compiler/find-exe)
(provide (contract-out [measure-start (-> (hash/c symbol? real?))]))
(define-runtime-path here "start-bench.rkt")

;; One launch's figures.
(define (measure-start)
  (define out (open-output-string))
  (define launched (current-inexact-milliseconds))
  (define ok?
    (parameterize ([current-output-port out] [current-input-port (open-input-string "")])
      (system* (find-exe) "-l" "racket/base" "-e" (format "~s" (program (path->string here))))))
  (unless ok? (error 'measure-start "the program failed"))
  (define r (read (open-input-string (get-output-string out))))
  (hash-set (hash-remove r 'first-frame-at) 'wall (- (hash-ref r 'first-frame-at) launched)))

;; What the process runs: it counts the module files loaded, and then shows the window. A file counts once, however many
;; of its submodules (the contracts of a private module are in one, base/contract.rkt) are loaded from it.
(define (program file)
  `(let ([loaded (make-hash)] [load (current-load/use-compiled)])
     (current-load/use-compiled (lambda (path name) (hash-set! loaded path #t) (load path name)))
     ((dynamic-require '(submod (file ,file) window) 'run) (lambda () (hash-count loaded)))))

(module window racket/base
  (provide run)
  (require racket/list "../rally/main.rkt" (only-in "../rally/private/windows/window.rkt" run-host-step! current-host-loop) (only-in "../rally/private/host/native/driver.rkt" native-window-frame-times))
  (define (run loaded)
    (current-host-loop 'stepped)
    (define w
      (open-window #:title "Start" #:width 800 #:height 600
        (row #:padding 10 #:gap 12 #:align 'stretch
             (apply column #:gap 4 #:align 'start
                    (for/list ([i 12]) (row #:gap 8 (text (format "Setting ~a" i) #:width 100) (text-field #:value "a value" #:width 200) (checkbox "On"))))
             (list-view #:source (list-source (for/list ([i 1000]) (format "Row ~a" i))) #:grow 1))))
    (let loop () (when (null? (native-window-frame-times w)) (run-host-step! #:timeout 1) (loop)))
    (define at (current-inexact-milliseconds))
    (define cpu (current-process-milliseconds))
    (define allocated (current-memory-use 'cumulative))
    (for ([_ 10]) (run-host-step! #:timeout 0.02))
    (for ([_ 3]) (collect-garbage))
    (write (hash 'first-frame-at at 'cpu cpu 'allocated (/ allocated 1e6)
                 'modules (loaded) 'memory (/ (current-memory-use) 1e6)))
    (window-close! w)))

(module+ main
  (define runs (let ([a (current-command-line-arguments)]) (if (positive? (vector-length a)) (string->number (vector-ref a 0)) 5)))
  (define all (for/list ([_ runs]) (measure-start)))
  (define (median k) (list-ref (sort (map (lambda (h) (hash-ref h k)) all) <) (quotient runs 2)))
  (for ([k '(wall cpu allocated modules memory)] [unit '("ms" "ms" "MB" "" "MB")])
    (printf "~a ~a ~a\n" (~a k #:width 10) (~r (median k) #:precision '(= 1) #:min-width 9) unit))
  (writeln all))
