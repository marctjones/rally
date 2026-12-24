#lang racket/base
;; The same two windows in several toolkits, each program in a process of its own (macOS only): what it takes to its first frame, what it
;; holds at rest, and what it uses while nothing happens.
;;
;;   racket tools/toolkits/run.rkt [option ...]
;;       --runs n        launches of each window (5), after one that is not counted
;;       --idle s        seconds of rest that are watched, of all of them side by side (30)
;;       --only a,b      these toolkits, by the names below
;;   small: a line of text and a button, 400x300. form: 24 rows of a label, a field and a check box beside a list of 1,000, 1200x800
;;
;; First each is launched alone, again and again, for its time; then all are open at once and left alone, for the rest. Prints a line for
;; each toolkit and window, and an S-expression of all figures for a record:
;;   frame   ms from the launch to the first frame, the median. Each program tells it of itself, and says how it knows
;;   MB      what macOS counts as the process's memory (phys_footprint) after the rest. peak: the most it was until then
;;   cpu     ms of processor time in each second of rest, and wakes: how often it woke in a second
;;
;; Every window is there and as good as transparent, lets the pointer through and takes no focus. Nothing is built here: a toolkit whose
;; program was not built, or that is not installed, is left out and named. Compile first: raco make tools/toolkits/*.rkt host/cocoa/*.rkt
(require compiler/find-exe racket/cmdline racket/format racket/list racket/port racket/runtime-path racket/string racket/system)
(define-runtime-path here ".")

(define runs 5)
(define idle 30)
(define only #f)
(void
 (command-line
  #:once-each
  [("--runs") n "launches of each" (set! runs (string->number n))]
  [("--idle") s "seconds of rest that are watched" (set! idle (string->number s))]
  [("--only") names "these toolkits, with commas between" (set! only (map string->symbol (string-split names ",")))]))

;; ---- the programs ----------------------------------------------------------------------------------

(define racket (find-exe))
(define (in-racket file) (list racket (build-path here file)))
(define (gui-easy?) (collection-file-path "easy.rkt" "racket/gui" #:fail (lambda (_) #f)))
(define (java)
  (define home (getenv "JAVA_HOME"))
  (define exe (and home (build-path home "bin" "java")))
  (and exe (file-exists? exe) exe))
(define avalonia (build-path here "avalonia" "bin" "Release" "net10.0" "toolkit-window"))
(define classes (build-path here "swing" "classes"))
;; the same program as a person gets it: raco rally-bundle --no-installer -o packaged rally.rktd, in this folder
(define packaged (build-path here "packaged" "Toolkit Window.app" "Contents" "MacOS" "Toolkit Window"))

;; name, the windows it has, what its environment has more, and the command, or a string that says why there is none
(struct toolkit (name windows variables command))
(define toolkits
  (list
   (toolkit 'racket '(none) '() (in-racket "base.rkt"))
   (toolkit 'rally '(small form) '(("RALLY_HIDDEN" . "1")) (in-racket "rally.rkt"))
   (toolkit 'rally-processor '(small form) '(("RALLY_HIDDEN" . "1") ("RALLY_GPU" . "off")) (in-racket "rally.rkt"))
   (toolkit 'rally-packaged '(small form) '(("RALLY_HIDDEN" . "1")) (if (file-exists? packaged) (list packaged) "it was not built (rally.rktd)"))
   (toolkit 'racket-gui '(small form) '() (in-racket "racket-gui.rkt"))
   (toolkit 'gui-easy '(small form) '() (if (gui-easy?) (in-racket "gui-easy.rkt") "gui-easy-lib is not installed"))
   (toolkit 'avalonia '(small form) '() (if (file-exists? avalonia) (list avalonia) "it was not built (avalonia/Program.cs)"))
   (toolkit 'swing '(small form) '()
            (cond [(not (java)) "JAVA_HOME names no Java"]
                  [(not (directory-exists? classes)) "it was not built (swing/ToolkitWindow.java)"]
                  [else (list (java) "-Dapple.awt.UIElement=true" "-cp" classes "ToolkitWindow")]))))

;; ---- one launch --------------------------------------------------------------------------------------

(define (said exe . args) (with-output-to-string (lambda () (apply system* exe args))))
(define (number-in rx s) (let ([m (regexp-match rx s)]) (and m (string->number (cadr m)))))
;; what pid has used: ms of processor time, how often it woke, and when that was asked
(define (used pid)
  (define line (last (string-split (string-trim (said "/usr/bin/top" "-l" "1" "-pid" (~a pid) "-stats" "pid,idlew,time")) "\n")))
  (define m (regexp-match #px"^\\s*\\d+\\s+(\\d+)\\+?\\s+(?:(\\d+):)?(\\d+):(\\d+[.]\\d+)" line))
  (unless m (error 'run "top says ~s" line))
  (define (n i) (if (list-ref m i) (string->number (list-ref m i) 10 'read 'decimal-as-exact) 0))
  (list (exact->inexact (* 1000 (+ (* 3600 (n 2)) (* 60 (n 3)) (n 4)))) (n 1) (current-inexact-milliseconds)))

;; A program that has shown its first frame, ms after its launch.
(struct open-one (process pid in out ms))
(define (launch t window)
  (define env (environment-variables-copy (current-environment-variables)))
  (for ([v (in-list (toolkit-variables t))])
    (environment-variables-set! env (string->bytes/utf-8 (car v)) (string->bytes/utf-8 (cdr v))))
  (define launched (current-inexact-milliseconds))
  (define-values (process out in _err)
    (parameterize ([current-environment-variables env] [current-subprocess-custodian-mode 'kill])
      (apply subprocess #f #f (current-error-port) (append (toolkit-command t) (list (symbol->string window))))))
  (define line (sync/timeout 60 (read-line-evt out)))
  (define at (and (string? line) (number-in #px"^frame ([0-9.]+)" line)))
  (unless at
    (subprocess-kill process #t)
    (error 'run "~a, ~a: no first frame, but ~s" (toolkit-name t) window line))
  (open-one process (subprocess-pid process) in out (- at launched)))
;; It ends when its input does.
(define (end! o)
  (close-output-port (open-one-in o))
  (unless (sync/timeout 5 (open-one-process o)) (subprocess-kill (open-one-process o) #t))
  (close-input-port (open-one-out o)))

;; ---- all of them ---------------------------------------------------------------------------------------

(module+ main
  (unless (eq? (system-type) 'macosx) (error 'run "only macOS has what this measures with"))
  (define (median l) (list-ref (sort l <) (quotient (length l) 2)))
  (define columns '(frame memory peak cpu wakes))
  (printf "~a runs, load ~a\n" runs (string-trim (said "/usr/sbin/sysctl" "-n" "vm.loadavg")))
  (printf "~a~a~a\n" (~a "toolkit" #:width 18) (~a "window" #:width 8)
          (string-append* (for/list ([c '("frame ms" "MB" "peak MB" "cpu ms/s" "wakes/s")]) (~a c #:min-width 10 #:align 'right))))
  (define wanted
    (for*/list ([t (in-list toolkits)] #:when (or (not only) (memq (toolkit-name t) only))
                #:when (or (list? (toolkit-command t)) (begin (printf "~a left out: ~a\n" (~a (toolkit-name t) #:width 18) (toolkit-command t)) #f))
                [window (in-list (toolkit-windows t))])
      (cons t window)))
  (define frames
    (for/list ([w (in-list wanted)])
      (define (once) (let ([o (launch (car w) (cdr w))]) (end! o) (open-one-ms o)))
      (once)
      (for/list ([_ runs]) (once))))
  ;; whatever goes wrong, none is left open
  (define rests
    (parameterize ([current-custodian (make-custodian)])
      (dynamic-wind
       void
       (lambda ()
         (define open (for/list ([w (in-list wanted)]) (launch (car w) (cdr w))))
         (sleep 5)
         (define before (for/list ([o (in-list open)]) (used (open-one-pid o))))
         (sleep idle)
         (define after (for/list ([o (in-list open)]) (used (open-one-pid o))))
         (define memories (for/list ([o (in-list open)]) (said "/usr/bin/footprint" "-f" "bytes" "-p" (~a (open-one-pid o)))))
         (for-each end! open)
         (for/list ([b (in-list before)] [a (in-list after)] [m (in-list memories)])
           (define seconds (/ (- (third a) (third b)) 1000))
           (define (mb rx) (/ (number-in rx m) 1e6))
           (hash 'memory (mb #px"phys_footprint: (\\d+)") 'peak (mb #px"phys_footprint_peak: (\\d+)")
                 'cpu (/ (- (first a) (first b)) seconds) 'wakes (/ (- (second a) (second b)) seconds))))
       (lambda () (custodian-shutdown-all (current-custodian))))))
  (define all
    (for/list ([w (in-list wanted)] [ms (in-list frames)] [rest (in-list rests)])
      (define h (hash-set rest 'frame (median ms)))
      (printf "~a~a~a\n" (~a (toolkit-name (car w)) #:width 18) (~a (cdr w) #:width 8)
              (string-append* (for/list ([c columns]) (~r (hash-ref h c) #:precision '(= 1) #:min-width 10))))
      (list (toolkit-name (car w)) (cdr w) (hash-set rest 'frames ms))))
  (writeln all))
