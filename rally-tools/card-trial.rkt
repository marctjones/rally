#lang racket/base
;; Whether drawing on the graphics card pays on this computer: Linux or Windows, with a real graphics card. It opens windows, for two to three
;; minutes, and nobody should use the computer meanwhile. On a laptop, plugged in.
;;
;;   racket rally-tools/card-trial.rkt
;;
;; It prints one table, the processor's figures beside the card's, each the better of two rounds:
;;   start            ms from the launch of a program to its first window
;;   memory           MB a program with one large window holds at rest, beside what the card has of its own
;;   typing ... glass   ms from the input to the frame handed over (host-bench.rkt says what each does). The card may still be drawing then
;;   whole window     ms to draw all of a window, the card's own work with it: 200 are drawn, and then one is read back
;;   cpu              ms of processor time for each of those
;; Send all that it prints, the first lines too: they say what the card is.
(require racket/system racket/port racket/list racket/string racket/format racket/runtime-path compiler/find-exe)
(define-runtime-path bench "host-bench.rkt")
(define-runtime-path start "start-bench.rkt")
(define-runtime-path here "card-trial.rkt")

(module window racket/base
  (provide run)
  (require racket/system racket/os racket/file racket/string racket/port (only-in "../rally/main.rkt" open-window list-view list-source) (only-in "../rally/private/windows/window.rkt" run-host-step! current-host-loop window-root)
           (only-in "../rally/private/runtime/root.rkt" root-paint!) "../rally/private/drawing/drawing-backend.rkt" "../rally/private/drawing/current-backend.rkt" "../rally/private/base/geom.rkt"
           (only-in "../rally/private/drawing/card.rkt" offered-card card-kind))
  (define (memory)
    (cond
      [(file-exists? "/proc/self/smaps_rollup")
       (quotient (string->number (cadr (regexp-match #px"Private_Dirty:\\s+(\\d+)" (file->string "/proc/self/smaps_rollup")))) 1024)]
      [else (string->number (string-trim (with-output-to-string (lambda () (system (format "powershell -NoProfile -Command \"[int]((Get-Process -Id ~a).PrivateMemorySize64/1MB)\"" (getpid)))))))]))
  (define (run)
    (current-host-loop 'stepped)
    (define w (open-window (list-view #:source (list-source (for/list ([i 3000]) (format "Row ~a: the tenant shall keep the premises in good repair" i))) #:name "Rows" #:grow 1)
                           #:title "Rally card trial" #:width 1200 #:height 800))
    (define until (+ (current-inexact-milliseconds) 3000))
    (let loop () (when (< (current-inexact-milliseconds) until) (run-host-step! #:timeout 0.02) (loop)))
    (define held (memory))
    (define r (window-root w)) (define b (current-drawing-backend))
    ;; 2 pixels to a unit, as a dense screen has
    (define f ((drawing-backend-make-frame b) 2400 1600 2 #f (if (offered-card) (list (card-kind (offered-card))) '())))
    (define (draw n) (for ([_ n]) (root-paint! r f (list (rect 0 0 1200 800)))) ((drawing-backend-read-frame b) f))
    (draw 20)
    (define-values (_ cpu real gc) (time-apply draw '(200)))
    (write (hash 'memory held '|whole window| (/ real 200.0) 'cpu (/ cpu 200.0)))))

(define (said gpu . args)
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RALLY_GPU" gpu)
  (define-values (out err) (values (open-output-string) (open-output-string)))
  (parameterize ([current-environment-variables env] [current-output-port out] [current-error-port err])
    (apply system* (find-exe) "-W" "info@rally" args))
  (values (get-output-string out) (get-output-string err)))
(define scenarios '(typing scroll full grid glass))
;; -> the figures, and the line of the log that says what draws
(define (round-of gpu)
  (define-values (starts _1) (said gpu (path->string start) "5"))
  (define-values (windows log) (said gpu "-l" "racket/base" "-e" (format "((dynamic-require '(submod (file ~s) window) 'run))" (path->string here))))
  (define-values (frames problem) (said gpu (path->string bench) "--frames" "100" "--only" (string-join (map symbol->string scenarios) ",")))
  (unless (regexp-match? #rx"scenario" frames) (eprintf "~a\n" problem))
  (define figures (with-handlers ([exn:fail? (lambda (e) (hash))]) (read (open-input-string windows))))
  (values
   (for/fold ([h (if (hash? figures) figures (hash))]) ([l (in-list (string-split (string-append starts "\n" frames) "\n"))])
     (cond
       [(regexp-match #px"^wall\\s+([\\d.]+)" l) => (lambda (m) (hash-set h 'start (string->number (cadr m))))]
       [(regexp-match #px"scenario (\\S+)\\) \\(frame-p50 ([\\d.]+)\\)" l) => (lambda (m) (hash-set h (string->symbol (cadr m)) (string->number (caddr m))))]
       [else h]))
   (or (for/first ([l (in-list (string-split log "\n"))] #:when (regexp-match? #rx"draws on the" l)) l) "nothing was said of what draws")))

(module+ main
  (define wanted (if (equal? (current-command-line-arguments) #("--any")) #"any" #"on"))   ; --any: also without a card, to try this program itself
  (printf "~a, ~a, Racket ~a\n" (system-type 'machine) (or (getenv "XDG_SESSION_TYPE") "") (version))
  (define rounds
    (for*/list ([n 2] [gpu (list #"off" wanted)])
      (define-values (figures log) (round-of gpu))
      (when (= n 0) (printf "~a: ~a\n" gpu log) (flush-output))
      (cons gpu figures)))
  (define (best gpu what)
    (define all (filter values (for/list ([r (in-list rounds)] #:when (equal? (car r) gpu)) (hash-ref (cdr r) what #f))))
    (and (pair? all) (apply min all)))
  (define (shown v) (if v (~r (exact->inexact v) #:precision '(= 2) #:min-width 12) (~a "none" #:min-width 12 #:align 'right)))
  (printf "~a~a~a\n" (~a "" #:width 14) (~a "processor" #:min-width 12 #:align 'right) (~a "card" #:min-width 12 #:align 'right))
  (for ([what (in-list (append '(start memory) scenarios '(|whole window| cpu)))])
    (printf "~a~a~a\n" (~a what #:width 14) (shown (best #"off" what)) (shown (best wanted what)))))
