#lang racket/base
;; From a keystroke to the screen in the demo editor (demo/editor.rkt), on the host RALLY_HOST names (rally #125).
;;
;;   RALLY_HOST=cocoa RALLY_ON_SCREEN=1 racket tools/editor-bench.rkt [--keys n] [--budget ms] [--report]
;;
;; With RALLY_HIDDEN=1 nothing shows on a Mac's screen.
;;
;; The editor's whole window, 1000 x 700 points, with line numbers, syntax styles, a status bar that follows the caret,
;; and its menu bar. Each scenario types into a text, a new line now and then, after 30 keys to warm up:
;;   note        a page of prose
;;   program     5,000 lines of code
;;   large       60,000 lines
;;   long-line   one line of 100,000 characters
;;   split       the program, shown twice
;;   decorated   1,000 styled ranges in view over the program, moved by every key
;; key: from the key event to the frame handed to the window system: the edit, the application's signals, style, layout,
;; paint and present. loop: the wall time of a key and the host's own turn after it, which adds the compositor's commit.
;; Prints a table of milliseconds and a line of S-expression for each scenario. The exit code is 1 when the median key
;; of any is over the budget, 16 ms unless --budget says otherwise; --report only prints.
(require racket/cmdline racket/format racket/list racket/string
         "../demo/editor.rkt" "../private/element-author.rkt" "../root.rkt" "../signal.rkt" "../text-decoration.rkt" "../text-lib.rkt"
         "../elements/text-view.rkt" "../theme/default.rkt" "../host/window.rkt" "../tests/on-screen.rkt")
(when (eq? (current-host) 'cocoa) (unless (on-screen? "editor-bench") (exit 0)))

(define keys 200) (define budget 16) (define report-only? #f)
(command-line #:program "editor-bench"
              #:once-each
              [("--keys") n "keys timed in each scenario" (set! keys (string->number n))]
              [("--budget") ms "the most a median key may take" (set! budget (string->number ms))]
              [("--report") "print only: exit with 0 whatever the times" (set! report-only? #t)])

(define prose "The caret, a click and the selection agree with what is drawn, in any script and either direction. ")
(define (paragraphs n) (string-join (for/list ([i n]) (string-append* (for/list ([_ (+ 2 (modulo i 5))]) prose))) "\n\n"))
(define (code n)
  (string-join (for/list ([i n]) (case (modulo i 5)
                                   [(0) (format "(define (step-~a state x)" i)]
                                   [(1) "  (if (> x 0) \"positive\"   ; the usual case"]
                                   [(2) "      (let ([y (* x 2)])"]
                                   [(3) "        (list state y \"negative or zero\"))))"]
                                   [else ""]))
               "\n"))

;; name, text, where the caret goes (a part of the text), what is done to the editor first
(define scenarios
  (list (list 'note (paragraphs 6) 1/2 void)
        (list 'program (code 5000) 1/2 void)
        (list 'large (code 60000) 1/2 void)
        (list 'long-line (string-append* (for/list ([_ (quotient 100000 (string-length prose))]) prose)) 1/2 void)
        (list 'split (code 5000) 1/2 (lambda (e) ((editor-action e 'split))))
        (list 'decorated (code 5000) 1/2 (lambda (e) (decorate! e)))))
(define (decorate! e)
  (define-values (_a caret) (text-view-selection (editor-text-view e)))
  (editor-decorate! e (for/list ([i 1000])
                        (define from (+ caret -400 i))
                        (style-range from (+ from 2) (list-ref '(strong link match) (modulo i 3)) #:priority (modulo i 4)))))

(define (percentile l p) (list-ref l (min (sub1 (length l)) (inexact->exact (floor (* p (length l)))))))
(define (now) (current-inexact-milliseconds))

(current-host-loop 'stepped)
(define (run name text part prepare)
  (define e (make-editor))
  (editor-open! e #:text text)
  (define w (open-window (editor-view e) #:title (format "Rally editor bench: ~a" name) #:width 1000 #:height 700 #:theme light-theme))
  (set-menu-bar! (editor-menu-bar e))
  (define r (window-root w))
  (define (turn) (run-host-step! #:timeout 0))
  (define (settle) (for ([_ 10]) (turn) (window-run-frame! w)))
  (settle)
  (define at (inexact->exact (floor (* part (string-length text)))))
  (text-view-select! (editor-text-view e) at at)
  (settle)
  (prepare e)
  (settle)
  (root-focus! r (editor-text-view e))
  (settle)
  (define before (editor-state-length (text-view-document (editor-text-view e))))
  (define (type! i)
    (define t0 (now))
    (root-key! r 'key-down (if (= 39 (modulo i 40)) 'enter (integer->char (+ 97 (modulo (* i 7) 26)))))
    (window-run-frame! w)
    (define t1 (now))
    (turn)
    (cons (- t1 t0) (- (now) t0)))
  (for ([i 30]) (type! i))
  (collect-garbage)
  (define times (for/list ([i keys]) (type! i)))
  (define typed (- (editor-state-length (text-view-document (editor-text-view e))) before))
  (unless (= typed (+ keys 30)) (error 'editor-bench "~a: ~a keys typed ~a characters" name (+ keys 30) typed))
  (window-close! w)
  (for ([_ 5]) (turn))
  (define key (sort (map car times) <)) (define loop (sort (map cdr times) <))
  (define row (list (percentile key 1/2) (percentile key 95/100) (last key) (percentile loop 1/2) (percentile loop 95/100)))
  (printf "~a~a\n" (~a name #:width 11) (string-append* (for/list ([v row]) (~r v #:precision '(= 2) #:min-width 10))))
  (printf ";; ~s\n" `(editor-bench (host ,(current-host)) (scenario ,name) ,@(map list '(key-p50 key-p95 key-max loop-p50 loop-p95) row)))
  (flush-output)     ; one that is stopped has said how far it got
  (car row))

(printf "host ~a, window 1000x700 at scale ~a, ~a keys a scenario, budget ~a ms\n" (current-host)
        (let ([s (screens)]) (if (pair? s) (host-screen-scale (car s)) 1)) keys budget)
(printf "~a~a\n" (~a "scenario" #:width 11) (string-append* (for/list ([h '("key p50" "key p95" "key max" "loop p50" "loop p95")]) (~a h #:min-width 10 #:align 'right))))
(define medians (for/list ([s (in-list scenarios)]) (cons (first s) (apply run s))))
(define over (filter (lambda (m) (> (cdr m) budget)) medians))
(unless (null? over) (printf "over ~a ms: ~a\n" budget (string-join (map (lambda (m) (symbol->string (car m))) over) ", ")))
(exit (if (or report-only? (null? over)) 0 1))
