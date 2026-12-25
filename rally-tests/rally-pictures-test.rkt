#lang racket/base
;; Pictures decoded in a program of their own (rally #445): the real one, and a fake one that fails in every way it can. Where the system has
;; no sandbox, nothing is decoded, which is tested instead.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list racket/path racket/runtime-path compiler/find-exe setup/dirs
         "../rally/main.rkt" "../rally/draw.rkt" "../rally/pictures.rkt" (only-in "../rally/platform/processes.rkt" sandbox-problem)
         (only-in "../rally/private/drawing/gfx.rkt" current-picture-decoder)
         (only-in "../rally/private/host/native/clip-parts.rkt" call-with-decoded picture-from)
         (only-in "../rally/private/windows/window.rkt" run-host-step!))
(define-runtime-path fake "picture-worker-fake.rkt")
(define-runtime-path tests-folder ".")
(define-runtime-path rally-folder "../rally")
(define-runtime-path pictures-module "../rally/pictures.rkt")

(define drawn (render-picture 40 30 (lambda (g) (fill-rect! g "red" 5 5 20 5))))
(define file (write-picture drawn))
;; what other threads post comes at a loop's turn, and a loop runs from the first window on
(define window (open-window (text "Pictures")))
(define (turn-until done?)
  (let loop ([n 0]) (cond [(done?) (void)] [(> n 6000) (fail "nothing came")] [else (run-host-step! #:timeout 0.01) (loop (add1 n))])))
(define (requested from #:scale [scale 1] #:worker [worker #f])
  (define got #f)
  (request-picture from (lambda (p) (set! got (list p (current-thread)))) #:scale scale #:worker worker)
  (check-false got "it doesn't wait")
  (turn-until (lambda () got))
  (check-eq? (second got) (current-thread) "the answer comes on the interface thread")
  (first got))

(test-case "a program that is not there is a problem, and its pictures can't be read"
  (define none (picture-worker #:program (build-path tests-folder "no-such-program")))
  (check-pred string? (picture-worker-problem none))
  (check-false (requested file #:worker none)))
(test-case "a file that is not there raises at once"
  (check-exn exn:fail:filesystem? (lambda () (request-picture (build-path tests-folder "no-such.png") void))))

(cond
  [(sandbox-problem)
   (test-case "no sandbox, no picture"
     (check-equal? (picture-worker-problem (picture-worker)) (sandbox-problem))
     (check-false (requested file)))]
  [else
   (define worker (picture-worker))
   (test-case "the same pictures as in the program itself"
     (check-false (picture-worker-problem worker))
     (check-equal? (requested file #:worker worker) drawn)
     (check-equal? (requested (write-picture drawn 'jpeg) #:worker worker) (read-picture (write-picture drawn 'jpeg)))
     (check-equal? (requested (open-input-bytes file) #:worker worker) drawn)
     (define-values (w h) (picture-size (requested file #:scale 2 #:worker worker)))
     (check-equal? (list w h) '(20 15))
     (for ([bad (list #"" #"no picture" (subbytes file 0 20))]) (check-equal? (requested bad #:worker worker) (read-picture bad))))
   (test-case "one with too many pixels is left out"
     (parameterize ([current-picture-limit 100]) (check-false (requested file #:worker worker)))
     (parameterize ([current-picture-limit #f]) (check-equal? (requested file #:worker worker) drawn)))
   (test-case "many at a time, each with its own answer"
     (define sizes (range 1 21))
     (define got (make-hash))
     (for ([n sizes]) (request-picture (write-picture (render-picture n 1 void)) (lambda (p) (hash-set! got n p)) #:worker worker))
     (turn-until (lambda () (= (hash-count got) 20)))
     (for ([n sizes]) (define-values (w h) (picture-size (hash-ref got n))) (check-equal? w n)))

   (test-case "what is pasted or dropped goes there once the program says so"
     (check-false (current-picture-worker))
     (define now #f)
     (call-with-decoded 'picture (lambda () (picture-from file)) (lambda (p) (set! now p)))
     (check-equal? now drawn "with no worker it is there at once")
     (define asked 0)
     (define (counted bs most) (set! asked (add1 asked)) (worker bs most))
     (parameterize ([current-picture-decoder counted])
       (define later #f)
       (call-with-decoded 'picture (lambda () (picture-from file)) (lambda (p) (set! later p)))
       (check-false later)
       (turn-until (lambda () later))
       (check-equal? later drawn)
       (check-equal? asked 1)
       (define text #f)
       (call-with-decoded 'text (lambda () "words") (lambda (v) (set! text v)))
       (check-equal? text "words" "a text does not wait")
       (read-picture file)
       (check-equal? asked 1 "the program's own pictures stay in it"))
     (current-picture-worker worker)
     (check-eq? (current-picture-worker) worker)
     (check-equal? (picture-from file) drawn)
     (current-picture-worker #f)
     (check-false (current-picture-worker)))

   (define racket (find-exe))
   (define (racket-folders)
     (filter (lambda (p) (and p (directory-exists? p))) (list (path-only racket) (find-collects-dir) (find-config-dir) (find-lib-dir) (find-dll-dir))))
   (define (faulty #:seconds [seconds 10])
     (picture-worker #:program racket #:arguments (list "-U" (path->string (simplify-path fake))) #:seconds seconds
                     #:read (append (racket-folders) (list (simplify-path tests-folder)))))
   ;; how many pictures the program that answered has had
   (define (count-of w) (define p (w #"fine" #f)) (and p (let-values ([(wide _high) (picture-size p)]) wide)))
   (test-case "a program of one's own can be the worker, as a packaged application's is"
     (define own (picture-worker #:program racket #:arguments (list "-l" "racket/base" "-t" (path->string (simplify-path pictures-module)) "-e" "(run-picture-worker)")
                                 #:read (append (racket-folders) (list (simplify-path rally-folder)))))
     (check-equal? (requested file #:worker own) drawn))
   (test-case "a program that fails is ended, its picture can't be read, and the next one starts another"
     (define w (faulty))
     (check-equal? (count-of w) 1)
     (check-equal? (count-of w) 2 "the same program goes on")
     (for ([bad '(#"crash" #"half" #"lie about the size" #"more than allowed")])
       (check-false (w bad #f) (format "~a" bad))
       (check-equal? (count-of w) 1 (format "a new one after ~a" bad)))
     (check-not-false (w #"talk" #f) "one that writes a lot of complaints is not held up by it")
     (check-equal? (count-of w) 3))
   (test-case "one that takes too long is ended"
     (define w (faulty #:seconds 1/2))
     (check-equal? (count-of w) 1)
     (define start (current-inexact-milliseconds))
     (check-false (w #"hang" #f))
     (check-true (< (- (current-inexact-milliseconds) start) 10000))
     (check-equal? (count-of w) 1))])
