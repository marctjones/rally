#lang racket/base
;; Pictures from strangers, decoded in a program of their own that the system holds (rally #445; public as rally/pictures).
;;
;;   (define apart (picture-worker))
;;   (unless (picture-worker-problem apart) (current-picture-worker apart))
;;       from here on a picture that is pasted or dropped is decoded there
;;   (request-picture file (lambda (p) ...))     a file's, which p is, or #f when it can't be read. The window does not wait
;;
;; The other program is drawing/picture-worker-program.rkt in launch-sandboxed-worker's sandbox: it may read its own files, and it has no
;; network. One that crashes, takes too long or says what can't be is ended, and its picture is one that can't be read; the next starts another.
;;
;; One program decodes all pictures, one after the other, and ends when it had none for a while: starting it takes longer than most
;; pictures do. So a picture that takes it over could spoil those after it, but not read or send anything.
;;
;; It is a program's choice and not what Rally does by itself. It needs a second program: Racket, or for an application made by raco
;; rally-bundle its own executable once more (base/own-program.rkt); the sandbox is not on every system; and on Windows the access lists of what the worker reads are written to.
(require racket/contract/base racket/path racket/port racket/runtime-path compiler/find-exe setup/dirs
         "../base/late.rkt" "../base/worker-lib.rkt" "../base/own-program.rkt" "../drawing/gfx.rkt" "../drawing/picture.rkt" (submod "../drawing/picture.rkt" stored)
         (only-in "../drawing/skia/library.rkt" library-file) "../tree/answer-later.rkt")
;; The other program itself, for a packaged application's second executable
(define (run-picture-worker) ((load-late program-module 'main)) (void))
;; so that `raco make` of a program compiles the other one too (#506)
(module compiled-too racket/base
  (require (for-label (only-in "../drawing/picture-worker-program.rkt"))))
(provide
 (contract-out
  [picture-worker (->* () (#:program (or/c #f path-string?) #:arguments (listof string?) #:read (listof path-string?) #:seconds (>/c 0) #:memory-limit (or/c #f exact-positive-integer?)) picture-worker?)]
  [rename worker? picture-worker? (-> any/c boolean?)]
  [picture-worker-problem (-> picture-worker? (or/c #f string?))]
  [run-picture-worker (-> void?)]
  [current-picture-worker (parameter/c (or/c #f picture-worker?))]
  [request-picture (->* ((or/c bytes? path-string? input-port?) (-> (or/c #f picture?) any)) (#:scale (or/c (and/c rational? (>/c 0)) 'file) #:worker (or/c #f picture-worker?)) void?)]))

(define-runtime-module-path-index program-module "../drawing/picture-worker-program.rkt")
;; Rally's own folders, for a program run from its source. No runtime paths: a packaged program would get copies of the folders
(define here (let ([source (variable-reference->module-source (#%variable-reference))]) (and (path? source) (path-only source))))
(define (near . parts) (simplify-path (apply build-path here parts)))
(define program-file (and here (near 'up "drawing" "picture-worker-program.rkt")))

;; start: starts the program. server: the thread that all pictures go through, made when the first comes; a box, for box-cas!
;; custodian: that thread's, so that it lasts as long as what made the worker, whoever asks first
(struct worker (start problem seconds server custodian)
  ;; a picture decoder, as gfx.rkt's current-picture-decoder has one
  #:property prop:procedure (lambda (w file most) (decode w file most)))
(define picture-worker? worker?)

(define (picture-worker #:program [program #f] #:arguments [arguments '()] #:read [read #f] #:seconds [seconds 10] #:memory-limit [mb 2048])
  (define from-source? (and (not program) program-file (file-exists? program-file)))
  (define racket (and from-source? (find-exe)))      ; which raises in a packaged program
  (define-values (own own-folder) (if (or program from-source?) (values #f #f) (own-program)))
  (define (start)
    (define-values (command its-arguments readable)
      (cond
        [program (values program arguments (or read (list (path-only (path->complete-path program)))))]
        [own (values own (list picture-worker-argument) (cons own-folder (or read '())))]
        [else (values racket (list "-U" (path->string program-file))
                      (append (or read '()) (racket-folders racket) (list (near 'up "drawing") (near 'up 'up "platform" "private"))))]))
    (parameterize ([current-subprocess-custodian-mode 'kill])
      (launch-sandboxed-worker command its-arguments #:read (if library-file (cons library-file readable) readable)
                               #:environment (if library-file (list (cons "RALLY_SKIA_LIB" (path->string library-file))) '())
                               #:memory-limit mb)))
  (define (problem)
    (cond [(not (or program from-source? own)) "a packaged program has no Racket to start: make it with raco rally-bundle, or give picture-worker a #:program"]
          [(and program (not (file-exists? program))) (format "there is no program ~a" program)]
          [else (sandbox-problem)]))
  (worker start problem seconds (box #f) (current-custodian)))
(define (racket-folders racket)
  (filter (lambda (p) (and p (directory-exists? p))) (list (path-only racket) (find-collects-dir) (find-config-dir) (find-lib-dir) (find-dll-dir))))

(define (picture-worker-problem w) ((worker-problem w)))
(define current-picture-worker (make-derived-parameter current-picture-decoder values (lambda (d) (and (worker? d) d))))

;; ---- one picture after the other --------------------------------------------------------------------------

(struct request (file most answer done))      ; answer: a box; done: a semaphore

;; -> a picture; (cons wide high) for one of more than most pixels; or #f. Any thread may ask, and waits.
(define (decode w file most)
  (define r (request file most (box #f) (make-semaphore 0)))
  (define server (server-of w))
  (thread-send server r void)
  (sync (request-done r) (thread-dead-evt server))
  (unbox (request-answer r)))
(define (server-of w)
  (define now (unbox (worker-server w)))
  (cond [(and now (not (thread-dead? now))) now]
        [else
         (define made (parameterize ([current-custodian (worker-custodian w)]) (make-server w)))
         (cond [(box-cas! (worker-server w) now made) made]
               [else (kill-thread made) (server-of w)])]))

(define idle-seconds 30)
(define (make-server w)
  (thread
   (lambda ()
     (let loop ([running #f])            ; the program, or #f
       (define r (if running (sync/timeout idle-seconds (thread-receive-evt)) (sync (thread-receive-evt))))
       (cond
         [(not r) (worker-kill! running) (loop #f)]
         [else
          (define next (thread-receive))
          (define-values (still answer) (serve w running next))
          (set-box! (request-answer next) answer)
          (semaphore-post (request-done next))
          (loop still)])))))

;; -> the program, or #f when it is gone, and the answer
(define (serve w running r)
  (define (gone why)
    (log-warning "rally: a picture could not be read apart from this program: ~a" why)
    (values #f #f))
  (with-handlers ([exn:fail? (lambda (e) (when running (worker-kill! running)) (gone (exn-message e)))])
    (define program (or running ((worker-start w))))
    (unless running (drain! program))
    (define said (box "it ended"))
    (define asking
      (thread (lambda () (set-box! said (with-handlers ([exn:fail? exn-message]) (ask program (request-file r) (request-most r)))))))
    ;; the first has to start too, which a busy computer may take long for
    (define in-time? (sync/timeout (if running (worker-seconds w) (+ 20 (worker-seconds w))) asking))
    (define answer (if in-time? (unbox said) "it took too long"))
    (cond [(string? answer) (kill-thread asking) (worker-kill! program) (gone answer)]
          [else (values program answer)])))

(define no-limit (sub1 (expt 2 64)))
;; The program's answer, or a string for one that can't be: what it says is believed only as far as it is checked here.
(define (ask program file most)
  (define to (worker-stdin program)) (define from (worker-stdout program))
  (define most-now (if most (min most no-limit) no-limit))
  (write-bytes (integer->integer-bytes (bytes-length file) 4 #f #t) to)
  (write-bytes (integer->integer-bytes most-now 8 #f #t) to)
  (write-bytes file to)
  (flush-output to)
  (define head (read-bytes 12 from))
  (cond
    [(not (and (bytes? head) (= (bytes-length head) 12))) "it ended"]
    [else
     (define-values (wide high n) (values (integer-bytes->integer head #f #t 0 4) (integer-bytes->integer head #f #t 4 8) (integer-bytes->integer head #f #t 8 12)))
     (cond
       [(and (zero? n) (zero? wide)) #f]
       [(and (zero? n) (positive? high) (> (* wide high) most-now)) (cons wide high)]
       [(and (positive? n) (= n (* wide high)) (<= n most-now))
        (define pixels (read-bytes (* 4 n) from))
        (if (and (bytes? pixels) (= (bytes-length pixels) (* 4 n))) (stored->picture wide high 1 pixels) "it ended")]
       [else "its answer makes no sense"])]))

;; What it writes on its error port is read, or it would stop there, and the start of it logged.
(define (drain! program)
  (define from (worker-stderr program))
  (void (thread (lambda ()
                  (define start (read-string 1000 from))
                  (unless (eof-object? start) (log-warning "rally: the program that decodes pictures says: ~a" start))
                  (copy-port from (open-output-nowhere))))))

;; ---- a picture for a window -------------------------------------------------------------------------------

(define shared #f)     ; for programs that ask for pictures and set no worker
(define (request-picture from on-picture #:scale [scale 1] #:worker [given #f])
  (define w (or given (current-picture-worker) (begin (unless shared (set! shared (picture-worker))) shared)))
  (define in (if (or (bytes? from) (input-port? from)) from (open-input-file from)))     ; a file that is not there is an error now
  (define limit (current-picture-limit))
  (answer-later
   (lambda ()
     (with-handlers ([exn:fail? (lambda (e) (log-warning "rally: a picture could not be read: ~a" (exn-message e)) #f)])
       (parameterize ([current-picture-limit limit] [current-picture-decoder w])
         (begin0 (read-picture-apart in #:scale scale)
                 (unless (or (bytes? from) (input-port? from)) (close-input-port in))))))
   on-picture))
