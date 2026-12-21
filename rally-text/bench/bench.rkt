#lang racket/base
;; Benchmarks of rally-text for TEXT-ENGINE-DESIGN §6's files: a 100 MB file of short lines, one 5 MB
;; line, typing at the end of the large file. Run by hand; not built or tested with the package
;; (info.rkt omits bench/). The old editor's baseline arm went with it (wave 3); rally-text stays
;; free of racket/gui.
;;
;;   racket bench.rkt gen DIR                    write the files into DIR (never commit them)
;;   racket bench.rkt run ENGINE FILE [CHUNK]    ENGINE: rope or state; prints one result
;;
;; rope is layer 1 alone; state is a whole editor-state with the history extension, each keystroke
;; a transaction through apply-transaction (what Phase 3's typing will cost).
(require racket/file racket/list racket/format racket/path "../main.rkt")

(define (gen dir)
  (make-directory* dir)
  (define (short-lines path bytes)
    (call-with-output-file path #:exists 'truncate
      (lambda (out)
        (let loop ([n 0] [written 0])
          (when (< written bytes)
            (define line (format "~a: the quick brown fox, line ~a\n" n (* 7 n)))
            (write-string line out)
            (loop (add1 n) (+ written (string-length line))))))))
  (short-lines (build-path dir "short-100mb.txt") 100000000)
  (short-lines (build-path dir "short-10mb.txt") 10000000)
  (short-lines (build-path dir "short-1mb.txt") 1000000)
  (call-with-output-file (build-path dir "oneline-5mb.txt") #:exists 'truncate
    (lambda (out) (for ([i (in-range 312500)]) (write-string "word and é 中 " out)))))

(define (ms thunk)
  (define t0 (current-inexact-milliseconds))
  (define v (thunk))
  (values v (- (current-inexact-milliseconds) t0)))

(define (mem) (collect-garbage) (collect-garbage) (current-memory-use))

(define keystrokes 2000)
(define lookups 20000)

;; Each engine: load, length, line count, position->line, line->start, insert-at-end.
(define (run engine file chunk)
  (define m0 (mem))
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 7))
  (define-values (load len lines pos->line line->pos type!)
    (case engine
      [("rope" "state")
       (parameterize ([text-chunk-max chunk]) (rope-engine engine file))]
      [else (error 'bench "no engine ~a" engine)]))
  (define-values (doc load-ms) (ms load))
  (define m1 (mem))
  (define n (len doc))
  (define nl (lines doc))
  (define positions (for/list ([_ (in-range lookups)]) (random (add1 n) rng)))
  (define line-nos (for/list ([_ (in-range lookups)]) (add1 (random nl rng))))
  (define-values (_a p->l-ms) (ms (lambda () (for ([p (in-list positions)]) (pos->line doc p)))))
  (define-values (_b l->p-ms) (ms (lambda () (for ([l (in-list line-nos)]) (line->pos doc l)))))
  ;; Typing: one character at a time at the end; the slowest keystroke too.
  (define-values (doc2 worst type-ms)
    (parameterize ([text-chunk-max chunk])
      (let loop ([doc doc] [i 0] [worst 0.0] [total 0.0])
        (if (= i keystrokes)
            (values doc worst total)
            (let-values ([(d t) (ms (lambda () (type! doc "x")))]) (loop d (add1 i) (max worst t) (+ total t)))))))
  (printf "~s\n" (list 'engine engine 'file (path->string (file-name-from-path file)) 'chunk (and (member engine '("rope" "state")) chunk)
                       'chars n 'lines nl 'load-ms (round load-ms) 'memory-mb (~r (/ (- m1 m0) 1e6) #:precision 1)
                       'pos->line-us (~r (/ (* 1000 p->l-ms) lookups) #:precision 2)
                       'line->pos-us (~r (/ (* 1000 l->p-ms) lookups) #:precision 2)
                       'keystroke-us (~r (/ (* 1000 type-ms) keystrokes) #:precision 1)
                       'worst-keystroke-ms (~r worst #:precision 2)))
  (void doc2))

(define (rope-engine engine file)
  (define (load-text) (bytes->text (file->bytes file)))
  (cond
    [(equal? engine "rope")
     (values load-text text-length text-line-count text-offset->line text-line->offset
             (lambda (t s) (text-insert t (text-length t) s)))]
    [else
     (define t-start (current-inexact-milliseconds))
     (values (lambda () (make-editor-state (load-text) #:extensions (list history-field)))
             editor-state-length (lambda (s) (text-line-count (editor-state-text s)))
             (lambda (s p) (text-offset->line (editor-state-text s) p))
             (lambda (s l) (text-line->offset (editor-state-text s) l))
             (lambda (s str)
               (define n (editor-state-length s))
               (apply-transaction s (make-transaction s #:changes (list (list n n str))
                                                      #:annotations (list (cons user-event-annotation 'typing)
                                                                          (cons time-annotation (- (current-inexact-milliseconds) t-start)))))))]))

(module+ main
  (define args (current-command-line-arguments))
  (case (vector-ref args 0)
    [("gen") (gen (vector-ref args 1))]
    [("run") (run (vector-ref args 1) (string->path (vector-ref args 2))
                  (if (> (vector-length args) 3) (string->number (vector-ref args 3)) 1024))]))
