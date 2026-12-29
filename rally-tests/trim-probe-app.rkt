#lang racket/base
;; The application of rally-trim-trial-test.rkt (rally #652): it opens a window, writes what it takes at rest, and uses what else a packaged program may load.
;;   trim-probe-app RESULT BEGAN
(require (except-in ffi/unsafe ->) racket/file racket/match racket/port racket/string
         (rename-in "../rally/main.rkt" [text words]) "../rally/print.rkt" "../rally/pictures.rkt" "../rally/draw.rkt"
         "../rally/platform/spelling.rkt" "../rally/platform/updates.rkt" "../rally/platform/search.rkt" "../rally/platform/locale.rkt")
(define private-mb
  (let ([mb (lambda (n) (quotient n 1000000))])
    (case (system-type)
      [(macosx) (define f (get-ffi-obj "proc_pid_rusage" #f (_fun _int _int _pointer -> _int))) (define pid (get-ffi-obj "getpid" #f (_fun -> _int)))
                (lambda () (define b (malloc 512 'atomic-interior)) (f (pid) 0 b) (mb (ptr-ref b _uint64 9)))]
      [(windows) (define f (get-ffi-obj "K32GetProcessMemoryInfo" (ffi-lib "kernel32") (_fun _intptr _pointer _uint32 -> _int)))
                 (lambda () (define b (malloc 80 'atomic-interior)) (ptr-set! b _uint32 0 80) (f -1 b 80) (mb (ptr-ref b _uint64 9)))]
      [else (lambda () (mb (* 1024 (for/sum ([l (call-with-input-file "/proc/self/smaps_rollup" port->lines)])
                                     (cond [(regexp-match #px"^Private_\\w+:\\s+(\\d+)" l) => (lambda (m) (string->number (cadr m)))] [else 0])))))])))
(define-syntax-rule (tried e) (with-handlers ([void (lambda (x) (if (exn? x) (string-append "raised: " (car (string-split (exn-message x) "\n"))) (format "raised ~s" x)))]) e))
(define (main)
  (match-define (vector result began-text) (current-command-line-arguments))
  (define began (string->number began-text))
  (define shown #f)
  (define (finish)
    (define at-rest (private-mb))
    (define answers
      (list (list 'shown shown) (list 'at-rest at-rest)
            (list 'spelling (tried (map misspelling-start (check-spelling "The hause is red." #:language "en-US"))))
            (list 'pdf (tried (> (bytes-length (pages->pdf (paginate (words "A page") #:paper 'a4))) 300)))
            (list 'picture (tried (> (bytes-length (write-picture (render-picture 40 30 (lambda (g) (fill-rect! g "red" 5 5 20 5))))) 50)))
            (list 'updates (tried (newer-release "0.1" "https://raw.githubusercontent.com/marctjones/rally/main/README.md")))
            (list 'sqlite (tried (let ([c (sqlite-open 'memory)]) (query-row c "select 6 * 7"))))
            (list 'number (tried (format-number 1234567)))))
    (write-to-file answers (string-append result ".part"))
    (rename-file-or-directory (string-append result ".part") result)
    (exit 0))
  (void (open-window (column (words "Hello") (button "Go")) #:title "Hello" #:width 400 #:height 300))
  (call-after 0 (lambda ()
    (set! shown (inexact->exact (round (- (current-inexact-milliseconds) began))))
    (call-after 4000 (lambda () (void (thread finish))))))
  (wait-for-windows))
(module+ main (main))
