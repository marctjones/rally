#lang racket/base
;; Takes the process and Racket to a folder where only the system's owner writes, and back to where each was: for system-objc.rkt and
;; load-at-root.rkt. That is the root, and on Windows the system's folder.
(require ffi/unsafe "system-library.rkt")
(provide to-root! back!)

(define windows? (eq? (system-type 'os) 'windows))
;; The process's folder, as the system writes it, with the zero at its end; #f when it can't be told
(define process-folder
  (if windows?
      (let ([f (get-ffi-obj "GetCurrentDirectoryW" (system-library "kernel32")
                            (_fun (_uint32 = 32768) (b : (_bytes o 65536)) -> (n : _uint32) -> (and (< 0 n 32768) (subbytes b 0 (* 2 (add1 n))))))])
        (lambda () (f)))
      (get-ffi-obj "getcwd" #f (_fun (b : (_bytes o 4096)) (_size = 4096) -> (found : _pointer) -> (and found (car (regexp-match #rx#"^[^\0]*\0" b)))))))
(define go-to!
  (if windows?
      (let ([f (get-ffi-obj "SetCurrentDirectoryW" (system-library "kernel32") (_fun _bytes -> _int))]) (lambda (folder) (void (f folder))))
      (let ([f (get-ffi-obj "chdir" #f (_fun _bytes -> _int))]) (lambda (folder) (void (f folder))))))
(define root (if windows? (find-system-path 'sys-dir) (string->path "/")))
(define root-for-the-system
  (if windows?
      (let ([c (bytes-open-converter "platform-UTF-8" "platform-UTF-16")])
        (define-values (b _n _status) (bytes-convert c (string->bytes/utf-8 (string-append (path->string root) "\0"))))
        (bytes-close-converter c)
        b)
      #"/\0"))

(module+ for-tests (provide process-folder))

(define left '())     ; where they were, the last first: (cons process's racket's)
(define (to-root!)
  (set! left (cons (cons (process-folder) (current-directory)) left))
  (go-to! root-for-the-system)
  (current-directory root))
;; nothing where nobody went, as when back-from-root.rkt is loaded alone
(define (back!)
  (when (pair? left)
    (define-values (process racket) (values (caar left) (cdar left)))
    (set! left (cdr left))
    (current-directory racket)
    (when process (go-to! process))))
