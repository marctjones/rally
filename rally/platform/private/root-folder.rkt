#lang racket/base
;; Takes the process and Racket to the root folder, and back to where each was: for system-objc.rkt. macOS and Linux have chdir;
;; Windows has no use for that module, and nothing happens there.
(require ffi/unsafe)
(provide to-root! back!)
(define (go-to! folder) (void ((get-ffi-obj "chdir" #f (_fun _path -> _int)) folder)))
(define process-folder #f)
(define racket-folder #f)
(define (to-root!)
  (unless (eq? (system-type 'os) 'windows)
    (set! process-folder ((get-ffi-obj "getcwd" #f (_fun (b : (_bytes o 4096)) (_size = 4096) -> (found : _pointer) -> (and found (car (regexp-match #rx#"^[^\0]*" b)))))))
    (set! racket-folder (current-directory))
    (go-to! (string->path "/"))
    (current-directory "/")))
(define (back!)
  (when racket-folder (current-directory racket-folder))
  (when process-folder (go-to! (bytes->path process-folder))))
