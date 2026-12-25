#lang racket/base
;; Loading a module while other threads load too (base/late.rkt, tree/live-loader.rkt, rally #441): Racket runs a module's body twice, or
;; leaves its variables empty, when two threads instantiate it at once and one of them does so without the lock.
(require "temp.rkt" rackunit racket/file racket/string "../rally/private/base/late.rkt" "../rally/private/runtime/reload.rkt" "../rally/private/tree/live-loader.rkt")

(define (write-module! path . lines)
  (make-parent-directory* path)
  (display-to-file (string-append "#lang racket/base\n" (string-join lines "\n") "\n") path #:exists 'truncate))
(define-syntax-rule (with-directory (dir) body ...)
  (let ([dir (make-temporary-file "rally-late~a" 'directory)])
    (dynamic-wind void (lambda () body ...) (lambda () (delete-directory/files dir)))))
(define (index path) (module-path-index-join path #f))
;; thunk's result, or what it raised, from a thread of its own. Asking for it waits 20 s at most: a loading that hangs fails.
(define (later thunk)
  (define got #f)
  (define t (thread (lambda () (set! got (with-handlers ([exn:fail? exn-message]) (thunk))))))
  (lambda () (if (sync/timeout 20 t) got 'hangs)))

;; library/shared.rkt says in a file each time that its body runs, and takes a while to
(define (write-library! dir)
  (write-module! (build-path dir "library" "shared.rkt")
                 "(provide shared)" (format "(call-with-output-file ~s #:exists 'append (lambda (out) (write-string \"run \" out)))" (path->string (build-path dir "ran")))
                 "(sleep 0.3)" "(define shared (list 'shared))" "(set! shared (cons 'whole shared))")
  (write-module! (build-path dir "library" "part.rkt") "(require \"shared.rkt\") (provide part)" "(define part shared)"))
(define (ran dir) (file->string (build-path dir "ran")))

(test-case "two threads that ask for the same part get it, loaded once"
  (with-directory (dir)
    (write-library! dir)
    (define asked (for/list ([_ 4]) (later (lambda () (load-late (index (build-path dir "library" "part.rkt")) 'part)))))
    (for ([a (in-list asked)]) (check-equal? (a) '(whole shared)))
    (check-equal? (ran dir) "run ")))

(test-case "a part is loaded while the program that needs it too is loaded"
  (for ([wait '(0 0.05 0.15 0.3)])      ; the part comes first, or the program does
    (with-directory (dir)
      (write-library! dir)
      (write-module! (build-path dir "app" "app.rkt") "(require \"helper.rkt\") (provide mine)" "(define mine helped)"
                     "(module+ main (provide whole) (require \"../library/part.rkt\") (define whole (cons mine part)))")
      (write-module! (build-path dir "app" "helper.rkt") "(require \"../library/shared.rkt\") (provide helped)" "(define helped (car shared))")
      (define app (build-path dir "app" "app.rkt"))
      (define program (later (lambda () (live-require app) (load-program! `(submod ,app main)) (dynamic-require `(submod ,app main) 'whole))))
      (sleep wait)
      (define part (later (lambda () (load-late (index (build-path dir "library" "part.rkt")) 'part))))
      (check-equal? (program) '(whole whole shared))
      (check-equal? (part) '(whole shared))
      (check-equal? (ran dir) "run "))))

(test-case "a program whose module waits, its own or one that it requires, keeps no other thread from loading"
  (with-directory (dir)
    (write-library! dir)
    (write-module! (build-path dir "app" "app.rkt") "(require \"window.rkt\")")
    (define shown (make-semaphore 0))
    (write-module! (build-path dir "library" "shown.rkt") "(provide current-window-shown) (define current-window-shown (make-parameter #f))")
    (write-module! (build-path dir "app" "window.rkt") "(require \"../library/shown.rkt\")" "(semaphore-post (current-window-shown))" "(semaphore-wait (make-semaphore 0))")
    ((dynamic-require (build-path dir "library" "shown.rkt") 'current-window-shown) shown)
    (define t (thread (lambda () (live-require (build-path dir "app" "app.rkt")))))
    (check-not-false (sync/timeout 20 shown))
    (check-equal? ((later (lambda () (load-late (index (build-path dir "library" "part.rkt")) 'part)))) '(whole shared))
    (check-false (thread-dead? t))
    (kill-thread t)))
