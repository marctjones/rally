#lang racket/base
;; For the tests of what `raco rally-bundle` lets into a program: writes small programs into a temporary folder and packages them.
;; Packaging one takes 10 to 60 seconds, so those tests are in two files, which run beside each other.
(require "temp.rkt" racket/file racket/runtime-path "../rally-bundle/build.rkt" "../rally-bundle/description.rkt")
(provide dir windows? module-of write-program! described packed write-both!)
(define-runtime-path repository "..")
(define dir (simplify-path (make-temporary-file "rally-bundled-~a" 'directory)))
(define windows? (eq? (system-type 'os) 'windows))
(define (module-of . parts) `(file ,(path->string (simplify-path (apply build-path repository parts)))))

(define (write-program! file . forms)
  (with-output-to-file (build-path dir file) #:exists 'truncate (lambda () (displayln "#lang racket/base") (for-each writeln forms))))
(define (described program . more)
  (datum->app (list* (list 'program program) '(name "Tried") '(identifier "org.example.tried") '(version "1.0") more) dir))
;; -> the program that was made, in a folder of its own
(define (packed a)
  (define work (make-temporary-file "work-~a" 'directory dir)) (define folder (make-temporary-file "made-~a" 'directory dir))
  (define name (if windows? "tried.exe" "tried"))
  (assemble-program! a name work folder #:gui? #f)
  (if windows? (build-path folder name) (build-path folder "bin" name)))

;; A program with a scripting prompt and a door.
(define (write-both!)
  (write-program! "both.rkt"
    `(require ,(module-of "rally" "main.rkt") ,(module-of "rally-kit" "scripting.rkt") ,(module-of "rally-kit" "console.rkt") ,(module-of "rally" "door.rkt"))
    '(define notes (signal '("one")))
    '(define scripting (make-scripting "Tried" (list (script-command 'new-note (lambda (t) (signal-update! notes (lambda (l) (cons t l))) (length (signal-peek notes))))) (lambda () (list w)) #:on? #t))
    '(define w (open-window (column (text (signal-map (lambda (l) (car l)) notes) #:key 'n) (scripting-panel scripting)) #:title "Tried" #:width 400 #:height 300))
    '(module+ main
       (define door (open-door (list w) #:name "Tried" #:window-access 'act #:directory (vector-ref (current-command-line-arguments) 0)))
       (scripting-run! scripting "(define (add n) (if (= n 0) 'done (begin (new-note (text \"note \" n)) (add (- n 1))))) (add 3)")
       (void (thread (lambda () (read-line) (exit 0))))
       (wait-for-windows))))
