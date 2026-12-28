#lang racket/base
;; What `raco rally-bundle` lets into a program that lets somebody work it from outside (rally #441, #443, #527): a scripting prompt only when the
;; description says so, a tool for developing never. And a packaged program with both a door and a scripting prompt, run where there is
;; no Racket: the prompt runs a script, and a client comes in by the door.
(require "temp.rkt" rackunit racket/file racket/list racket/port racket/runtime-path racket/string
         "../rally-bundle/build.rkt" "../rally-bundle/description.rkt" "../rally/door-client.rkt")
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

(test-case "the description says whether there is a scripting prompt, and a door"
  (write-program! "nothing.rkt" 1)
  (check-false (app-scripting? (described "nothing.rkt")))
  (check-true (app-scripting? (described "nothing.rkt" '(scripting #t))))
  (check-exn #rx"scripting" (lambda () (described "nothing.rkt" '(scripting "yes"))))
  (check-false (app-door? (described "nothing.rkt")))
  (check-true (app-door? (described "nothing.rkt" '(door #t))))
  (check-exn #rx"door" (lambda () (described "nothing.rkt" '(door 1)))))

(write-program! "both.rkt"
  `(require ,(module-of "rally" "main.rkt") ,(module-of "rally-kit" "scripting.rkt") ,(module-of "rally-kit" "console.rkt") ,(module-of "rally" "door.rkt"))
  '(define notes (signal '("one")))
  '(define scripting (make-scripting "Tried" (list (script-command 'new-note (lambda (t) (signal-update! notes (lambda (l) (cons t l))) (length (signal-peek notes))))) (lambda () (list w)) #:on? #t))
  '(define w (open-window (column (text (signal-map (lambda (l) (car l)) notes) #:key 'n) (scripting-panel scripting)) #:title "Tried" #:width 400 #:height 300))
  '(module+ main
     (define door (open-door (list w) #:name "Tried" #:directory (vector-ref (current-command-line-arguments) 0)))
     (scripting-run! scripting "(define (add n) (if (= n 0) 'done (begin (new-note (text \"note \" n)) (add (- n 1))))) (add 3)")
     (void (thread (lambda () (read-line) (exit 0))))
     (wait-for-windows)))

(test-case "a scripting prompt does not go in unless the description says so"
  (check-exn (lambda (e) (and (exn:fail:user? e) (regexp-match? #rx"add [(]scripting #t[)]" (exn-message e)))) (lambda () (packed (described "both.rkt")))))

(test-case "nor does a door, which a scripting prompt alone does not bring"
  (check-exn (lambda (e) (and (exn:fail:user? e) (regexp-match? #rx"add [(]door #t[)]" (exn-message e)))) (lambda () (packed (described "both.rkt" '(scripting #t)))))
  (write-program! "prompt.rkt" `(require (only-in ,(module-of "rally-kit" "scripting.rkt"))))
  (check-pred file-exists? (packed (described "prompt.rkt" '(scripting #t)))))

(test-case "a tool for developing does not go in"
  (for ([part '(("rally" "private" "entry" "prompt.rkt") ("rally" "private" "windows" "door-development.rkt"))])
    (write-program! "developing.rkt" `(require (only-in ,(apply module-of part))))
    (check-exn (lambda (e) (and (exn:fail:user? e) (regexp-match? #rx"tool for developing" (exn-message e))))
               (lambda () (packed (described "developing.rkt" '(scripting #t)))))))

(test-case "a packaged program has its prompt and its door where there is no Racket, and rally/dev brings no tool with it"
  (write-program! "dev.rkt" `(require (only-in ,(module-of "rally" "dev.rkt") reloadable)))
  (check-pred file-exists? (packed (described "dev.rkt")))
  (define program (packed (described "both.rkt" '(scripting #t) '(door #t))))
  (define doors (make-temporary-file "doors-~a" 'directory dir))
  (define env (make-environment-variables))
  (for ([(name value) (in-hash (hash #"RALLY_HOST" #"headless" #"PATH" #"" #"HOME" (path->bytes dir)))]) (environment-variables-set! env name value))
  (for ([name '(#"SystemRoot" #"LOCALAPPDATA" #"TEMP" #"USERPROFILE" #"RALLY_SKIA_LIB")])
    (define v (environment-variables-ref (current-environment-variables) name)) (when v (environment-variables-set! env name v)))
  (define-values (process out in _err)
    (parameterize ([current-environment-variables env] [current-directory dir]) (subprocess #f #f 'stdout program (path->string doors))))
  (define c
    (let loop ([left 200])
      (cond [(with-handlers ([exn:fail:door? (lambda (_) #f)]) (door-connect "Tried" #:directory doors))]
            [(or (zero? left) (not (eq? (subprocess-status process) 'running))) (subprocess-kill process #t) (error "no door" (port->string out))]
            [else (sleep 0.1) (loop (sub1 left))])))
  (define w (first (door-windows c)))
  (door-watch! c w)
  (define (console) (door-text c w (door-find c w #:name "Console")))
  (let loop ([left 100]) (unless (or (zero? left) (regexp-match? #rx"\ndone\n" (console))) (door-wait c #:timeout 0.1) (loop (sub1 left))))
  (check-regexp-match #rx"\ndone\n" (console))
  (check-equal? (length (door-find-all c w #:name "note 1")) 1)
  (door-disconnect! c)
  (close-output-port in)
  (check-not-false (sync/timeout 20 process))
  (check-equal? (subprocess-status process) 0 (port->string out)))
