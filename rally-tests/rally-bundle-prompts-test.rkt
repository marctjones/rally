#lang racket/base
;; A packaged program with both a door and a scripting prompt, run where there is no Racket: the prompt runs a script, and a client comes in by
;; the door (rally #441, #443, #527). What does not go into a program is in rally-bundle-refusals-test.rkt.
(require "temp.rkt" rackunit racket/file racket/list racket/port racket/string
         "../rally-bundle/description.rkt" "../rally/door-client.rkt" "packed.rkt")

(test-case "the description says whether there is a scripting prompt, and a door"
  (write-program! "nothing.rkt" 1)
  (check-false (app-scripting? (described "nothing.rkt")))
  (check-true (app-scripting? (described "nothing.rkt" '(scripting #t))))
  (check-exn #rx"scripting" (lambda () (described "nothing.rkt" '(scripting "yes"))))
  (check-false (app-door? (described "nothing.rkt")))
  (check-true (app-door? (described "nothing.rkt" '(door #t))))
  (check-exn #rx"door" (lambda () (described "nothing.rkt" '(door 1)))))

(write-both!)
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
