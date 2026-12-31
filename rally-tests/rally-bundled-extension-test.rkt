#lang racket/base
;; An application made by raco rally-bundle starts extensions where there is no Racket: in the one that its bundle has for them (rally #668).
;; One extension is source, and requires by name what the manual promises; the other is compiled and comes without its source.
(require "temp.rkt" rackunit compiler/cm racket/file racket/port "../rally-bundle/linux.rkt" "../rally-bundle/macos.rkt" "../rally-bundle/windows.rkt" "packed.rkt" (only-in "../rally/extensions.rkt" extension-problem))

(write-program! "host.rkt"
  `(require racket/file racket/match rally/extensions rally/door-tools rally)       ; by its name, as the manual has it; the other tests' programs name files (build.rkt)
  '(module+ main
     (match-define (vector file result) (current-command-line-arguments))
     (define problem (extension-problem))
     (define (finish! v) (write-to-file v (string-append result ".part")) (rename-file-or-directory (string-append result ".part") result) (exit 0))
     (define report (door-operation (door-tool "report" 'read #:description "Tells the test" #:inputs (hasheq 'type "object" 'properties (hasheq 'text (hasheq 'type "string")) 'required '("text")))
                                    (lambda (input _caller) (finish! (hash-ref input 'text)) "")))
     (when problem (finish! (list problem)))
     (define e (start-extension file #:name "Tried" #:operations (list report)))
     (open-window (column (text "Mine") (extension-view e)) #:title "Tried" #:width 300 #:height 200)
     (void (thread (lambda () (sleep 60) (finish! (list 'late (signal-peek (extension-state e)) (signal-peek (extension-ending e)))))))
     (void (thread (lambda () (let loop () (sleep 0.1) (if (eq? (signal-peek (extension-state e)) 'ended) (finish! (list 'ended (signal-peek (extension-ending e)))) (loop))))))
     (wait-for-windows)))
;; The same program, started by another in a namespace of its own, from a copy of the modules, as one does that lets people load code into it. Rally's
;; modules are there a second time, and only the other knows rally-bundle/start.rkt (rally #768)
(write-program! "starter.rkt"
  '(require racket/file racket/path racket/runtime-path (for-syntax racket/base) (only-in rally))       ; rally: so that raco rally-bundle sees how it is named
  '(define-runtime-module-path-index host "host.rkt")
  '(module+ main
     (define home (simplify-path (build-path (car (current-library-collection-paths)) 'up)))
     (define copy (build-path (path-only (vector-ref (current-command-line-arguments) 1)) "copy"))
     (copy-directory/files home copy)
     (define again (build-path copy (find-relative-path home (resolved-module-path-name (module-path-index-resolve host)))))
     (current-library-collection-paths (list (build-path copy "collects")))
     (define fresh (make-empty-namespace))
     (namespace-attach-module (current-namespace) ''#%builtin fresh)
     (current-namespace fresh)
     (dynamic-require (list 'submod again 'main) #f)))
(define extension-body
  '((require racket/list racket/string racket/math racket/match racket/format racket/set racket/date json rally/extension-program rally/describe)
    (define-syntax-rule (twice e) (list e e))
    (define said
      (match (twice (first (sort '(3 1 2) < #:key values)))
        [(list a b) (string-join (list (~a a #:width 3) (~r pi #:precision 2) (jsexpr->string (hasheq 'b b)) (number->string (set-count (set 1 1)))) "/")]))
    (run-extension #:start (lambda () (show-view! (text/data said)) (ask-application "report" (hasheq 'text said))))))
(make-directory* (build-path dir "ours"))
(apply write-program! "ours/source.rkt" extension-body)

(define (made-of file)
  (define a (described file '(extensions #t)))
  (define made (make-temporary-file "made ~a" 'directory dir))
  (case (system-type 'os)
    [(macosx) (build-path (make-mac-application a made) "Contents" "MacOS" "Tried")]
    [(windows) (build-path (make-windows-application a made) "Tried.exe")]
    [else (build-path (make-linux-application a made) "bin" "org.example.tried")]))
(define program (made-of "host.rkt"))
(define (tried file #:program [program program])
  (define result (build-path dir "result"))
  (when (file-exists? result) (delete-file result))
  (define env (make-environment-variables))
  (for ([(name value) (in-hash (hash #"RALLY_HOST" #"headless" #"PLTSTDERR" #"warning" #"PATH" #"" #"HOME" (path->bytes dir)))]) (environment-variables-set! env name value))
  (for ([name '(#"SystemRoot" #"LOCALAPPDATA" #"TEMP" #"USERPROFILE" #"RALLY_SKIA_LIB" #"XDG_RUNTIME_DIR" #"DBUS_SESSION_BUS_ADDRESS")])
    (define v (environment-variables-ref (current-environment-variables) name)) (when v (environment-variables-set! env name v)))
  (define-values (process out in _err)
    (parameterize ([current-environment-variables env] [current-directory dir]) (subprocess #f #f 'stdout program (path->string file) (path->string result))))
  (close-output-port in)
  (define said (port->string out))
  (subprocess-wait process)
  (define answer (if (file-exists? result) (file->value result) said))
  (unless (equal? answer expected) (printf "the program said:\n~a\n" said))     ; its log, with what the extension wrote as errors
  answer)
(define expected (if (extension-problem) (list (extension-problem)) "1  /3.14/{\"b\":1}/1"))

(test-case "an extension that is source"
  (check-equal? (tried (build-path dir "ours" "source.rkt")) expected))
(test-case "an application that runs in a namespace of its own"
  (check-equal? (tried #:program (made-of "starter.rkt") (build-path dir "ours" "source.rkt")) expected))
(unless (extension-problem)
  (test-case "an extension that is compiled, without its source"
    (parameterize ([current-directory dir]) (managed-compile-zo (build-path dir "ours" "source.rkt")))
    (define only (build-path dir "compiled-only.rkt"))
    (copy-file (build-path dir "ours" "compiled" "source_rkt.zo") only)
    (check-equal? (tried only) expected)))
