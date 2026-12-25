#lang racket/base
;; The sandbox of a worker (rally #414), system by system.
;; - Linux and Windows: the program rally_sandbox (native/rally-sandbox, which says how each holds the worker). On Linux it
;;   becomes the worker, so its process is the worker's; on Windows it stays beside it, and the worker ends when it is ended.
;; - macOS: /usr/bin/sandbox-exec, which takes a profile and becomes the worker. Apple calls it deprecated and gives nothing in its place for a
;;   program that starts another; browsers and Apple's own services are held by the same part of the system.
;;
;; The options say what the worker may open; the caller starts the result as it starts any program.
(require (for-syntax racket/base "native-set.rkt") "native-set.rkt" racket/contract/base racket/runtime-path racket/port racket/string)
(provide
 (contract-out
  ;; #f, or why there is no program rally_sandbox that can hold a worker here
  [helper-problem (-> (or/c #f string?))]
  ;; the program and its arguments that start exe with args, held: extra are options for that system only
  [helper-command (->* (path? (listof string?) (listof path?) (listof path?) environment-variables?) (#:extra (listof string?))
                       (values path? (listof string?)))]
  [helper-environment (-> environment-variables? environment-variables?)]
  [helper-release! (-> (listof path?) (listof path?) string? void?)]
  [mac-problem (-> (or/c #f string?))]
  [mac-command (-> path? (listof string?) (listof path?) (listof path?) (values path? (listof string?)))]))

;; ---- rally_sandbox ---------------------------------------------------------------------------

;; Where cargo builds it comes first, as with Rally's libraries, so that whoever changes it runs the changed one. RALLY_SANDBOX names another.
(define-runtime-path-list built #:runtime?-id running?
  (let ([file (string-append "../../../native/rally-sandbox/target/release/rally_sandbox" (if (eq? (system-type 'os) 'windows) ".exe" ""))])
    (define (there?)
      (define here (variable-reference->module-source (#%variable-reference)))
      (and (path? here) (let-values ([(folder name dir?) (split-path here)]) (file-exists? (build-path folder file)))))
    (if (or running? (there?)) (list file) '())))
;; Installed by a package, under the name of its set and with a library's ending: raco pkg and raco exe put libraries where a
;; program finds them, and have no such place for a program.
(define-runtime-path installed (list 'so (string-append (if (eq? (system-type 'os) 'windows) "" "lib") "rally_sandbox-" (native-set set))))

(define (helper)
  (define given (getenv "RALLY_SANDBOX"))
  (for/first ([p (in-list (if given (list (string->path given)) (append built (list installed))))]
              #:when (and (complete-path? p) (file-exists? p)))
    p))

(define checked #f)      ; a box of what it said: the system does not change under a running program
(define (helper-problem)
  (unless checked (set! checked (box (check-helper))))
  (unbox checked))
(define (check-helper)
  (define h (helper))
  (cond
    [(not h) "the program rally_sandbox is not installed; the package rally-sandbox of Rally's libraries has it"]
    [else
     (with-handlers ([exn:fail? (lambda (e) (format "rally_sandbox did not start: ~a" (exn-message e)))])
       (define-values (sp out in err) (subprocess #f #f #f h "--check"))
       (close-output-port in)
       (define said (string-trim (port->string out)))
       (define complaint (string-trim (port->string err)))
       (close-input-port out)
       (close-input-port err)
       (subprocess-wait sp)
       (cond [(eqv? 0 (subprocess-status sp)) #f]
             [(string=? said "") (format "rally_sandbox failed: ~a" complaint)]
             [else said]))]))

(define (file-options read write)
  (append (option-list "--read" read) (option-list "--write" write)))
(define (option-list option paths) (for*/list ([p (in-list paths)] [word (in-list (list option (path->string p)))]) word))

;; This program's environment, for the helper, with the worker's in it under names that mean nothing to the system: LD_PRELOAD, say, would
;; act on the helper, which nothing holds yet.
(define (helper-environment environment)
  (define all (environment-variables-copy (current-environment-variables)))
  (for ([name (in-list (environment-variables-names environment))])
    (environment-variables-set! all (bytes-append #"RALLY_KEEP_" name) (environment-variables-ref environment name)))
  all)

(define (helper-command exe args read write environment #:extra [extra '()])
  (values (helper)
          (append extra
                  (for*/list ([name (in-list (environment-variables-names environment))] [word (in-list (list "--keep" (bytes->string/locale name)))]) word)
                  (file-options read write)
                  (list* "--" (path->string exe) args))))

;; Windows: takes the container `name` away, and what the access lists of the files say of it
(define (helper-release! read write name)
  (define-values (sp out in err) (apply subprocess #f #f #f (helper) "--release" "--container" name (file-options read write)))
  (close-output-port in)
  (define complaint (port->string err))
  (close-input-port out)
  (close-input-port err)
  (subprocess-wait sp)
  (unless (eqv? 0 (subprocess-status sp)) (log-warning "rally/platform: ~a" (string-trim complaint))))

;; ---- macOS -----------------------------------------------------------------------------------

(define sandbox-exec (string->path "/usr/bin/sandbox-exec"))
(define checked-mac #f)
(define (mac-problem)
  (unless checked-mac
    (set! checked-mac
          (box (cond
                 [(not (file-exists? sandbox-exec)) "this macOS has no /usr/bin/sandbox-exec"]
                 [(refuses?) #f]
                 [else "sandbox-exec does not hold a program here (one that is in a sandbox itself can start no other)"]))))
  (unbox checked-mac))
;; Whether a program held as a worker is runs, and is refused a file: cat of the system's own file and of one in /etc
(define (refuses?)
  (define (cat file)
    (define-values (exe args) (mac-command (string->path "/bin/cat") (list file) '() '()))
    (define-values (sp out in err) (apply subprocess #f #f #f exe args))
    (close-output-port in)
    (copy-port out (open-output-nowhere)) (copy-port err (open-output-nowhere))
    (close-input-port out) (close-input-port err)
    (subprocess-wait sp)
    (eqv? 0 (subprocess-status sp)))
  (and (cat "/dev/null") (not (cat "/etc/shells"))))

;; The paths are parameters, so no name of a file can be read as a rule. The last rule that fits is the one that counts.
;; The first deny leaves process-info alone (macOS 27), so it has one of its own: it and kern.proc... tell of the person's other programs, with
;; their arguments and environment. trustd looks up certificates, on the network too.
;; system.sb is what Apple's own services start from: the system's libraries and the few services that every program calls.
(define (mac-profile reads writes)
  (define (each count form) (string-append* (for/list ([i (in-range count)]) (string-append (string-replace form "_N" (format "_~a" i)) "\n"))))
  (string-append
   "(version 1)\n(deny default)\n(import \"system.sb\")\n"
   "(deny network*)\n(deny process-fork)\n(deny process-exec*)\n"
   "(allow signal (target self))\n(deny process-info*)\n(allow process-info* (target self))\n(allow sysctl-read)\n(deny sysctl-read (sysctl-name-prefix \"kern.proc\"))\n(deny mach-lookup (global-name-prefix \"com.apple.trustd\"))\n(allow file-read-metadata)\n"
   "(allow file-read* (subpath \"/usr/lib\") (subpath \"/usr/share\") (subpath \"/System/Library\") (subpath \"/Library/Fonts\") (literal \"/\"))\n"
   "(allow process-exec* file-read* file-map-executable (literal (param \"PROGRAM\")))\n"
   (each reads "(allow file-read* file-map-executable (subpath (param \"READ_N\")))")
   (each writes "(allow file-read* file-write* (subpath (param \"WRITE_N\")))")
   ;; a link would lead whoever reads the folder afterwards elsewhere
   (each writes "(deny file-write-create (require-all (subpath (param \"WRITE_N\")) (vnode-type SYMLINK)))")
   (each writes "(deny file-write-setugid (subpath (param \"WRITE_N\")))")))

(define (mac-command exe args read write)
  (define (parameters prefix paths)
    (for*/list ([(p i) (in-indexed paths)] [word (in-list (list "-D" (format "~a_~a=~a" prefix i (path->string p))))]) word))
  (values sandbox-exec
          (append (list "-p" (mac-profile (length read) (length write)) "-D" (string-append "PROGRAM=" (path->string exe)))
                  (parameters "READ" read) (parameters "WRITE" write)
                  (list* (path->string exe) args))))
(define (in-indexed l) (in-parallel l (in-naturals)))
