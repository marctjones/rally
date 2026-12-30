#lang racket/base
;; What Racket runs before it reads the rest of a program in the language: for rally-language-forms-test.rkt and rally-language-rhombus-test.rkt.
;; In a process of its own, as it changes the collector of the one that it runs in
(require racket/port racket/system compiler/compilation-manager compiler/find-exe)
(provide starts-with-startup?)
;; Whether the submodule configure-runtime of the program in file has Racket's collector work as rally/startup says, and has read nothing of rally's main module
(define (starts-with-startup? file)
  (managed-compile-zo file)   ; compiling a program reads all of Rally, and so running one that is not compiled does
  (define out (open-output-string))
  (define said (open-output-string))
  (unless (parameterize ([current-output-port out] [current-error-port said] [current-input-port (open-input-string "")])
            (system* (find-exe) "-l" "racket/base" "-l" "ffi/unsafe/vm" "-e"
                     (format "~s" `(let ([between (lambda () (if (eq? (system-type 'vm) 'chez-scheme) ((vm-primitive 'collect-trip-bytes)) 0))])
                                     (define usual (between))
                                     (dynamic-require '(submod (file ,(if (path? file) (path->string file) file)) configure-runtime) #f)
                                     (when (module-declared? 'rally #f) (error "all of rally was read"))
                                     (writeln (or (not (eq? (system-type 'vm) 'chez-scheme)) (> (between) usual)))))))
    (error 'starts-with-startup? "~a" (get-output-string said)))
  (read (open-input-string (get-output-string out))))
