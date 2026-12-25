#lang racket/base
;; Makes rally/door-mcp a program for people who have no Racket (rally #441): tools for a model over the door of an application that they use.
;;
;;   racket rally-tools/door-mcp-program.rkt [--dest DIR]     DIR/rally-door-mcp-<system>/, the program and what it needs, and the same
;;                                                            as a .zip on Windows and a .tgz elsewhere. DIR is `programs` unless given
;;
;; For this computer's own system only: .github/workflows/programs.yml makes the others. The program connects to a door; it does not start a
;; program that is being written, which needs Racket.
(require racket/contract/base racket/file racket/path racket/runtime-path file/tar file/zip compiler/embed compiler/distribute)
(provide (contract-out [make-door-mcp-program! (-> path-string? (values path? path?))]))
(define-runtime-path server "../rally/door-mcp.rkt")
(define-runtime-path licence "../LICENSE")

;; -> the folder's program and the archive
(define (make-door-mcp-program! dest)
  (define windows? (eq? (system-type 'os) 'windows))
  (define name (format "rally-door-mcp-~a" (path->string (system-library-subpath #f))))
  (define label (regexp-replace* #rx"[^A-Za-z0-9_-]" name "-"))
  (define file (if windows? "rally-door-mcp.exe" "rally-door-mcp"))
  (define into (path->complete-path dest))
  (define folder (build-path into label))
  (define work (make-temporary-file "rally-program-~a" 'directory))
  (delete-directory/files folder #:must-exist? #f)
  (make-directory* folder)
  (define built (build-path work file))
  (create-embedding-executable
   built
   #:modules `((#%mzc: (file ,(path->string (simplify-path server))) (main configure-runtime)))
   #:configure-via-first-module? #t
   #:literal-expression (parameterize ([current-namespace (make-base-namespace)]) (compile '(dynamic-require ''#%mzc:door-mcp\(main\) #f)))
   #:cmdline '("-U" "--"))
  (assemble-distribution folder (list built))
  (copy-file licence (build-path folder "LICENSE"))
  (delete-directory/files work)
  (define archive (build-path into (string-append label (if windows? ".zip" ".tgz"))))
  (when (file-exists? archive) (delete-file archive))
  (parameterize ([current-directory into]) (if windows? (zip archive label) (tar-gzip archive label)))
  (values (if windows? (build-path folder file) (build-path folder "bin" file)) archive))

(module+ main
  (require racket/cmdline)
  (define dest "programs")
  (command-line #:program "door-mcp-program" #:once-each ["--dest" dir "Where to put it" (set! dest dir)])
  (define-values (program archive) (make-door-mcp-program! dest))
  (printf "~a\n~a, ~a bytes\n" program archive (file-size archive)))
