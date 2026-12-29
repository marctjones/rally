#lang racket/base
;; A native file that cargo or a tool of Rally's builds inside Rally's own folder, for the module that loads or starts it.
;;
;;   (define-built-file id path)   id: its complete path, or #f. path, from the folder of the module: an expression that needs racket/base alone
;;
;; raco exe and raco distribute carry the file (or folder) when it is there while they package, and fail on one that isn't, so it is
;; listed then only when it is. A program that runs always lists it, for the name is what finds the copy that was carried. When none was,
;; Racket answers the place where the file would be on the machine the program was made on. That says nothing on another machine, so id is #f
;; then. raco exe without raco distribute refers to the very same place, so a program made with it alone uses an installed file.
(require (for-syntax racket/base) racket/runtime-path)
(provide define-built-file)

(define-syntax (define-built-file stx)
  ;; define-runtime-path starts from the folder of the module that its own form is from, so the forms are made to be from the one with stx
  (define (from-there form) (datum->syntax stx (syntax-e form) stx))
  (syntax-case stx ()
    [(_ id path)
     #`(begin
         #,(from-there
            #'(define-runtime-path-list found #:runtime?-id running?
                (let ([file path])
                  (define here (variable-reference->module-source (#%variable-reference)))   ; a symbol while the module is compiled, when nothing is packaged
                  (define (there?)
                    (and (path? here)
                         (let*-values ([(folder name dir?) (split-path here)] [(p) (build-path folder file)]) (or (file-exists? p) (directory-exists? p)))))
                  (if (or running? (there?)) (list file) '()))))
         ;; never carried, so always the place in Rally's sources
         #,(from-there
            #'(define-runtime-path-list in-sources #:runtime?-id running?
                (if running? (list (string-append path "-in-sources")) '())))
         (define id (own-file (car found) (car in-sources) (variable-reference->module-source (#%variable-reference)))))]))

;; A module that came from a file has a path as its source; one that raco exe packed has a symbol.
(define (own-file found in-sources source)
  (and (or (path? source) (not (equal? (string-append (path->string found) "-in-sources") (path->string in-sources))))
       found))
