#lang racket/base
;; The parts of Rally whose native library is a package of its own, so that only a program that uses one brings it (rally #737):
;;
;;   rally-web-page   the program that shows a page, for rally/web-page
;;   rally-search     SQLite, for rally/platform/search
;;
;;   (optional-package-command name)   what a person types to install one, of this version of Rally
;;
;; Their folders at the top of the repository hold only an info.rkt with the libraries' addresses. The modules are Rally's own: they load without the package, and
;; say this when the library is wanted.
(require (for-syntax racket/base racket/runtime-path setup/getinfo compiler/cm-accomplice) racket/contract/base)
(provide (contract-out [optional-package-command (-> (or/c "rally-web-page" "rally-search") string?)]) rally-version)

;; As Rally's info.rkt has it, read when this is compiled
(begin-for-syntax
  (define-runtime-path info "../../../info.rkt"))
(define-syntax (version-of-rally stx)
  (define file (simplify-path info))
  (define-values (folder _name _dir?) (split-path file))
  (register-external-file file)
  (datum->syntax stx ((get-info/full folder) 'version)))
(define rally-version (version-of-rally))

(define (optional-package-command name)
  (format "raco pkg install --auto \"https://github.com/marctjones/rally.git?path=~a#v~a\"" name rally-version))
