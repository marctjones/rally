#lang racket/base
;; What native-set.rktd says, as constants: read when a module that uses one is compiled, so a packaged program needs no file.
;; A macro and no variable, so that define-runtime-path's expression, which runs while a program is packaged too, can use it.
;;
;;   (native-set set)   -> "9"       release, version and skia-interface likewise
(require (for-syntax racket/base racket/runtime-path compiler/cm-accomplice))
(provide native-set)

(begin-for-syntax
  (define-runtime-path file "native-set.rktd"))
(define-syntax (native-set stx)
  (define key (cadr (syntax->list stx)))
  (define path (simplify-path file))
  (register-external-file path)
  (define entry (assq (syntax-e key) (call-with-input-file path read)))
  (unless entry (raise-syntax-error #f "native-set.rktd has no such entry" stx key))
  (datum->syntax stx (cadr entry) stx))
