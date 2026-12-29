#lang racket/base
;; How a module in the notation is read: as Rhombus's own are, in the language of main.rhm
(module reader syntax/module-reader
  #:language '(lib "rally/rhombus/main.rhm")
  #:read (lambda (in) (list (syntax->datum (parse-all in))))
  #:read-syntax (lambda (src in) (list (parse-all in #:source src)))
  #:info get-info-proc
  #:whole-body-readers? #t
  (require shrubbery/parse (only-in (submod rhombus reader) get-info-proc)))
