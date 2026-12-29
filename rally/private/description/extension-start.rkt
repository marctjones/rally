#lang racket/base
;; The program that windows/extension.rkt starts in the sandbox for an extension (rally #503). Its arguments: the folders of rally and
;; rally-text, which the extension requires by those names whatever is installed; the extension's module; and what is the extension's own.
;;
;; It requires the module, and then its submodule main when it has one, as racket does with a file. An extension stays in one of them for as
;; long as it lives, so they are not loaded with the lock of base/late.rkt held.
(require "extension-program.rkt")      ; before the extension, since it takes the ports that are the wire
(module+ main
  (define-values (rally rally-text file) (apply values (for/list ([_ 3] [a (in-vector (current-command-line-arguments))]) (string->path a))))
  (define own (for/vector ([a (in-vector (current-command-line-arguments) 3)]) a))
  (parameterize ([current-library-collection-links (list (hash 'rally (list rally) 'rally-text (list rally-text)) #f)]
                 [current-command-line-arguments own]
                 [current-output-port (current-error-port)])
    (dynamic-require file #f)
    (define main `(submod ,file main))
    (when (module-declared? main #t) (dynamic-require main #f))))
