#lang racket/base
;; rally/startup: for a program that is to open its window sooner. It gives no names. Where it runs before the rest of the program is read, Racket collects
;; less garbage meanwhile (private/base/start-collector.rkt). Racket reads all that a module requires, and all that those require, before any of it runs. But
;; it runs the program's submodule configure-runtime before it reads the program:
;;
;;   (module configure-runtime racket/base
;;     (require rally/startup))
;;
;; and it reads a submodule main only after the module around it has run, which then requires rally/startup and nothing else.
(require (only-in "private/base/start-collector.rkt"))
