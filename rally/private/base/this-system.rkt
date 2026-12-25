#lang racket/base
;; Which system's conventions hold (layer 0): the one place that asks, for the theme, the keys, the menu bar and the text (rally #471).
;;
;;   (current-system)   'macos, 'windows or 'linux, which stands for every other Unix. A parameter, whose value is the system that this
;;                      runs on, so that a test can have the look and the keys of another
;;
;; It is of conventions only. What loads a library or calls the system asks (system-type) what this machine is.
;; Its values are checked by a guard and not by a contract on the export: keys.rkt derives a parameter from it, and Racket derives none
;; from a parameter in a contract.
(require racket/contract/base)
(define system/c (or/c 'macos 'windows 'linux))
(provide current-system (contract-out [system/c flat-contract?]))
(define current-system
  (make-parameter (case (system-type 'os) [(macosx) 'macos] [(windows) 'windows] [else 'linux])
                  (lambda (v) (if (system/c v) v (raise-argument-error 'current-system "(or/c 'macos 'windows 'linux)" v)))
                  'current-system))
