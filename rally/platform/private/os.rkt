#lang racket/base
;; The OS a backend is chosen for, once. 'unix covers Linux and the BSDs: the freedesktop.org
;; conventions (XDG directories, the trash spec, D-Bus file managers).
(require racket/contract/base)
(provide (contract-out [platform-os (-> (or/c 'macos 'windows 'unix))]))

(define os
  (case (system-type 'os*)
    [(macosx) 'macos]
    [(windows) 'windows]
    [else 'unix]))

(define (platform-os) os)
