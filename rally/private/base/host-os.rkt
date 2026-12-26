#lang racket/base
;; Which system Rally is drawing and typing for (layer 0). Asking the machine is a question about the process;
;; the look, the keys and a drawn menu bar ask this, and the host sets it from its capabilities when it starts
;; (host/native/backend.rkt, windows/window.rkt). A test host may stand in for another system.
;;
;;   host-os/c                         'macos, 'windows or 'linux
;;   (machine-host-os)                 this process's system, as host-os/c
;;   (current-host-os)                 the system the look is for; a parameter
;;   (host-os->key-os os)              'macosx, 'windows or 'unix, as tree/keys.rkt counts them
(require racket/contract/base)
(provide host-os/c
         (contract-out
          [machine-host-os (-> host-os/c)]
          [current-host-os (parameter/c host-os/c)]
          [host-os->key-os (-> host-os/c (or/c 'macosx 'windows 'unix))]))

(define host-os/c (or/c 'macos 'windows 'linux))
(define (machine-host-os)
  (case (system-type 'os) [(macosx) 'macos] [(windows) 'windows] [else 'linux]))
(define current-host-os (make-parameter (machine-host-os)))
(define (host-os->key-os os)
  (case os [(macos) 'macosx] [(windows) 'windows] [else 'unix]))
