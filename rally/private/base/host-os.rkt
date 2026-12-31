#lang racket/base
;; Which system Rally is drawing and typing for (layer 0). Asking the machine is a question about the process;
;; the look, the keys and a drawn menu bar ask this, and the host sets it from its capabilities when it starts
;; (host/native/backend.rkt, windows/window.rkt). A test host may stand in for another system.
;;
;;   host-os/c                         'macos, 'windows, 'linux, or for trials 'ios and 'android
;;   (machine-host-os)                 this process's system, as host-os/c
;;   (phone-os? os)                    whether that is a phone's or a tablet's
;;   (current-host-os)                 the system the look is for; a parameter
;;   (host-os->key-os os)              'macosx, 'windows or 'unix, as tree/keys.rkt counts them
(require "contract.rkt")
(provide host-os/c
         (contract-out
          [phone-os? (-> host-os/c boolean?)]
          [machine-host-os (-> host-os/c)]
          [current-host-os (parameter/c host-os/c)]
          [host-os->key-os (-> host-os/c (or/c 'macosx 'windows 'unix))]))

(define host-os/c (or/c 'macos 'windows 'linux 'ios 'android))
(define (machine-host-os)
  (case (system-type 'os*) [(macosx) 'macos] [(windows) 'windows] [(ios) 'ios] [(android) 'android] [else 'linux]))
(define (phone-os? os) (and (memq os '(ios android)) #t))
(define current-host-os (make-parameter (machine-host-os)))
(define (host-os->key-os os)
  (case os [(macos ios) 'macosx] [(windows) 'windows] [else 'unix]))
