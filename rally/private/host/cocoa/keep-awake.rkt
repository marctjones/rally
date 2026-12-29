#lang racket/base
;; Keeping the display on or the Mac awake (layer 3; rally #494): an activity of NSProcessInfo's, which `pmset -g assertions` lists
;; with its reason.
;;
;;   cocoa-keeper    the service the backend lists (tree/keep-awake.rkt)
(require ffi/unsafe "ffi.rkt" "../../tree/keep-awake.rkt")
(provide cocoa-keeper)

(import-class NSProcessInfo)
(define NSActivityIdleSystemSleepDisabled (expt 2 20))
(define NSActivityIdleDisplaySleepDisabled (expt 2 40))

(define (hold! reason display?)
  (with-autorelease
    (define activity
      (tell (tell NSProcessInfo processInfo)
            beginActivityWithOptions: #:type _uint64 (bitwise-ior NSActivityIdleSystemSleepDisabled (if display? NSActivityIdleDisplaySleepDisabled 0))
            reason: #:type _NSString reason))
    (retain activity)
    (lambda ()
      (tellv (tell NSProcessInfo processInfo) endActivity: activity)
      (release activity))))

(define cocoa-keeper (make-keeper hold!))
