#lang info
;; rally-platform (rally #46): the non-GUI platform services, collection rally/platform. One
;; contracted interface per service, a backend per OS chosen once at start-up, and a test backend.
;; It needs only Racket's base libraries and the FFI, so a program without a GUI can install and use it alone.
(define collection 'multi)
(define version "0.7.1")   ; beta, as Rally is
(define deps '("base" "unix-socket-lib"))
(define build-deps '("rackunit-lib" "scribble-lib" "racket-doc"))
(define pkg-desc "Rally's platform services without a GUI: files, watching, search, processes, paths, credentials, spelling, number and date formats, news of updates")
(define pkg-authors '("marctjones"))
(define license 'MIT)
