#lang info
;; Nothing but a way on: rally/platform was a package of its own up to 0.13, installed from this folder, and is part of the package
;; rally since (#455). Who has the old one updates it to this, which holds no module and brings rally.
(define collection 'multi)
(define version "0.41.1")
;; The version, or raco takes an older rally that is there for enough, and rally/platform is gone. The tag, so that it is one that has it.
(define deps '("base" ("https://github.com/marctjones/rally.git#v0.41.1" #:version "0.41.1")))
(define pkg-desc "Moved into the package rally")
(define pkg-authors '("marctjones"))
(define license 'MIT)
