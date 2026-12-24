#lang info
;; Nothing but a way on: rally/platform was a package of its own up to 0.13, installed from this folder, and is part of the package
;; rally since (#455). Who has the old one updates it to this, which holds no module and brings rally.
(define collection 'multi)
(define version "0.14")
(define deps '("base" "https://github.com/marctjones/rally.git"))
(define pkg-desc "Moved into the package rally")
(define pkg-authors '("marctjones"))
(define license 'MIT)
