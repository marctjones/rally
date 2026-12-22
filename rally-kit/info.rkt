#lang info
;; rally-kit (#362): controls made of Rally's parts, from its public names only. Until the repository splits into packages
;; (#1) it is part of the rally package and loads Rally by path, so a process has one copy of it.
(define collection "rally-kit")
(define version "0.6.1")   ; beta, as Rally is
(define deps '("base"))
(define build-deps '("scribble-lib" "racket-doc"))
(define scribblings '(("scribblings/rally-kit.scrbl" (multi-page) ("GUI Libraries"))))
(define pkg-desc "Controls made of Rally's parts: a command palette, badges, cards, avatars and more")
(define pkg-authors '("marctjones"))
(define license 'MIT)
