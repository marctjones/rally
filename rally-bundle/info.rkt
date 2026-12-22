#lang info
;; rally-bundle (#349): a command beside Rally that makes an application people can install. Nothing in Rally requires
;; it, so a program that does not use it pays nothing.
(define collection "rally-bundle")
(define version "0.7.1")   ; beta, as Rally is
(define deps '("base"))
(define raco-commands
  '(("rally-bundle" (submod rally/rally-bundle/command run) "make an application people can install" #f)))
