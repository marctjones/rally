#lang info
;; rally-bundle (#349): commands beside Rally. One makes an application people can install, one the folder of a new program. Nothing in Rally requires
;; it, so a program that does not use it pays nothing.
(define raco-commands
  '(("rally-bundle" (submod rally-bundle/command run) "make an application people can install" #f)
    ("rally-new" (submod rally-bundle/new run) "make the folder of a new Rally program" #f)))
