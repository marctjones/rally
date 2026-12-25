#lang racket/base
;; Workers in the system's sandbox (rally/platform/processes, #414), for Rally's own modules, as platform-lib.rkt is for the other
;; services. Apart from those, since few programs start one.
(require "../../platform/processes.rkt")
(provide launch-sandboxed-worker sandbox-problem worker-stdin worker-stdout worker-stderr worker-kill! worker-subprocess)
