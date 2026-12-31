#lang racket/base
;; Runs the trial's program and stays: what it raises goes to the log, and never out of Racket (main.c).
(define (report e) ((error-display-handler) (if (exn? e) (exn-message e) (format "raised: ~s" e)) e))
(with-handlers ([void report]) (dynamic-require 'rally-trial/trial #f))
(printf "trial: the program is over\n")
(sync never-evt)
