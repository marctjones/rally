#lang racket/base
;; What stands in for the person at the headless host's dialogs (test-backend.rkt), apart from it: windows/window.rkt gives these to
;; tests and loads the backend only for a program that runs headless (rally #464).
;;   current-file-choice     (mode title directory name filters multiple?) -> paths or #f; default: dismissed
;;   current-choice-answer   (message buttons) -> the index of a button or #f; default: dismissed. Or 'waiting: nobody answers, and the alert stays
;;                           until the program takes it away
(provide current-file-choice current-choice-answer)
(define current-file-choice (make-parameter (lambda (mode title dir name filters multiple?) #f)))
(define current-choice-answer (make-parameter (lambda (message buttons) #f)))
