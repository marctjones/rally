#lang racket/base
;; The extension on the gallery's page of extensions (rally #503). The page starts it in the system's sandbox, in a program of its own. It
;; loads nothing that draws: it describes what is to be seen, and asks the page for what it needs.
(require rally/extension-program rally/describe)

(define letter "Choose “Draft a letter” in a client's menu.")
(define client #f)
(define said "")
(define (show!)
  (show-view!
   (column/data #:gap 8
                (text/data letter #:key 'letter #:wrap? #t)
                (row/data #:gap 8
                          (button/data "Put It in the Notes" #:key 'offer #:action 'offer #:enabled? (and client #t))
                          (button/data "Read My Files" #:key 'pry #:action 'pry)
                          (button/data "Never Come Back" #:key 'hang #:action 'hang))
                (text/data said #:key 'said #:wrap? #t #:live 'polite))))

(define (heard _view e)
  (case (view-event-id e)
    [(offer) (set! said (ask-application "add_note" (hasheq 'text letter)))]
    [(pry) (set! said (with-handlers ([exn:fail? (lambda (_) "The system refused it.")]) (format "There are ~a." (length (directory-list (find-system-path 'home-dir))))))]
    [(hang) (let loop () (loop))])
  (show!))
(define (draft! _command name)
  (set! client name)
  (set! letter (format "Dear ~a, thank you for your visit." name))
  (show!))

(run-extension #:start (lambda ()
                         (set-commands! (list (extension-command 'draft "Draft a letter" #:for 'client #:icon 'mail)))
                         (show!))
               #:on-event heard #:on-command draft!)
