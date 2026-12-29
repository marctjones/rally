#lang racket/base
;; Extensions that misbehave, each in the way that its argument says
(require rally/extension-program rally/describe)
(define way (string->symbol (vector-ref (current-command-line-arguments) 0)))
(define (button! s) (show-view! (button/data s #:key 'b #:action 'go)))
(define (forever) (let loop () (loop)))
(case way
  [(silent) (forever)]
  [(crash) (error "it goes at once")]
  [else
   (run-extension
    #:start (lambda ()
              (button! "Ready")
              (case way
                [(files) (show-view! (text/data "Drag me" #:drag (drag-description #:files '("/etc/passwd"))))]
                [(claims) (show-view! (list/data (list (item 1 "A client" #:presents "client 1"))))]
                [(kind) (show-view! '#s(description window #f #hasheq() ()))]
                [(title) (set-commands! (list (extension-command 'a "Delete\u202E" #:for 'client)))]
                [(place) (show-view! (text/data "Elsewhere") 'elsewhere)]
                [(flood) (for ([i (in-naturals)]) (button! (number->string i)))]
                [(memory) (let loop ([all '()]) (loop (cons (make-bytes 10000000 1) all)))]
                [(leave) (exit 0)]
                [(questions) (for ([_ 20]) (thread (lambda () (with-handlers ([exn:fail:refused? (lambda (e) (eprintf "~a\n" (exn:fail:refused-code e)))]) (ask-application "slow")))))]
                [else (void)]))
    #:on-event (lambda (_view _e) (case way [(hang) (forever)] [else (button! "Heard")])))])
(module test racket/base)      ; `raco test` of the folder has nothing to run here
