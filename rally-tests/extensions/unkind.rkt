#lang racket/base
;; Extensions that misbehave, each in the way that its argument says
(require rally/extension-program rally/describe)
(define way (string->symbol (vector-ref (current-command-line-arguments) 0)))
(define (button! s) (show-view! (button/data s #:key 'b #:action 'go)))
(define (forever) (let loop () (loop)))
(define (question!) (with-handlers ([exn:fail:refused? (lambda (e) (eprintf "~a\n" (exn:fail:refused-code e)) (sleep 0.2))]) (ask-application "question")))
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
                [(untagged) (show-view! (text/data "Drag me" #:drag (drag-description #:text "a" #:value 3)))]
                [(parts) (show-view! (apply column/data (for/list ([i 1200]) (text/data "part"))))]
                [(letters) (show-view! (text/data (make-string 60000 #\a)))]
                [(rows) (show-view! (list/data (list (item 1 "Mine" #:presents #f)) #:drag-row (row-drag-description 'client) #:key 'rows #:drop-row (drop-description 'dropped '((value client)))))]
                [(errors) (let ([b (make-bytes 65536 65)]) (let loop () (write-bytes b (current-error-port)) (loop)))]
                [(torn) (for ([part '("a line " "in three " "parts\n")]) (write-string part (current-error-port)) (sleep 0.2))]
                [(nag) (thread (lambda () (let loop () (question!) (loop))))]
                [(kind) (show-view! '#s(description window #f #hasheq() ()))]
                [(title) (set-commands! (list (extension-command 'a "Delete\u202E" #:for 'client)))]
                [(place) (show-view! (text/data "Elsewhere") 'elsewhere)]
                [(flood) (for ([i (in-naturals)]) (button! (number->string i)))]
                [(memory) (let loop ([all '()]) (loop (cons (make-bytes 10000000 1) all)))]
                [(leave) (exit 0)]
                [(questions) (for ([_ 20]) (thread (lambda () (with-handlers ([exn:fail:refused? (lambda (e) (eprintf "~a\n" (exn:fail:refused-code e)))]) (ask-application "slow")))))]
                [else (void)]))
    #:on-event (lambda (_view _e) (case way [(hang) (forever)] [(rows) (eprintf "~s\n" (view-event-value _e))] [else (button! "Heard")])))])
(module test racket/base)      ; `raco test` of the folder has nothing to run here
