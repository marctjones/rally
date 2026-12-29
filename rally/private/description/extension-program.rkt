#lang racket/base
;; The side of an extension (layer 4; docs/DESIGN.md section 9, rally #503; public as rally/extension-program): what a program that an
;; application started with rally/extensions, in the system's sandbox, shows and asks with. It loads nothing that draws.
;;
;;   #lang racket/base
;;   (require rally/extension-program rally/describe)
;;   (define n 0)
;;   (define (show!) (show-view! (button/data (format "Pressed ~a times" n) #:action 'press)))
;;   (run-extension #:start show!
;;                  #:on-event (lambda (view e) (set! n (add1 n)) (show!)))
;;
;;   (run-extension #:start #:on-event #:on-command)   says that the extension is there, and hears the application until it ends. The
;;                                      procedures are called one after the other on the thread that called this
;;   (show-view! description [name])    what the view of that name shows from now on
;;   (set-commands! commands)           what the person can choose for a linked thing; (extension-command id title #:for kind)
;;   (ask-application name input)       one of the application's requests; waits for the answer. An exn:fail:refused when there is none
;;   (extension-requests)               the names of those that the application lets it use
;;   (extension-views)                  the names of the views that the application has a place for
;;
;; Racket's output port writes to the application's log here, since the program's own is the wire.
(require racket/contract/base "extension-wire.rkt" (only-in "../tree/view-values.rkt" view-event? description?) (only-in "../drawing/icon.rkt" icon-name?))
(provide
 (contract-out
  [run-extension (->* () (#:start (-> any) #:on-event (-> symbol? view-event? any) #:on-command (-> symbol? any/c any)) void?)]
  [show-view! (->* (description?) (symbol?) void?)]
  [extension-command (->* (symbol? string? #:for symbol?) (#:icon (or/c #f icon-name?)) extension-command?)]
  [extension-command? (-> any/c boolean?)]
  [set-commands! (-> (listof extension-command?) void?)]
  [ask-application (->* (string?) ((and/c hash? immutable?)) any/c)]
  [struct (exn:fail:refused exn:fail) ([message string?] [continuation-marks continuation-mark-set?] [code string?])]
  [extension-requests (-> (listof string?))]
  [extension-views (-> (listof symbol?))]))

(struct extension-command (id title kind icon) #:constructor-name make-command #:omit-define-syntaxes)
(define (extension-command id title #:for kind #:icon [icon #f]) (make-command id title kind icon))
(struct exn:fail:refused exn:fail (code))

(define from (current-input-port))
(define to (current-output-port))
(define writing (make-semaphore 1))
(define (tell! v)
  (define m (value->message v))
  (call-with-semaphore writing (lambda () (void (write-bytes m to)) (flush-output to))))

(define requests '())
(define views '(main))
(define (extension-requests) requests)
(define (extension-views) views)
(define (show-view! d [name 'main]) (tell! (list 'view name d)))
(define (set-commands! cs)
  (tell! (list 'commands (for/list ([c (in-list cs)]) (list (extension-command-id c) (extension-command-title c) (extension-command-kind c) (extension-command-icon c))))))

;; ---- requests -----------------------------------------------------------------------------------------

(define waiting (make-hasheqv))        ; number -> the channel of whoever asked
(define next 0)
(define lock (make-semaphore 1))
(define (ask-application name [input (hasheq)])
  (define said (make-channel))
  (define id (call-with-semaphore lock (lambda () (set! next (add1 next)) (hash-set! waiting next said) next)))
  (tell! (list 'request id name input))
  (define answer (channel-get said))
  (if (hash-ref answer 'ok #f)
      (hash-ref answer 'result (void))
      (let ([e (hash-ref answer 'error (hasheq))])
        (raise (exn:fail:refused (format "ask-application: ~a: ~a" name (hash-ref e 'message "refused")) (current-continuation-marks) (hash-ref e 'code "failed"))))))
(define (answered! id answer)
  (define said (call-with-semaphore lock (lambda () (begin0 (hash-ref waiting id #f) (hash-remove! waiting id)))))
  (when said (thread (lambda () (channel-put said answer)))))

;; ---- hearing the application ----------------------------------------------------------------------------

;; The handlers run on the caller's thread and another reads, so that a handler can ask and wait for its answer.
(define (run-extension #:start [start void] #:on-event [on-event void] #:on-command [on-command void])
  (parameterize ([current-output-port (current-error-port)])
    (define main (current-thread))
    (define welcome (read-value from))
    (when (eof-object? welcome) (exit 0))
    (set! views (cadr welcome))
    (set! requests (caddr welcome))
    (tell! (list 'hello wire-version))
    (void (thread (lambda ()
                    (let loop ()
                      (define m (read-value from))
                      (cond
                        [(eof-object? m) (exit 0)]            ; the application is gone
                        [(eq? (car m) 'answer) (answered! (cadr m) (caddr m)) (loop)]
                        [else (thread-send main m) (loop)])))))
    ;; one that fails is told to the log, and the next is heard
    (define (call f . args) (with-handlers ([exn:fail? (lambda (e) ((error-display-handler) (exn-message e) e))]) (apply f args)))
    (call start)
    (let loop ()
      (define m (thread-receive))
      (case (car m)
        [(event) (call on-event (caddr m) (cadddr m)) (tell! (list 'done (cadr m))) (loop)]
        [(command) (call on-command (caddr m) (cadddr m)) (tell! (list 'done (cadr m))) (loop)]
        [else (void)]))))                                     ; to end
