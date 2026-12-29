#lang racket/base
;; The system's dialogs: file choosers and alerts.
(require "../../../tree/action.rkt" "../backend.rkt" "work.rkt" "window.rkt")
(provide answer! native-window-choose-file! native-window-ask-choice!)

;; token -> on-done, for the dialogs that are open, each to run in the settings of who asked
(define choosers (make-hasheq))
(define (await-answer! token on-done)
  (define settings (settings-now))
  (hash-set! choosers token (lambda (v) (in-settings settings (lambda () (perform on-done v))))))
(define (answer! token v)
  (define k (hash-ref choosers token (lambda () void)))      ; one that was taken away has none
  (hash-remove! choosers token)
  (k v))
(define (dialog-owner w)
  ;; it may have closed since the thread that asks looked
  (when (and (native-window? w) (native-window-closed? w)) (raise-arguments-error 'dialog "the window is closed" "window" w))
  (cond [(native-window? w) (values (native-window-backend w) (native-window-handle w))]
        [else (ensure-started! w) (values w #f)]))
(define (native-window-choose-file! w mode on-done #:title [title #f] #:directory [dir #f] #:name [name #f]
                                    #:filters [filters '()] #:multiple? [multiple? #f] #:add-ending? [add-ending? #t])
  (define token (gensym 'choose))
  (define-values (b handle) (dialog-owner w))
  (await-answer! token on-done)
  ((backend-choose-file! b) handle mode title (and dir (path->string (path->complete-path dir))) name filters
                            (and multiple? (eq? mode 'open)) add-ending? token)
  (void))

;; -> a thunk that takes the alert away, if nobody has answered yet: on-done then gets #f, at once
(define (native-window-ask-choice! w message buttons on-done #:title [title #f] #:detail [detail #f]
                                   #:default [default #f])
  (unless (<= 1 (length buttons) 3)
    (raise-argument-error 'native-window-ask-choice! "a list of 1 to 3 button labels" buttons))
  (define token (gensym 'ask))
  (define-values (b handle) (dialog-owner w))
  (await-answer! token on-done)
  (define close! ((backend-ask-choice! b) handle message detail buttons (and default (< default (length buttons)) default) title token))
  (lambda ()
    (when (hash-has-key? choosers token)
      (close!)
      (answer! token #f))))
