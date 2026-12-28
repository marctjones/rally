#lang racket/base
;; One running copy of a program (rally #344): the first start of an application holds the lock on a file in the application's
;; data folder, and a later start hands what it was given to that copy and ends. The system lets go of the lock however a
;; process ends, so no stale one is in the way.
;;
;; What is handed over is a file in the folder Inbox, which the running copy watches, reads and deletes. That it is gone says that
;; it arrived. So there is no port to listen on, and who may write there is the file system's affair.
;;
;;   (claim-copy! id message) -> a claim, or #f once what the thunk message gives, data that `write` writes, was handed to the
;;       running copy; it is called only where one runs
;;   (receive-messages! c proc)    from now on (proc message) on a thread of its own, also for those that wait already
;;   (release-copy! c)
(require racket/contract/base racket/file racket/path "platform-lib.rkt")
(provide
 (contract-out
  [claim-copy! (-> app-name? (-> any/c) (or/c #f claim?))]
  [claim? (-> any/c boolean?)]
  [receive-messages! (-> claim? (-> any/c any) void?)]
  [release-copy! (-> claim? void?)]))

(struct claim (inbox lock [receiver #:mutable]))

(define patience 10)   ; seconds that a running copy has to take a message, busy as it may be

(define (claim-copy! id message)
  (define dir (ensure-directory! (build-path (app-dirs-data (app-paths id)) "Running")))
  (define inbox (ensure-directory! (build-path dir "Inbox")))
  (define (try)
    (define lock (open-output-file (build-path dir "lock") #:exists 'append))
    (cond [(port-try-file-lock? lock 'exclusive) (claim inbox lock #f)]
          [else (close-output-port lock) #f]))
  (or (try)
      (let ([file (send! inbox (message))])
        (define until (+ (current-inexact-milliseconds) (* 1000 patience)))
        ;; the running copy may end before it looks: then this start is the first
        (let loop ()
          (cond [(not (file-exists? file)) #f]
                [(try) => (lambda (c) (delete-file* file) c)]
                [(> (current-inexact-milliseconds) until) (delete-file* file) #f]
                [else (sleep 0.02) (loop)])))))

(define (delete-file* f) (with-handlers ([exn:fail:filesystem? void]) (delete-file f)))

;; Written under another name first, so that nobody reads half of it.
(define (send! inbox message)
  (define part (make-temporary-file "~a.part" #:base-dir inbox))
  (call-with-output-file part #:exists 'truncate (lambda (out) (write message out)))
  (define file (path-replace-extension part #".message"))
  (rename-file-or-directory part file)
  file)

(define (receive-messages! c proc)
  (define inbox (claim-inbox c))
  (define (take!)
    (for ([f (in-list (directory-list inbox #:build? #t))] #:when (path-has-extension? f #".message"))
      (define message (with-handlers ([exn:fail? (lambda (_) #f)]) (box (read-kept-value f 1000000))))
      (delete-file* f)
      (when message (proc (unbox message)))))
  (set-claim-receiver! c
    (thread (lambda ()
              (let loop ()
                ;; before looking, so that what comes meanwhile is a change
                (define change (filesystem-change-evt inbox (lambda () #f)))
                (take!)
                (sync (or change (alarm-evt (+ (current-inexact-milliseconds) 1000))))
                (when change (filesystem-change-evt-cancel change))
                (loop)))))
  (void))

(define (release-copy! c)
  (when (claim-receiver c) (kill-thread (claim-receiver c)))
  (close-output-port (claim-lock c)))
