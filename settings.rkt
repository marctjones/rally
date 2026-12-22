#lang racket/base
;; Settings (layer 1; rally #347): signals that are kept on disk, for what a person chooses once and finds again.
;;
;;   (define font-size (setting 'font-size 14 #:contract (integer-in 6 72)))
;;   (keep-settings! "Notes")
;;
;;   (setting key default #:contract c)   a writable signal, like any other. What it holds is written with `write`, so it
;;                             is data: numbers, strings, symbols, lists, hashes. One key is one signal, so a module
;;                             that is loaded again (reload.rkt) finds the one it had
;;   (keep-settings! name)     from now on every setting, made before or after, is kept in settings.rktd in the program's
;;                             configuration folder: it takes the value kept there, and each change is written half a
;;                             second later, or when the program ends. Until this is called nothing is read or written,
;;                             so a module that defines settings has no effect on a test that requires it
;;
;; What is in the file and not right, because the contract says so or it cannot be read, is left out: the setting keeps
;; its default. Two running copies of a program share the file: each writes only the settings that it changed.
(require racket/contract/base racket/file "signal.rkt" "platform-lib.rkt")
(provide
 (contract-out
  [setting (->* (symbol? any/c) (#:contract flat-contract?) writable-signal?)]
  [keep-settings! (-> app-name? void?)]))

(define-logger rally-settings)

(define kept (make-hasheq))    ; key -> the setting's signal
(define file #f)               ; where they are kept, once keep-settings! said
(define changed (hasheq))      ; key -> the value that is still to be written
(define lock (make-semaphore 1))
(define changes (make-semaphore 0))

(define (setting key default #:contract [c any/c])
  (define ok? (flat-contract-predicate c))
  (unless (and (ok? default) (writable? default))
    (raise-arguments-error 'setting "the default is not a value of the setting" "key" key "default" default "contract" c))
  (cond
    [(hash-ref kept key #f) => car]
    [else
     (define s (signal default #:name key))
     (hash-set! kept key (cons s ok?))
     (when file (follow! key s ok? (read-file)))
     s]))

;; Whether v comes back from a file as it was.
(define (writable? v)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define-values (in out) (make-pipe))
    (write v out)
    (close-output-port out)
    (equal? (read in) v)))

(define (keep-settings! name)
  (when file (raise-arguments-error 'keep-settings! "the settings are kept already" "file" file))
  (set! file (build-path (app-dirs-config (app-paths name)) "settings.rktd"))
  (define values (read-file))
  (with-transaction
    (for ([(key s) (in-hash kept)]) (follow! key (car s) (cdr s) values)))
  (void (plumber-add-flush! (current-plumber) (lambda (_) (write-changed!))))
  (void (thread write-loop)))

(define (follow! key s ok? values)
  (when (hash-has-key? values key)
    (define v (hash-ref values key))
    (if (ok? v)
        (signal-set! s v)
        (log-rally-settings-warning "~a: ~s is not a value of ~a" file v key)))
  (void (signal-observe! s (lambda (v)
                             (cond [(and (ok? v) (writable? v))
                                    (call-with-semaphore lock (lambda () (set! changed (hash-set changed key v))))
                                    (semaphore-post changes)]
                                   [else (log-rally-settings-error "~a is not written: ~s is not a value of it" key v)])))))

(define (read-file)
  (with-handlers ([exn:fail? (lambda (e) (log-rally-settings-warning "~a cannot be read: ~a" file (exn-message e)) (hasheq))])
    (define v (if (file-exists? file) (file->value file) (hasheq)))
    (if (and (hash? v) (immutable? v)) v (error "it is not a table"))))

;; A slider that is dragged changes its setting many times: they are written together.
(define (write-loop)
  (semaphore-wait changes)
  (sleep 0.5)
  (write-changed!)
  (write-loop))
(define (write-changed!)
  (call-with-semaphore lock
    (lambda ()
      (unless (hash-empty? changed)
        (with-handlers ([exn:fail? (lambda (e) (log-rally-settings-error "~a is not written: ~a" file (exn-message e)))])
          (define all (for/fold ([all (read-file)]) ([(key v) (in-hash changed)]) (hash-set all key v)))
          (void (ensure-directory! (let-values ([(dir _name _dir?) (split-path file)]) dir)))
          (call-with-atomic-output-file file (lambda (out _) (write all out) (newline out)))
          (set! changed (hasheq)))))))
