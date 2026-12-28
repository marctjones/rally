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
;; its default. A file that cannot be read is kept under another name, settings-unread.rktd, before one is written in its
;; place, so that what else it held is not lost (rally #489). Two running copies of a program share the file: each writes only the settings that it changed.
(require racket/contract/base racket/file "signal.rkt" "../base/platform-lib.rkt")
(provide
 (contract-out
  [setting (->* (symbol? any/c) (#:contract flat-contract?) writable-signal?)]
  [keep-settings! (-> app-name? void?)]))

(define-logger rally-settings)

(define kept (make-hasheq))    ; key -> the setting's signal
(define file #f)               ; where they are kept, once keep-settings! said
(define changed (box (hasheq)))  ; key -> the value that is still to be written. Changed by change!, with no lock that a thread killed meanwhile could keep
(define changes (make-semaphore 0))
(define (change! f)
  (define was (unbox changed))
  (unless (box-cas! changed was (f was)) (change! f)))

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
  (define writer (thread write-loop))
  (void (plumber-add-flush! (current-plumber) (lambda (_) (write-now! writer)))))

(define (follow! key s ok? values)
  (when (hash-has-key? values key)
    (define v (hash-ref values key))
    (if (ok? v)
        (signal-set! s v)
        (log-rally-settings-warning "~a: ~s is not a value of ~a" file v key)))
  (void (signal-observe! s (lambda (v)
                             (cond [(and (ok? v) (writable? v))
                                    (change! (lambda (all) (hash-set all key v)))
                                    (semaphore-post changes)]
                                   [else (log-rally-settings-error "~a is not written: ~s is not a value of it" key v)])))))

;; unread: called when there is a file and it cannot be read
(define (read-file [unread void])
  (with-handlers ([exn:fail? (lambda (e) (log-rally-settings-warning "~a cannot be read: ~a" file (exn-message e)) (unread) (hasheq))])
    (define v (if (file-exists? file) (read-kept-value file 16000000) (hasheq)))
    (if (and (hash? v) (immutable? v)) v (error "it is not a table"))))

;; The file that cannot be read goes to a name that is free. When that fails nothing is written over it.
(define (set-aside!)
  (define-values (dir _name _dir?) (split-path file))
  (define to
    (for/first ([n (in-naturals 1)]
                #:do [(define p (build-path dir (if (= n 1) "settings-unread.rktd" (format "settings-unread-~a.rktd" n))))]
                #:unless (or (file-exists? p) (link-exists? p) (directory-exists? p)))
      p))
  (rename-file-or-directory file to)
  (log-rally-settings-warning "what could not be read is kept in ~a" to))

;; One thread writes the file, so that no two do at once. A slider that is dragged changes its setting many times: they are
;; written together. A message to it is a semaphore, posted when what had changed by then is written.
(define (write-loop)
  (define asked (thread-receive-evt))
  (unless (eq? (sync changes asked) asked) (sync/timeout 0.5 asked))
  (write-changed!)
  (let answer () (define done (thread-try-receive)) (when done (semaphore-post done) (answer)))
  (write-loop))
;; Before the program ends. The writer may have been killed, with all of a custodian's threads; then nobody else writes.
(define (write-now! writer)
  (unless (hash-empty? (unbox changed))
    (define done (make-semaphore 0))
    (when (thread-send writer done #f) (sync/timeout 10 done (thread-dead-evt writer)))
    (when (thread-dead? writer) (write-changed!))))
(define (write-changed!)
  (define now (unbox changed))
  (unless (hash-empty? now)
    (with-handlers ([exn:fail? (lambda (e) (log-rally-settings-error "~a is not written: ~a" file (exn-message e)))])
      (define all (for/fold ([all (read-file set-aside!)]) ([(key v) (in-hash now)]) (hash-set all key v)))
      (void (ensure-directory! (let-values ([(dir _name _dir?) (split-path file)]) dir)))
      (write-whole-file! file (lambda (out) (write all out) (newline out)))
      ;; what changed again meanwhile is still to be written
      (change! (lambda (all) (for/fold ([all all]) ([(key v) (in-hash now)]) (if (equal? (hash-ref all key #f) v) (hash-remove all key) all)))))))
