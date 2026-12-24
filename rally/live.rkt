#lang racket/base
;; Runs an application while it is being written (layer 9; reload.rkt, rally #151):
;;
;;   racket -l- rally/live app.rkt argument ...
;;
;; as `racket app.rkt argument ...` does, its main submodule included, and at each save of a file under app.rkt's directory
;; (or those given with --under) loads what changed and brings the windows up to date. What it did, and what is wrong
;; with code that does not load, goes to the error port. Mod-Alt-I opens the inspector for a window (inspector.rkt).
(require racket/contract/base racket/lazy-require racket/list racket/path racket/string "private/runtime/reload.rkt" "private/windows/window.rkt" "private/entry/inspector.rkt")
(lazy-require ["private/tree/live-loader.rkt" (live-loader live-files)])      ; not at every start, as in reload.rkt
(provide (contract-out [run-live (->* (path-string?) (#:under (listof path-string?) #:arguments (listof string?)) any)]))

(define (run-live path #:under [dirs (list (directory-of path))] #:arguments [arguments '()])
  (define file (simplify-path (path->complete-path path)))
  (current-live-redefinition? #t)
  (inspect-on-key!)
  (current-command-line-arguments (list->vector arguments))
  (current-load/use-compiled (live-loader dirs))   ; also for what the application requires later
  (define stop (watch! (lambda () (call-soon reload-and-tell!))))
  (define (run name) (when (module-declared? `(submod ,file ,name) #t) (dynamic-require `(submod ,file ,name) #f)))
  (live-require file #:under dirs)
  (run 'configure-runtime)
  (run 'main)
  (stop))

(define (directory-of path)
  (define-values (dir _name _dir?) (split-path (path->complete-path path)))
  dir)
(define (reload-and-tell!)
  (define r (rally-reload!))
  (define (names what xs) (if (null? xs) '() (list (format "~a ~a" what (string-join (map (lambda (x) (format "~a" x)) xs) ", ")))))
  (define said (append (names "loaded" (map file-name-from-path (reloaded-files r)))
                       (names "types" (reloaded-types r)) (names "views" (reloaded-views r))))
  (when (pair? said) (eprintf "rally: ~a\n" (string-join said "; ")))
  ;; what was raised has gone to the invoker, which logs it
  (when (pair? (reloaded-problems r)) (eprintf "rally: where that failed, the old code stays\n")))

;; Calls changed! after each change to a loaded file or in its directory, once for changes that come together: an editor
;; may write a file in place, or write a new one and rename it. -> a thunk that ends it
(define settle 0.1)
(define (watch! changed!)
  ;; a directory's event tells of files that come and go, a file's of what is written in it
  (define (events)
    (define files (live-files))
    (for*/list ([p (in-list (append files (remove-duplicates (map directory-of files))))]
                [e (in-value (filesystem-change-evt p (lambda () #f)))] #:when e)
      e))
  (define watcher
    (thread
     (lambda ()
       (let loop ([es (events)])
         (define change (apply sync/timeout 1 es))
         (when change (sleep settle))
         ;; the next events are there before anyone looks at the files, so no change goes between
         (define next (events))
         (for-each filesystem-change-evt-cancel es)
         (when change (changed!))
         (loop next)))))
  (lambda () (kill-thread watcher)))

(module+ main
  (require racket/cmdline)
  (define dirs '())
  (define-values (file arguments)
    (command-line #:program "rally/live"
                  #:multi ["--under" dir "Reload the files under this directory too" (set! dirs (cons dir dirs))]
                  #:args (file . argument) (values file argument)))
  (run-live file #:under (if (null? dirs) (list (directory-of file)) (cons (directory-of file) dirs)) #:arguments arguments))
