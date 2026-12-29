#lang racket/base
;; Runs an application while it is being written (layer 9; reload.rkt, rally #151):
;;
;;   racket -l- rally/live app.rkt argument ...
;;
;; as `racket app.rkt argument ...` does, its main submodule included, and at each save of a file under app.rkt's directory
;; (or those given with --under) loads what changed and brings the windows up to date. What it did, and what is wrong
;; with code that does not load, goes to the error port. Mod-Alt-I opens the inspector for a window (inspector.rkt).
;;
;;   --prompt              a prompt in the terminal: expressions evaluated in the running program (private/entry/prompt.rkt, rally #441)
;;   --door NAME           a door under that name (windows/door-development.rkt), which also sends an element's properties and
;;                         pictures of the windows; --door-directory DIR: its file goes there
;;   --hidden              no window comes on the screen: the program runs on the windowless host
;;   --ends-with-input     it ends when its standard input does, so with the program that started it
;; Nothing of these is loaded without its option, nor by run-live.
(require racket/contract/base racket/lazy-require racket/list racket/path racket/string "private/runtime/reload.rkt" "private/windows/window.rkt" "private/entry/inspector.rkt" (only-in "private/tree/changes.rkt" record-changes!))
(lazy-require ["private/tree/live-loader.rkt" (live-loader live-files load-program!)])      ; not at every start, as in reload.rkt
(provide (contract-out [run-live (->* (path-string?) (#:under (listof path-string?) #:arguments (listof string?) #:loaded (-> any)) any)]))

(define (run-live path #:under [dirs (list (directory-of path))] #:arguments [arguments '()] #:loaded [loaded! void]) (run-it path dirs arguments loaded!))

;; loaded!: called when the module is there, before its main submodule runs
(define (run-it path dirs arguments loaded!)
  (define file (simplify-path (path->complete-path path)))
  (current-live-redefinition? #t)
  (inspect-on-key!)
  (record-changes! #t)      ; for the inspector's Changes (tree/changes.rkt, rally #643)
  (current-command-line-arguments (list->vector arguments))
  ;; the program's structs are made under an inspector of its own, so that a tool loaded before it can look into those that are opaque to it
  ;; (entry/prompt.rkt, rally #594); to the program they are what they always were
  (current-inspector (make-inspector))
  (current-load/use-compiled (live-loader dirs))   ; also for what the application requires later
  (define began (current-seconds))
  (define (run name) (when (module-declared? `(submod ,file ,name) #t) (load-program! `(submod ,file ,name))))
  (live-require file #:under dirs)
  (define stop (watch! began (lambda () (call-soon reload-and-tell!))))
  (loaded!)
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
;; may write a file in place, or write a new one and rename it. -> a thunk that ends it. One that was written since `began`, when
;; nobody watched it yet, has changed too.
(define settle 0.1)
(define (watch! began changed!)
  ;; a directory's event tells of files that come and go, a file's of what is written in it
  (define (events)
    (define files (live-files))
    (for*/list ([p (in-list (append files (remove-duplicates (map directory-of files))))]
                [e (in-value (filesystem-change-evt p (lambda () #f)))] #:when e)
      e))
  (define seen (make-hash))
  (define (written-before-it-was-watched?)
    (for/fold ([any? #f]) ([f (in-list (live-files))] #:unless (hash-ref seen f #f))
      (hash-set! seen f #t)
      (or any? (>= (file-or-directory-modify-seconds f #f (lambda () 0)) began))))
  (define watcher
    (thread
     (lambda ()
       (let loop ([es (events)])
         (define change (or (written-before-it-was-watched?) (apply sync/timeout 1 es)))
         (when change (sleep settle))
         ;; the next events are there before anyone looks at the files, so no change goes between
         (define next (events))
         (for-each filesystem-change-evt-cancel es)
         (when change (changed!))
         (loop next)))))
  (lambda () (kill-thread watcher)))

(module+ main
  (require racket/cmdline)
  (lazy-require ["private/entry/prompt.rkt" (run-prompt)] ["private/windows/door-development.rkt" (open-development-door)])
  (module compiled-too racket/base     ; as in reload.rkt
    (require (for-label (only-in "private/entry/prompt.rkt") (only-in "private/windows/door-development.rkt"))))
  (define dirs '())
  (define prompt? #f)
  (define door-name #f)
  (define door-directory #f)
  (define hidden? #f)
  (define ends-with-input? #f)
  (define-values (file arguments)
    (command-line #:program "rally/live"
                  #:once-each
                  ["--prompt" "Evaluate expressions from the terminal in the running program" (set! prompt? #t)]
                  ["--door" name "Let programs of yours read and use the windows, and see them, under this name" (set! door-name name)]
                  ["--door-directory" dir "Put the door's file there" (set! door-directory dir)]
                  ["--hidden" "Show no window" (set! hidden? #t)]
                  ["--ends-with-input" "End when the standard input does" (set! ends-with-input? #t)]
                  #:multi ["--under" dir "Reload the files under this directory too" (set! dirs (cons dir dirs))]
                  #:args (file . argument) (values file argument)))
  (define (run loaded!)
    (run-it file (if (null? dirs) (list (directory-of file)) (cons (directory-of file) dirs)) arguments loaded!))
  (when hidden?
    (putenv "RALLY_HOST" "headless")
    (current-host-loop 'own))
  (when door-name
    ;; who has the door reads what the program prints as it does
    (when (file-stream-port? (current-output-port)) (file-stream-buffer-mode (current-output-port) 'line))
    (void (if door-directory
              (open-development-door all-windows #:name door-name #:directory door-directory)
              (open-development-door all-windows #:name door-name))))
  (when (and ends-with-input? (not prompt?))
    (void (thread (lambda () (let loop () (unless (eof-object? (read-bytes-avail! (make-bytes 4096))) (loop))) (exit 0)))))
  (cond [prompt? (when (eq? (run-prompt (simplify-path (path->complete-path file)) run) 'quit) (exit 0))]
        [else (run void)]))
