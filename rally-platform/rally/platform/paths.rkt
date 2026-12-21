#lang racket/base
;; Paths (rally #50): where a program keeps its configuration, data, cache and logs, by each OS's
;; convention.
;;
;;            macOS                              Windows                     Linux and other Unix
;;   config   ~/Library/Application Support/N    %APPDATA%\N (Roaming)       $XDG_CONFIG_HOME/N
;;   data     ~/Library/Application Support/N    %APPDATA%\N (Roaming)       $XDG_DATA_HOME/N
;;   cache    ~/Library/Caches/N                 %LOCALAPPDATA%\N\Cache      $XDG_CACHE_HOME/N
;;   log      ~/Library/Logs/N                   %LOCALAPPDATA%\N\Logs       $XDG_STATE_HOME/N/logs
;;
;; Nothing is created: `ensure-directory!` makes one when it is first written to. One interface, a
;; backend per OS (private/paths-*.rkt) chosen once on first use, and a test backend that roots
;; everything under one folder.
(require racket/contract/base racket/file racket/lazy-require "private/os.rkt")

(provide
 (struct-out app-dirs)
 (contract-out
  [app-name? (-> any/c boolean?)]
  [app-paths (-> app-name? app-dirs?)]
  [ensure-directory! (-> path-string? complete-path?)]
  [paths-backend? (-> any/c boolean?)]
  [make-paths-backend (-> #:name symbol? #:app-paths (-> app-name? app-dirs?) paths-backend?)]
  [paths-backend-name (-> paths-backend? symbol?)]
  [current-paths-backend (parameter/c (or/c #f paths-backend?))]
  [system-paths-backend (-> paths-backend?)]
  [make-test-paths-backend (-> path-string? paths-backend?)]))

(lazy-require ["private/paths-macos.rkt" (macos-paths-backend)]
              ["private/paths-windows.rkt" (windows-paths-backend)]
              ["private/paths-unix.rkt" (unix-paths-backend)])

;; The four folders of one program, complete paths that need not exist yet.
(struct app-dirs (config data cache log) #:transparent
  #:guard (lambda (config data cache log name)
            (for ([p (list config data cache log)])
              (unless (complete-path? p) (raise-argument-error name "complete-path?" p)))
            (values config data cache log)))

;; A name that is one path element on every OS: not empty, no separator, no character Windows
;; refuses in a file name, not "." or "..".
(define (app-name? v)
  (and (string? v)
       (positive? (string-length v))
       (not (member v '("." "..")))
       (not (regexp-match? #rx"[/\\\\:*?\"<>|\0]" v))
       (not (regexp-match? #rx"^ | $|[.]$" v))))

(struct paths-backend (name app-paths))
(define (make-paths-backend #:name name #:app-paths f) (paths-backend name f))

(define system-backend #f)
(define (system-paths-backend)
  (unless system-backend
    (set! system-backend
          (case (platform-os)
            [(macos) (macos-paths-backend)]
            [(windows) (windows-paths-backend)]
            [else (unix-paths-backend)])))
  system-backend)

;; #f means the system's backend, loaded on first use
(define current-paths-backend (make-parameter #f))
(define (backend) (or (current-paths-backend) (system-paths-backend)))

(define (app-paths name) ((paths-backend-app-paths (backend)) name))

;; Makes p and its parents if missing (readable by the owner only, where the OS has modes) and
;; returns it as a complete path.
(define (ensure-directory! p)
  (define dir (path->complete-path (if (string? p) (string->path p) p)))
  (unless (directory-exists? dir)
    (make-directory* dir)
    (unless (eq? (system-type) 'windows)
      (file-or-directory-permissions dir #o700)))
  dir)

;; The test backend: every folder under root, named the way the Unix backend names them.
(define (make-test-paths-backend root)
  (define r (path->complete-path (if (string? root) (string->path root) root)))
  (make-paths-backend
   #:name 'test
   #:app-paths (lambda (name)
                 (app-dirs (build-path r "config" name) (build-path r "data" name)
                           (build-path r "cache" name) (build-path r "state" name "logs")))))

(module+ test
  (require rackunit)
  (check-true (app-name? "editor"))
  (check-true (app-name? "Rally Demo"))
  (for ([bad (list "" "." ".." "a/b" "a\\b" "c:" "x " " x" "x." 'sym)])
    (check-false (app-name? bad) (format "~s" bad))))
