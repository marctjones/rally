#lang racket/base
;; What an application made by raco rally-bundle can start of itself. Its executable is all it has, there is no Racket beside it, so it
;; starts that again with an argument and is then the program that decodes pictures (rally #445; rally-bundle/start.rkt looks for it).
;; An extension runs in it too (#668), with another argument. The executable holds none of the application's modules, which are files beside it (#652), so
;; a process has only those that it requires.
;; It needs racket/base alone, for start.rkt has nothing of Rally that could fail to load.
;;
;;   picture-worker-argument    what the program is started with to be that
;;   extension-argument         ... and to run an extension: a module's path follows, whose submodule main has the arguments after it
;;   (startable-again!)         start.rkt says that this program knows the argument
;;   (own-program)              -> the executable, with no link in its path, and the folder that has all it reads; #f and #f in any other program
(provide picture-worker-argument extension-argument startable-again! own-program)

(define picture-worker-argument "--rally-picture-worker")
(define extension-argument "--rally-extension")

(define startable? #f)
(define (startable-again!) (set! startable? #t))

(define (own-program)
  (define run (find-system-path 'run-file))
  (define file
    (and startable?
         (let ([p (if (or (absolute-path? run) (let-values ([(folder name dir?) (split-path run)]) (path? folder)))
                      (path->complete-path run (find-system-path 'orig-dir))
                      (find-executable-path run))])
           (and p (file-exists? p) (without-links p)))))
  (cond
    [file
     (define-values (folder _name _dir?) (split-path file))
     ;; Windows has the libraries beside the program; the others have a folder for each, next to each other
     (values file (if (eq? (system-type 'os) 'windows) folder (simplify-path (build-path folder 'up))))]
    [else (values #f #f)]))
;; a package's command in /usr/bin is a link to it
(define (without-links p)
  (define at (resolve-path p))
  (if (equal? at p)
      (simplify-path p)
      (let-values ([(folder _name _dir?) (split-path p)]) (without-links (path->complete-path at folder)))))
