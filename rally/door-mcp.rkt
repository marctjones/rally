#lang racket/base
;; Tools for a model, such as Claude, over a door (rally #441): a server of the Model Context Protocol on standard input and output, which the
;; model's host starts.
;;
;;   racket -l- rally/door-mcp --app app.rkt argument ...   for a program that is being written: the tools start and end it, read its
;;                                                          windows and act in them, show their pictures and what it printed
;;   racket -l- rally/door-mcp NAME                         for a program that runs and opened a door named NAME (rally/door); without
;;                                                          NAME the only one there is. Read, act and wait: no pictures. With --read-only
;;                                                          in front of NAME there is no tool to act
;;
;; A program that has requests of its own (rally/door's door-operation, rally #649) ships a server of its own: a module that calls serve-door with
;; the same declarations (rally/door-tools). A model's host asks for the list before the program runs, so it is what is installed that says
;; what there is, and never the running program.
;;
;; It loads nothing of Rally's drawing or windows. base/door-tools.rkt has the tools, base/mcp.rkt the protocol.
(require (for-syntax racket/base setup/getinfo) racket/contract/base "private/base/door-own.rkt" "private/base/door-tools.rkt" "private/base/mcp.rkt" (only-in "private/base/door-link.rkt" door-directory))
(provide
 (contract-out
  [serve-door (->* () ((or/c #f string?) #:directory path-string? #:act? boolean? #:tools (listof door-tool?) #:without (listof (apply or/c built-in-tools))
                    #:server string? #:version string? #:instructions (or/c #f string?) #:in input-port? #:out output-port?) void?)]
  [serve-program (->* (path-string?) (#:arguments (listof string?) #:in input-port? #:out output-port?) void?)]))

(define (serve-door [name #f] #:directory [directory (door-directory)] #:act? [act? #t] #:tools [own '()] #:without [without '()]
                    #:server [server "rally"] #:version [version (rally-version)] #:instructions [instructions #f] #:in [in (current-input-port)] #:out [out (current-output-port)])
  (serve (running-program name #:directory directory) in out #:own own #:without (if act? without (cons "act" without))
         #:server server #:version version #:instructions instructions))
(define (serve-program file #:arguments [arguments '()] #:in [in (current-input-port)] #:out [out (current-output-port)])
  (serve (developed-program file #:arguments arguments) in out))

;; As info.rkt has it, read when this is compiled
(define-syntax (rally-version stx)
  (define here (let-values ([(folder _name _dir?) (split-path (syntax-source stx))]) folder))
  (datum->syntax stx ((get-info/full (build-path here 'up)) 'version)))

(define (serve s in out #:own [own '()] #:without [without '()] #:server [server "rally"] #:version [version (rally-version)] #:instructions [instructions #f])
  (define of-rally (source-instructions s #:act? (not (member "act" without))))
  (dynamic-wind
   void
   (lambda () (serve-mcp (door-tools s #:own own #:without without) #:name server #:version version
                        #:instructions (if instructions (string-append instructions "\n\n" of-rally) of-rally) #:in in #:out out))
   (lambda () (source-close! s))))

(module+ main
  (require racket/cmdline)
  (define app #f)
  (define base (current-directory))
  (define directory (door-directory))
  (define act? #t)
  (define names
    (command-line #:program "rally/door-mcp"
                  #:once-each
                  ["--app" file "Start this program, and give tools for one that is being written" (set! app file)]
                  ["--directory" dir "Where the program's file is, if it is not named in full" (set! base dir)]
                  ["--door-directory" dir "Look for doors there" (set! directory dir)]
                  ["--read-only" "Give no tool to act: for a program whose door lets others only read" (set! act? #f)]
                  #:args names names))
  (cond [(and app (not act?)) (raise-user-error 'rally/door-mcp "--read-only is for a door, and not for --app")]
        [app (serve-program (path->complete-path app (path->complete-path base)) #:arguments names)]
        [(or (null? names) (null? (cdr names))) (serve-door (and (pair? names) (car names)) #:directory directory #:act? act?)]
        [else (raise-user-error 'rally/door-mcp "expected one name of a door")]))
