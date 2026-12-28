#lang racket/base
;; The application (windows/application.rkt, #344) on the headless host: files at the start and later, a second start and recent files.
;; Where Settings and About go is tested in menu-bar.rkt. A second start is another claim on the same application, from this process: the lock is held
;; for each opening of its file.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list "../rally/private/windows/application.rkt" "../rally/private/windows/window.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/tree/signal.rkt" "../rally/private/tree/action.rkt"
         "../rally/private/mechanisms/menu-bar.rkt" "../rally/private/base/one-copy.rkt" "../rally/private/base/platform-lib.rkt")

(define dir (make-temporary-file "rally-application-~a" 'directory))
(current-paths-backend (make-test-paths-backend dir))
(define (file name) (define p (build-path dir name)) (call-with-output-file p #:exists 'truncate void) p)
(define a (file "a.txt"))
(define b (file "b & c.txt"))

(define calls '())      ; what open was given, newest first
(define (run #:while then . more)
  (set! calls '())
  (define w #f)
  (keyword-apply run-application '(#:id #:name) '("org.rally.test" "Rally test")
                 (list (lambda (files)
                         (set! calls (cons files calls))
                         (unless w
                           (set! w (open-window (column) #:width 100))
                           (then w))))))

(test-case "the start opens what it was given, and later files come to the same handler"
  (define links '())
  (define w #f)
  (check-true
   (run-application #:id "org.rally.test" #:name "Rally test" #:files (list a) #:on-link (lambda (l) (set! links (cons l links)))
                    (lambda (files)
                      (set! calls (cons files calls))
                      (cond [w (window-close! w)]
                            [else (set! w (open-window (column) #:width 100))
                                  (check-equal? (application-name (current-application)) "Rally test")
                                  (headless-open-files! (list b) #:links '("notes:x"))]))))
  (check-equal? calls (list (list b) (list a)))
  (check-equal? links '("notes:x"))
  (check-false (current-application)))

(test-case "a second start hands its files to the copy that runs"
  (define second 'none)
  (run #:while (lambda (w)
                 (thread (lambda ()
                           (set! second (claim-copy! "org.rally.test" (lambda () (list (list (path->bytes b)) '() #f))))
                           (call-soon (lambda () (window-close! w)))))))
  (check-false second)
  (check-equal? calls (list (list b) '())))

(test-case "recent files: the newest first, each once, and only those that are there"
  (forget-recent-files!)
  (for ([p (list a b (build-path dir "gone.txt") a)]) (note-recent-file! p))
  (check-equal? (signal-ref recent-files) (list a (build-path dir "gone.txt") b))
  (define opened #f)
  (define menu (first (signal-ref (recent-files-menu (lambda (p) (set! opened p))))))
  (check-equal? (map (lambda (e) (menu-label-text (action-title e))) (submenu*-items menu)) '("a.txt" "b & c.txt"))
  ((second (submenu*-items menu)))
  (check-equal? opened b)
  (forget-recent-files!)
  (check-equal? (signal-ref (recent-files-menu void)) '()))

(delete-directory/files dir)
