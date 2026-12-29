#lang racket/base
;; make-api.rkt ROOT: writes ROOT/zz/api.rkt, which gives the measuring programs the same names from any version of Rally.
;; Each name comes from the first of the places below that has it, the public ones first. A name that no place has is #f and is told.
(require racket/list racket/file racket/pretty)
(define root (path->complete-path (vector-ref (current-command-line-arguments) 0)))
(define places
  '("rally/main.rkt" "main.rkt" "rally/editor.rkt" "editor.rkt" "rally/grid.rkt" "rally/element.rkt" "element.rkt"
    "rally/private/runtime/root.rkt" "root.rkt" "rally/private/windows/window.rkt" "host/window.rkt"
    "rally/private/host/native/driver.rkt" "host/native/driver.rkt" "rally/private/base/text-lib.rkt" "text-lib.rkt" "rally/private/theme/default.rkt" "theme/default.rkt"))
;; what each program asks for, in a module of its own, so that a small program does not load the editor
(define groups
  '((watch all-windows native-window-frame-times)
    (small open-window column row text text-field checkbox list-view list-source wait-for-windows)
    (grid open-window grid-view grid-source window-root root-pointer! call-after wait-for-windows)
    (note open-window signal signal-set! text-view text-document text-view-select! root-focus! window-root call-after wait-for-windows)
    (work open-window column row text text-field checkbox scroll-area list-view list-source tree list-view-expand! list-view-top
          signal signal-set! signal-update! signal-peek light-theme dark-theme
          text-view text-document text-view-select! text-view-document text-view-state-of text-view-state-top editor-state-length
          grid-view grid-source grid-view-top
          root-key! root-pointer! root-focus! root-set-theme!
          window-root window-run-frame! run-host-step! current-host-loop window-close!)))
(define (exports file)
  (define p (build-path root file))
  (if (file-exists? p)
      (begin (dynamic-require p (void))
             (let-values ([(vs ss) (module->exports p)])
               (map car (append (append-map cdr (filter (lambda (l) (eqv? 0 (car l))) vs)) (append-map cdr (filter (lambda (l) (eqv? 0 (car l))) ss))))))
      '()))
(define table (for/list ([f places]) (cons f (exports f))))
(make-directory* (build-path root "zz"))
(for ([group groups])
  (define wanted (cdr group))
  (define found (for/list ([n wanted]) (cons n (for/first ([t table] #:when (memq n (cdr t))) (car t)))))
  (define missing (for/list ([f found] #:unless (cdr f)) (car f)))
  (unless (null? missing) (eprintf "~a: missing for ~a: ~a\n" root (car group) missing))
  (with-output-to-file (build-path root "zz" (format "api-~a.rkt" (car group))) #:exists 'truncate
    (lambda ()
      (printf "#lang racket/base\n;; made by make-api.rkt\n")
      (pretty-write `(provide ,@wanted))
      (for ([f places]) (define ns (for/list ([x found] #:when (equal? (cdr x) f)) (car x)))
        (unless (null? ns) (pretty-write `(require (only-in ,(string-append "../" f) ,@ns)))))
      (for ([m missing]) (pretty-write `(define ,m #f))))))
