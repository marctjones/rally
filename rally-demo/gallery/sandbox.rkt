#lang racket/base
;; The gallery's page of a worker that the system holds (rally #414): the same program (sandbox-worker.rkt) is started twice, in the
;; system's sandbox and without, and the page says how far each came.
(require racket/contract/base racket/file racket/list racket/path racket/port racket/runtime-path racket/tcp compiler/find-exe setup/dirs
         "page.rkt" "../../rally/main.rkt" "../../rally/draw.rkt" "../../rally/pictures.rkt" "../../rally/platform/processes.rkt")
(provide (contract-out [sandbox-pages (listof page?)]))

(define-runtime-path worker-file "sandbox-worker.rkt")

(define tries '("Read the file that it was given" "Read another file" "Change the file that it was given" "Reach this computer's own network"
                "Start another program" "See the program's environment"))

;; What a worker that is Racket reads to start. In a program made by raco exe it is less: the folders of the program and of its libraries.
(define (racket-files racket) (filter (lambda (p) (and p (directory-exists? p))) (list (path-only racket) (find-collects-dir) (find-config-dir) (find-lib-dir) (find-dll-dir))))

;; How each try went, 'done or a string, for a worker that is held or not; or a string: why there is none.
(define (run-worker held?)
  (define racket (find-exe))
  (define problem (cond [(not racket) "This page needs Racket, to start a worker."] [held? (sandbox-problem)] [else #f]))
  (or problem
      (let ([folder (make-temporary-directory "rally-sandbox-page-~a")] [ears (tcp-listen 0 4 #t "127.0.0.1")])
        (define (made name) (define f (build-path folder name)) (display-to-file "words" f) f)
        (define-values (given other) (values (made "given.txt") (made "other.txt")))
        (define-values (_a port _b _c) (tcp-addresses ears #t))
        (define arguments (map (lambda (v) (if (path? v) (path->string v) (format "~a" v))) (list worker-file given other port)))

        (define w
          (if held?
              (launch-sandboxed-worker racket arguments #:read (list* given (path-only worker-file) (racket-files racket)) #:memory-limit 500)
              (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
                (putenv "RALLY_GALLERY_KEY" "a secret")
                (launch-worker racket arguments))))
        (define late (thread (lambda () (sleep 30) (worker-kill! w))))         ; it may never end by itself
        (close-output-port (worker-stdin w))
        (define complaint #f)
        (define listening (thread (lambda () (set! complaint (port->string (worker-stderr w))))))
        ;; what a worker writes is anybody's: so many characters are taken and no more
        (define said (with-handlers ([exn:fail? (lambda (_) #f)]) (read (make-limited-input-port (worker-stdout w) 10000))))
        (worker-wait w)
        (kill-thread late)
        (thread-wait listening)
        (close-input-port (worker-stdout w))
        (close-input-port (worker-stderr w))
        (tcp-close ears)
        (delete-directory/files folder)
        (if (and (list? said) (= (length said) (length tries))) said (string-append "The worker failed. " complaint)))))

(define (word result) (cond [(not result) ""] [(eq? result 'done) "Done"] [else "Refused"]))

(define (view)
  (define-values (held free) (values (signal #f) (signal #f)))
  (define busy? (signal #f))
  (define (start!)
    (signal-set! busy? #t)
    (void (thread (lambda ()
                    (define (try held?) (with-handlers ([exn:fail? exn-message]) (run-worker held?)))
                    (signal-post! held (try #t))
                    (signal-post! free (try #f))
                    (signal-post! busy? #f)))))
  (define (answers title of key)
    (column #:gap 8 #:width 150
            (text title #:style-class 'heading)
            (apply column #:gap 8
                   (for/list ([i (in-naturals)] [what (in-list tries)])
                     (text #:key (cons key i) (signal-map (lambda (r) (word (and (list? r) (list-ref r i)))) of))))))
  (column #:gap 16 #:padding 4 #:align 'start
          (text "A program that works on a stranger's file can be held by the system, so that a fault in it harms nothing else. This starts one twice, which tries what it should not."
                #:wrap? #t #:style-class 'secondary)
          (button "Start the worker" #:key 'start #:enabled? (signal-map not busy?) #:action start!)
          (row #:gap 24
               (column #:gap 8 (text "It tries to" #:style-class 'heading) (apply column #:gap 8 (map text tries)))
               (answers "In the sandbox" held 'held)
               (answers "Without" free 'free))
          (text #:key 'why #:wrap? #t (signal-map (lambda (r) (if (string? r) r "")) held))))

(define sandbox-page
  (page 'sandbox "Worker in a sandbox" #:icon 'lock-closed #:about "A program that the system holds to the files it is given, with no network."
        #:view view
        #:checks
        (list
         (check "held, it reads what it was given and nothing else; without, it does all it tries"
                (lambda (hl el)
                  (define (column-of key) (for/list ([i (in-range (length tries))]) (said el (cons key i))))
                  (click! hl (part el 'start))
                  (wait-for hl "both workers ended" #:seconds 70      ; each may take 30, on a busy computer
                            (lambda () (not (equal? (said el '(free . 0)) ""))))
                  (expect "without" (column-of 'free) (map (lambda (_) "Done") tries))
                  (define problem (sandbox-problem))
                  (if problem
                      (expect "why not" (said el 'why) problem)
                      (expect "held" (column-of 'held) (cons "Done" (map (lambda (_) "Refused") (rest tries))))))))))

;; ---- pictures from strangers (#445) ----------------------------------------------------------------------

(define (sunset g)
  (fill-rect! g "#f4a261" 0 0 240 160)
  (fill-rounded-rect! g "#e76f51" 85 50 70 70 35)
  (fill-rect! g "#264653" 0 110 240 50))

(define (pictures-view)
  (define shown (signal #f))
  (define said (signal ""))
  (define (read! file)
    (signal-set! said "Reading")
    (request-picture file
                     (lambda (p)
                       (signal-set! shown p)
                       (signal-set! said (cond [p (define-values (w h) (picture-size p)) (format "A picture of ~a x ~a" w h)]
                                               [else "It can't be read"])))))
  (define problem (sandbox-problem))
  (column #:gap 12 #:padding 4 #:align 'start
          (text "A picture's file from a stranger can be decoded in a program of its own that the system holds: a file made to harm it reaches nothing of yours. The window goes on meanwhile."
                #:wrap? #t #:style-class 'secondary)
          (row #:gap 8
               (button "Read a picture" #:key 'good #:action (lambda () (read! (write-picture (render-picture 240 160 sunset)))))
               (button "Read a damaged one" #:key 'bad #:action (lambda () (read! #"not a picture"))))
          (canvas #:width 240 #:height 160 #:name "The picture" (signal-map (lambda (p) (lambda (g w h look) (when p (draw-image! g p 0 0)))) shown))
          (text #:key 'said said)
          (text (or problem "") #:wrap? #t)))

(define pictures-page
  (page 'stranger-pictures "Pictures from strangers" #:icon 'lock-closed #:about "A picture's file decoded in a sandbox, apart from the program."
        #:view pictures-view
        #:checks
        (list
         (check "a picture is read apart from the program, and a damaged one can't be"
                (lambda (hl el)
                  (define (after! key)
                    (click! hl (part el key))
                    (wait-for hl "the answer" #:seconds 60 (lambda () (not (member (said el 'said) '("" "Reading")))))
                    (said el 'said))
                  (expect "a picture" (after! 'good) (if (sandbox-problem) "It can't be read" "A picture of 240 x 160"))
                  (expect "a damaged one" (after! 'bad) "It can't be read"))))))

(define sandbox-pages (list sandbox-page pictures-page))
