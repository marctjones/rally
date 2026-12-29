#lang racket/base
;; The gallery's page of the links and the sign-in that go through the person's own browser (rally #641, #672). The service is a small stand-in that
;; this page runs on this computer, so nobody has an account and nothing leaves it.
(require racket/contract/base racket/port racket/string racket/tcp net/uri-codec
         "page.rkt" "../../rally/main.rkt" "../../rally/element.rkt" "../../rally/sign-in.rkt" (only-in "../../rally/platform/files.rkt" current-files-backend make-files-backend)
         (only-in "../../rally/test.rkt" headless-frame!))
(provide (contract-out [signing-in-pages (listof page?)]))

;; ---- the service: one page with two links back, for one visit ----
(define (start-service)
  (define own (make-custodian))
  (parameterize ([current-custodian own])
    (define l (tcp-listen 0 4 #f "127.0.0.1"))
    (define-values (_a port _b _c) (tcp-addresses l #t))
    (thread (lambda ()
              (let loop ()
                (define-values (in out) (tcp-accept l))
                (with-handlers ([exn:fail? void])
                  (define m (regexp-match #rx"^GET /authorize[?]([^ ]*) " (let ([line (read-line in 'any)]) (if (string? line) line ""))))
                  (when m
                    (define asked (form-urlencoded->alist (cadr m)))
                    (define (back . fields)
                      (string-replace (string-append (cdr (assq 'redirect_uri asked)) "?" (parameterize ([current-alist-separator-mode 'amp]) (alist->form-urlencoded (cons (assq 'state asked) fields)))) "&" "&amp;"))
                    (write-string (string-append "HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\nConnection: close\r\n\r\n<!doctype html><meta name=color-scheme content='light dark'>"
                                                 "<title>A stand-in service</title><body style='font:1.1rem system-ui;margin:15vh auto;max-width:30em'><h1>A stand-in service</h1>"
                                                 "<p>The Rally gallery asks to know your name. This page is on your own computer.</p>"
                                                 "<p><a href=\"" (back '(code . "gallery")) "\">Allow</a> &nbsp; <a href=\"" (back '(error . "access_denied") '(error_description . "You said no.")) "\">Don't allow</a>")
                                  out)))
                (close-input-port in) (close-output-port out)
                (loop))))
    (values (format "http://127.0.0.1:~a/authorize" port) (lambda () (custodian-shutdown-all own)))))

(define (view)
  (define waiting (signal #f))        ; a sign-in, while it is under way
  (define said (signal "You are not signed in."))
  (define stop-service void)
  (define (over! words) (stop-service) (set! stop-service void) (signal-set! waiting #f) (signal-set! said words))
  (define (sign-in!)
    (define-values (page stop) (start-service))
    (set! stop-service stop)
    (signal-set! said "Go on in your browser.")
    (signal-set! waiting
                 (start-sign-in page #:client "rally-gallery" #:scope "name"
                                #:then (lambda (outcome)
                                         (over! (cond [(sign-in-answer? outcome) "You are signed in. A program would now exchange the answer for a token."]     ; with sign-in-form
                                                      [else (case (sign-in-failure-why outcome)
                                                              [(cancelled) "You gave up."] [(late) "Nobody came back within five minutes."]
                                                              [else (format "The service says: ~a" (sign-in-failure-message outcome))])]))))))
  (define all
    (column #:gap 12 #:padding 4 #:align 'start
            (text "Sign In opens a page in your own browser, where you can see whose it is. The program gets only the answer." #:wrap? #t #:style-class 'secondary)
            (row #:gap 8
                 (button "Sign In" #:key 'sign-in #:action sign-in! #:enabled? (signal-map not waiting))
                 (button "Give Up" #:key 'give-up #:action (lambda () (define s (signal-peek waiting)) (when s (sign-in-cancel! s))) #:enabled? (signal-map (lambda (s) (and s #t)) waiting)))
            (text said #:key 'said #:wrap? #t #:live 'polite)
            (text "Links" #:style-class 'heading)
            (text "A program that is packaged can have links of its own. The gallery takes them as the desktop would give them: while it runs, start it once more with rally-gallery:menus, and it goes to that page."
                  #:wrap? #t #:style-class 'secondary)))
  (while-attached! all (lambda () (lambda () (define s (signal-peek waiting)) (when s (sign-in-cancel! s)) (stop-service))))
  all)

(define signing-in-page
  (page 'signing-in "Signing in and links" #:icon 'person #:about "The person signs in through their own browser, and links open the program at a place in it."
        #:view view
        #:checks
        (list
         (check "the browser is sent to the service, and giving up ends the waiting"
                (lambda (hl el)
                  (define opened #f)
                  (parameterize ([current-files-backend (make-files-backend #:name 'check #:trash! void #:reveal! void #:open-file void #:open-url (lambda (u) (set! opened u)) #:cloud-only? (lambda (_) #f) #:watch void)])
                    (click! hl (part el 'sign-in)))
                  (headless-frame! hl)
                  (expect "the page" (and opened (regexp-match? #rx"^http://127[.]0[.]0[.]1:[0-9]+/authorize[?]response_type=code&" opened)) #t)
                  (expect "said" (said el 'said) "Go on in your browser.")
                  (expect "it can be given up" (property (part el 'give-up) 'enabled?) #t)
                  ;; the outcome comes by call-soon, which needs a window's loop: rally-tests/rally-sign-in-test.rkt has it
                  (click! hl (part el 'give-up)))))))
(define signing-in-pages (list signing-in-page))
