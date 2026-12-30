#lang racket/base
;; Serves the sample site to this computer:   racket serve.rkt [--key-file FILE]
(require racket/cmdline racket/file racket/port racket/system "sample.rkt" "library.rkt" "sign.rkt" "action.rkt" "passes.rkt" "doors.rkt")
(provide certificate-in)
;; Gemini needs a certificate, and one that nobody vouches for will do. -> whether openssl was there to make it
(define (certificate-in folder)
  (define openssl (find-executable-path "openssl"))
  (define-values (c k) (values (build-path folder "certificate.pem") (build-path folder "key.pem")))
  (and openssl
       (parameterize ([current-output-port (open-output-nowhere)] [current-error-port (open-output-nowhere)])
         (system* openssl "req" "-x509" "-newkey" "ec" "-pkeyopt" "ec_paramgen_curve:prime256v1" "-nodes" "-days" "365" "-subj" "/CN=localhost" "-addext" "subjectAltName=DNS:localhost,IP:127.0.0.1" "-keyout" (path->string k) "-out" (path->string c)))
       (cons c k)))
(module+ main
  (define key-file #f)
  (command-line #:program "serve" #:once-each [("--key-file") f "Where the site's secret key is, or is to be, so that it stays the same" (set! key-file f)] #:args () (void))
  (define key
    (cond [(and key-file (file-exists? key-file)) (define b (file->bytes key-file)) (secret (subbytes b 0 8) (subbytes b 8 40))]
          [else (define s (new-secret)) (when key-file (call-with-output-file key-file #:permissions #o600 (lambda (out) (write-bytes (secret-id s) out) (write-bytes (secret-seed s) out)))) s]))
  (define lib (sample-site key))
  (define all (library-for lib '()))
  (define views (hash #f all "staff-sample" (library-for lib '("staff")) "licenses-sample" (library-only all '("/licenses"))))
  (define desk (new-desk (lambda (plan) (printf "\nCARRIED OUT:\n~a" plan) "Asked. The licensing desk answers within ten working days.")))
  (define http (open-http (lambda (t) (hash-ref views t #f)) desk 7080 #:passes (new-passes (lambda (word) (and (equal? word "reader-sample") "a subscriber")))))
  (define gopher (open-gopher all 7072))
  (define folder (make-temporary-directory))
  (define certificate (certificate-in folder))
  (define gemini (and certificate (open-gemini all (car certificate) (cdr certificate) 7965)))
  (when certificate (delete-directory/files folder))
  (printf "http://127.0.0.1:~a/\ngopher://127.0.0.1:~a/\n~aThe site's key: ~a\nTokens to try: staff-sample, licenses-sample\nA subscriber's sign-in to try, at /.passes: reader-sample\n" (door-port http) (door-port gopher)
          (if gemini (format "gemini://localhost:~a/\n" (door-port gemini)) "No openssl here, so no Gemini.\n") (public-key key))
  (flush-output)
  (with-handlers ([exn:break? void]) (sync never-evt)))
