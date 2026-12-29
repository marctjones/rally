#lang racket/base
;; Loads the native libraries that are installed or built, and fails when one is not there: what the release
;; workflow runs on each system, after installing only that system's packages (rally #338, #90).
;; A Mac has no AccessKit library.
(require "../rally/private/host/native/accesskit.rkt" "../rally/platform/private/sqlite-ffi.rkt" "../rally/private/drawing/skia/library.rkt"
         "../rally/platform/web-page.rkt" racket/port racket/string)

(define sqlite (load-sqlite-api))
(printf "SQLite ~a from ~a\n" (sqlite-api-version sqlite) (sqlite-api-path sqlite))

(when library-problem (raise-user-error 'native-load-check library-problem))
(printf "Skia loaded, with ~a font families\n" (length (regexp-split #rx#"\n" (rs-families))))

(unless (eq? (system-type 'os) 'macosx)
  ;; a library that loads can still be unusable, for want of a session bus: that is not this check's business
  (define problem (accesskit-available?))
  (when (and (string? problem) (regexp-match? #rx"neither installed nor built" problem))
    (raise-user-error 'native-load-check problem))
  (printf "AccessKit loaded\n"))

;; Told nothing, the program that shows a page ends without a window
(define page (or (web-page-program) (raise-user-error 'native-load-check "the program that shows a web page is neither installed nor built")))
(let-values ([(process out in err) (start-web-page-program page)])
  (close-output-port in)
  (define said (string-trim (port->string err)))
  (subprocess-wait process)
  (cond [(eqv? 0 (subprocess-status process)) (printf "The web page's program starts, from ~a\n" page)]
        ;; a Linux without WebKitGTK is a person's machine too: the page goes to the browser there
        [(regexp-match? #rx"libwebkit2gtk.*cannot open shared object" said) (printf "The web page's program is there, and WebKitGTK is not\n")]
        [else (raise-user-error 'native-load-check "the web page's program: ~a" said)]))
