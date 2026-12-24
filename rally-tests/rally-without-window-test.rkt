#lang racket/base
;; rally/text is for a program with no window (rally #413): it loads the text model and nothing else of Rally's, and nothing
;; that draws. It is loaded in a namespace of its own, so what other tests loaded does not count.
(require rackunit racket/path racket/runtime-path)
(define-runtime-path text-module "../rally/text.rkt")
(define rally (path-only (simplify-path text-module)))   ; its folder, which the text model is beside

(define alone (make-base-empty-namespace))
(define (loaded? module) (parameterize ([current-namespace alone]) (module-declared? module #f)))
(parameterize ([current-namespace alone]) (dynamic-require text-module #f))

;; Rally's own files, without the text model's
(define others
  (for/list ([p (in-directory rally (lambda (d) (not (regexp-match? #rx"(^|/)([.][^/]*|compiled|platform)$" (path->string (find-relative-path rally d))))))]
             #:when (regexp-match? #rx"[.]rkt$" (path->string p)))
    p))

(test-case "rally/text loads the text model, and no element, host, signal or drawing of Rally's"
  (check-true (loaded? (simplify-path (build-path rally 'up "rally-text" "rich-text.rkt"))) "what it requires is seen")
  (check-not-false (member (build-path rally "private" "tree" "signal.rkt") others) "the listing finds Rally's modules")
  (check-equal? (filter loaded? others) (list (build-path rally "private" "base" "text-lib.rkt") (build-path rally "text.rkt"))))

(test-case "nor a library that draws or opens windows"
  (for ([m (in-list '(racket/draw pict))]) (check-false (loaded? m) (format "~a" m)))
  (parameterize ([current-namespace alone]) (check-false (module-declared? 'racket/gui/base #f))))
