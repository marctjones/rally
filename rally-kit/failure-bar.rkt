#lang racket/base
;; What a person can do about an error in the program's code (rally #656): a bar that comes when something failed, says what and in whose part, and
;; offers to try again, to skip it, and for a developer to look inside.
;;
;;   (define failed (make-failure-log))
;;   (current-invoker (failure-log-invoker failed))        before the first window opens
;;   (column (failure-bar failed) page)                at the top of the window
;;   (button "Fetch" #:action (lambda () (call-retryable fetch!)))      only what says so can be tried again
;;
;; The windows have gone on by then: what failed answered its default. Skip leaves it so. #:look-inside: a procedure of the failure, such as look-inside
;; of rally-kit/look-inside, which shows the program's data and code; without it there is no such button. Failures come one after the other.
(require racket/contract/base racket/string "../rally/main.rkt" "../rally/element.rkt" "../rally/owners.rkt" "words.rkt" "private/parts.rkt")
(provide failure-bar failure-title
         make-failure-log failure-log? failure-log-invoker failure-log-failures call-retryable
         failure? failure-raised failure-invocation failure-fault failure-retryable? failure-retry! failure-skip!)

;; What is said of one: whose part was at fault, and the first line of what was raised
(define (failure-title f)
  (define raised (failure-raised f))
  (define text (if (exn? raised) (exn-message raised) (with-handlers ([exn:fail? (lambda (_) (kit-word 'value-unprintable))]) (format "~.v" raised))))
  (define line (car (string-split (string-append text "\n") "\n" #:trim? #f)))
  (define short (if (> (string-length line) 200) (string-append (substring line 0 199) "…") line))
  (define owner (failure-fault f))
  (if owner (kit-word 'part-failed (format "~a" (owner-name owner)) short) (kit-word 'failed short)))

(define-control failure-bar stack-type #:without '(orientation gap padding align backdrop visible?)
  (properties [look-inside #f #:contract (or/c #f (takes/c (-> failure? any)))])
  (lambda (opts pass r)
    (define look (hash-ref opts '#:look-inside))
    (define current (signal-map (lambda (fs) (and (pair? fs) (car fs))) (failure-log-failures r)))
    (define (now proc) (lambda () (define f (signal-peek current)) (when f (proc f))))
    (pass row #:gap 10 #:padding 8 #:align 'center #:role 'alert #:live 'assertive #:visible? (signal-map (lambda (f) (and f #t)) current)
          #:backdrop (ground #:fill 'surface #:line 'error #:radius 'radius-md)
          (icon 'error-circle #:size #f #:name (kit-word 'error) #:foreground 'error)
          (text (signal-map (lambda (f) (if f (failure-title f) "")) current) #:grow 1 #:wrap? #t)
          (button (kit-word 'try-again) #:visible? (signal-map (lambda (f) (and f (failure-retryable? f))) current)
                  #:action (now (lambda (f) (failure-retry! r f))))
          (button (kit-word 'skip) #:action (now (lambda (f) (failure-skip! r f))))
          (and look (button (kit-word 'look-inside) #:action (now look))))))
