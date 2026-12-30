#lang racket/base
;; No stale replays (docs/DESIGN.md §6 "Drawing", rally #134). An element that did not change is drawn
;; again from the list its painter left. That is right only while every change to what a painter reads
;; marks its element for paint. This runs the other headless suites with each replay checked against
;; what the painter draws at that moment: a difference is a control that changed what it draws and
;; told nobody. The check runs painters more often, so the suites that are about painter runs are left
;; out, and the other suites' own checks are not judged here. A suite that raises anything but a failed check fails, though:
;; what comes after that in it was never compared (rally #451).
;;
;;   (check-replays part)   the suites of one part, 0 to 3, one after another in this process: rally-replay-check-1-test.rkt to
;;       -4-test.rkt have a part each, so that they can run beside each other
(require racket/contract/base rackunit racket/runtime-path racket/path racket/port racket/list
         (only-in "../rally-tools/component-bench.rkt" copies runs)
         "../rally/private/runtime/display-list.rkt" "../rally/private/tree/element.rkt" (only-in "../rally/private/windows/window.rkt" all-windows set-menu-bar! window-close!) (only-in "../rally/main.rkt" menu-bar))
(provide (contract-out [check-replays (-> (integer-in 0 3) any)]))
(define-runtime-path here ".")
(define parts 4)

(define left-out
  '("rally-display-list-test.rkt"   ; counts painter runs
    "rally-boundary-test.rkt"       ; counts painter runs
    "rally-layering-test.rkt"       ; reads sources, draws nothing
    "rally-packaging-test.rkt"      ; packages a program, draws nothing here
    "rally-bundle-prompts-test.rkt" "rally-bundle-refusals-test.rkt" "rally-door-mcp-program-test.rkt" "rally-bundled-pictures-test.rkt"   ; the same
    "rally-carried-files-test.rkt" "rally-bundle-notices-test.rkt" "rally-bundled-extension-test.rkt" "rally-bundled-links-test.rkt"   ; the same
    "rally-bundled-services-test.rkt" "rally-bundled-web-page-test.rkt"   ; the same
    "rally-manual-test.rkt" "rally-surface-test.rkt"   ; no list of theirs is compared here, and the manual takes 4 minutes
    "rally-door-mcp-test.rkt"       ; the programs that draw are processes of their own
    "rally-app-progress-again-test.rkt"   ; draws nothing, and puts a service of its own in the place of the host's, for the whole process
    "rally-component-budget-test.rkt"   ; measures what each control costs, where the saved figures are of this kind of machine: over 10 minutes with this check
    "rally-prompt-test.rkt"         ; has the host's loop on a thread of its own, for the whole process
    "rally-skip-test.rkt"))         ; runs raco test itself

(define (file-name p) (path->string (file-name-from-path p)))
(define suites
  (for/list ([f (in-list (directory-list here #:build? #t))]
             #:when (regexp-match? #rx"^rally-.*-test[.]rkt$" (file-name f))
             #:unless (regexp-match? #rx"cocoa|gtk|win32|replay-check" (file-name f))
             #:unless (member (file-name f) left-out))
    f))
;; Every fourth one, so that suites of one kind, which are beside each other by name, are in different parts
(define (suites-of part) (for/list ([f (in-list suites)] [i (in-naturals)] #:when (= (modulo i parts) part)) f))

;; Where two lists first differ: the kept operation and the one drawn now (#f past the end of a list).
(define (first-difference kept now)
  (cond [(and (null? kept) (null? now)) '()]
        [(null? kept) (list #f (car now))]
        [(null? now) (list (car kept) #f)]
        [(equal? (car kept) (car now)) (first-difference (cdr kept) (cdr now))]
        [else (list (car kept) (car now))]))

(define (check-replays part)
  ;; these are headless suites, and which host there is, is settled once for the process by the first that asks
  (void (putenv "RALLY_HOST" "headless"))
  (define mine (suites-of part))
  (check-true (> (length mine) 10) "the listing finds the suites")
  (check-equal? (sort (append-map suites-of (range parts)) path<?) (sort suites path<?) "each suite is in one part")
  (define quiet (open-output-nowhere))
  (define total 0)
  (for ([f (in-list mine)])
    (define raised '())   ; what the suite raised, but for failed checks, newest first
    (define (unjudged thunk)
      (with-handlers ([exn:test:check? void]
                      [(lambda (e) (not (exn:break? e)))
                       (lambda (e) (set! raised (cons (if (exn? e) (exn-message e) (format "~s" e)) raised)))])
        (thunk)))
    (define-values (stale compared)
      (call-with-replay-check
       (lambda ()
         ;; the suites' own checks pass in their own runs; here a few fail, where they count painter runs
         (parameterize ([current-output-port quiet] [current-error-port quiet]
                        [current-test-case-around unjudged] [current-check-around unjudged]
                        [copies 1] [runs 1])   ; one of each control shows a stale list as well as the hundred that are measured
           (unjudged
            (lambda ()
              (dynamic-require f #f)
              (when (module-declared? `(submod ,f test) #t) (dynamic-require `(submod ,f test) #f))))))))
    (set! total (+ total compared))
    ;; a window that a suite leaves open would be one of the next suite's program, and that does not end then
    (for ([w (in-list (all-windows))]) (unjudged (lambda () (window-close! w))))
    ;; and so would its menu bar
    (unjudged (lambda () (set-menu-bar! (menu-bar))))
    (define first-stale (and (pair? stale) (car stale)))
    (check-equal? (and first-stale
                       (cons (length stale) (cons (element-type-name (element-type (car first-stale)))
                                                  (first-difference (cadr first-stale) (caddr first-stale)))))
                  #f
                  (file-name f))
    ;; settings are kept once for a process, and rally-app-test.rkt may have run in this one. The case that keeps them here draws nothing
    (define not-said (if (equal? (file-name f) "rally-documents-test.rkt") (filter (lambda (r) (not (regexp-match? #rx"^keep-settings!: the settings are kept already" r))) raised) raised))
    (check-equal? (reverse not-said) '() (string-append (file-name f) " raised, so not all of it was compared")))
  (check-true (> total 1000) (format "~a kept lists were compared, too few for passing to say something" total)))
