#lang racket/base
;; The demo editor (rally-demo/editor.rkt, #125) on the headless host: an application made of Rally alone edits a text in two
;; views, folds, finds and saves.
;; the dialogs are those of the window host
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/string racket/system racket/runtime-path compiler/find-exe "../rally-demo/editor.rkt" "../rally/private/host/headless.rkt" (only-in "../rally/private/windows/window.rkt" run-host-step! current-choice-answer current-file-choice) "../rally/private/runtime/root.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/input.rkt" "../rally/private/tree/element-author.rkt"
         "../rally/private/base/text-lib.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/elements/dock.rkt" "../rally/private/tree/semantics.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/tree/action.rkt" "../rally/private/base/geom.rkt" "../rally/private/theme/default.rkt")

(define (open text)
  (define e (make-editor))
  (editor-open! e #:text text)
  (define hl (make-headless (editor-view e) #:width 900 #:height 500 #:theme light-theme))
  (root-focus! (headless-root hl) (editor-text-view e)) (headless-frame! hl)
  (values e hl))
(define (text-of e) (editor-state-string (text-view-document (editor-text-view e))))
(define (run! e hl id) ((editor-action e id)) (headless-frame! hl))
(define (type! hl s) (for ([c (in-string s)]) (headless-key! hl c)))
(define (rows v) (length (text-content-runs ((semantics-text-runs (element-semantics v))))))

;; the middle of the first tab's close button
(define (tab-close-point e)
  (define tab (let find ([el (editor-view e)]) (if (dock-tab? el) el (for/or ([c (in-list (element-children el))]) (find c)))))
  (define b (element-absolute-bounds tab))
  (values (- (rect-right b) 14) (+ (rect-y b) (/ (rect-h b) 2))))

(test-case "typing shows in both views of a text, and undo in either takes it back"
  (define-values (e hl) (open "one\ntwo"))
  (run! e hl 'split)
  (check-equal? (length (editor-text-views e)) 2)
  (define second (editor-text-view e))
  (root-focus! (headless-root hl) second)
  (type! hl "x")
  (check-equal? (map (lambda (v) (editor-state-string (text-view-document v))) (editor-text-views e)) '("xone\ntwo" "xone\ntwo"))
  (check-equal? (signal-ref (editor-status e)) "Line 1, column 2")
  (headless-key! hl #\z #:mods '(meta))
  (check-equal? (text-of e) "one\ntwo"))

(test-case "a fold hides the selection in both views, moves with typing, and unfolds"
  (define-values (e hl) (open "a\nb\nc\nd"))
  (run! e hl 'split)
  (text-view-select! (editor-text-view e) 1 5)
  (run! e hl 'fold)
  (check-equal? (map rows (editor-text-views e)) '(2 2))
  (root-focus! (headless-root hl) (editor-text-view e))
  (text-view-select! (editor-text-view e) 0 0) (type! hl "zz")
  (check-equal? (map rows (editor-text-views e)) '(2 2))
  (check-equal? (text-of e) "zza\nb\nc\nd" "the text is whole")
  (run! e hl 'unfold)
  (check-equal? (map rows (editor-text-views e)) '(4 4)))

(test-case "Find's own view shows what is looked for, goes to the next match on Return, and Escape closes it"
  (define shown 0)
  (define closed 0)
  (define e (make-editor #:show-find (lambda () (set! shown (add1 shown)))))
  (editor-open! e #:text "ab c ab")
  ((editor-action e 'find))
  (check-equal? shown 1)
  (define main (make-headless (editor-view e) #:width 900 #:height 500 #:theme light-theme))
  (define find (make-find-view e #:on-close (lambda () (set! closed (add1 closed)))))
  (define hl (make-headless find #:width 340 #:height 56 #:theme light-theme))
  (root-focus! (headless-root hl) (car (element-children find))) (headless-frame! hl)
  (type! hl "ab")
  (check-equal? (signal-ref (editor-query e)) "ab")
  (headless-key! hl 'enter) (headless-key! hl 'enter)
  (define-values (from to) (text-view-selection (editor-text-view e)))
  (check-equal? (list from to) '(5 7))
  (headless-key! hl 'escape)
  (check-equal? closed 1))

(test-case "Find Next selects each match and goes round"
  (define-values (e hl) (open "ab x ab y AB"))
  (signal-set! (editor-query e) "ab")
  (define (selected) (call-with-values (lambda () (text-view-selection (editor-text-view e))) cons))
  (run! e hl 'find-next) (check-equal? (selected) '(0 . 2))
  (run! e hl 'find-next) (check-equal? (selected) '(5 . 7))
  (run! e hl 'find-next) (check-equal? (selected) '(10 . 12) "whatever the case")
  (run! e hl 'find-next) (check-equal? (selected) '(0 . 2)))

(test-case "Zoom makes the text larger in both views, and Actual Size as it was"
  (define-values (e hl) (open "# one\ntwo"))
  (run! e hl 'split)
  (define (heights)   ; of the caret, in each view
    (for/list ([v (in-list (editor-text-views e))])
      (root-focus! (headless-root hl) v) (headless-paint-all! hl)
      (rect-h (root-caret-rect (headless-root hl)))))
  (define before (heights))
  (run! e hl 'zoom-in) (run! e hl 'zoom-in)
  (check-true (andmap (lambda (now then) (> now (* 1.3 then))) (heights) before) (format "~a, then ~a" before (heights)))
  (run! e hl 'zoom-out) (run! e hl 'actual-size)
  (check-equal? (heights) before))

(test-case "Save asks for a name once and writes the text, and closing a changed text's tab asks"
  (define dir (make-temporary-file "rally-editor-~a" 'directory))
  (define files 0)
  (define questions '())
  (define answer #f)
  (define (turns hl) (for ([_ 5]) (run-host-step!)) (headless-frame! hl))
  (parameterize ([current-choice-answer (lambda (message _buttons) (set! questions (cons message questions)) answer)]
                 [current-file-choice (lambda _ (set! files (add1 files)) (list (path->string (build-path dir "note.txt"))))])
    (define-values (e hl) (open ""))
    (type! hl "hi")
    (define-values (x y) (tab-close-point e))
    (headless-click! hl x y) (turns hl)
    (check-equal? questions '("Save the changes to \u201CUntitled\u201D?"))
    (check-equal? (length (editor-text-views e)) 1 "dismissed, so still open")
    (run! e hl 'save) (turns hl)
    (root-focus! (headless-root hl) (editor-text-view e)) (type! hl "!") (run! e hl 'save) (turns hl)
    (check-equal? files 1)
    (check-equal? (file->string (build-path dir "note.txt")) "hi!")
    (type! hl "?")
    (set! answer 1)                                 ; Don't Save
    (define-values (x2 y2) (tab-close-point e))     ; the tab has the file's name now
    (headless-click! hl x2 y2) (turns hl)
    (check-equal? (editor-text-views e) '())
    (check-equal? (file->string (build-path dir "note.txt")) "hi!")
    (check-false (action-enabled-now? (editor-action e 'save))))
  (delete-directory/files dir))

(define-runtime-path bench "../rally-tools/editor-bench.rkt")
(test-case "the keystroke benchmark runs on the headless host; the times are for a person to read"
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RALLY_HOST" #"headless")
  (define out (open-output-string))
  (define control
    (list-ref (parameterize ([current-environment-variables env])
                (process*/ports out (open-input-string "") out (find-exe) (path->string bench) "--keys" "5" "--report"))
              4))
  (unless (sync/timeout 120 (thread (lambda () (control 'wait)))) (control 'kill))
  (check-eq? (control 'status) 'done-ok (get-output-string out))
  (check-equal? (length (regexp-match* #rx"\\(editor-bench " (get-output-string out))) 9))
