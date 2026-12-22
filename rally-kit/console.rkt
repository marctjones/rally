#lang racket/base
;; A console (#350): what a program prints and what a person types to it, in one text. It is for an interactions window, a
;; shell or a log. What it shows is a transcript, which the program makes and keeps, so it is there before the view is and
;; after it, and two views of one transcript show the same.
;;
;;   (define talk (make-transcript #:on-enter (lambda (s) (send-to-the-program s))))
;;   (console talk #:grow 1)
;;   (parameterize ([current-output-port (transcript-output talk)] [current-error-port (transcript-error-output talk)])
;;     (thread run-something))
;;
;;   (make-transcript #:prompt "> "         what the line that is typed in starts with; #f: a log, which takes no input
;;                    #:on-enter f          (f string) gets what is entered; #f: it is read from transcript-input
;;                    #:complete? ok?       whether Return enters the string or starts another line in it
;;                    #:history strings     what was entered before, the newest first
;;                    #:limit 5000          how many lines are kept above the prompt
;;                    #:show value-content) how a value is shown: a string, an inline-image, an inline-view, or #f
;;   from any thread:
;;   (transcript-output t) (transcript-error-output t)   ports; write-special shows a value there as #:show has it
;;   (transcript-add! t content #:style s #:text "...")  a string, an inline-image or an inline-view; text: what a copy of it says
;;   (transcript-value! t v #:style s)                   a value as #:show has it, on lines of its own
;;   (transcript-clear! t)                               all above the prompt goes
;;   on the interface's thread:
;;   (transcript-enter! t s)      as if s had been typed and entered; what is being typed stays
;;   (transcript-text t)          all of the text
;;   (transcript-history t)       a signal of what was entered, the newest first, to keep in the settings
;;
;; It takes every keyword of a text view but its document, #:on-change and #:read-only?. Return enters, Shift with Return
;; starts another line, Up and Down go through the history. While the end of the text is in view it stays in view as more is
;; printed; a person who has scrolled back keeps their place.
(require racket/contract/base "../main.rkt" "../draw.rkt" "../element.rkt" "../editor.rkt" "private/transcript.rkt" "words.rkt")
(provide console make-transcript transcript? transcript-output transcript-error-output transcript-input transcript-add!
         transcript-value! transcript-clear! transcript-enter! transcript-text transcript-history value-content)

(define console
  (control-procedure 'console text-view-type #:without '(on-change read-only?)
    (properties [keymap #f #:contract (or/c #f text-keymap/c)])
    (lambda (opts pass t)
      (define keymap (or (hash-ref opts '#:keymap) (default-text-keymap)))
      (define typed-in? (and (transcript-prompt t) #t))
      (define el
        (pass text-view (transcript-document t) #:name (kit-word 'console) #:font (text-style #:family 'code)
              #:read-only? (not typed-in?) #:keymap (if typed-in? (transcript-keymap t keymap) keymap)
              #:on-change (lambda (d tr) (transcript-edited! t d tr))))
      ;; what is typed starts at the text's end
      (define end (text-end el))
      (text-view-select! el end end)
      ;; while it is in no window, behind another tab for one, the text goes on without it
      (define at-end? #t)
      (while-attached! el
        (lambda ()
          (when at-end? (to-end! el))
          (define stop (transcript-watch! t (lambda () (follow el t))))
          (lambda () (stop) (set! at-end? (end-shows? el)))))
      el)))

(define (text-end el) (editor-state-length (text-view-document el)))
(define (to-end! el) (text-view-scroll-to! el (text-end el)))
;; Before its first layout a view shows its end, since the caret is there.
(define (end-shows? el) (or (not (text-view-position-at el 0 0)) (and (text-view-position-rect el (text-end el)) #t)))
(define (end-whole? el)
  (define r (text-view-position-rect el (text-end el)))
  (and r (<= (rect-bottom r) (size-h (element-size el)))))

;; Before the transcript changes: gives what to do after it. The view takes each change as it is made, since from several at
;; once it could not tell where its place went. It works out a change from the two texts, and where the output begins as the
;; prompt does it takes the caret to be before the output; so a caret in what is typed is counted from where that starts.
(define (follow el t)
  (define at-end? (end-shows? el))
  (define-values (anchor caret) (text-view-selection el))
  (define input (transcript-input-start t))
  (lambda ()
    (define now (transcript-input-start t))
    (define (moved was is) (if (>= was input) (+ now (- was input)) is))
    (define-values (anchor* caret*) (text-view-selection el))
    (define top (text-view-state-top (text-view-state-of el)))
    (define a (moved anchor anchor*)) (define c (moved caret caret*))
    (unless (and (= a anchor*) (= c caret*))
      (text-view-select! el a c)
      (unless at-end? (text-view-scroll-to! el top)))
    (when at-end?
      (to-end! el)
      ;; an element in the text has its size only once it is laid out
      (element-after-layout! el (lambda () (unless (end-whole? el) (to-end! el)))))))
