#lang racket/base
;; What changes a text view: a new state, with its caret in sight, and an edit of its document.
(require racket/math "../../base/text-lib.rkt" "../../base/rich-text.rkt" "../../tree/element.rkt" (only-in "../../tree/action.rkt" off-because) "../../mechanisms/text-flow.rkt" "../../mechanisms/text-view-state.rkt" (only-in "../../mechanisms/text-editing.rkt" view-doing doing-annotation)
         "../paste.rkt" "state.rkt" "document.rkt" "geometry.rkt" "completions.rkt")
(provide watch-document! context text-view-styles text-view-refusal set-view! text-view-scroll-to! settle-scroll! reveal! dispatch! text-view-select! text-view-set-selection!
         perform! run-command! rich-document? line-breaks-of text-view-run! can-move-history?)

;; What a command goes by.
(define (context el #:extend? [extend? #f] #:time [time (current-inexact-milliseconds)])
  (define f (flow-of el))
  (define row (flow-row-line-height (flow-place-line (flow-place-at f (text-view-state-top (view el))))))
  ;; an edit starts where a caret can be, also after a program's edit moved this one
  (view-context (text-view-document el) (settled el (view el)) f (max 1 (sub1 (exact-floor (/ (view-height el) (max 1 row))))) extend? time (property el 'styled?) (property el 'typed-properties) (property el 'words)))
(define (text-view-styles el) (view-context-styles (context el)))
;; As what an action's #:enabled? takes, so that a button for the command can say it
(define (text-view-refusal el command) (let ([why (command-refusal (text-view-document el) command)]) (and why (off-because why))))

;; A new state, with the caret in sight unless only the scroll changed.
(define (set-view! el s0 #:reveal? [reveal? #t] #:edit? [edit? #f])
  (watch-document! el)
  (define old (view el))
  (define s (settled el s0))
  (unless (or edit? (and (same-selection? old s) (eq? (text-view-state-preedit old) (text-view-state-preedit s))))
    (close-completions! el))
  (keep-view! el s)
  (set-text-state-revealed?! (state el) reveal?)
  (set-text-state-unsettled?! (state el) (and reveal? (not (laid-out? el)) 'reveal))   ; with no size yet, there is no telling what is in sight
  (when (and reveal? (laid-out? el)) (reveal! el))
  (invalidate! el '(arrange paint accessibility))
  (unless (and (same-selection? old s) (equal? (text-view-state-switched old) (text-view-state-switched s)))
    (run-callback! el 'on-selection (view-selection-from s) (view-selection-to s)))
  (report-scroll! el))
;; s with its selection where there can be one in a rich text; any other text has a caret everywhere. While an input method
;; composes the caret stays: the flow then has more text than the document.
(define (settled el s0)
  ;; the last line break of a text in a margin closes its last line: there is no place behind it
  (define s (if (and (margin-view? el) (not (text-view-state-preedit s0)))
                (struct-copy text-view-state s0 [selection (selection-within (text-view-state-selection s0) (max 0 (sub1 (editor-state-length (text-view-document el)))))])
                s0))
  (cond
    [(or (text-view-state-preedit s) (= 0 (property-set-count (editor-state-properties (text-view-document el))))) s]
    [else (keep-view! el s) (view-settle s (flow-of el))]))
;; Tells the application where the top row starts, when that is not what it was last told. Before the first layout the
;; view has no rows to speak of, and what it said would replace the place about to be restored.
(define (report-scroll! el)
  (define top (text-view-state-top (view el)))
  (when (and (laid-out? el) (not (= top (text-state-reported (state el)))))
    (set-text-state-reported! (state el) top)
    (run-callback! el 'on-scroll top)))
(define (text-view-scroll-to! el position)
  (define top (min position (editor-state-length (text-view-document el))))
  (define s (struct-copy text-view-state (view el) [top top] [offset 0] [part #f]))
  (cond
    [(laid-out? el) (set-view! el #:reveal? #f (scrolled el s 0))]
    [else (keep-view! el s) (set-text-state-reported! (state el) top) (set-text-state-revealed?! (state el) #f) (set-text-state-unsettled?! (state el) #t)]))
;; Before the view had a size: a caret to show ('reveal), or a place to scroll to, held to a row's start and to the
;; text's end. Done now that it has one.
(define (settle-scroll! el)
  (text-view-document el)   ; a change that comes with it may have a caret to show
  (define what (text-state-unsettled? (state el)))
  (when what
    (set-text-state-unsettled?! (state el) #f)
    (if (eq? what 'reveal) (reveal! el) (keep-view! el (scrolled el (view el) 0)))))
(define (reveal! el) (unless (margin-view? el) (reveal-caret! el)))
(define (reveal-caret! el)
  (define s (view el))
  (define-values (_f drawn) (shown el))
  (define r (revealed el (or drawn s)))
  (keep-view! el (struct-copy text-view-state s [top (min (text-view-state-top r) (editor-state-length (text-view-document el)))]
                              [offset (text-view-state-offset r)] [part (text-view-state-part r)] [scroll-x (text-view-state-scroll-x r)])))

(define (dispatch! el tr)
  (unless (or (property el 'read-only?) (and (margin-view? el) (unclosed? tr)))
    (define-values (new tr*) (state-dispatch/filtered (transaction-start tr) tr))
    (when new
      (define before (view el))
      (define old-sources (text-state-sources (state el)))
      (define old-dragged (text-state-dragged (state el)))
      (define c (transaction-changes tr*))
      (moved! el c (transaction-start tr*) new)
      (keep-document! el new)
      ;; An edit that says where the caret goes puts it there, in sight. Any other, a program's for one, leaves this
      ;; view's caret and scroll with their characters: the document's own selection is not where this view's is.
      (define sel (transaction-selection tr*))
      (define s (if sel
                    (view-doing (view-selecting (view el) sel (if (transaction-doc-changed? tr*) 'before 'after)) (transaction-annotation tr* doing-annotation))
                    (view el)))
      (keep-view! el s)
      ;; the application hears of it before the caret is revealed, since new decorations may move the rows
      (set-uncontrolled! el 'document new)
      (run-callback! el 'on-change new tr*)
      ;; What it stored may be another document than the edit made (#390). With the edit's text, the edit stands; with the
      ;; text from before it, it was refused, and the view is as it was; with any other, the caret is where
      ;; text-view-document's look at it has moved it.
      (define text-now (editor-state-text (text-view-document el)))
      (define outcome
        (cond [(same-text? text-now (editor-state-text new)) 'taken]
              [(same-text? text-now (editor-state-text (transaction-start tr*))) 'refused]
              [else 'changed]))
      (define next
        (case outcome
          [(taken) s]
          [(refused)
           (set-text-state-sources! (state el) old-sources)
           (set-text-state-dragged! (state el) old-dragged)
           (if sel (struct-copy text-view-state before [preedit #f]) before)]
          [else (view el)]))
      (keep-view! el (struct-copy text-view-state before
                                  [selection (selection-within (text-view-state-selection before) (rope-length text-now))]))
      (set-view! el next #:reveal? (and sel (not (eq? outcome 'refused))) #:edit? #t)
      (unless (eq? outcome 'refused) (completions-after-edit! el tr* (inserter el))))))
;; Whether an edit takes away the line break that ends a text in a margin
(define (unclosed? tr)
  (define t (changes-apply (transaction-changes tr) (editor-state-text (transaction-start tr))))
  (define n (rope-length t))
  (not (and (> n 0) (char=? #\newline (rope-char-ref t (sub1 n))))))
;; Hears of a document or a change from the program as it is set. Else they are seen when the view is next laid out, and the program is
;; not told of the selection that came with them.
(define (watch-document! el)
  (unless (text-state-watching? (state el))
    (set-text-state-watching?! (state el) #t)
    (watch-properties! el '(document change) (lambda () (take-change! el)))))
;; After the document or the change was set. The two arrive one after the other, so this does nothing until they fit
;; together; and several changes in one turn are each taken as they come, before the view is next laid out.
(define (take-change! el)
  (define held (kept-document el)) (define given (property el 'document))
  (define tr (and held (not (eq? given held)) (change-between el held given)))
  (when tr
    (define before (view el))
    (text-view-document el)
    (when (transaction-selection tr)
      (define after (view el))
      (keep-view! el (struct-copy text-view-state before
                                  [selection (selection-within (text-view-state-selection before) (editor-state-length given))]))
      (set-view! el after)
      ;; again once it is laid out, since decorations that are still to arrive may move the rows
      (set-text-state-unsettled?! (state el) 'reveal))))

;; What puts a completion in, as one edit.
(define ((inserter el) text from to) (dispatch! el (view-replace (context el) text #:from from #:to to #:event 'complete)))

(define (text-view-select! el anchor caret)
  (define n (editor-state-length (text-view-document el)))
  (set-view! el (view-move (view-move (view el) (min anchor n)) (min caret n) 'after #:extend? #t)))
(define (text-view-set-selection! el selection)
  (define sel (selection-within selection (editor-state-length (text-view-document el))))
  (set-view! el (view-ranges (view el) (selection-ranges sel) (selection-main-index sel) 'after)))

;; Applies what a command returned: #f when the key was not for it.
(define (perform! el r)
  (cond [(text-view-state? r) (set-view! el r) #t]
        ;; a text that is only read gets no row more, so Tab leaves it from a table's last cell
        [(and (transaction? r) (property el 'read-only?) (eq? (transaction-annotation r user-event-annotation) 'table-row)) #f]
        [(transaction? r) (dispatch! el r) #t]
        [(eq? r 'paste-plain) (paste-clipboard! el (lambda (t) (dispatch! el (view-paste (context el) (line-breaks-of t))))) #t]
        [(eq? r 'paste)
         (define (put-in! t) (dispatch! el (view-paste (context el) (line-breaks-of t))))
         (if (property el 'styled?) (paste-styled-clipboard! el put-in! #:rich? (rich-document? el)) (paste-clipboard! el put-in!))
         #t]
        [(eq? r 'page-break) (let ([tr (and (paper el) (not (margin-view? el)) (not (property el 'read-only?)) (view-page-break (context el)))]) (and tr (begin (dispatch! el tr) #t)))]
        [(memq r '(dont-link link-again)) (refuse-link! el (eq? r 'dont-link))]
        [(eq? r 'complete) (and (property el 'completions) (begin (ask-completions! el (inserter el)) #t))]
        [else (and r #t)]))
;; The person says that the name at the caret is no link, or that it is one after all (rally #698). That is the view's to know and nothing
;; that the text has: a trace of it in a document would tell others what somebody's program had recognized.
(define (refuse-link! el refuse?)
  (define k (text-state-recognition (state el)))
  (define d (caret-link el (if refuse? recognition-shown recognition-refused)))
  (and d
       (let ([refused (recognition-refused k)])
         (set-recognition-refused! k (if refuse?
                                         (decoration-set-add refused d)
                                         (decoration-set-filter refused (lambda (x) (not (= (decoration-from x) (decoration-from d)))))))
         (show-recognized! k)
         (invalidate! el '(arrange paint accessibility))
         #t)))
(define (rich-document? el) (and (state-merged-cells (text-view-document el)) #t))
(define (line-breaks-of t) (if (string? t) (regexp-replace* #rx"\r\n?" t "\n") t))   ; a styled text has these already
(define (text-view-run! el command)
  (define proc (if (symbol? command)
                   (hash-ref text-commands command (lambda () (raise-argument-error 'text-view-run! "the name of a text command" command)))
                   command))
  (run-command! el proc (context el)))
;; Undo and Redo are the program's where it says so (#:on-undo).
(define (run-command! el command context)
  (define asked (and (property el 'on-undo) (for/first ([name (in-list '(undo redo))] #:when (eq? command (hash-ref text-commands name))) name)))
  (cond [asked (when (can-move-history? el asked) (run-callback! el 'on-undo asked)) #t]
        [else (perform! el (command context))]))
(define (can-move-history? el which)
  (define d (text-view-document el))
  (cond [(property el 'read-only?) #f]
        [(property el 'on-undo) (property el (if (eq? which 'undo) 'can-undo? 'can-redo?))]
        [else
         (define h (with-handlers ([exn:fail:contract? (lambda (e) #f)]) (state-history d)))   ; a document may keep none
         (and h (if (eq? which 'undo) (history-can-undo? h) (history-can-redo? h)))]))
