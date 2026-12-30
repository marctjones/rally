#lang racket/base
;; A list of what could be typed, at the caret (#352).
(require racket/list (only-in racket/string string-prefix?) "../../base/geom.rkt" "../../base/text-lib.rkt" "../../tree/element.rkt" "../../tree/signal.rkt" "../../tree/invoker.rkt"
         "../../mechanisms/input.rkt" "../../mechanisms/item-source.rkt" "../../mechanisms/text-view-state.rkt" "../../runtime/element-services.rkt" "../list-view.rkt"
         "state.rkt" "document.rkt" "geometry.rkt")
(provide start-work open-completions text-view-completions text-view-completion-list ask-completions! close-completions! completion-key! completions-after-edit! completion-chosen)

;; The state's completer, once the view has asked: the list, what it shows and which of it is chosen.
;; cancel: stops the question that is out, so that its answer never arrives. shown: the completions that are open, or #f.
;; at: where the list was last put. insert!: (lambda (text from to) ...), the edit that puts a choice in (change.rkt).
(struct completer (list choices chosen insert! [cancel #:mutable] [shown #:mutable] [at #:mutable]))
(define (choice-label c) (if (string? c) c (completion-label c)))
(define (choice-text c) (if (string? c) c (completion-text c)))
(define (completer-of el insert!)
  (or (text-state-completer (state el))
      (let* ([choices (signal (vector) #:equal? eq?)]
             [chosen (signal #f)]
             [items (list-view #:source (signal-map (lambda (cs) (list-source (range (vector-length cs)) #:label (lambda (i) (choice-label (vector-ref cs i))))) choices)
                               #:role 'list-box #:style 'popup-list #:min-width 160
                               #:selected chosen
                               #:on-select (lambda (i) (signal-set! chosen i) (invalidate! el '(accessibility)))
                               #:on-activate (lambda (i) (accept-completion! el i)))]
             [c (completer items choices chosen insert! void #f #f)])
        (set-text-state-completer! (state el) c)
        c)))
(define (open-completions el) (let ([c (text-state-completer (state el))]) (and c (completer-shown c) c)))
(define (text-view-completions el) (let ([c (open-completions el)]) (and c (completer-shown c))))
(define (text-view-completion-list el) (let ([c (open-completions el)]) (and c (completer-list c))))

;; Runs (work) on a thread of its own, under a custodian of its own, and calls tell! with what it gave on the interface
;; thread. Gives the procedure that cancels it, after which nothing arrives.
;; An ordinary thread, not base/parallel-work.rkt's: each key typed in a word stops the work before it, and stopping a
;; parallel thread can hold up all of Racket for longer than a key may take (rally #396).
(define (start-work work tell!)
  (define c (make-custodian))
  (define answer (signal #f #:equal? eq?))
  (define (end!) (stop) (custodian-shutdown-all c))
  (define stop (signal-observe! answer (lambda (b) (end!) (tell! (unbox b)))))
  (parameterize ([current-custodian c] [current-subprocess-custodian-mode 'kill])
    (thread (lambda () (signal-post! answer (box (invoke-callback #:default #f work))))))
  end!)

;; Asks what could be typed at the caret. The list that is open stays until the answer is there.
(define (ask-completions! el insert!)
  (define source (property el 'completions))
  (define s (view el))
  (define c (text-state-completer (state el)))
  (when c ((completer-cancel c)) (set-completer-cancel! c void))
  (cond
    [(and source (typing? el) (not (property el 'read-only?)) (not (text-view-state-preedit s)) (lone-caret s))
     (define d (text-view-document el)) (define pos (text-view-state-caret s))
     (set-completer-cancel! (completer-of el insert!) (start-work (lambda () (source d pos)) (lambda (v) (completions-arrived! el d pos v))))]
    [else (close-completions! el)]))
;; The answer for d with the caret at pos. It may be late: the text or the caret may be another by now.
(define (completions-arrived! el d pos v)
  (define c (text-state-completer (state el))) (define s (view el))
  (set-completer-cancel! c void)
  (define r (element-root-of el))
  (cond
    [(and r (completions? v) (pair? (completions-choices v)) (<= (completions-from v) pos)
          (eq? d (text-view-document el)) (typing? el) (not (text-view-state-preedit s))
          (eqv? pos (lone-caret s)))
     (define was (completer-shown c))
     (signal-set! (completer-choices c) (list->vector (completions-choices v)))
     (signal-set! (completer-chosen c) 0)
     (set-completer-shown! c v)
     (unless was
       (root-open-overlay! r (completer-list c) #:anchor (lambda () (completion-anchor el)) #:placement 'below #:kind 'suggestions #:from el
                           ;; Escape, or a press elsewhere
                           #:on-dismiss (lambda () (completions-closed! el))))
     (invalidate! el '(accessibility))]
    [else (close-completions! el)]))
;; Below the start of what a choice would replace, in the window's coordinates; where it was, once that is out of view.
(define (completion-anchor el)
  (define c (text-state-completer (state el))) (define v (completer-shown c))
  (define b (element-absolute-bounds el))
  (define at (and v (text-view-position-rect el (completions-from v))))
  (define a (cond [at (rect-translate at (rect-x b) (rect-y b))] [(completer-at c)] [else (rect (rect-x b) (rect-y b) 1 1)]))
  (set-completer-at! c a)
  a)
(define (completions-closed! el)
  (define c (text-state-completer (state el)))
  (when c
    ((completer-cancel c)) (set-completer-cancel! c void)
    (when (completer-shown c)
      (set-completer-shown! c #f) (set-completer-at! c #f)
      (invalidate! el '(accessibility)))))
(define (close-completions! el)
  (define c (text-state-completer (state el)))
  (when c
    (define r (element-root-of el))
    (when (and r (completer-shown c)) (root-close-overlay! r (completer-list c)))
    (completions-closed! el)))
;; The choice goes in, in place of what was typed of it, as one edit. One that is a procedure does as it likes with that place, or nothing (#625).
(define (accept-completion! el i)
  (define c (open-completions el))
  (define v (and c (completer-shown c)))
  (when (and v (< -1 i (length (completions-choices v))))
    (define to (view-selection-to (view el)))
    (define from (min (completions-from v) to))
    (define what (choice-text (list-ref (completions-choices v) i)))
    (close-completions! el)
    (if (string? what)
        ((completer-insert! c) what from to)
        (invoke-callback #:name 'completions #:element el what el from to))))
;; Whether the choice may go in for what is typed. While a question is out the list is of an earlier text: a choice that does not go on
;; from the word as it is now would take away what the person typed since. Of one that is a procedure the label is all there is to go by.
(define (goes-on? el c i)
  (define v (completer-shown c))
  (define to (view-selection-to (view el)))
  (or (eq? (completer-cancel c) void)
      (let ([typed (rope-ref-string (editor-state-text (text-view-document el)) (min (completions-from v) to) to)]
            [choice (list-ref (completions-choices v) i)])
        (define text (choice-text choice))
        (if (string? text)
            (and (string-prefix? text typed) (not (string=? text typed)))
            (string-prefix? (choice-label choice) typed)))))
;; What a key does while the list is open: #t when it was the list's.
(define (completion-key! el e)
  (define c (open-completions el))
  (and c (null? (key-event-mods e))
       (case (key-event-key e)
         [(up down page-up page-down) (fire! (completer-list c) e) #t]
         [(enter tab) (define i (signal-peek (completer-chosen c))) (and i (goes-on? el c i) (begin (accept-completion! el i) #t))]
         [else #f])))
;; After an edit of this view's: typing a word asks, and so does deleting while the list is open; any other edit closes it.
(define (completions-after-edit! el tr insert!)
  (when (property el 'completions)
    (define c (open-completions el))
    (define event (transaction-annotation tr user-event-annotation))
    (define s (view el))
    (define caret (text-view-state-caret s))
    (define (after-word?)
      (and (> caret 0) (let ([ch (rope-char-ref (editor-state-text (text-view-document el)) (sub1 caret))]) (or (char-alphabetic? ch) (char-numeric? ch) (char=? ch #\_)))))
    (cond
      [(and c (< caret (completions-from (completer-shown c)))) (close-completions! el)]
      [(or (and (eq? event 'typing) (or c (after-word?))) (and c (memq event '(delete delete-word)))) (ask-completions! el insert!)]
      [else (close-completions! el)])))
;; The row of the list that is chosen, for a screen reader, or #f when no list is open.
(define (completion-chosen el)
  (define c (open-completions el))
  (and c (signal-peek (completer-chosen c)) (focus-in (completer-list c))))
