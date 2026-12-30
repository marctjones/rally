#lang racket/base
;; A scripting prompt for an application that people use (rally #443): a console in which a person calls the commands that the application
;; lists, and combines them in a small language that looks like Racket. The application need not have Racket or its compiler with it.
;;
;;   (define scripting
;;     (make-scripting "Notes" (list (script-command 'new-note new-note! #:arguments '("title") #:help "Makes a note")
;;                                   (script-command 'notes note-titles #:help "The titles of all notes"))
;;                     (lambda () (list w)) #:on? (signal-peek allowed?) #:on-change (lambda (on?) (signal-set! allowed? on?))))      ; allowed?: a setting
;;   (scripting-switch scripting)   for the settings: "Scripting in Notes". It is off until the person turns it on, and says yes to an alert
;;   (scripting-panel scripting)    the console, or the switch while it is off, with a button that stops a script
;;   (scripting-on? s) (scripting-running? s)   signals
;;   (scripting-run! s text)        as if text had been entered; nothing while it is off or at work
;;   (scripting-stop! s)            ends the script that runs
;;
;; What a script can do is what the commands do, and no more (private/script.rkt): it cannot open a file, start a program or look into a
;; value that a command gave, unless a command does that for it. So the list is the security of it: a command that runs any text as a
;; program, or writes any file, gives all of that away.
;;
;; The list takes the application's commands (rally/objects), as a menu does. A script says a thing by its key, as (send 1042), or hands on one that
;; a command gave, and the parts of a record after it, in their order: (new-invoice "Birch" 30). Nobody is asked for what is missing. #:place says where a
;; command is run from, for an application with several documents; the first window unless given.
;;
;; It takes actions too, each a command without arguments under its id. One that is off ends the script with the reason,
;; where it has one, and names the command that would allow it, where that is in the list (rally's off-because).
;;
;; A script runs on a thread of its own, so the windows stay in use; each command runs on the interface thread, as an action does. A script
;; ends when it is stopped, when it takes more memory than #:memory, or prints without end. Text of several lines that was pasted is
;; run only when the person says so. A door's client can read the console and type nothing there (door-read-only).
;;
;; A module of its own, not in rally-kit: `raco rally-bundle` packs it only when the description says (scripting #t), so an application
;; cannot have a prompt without its author knowing.
(require racket/contract/base racket/list (rename-in "../rally/objects.rkt" [command rally-command] [command? rally-command?] [command-help rally-command-help]) "../rally/main.rkt" "../rally/element.rkt" "console.rkt" "words.rkt"
         "private/asked-switch.rkt" "private/script.rkt" (only-in "private/transcript.rkt" transcript-pasted?))
(provide
 script-command?
 (contract-out
  [rename make-command script-command
          (->i ([name (and/c symbol? (not/c reserved-name?))] [proc procedure?]) (#:arguments [arguments (listof string?)] #:help [help string?]) [_ script-command?])]
  [make-scripting (->* (string? (listof (or/c script-command? action?)) (-> (listof window?)))
                       (#:place (-> any/c) #:on? boolean? #:on-change (-> boolean? any) #:history (listof string?) #:memory exact-positive-integer?)
                       scripting?)]
  [scripting? (-> any/c boolean?)]
  [scripting-on? (-> scripting? signal?)]
  [scripting-running? (-> scripting? signal?)]
  [scripting-transcript (-> scripting? transcript?)]
  [scripting-run! (-> scripting? string? boolean?)]
  [scripting-stop! (-> scripting? void?)]
  [scripting-switch (-> scripting? element?)]
  [scripting-panel (-> scripting? element?)]))

(define script-command? command?)
(define (make-command name proc #:arguments [arguments '()] #:help [help ""]) (command name proc arguments help))

;; Of a script's arguments the ones at the end may be left out, where the command has a value for them
(define (as-script-command c off place)
  (define inputs (command-inputs c))
  (define may-lack (length (takef-right inputs command-input-optional?)))
  (define (run . vs)
    (define h (for/hasheq ([i (in-list inputs)] [v (in-list vs)]) (values (command-input-name i) v)))
    (define gave (command-run-with c (place) h))
    (if (off-because? gave) (off gave) (named (command-gave c gave))))
  (define n (length inputs))
  (command (action-id c) (procedure-reduce-arity run (range (- n may-lack) (add1 n)))
           (for/list ([i (in-list inputs)] [at (in-naturals)]) (format (if (>= at (- n may-lack)) "[~a]" "~a") (command-input-name i)))
           (if (string=? (rally-command-help c) "") (menu-label-text (action-title c)) (rally-command-help c))))
(define (named v)
  (cond [(command-thing? v) (thing (command-thing-value v) (format "~a ~a: ~a" (kind-name (command-thing-kind v)) (value->text (command-thing-key v)) (command-thing-label v)))]
        [(and (pair? v) (list? v)) (map named v)]
        [else v]))

;; What the application lists, as a script has it. ids: of all in the list. place: where a command is run from
(define (as-command c ids windows place)
  (define (off why)
    (define offer (off-because-offer why))
    (error (string-append (off-because-why why) (if (and offer (memq (action-id offer) ids)) (string-append "\n" (kit-word 'allowed-by (symbol->string (action-id offer)))) ""))))
  (cond
    [(rally-command? c) (as-script-command c off place)]
    [(action? c)
     (define (run)
       (define w (let ([ws (windows)]) (and (pair? ws) (car ws))))
       (cond [(action-offered? c) (if w (root-perform! (window-root w) c) (perform c)) (void)]
             [(action-off-because c) => off]
             [else (error (kit-word 'command-off (symbol->string (action-id c))))]))
     (command (action-id c) run '() (menu-label-text (action-title c)))]
    [else c]))

(define most-printed 200000)      ; characters, in one run
(define grace 1)                  ; seconds between asking a script to end and ending it

;; on: the signal that is set; on?: the one that is given out. transcript: made with this, and so set later. running: a signal of the run, or #f. settings: the application's parameters, in which commands run
(struct scripting (name world windows on on? on-change memory running running? settings [transcript #:mutable]))
;; ended: why it was ended from outside, 'stopped, or #f
(struct run (custodian [thread #:mutable] [ended #:mutable] [done? #:mutable]))

(define (make-scripting name commands windows #:place [place (lambda () (let ([ws (windows)]) (and (pair? ws) (car ws))))] #:on? [on? #f] #:on-change [on-change void] #:history [history '()] #:memory [memory (* 256 1024 1024)])
  (define running (signal #f #:equal? eq?))
  (define on* (signal on?))
  (define s (scripting name (make-world (for/list ([c (in-list commands)]) (as-command c (filter values (map (lambda (c) (and (action? c) (action-id c))) commands)) windows place))) windows on* (computed (lambda () (signal-ref on*))) on-change memory running (computed (lambda () (and (signal-ref running) #t)))
                       (current-parameterization) #f))
  (set-scripting-transcript! s
    (make-transcript #:history history #:complete? whole? #:on-enter (lambda (text) (entered s text))))
  (transcript-add! (scripting-transcript s) (string-append (kit-word 'script-help) "\n") #:style 'secondary)
  s)

;; Whether Return enters it: what is wrong is entered too, and then said
(define (whole? text)
  (with-handlers ([exn:fail:script? (lambda (e) (not (exn:fail:script-unfinished? e)))]) (read-script text) #t))

(define (entered s text)
  (cond
    [(transcript-pasted? (scripting-transcript s))
     (ask ((scripting-windows s)) (kit-word 'run-pasted) (kit-word 'run-pasted-detail (scripting-name s)) (list (kit-word 'run) (kit-word 'cancel)) 1
          (lambda (answer) (if (eqv? answer 0) (scripting-run! s text #t) (tell s (kit-word 'not-run)))))]
    [else (scripting-run! s text #t)])
  (void))

(define (tell s text) (transcript-add! (scripting-transcript s) (string-append text "\n") #:style 'secondary))
(define (tell-error s text) (write-string (string-append text "\n") (transcript-error-output (scripting-transcript s))) (void))

;; ---- running --------------------------------------------------------------------------------------

;; -> whether it was started. shown?: the text is in the console already
(define (scripting-run! s text [shown? #f])
  (cond
    [(not (signal-peek (scripting-on? s))) #f]
    [(signal-peek (scripting-running s)) (tell s (kit-word 'script-busy)) #f]
    [(not shown?) (transcript-enter! (scripting-transcript s) text) #t]
    [else (start! s text) #t]))

(define (start! s text)
  (define r (run (make-custodian) #f #f #f))
  (custodian-limit-memory (run-custodian r) (scripting-memory s) (run-custodian r))
  (define go (make-semaphore 0))
  (set-run-thread! r
    (parameterize ([current-custodian (run-custodian r)])
      (thread (lambda () (semaphore-wait go) (script-thread s r text)))))
  (signal-set! (scripting-running s) r)
  ;; outside its custodian: sees its end, whatever it was
  (thread (lambda ()
            (sync (thread-dead-evt (run-thread r)))
            (unless (run-done? r) (tell-error s (kit-word (if (run-ended r) 'script-stopped 'script-memory))))
            (custodian-shutdown-all (run-custodian r))
            (signal-post! (scripting-running s) #f)))
  (semaphore-post go))

(define (script-thread s r text)
  (define printed 0)
  (define (say said)
    (set! printed (+ printed (string-length said)))
    (when (> printed most-printed) (error (kit-word 'script-prints)))
    (transcript-add! (scripting-transcript s) said))
  (define (call c arguments)
    (call-now
     (lambda ()
       ;; one that waited for its turn while the script was ended does nothing any more
       (when (run-ended r) (error (kit-word 'script-stopped)))
       (call-with-parameterization (scripting-settings s)
         (lambda () (call-as-author (author 'script (scripting-name s)) (lambda () (apply (command-proc c) arguments))))))))
  (with-handlers ([exn:break? void]
                  [exn:fail? (lambda (e) (unless (run-ended r) (tell-error s (exn-message e)) (set-run-done?! r #t)))])
    (define v (run-script (scripting-world s) (read-script text) call say))
    (define shown (and (not (void? v)) (value->text v)))
    (set-run-done?! r #t)
    (when shown (transcript-add! (scripting-transcript s) (string-append shown "\n")))))

(define (scripting-stop! s)
  (define r (signal-peek (scripting-running s)))
  (when (and r (not (run-ended r)))
    (set-run-ended! r 'stopped)
    (break-thread (run-thread r))
    (thread (lambda () (unless (sync/timeout grace (thread-dead-evt (run-thread r))) (kill-thread (run-thread r))))))
  (void))

;; ---- what is shown --------------------------------------------------------------------------------

(define (turn! s on?)
  (unless (eq? on? (signal-peek (scripting-on? s)))
    (unless on? (scripting-stop! s))
    (signal-set! (scripting-on s) on?)
    ((scripting-on-change s) on?))
  (void))

(define (scripting-switch s)
  (define name (scripting-name s))
  (asked-switch (kit-word 'scripting name) (scripting-on? s) #:windows (scripting-windows s)
                #:message (kit-word 'scripting-ask name) #:detail (kit-word 'scripting-detail name) #:yes (kit-word 'turn-on)
                #:turn (lambda (on?) (turn! s on?))))

(define (scripting-panel s)
  (door-read-only
   (signal-view (scripting-on? s)
     (lambda (on?)
       (if on?
           (column #:align 'stretch
                   (console (scripting-transcript s) #:grow 1)
                   (row #:gap 8 #:padding 6 #:align 'center #:visible? (scripting-running? s)
                        (text (kit-word 'script-runs) #:grow 1 #:live 'polite)
                        (button (kit-word 'stop) #:action (lambda () (scripting-stop! s)))))
           (column #:padding 12 #:gap 8 (scripting-switch s)))))))
