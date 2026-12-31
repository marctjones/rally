#lang racket/base
;; The callback invoker (layer 1; docs/DESIGN.md section 11, "One callback invoker"; rally #117, #461): the one way Rally calls an
;; application's code. Actions, value callbacks (on-change, on-select), signal observers, timers, deferred calls, dialog completions, and
;; the hooks of an element type that Rally does not define itself, all go through it to the procedure current-invoker holds, which is
;; told whose code it is.
;;
;;   (invoke-callback #:default d proc arg ...)   what (proc arg ...) gives, or d when it raised
;;       #:kind k #:name n #:element el #:owner o    what the invoker is told; without #:owner it is el's, and without el the current one
;;   current-invoker    a parameter: (thunk default invocation -> any). It calls thunk, or does not, and answers
;;                      with its result or default. An application sets its own, to run callbacks with limits of its own, or to
;;                      report by owner. It runs as the program's code itself, and thunk runs as the owner's
;;   invocation         whose code is called, and for what:
;;       kind      'callback, 'observer, 'timer, or, of an element type's hooks, 'layout, 'paint, 'semantics or 'event
;;       name      the property or hook, such as 'on-change or 'paint, or #f
;;       owner     an owner (owner.rkt), or #f for the program itself
;;       element   the element, or #f where there is none, as for a signal's observer
;;       from      the owner whose code set it off, by setting a signal for one, or #f for the program or a person
;;       called    the procedure, where it is told: what else names an observer?
;;   guarded-invoker    the default: catches every raise (a raised value that is no exception and a
;;                      break too), logs it to the rally topic at the error level, answers default
;;   direct-invoker     calls the thunk and lets a raise out: for a test that wants the error
;;
;; What it does not cover: procedures an application gives that compute a value for Rally (a
;; computed signal's thunk, an item source's label). Those raise to whoever asked for the value.
;; Nothing of a closed owner's is called: that answers the default.
;;
;; Every call is a transaction (batch.rkt; docs/DESIGN.md section 5; rally #775): the signals that it sets are told of once, when the outermost call
;; returns, and an observer, which is called through here too, is told after the call that changed its signal, not in the middle of it.
;;
;; Ending a call (rally #412). Only what is called through here can be ended from outside, since what it leaves half done is its own.
;; The loop that Rally turns itself holds breaks back (call-in-turn), and a call lets them in; what a call does to the tree or to a
;; signal is held together too (unbroken). So a break lands in the code that was called and never in Rally's own.
;;
;;   (innermost-call)     the call that the interface thread is in, or #f; call-outer: the one that it was made in
;;   (end-call! c)        breaks that thread in c, unless c is over: -> whether it did. c's invoker sees an exn:break, and
;;                        whatever it makes of that, the call answers its default
(require "../base/contract.rkt" ffi/unsafe/atomic "owner.rkt" "batch.rkt" "../base/interface-thread.rkt" "../base/site.rkt" "fault.rkt")
(define invocation-kind/c (or/c 'callback 'observer 'timer 'layout 'paint 'semantics 'event))
(define invoker/c (-> (-> any) any/c (lambda (v) (invocation? v)) any))
(provide
 invoke unbroken interruptible
 (contract-out
  [invoker/c contract?]
  [invocation-kind/c flat-contract?]
  [current-invoker (parameter/c invoker/c)]
  [guarded-invoker invoker/c]
  [direct-invoker invoker/c]
  [invocation? (-> any/c boolean?)]
  [invocation-kind (-> invocation? invocation-kind/c)]
  [invocation-name (-> invocation? (or/c #f symbol?))]
  [invocation-owner (-> invocation? (or/c #f owner?))]
  [invocation-element (-> invocation? any/c)]
  [invocation->string (-> invocation? string?)]
  [fault-owner (-> any/c invocation? (or/c #f owner?))]
  [invoke-callback (->* (procedure?) (#:default any/c #:kind invocation-kind/c #:name (or/c #f symbol?) #:element any/c #:owner (or/c #f owner?))
                        #:rest list? any)]
  ;; for the loop and its watchdog
  [call-in-turn (-> any/c (-> any) any)]
  [innermost-call (-> (or/c #f call?))]
  [call? (-> any/c boolean?)]
  [call-invocation (-> call? invocation?)]
  [call-outer (-> call? (or/c #f call?))]
  [call-seen (-> call? (or/c #f real?))]
  [set-call-seen! (-> call? (or/c #f real?) void?)]
  [end-call! (-> call? boolean?)]))

(define-logger rally)

(struct invocation (kind name owner element from called))
;; For a report: "on-change of button at notes.rkt:14:2, owner notes", and of what is no element's, which procedure
(define (invocation->string i)
  (define label (owned-label (invocation-element i)))
  (define what (or (invocation-name i) (invocation-kind i)))
  (define o (invocation-owner i))
  (define site (owned-site (invocation-element i)))
  (define called (and (not label) (not (invocation-name i)) (invocation-called i) (object-name (invocation-called i))))
  (string-append (format "~a" what) (if label (format " of ~a" label) "") (if site (format " at ~a" (site->string site)) "")
                 (if called (format " ~a" called) "") (if o (format ", owner ~a" (owner-name o)) "")))

;; Whose code was at fault where v was raised in i, as far as anyone can tell: an owner, or #f for the program. A contract between the two says so
;; itself (owned-value.rkt), and a value that a control refuses is the fault of who set it. Anything else is that of the code that ran.
(define (fault-owner v i)
  (define told (blamed-party v))
  (cond [(owner? told) told]
        [(eq? told the-program) #f]
        [(exn:fail:contract:refused? v) (invocation-from i)]
        [else (invocation-owner i)]))

(define (guarded-invoker thunk default i)
  (with-handlers ([void (lambda (e) (log-raise e i) default)])
    (thunk)))

(define (direct-invoker thunk default i) (thunk))

;; The message, and where it was raised when the exception says so. Building the text must not raise:
;; an exception's message and a value's printer are the application's.
(define (log-raise e i)
  (define text
    (with-handlers ([void (lambda (_) "a raise that could not be printed")])
      (cond
        [(exn? e)
         (define out (open-output-string))
         (parameterize ([current-error-port out]) ((error-display-handler) (exn-message e) e))
         (get-output-string out)]
        [else (format "raised ~e" e)])))
  (define place (with-handlers ([void (lambda (_) #f)]) (untold-place e text)))
  (define known? (or (invocation-called i) (invocation-name i) (invocation-owner i) (invocation-element i)))
  (define whose (if known? (with-handlers ([void (lambda (_) "")]) (format "\n   in: ~a" (invocation->string i))) ""))
  ;; the one whose code ran is named already
  (define culprit (fault-owner e i))
  (define fault
    (cond [(eq? culprit (invocation-owner i)) ""]
          [culprit (with-handlers ([void (lambda (_) "")]) (format "\n   at fault: owner ~a" (owner-name culprit)))]
          [else "\n   at fault: the program"]))
  (log-rally-error "callback failed: ~a~a~a~a" text (if place (format "\n   in the expression at: ~a" place) "") whose fault))

;; An owner's code that set it would decide about the calls of others.
(define current-invoker (make-parameter guarded-invoker (lambda (v) (check-program 'current-invoker) v) 'current-invoker))

(define (invoke-callback #:default [default (void)] #:kind [kind 'callback] #:name [name #f] #:element [element #f]
                         #:owner [owner (or (owned-owner element) (current-owner))] proc . args)
  (invoke (lambda () (apply proc args)) default kind name owner element proc))

;; The same without keywords, for what runs in every frame.
(define (invoke thunk default kind name owner element [called #f])
  (cond
    [(and owner (owner-closed? owner)) default]
    [else
     (define i (invocation kind name owner element (current-owner) called))
     (define c (and (eq? (interface-thread) (current-thread))
                    (call i (current-thread) innermost (or held? (if innermost (call-breaks? innermost) (break-enabled))) #f #f)))
     (define use (current-invoker))
     ;; a transaction (batch.rkt; rally #775): what the call changes is told when it returns, raises or is ended, inside the call still
     (define (run)
       (cond [c (in-call c owner thunk)]
             [(in-transaction?) (begin0 (run-as owner thunk) (tell-pending!))]
             [else (call-as-transaction (lambda () (run-as owner thunk)))]))
     (define (ask) (if (current-owner) (run-as #f (lambda () (use run default i))) (use run default i)))
     ;; one that was ended answers its default, also where the invoker lets the break out, which Rally's own does not: it is spared the
     ;; handler, since this runs for every change that a frame shows
     (if (and c (not (eq? use guarded-invoker)))
         (with-handlers ([(lambda (e) (and (exn:break? e) (call-ended? c))) (lambda (_) default)])
           (ask))
         (ask))]))

;; ---- calls that can be ended -----------------------------------------------------------------------------------------

;; A call on the interface thread. breaks?: whether what it calls hears breaks. ended?: whether somebody asked for its end.
;; seen: the watchdog's, when it first saw it.
(struct call (invocation thread outer breaks? [ended? #:mutable] [seen #:mutable]))
(define innermost #f)     ; the interface thread's alone to set
(define held? #f)         ; whether the loop holds breaks back
(define (innermost-call) innermost)

;; Runs thunk with breaks heard, and not in tail position: a program that rally/live compiled puts marks on its calls, and one on the frame that
;; has parameterize-break's own takes that away for a moment. A loop that does nothing else is stopped by Racket at just that
;; moment, time after time, and then never hears the break (Racket 9.3).
(define (hearing-breaks thunk) (parameterize-break #t (call-with-values thunk results)))
(define results values)
(set! results values)      ; so that the compiler does not see through it, and make the call above a tail call

(define (in-call c owner thunk)
  (define b (new-transaction))
  (dynamic-wind
   (lambda () (set! innermost c) (when b (open-transaction! b)))
   (lambda ()
     (begin0 (if (and (call-breaks? c) (not (break-enabled))) (hearing-breaks (lambda () (run-as owner thunk))) (run-as owner thunk))
             (if b (close-transaction! b) (tell-pending!))))
   (lambda ()
     ;; left by a raise or a jump: its changes are told all the same, while it is still the call that is in progress
     (if b (close-transaction! b) (tell-pending!))
     (define outer (call-outer c))
     (set! innermost outer)
     ;; asked for too late, the break is still to come: it is not the next call's
     (when (call-ended? c) (with-handlers ([exn:break? void]) (parameterize-break #t (void))))
     ;; the break for one further out landed in c
     (when (let up ([o outer]) (and o (or (call-ended? o) (up (call-outer o))))) (break-thread (current-thread))))))

(define (end-call! c)
  ;; no other thread runs between the look and the break
  (start-atomic)
  (define there? (let up ([o innermost]) (and o (or (eq? o c) (up (call-outer o))))))
  (when there?
    (set-call-ended?! c #t)
    (break-thread (call-thread c)))
  (end-atomic)
  there?)

;; For the loop: thunk is a turn's work. Calls that wait for a turn inside them, as for a dialog's answer, are not at work
;; meanwhile. hold?: whether breaks wait, but where the application's code is called.
;; A call that waits is in a transaction, which the turns inside it are no part of, or a window would show nothing new while a dialog is
;; open: what the call has changed so far is told before the turn, as part of the call, and after the turn it goes on with nothing pending.
(define (call-in-turn hold? thunk)
  (define waiting innermost)
  (define was-held? held?)
  (call-outside-transaction
   (lambda () (if (or waiting was-held? hold?) (in-turn hold? thunk waiting was-held?) (thunk)))))     ; nothing to change, as in a test's turn
(define (in-turn hold? thunk waiting was-held?)
  (dynamic-wind
   (lambda () (set! innermost #f) (set! held? (and hold? #t)))
   (lambda () (if hold? (parameterize-break #f (thunk)) (thunk)))
   (lambda ()
     (let up ([o waiting]) (when o (set-call-seen! o #f) (up (call-outer o))))
     (set! innermost waiting)
     (set! held? was-held?))))

;; In a call, body is Rally's own work, which a break must not leave half done; the application's code that it calls through the
;; invoker or as interruptible still hears one.
(define-syntax-rule (unbroken body ...)
  (let ([work (lambda () body ...)])
    (if (and (innermost-call) (break-enabled)) (parameterize-break #f (work)) (work))))
(define (interruptible thunk)
  (if (and innermost (call-breaks? innermost) (not (break-enabled))) (hearing-breaks thunk) (thunk)))

(module+ test
  (require rackunit racket/logging)
  (define (logged thunk)
    (define seen '())
    (define result
      (with-intercepted-logging (lambda (v) (set! seen (cons (vector-ref v 1) seen))) thunk
        #:logger (current-logger) 'error 'rally))
    (cons result seen))

  (test-case "a callback's result comes back"
    (check-equal? (invoke-callback + 1 2) 3)
    (check-equal? (invoke-callback #:default 'd (lambda () 'v)) 'v))

  (test-case "every raise is caught and logged, and answers the default"
    (for ([raise-it (in-list (list (lambda () (error "boom")) (lambda () (raise 'boom))
                                   (lambda () (let/ec k (raise (exn:break "boom" (current-continuation-marks) k))))))])
      (define r (logged (lambda () (invoke-callback #:default 'd raise-it))))
      (check-equal? (car r) 'd)
      (check-equal? (length (cdr r)) 1)
      (check-regexp-match #rx"boom" (cadr r))))

  (test-case "an application's invoker is the one used"
    (define calls 0)
    (parameterize ([current-invoker (lambda (thunk default i) (set! calls (add1 calls)) (thunk))])
      (check-equal? (invoke-callback string-append "a" "b") "ab"))
    (check-equal? calls 1)
    (parameterize ([current-invoker direct-invoker])
      (check-exn #rx"boom" (lambda () (invoke-callback (lambda () (error "boom")))))))

  (test-case "the invoker is told whose code it calls, and runs as the program's itself"
    (define o (make-owner 'notes))
    (define told '())
    (define (telling thunk default i)
      (set! told (cons (list (invocation-kind i) (invocation-name i) (invocation-owner i) (current-owner)) told))
      (thunk))
    (parameterize ([current-invoker telling])
      (invoke-callback #:name 'on-change void)
      (check-eq? (invoke-callback #:owner o #:kind 'timer current-owner) o)
      (call-as-owner o (lambda () (invoke-callback void) (check-false (invoke-callback #:owner #f current-owner)))))
    (check-equal? (reverse told) (list (list 'callback 'on-change #f #f) (list 'timer #f o #f) (list 'callback #f o #f) (list 'callback #f #f #f)))
    (check-exn #rx"owner's code cannot" (lambda () (call-as-owner o (lambda () (current-invoker direct-invoker))))))

  (test-case "nothing of a closed owner's is called"
    (define o (make-owner 'notes))
    (close-owner! o)
    (check-equal? (invoke-callback #:owner o #:default 'd (lambda () 'v)) 'd))

  ;; ---- ending a call ----
  ;; Runs body on an interface thread of its own, in a turn; helper is given a thunk that waits until a call is in progress.
  (define (on-loop body)
    (define result (make-channel))
    (thread (lambda () (claim-interface-thread!) (channel-put result (call-in-turn #t body))))
    (channel-get result))
  (define (end-when-in! name)
    (thread (lambda ()
              (let look ()
                (define c (innermost-call))
                (if (and c (eq? (invocation-name (call-invocation c)) name)) (end-call! c) (begin (sleep 0.001) (look)))))))
  (define (forever) (let loop () (loop)))
  (define-syntax-rule (quiet body ...) (cdr (cons (logged (lambda () body ...)) (void))))

  (test-case "a call that does not return is ended with its default, whatever the invoker does with the break"
    (for ([invoker (list guarded-invoker direct-invoker (lambda (thunk default i) (with-handlers ([exn:fail? (lambda (_) 'other)]) (thunk))))])
      (define answers
        (parameterize ([current-invoker invoker])
          (on-loop (lambda ()
                     (end-when-in! 'stuck)
                     (list (invoke-callback #:name 'stuck #:default 'ended forever)
                           (break-enabled)
                           (invoke-callback #:default 'd (lambda () (sleep 0.01) 'next)))))))
      (check-equal? answers '(ended #f next))))

  (test-case "ending a call ends it through the calls inside it"
    (define answers
      (on-loop (lambda ()
                 (define t (thread (lambda ()
                                     (let look ()
                                       (define c (innermost-call))
                                       (if (and c (call-outer c)) (end-call! (call-outer c)) (begin (sleep 0.001) (look)))))))
                 (define inner #f)
                 (list (invoke-callback #:default 'outer-ended
                                        (lambda () (let loop () (set! inner (invoke-callback #:default 'inner-ended (lambda () (sleep 0.005) 'ran))) (loop))))
                       (invoke-callback (lambda () 'next))))))
    (check-equal? answers '(outer-ended next)))

  (test-case "a break waits while Rally's own work goes on, and one for a call that is over does not reach the next"
    (define steps '())
    (define answers
      (on-loop (lambda ()
                 (define (work) (unbroken (set! steps (cons 'begun steps)) (end-call! (innermost-call)) (sleep 0.01) (set! steps (cons 'whole steps))))
                 (list (invoke-callback #:default 'ended (lambda () (work) (sleep 0.01) (set! steps (cons 'after steps)) 'returned))
                       ;; asked for as it returns, with breaks off till the end
                       (invoke-callback #:default 'ended (lambda () (parameterize-break #f (end-call! (innermost-call)) 'returned)))
                       (invoke-callback (lambda () (sleep 0.01) 'next))))))
    (check-equal? steps '(whole begun))
    (check-equal? (car answers) 'ended)
    (check-not-false (memq (cadr answers) '(ended returned)))
    (check-equal? (caddr answers) 'next))

  (test-case "a call that waits for a turn inside it cannot be ended meanwhile"
    (check-equal? (on-loop (lambda ()
                             (invoke-callback (lambda ()
                                                (define c (innermost-call))
                                                (call-in-turn #t (lambda () (list (end-call! c) (innermost-call))))))))
                  '(#f #f))))
