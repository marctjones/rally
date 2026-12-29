#lang racket/base
;; Views from other code (rally #411, #461; docs/DESIGN.md section 5): whose code is called, what an owner's code can reach, and what
;; is left of its view when it raises. All through the public modules, as a program and an extension of it would.
(require rackunit racket/list rally rally/system rally/owners rally/element (only-in rally/editor decoration-set virtual-text inline-view text-view make-editor-state) (only-in rally/test make-headless headless-root headless-frame! headless-key! headless-click!
                                                           light-theme memory-clipboard current-clipboard)
         rally/describe rally/description (only-in rally/dev rally-reload!))

(define (show el #:w [w 300] #:h [h 200]) (make-headless el #:width w #:height h #:theme light-theme))
;; Runs body with an invoker that notes what it is told and what was raised: -> the notes, oldest first, each (list kind name owner message-or-#f)
(define (noting body)
  (define told '())
  (define (note! i m) (set! told (cons (list (invocation-kind i) (invocation-name i) (invocation-owner i) m) told)))
  (parameterize ([current-invoker (lambda (thunk default i)
                                    (with-handlers ([exn:fail? (lambda (e) (note! i (exn-message e)) default)])
                                      (begin0 (thunk) (note! i #f))))])
    (body))
  (reverse told))
(define (raised told) (filter fourth told))
(define-syntax-rule (refused rx o body ...) (check-exn rx (lambda () (call-as-owner o (lambda () body ...)))))

;; ---- whose code ---------------------------------------------------------------------------------------

(test-case "what is made in an owned view is its owner's, and its callbacks reach the invoker with the owner"
  (define o (make-owner 'notes))
  (define inside #f) (define ran '())
  (define mine (button "Mine" #:action (lambda () (set! ran (cons (current-owner) ran)))))
  (define view (owned-view o (lambda () (set! inside (button "Theirs" #:action (lambda () (set! ran (cons (current-owner) ran))))) (column inside))))
  (define hl (show (column mine view)))
  (check-eq? (element-owner inside) o)
  (check-false (element-owner mine))
  (check-false (element-owner view))
  (check-true (owned-view-made? view))
  (define told
    (noting (lambda () (for ([b (list mine inside)]) (root-focus! (headless-root hl) b) (headless-key! hl 'enter)))))
  (check-equal? ran (list o #f))
  (check-equal? (for/list ([t told] #:when (memq (second t) '(action))) (third t)) (list #f o)))

;; Inputs become an element later, while the code of whoever shows them runs, or the program's.
(define (inputs-in-text shown-by b)   ; -> the button that b's inputs became in a text view of shown-by's, how to press it, and who ran
  (define ran '())
  (define marks
    (call-as-owner b
      (lambda ()
        (decoration-set (list (virtual-text 1 (inline-view (inputs button-type #:key 'go (inputs text-type "Go")
                                                                   #:action (lambda () (set! ran (cons (current-owner) ran)))))))))))
  (define (make) (text-view (signal (make-editor-state "hello")) #:name "Note" #:width 200 #:height 100 #:decorations marks))
  (define top (if shown-by (owned-view shown-by make) (make)))
  (define hl (show top))
  (headless-frame! hl)
  (define go (for/first ([e (in-list (element-descendants top))] #:when (eq? (element-type e) button-type)) e))
  (values go (lambda () (root-focus! (headless-root hl) go) (headless-key! hl 'enter)) (lambda () ran)))

(test-case "inputs keep the owner of who made them, whoever shows them"
  (for ([shown-by (in-list (list (make-owner 'notes) #f))])
    (define b (make-owner 'mail))
    (define-values (go press! ran) (inputs-in-text shown-by b))
    (check-eq? (element-owner go) b)
    (check-eq? (element-owner (car (element-children go))) b "and so do the inputs in them")
    (press!)
    (check-equal? (ran) (list b))
    (close-owner! b)
    (press!)
    (check-equal? (ran) (list b) "nothing of a closed owner's is called")))

(test-case "the program's inputs stay the program's in an owner's view"
  (define mine (inputs button-type (inputs text-type "Mine")))
  (define view (owned-view (make-owner 'notes) (lambda () (inputs stack-type mine))))
  (define made (car (element-children view)))
  (check-true (owner? (element-owner made)))
  (check-false (element-owner (car (element-children made)))))

(test-case "inputs of another owner make a new element, and of the same owner bring the one there is up to date"
  (define a (make-owner 'a)) (define b (make-owner 'b))
  (define (label o s) (call-as-owner o (lambda () (inputs text-type s))))
  (check-true (same-inputs? (label a "x") (label a "x")))
  (check-false (same-inputs? (label a "x") (label b "x")))
  (define el (inputs->element (label a "x")))
  (check-eq? (update-element! el (label a "y")) el)
  (define other (update-element! el (label b "y")))
  (check-not-eq? other el)
  (check-eq? (element-owner other) b))

(test-case "observers, computed signals, actions and jobs keep the owner of who gave them"
  (define o (make-owner 'notes))
  (define s (signal 1))
  (define seen '())
  (define (see what) (set! seen (cons (cons what (current-owner)) seen)))
  (define a (call-as-owner o (lambda ()
                               (signal-observe! s (lambda (_) (see 'observer)))
                               (action 'do "Do" #:run (lambda () (see 'action))))))
  (signal-observe! s (lambda (_) (see 'mine)))
  (signal-set! s 2)
  (perform a)
  (check-equal? (sort (map car (filter (lambda (p) (eq? (cdr p) o)) seen)) symbol<?) '(action observer))
  (check-equal? (cdr (assq 'mine seen)) #f))

(test-case "a hook of an owner's element type is called through the invoker, and one that raises leaves the rest of the window"
  (define o (make-owner 'charts))
  (define bad (signal '()))
  (define (fails! hook) (when (memq hook (signal-peek bad)) (error hook "refused")))
  (define-element chart
    #:properties (properties [value 0 measure paint])
    #:layout (lambda (el c) (fails! 'layout) (constraints-clamp c (size 40 (+ 20 (property el 'value)))))
    #:paint (lambda (el g w h) (fails! 'paint) (void)))
  (define c #f)
  (define after (text "after"))
  (define hl (show (column (owned-view o (lambda () (set! c (chart)) c)) after)))
  (headless-frame! hl)
  (define was (element-size c))
  (signal-set! bad '(layout paint))
  (define told (noting (lambda () (set-property! c 'value 30) (headless-frame! hl))))
  (check-not-false (member (list 'layout 'layout o "layout: refused") told))
  (check-not-false (member (list 'paint 'paint o "paint: refused") told))
  (check-equal? (element-size c) was "the last good layout stays")
  (signal-set! bad '())
  (set-property! c 'value 50) (headless-frame! hl)
  (check-equal? (size-h (element-size c)) 70.0)
  (check-equal? (rect-y (element-absolute-bounds after)) 70))

(test-case "a refused description is told of with its view and its owner"
  (define o (make-owner 'tasks))
  (define s (signal (text/data "good")))
  (define view #f)
  (define hl (show (owned-view o (lambda () (set! view (description-view s)) view))))
  (define at '())
  (parameterize ([current-invoker (lambda (thunk default i)
                                    (with-handlers ([exn:fail? (lambda (_) (set! at (cons i at)) default)]) (thunk)))])
    (signal-set! s "no description")
    (headless-frame! hl))
  (check-equal? (length at) 1)
  (check-eq? (invocation-owner (car at)) o)
  (check-eq? (invocation-element (car at)) view))

;; ---- a view that cannot be made, and an owner that is closed ----------------------------------------------

(test-case "a view whose maker raises, or gives no element, is told of and is empty; the rest shows"
  (define o (make-owner 'broken))
  (for ([make (list (lambda () (error "no view")) (lambda () 'nothing))] [rx (list #rx"no view" #rx"owned-view.*element")])
    (define view #f) (define after (text "after"))
    (define told (noting (lambda () (set! view (owned-view o make)) (show (column view after)))))
    (check-equal? (map third (raised told)) (list o))
    (check-regexp-match rx (fourth (car (raised told))))
    (check-equal? (map second (raised told)) '(make-view))
    (check-false (owned-view-made? view))
    (check-equal? (size-h (element-size view)) 0.0)
    (check-equal? (rect-y (element-absolute-bounds after)) 0)))

(test-case "nothing of a closed owner's runs, and its view stays as it was"
  (define o (make-owner 'notes))
  (define ran 0) (define b #f) (define s (signal "a")) (define done (make-semaphore 0)) (define t #f)
  (define view (owned-view o (lambda ()
                               (signal-observe! s (lambda (_) (set! ran (add1 ran))))
                               (set! b (button "Go" #:action (lambda () (set! ran (add1 ran)))))
                               (while-attached! b (lambda () (set! t (thread (lambda () (sync never-evt)))) (lambda () (semaphore-post done)))))))
  (define hl (show view))
  (check-false (thread-dead? t))
  (close-owner! o)
  (check-true (thread-dead? t))
  (root-focus! (headless-root hl) b) (headless-key! hl 'enter)
  (signal-set! s "b")
  (check-equal? ran 0)
  (check-true (owned-view-made? view))
  (check-false (owned-view-made? (owned-view o (lambda () (text "late"))))))

;; ---- what an owner can reach ------------------------------------------------------------------------------

;; A window with the program's field and an owned view of one button. in: runs as the owner.
(define o (make-owner 'notes))
(define secret (text-field "secret"))
(define theirs #f) (define outer #f)
(define view (owned-view o (lambda () (set! theirs (button "Theirs")) (set! outer (column theirs)) outer)))
(define hl (show (column secret view)))
(define r (headless-root hl))
(define-syntax-rule (in body ...) (call-as-owner o (lambda () body ...)))

(test-case "walking up stops at the edge of the view, for the owner's code only"
  (check-eq? (in (element-parent theirs)) outer)
  (check-false (in (element-parent outer)))
  (check-equal? (in (element-ancestors theirs)) (list outer))
  (check-eq? (in (element-root theirs)) outer)
  (check-eq? (element-parent outer) view)
  (check-eq? (element-root theirs) (root-element r))
  (check-eq? (last (element-ancestors theirs)) (root-element r)))

(test-case "a root says what is the owner's and nothing of the rest"
  (root-focus! r secret)
  (check-eq? (root-focused r) secret)
  (check-false (in (root-focused r)))
  (check-false (in (root-caret-rect r)))
  (check-false (in (root-hit r 5 5)))
  (define b (element-absolute-bounds theirs))
  (check-not-false (in (root-hit r (+ 2 (rect-x b)) (+ 2 (rect-y b)))))
  (in (root-focus! r theirs))
  (check-eq? (in (root-focused r)) theirs)
  (check-equal? (in (list (root-width r) (root-height r))) '(300 200)))

(test-case "what reads, changes or sends input to the rest of the window is refused, and names the owner"
  (define rx #rx"an owner's code cannot .*notes")
  (root-focus! r secret)
  (refused rx o (root-element r))
  (refused rx o (root-focus! r secret))
  (refused rx o (root-focus! r #f))
  (refused rx o (root-key! r 'char #\x))
  (refused rx o (root-pointer! r 'pointer-down 5 5 #:button 'left))
  (refused rx o (root-text-input! r 'commit "x"))
  (refused rx o (root-add-key-hook! r void))
  (refused rx o (root-add-frame-hook! r void))
  (refused rx o (root-set-theme! r light-theme))
  (refused rx o (root-close! r))
  (refused rx o (root-perform! r void))
  (refused rx o (fire! secret (make-key-event 'char #\x)))
  (refused rx o (focus! secret))
  (refused rx o (root-open-overlay! r (text "over all") #:anchor (rect 0 0 1 1) #:kind 'modal))
  (check-equal? (text-field-value secret) "secret")
  (check-eq? (root-focused r) secret))

(test-case "what is the whole program's is refused"
  (define rx #rx"an owner's code cannot .*notes")
  (refused rx o (set-theme-source! (lambda () light-theme)))
  (refused rx o (quit-application!))
  (refused rx o (set-app-name! "Notes"))
  (refused rx o (set-menu-bar! (menu-bar)))
  (refused rx o (rally-reload!))
  (refused rx o (current-invoker direct-invoker))
  (refused rx o (current-watchdog-limit #f))
  (refused rx o (set-paste-check! (lambda (el who) #t)))
  (refused rx o (set-tray! #f))
  (refused rx o (set-global-key! '(meta #\k) (action 'k "K" #:run void))))

(test-case "the owner's own overlay opens, is its own, and closes; its on-dismiss is its code"
  (define by 'nobody)
  (define pop (in (text "more")))
  (in (root-open-overlay! r pop #:anchor (element-absolute-bounds theirs) #:kind 'menu #:on-dismiss (lambda () (set! by (current-owner)))))
  (define mine (text "mine"))
  (root-open-overlay! r mine #:anchor (rect 0 0 1 1) #:kind 'menu)
  (check-equal? (in (root-overlays r)) (list pop))
  (refused #rx"cannot" o (root-close-overlay! r mine))
  (root-close-overlay! r mine)
  (root-dismiss-overlay! r pop)
  (check-eq? by o)
  (check-equal? (root-overlays r) '()))

(test-case "an event that an owner sends itself does not leave its view"
  (define heard '())
  (define inside #f)
  (define v (owned-view o (lambda () (set! inside (button "In")) (column inside #:keys (hash 'f5 (lambda () (set! heard (cons 'theirs heard))))))))
  (define hl (show (column v #:keys (hash 'f5 (lambda () (set! heard (cons 'program heard))) 'f6 (lambda () (set! heard (cons 'program heard)))))))
  (in (fire! inside (make-key-event 'key-down 'f6)))
  (check-equal? heard '())
  (in (fire! inside (make-key-event 'key-down 'f5)))
  (check-equal? heard '(theirs))
  (fire! inside (make-key-event 'key-down 'f6))
  (check-equal? heard '(program theirs)))

(test-case "a tree that an owner makes for itself is its own"
  (check-equal? (in (define own (text-field ""))
                    (define h (make-headless own #:theme light-theme))
                    (root-focus! (headless-root h) own)
                    (root-key! (headless-root h) 'key-down #\a) (root-key! (headless-root h) 'char #\a)
                    (text-field-value own))
                "a"))

(test-case "what an owned view paints is clipped to it"
  (define c #f)
  (define v (owned-view o (lambda () (set! c (canvas (lambda (g w h s) (void)) #:width 50 #:height 500)) c) #:height 40))
  (define hl (show (column v (text "under"))))
  (check-equal? (size-h (element-size v)) 40.0))
