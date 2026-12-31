#lang racket/base
;; Who asked for a paste, and whether the program lets it be done (tree/paste-check.rkt; rally #503). Through the public modules, as a
;; program and an extension of it would; the extension has the owner `part`, and its texts are its own.
(require rackunit racket/list rally rally/transfer rally/owners rally/grid rally/editor rally/element
         (only-in rally/test make-headless headless-root headless-key! headless-click! headless-right-click! light-theme memory-clipboard)
         (only-in "../rally/private/tree/clipboard.rkt" clipboard clipboard-read clipboard-write clipboard-forms))

(define part (make-owner 'part))
(define-syntax-rule (as-part body ...) (call-as-owner part (lambda () body ...)))
(define (a-text #:keymap [keymap #f] #:styled? [styled? #f] #:menu [menu #f])
  (define t (text-view (make-editor-state "") #:styled? styled? #:grow 1))
  (when keymap (set-property! t 'keymap keymap))
  (when menu (set-property! t 'context-menu menu))
  t)
(define (shown . els) (make-headless (apply column els) #:width 400 #:height 500 #:theme light-theme))
(define (said t) (editor-state-string (text-view-document t)))
(define (focused! hl el) (root-focus! (headless-root hl) el))
(define (middle el) (define b (element-absolute-bounds el)) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))
(define (click-on! hl el) (define-values (x y) (middle el)) (headless-click! hl x y))
;; Opens the menu of el by a right press, and clicks the entry called title.
(define (choose! hl el title)
  (define-values (x y) (middle el))
  (headless-right-click! hl x y)
  (define menu (car (root-overlays (headless-root hl))))
  (define entry (let find ([n (accessibility-root menu)])
                  (cond [(equal? (accessibility-node-name n) title) n] [else (ormap find (accessibility-node-children n))])))
  (define b (accessibility-node-bounds entry))
  (headless-click! hl (+ (rect-x b) 10) (+ (rect-y b) (/ (rect-h b) 2))))

(define (call-with-check f thunk) (dynamic-wind (lambda () (set-paste-check! f)) thunk (lambda () (set-paste-check! #f))))

;; Runs body with a clipboard that holds "copied" and a check that lets the person paste, and in the part's elements nobody else.
;; -> who asked, oldest first, and how often the clipboard was read
(define reads 0)
(define (asked body)
  (define who '()) (set! reads 0)
  (define c (memory-clipboard "copied"))
  (parameterize ([current-clipboard (clipboard-with-count c)])
    (call-with-check (lambda (el by) (set! who (cons by who)) (or (eq? by 'person) (not (element-owner el)))) body))
  (reverse who))
(define (clipboard-with-count c)
  (clipboard (lambda (wanted on-answer) (set! reads (add1 reads)) ((clipboard-read c) wanted on-answer)) (clipboard-write c) (clipboard-forms c)))
(define-syntax-rule (check-refused t body ...)
  (begin (check-equal? (asked (lambda () body ...)) '(program))
         (check-equal? reads 0 "the clipboard is not read")
         (check-equal? (said t) "")))
(define-syntax-rule (check-taken t body ...)
  (begin (check-equal? (asked (lambda () body ...)) '(person))
         (check-equal? (said t) "copied")))

;; ---- the person ------------------------------------------------------------------------------------------

(test-case "the system's key for Paste is the person's, in a text view, a field and a grid's cell"
  (define t (as-part (a-text)))
  (define hl (shown t))
  (check-taken t (focused! hl t) (headless-key! hl #\v #:mods '(meta)))
  (define f (as-part (text-field "")))
  (define hf (shown f))
  (check-equal? (asked (lambda () (focused! hf f) (headless-key! hf #\v #:mods '(meta)))) '(person))
  (check-equal? (text-field-value f) "copied")
  (define g (as-part (grid-view #:grow 1 #:source (grid-source #:rows (lambda () 2) #:columns (lambda () 2) #:cell (lambda (r c) "") #:editable? (lambda (r c) #t))
                                #:on-edit void)))
  (define hg (shown g))
  (grid-view-select! g (grid-selection 0 0 0 0))
  (focused! hg g)
  (check-equal? (asked (lambda () (headless-key! hg 'enter) (headless-key! hg #\v #:mods '(meta)))) '(person)))

(test-case "Paste, and Paste as Plain Text, in the menu that Rally shows are the person's, also in a menu that the part gives"
  (for ([title '("Paste" "Paste as Plain Text")])
    (define t (as-part (a-text #:styled? #t)))
    (define hl (shown t))
    (check-taken t (choose! hl t title)))
  (define t (as-part (a-text #:menu (edit-entries))))
  (define hl (shown t))
  (check-taken t (choose! hl t "Paste")))

(test-case "a button of the program's that is called Paste is the person's"
  (define t (as-part (a-text)))
  (define b (button "Paste" #:focus-on-press? #f #:action (action 'paste "&Paste" #:edit 'paste)))
  (define hl (shown b t))
  (check-taken t (focused! hl t) (click-on! hl b)))

;; ---- not the person --------------------------------------------------------------------------------------------

(test-case "a command that the part runs"
  (define t (as-part (a-text)))
  (define hl (shown t))
  (check-refused t (as-part (text-view-run! t 'paste))))

(test-case "an entry that the part takes out of Rally's menu"
  (define t (as-part (a-text #:styled? #t)))
  (define hl (shown t))
  (define (entry id) (findf (lambda (a) (and (action? a) (eq? (action-id a) id))) ((property t 'context-menu) t)))
  (check-refused t (as-part ((entry 'paste-plain))))
  ;; and one that it calls something else
  (define asks (action-with (entry 'paste) #:title "Yes"))
  (set-property! t 'context-menu (list asks))
  (check-refused t (choose! hl t "Yes")))

(test-case "another key of the part's keymap, by name and by a procedure"
  (for ([command (list 'paste (lambda (c) 'paste))])
    (define t (as-part (a-text #:keymap (hash #\a command))))
    (define hl (shown t))
    (check-refused t (focused! hl t) (headless-key! hl #\a))))

(test-case "a button of the part's, whatever it is called"
  (for ([title '("Yes" "Paste")])
    (define t (as-part (a-text)))
    (define b (as-part (button "Yes" #:focus-on-press? #f #:action (action 'paste title #:edit 'paste))))
    (define hl (shown b t))
    (check-refused t (focused! hl t) (click-on! hl b))))

(test-case "a button of the program's that is called something else"
  (define t (as-part (a-text)))
  (define b (button "Yes" #:focus-on-press? #f #:action (action 'yes "Yes" #:edit 'paste)))
  (define hl (shown b t))
  (check-refused t (focused! hl t) (click-on! hl b)))

(test-case "what the part does while the person pastes elsewhere"
  (define t (as-part (a-text)))
  (define mine (text-field "" #:on-change (lambda (_) (as-part (text-view-run! t 'paste)))))
  (define hl (shown mine t))
  (check-equal? (asked (lambda () (focused! hl mine) (headless-key! hl #\v #:mods '(meta)))) '(person program))
  (check-equal? (text-field-value mine) "copied")
  (check-equal? (said t) ""))

(test-case "a second paste for one press"
  (define t #f)
  (set! t (as-part (a-text #:keymap (hash '(meta #\v) (lambda (c) (text-view-run! t 'paste) 'paste)))))
  (define hl (shown t))
  (check-equal? (asked (lambda () (focused! hl t) (headless-key! hl #\v #:mods '(meta)))) '(person program)))

(test-case "a press that the part makes up: an event it fires, a tree of its own, and by way of the program's code"
  (define t (as-part (a-text)))
  (define hl (shown t))
  (define key (make-key-event 'key-down #\v #:mods '(meta)))
  (check-refused t (as-part (fire! t key)))
  (define mine (as-part (a-text)))
  (check-refused mine (as-part (define h (make-headless mine #:theme light-theme))
                               (root-focus! (headless-root h) mine)
                               (root-key! (headless-root h) 'key-down #\v #:mods '(meta))))
  ;; the program's code, which the part sets off by a signal
  (define s (signal 0))
  (focused! hl t)
  (signal-observe! s (lambda (_) (root-key! (headless-root hl) 'key-down #\v #:mods '(meta))))
  (check-refused t (as-part (signal-set! s 1)))
  (define paste (action 'paste "Paste" #:edit 'paste))
  (signal-observe! s (lambda (_) (root-perform! (headless-root hl) paste)))
  (check-equal? (asked (lambda () (as-part (signal-set! s 2)))) '(program program))
  ;; the same while the person clicks something of the part's
  (define b (as-part (button "Next" #:focus-on-press? #f #:action (lambda () (signal-set! s 3)))))
  (define h2 (shown b))
  (check-equal? (asked (lambda () (click-on! h2 b))) '(program program))
  (check-equal? (said t) ""))

(test-case "the program's code by itself, with no input"
  (define t (as-part (a-text)))
  (define hl (shown t))
  (focused! hl t)
  (check-refused t (root-perform! (headless-root hl) (action 'paste "Paste" #:edit 'paste))))

;; ---- the check ---------------------------------------------------------------------------------------------------

(test-case "without a check every paste is done, as before"
  (define t (as-part (a-text)))
  (define hl (shown t))
  (parameterize ([current-clipboard (memory-clipboard "copied")]) (as-part (text-view-run! t 'paste)))
  (check-equal? (said t) "copied"))

(test-case "an owner's code cannot set it, and the check runs as the program's code; one that raises refuses"
  (define rx #rx"set-paste-check!: an owner's code cannot call this.*part")
  (check-exn rx (lambda () (as-part (set-paste-check! (lambda (el who) #t)))))
  (check-exn rx (lambda () (as-part (set-paste-check! #f))))
  (define t (as-part (a-text)))
  (define hl (shown t))
  (define owner 'none)
  (define (part-pastes!) (as-part (text-view-run! t 'paste)))
  (parameterize ([current-clipboard (memory-clipboard "copied")])
    (call-with-check (lambda (el who) (set! owner (current-owner)) #f) part-pastes!))
  (check-false owner)
  (parameterize ([current-clipboard (memory-clipboard "copied")] [current-invoker (lambda (thunk default i) (with-handlers ([void (lambda (_) default)]) (thunk)))])
    (call-with-check (lambda (el who) (error "broken")) part-pastes!))
  (check-equal? (said t) ""))
