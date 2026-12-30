#lang racket/base
;; Key profiles and keys in sequence (rally #691), through the public modules: one switch changes the menus, the texts, the fields,
;; the lists and the cells of a window; what a sequence waits for shows and can be left; and what the Emacs profile does in a text.
(require rackunit racket/list racket/string rally rally/transfer rally/owners rally/grid rally/editor (except-in rally/element text-run)
         (except-in rally/test text-run) (only-in rally-kit/main key-profile-picker command-palette)
         (only-in "../rally/private/elements/menu-strip.rkt" menu-bar-frame menu-bar-frame-strip menu-strip-open-menu)
         (only-in "../rally/private/controls/menu.rkt" menu-entries menu-item-shortcut menu-item-label))

(define-syntax-rule (with-profile p body ...)
  (dynamic-wind (lambda () (set-key-profile! p))
                (lambda () (parameterize ([current-key-os 'unix] [current-clipboard (memory-clipboard "copied")]) body ...))
                (lambda () (set-key-profile! system-key-profile))))
(define ran '())
(define (act id keys) (action id (symbol->string id) #:keys keys #:run (lambda () (set! ran (cons id ran)))))
(define commands (list (act 'save '((meta #\s))) (act 'open '((meta #\o))) (act 'close '((meta #\w))) (act 'quit '((meta #\q))) (act 'find '((meta #\f))) (act 'new '((meta #\n)))))
;; A window with a menu bar above el
(define (window . els)
  (set! ran '())
  (define f (menu-bar-frame (apply column #:grow 1 els) #:bar (menu-bar (bar-menu "&File" commands) (bar-menu "&Edit" (edit-menu))) #:os 'unix))
  (values f (make-headless f #:width 500 #:height 400 #:theme test-theme)))
(define (keys! h . ks)
  (for/last ([k (in-list ks)])
    (define l (if (pair? k) k (list k)))
    (begin0 (headless-key! h (last l) #:mods (drop-right l 1)) (headless-frame! h))))
(define (C k) (list 'control k)) (define (M k) (list 'alt k))
(define (type h s) (for ([c (in-string s)]) (root-text-input! (headless-root h) (quote commit) (string c))) (headless-frame! h))
(define (signs h)     ; what the window says of a sequence
  (for*/list ([o (in-list (root-overlays (headless-root h)))] #:when (eq? (element-type-name (element-type o)) 'tooltip)) (property o 'text)))
(define (a-text s) (text-view (text-document s) #:grow 1 #:name "Text"))
(define (said t) (editor-state-string (text-view-document t)))
(define (at t) (define s (text-view-state-of t)) (sort (list (text-view-state-anchor s) (text-view-state-caret s)) <))

(test-case "the menu shows and hears the keys of the profile in use, and the switch is at once"
  (with-profile system-key-profile
    (define t (a-text "one two"))
    (define-values (f h) (window t))
    (root-focus! (headless-root h) t)
    (define (shown)
      (headless-key! h #\f #:mods '(alt))
      (begin0 (for/list ([e (in-list (menu-entries (menu-strip-open-menu (menu-bar-frame-strip f))))]) (menu-item-shortcut e))
              (keys! h 'escape 'escape)))
    (check-equal? (shown) '("Ctrl+S" "Ctrl+O" "Ctrl+W" "Ctrl+Q" "Ctrl+F" "Ctrl+N"))
    (keys! h (C #\s)) (check-equal? ran '(save))
    (set-key-profile! emacs-key-profile) (headless-frame! h)
    (keys! h (C #\x) (C #\s)) (check-equal? ran '(save save))
    (keys! h (C #\x) (C #\f)) (check-equal? (car ran) 'open)
    (keys! h (C #\x) (C #\c)) (check-equal? (car ran) 'quit)
    (keys! h (C #\x) #\k) (check-equal? (car ran) 'close)
    (keys! h (C #\s)) (check-equal? (car ran) 'find)
    (keys! h (C #\n)) (check-equal? (car ran) 'find "Ctrl-N goes down")
    (check-equal? (said t) "one two" "and nothing was typed")
    (set-key-profile! system-key-profile) (headless-frame! h)
    (keys! h (C #\n)) (check-equal? (car ran) 'new)
    (check-equal? (shown) '("Ctrl+S" "Ctrl+O" "Ctrl+W" "Ctrl+Q" "Ctrl+F" "Ctrl+N"))))

(test-case "what a sequence waits for shows, and can be left"
  (with-profile emacs-key-profile
    (define t (a-text "one two"))
    (define-values (f h) (window t))
    (root-focus! (headless-root h) t)
    (keys! h (C #\x))
    (check-equal? (signs h) '("Ctrl+X \u2026"))
    (keys! h (C #\g))
    (check-equal? (signs h) '())
    (keys! h #\k) (check-equal? ran '() "the sequence was over")
    (keys! h (C #\x) 'escape) (check-equal? (signs h) '())
    ;; a key that goes on with nothing is not typed, and that is said
    (define before (said t))
    (keys! h (C #\x) #\q)
    (check-equal? (said t) before) (check-equal? (signs h) '("Ctrl+X Q does nothing"))
    (type h "z") (check-true (string-contains? (said t) "z") "the next one is")
    (check-equal? ran '())
    ;; an input method may give the letter
    (keys! h (C #\x)) (type h "k") (check-equal? ran '(close))
    ;; the pointer ends it
    (keys! h (C #\x)) (headless-click! h 100 200) (headless-frame! h) (check-equal? (signs h) '())))

(test-case "moving and selecting"
  (with-profile emacs-key-profile
    (define t (a-text "one two\nthree four\nfive"))
    (define-values (f h) (window t))
    (root-focus! (headless-root h) t)
    (keys! h (C #\e)) (check-equal? (at t) '(7 7))
    (keys! h (C #\n)) (check-true (> (car (at t)) 7))
    (keys! h (C #\a)) (check-equal? (at t) '(8 8))
    (keys! h (M #\f)) (check-equal? (at t) '(13 13))
    (keys! h (M #\b) (C #\f)) (check-equal? (at t) '(9 9))
    (keys! h (M #\>)) (check-equal? (at t) '(23 23))
    (keys! h (M #\<) (C #\space) (M #\f)) (check-equal? (at t) '(0 3) "moves select from the mark")
    (keys! h (C #\n) (C #\g)) (check-equal? (- (cadr (at t)) (car (at t))) 0 "Ctrl-G gives the mark up")
    (keys! h (C #\x) #\h) (check-equal? (at t) '(0 23))))

(test-case "cutting, and pasting what was cut earlier"
  (with-profile emacs-key-profile
    (define t (a-text "one two three\nfour"))
    (define-values (f h) (window t))
    (root-focus! (headless-root h) t)
    (keys! h (M #\<) (M #\d)) (check-equal? (said t) " two three\nfour")
    (keys! h (C #\y)) (check-equal? (said t) "one two three\nfour")
    ;; cuts one after the other are one
    (keys! h (M #\<) (M #\d) (M #\d) (C #\y)) (check-equal? (said t) "one two three\nfour")
    (keys! h (C #\e) (M 'backspace)) (check-equal? (said t) "one two \nfour")
    (keys! h (C #\y)) (check-equal? (said t) "one two three\nfour")
    (keys! h (M #\y)) (check-equal? (said t) "one two one two\nfour" "the cut before it, in its place")
    (keys! h (C #\/) (C #\/)) (check-equal? (said t) "one two \nfour")
    (keys! h (M #\<) (C #\k)) (check-equal? (said t) "\nfour")
    (keys! h (C #\k)) (check-equal? (said t) "four" "at the end of a line, the line's end")
    (keys! h (C #\y)) (check-equal? (said t) "one two \nfour")
    (keys! h (M #\<) (C #\space) (M #\f) (M #\w) (M #\>) (C #\y)) (check-equal? (said t) "one two \nfourone")))

(test-case "a field and a cell have the keys too, and a password goes into no history"
  (with-profile emacs-key-profile
    (define secret (text-field "hidden" #:name "Password" #:obscured? #t))
    (define name (text-field "one two" #:name "Name"))
    (define-values (f h) (window secret name))
    (define r (headless-root h))
    (root-focus! r secret) (keys! h (C #\a) (C #\k)) (check-equal? (text-field-text secret) "")
    (root-focus! r name) (keys! h (C #\a) (C #\k)) (check-equal? (text-field-text name) "")
    (keys! h (C #\y)) (check-equal? (text-field-text name) "one two")
    (keys! h (M #\y)) (check-false (string-contains? (text-field-text name) "hidden"))
    (keys! h (C #\x) (C #\s)) (check-equal? ran '(save))
    (keys! h (C #\x) #\u) (check-equal? (text-field-text name) "")))

(test-case "a list, and keys that stand for the arrows"
  (with-profile emacs-key-profile
    (define now (signal "a"))
    (define l (list-view #:source (list-source '("a" "b" "c")) #:selected now #:on-select (lambda (x) (signal-set! now x)) #:name "Letters" #:grow 1))
    (define-values (f h) (window l))
    (root-focus! (headless-root h) l)
    (keys! h (C #\n) (C #\n)) (check-equal? (signal-ref now) "c")
    (keys! h (C #\p)) (check-equal? (signal-ref now) "b")
    (check-equal? ran '())))

(test-case "Alt with a letter that the profile uses opens no menu"
  (with-profile emacs-key-profile
    (define t (a-text "one two"))
    (define-values (f h) (window t))
    (root-focus! (headless-root h) t)
    (keys! h (M #\<) (M #\f)) (check-equal? (at t) '(3 3))
    (check-false (menu-strip-open-menu (menu-bar-frame-strip f)))
    (keys! h (M #\e)) (check-true (menu? (menu-strip-open-menu (menu-bar-frame-strip f))) "another does")))

(test-case "a program's own profile, sequences of actions and of #:keys, and three keys"
  (define mine (key-profile 'mine "Mine" #:from emacs-key-profile #:commands (hasheq 'new '((sequence (control #\c) (control #\p) #\n)))))
  (with-profile mine
    (define t (a-text ""))
    (define pressed 0)
    (define-values (f h) (window (column #:grow 1 #:keys (hash '(sequence (control #\c) #\t) (lambda () (set! pressed (add1 pressed)))) t)))
    (root-focus! (headless-root h) t)
    (keys! h (C #\c) (C #\p)) (check-equal? (signs h) '("Ctrl+C Ctrl+P \u2026"))
    (keys! h #\n) (check-equal? ran '(new))
    (keys! h (C #\c) #\t) (check-equal? pressed 1) (check-equal? (said t) "")))

(test-case "who pastes: the profile's own key is the person's, an owner's code is not"
  (define part (make-owner 'part))
  (define who '())
  (define (check! t) (dynamic-wind (lambda () (set-paste-check! (lambda (el by) (set! who (cons by who)) (eq? by 'person)))) t (lambda () (set-paste-check! #f))))
  (with-profile emacs-key-profile
    (define t (call-as-owner part (lambda () (a-text "one "))))
    (define-values (f h) (window t))
    (root-focus! (headless-root h) t)
    (check! (lambda ()
              (keys! h (M #\>) (C #\y)) (check-equal? (said t) "one copied") (check-equal? who '(person))
              (keys! h (M #\<) (M #\d) (M #\>) (C #\space) (C #\a) (C #\w) (C #\y) (M #\y))
              (check-equal? (remove-duplicates who) '(person))
              (define before (said t))
              (call-as-owner part (lambda () (text-view-run! t 'paste-earlier) (text-view-run! t 'paste)))
              (check-equal? (said t) before)
              (check-equal? (car who) 'program))))
  (check-exn #rx"an owner's code cannot call this" (lambda () (call-as-owner part (lambda () (set-key-profile! emacs-key-profile))))))

(test-case "the picker, and what the command palette shows"
  (with-profile system-key-profile
    (define chosen (signal 'system))
    (set-key-profile! (signal-map (lambda (id) (find-key-profile id)) chosen))
    (define p (key-profile-picker #:value chosen #:on-change (lambda (id) (signal-set! chosen id))))
    (define-values (f h) (window p))
    (root-focus! (headless-root h) (car (element-children p)))
    (keys! h 'down)
    (check-equal? (signal-ref chosen) 'emacs) (check-eq? (current-key-profile) emacs-key-profile)
    (check-equal? (action-keys-now (car commands)) '((sequence (control #\x) (control #\s))))
    (keys! h (C #\p)) (check-equal? (signal-ref chosen) 'system)))

(test-case "a grid's cell: its own keys, and the menus' beside them, as while a cell is edited with the usual keys"
  (with-profile emacs-key-profile
    (define edits '())
    (define g (grid-view #:source (grid-source #:rows (lambda () 3) #:columns (lambda () 2) #:cell (lambda (r c) "one two"))
                         #:on-edit (lambda (e) (set! edits (cons e edits))) #:name "Cells" #:grow 1))
    (define-values (f h) (window g))
    (root-focus! (headless-root h) g)
    (grid-view-select! g (grid-selection 0 0 0 0)) (keys! h (C #\n)) (grid-view-begin-edit! g) (headless-frame! h)
    (keys! h (C #\a) (C #\space) (M #\f) (C #\w))
    (check-true (grid-view-editing? g))
    (keys! h (C #\x) (C #\s))
    (check-equal? ran '(save)) (check-true (grid-view-editing? g))
    (keys! h (C #\m)) (check-equal? (map cell-edit-text edits) '(" two") "Ctrl-M is Return")))
