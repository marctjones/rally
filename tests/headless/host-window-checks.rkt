#lang racket/base
;; host/window.rkt on the headless host (RALLY_HOST=headless), run in its own process by
;; tests/rally-headless-host-test.rkt: the host services an application uses, with no OS and
;; no racket/gui.
(require rackunit racket/list syntax/macro-testing "../../host/window.rkt" "../../controls/simple.rkt" "../../layout.rkt"
         "../../theme/default.rkt" "../../system-look.rkt" (only-in "../../private/test-kit.rkt" wait-until) (only-in "../../theme.rkt" set-theme-source! theme-axis) (only-in "../../controls/base.rkt" element-look look-ref) "../../menu-bar.rkt" "../../root.rkt" "../../geom.rkt" "../../private/element-author.rkt"
         "../../elements/menu-strip.rkt" "../../host/native/backend.rkt" (except-in "../../host/native/driver.rkt" current-event-wrapper)
         (only-in "../../elements/text-field.rkt" text-field text-field-value)
         (only-in "../../signal.rkt" signal signal-set!) (only-in "../../elements/signal-view.rkt" signal-view))

(check-eq? (current-host) 'headless)
(define w (open-window (column (text "x")) #:title "headless" #:width 200 #:height 100 #:theme light-theme))

(define (turns n) (for ([_ (in-range n)]) (run-host-step! #:timeout 0.05)))

(test-case "call-soon runs at the host's next turn, not before"
  (define ran? #f)
  (call-soon (lambda () (set! ran? #t)))
  (check-false ran?)
  (turns 1)
  (check-true ran?))

(test-case "call-after runs once after its delay; a cancelled one never runs"
  (define log '())
  (define cancel (call-after 20 (lambda () (set! log (cons 'cancelled log)))))
  (call-after 20 (lambda () (set! log (cons 'after log))))
  (cancel)
  (for ([_ (in-range 20)] #:break (pair? log)) (run-host-step! #:timeout 0.05))
  (turns 2)
  (check-equal? log '(after)))

(test-case "the clipboard is in memory"
  (set-clipboard-text! "copied")
  (check-equal? (wait-for-answer request-clipboard-text) "copied"))

(test-case "choose-file answers from current-file-choice, later, on the host's thread"
  (define got 'none)
  (parameterize ([current-file-choice (lambda (mode title dir name filters multiple?)
                                        (list (format "~a:~a:~a" mode name (caar filters))))])
    (choose-file w 'save (lambda (ps) (set! got ps)) #:name "a.md" #:filters '(("Markdown" ("*.md"))))
    (check-eq? got 'none)
    (for ([_ (in-range 10)] #:break (not (eq? got 'none))) (run-host-step! #:timeout 0.05)))
  (check-equal? got '("save:a.md:Markdown"))
  (define cancelled 'none)
  (choose-file #f 'open (lambda (ps) (set! cancelled ps)))
  (for ([_ (in-range 10)] #:break (not (eq? cancelled 'none))) (run-host-step! #:timeout 0.05))
  (check-false cancelled))

(test-case "focus! finds the element's window, and is told the window of an element that is not shown yet"
  (define more? (signal #f))
  (define first (text-field "a"))
  (define second (text-field "b"))
  (define fw (open-window (column first (signal-view more? (lambda (on?) (if on? second (text "none"))))) #:title "focus" #:theme light-theme))
  (turns 2)
  (focus! first)
  (check-eq? (root-focused (window-root fw)) first)
  (check-exn #rx"in no window yet" (lambda () (focus! second)))
  (signal-set! more? #t)
  (focus! second fw)
  (headless-window-type! fw "x")
  (turns 2)
  (check-eq? (root-focused (window-root fw)) second)
  (check-equal? (list (text-field-value first) (text-field-value second)) '("a" "bx"))
  (window-close! fw))

(test-case "set-window-title! changes the title bar's text"
  (set-window-title! w "notes.md")
  (define h (car ((headless-control) 'windows)))
  (check-equal? ((headless-control) 'title h) "notes.md"))

(test-case "choose-file 'folder asks the host for one folder"
  (define got 'none)
  (parameterize ([current-file-choice (lambda (mode title dir name filters multiple?)
                                        (list (format "~a:~a:~a" mode dir multiple?)))])
    (choose-file w 'folder (lambda (ps) (set! got ps)) #:directory "/tmp" #:multiple? #t)
    (for ([_ (in-range 10)] #:break (not (eq? got 'none))) (run-host-step! #:timeout 0.05)))
  ;; one folder only: #:multiple? is an open dialog's
  (check-equal? got '("folder:/tmp:#f")))

(test-case "system-appearance is the backend's, and a following window gets a theme for it"
  (check-equal? (system-appearance) (make-system-look))
  (define asked '())
  (define w2 (open-window (column (text "y")) #:follow-appearance (lambda (m) (set! asked (cons m asked)) light-theme)))
  (check-equal? (map system-look-scheme asked) '(light))
  ((headless-control) 'appearance! (make-system-look #:scheme 'dark))
  (turns 2)
  (check-equal? (map system-look-scheme asked) '(dark light))
  (window-close! w2))

(test-case "a window given no theme has Rally's own look, as the desktop asks for it; a program's theme source wins (#192)"
  (define (theme-now w) (element-theme (window-content w)))
  ((headless-control) 'appearance! (make-system-look)) (turns 2)
  (define (scheme w) (theme-axis (theme-now w) 'scheme))
  (define ok (button "OK"))
  (define w2 (open-window (column ok)))
  (check-eq? (scheme w2) 'light)
  (turns 2)
  (check-not-false (look-ref (element-look ok) 'background) "a button has its box")
  (for ([look (list (make-system-look #:scheme 'dark) (make-system-look #:high-contrast? #t) (make-system-look #:accent "#A550A7"))]
        [expected '(dark high-contrast-light light)])
    ((headless-control) 'appearance! look) (turns 2)
    (check-equal? (system-appearance) look)
    (check-eq? (scheme w2) expected))
  (window-close! w2)
  (set-theme-source! (lambda () high-contrast-theme))
  (define w3 (open-window (column (text "y"))))
  (check-eq? (theme-now w3) high-contrast-theme)
  ((headless-control) 'appearance! (make-system-look)) (turns 2)
  (check-eq? (theme-now w3) high-contrast-theme)
  (set-theme-source! #f)
  (window-close! w3))

(test-case "ask-choice answers from current-choice-answer, later"
  (define got 'none)
  (parameterize ([current-choice-answer (lambda (message buttons) (index-of buttons "Don't Save"))])
    (ask-choice w "Save changes?" '("Save" "Don't Save" "Cancel") (lambda (i) (set! got i)) #:default 0)
    (check-eq? got 'none)
    (turns 2))
  (check-equal? got 1))

(test-case "a window is a value of its own, and one that is closed can only be closed again"
  (check-true (window? w)) (check-false (window? (window-root w))) (check-false (window? #f))
  (define gone (open-window (column (text "gone")) #:title "Gone"))
  (define el (window-content gone))
  (check-equal? (format "~a" gone) "#<window: \"Gone\">")
  (window-close! gone)
  (check-equal? (format "~a" gone) "#<window: \"Gone\" closed>")
  (check-true (window-closed? gone))
  (check-not-exn (lambda () (window-close! gone) (window-request-close! gone)))
  (for ([use! (in-list (list window-root window-content window-menu-strip window-placement window-to-front! window-run-frame!
                             (lambda (g) (window-resize! g 200 200)) (lambda (g) (set-window-title! g "x"))
                             (lambda (g) (window-set-fullscreen! g #t)) (lambda (g) (focus! el g))
                             (lambda (g) (open-window (column (text "z")) #:owner g))
                             (lambda (g) (ask-choice g "Still?" '("Yes") void)) (lambda (g) (choose-file g 'open void))
                             headless-close-box! (lambda (g) (headless-activate! g #t)) (lambda (g) (headless-window-type! g "a"))))])
    (check-exn #rx"open-window[?].*\"Gone\" closed" (lambda () (use! gone))))
  (check-exn exn:fail:contract? (lambda () (window-close! 'w))))

(test-case "a window is an event that is ready once it has closed"
  (define a (open-window (column (text "a")))) (define b (open-window (column (text "b")) #:owner a))
  (define heard (for/list ([w (list a a b)]) (thread (lambda () (sync w)))))
  (check-false (sync/timeout 0 a b))
  (headless-close-box! a) (turns 2)
  (check-eq? (sync/timeout 0 a) a) (check-eq? (sync/timeout 0 a) a) (check-eq? (sync/timeout 0 b) b)
  (for ([t heard]) (check-not-false (sync/timeout 5 t))))

(test-case "wait-for-answer runs the loop until the answer, and nests inside a handler"
  (define order '())
  (define outer
    (parameterize ([current-choice-answer (lambda (message buttons) 0)])
      (wait-for-answer
       (lambda (done)
         (call-soon
          (lambda ()
            ;; a handler that itself needs an answer before it returns
            (define inner (wait-for-answer (lambda (d) (call-after 10 (lambda () (d 'inner))))))
            (set! order (cons inner order))
            (ask-choice w "Quit?" '("Quit" "Cancel")
                        (lambda (i) (set! order (cons i order)) (done 'outer)))))))))
  (check-equal? outer 'outer)
  (check-equal? (reverse order) '(inner 0)))

(test-case "a window stays while #:can-close? says no or raises, and the program can still close it (#187)"
  (define answer (lambda () #f))
  (define closed 0)
  (define w (open-window (column (text "unsaved")) #:can-close? (lambda () (answer))
                         #:on-close (lambda () (set! closed (add1 closed)))))
  (headless-close-box! w) (turns 2)
  (check-false (window-closed? w))
  (set! answer (lambda () (error "no answer")))
  (define out (open-output-string))
  (parameterize ([current-error-port out]) (headless-close-box! w) (turns 2))
  (check-false (window-closed? w) "a question that fails keeps the window")
  (check-equal? closed 0 "and on-close waits for the close")
  (set! answer (lambda () #t))
  (headless-close-box! w) (turns 2)
  (check-true (window-closed? w))
  (check-equal? closed 1)
  ;; a question answered later, as an alert is
  (define w2 (open-window (column (text "unsaved")) #:can-close? (lambda () (call-soon (lambda () (window-close! w2))) #f)))
  (headless-close-box! w2) (turns 3)
  (check-true (window-closed? w2))
  ;; a question that closes the window itself, then says yes
  (define w3 (open-window (column (text "z")) #:can-close? (lambda () (window-close! w3) #t)
                          #:on-close (lambda () (set! closed (add1 closed)))))
  (headless-close-box! w3) (turns 2)
  (check-equal? closed 1 "closed by the program, so on-close does not run"))

(test-case "a program's own Close asks as the close box does, and an answer may come later (#282)"
  (define asked 0) (define closed 0) (define go! #f)
  (define w (open-window (column (text "unsaved")) #:can-close? (lambda (close!) (set! asked (add1 asked)) (set! go! close!))
                         #:on-close (lambda () (set! closed (add1 closed)))))
  (window-request-close! w) (turns 2)
  (check-equal? (list asked closed (window-closed? w)) '(1 0 #f))
  (headless-close-box! w) (turns 2)
  (check-equal? (list asked closed (window-closed? w)) '(2 0 #f) "the person said Cancel, and tries again")
  (go!) (go!)
  (check-equal? (list asked closed (window-closed? w)) '(2 1 #t) "closed once")
  (window-request-close! w)
  (check-equal? (list asked closed) '(2 1) "a closed window asks nothing")
  (define w2 (open-window (column (text "z")) #:on-close (lambda () (set! closed (add1 closed)))))
  (window-request-close! w2)
  (check-equal? (list closed (window-closed? w2)) '(2 #t))
  (define owner (open-window (column (text "owner"))))
  (define ask (open-window (column (text "ask")) #:owner owner #:modal? #t))
  (window-request-close! owner)
  (check-false (window-closed? owner) "it waits for its modal window")
  (window-close! ask) (window-close! owner))

(test-case "#:on-close runs when the person closes a window, not when the program does"
  (define closed 0)
  (define w3 (open-window (column (text "z")) #:on-close (lambda () (set! closed (add1 closed)))))
  (define answer (wait-for-answer (lambda (done) (headless-close-box! w3) (call-after 200 (lambda () (done (window-closed? w3))))))) 
  (check-true answer)
  (check-equal? closed 1)
  (define w4 (open-window (column (text "z")) #:on-close (lambda () (set! closed (add1 closed)))))
  (window-close! w4)
  (turns 2)
  (check-equal? closed 1))

(test-case "the menu bar is drawn: set-menu-bar! fills the strip; host keys reach its shortcuts and Alt"
  (define ran '())
  (define tree (column (text "doc")))
  (define w5 (open-window tree #:width 300 #:height 200 #:theme light-theme))
  (check-eq? (window-content w5) tree)
  (define strip (window-menu-strip w5))
  (check-not-false strip "every host but cocoa draws its bar")
  (set-menu-bar! (menu-bar (bar-menu "&File" (menu-command "Save" (lambda () (set! ran (cons 'save ran)))
                                                           #:shortcut '(meta #\s)))))
  (turns 2)
  (check-true (> (rect-h (element-bounds strip)) 0))
  (check-true (>= (rect-y (element-absolute-bounds tree)) (rect-h (element-bounds strip))) "the tree is below the bar")
  ;; keys as the GTK and Win32 backends post them: Mod is Control off macOS
  (define h (native-window-handle w5))
  (define mod (if (eq? (system-type 'os) 'macosx) 'meta 'control))
  ((headless-control) 'post! (host-key h 'key-down #\s (list mod)))
  (turns 2)
  (check-equal? ran '(save))
  ((headless-control) 'post! (host-key h 'key-down 'alt '()))
  ((headless-control) 'post! (host-key h 'key-up 'alt '(alt)))
  (turns 2)
  (check-eqv? (menu-strip-active-index strip) 0 "Alt alone enters the bar")
  (check-eq? (root-focused (window-root w5)) strip)
  ((headless-control) 'post! (host-key h 'key-down 'down '()))
  (turns 2)
  (check-eqv? (menu-strip-open-index strip) 0)
  ;; a palette or a dialog has no bar
  (define tree6 (column (text "palette")))
  (define w6 (open-window tree6 #:menu-bar? #f))
  (check-false (window-menu-strip w6))
  (check-eq? (root-element (window-root w6)) tree6)
  (window-close! w6)
  (window-close! w5))

(test-case "headless-window-key! and headless-window-type! reach a window as the keyboard does"
  (define ran '())
  (define field (text-field))
  (define w7 (open-window (column field) #:width 300 #:height 200 #:theme light-theme))
  (set-menu-bar! (menu-bar (bar-menu "File" (menu-command "Save" (lambda () (set! ran (cons 'save ran)))
                                                          #:shortcut '(meta #\s)))))
  (turns 2)
  (root-focus! (window-root w7) field)
  (headless-window-type! w7 "hi")
  (turns 2)
  (check-equal? (text-field-value field) "hi" "typed text goes to the focused element")
  (headless-window-key! w7 #\s #:mods (list (if (eq? (system-type 'os) 'macosx) 'meta 'control)))
  (turns 2)
  (check-equal? ran '(save) "Mod-s is the shortcut's, once")
  (check-equal? (text-field-value field) "hi" "the shortcut typed nothing")
  (window-close! w7))

(test-case "current-event-wrapper: every event, queued thunk and timer runs inside the application's wrapper"
  (define inside (make-parameter #f))
  (define seen '())
  (define w8
    (parameterize ([current-event-wrapper (lambda (thunk) (parameterize ([inside #t]) (thunk)))])
      (call-soon (lambda () (set! seen (cons (list 'soon (inside)) seen))))
      (call-after 1 (lambda () (set! seen (cons (list 'after (inside)) seen))))
      (open-window (column (text "w")) #:width 100 #:height 50 #:theme light-theme)))
  (set-menu-bar! (menu-bar (bar-menu "File" (menu-command "Go" (lambda () (set! seen (cons (list 'menu (inside)) seen)))
                                                          #:shortcut '(meta #\g)))))
  (headless-window-key! w8 #\g #:mods (list (if (eq? (system-type 'os) 'macosx) 'meta 'control)))
  (wait-until w8 (lambda () (= (length seen) 3)) #:what "the queued thunk, the timer and the command")
  (check-equal? (sort (map car seen) symbol<?) '(after menu soon))
  (check-true (andmap cadr seen) "each ran inside the wrapper")
  (window-close! w8))

(test-case "a callback sees the parameters of the code that gave it, on whatever thread the loop runs"
  (define who (make-parameter 'nobody))
  (define seen (make-hasheq))
  (define (note! k) (hash-set! seen k (who)) #t)
  (define ((note k) . _) (note! k))
  (define ok (button "OK" #:action (note 'action)))
  (define owned #f)
  (define w9
    (parameterize ([who 'opener])
      (ask-choice #f "Yes?" '("Yes") (note 'answer))
      (call-soon (note 'soon)) (call-after 0 (note 'after)) (request-clipboard-text (note 'clipboard))
      (open-window (column ok) #:can-close? (lambda () (note! 'can-close?)) #:on-close (note 'on-close) #:on-activate (note 'on-activate)
                   #:follow-appearance (lambda (look) (hash-set! seen 'follow (who)) #f))))
  (parameterize ([who 'owned]) (set! owned (open-window (column (text "o")) #:owner w9 #:on-close (note 'owned-close))))
  (hash-remove! seen 'follow)
  (headless-activate! w9 #t)
  ((headless-control) 'appearance! (make-system-look #:scheme 'dark))
  (turns 2)
  (focus! ok) (headless-window-key! w9 'enter)
  (turns 3)
  (parameterize ([who 'closer]) (window-request-close! w9))
  (check-equal? (hash-ref seen 'owned-close) 'owned)
  (hash-remove! seen 'owned-close)
  (check-equal? (sort (hash-keys seen) symbol<?) '(action after answer can-close? clipboard follow on-activate on-close soon))
  (for ([(k v) (in-hash seen)]) (check-equal? v 'opener (symbol->string k)))
  (window-close! owned)
  (check-exn #rx"set-event-wrapper!.*current-event-wrapper"
             (lambda () (convert-syntax-error (set-event-wrapper! void)))))

(test-case "racket/gui was never loaded"
  (check-false (module-declared? 'racket/gui/base #f)))

(window-close! w)
