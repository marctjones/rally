#lang racket/base
;; The GTK 4 host on a real display server (rally #53), Xvfb or a headless Wayland compositor:
;; run by tests/rally-gtk-host-test.rkt in a process of its own. Checks that need a tool the machine
;; lacks are skipped, and say so:
;;   input            xdotool (X11 only): real pointer and key events reach the tree
;;   drags            xdotool (X11 only): between two windows, and with another process (drag-peer.rkt), both ways
;;   another program  xclip (X11 only): a paste from a clipboard owner that is slow to answer
;;   accessibility    librally_accesskit built, an AT-SPI bus and python3 with Atspi
;;   appearance       python3 with Gio, to stand in for the desktop settings portal
;; A missing GTK 4 or display skips everything.
(require rackunit racket/list racket/string racket/system racket/port racket/file racket/math racket/runtime-path
         (only-in xml read-xml) racket/logging
         (only-in racket/os getpid) compiler/find-exe "../../drag.rkt"
         "../../host/native/driver.rkt" "../../host/native/placement.rkt" "../../host/native/accesskit.rkt" "../../host/gtk/backend.rkt"
         "../../accessibility.rkt" "../../semantics.rkt" "../../root.rkt" "../../input.rkt" "../../element.rkt" "../../geom.rkt" "../../layout.rkt"
         "../host-contract.rkt" "../../controls/simple.rkt" "../../controls/menu.rkt" "../../elements/scroll-area.rkt" "../../elements/text-field.rkt" "../../theme/default.rkt"
         "../../elements/text-view.rkt" (only-in "../../rally-text/state.rkt" editor-state-string)
         "../../elements/slider.rkt" "../../elements/progress.rkt")
(define-runtime-path atspi-check "atspi-check.py")
(define-runtime-path atspi-text-check "atspi-text-check.py")
(define-runtime-path atspi-controls-check "atspi-controls-check.py")
(define-runtime-path fake-portal "fake-settings-portal.py")
(define-runtime-path drag-peer "drag-peer.rkt")

(define (skip why) (printf "skipped: ~a\n" why))
(define (run ms)
  (define t0 (current-inexact-milliseconds))
  (let loop () (when (< (current-inexact-milliseconds) (+ t0 ms)) (native-host-step! gtk-backend #:timeout 0.01) (loop))))
(define (sh fmt . args) (string-trim (with-output-to-string (lambda () (system (apply format fmt args))))))
(define x11? (and (getenv "DISPLAY") (not (getenv "WAYLAND_DISPLAY"))))
(define xdotool? (and x11? (find-executable-path "xdotool")))
(define python (for/or ([p '("python3.12" "python3")]) (find-executable-path p)))
(define (python-has? module) (and python (system (format "~a -c 'import gi; gi.require_version(\"~a\", \"2.0\") if \"~a\" == \"Atspi\" else None; from gi.repository import ~a' 2>/dev/null" python module module module))))
(define (clipboard-now)
  (define got 'none)
  (native-request-clipboard-text gtk-backend (lambda (s) (set! got s)))
  (for ([_ (in-range 60)] #:when (eq? got 'none)) (run 50))
  got)
(define (centre el) (define a (element-absolute-bounds el)) (values (exact-round (+ (rect-x a) (/ (rect-w a) 2))) (exact-round (+ (rect-y a) (/ (rect-h a) 2)))))

(define ok? (gtk-available?))
;; GTK records the files its dialogs choose: keep them out of the user's own list, and start from none
(define data-home (make-temporary-directory))
(putenv "XDG_DATA_HOME" (path->string data-home))
(cond
  [(not (eq? ok? #t)) (skip ok?)]
  [else
   (check-host-contract gtk-backend #:clipboard? #t #:maximizes? (not x11?))
   (when xdotool?
     (test-case "with no window open, an alert and a file dialog stand alone and answer (#75)"
       ;; there is no window manager and no other window: the new dialog has the keyboard
       (define (answer key)
         (thread (lambda () (sleep 1.5) (sh "xdotool key ~a" key))))
       (define (ask key)
         (native-host-wait gtk-backend
                           (lambda (done)
                             (native-window-ask-choice! gtk-backend "Quit?" '("Quit" "Stay") done #:default 0)
                             (answer key))))
       (check-equal? (ask "Return") 0)
       (check-false (ask "Escape"))
       (check-false (native-host-wait gtk-backend
                                      (lambda (done)
                                        (native-window-choose-file! gtk-backend 'open done #:title "Open alone")
                                        (answer "Escape"))))
       (run 300)))
   (define presses 0)
   (define ok (button "OK" #:action (lambda () (set! presses (add1 presses)))))
   (define field (text-field ""))
   (define target (button "Menu" #:context-menu (lambda () (menu (list (menu-item "Copy" void) menu-separator (menu-item "Paste" void))))))
   (define wheeled (scroll-area #:grow 1 (apply column (for/list ([i 30]) (text (format "row ~a" i))))))
   (define (scroll-y) (scroll-area-offset wheeled))
   (define nw (open-native-window gtk-backend (column #:padding 8 #:gap 8 ok field target wheeled)
                                  #:title "Rally GTK checks" #:width 320 #:height 220 #:theme light-theme
                                  #:follow-appearance (lambda (m) (if (eq? m 'dark) dark-theme light-theme))))
   (define r (native-window-root nw))
   (run 1000)
   (printf "GTK 4 host on ~a: ~a x ~a points at scale ~a\n" (if x11? "X11" "Wayland") (root-width r) (root-height r) (root-scale r))

   (test-case "a window that belongs to another opens, waits its turn and closes with it (#252)"
     (define owner (open-native-window gtk-backend (column (button "Owner")) #:width 300 #:height 200 #:theme light-theme))
     (define find (open-native-window gtk-backend (column (button "Find")) #:width 200 #:height 100 #:min-width 150 #:min-height 80
                                      #:owner owner #:theme light-theme))
     (define ask (open-native-window gtk-backend (column (button "Ask")) #:width 200 #:height 100 #:resizable? #f
                                     #:owner owner #:modal? #t #:theme light-theme))
     (run 500)
     (check-equal? (list (root-width (native-window-root ask)) (root-height (native-window-root ask))) '(200 100))
     (define p (native-window-placement find))
     (check-equal? (list (placement-x p) (placement-y p)) '(#f #f) "GTK 4 tells no position")
     (check-equal? (list (placement-width p) (placement-height p)) '(200 100))
     (native-window-close! ask)
     (run 100)
     (native-window-close! owner)
     (run 100)
     (check-false (memq find (open-windows gtk-backend))))

   (test-case "a window draws Rally's tree at the window's size and scale"
     (check-true (pair? (native-window-frame-times nw)) "a frame was presented")
     (check-true (> (rect-w (element-bounds ok)) 0))
     (check-true (positive? (root-scale r))))

   ;; GTK draws from a timer of its frame clock: the loop has to wake for it, or the last thing typed
   ;; stays unseen until the next event
   (test-case "a change reaches the screen with no further input"
     ;; two frames close together: the second waits for the frame clock's timer
     (define (draws) (gtk-window-draw-times (native-window-handle nw)))
     (define (show s)
       (define drawn (draws))
       (define t0 (current-inexact-milliseconds))
       (set-text-field-value! field s)
       (native-window-render! nw)
       (let loop () (when (and (eq? drawn (draws)) (< (- (current-inexact-milliseconds) t0) 3000))
                      (native-host-step! gtk-backend #:timeout 2) (loop)))
       (- (current-inexact-milliseconds) t0))
     (run 500)
     (for ([i 5])
       (check-true (< (show (format "unprompted ~a" i)) 500) "drawn without waiting for another event"))
     (set-text-field-value! field ""))

   (cond
     [(not xdotool?) (skip "pointer and keys: xdotool is not installed (or this is Wayland)")]
     [else
      (define wid (sh "xdotool search --name 'Rally GTK checks' | head -1"))
      ;; without a window manager nothing gives the keyboard back to this window when a test above closes one of its own
      (sh "xdotool windowfocus ~a" wid) (run 200)
      (test-case "real pointer and key events reach the tree"
        (define-values (bx by) (centre ok))
        (sh "xdotool mousemove --window ~a ~a ~a click 1" wid bx by) (run 300)
        (check-equal? presses 1)
        (define-values (fx fy) (centre field))
        (sh "xdotool mousemove --window ~a ~a ~a click 1" wid fx fy) (run 200)
        (sh "xdotool type --window ~a --delay 20 'hello'" wid) (run 500)
        (sh "xdotool key BackSpace") (run 300)
        (check-equal? (text-field-value field) "hell"))
      (test-case "the input method composes and commits: Control+Shift+U, a code point, space"
        (set-text-field-value! field "")
        (run 200)
        (sh "xdotool key --window ~a ctrl+shift+u" wid) (run 300)
        (sh "xdotool type --window ~a --delay 20 'e9'" wid) (run 300)
        (check-not-false (hash-ref (element-data field) 'composition #f) "the composition reached the field")
        (check-equal? (text-field-value field) "" "nothing is committed yet")
        (sh "xdotool key --window ~a space" wid) (run 300)
        (check-equal? (text-field-value field) "é"))
      (test-case "the wheel reaches the element under the pointer"
        (define-values (tx ty) (centre wheeled))
        (sh "xdotool mousemove --window ~a ~a ~a click 5" wid tx ty) (run 300)
        (check-equal? (scroll-y) (* wheel-notch wheel-step) "one notch"))
      (test-case "a resize reaches the root"
        (sh "xdotool windowsize ~a 400 260" wid) (run 600)
        (check-equal? (list (root-width r) (root-height r)) '(400 260)))
      (test-case "the clipboard round-trips, and file dialogs answer a save and a cancel"
        (native-set-clipboard-text! gtk-backend "from Rally ✓") (run 100)
        (check-equal? (clipboard-now) "from Rally ✓")
        (define dir (make-temporary-directory))
        (define got 'none)
        (native-window-choose-file! nw 'save (lambda (p) (set! got p)) #:title "Save notes" #:directory dir
                                    #:name "out.md" #:filters '(("Markdown" ("*.md"))))
        (run 2000)
        (sh "xdotool search --name 'Save notes' windowfocus key Return") (run 1500)
        (check-equal? got (list (path->string (build-path dir "out.md"))))
        (native-window-choose-file! nw 'open (lambda (p) (set! got p)) #:title "Open notes" #:directory dir)
        (run 2000)
        (sh "xdotool search --name 'Open notes' windowfocus key Escape") (run 1000)
        (check-false got "cancelled")
        (set! got 'none)
        (native-window-choose-file! nw 'folder (lambda (p) (set! got p)) #:title "Pick a folder" #:directory dir)
        (run 2000)
        (sh "xdotool search --name 'Pick a folder' windowfocus key Escape") (run 1000)
        (check-false got "folder dialog cancelled")
        (set! got 'none)
        (native-window-choose-file! nw 'open (lambda (p) (set! got p)) #:title "Open several" #:directory dir #:multiple? #t)
        (run 2000)
        (sh "xdotool search --name 'Open several' windowfocus key Escape") (run 1000)
        (check-false got "multiple-file dialog cancelled")
        (delete-directory/files dir))
      (test-case "drags between two windows and with another application (#16)"
        (define heard '())
        (define (hear! . v) (set! heard (append heard (list v))))
        (define (heard!) (begin0 heard (set! heard '())))
        (define pear
          (text "pear" #:height 60 #:drag (lambda (x y) (drag (drag-data #:text "pear ✓" #:files '("/tmp/pear 1.txt") #:value 'pear)
                                                              #:preview (text "a pear") #:on-end (lambda (a) (hear! 'ended a))))))
        (define basket
          (text "basket" #:height 60
                #:drop (drop-target #:over drop-event-action
                                    #:on-drop (lambda (e action)
                                                (define d (drop-event-data e))
                                                (hear! action (drag-data-text d) (drag-data-files d) (drag-data-value d))))))
        (define (open title el) (open-native-window gtk-backend (column #:align 'stretch el) #:title title #:width 200 #:height 60 #:theme light-theme))
        (define from (open "Rally drag from" pear))
        (define to (open "Rally drag to" basket))
        (define-values (peer peer-out peer-in _err)
          (subprocess #f #f (current-error-port) (find-exe) "-l" "racket/base" "-e" (format "(require (submod (file ~s) main))" (path->string drag-peer))))
        (define said '())
        (define reader (thread (lambda () (let loop () (define v (read peer-out)) (unless (eof-object? v) (set! said (append said (list v))) (loop))))))
        (define (wait-for done?) (for ([_ 100] #:unless (done?)) (run 50)))
        (define (said!) (begin0 said (set! said '())))
        (dynamic-wind
         void
         (lambda ()
           (for ([_ 400] #:unless (member '(ready) said)) (run 50))
           (check-equal? (said!) '((ready)))
           ;; there is no window manager: they are put side by side, clear of the others
           (define (wid-of title) (sh "xdotool search --name '~a' | head -1" title))
           (for ([title '("Rally drag from" "Rally drag to" "Rally drag peer")] [y '(500 600 700)])
             (sh "xdotool windowmove ~a 600 ~a windowraise ~a" (wid-of title) y (wid-of title)))
           (run 500)
           ;; from and to are places on the screen; in steps, with the loop running, as a hand does it
           (define (drag! x0 y0 x1 y1)
             (sh "xdotool mousemove ~a ~a" x0 y0) (run 100)
             (sh "xdotool mousedown 1") (run 100)
             (for ([i (in-range 1 11)])
               (define (part a b) (exact-round (+ a (* (/ i 10) (- b a)))))
               (sh "xdotool mousemove ~a ~a" (part x0 x1) (part y0 y1)) (run 60))
             (sh "xdotool mousemove ~a ~a" (add1 x1) y1) (run 400)
             (sh "xdotool mouseup 1") (run 100))
           (define (ended?) (assq 'ended heard))

           (drag! 650 530 650 630)
           (wait-for ended?)
           (check-equal? (heard!) '((move "pear ✓" ("/tmp/pear 1.txt") pear) (ended move)) "to another window, value and all")

           (drag! 650 530 650 790)
           (wait-for (lambda () (and (ended?) (pair? said))))
           (check-equal? (said!) '((dropped copy "pear ✓" ("/tmp/pear 1.txt"))) "to another application, a copy")
           (check-equal? (heard!) '((ended copy)))

           (drag! 650 730 650 630)
           (wait-for (lambda () (and (pair? heard) (pair? said))))
           (check-equal? (heard!) '((copy "from the peer ✓" ("/tmp/a b.txt" "/tmp/dïr/#1.txt") #f)) "from another application")
           (check-equal? (said!) '((ended copy)))

           (drag! 650 530 1000 530)
           (wait-for ended?)
           (check-equal? (heard!) '((ended #f)) "let go where nothing takes it")

           (sh "xdotool mousemove 650 530 mousedown 1") (run 100)
           (for ([x '(660 700 760 850 900)]) (sh "xdotool mousemove ~a 530" x) (run 60))
           (sh "xdotool key Escape")
           (wait-for ended?)
           (sh "xdotool mouseup 1") (run 200)
           (check-equal? (heard!) '((ended #f)) "Escape gives it up")

           (drag! 650 530 650 630)
           (wait-for ended?)
           (check-equal? (length (heard!)) 2 "and the next drag works"))
         (lambda ()
           (close-output-port peer-in)
           (for ([_ 60] #:when (eq? (subprocess-status peer) 'running)) (run 50))
           (when (eq? (subprocess-status peer) 'running) (subprocess-kill peer #t))
           (kill-thread reader)
           (close-input-port peer-out)
           (native-window-close! from) (native-window-close! to)
           (run 100))))
      (test-case "Control-C and Control-V copy and paste in a text field and a text view"
        (define from (text-field "from a field"))
        (define to (text-field ""))
        (define view (text-view (text-document "from a view") #:grow 1))
        (define w2 (open-native-window gtk-backend (column #:padding 8 #:gap 8 from to view)
                                       #:title "Rally clipboard checks" #:width 320 #:height 220 #:theme light-theme))
        (run 800)
        (define wid2 (sh "xdotool search --name 'Rally clipboard checks' | head -1"))
        (define (click el)
          (define-values (x y) (centre el))
          (sh "xdotool mousemove --window ~a ~a ~a click 1" wid2 x y) (run 300))
        (define (keys . names) (for ([k names]) (sh "xdotool key ~a" k) (run 200)))
        (define (view-string) (editor-state-string (text-view-document view)))
        (click from) (keys "ctrl+a" "ctrl+c")
        (click to) (keys "ctrl+v")
        (check-equal? (text-field-value to) "from a field")
        (click view) (keys "ctrl+a" "ctrl+v")
        (check-equal? (view-string) "from a field")
        (keys "ctrl+a" "ctrl+c")
        (click to) (keys "ctrl+a" "ctrl+v")
        (check-equal? (text-field-value to) "from a field")

        ;; another program owns the clipboard and is stopped, so it cannot answer yet
        (define xclip (find-executable-path "xclip"))
        (cond
          [(not xclip) (skip "a slow clipboard owner: xclip is not installed")]
          [else
           (define-values (owner out in err)
             (subprocess (current-output-port) #f (current-error-port) xclip "-selection" "clipboard" "-quiet"))
           (write-string "from another program" in)
           (close-output-port in)
           (run 500)
           (dynamic-wind
            (lambda () (system (format "kill -STOP ~a" (subprocess-pid owner))))
            (lambda ()
              (keys "ctrl+a")
              (define t0 (current-inexact-milliseconds))
              (sh "xdotool key ctrl+v")
              (run 200)
              (check-true (< (- (current-inexact-milliseconds) t0) 700) "the paste did not wait")
              (check-equal? (text-field-value to) "from a field" "nothing has come yet")
              (click view)
              (keys "ctrl+a" "x")
              (check-equal? (view-string) "x" "typing goes on while the paste is out")
              (system (format "kill -CONT ~a" (subprocess-pid owner)))
              (run 500)
              (check-equal? (text-field-value to) "from another program" "it arrives in the field that asked")
              (keys "ctrl+a" "ctrl+v")
              (check-equal? (view-string) "from another program"))
            (lambda () (system (format "kill -CONT ~a" (subprocess-pid owner))) (subprocess-kill owner #t)))])
        (native-window-close! w2)
        (run 300))
      (test-case "Control with the arrows, Home, End, Backspace, Delete and Y edit as Linux programs do (#40)"
        (define field (text-field ""))
        (define view (text-view (text-document "alpha beta\ngamma delta\nlast") #:grow 1))
        (define w2 (open-native-window gtk-backend (column #:padding 8 #:gap 8 field view)
                                       #:title "Rally key checks" #:width 320 #:height 220 #:theme light-theme))
        (run 800)
        (define wid2 (sh "xdotool search --name 'Rally key checks' | head -1"))
        (define (click el)
          (define-values (x y) (centre el))
          (sh "xdotool mousemove --window ~a ~a ~a click 1" wid2 x y) (run 300))
        (define (keys . names) (for ([k names]) (sh "xdotool key ~a" k) (run 100)))
        (define (type s) (sh "xdotool type --delay 20 '~a'" s) (run 300))
        (define (value) (text-field-value field))
        (click field) (type "one two three")
        (keys "ctrl+Left") (type "X")
        (check-equal? (value) "one two Xthree" "Control-Left goes to the word's start")
        (keys "ctrl+BackSpace")
        (check-equal? (value) "one two three" "Control-Backspace deletes back a word")
        (keys "Home" "ctrl+Right") (type ",")
        (check-equal? (value) "one, two three" "Control-Right goes to the word's end")
        (keys "ctrl+Delete")
        (check-equal? (value) "one, three" "Control-Delete deletes a word forward")
        (keys "ctrl+z")
        (check-equal? (value) "one, two three")
        (keys "ctrl+y")
        (check-equal? (value) "one, three" "Control-Y redoes")
        (keys "End" "ctrl+shift+Left" "BackSpace")
        (check-equal? (value) "one, " "Control-Shift-Left selects a word")
        (define (lines) (editor-state-string (text-view-document view)))
        (click view) (keys "ctrl+End") (type "!")
        (check-equal? (lines) "alpha beta\ngamma delta\nlast!")
        (keys "ctrl+Home") (type ">")
        (keys "End") (type "<")
        (keys "Down" "Home") (type "(")
        (check-equal? (lines) ">alpha beta<\n(gamma delta\nlast!" "Home and End go to the row's ends")
        (keys "End" "ctrl+BackSpace" "ctrl+shift+Left" "BackSpace")
        (check-equal? (lines) ">alpha beta<\n(\nlast!")
        (native-window-close! w2)
        (run 300))
      (test-case "a file dialog leaves the desktop's list of recent files well formed"
        (define recent (build-path data-home "recently-used.xbel"))
        (check-true (file-exists? recent))
        (check-not-exn (lambda () (call-with-input-file recent read-xml))))
      (test-case "an alert answers with the default button, and Escape dismisses it, inside a nested wait"
        ;; GtkAlertDialog has no title: the alert is the visible window that isn't the Rally window.
        (define (alert-key key)
          (thread (lambda ()
                    (sleep 1.5)
                    (define a (for/first ([w (in-list (string-split (sh "xdotool search --onlyvisible --name '.*'")))]
                                          #:unless (equal? w wid))
                                w))
                    (when a (sh "xdotool windowfocus ~a key ~a" a key)))))
        (define (ask)
          (native-host-wait gtk-backend
                            (lambda (done)
                              (native-window-ask-choice! nw "Save changes to notes.md?" '("Don't Save" "Save" "Cancel") done
                                                         #:detail "Your changes will be lost." #:default 1))))
        (alert-key "Return")
        (check-equal? (ask) 1 "Return chose the default button")
        (alert-key "Escape")
        (check-false (ask) "Escape dismissed the alert"))
      (test-case "context menus opened and closed 300 times leave nothing behind"
        (define-values (mx my) (centre target))
        (define (cycle n) (for ([i n]) (sh "xdotool mousemove --window ~a ~a ~a click 3" wid mx my) (run 15)
                            (sh "xdotool key Escape") (run 15)))
        (cycle 50)
        (define (heap) (collect-garbage) (collect-garbage) (current-memory-use))
        (define m0 (heap))
        (cycle 300)
        (check-equal? (root-overlays r) '())
        (define grown (- (heap) m0))
        (printf "Racket heap after 300 menus: ~a KiB\n" (quotient grown 1024))
        (check-true (< grown (* 512 1024)) "under 0.5 MiB of growth"))])

   (cond
     [(not (eq? (accesskit-available?) #t)) (skip (format "accessibility: ~a" (accesskit-available?)))]
     [(not (python-has? "Atspi")) (skip "accessibility: python3 with gi's Atspi is not installed")]
     [else
      (test-case "AT-SPI sees the tree through AccessKit, and its press reaches the button"
        (define before presses)
        (define out (open-output-string))
        (define p (process*/ports out #f (current-error-port) python (path->string atspi-check) (number->string (getpid))))
        (let loop () (when (eq? ((list-ref p 4) 'status) 'running) (run 50) (loop)))
        (run 300)
        (define tree (get-output-string out))
        (display tree)
        (check-regexp-match #rx"frame 'Rally GTK checks'" tree)
        (check-regexp-match #rx"push button 'OK'" tree)
        (check-regexp-match #rx"entry" tree)
        (check-equal? presses (add1 before)))
      (test-case "AT-SPI reads a slider, progress bars, radio buttons, a switch and a password, and not what the password is"
        (define secret (text-field "hunter2" #:obscured? #t #:name "Password"))
        (define volume (slider #:name "Volume" #:value 30 #:step 5))
        (define w (open-native-window gtk-backend
                                      (column #:padding 8 #:gap 8
                                              volume
                                              (slider #:name "Height" #:value 1 #:max 4 #:orientation 'vertical)
                                              (progress #:name "Copying" #:value 0.4)
                                              (progress #:name "Searching" #:value #f)
                                              (radio-group '("Small" "Large") #:name "Size" #:selection 1)
                                              (switch "Wifi" #:checked? #t)
                                              (switch "Bluetooth")
                                              secret)
                                      #:title "Rally GTK control checks" #:width 320 #:height 520 #:theme light-theme))
        (define wr (native-window-root w))
        (run 800)
        (root-focus! wr secret) (run 300)
        (define out (open-output-string))
        (define p (process*/ports out #f (current-error-port) python (path->string atspi-controls-check) (number->string (getpid))))
        (let loop () (when (eq? ((list-ref p 4) 'status) 'running) (run 50) (loop)))
        (define tree (get-output-string out))
        (display tree)
        (check-regexp-match #rx"node slider 'Volume' \\['horizontal'\\] value 30 of 0\\.\\.100 step 5" tree)
        (check-regexp-match #rx"node slider 'Height' \\['vertical'\\] value 1 of 0\\.\\.4 step 1" tree)
        (check-regexp-match #rx"node progress bar 'Copying' [^\n]*value 40 of 0\\.\\.100" tree)
        (check-regexp-match #rx"node progress bar 'Searching' \\[[^]\n]*'busy'" tree)
        (check-regexp-match #rx"node radio button 'Small' \\[\\]" tree)
        (check-regexp-match #rx"node radio button 'Large' \\['checked'\\]" tree)
        (check-regexp-match #rx"node toggle button 'Wifi' \\['pressed'\\]" tree)
        (check-regexp-match #rx"node toggle button 'Bluetooth' \\[\\]" tree)
        (check-regexp-match #rx"node password text 'Password'" tree)
        (check-false (regexp-match? #rx"hunter" tree) "the password is nowhere in the tree")
        (run 300)
        (check-equal? (slider-value volume) 55 "set through AT-SPI")
        (when xdotool?
          (native-set-clipboard-text! gtk-backend "before") (run 100)
          (define wid3 (sh "xdotool search --name 'Rally GTK control checks' | head -1"))
          (define-values (x y) (centre secret))
          (sh "xdotool mousemove --window ~a ~a ~a click 1" wid3 x y) (run 300)
          (for ([k '("ctrl+a" "ctrl+c" "ctrl+x")]) (sh "xdotool key ~a" k) (run 200))
          (check-equal? (clipboard-now) "before" "copy and cut take nothing from a password")
          (check-equal? (text-field-value secret) "hunter2"))
        (native-window-close! w)
        (run 300))
      (test-case "AT-SPI gets static text, the field's text and selection, its label, and announcements"
        ;; é is two UTF-8 bytes and 𝄞 four: the offsets AT-SPI gives must still count characters
        (define title (text "Search notes"))
        (define query (text-field "né 𝄞 text" #:labelled-by (list title)))
        (define status (text "No results" #:live 'polite))
        (define long (text-field (make-string 450 #\a) #:name "Long"))   ; several text runs
        (define refused '())
        (define w (open-native-window gtk-backend (column #:padding 8 #:gap 8 title query status long)
                                      #:title "Rally GTK text checks" #:width 320 #:height 200 #:theme light-theme))
        (define wr (native-window-root w))
        (run 500)
        (root-focus! wr query)
        (run 500)
        (with-intercepted-logging
          (lambda (v) (set! refused (cons (vector-ref v 1) refused)))
          (lambda ()
            (define-values (p out in err)
              (subprocess #f #f (current-error-port) python (path->string atspi-text-check) (number->string (getpid))))
            (define seen (open-output-string))
            (define reader (thread (lambda () (for ([l (in-lines out)]) (displayln l seen)))))
            (let loop ([n 0])
              (when (and (< n 400) (not (regexp-match? #rx"listening" (get-output-string seen))))
                (run 50) (loop (add1 n))))
            (run 300)
            (set-property! status 'text "3 results")
            (run 500)
            (write-string "go\n" in) (flush-output in)
            (let loop () (when (eq? (subprocess-status p) 'running) (run 50) (loop)))
            (thread-wait reader)
            (close-output-port in)
            (close-input-port out)
            (define s (get-output-string seen))
            (display s)
            (check-regexp-match #rx"label 'Search notes'" s "static text has a name")
            (check-regexp-match #rx"entry 'Search notes'" s "the field is named by its label")
            (check-regexp-match #rx"text 'né 𝄞 text' characters 9 caret 9" s)
            (check-regexp-match #rx"characters 450 " s "a long text's runs add up")
            (define selection (accessibility-node-read-content (accessibility-root query)))
            (check-equal? (list (text-content-anchor selection) (text-content-caret selection)) '(0 2)
                          "a selection asked for over AT-SPI")
            (check-regexp-match #rx"announced \\['3 results'\\]" s))
          #:logger (current-logger) 'error)
        (check-equal? refused '() "AccessKit took every update")
        (native-window-close! w)
        (run 200))])

   (cond
     [(not (python-has? "Gio")) (skip "appearance: python3 with gi's Gio is not installed")]
     [(not (getenv "RALLY_FAKE_PORTAL")) (skip "appearance: set RALLY_FAKE_PORTAL=1 in a D-Bus session of its own (the stand-in portal takes the portal's name)")]
     [else
      (test-case "the theme follows the settings portal's color-scheme as it changes"
        ;; the stand-in portal started before this process with color-scheme 1 (dark): see the CI job
        (define (theme) (element-theme (root-element r)))
        (check-eq? (theme) dark-theme "the portal said dark at start")
        (sh "pkill -USR1 -f fake-settings-portal.py") (run 800)
        (check-eq? (theme) light-theme "SettingChanged to light"))])

   (native-window-close! nw)
   (run 100)
   (delete-directory/files data-home)])
