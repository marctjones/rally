#lang racket/base
;; The prompt in a window (rally-kit/prompt-window, rally #474) and what is opened of a failure (rally-kit/look-inside, #656). The host turns on this thread.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list
         "../rally/main.rkt" "../rally/dev.rkt" "../rally/test.rkt" "../rally/element.rkt" "../rally/editor.rkt" "../rally-kit/prompt-window.rkt" "../rally-kit/failure-bar.rkt" "../rally-kit/look-inside.rkt"
         (only-in "../rally/private/windows/door-operations.rkt" make-served visit answer)
         (only-in "../rally/private/windows/window.rkt" all-windows))

(define dir (make-temporary-file "rally-prompt-~a" 'directory))
(define app (build-path dir "app.rkt"))
(display-lines-to-file
 '("#lang racket/base" "(require rally rally/draw)" "(provide w)" "(define count (signal 0))" "(struct point (x y))" "(define here (point 3 4))"
   "(define (spin) (let loop () (loop)))" "(define dot (render-picture 8 8 (lambda (g) (fill-rect! g \"#FF0000\" 0 0 8 8))))"
   "(define w (open-window (text (signal-map number->string count) #:key 'count) #:title \"Counter\" #:width 300 #:height 200))")
 app)
(define inspector-before (current-inspector))
;; the prompt goes with the last window, so none may be left of a suite that ran in this process before (replay.rkt)
(for-each window-close! (all-windows))
(void (run-live app))
(define w (dynamic-require app 'w))
(define p (open-prompt-window app #:seconds 0.5))
(define console (find p #:name "Console"))
(define (text-shown) (editor-state-string (text-view-document (handle-element console))))
;; what it says to a line, once it is ready for another
(define (ask line)
  (define before (string-length (text-shown)))
  (act! console 'focus)
  (type! p line) (press! p 'enter)
  (wait-until p (lambda () (regexp-match? #rx"\n> $" (text-shown))) #:what "an answer")
  (wait-until p (lambda () (null? (find-all p #:name "At work"))) #:what "the end")
  (define all (text-shown))
  (substring all (min before (string-length all))))

(test-case "what is typed is evaluated in the program's module, and its windows show it"
  (check-regexp-match #rx"\n42\n> $" (ask "(+ 40 2)"))
  (ask "(signal-set! count 7)")
  (check-not-false (find w #:name "7"))
  (check-regexp-match #rx"car: contract violation" (ask "(car 1)")))

(test-case "the program's structs show what they hold, also those that are opaque to the program, and its commands leave this window out"
  (check-regexp-match #rx"[(]point 3 4[)]" (ask "here"))
  (define said (ask ",windows"))
  (check-regexp-match #rx"window “Counter”" said)
  (check-false (regexp-match? #rx"Prompt:" said))
  (check-regexp-match #rx"label “7”" (ask ",tree")))

(test-case ",value opens a value as a tree, with the names of its fields"
  (ask ",value here")
  (define row (wait-until p (lambda () (let ([all (find-all p #:role 'tree-item)]) (and (pair? all) (first all)))) #:what "the tree"))
  (act! row 'expand)
  (check-not-false (find p #:role 'tree-item #:name #rx"^x: 3"))
  (check-not-false (find p #:role 'tree-item #:name #rx"^y: 4")))

(test-case "a picture shows as itself"
  (ask "dot")
  (check-equal? (length (find-all p #:role 'image)) 1))

(test-case "an evaluation that does not come back is ended, and the prompt goes on"
  (check-regexp-match #rx"ended after 0.5 seconds" (ask "(spin)"))
  (check-regexp-match #rx"\n3\n> $" (ask "(+ 1 2)")))

(test-case "a door's client can read it and do nothing in it"
  (define v (visit (make-served (lambda () (list p)) #t) void))
  (define n (hash-ref (hash-ref (answer v (hasheq 'op "tree" 'window (hash-ref (first (hash-ref (answer v (hasheq 'op "windows")) 'windows)) 'window))) 'root) 'children))
  (let look ([ns n]) (for ([n (in-list ns)]) (check-equal? (hash-ref n 'actions) '()) (look (hash-ref n 'children)))))

(test-case "it goes with the program's last window"
  (window-close! w)
  (wait-until p (lambda () (window-closed? p)) #:what "its end"))

(test-case "a failure is opened with what was raised, and the inspector at its element"
  (define log (make-failure-log #:otherwise (lambda (thunk default _i) (with-handlers ([void (lambda (_) default)]) (thunk)))))
  (define shown (parameterize ([current-invoker (failure-log-invoker log)]) (open-window (column (failure-bar log #:look-inside look-inside) (button "Go" #:key 'go #:action (lambda () (error "no such letter")))) #:title "Letters" #:width 500 #:height 200)))
  (click! (find shown #:name "Go"))
  (wait-until shown (lambda () (pair? (find-all shown #:name "Look Inside"))) #:what "the bar")
  (define opened (look-inside (first (signal-peek (failure-log-failures log)))))
  (wait-until opened (lambda () (pair? (find-all opened #:role 'tree-item))) #:what "the value")
  (act! (first (find-all opened #:role 'tree-item)) 'expand)
  (check-equal? (length (find-all opened #:role 'tree-item #:name #rx"^'.called for.: .action of button")) 1)
  (window-close! opened)
  (window-close! shown))
(current-inspector inspector-before)
