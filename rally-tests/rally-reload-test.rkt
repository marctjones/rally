#lang racket/base
;; Changing a running program's code (reload.rkt, rally #151) and knowing the line that made an element (#152): programs
;; written to a directory, loaded, shown headless, edited and reloaded.
(require "temp.rkt" rackunit racket/file racket/list racket/string racket/runtime-path
         "../rally/private/tree/element-author.rkt" "../rally/private/base/geom.rkt" "../rally/private/runtime/reload.rkt" "../rally/private/runtime/root.rkt" "../rally/private/tree/signal.rkt" "../rally/private/tree/invoker.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/view.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/entry/test-kit.rkt" (only-in "../rally/private/tree/element.rkt" set-element-made-hook!)
         "../rally/private/elements/text.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/scroll-area.rkt" "../rally/private/elements/list-view.rkt"
         "../rally/private/controls/simple.rkt" "../rally/private/controls/tabs.rkt" "../rally/private/controls/choice.rkt")
(define-runtime-path here "../rally/private/")
(define rally (path->string (simplify-path here)))

;; Files of a program, by name; the first is loaded. Rally's own modules are required by their paths.
(define (write-file! dir name . lines)
  (define at (build-path dir name))
  (define text (regexp-replace* #rx"RALLY/([a-z/-]+)" (string-join lines "\n") (lambda (_ m) (format "(file ~s)" (string-append rally m ".rkt")))))
  (display-to-file (string-append "#lang racket/base\n(require RALLY)\n" text "\n") at #:exists 'truncate)
  (display-to-file (string-replace (file->string at) "RALLY"
                                   (string-join (for/list ([m '("tree/element-author" "runtime/reload" "tree/signal" "mechanisms/layout" "base/geom" "drawing/gfx" "elements/text" "elements/text-field" "elements/button"
                                                                "elements/scroll-area" "elements/list-view" "controls/simple" "controls/tabs" "controls/choice" "mechanisms/item-source" "elements/signal-view")])
                                                  (format "(file ~s)" (string-append rally m ".rkt")))))
                   at #:exists 'truncate))
(define-syntax-rule (with-program (dir) body ...)
  (let ([dir (make-temporary-file "rally-reload~a" 'directory)])
    (dynamic-wind void (lambda () (parameterize ([current-invoker (lambda (thunk default _i) (with-handlers ([exn:fail? (lambda (e) default)]) (thunk)))]) body ...))
                  (lambda () (set-element-made-hook! #f) (delete-directory/files dir)))))
(define (start dir name view)
  (live-require (build-path dir name))
  (define f (dynamic-require (build-path dir name) view))
  (define el (parameterize ([current-live-redefinition? #t]) (f)))
  (define hl (make-headless el #:width 300 #:height 200 #:theme light-theme))
  (headless-frame! hl)
  (values hl el))
(define (find el ?) (findf ? (cons el (element-descendants el))))
(define (all-texts el) (for/list ([e (cons el (element-descendants el))] #:when (text? e)) (property e 'text)))
(define (reload! hl) (begin0 (rally-reload!) (headless-frame! hl)))
(define (file-names r) (sort (for/list ([f (reloaded-files r)]) (let-values ([(_b n _d) (split-path f)]) (path->string n))) string<?))

(define (do-press hl b) (root-focus! (headless-root hl) b) (headless-key! hl #\space) (headless-frame! hl))

(define panel-1
  '("(provide panel badge)"
    "(define-element badge #:intrinsic (lambda (el) (size 20 10)) #:paint (lambda (el g w h) (fill-rect! g \"red\" 0 0 w h)))"
    "(define (panel name) (column (badge) (text-field name #:on-change (lambda (s) (signal-set! name s)))))"))
(define panel-2
  '("(provide panel badge)"
    "(define-element badge #:intrinsic (lambda (el) (size 40 10)) #:paint (lambda (el g w h) (fill-rect! g \"blue\" 0 0 w h)))"
    "(define (panel name) (column (text \"Name\") (row (badge) (text-field name #:grow 1 #:on-change (lambda (s) (signal-set! name s))))))"))

(test-case "a painter and a view change, and the field keeps its text, its caret and the focus"
  (with-program (dir)
    (apply write-file! dir "panel.rkt" panel-1)
    (write-file! dir "app.rkt" "(require \"panel.rkt\") (provide app) (define name (signal \"\"))"
                 "(define (app) (column (reloadable 'panel (panel name)) (text \"below\")))")
    (define-values (hl el) (start dir "app.rkt" 'app))
    (define field (find el text-field?))
    (root-focus! (headless-root hl) field)
    (for ([c "Ada L"]) (headless-key! hl c))
    (headless-key! hl 'left)
    (define below (find el (lambda (e) (and (text? e) (equal? (property e 'text) "below")))))
    (apply write-file! dir "panel.rkt" panel-2)
    (define r (reload! hl))
    (check-equal? (list (file-names r) (reloaded-types r) (reloaded-views r) (reloaded-problems r)) '(("app.rkt" "panel.rkt") (badge) (panel) ()))
    (check-equal? (all-texts el) '("Name" "below"))
    (check-not-false (memq below (element-descendants el)) "what is outside the place is as it was")
    (define now (find el text-field?))
    (check-not-eq? now field)
    (check-eq? (root-focused (headless-root hl)) now)
    (headless-key! hl #\!)
    (check-equal? (text-field-text now) "Ada !L")
    (check-equal? (reload! hl) (reloaded '() '() '() '()) "nothing has changed since")))

(test-case "an element type alone: elements outside any reloadable are of the new type, those off screen too"
  (with-program (dir)
    (apply write-file! dir "panel.rkt" panel-1)
    (write-file! dir "app.rkt" "(require \"panel.rkt\") (provide app spare badge?*) (define spare (badge)) (define (badge?* v) (eq? (element-type v) (element-type spare)))"
                 "(define (app) (column #:align 'start (badge)))")
    (define-values (hl el) (start dir "app.rkt" 'app))
    (define b (first (element-children el)))
    (define spare (dynamic-require (build-path dir "app.rkt") 'spare))
    (define before (element-type b))
    (check-equal? (rect-w (element-bounds b)) 20)
    (apply write-file! dir "panel.rkt" panel-2)
    (check-equal? (reloaded-types (reload! hl)) '(badge))
    (check-equal? (rect-w (element-bounds b)) 40)
    (check-not-eq? (element-type b) before)
    (check-eq? (element-type spare) (element-type b))))

(test-case "a place is made again when code it uses changed, and no other place is"
  (with-program (dir)
    (for ([n '("a" "b")]) (write-file! dir (string-append n ".rkt") "(require \"words.rkt\")" (format "(provide ~a) (define (~a) (text (word \"~a\")))" n n n)))
    (write-file! dir "words.rkt" "(provide word) (define (word s) s)")
    (write-file! dir "app.rkt" "(require \"a.rkt\" \"b.rkt\") (provide app)"
                 "(define (app) (row #:align 'stretch (reloadable 'a (column #:grow 1 #:width 100 #:height 50 (a))) (reloadable 'b (column #:grow 1 #:width 100 #:height 50 (b)))))")
    (define-values (hl el) (start dir "app.rkt" 'app))
    (write-file! dir "a.rkt" "(require \"words.rkt\")" "(provide a) (define (a) (text (word \"A\")))")
    (check-equal? (reloaded-views (reload! hl)) '(a))
    (check-equal? (all-texts el) '("A" "b"))
    (write-file! dir "words.rkt" "(provide word) (define (word s) (string-append s \"!\"))")
    (check-equal? (reloaded-views (reload! hl)) '(a b) "both use the words")
    (check-equal? (all-texts el) '("A!" "b!"))))

(test-case "the reload of one panel lays out and paints nothing outside it"
  (with-program (dir)
    (define laid '())
    (define (note! who) (set! laid (cons who laid)))
    (write-file! dir "a.rkt" "(provide a) (define (a note!) (probe* 'a note!)) (define-element probe #:properties (properties [who #f] [note! void]) #:layout (lambda (el c) ((property el 'note!) (property el 'who)) (size 50 20)) #:paint (lambda (el g w h) ((property el 'note!) (property el 'who)))) (define (probe* who note!) (probe #:who who #:note! note!)) (provide probe*)")
    (write-file! dir "app.rkt" "(require \"a.rkt\") (require \"probe.rkt\") (provide app)"
                 "(define (app note!) (row (reloadable 'a (scroll-area #:width 100 #:height 100 (a note!))) (other 'b note!)))")
    (write-file! dir "probe.rkt" "(provide other) (define (other who note!) (probe #:who who #:note! note!)) (define-element probe #:properties (properties [who #f] [note! void]) #:layout (lambda (el c) ((property el 'note!) (property el 'who)) (size 50 20)) #:paint (lambda (el g w h) ((property el 'note!) (property el 'who))))")
    (live-require (build-path dir "app.rkt"))
    (define el (parameterize ([current-live-redefinition? #t]) ((dynamic-require (build-path dir "app.rkt") 'app) note!)))
    (define hl (make-headless el #:width 300 #:height 200 #:theme light-theme))
    (headless-frame! hl)
    (check-not-false (memq 'b laid))
    (set! laid '())
    (write-file! dir "a.rkt" "(provide a) (define (a note!) (text \"new\"))")
    (reload! hl)
    (check-equal? (all-texts el) '("new"))
    (check-equal? laid '())))

(test-case "what a person chose, scrolled and switched to is kept, in a page made only when it is shown too"
  (with-program (dir)
    (define (body title)
      (list "(provide body)" (format "(define (body) (column #:align 'stretch (text ~s)" title)
            "  (checkbox \"On\") (choice '(\"one\" \"two\"))"
            "  (tabs (list (tab \"First\" (lambda () (text \"page 1\"))) (tab \"Second\" (lambda () (column (text-field \"\" #:name \"In page\"))))))"
            "  (scroll-area #:height 30 (column (text \"x\" #:height 400)))"
            "  (list-view #:height 40 #:source (list-source '(a b c d) #:label symbol->string))))"))
    (apply write-file! dir "body.rkt" (body "Old"))
    (write-file! dir "app.rkt" "(require \"body.rkt\") (provide app) (define (app) (reloadable 'body (body)))")
    (define-values (hl el) (start dir "app.rkt" 'app))
    (define (get ?) (find el ?))
    (set-uncontrolled! (get checkbox?) 'checked? #t)
    (root-focus! (headless-root hl) (get choice?)) (headless-key! hl 'down)
    (root-focus! (headless-root hl) (tabs-strip (get tabs?))) (headless-key! hl 'right) (headless-frame! hl)
    (scroll-area-scroll-to! (get scroll-area?) 50)
    (list-view-select! (get (lambda (e) (and (list-view? e) (not (eq? (property e 'role) 'tab-list))))) 'c)
    (root-focus! (headless-root hl) (get text-field?))
    (for ([c "hey"]) (headless-key! hl c))
    (apply write-file! dir "body.rkt" (body "New"))
    (reload! hl)
    (check-not-false (member "New" (all-texts el)))
    (check-true (property (get checkbox?) 'checked?))
    (check-equal? (choice-selected (get choice?)) "two")
    (check-equal? (tabs-selected (get tabs?)) 1)
    (check-equal? (scroll-area-offset (get scroll-area?)) 50)
    (check-equal? (property (get (lambda (e) (and (list-view? e) (not (eq? (property e 'role) 'tab-list))))) 'selected) 'c)
    (check-equal? (text-field-text (get text-field?)) "hey")
    (check-eq? (root-focused (headless-root hl)) (get text-field?))))

(test-case "view-state, define-once and a module's signals stay, until their definitions are edited; other values do not"
  (with-program (dir)
    (define (body word)
      (list "(provide body) (define-once kept (box 0)) (define fresh (box 0)) (define count (signal 0)) (define twice (signal-map (lambda (n) (* 2 n)) count))"
            "(define (body) (define m (view-state 'm (lambda () (signal 0)))) (define n (signal 0))"
            "  (column (button \"Up\" #:action (lambda () (for ([b (list kept fresh)]) (set-box! b (add1 (unbox b)))) (for ([s (list n m count)]) (signal-update! s add1))))"
            (format "    (text (signal-map (lambda (v) (format \"~a ~~a\" v)) (signal-map (lambda (a b) (if (= a b) a 'differ)) n m))) (text (signal-map number->string twice)) (text (format \"~~a ~~a\" (unbox kept) (unbox fresh)))))" word)))
    (apply write-file! dir "body.rkt" (body "n"))
    (write-file! dir "app.rkt" "(require \"body.rkt\") (provide app) (define (app) (reloadable 'body (body)))")
    (define-values (hl el) (start dir "app.rkt" 'app))
    (define (press!) (do-press hl (find el button?)))
    (press!) (press!)
    (check-equal? (all-texts el) '("Up" "n 2" "4" "0 0"))
    (apply write-file! dir "body.rkt" (body "count"))
    (reload! hl)
    (check-equal? (all-texts el) '("Up" "count 2" "4" "2 0"))
    (apply write-file! dir "body.rkt" (map (lambda (l) (string-replace l "count (signal 0)" "count (signal 7)")) (body "count")))
    (reload! hl)
    (check-equal? (all-texts el) '("Up" "count 2" "14" "2 0") "a new start for the signal alone")))

(test-case "a value made before a reload is of its struct's type after it, and a table made of a changed module's is new"
  (with-program (dir)
    (write-file! dir "part.rkt" "(provide parts) (define parts '(\"one\"))")
    (write-file! dir "app.rkt" "(require racket/generic \"part.rkt\") (provide app) (define-generics thing (thing-word thing))"
                 "(struct state (n) #:transparent #:methods gen:thing [(define (thing-word s) (format \"n ~a\" (state-n s)))])"
                 "(define table (append parts '(\"end\"))) (define-once held (state 5))"
                 "(define (view s) (apply column (text (thing-word s)) (text (number->string (state-n s))) (map text table)))"
                 "(define (app) (define s held) (reloadable 'v (view s)))")
    (define-values (hl el) (start dir "app.rkt" 'app))
    (write-file! dir "part.rkt" "(provide parts) (define parts '(\"one\" \"two\"))")
    (check-equal? (reloaded-problems (reload! hl)) '())
    (check-equal? (all-texts el) '("n 5" "5" "one" "two" "end"))))

(test-case "code that does not load, or raises, is reported, and the old code stays until it is right"
  (with-program (dir)
    (write-file! dir "app.rkt" "(provide app) (define (view) (text \"one\")) (define (app) (reloadable 'v (view)))")
    (define-values (hl el) (start dir "app.rkt" 'app))
    (write-file! dir "app.rkt" "(provide app) (define (view) (text \"two\")")
    (define r (reload! hl))
    (check-equal? (list (reloaded-files r) (length (reloaded-problems r)) (all-texts el)) '(() 1 ("one")))
    (write-file! dir "app.rkt" "(provide app) (define (view) (error 'view \"no\")) (define (app) (reloadable 'v (view)))")
    (check-equal? (map exn-message (reloaded-problems (reload! hl))) '("view: no"))
    (check-equal? (all-texts el) '("one"))
    (write-file! dir "app.rkt" "(provide app) (define (view) (text \"three\")) (define (app) (reloadable 'v (view)))")
    (check-equal? (reloaded-problems (reload! hl)) '())
    (check-equal? (all-texts el) '("three"))))

(test-case "a macro, and a contracted function kept as a value: what was built with them is loaded again"
  (with-program (dir)
    (define (tools word) (list "(require racket/contract/base) (provide say (contract-out [view (-> any/c element?)]))"
                               (format "(define-syntax-rule (say) ~s) (define (view v) (text ~s))" word word)))
    (apply write-file! dir "tools.rkt" (tools "old"))
    (write-file! dir "app.rkt" "(require \"tools.rkt\") (provide app) (define page (signal 1)) (define views (list view))"
                 "(define (app) (reloadable 'v (body))) (define (body) (column (text (say)) (signal-view page (car views))))"
                 "(module+ main (error \"run again\"))")
    (define-values (hl el) (start dir "app.rkt" 'app))
    (check-equal? (all-texts el) '("old" "old"))
    (apply write-file! dir "tools.rkt" (tools "new"))
    (define r (reload! hl))
    (check-equal? (list (file-names r) (reloaded-problems r)) '(("app.rkt" "tools.rkt") ()))
    (check-equal? (all-texts el) '("new" "new"))))

(test-case "a place among its siblings is laid out as what it holds, and places may be inside one another"
  (with-program (dir)
    (write-file! dir "in.rkt" "(provide in) (define (in) (define s (view-state 's (lambda () (signal \"kept\")))) (text s #:grow 2))")
    (write-file! dir "app.rkt" "(require \"in.rkt\") (provide app) (define (outer) (row (text \"left\" #:grow 1) (reloadable 'in (in)))) (define (app) (reloadable 'outer (outer)))")
    (define-values (hl el) (start dir "app.rkt" 'app))
    (define (inner) (last (element-children (first (element-children el)))))
    (check-equal? (property (inner) 'grow) 2)
    (write-file! dir "in.rkt" "(provide in) (define (in) (define s (view-state 's (lambda () (signal \"lost\")))) (text s #:grow 3))")
    (check-equal? (reloaded-views (reload! hl)) '(outer) "the outer one uses its own module, which requires the inner one's")
    (check-equal? (property (inner) 'grow) 3)
    (check-equal? (all-texts el) '("left" "kept"))))

(test-case "an element knows the line of the call that made it, and where that was called"
  (with-program (dir)
    (write-file! dir "app.rkt" "(provide app)" "(define (bar)" "  (row (button \"Save\" #:name \"Save it\"" "               #:action void)" "       (checkbox \"On\")))" "(define (app)" "  (column (bar)))")
    (define-values (hl el) (start dir "app.rkt" 'app))
    (define b (find el button?))
    (check-equal? (map srcloc-line (element-sources b)) '(5 5 9))
    (check-equal? (srcloc-column (first (element-sources b))) 7)
    (check-equal? (srcloc-source (first (element-sources b))) (simplify-path (build-path dir "app.rkt")))
    (check-equal? (srcloc-line (first (element-sources (find el checkbox?)))) 7)))

(test-case "a theme that is edited shows, in a window that can make it anew, and nothing is painted when it is the same"
  (with-program (dir)
    (define (theme! colour) (write-file! dir "look.rkt" (format "(require (file ~s)) (provide look other) (define other 1) (define look (theme-refine light-theme 'text (element-style [foreground ~s])))"
                                                               (string-append rally "theme/default.rkt") colour)
                                         (format "(require (except-in (file ~s) set-theme-source!) (file ~s))" (string-append rally "drawing/theme.rkt") (string-append rally "mechanisms/style.rkt"))))
    (theme! "#112233")
    (write-file! dir "app.rkt" "(require \"look.rkt\") (provide app now) (define (now) look) (define (app) (column (text \"a\")))")
    (live-require (build-path dir "app.rkt"))
    (define now (dynamic-require (build-path dir "app.rkt") 'now))
    (define (window theme) (let ([hl (make-headless ((dynamic-require (build-path dir "app.rkt") 'app)) #:width 100 #:height 50 #:theme theme)]) (headless-frame! hl) hl))
    (define by-procedure (window now))
    (define by-maker (window (now)))
    (set-root-theme-maker! (headless-root by-maker) now)
    (define (colour hl) (property (find (root-element (headless-root hl)) text?) 'foreground))
    (theme! "#445566")
    (rally-reload!)
    (for ([hl (list by-procedure by-maker)])
      (check-not-equal? (headless-frame! hl) '())
      (check-equal? (colour hl) "#445566"))
    (define a (build-path dir "look.rkt"))
    (display-to-file (string-append (file->string a) ";; a remark\n") a #:exists 'truncate)
    (check-equal? (length (reloaded-files (rally-reload!))) 2)
    (for ([hl (list by-procedure by-maker)]) (check-equal? (headless-frame! hl) '()))))

(test-case "a program that is not being developed: no place, no source, no kept definitions"
  (check-true (text? (reloadable 'x (text "a"))))
  (check-equal? (view-state 'k (lambda () 1)) 1)
  (check-equal? (view-state 'k (lambda () 2)) 2)
  (check-equal? (length (element-sources (text "a"))) 1 "the constructor's call, which every element keeps")
  (check-equal? (element-data (text "a")) (make-hasheq)))

(test-case "a save can be undone and done again, step by step, with the file as it is; the next save brings all files back (rally #643)"
  (with-program (dir)
    (define (words! w) (write-file! dir "words.rkt" (format "(provide word) (define (word) ~s)" w)))
    (words! "one")
    (define (more! w) (write-file! dir "more.rkt" (format "(provide more) (define (more) (text ~s))" w)))
    (more! "old")
    (write-file! dir "app.rkt" "(require \"words.rkt\" \"more.rkt\") (provide app) (define count (signal 0))"
                 "(define (app) (reloadable 'all (column (text (word)) (text (signal-map number->string count)) (more) (button \"More\" #:action (lambda () (signal-update! count add1))))))")
    (define-values (hl el) (start dir "app.rkt" 'app))
    (define (undos) (let-values ([(u r files) (code-changes)]) (list u r (for/list ([f (in-list files)]) (let-values ([(_b n _d) (split-path f)]) (path->string n))))))
    (define (shown-texts) (take (all-texts el) 3))
    (define (undone!) (begin0 (undo-code-change!) (headless-frame! hl)))
    (define-values (u0 _r _f) (code-changes))
    (do-press hl (find el button?))
    (words! "two") (reload! hl) (words! "three") (reload! hl)
    (check-equal? (shown-texts) '("three" "1" "old"))
    (check-equal? (undos) (list (+ u0 2) 0 '()))
    (check-equal? (file-names (undone!)) '("app.rkt" "words.rkt"))
    (check-equal? (shown-texts) '("two" "1" "old") "what the program holds stays")
    (check-true (string-contains? (file->string (build-path dir "words.rkt")) "three") "the file is as it was")
    (check-equal? (undos) (list (+ u0 1) 1 '("words.rkt")))
    (check-equal? (file-names (reload! hl)) '() "no save, and so nothing to load")
    (undone!)
    (check-equal? (shown-texts) '("one" "1" "old"))
    (redo-code-change!) (headless-frame! hl)
    (check-equal? (shown-texts) '("two" "1" "old"))
    (check-equal? (undos) (list (+ u0 1) 1 '("words.rkt")))
    ;; another file is saved: what was undone is on the disk still, and runs again
    (more! "new")
    (reload! hl)
    (check-equal? (shown-texts) '("three" "1" "new"))
    (check-equal? (undos) (list (+ u0 2) 0 '()))
    (undone!)
    (check-equal? (shown-texts) '("two" "1" "old") "one undo takes back all that the save changed")
    ;; code that does not load leaves the old, and is no step
    (write-file! dir "words.rkt" "(provide word) (define (word)")
    (check-equal? (length (reloaded-problems (reload! hl))) 1)
    (check-equal? (car (all-texts el)) "two")))
