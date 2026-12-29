#lang racket/base
;; The prompt of a program that is being written (layer 9; docs/DESIGN.md §11, rally #441): expressions are read from the terminal and
;; evaluated in the running program, inside its own module, with its private names. rally/live has it with --prompt.
;;
;;   (run-prompt file run #:in #:out)   runs the program with (run loaded!) on a thread of its own, which calls loaded! once the module in
;;       file is there, and reads from in until it ends, ,quit is said or the program is over. -> 'quit or 'over
;;   (make-prompt file #:out #:look #:limit)   the same for another place to type in, such as a window (rally #474): (prompt-enter! p text) does what
;;       was typed and returns when it is done, on a thread that is not the interface's. (prompt-whole? p text): whether every expression in it is closed
;;       #:look: what shows a value as a tree, for ,value; it gets the value, the names of a struct's fields as value-view takes them, and the inspector
;;       that opens the program's structs. #:limit: how many ms an evaluation may hold up the windows; it is ended then, since nobody can press a
;;       button in one that stands still
;;       (prompt-own-window! p w): the window that it is typed in, which ,windows and the others leave out. (prompt-windows p): the program's
;;       out: where a port takes values (write-special), a picture is written as itself, and otherwise into a file
;;
;; Structs. The program's own are made under an inspector that this one's controls (rally/live sets it), so what they hold shows here
;; though they are opaque to the program.
;;
;; Threads. An expression is evaluated on the interface thread, at one of its turns, so it may touch elements and signals; the prompt waits
;; meanwhile, and windows do too. ,bg evaluates on a thread of its own instead. The calling thread, the program's main one, only
;; hears Control-C: that ends the evaluation (invoker.rkt's end-call!), or the wait for a turn that does not come, never the program.
;;
;; The namespace is asked for at each expression, so after a reload the new code's names are seen. What was defined here is in the module's
;; own namespace and goes when that module is loaded again, as the edited file does not have it.
;;
;; An element or a window that is a result gets a number, and $3 is it from then on. What a comma command shows of a window is what a door's
;; client is told (windows/door-operations.rkt), written by base/door-outline.rkt.
(require "../base/contract.rkt" racket/list racket/string racket/port racket/file racket/pretty racket/logging
         "../base/door-outline.rkt" (only-in "../base/late.rkt" while-loading) (only-in "../mechanisms/accessibility.rkt" accessibility-element) "../drawing/picture.rkt" "../drawing/gfx.rkt"
         "../tree/element.rkt" "../tree/invoker.rkt" "../tree/signal.rkt" "../tree/live-loader.rkt"
         "struct-names.rkt" "../runtime/inspection.rkt" (except-in "../runtime/reload.rkt" current-live-redefinition?) "../runtime/root.rkt" (only-in "../runtime/root/state.rkt" root-watcher)
         "../windows/window.rkt" "../windows/door-operations.rkt")
(provide
 (contract-out
  [run-prompt (->* (path? (-> (-> any) any)) (#:in input-port? #:out output-port?) (or/c 'quit 'over))]
  [make-prompt (->* (path-string?) (#:out output-port? #:look (or/c #f (-> any/c (-> any/c (or/c #f (listof symbol?))) inspector? any)) #:limit (or/c #f (and/c real? positive?))) prompt?)]
  [prompt? (-> any/c boolean?)]
  [prompt-enter! (-> prompt? string? void?)]
  [prompt-windows (-> prompt? (listof window?))]
  [prompt-own-window! (-> prompt? window? void?)]
  [prompt-whole? (-> prompt? string? boolean?)]))

(define kept-results 200)
(define kept-errors 50)

;; module: whose names an expression sees. numbers: $n -> value, the last kept-results. at-work: #f, or what the prompt does: 'waits for the
;; interface thread. visitor: the prompt as a door's client. look, limit: as make-prompt has them.
(struct prompt (in out file [module #:mutable] numbers [next #:mutable] [at-work #:mutable] [errors #:mutable] visitor look limit own))
(define (new-prompt file in out look limit)
  (define own (box #f))
  (prompt in out file file (make-hasheqv) 1 #f '() (visit (make-served (lambda () (others own)) #t) void) look limit own))
;; own: a box of the prompt's own window, if it has one, which is none of the program's
(define (others own) (filter (lambda (w) (not (eq? w (unbox own)))) (all-windows)))
(define (prompt-windows p) (others (prompt-own p)))
(define (prompt-own-window! p w) (set-box! (prompt-own p) w))

(define (run-prompt file run #:in [in (current-input-port)] #:out [out (current-output-port)])
  (define p (new-prompt file in out #f #f))
  (define loaded (make-semaphore 0))
  (define raised #f)
  (define program
    (thread (lambda ()
              (with-handlers ([(lambda (e) (not (exn:break? e))) (lambda (e) (set! raised (box e)))])
                (run (lambda () (semaphore-post loaded)))))))
  (define listener (note-errors! p))
  (define asked-to-quit #f)
  (define reader
    (thread (lambda ()
              (when (sync loaded (thread-dead-evt program))
                (set! asked-to-quit (eq? (converse p) 'quit))))))
  (let wait ()
    (define heard
      (with-handlers ([exn:break? (lambda (_) 'break)])
        (sync/enable-break (thread-dead-evt reader) (thread-dead-evt program))))
    (when (eq? heard 'break)
      (interrupt! p reader)
      (wait)))
  (kill-thread reader)
  (kill-thread listener)
  (when raised (raise (unbox raised)))
  (if asked-to-quit 'quit 'over))

;; What callbacks raise from now on, for ,errors. -> the thread that hears it
(define (note-errors! p)
  (define log (make-log-receiver (current-logger) 'error 'rally))
  (thread (lambda () (let loop () (note-error! p (vector-ref (sync log) 1)) (loop)))))

(define (make-prompt file #:out [out (current-output-port)] #:look [look #f] #:limit [limit #f])
  (define p (new-prompt (simplify-path (path->complete-path file)) (open-input-string "") out look limit))
  (note-errors! p)
  p)
(define (prompt-enter! p text)
  (define in (open-input-string text))
  (let loop ()
    (define entry
      (with-handlers ([exn:fail:read? (lambda (e) (say p "~a" (exn-message e)) eof)])
        (parameterize ([current-namespace (names p)]) (read-entry in))))
    (unless (eof-object? entry)
      (do-entry p entry)
      (loop))))
;; What is wrong is whole too, and then said
(define (prompt-whole? p text)
  (with-handlers ([exn:fail:read:eof? (lambda (_) #f)] [exn:fail:read? (lambda (_) #t)])
    (parameterize ([current-namespace (names p)])
      (define in (open-input-string text))
      (let loop () (unless (eof-object? (read-entry in)) (loop))))
    #t))

;; ---- reading and answering ------------------------------------------------------------------------

(define (say p fmt . vs)
  (write-string (apply format fmt vs) (prompt-out p))
  (newline (prompt-out p))
  (flush-output (prompt-out p)))

(struct command (name rest))

;; What was typed: a command (a line that starts with a comma), an expression as syntax, or eof
(define (read-entry in)
  (define c (peek-char in))
  (cond
    [(eof-object? c) eof]
    [(char-whitespace? c) (read-char in) (read-entry in)]
    [(char=? c #\,)
     (define line (string-trim (substring (read-line in 'any) 1)))
     (define parts (regexp-match #px"^(\\S*)\\s*(.*)$" line))
     (command (cadr parts) (caddr parts))]
    [else (read-syntax 'prompt in)]))

(define (converse p)
  (define next (entry-reader p))
  (say p "The program runs. An expression is evaluated in ~a; ,help says what else there is." (module-name (prompt-module p)))
  (let loop ()
    (define entry
      (with-handlers ([exn:break? (lambda (_) (say p "\n,quit ends the program.") 'nothing)]
                      [exn:fail:read? (lambda (e) (say p "~a" (exn-message e)) (skip-line! p) 'nothing)])
        (next)))
    (cond
      [(eof-object? entry) 'quit]
      [(and (command? entry) (member (command-name entry) '("quit" "exit" "q"))) 'quit]
      [else (do-entry p entry) (loop)])))
(define (do-entry p entry)
  (with-handlers ([exn:break? (lambda (_) (say p "stopped"))]
                  [exn:fail? (lambda (e) (show-error p e))])
    (cond [(command? entry) (do-command p entry)]
          [(syntax? entry) (evaluate p entry)])))
(define (skip-line! p)
  (unless (terminal-port? (prompt-in p)) (read-line (prompt-in p) 'any)))

;; Racket's own line editor where there is a terminal and it is installed; else plain lines
(define (entry-reader p)
  (define in (prompt-in p)) (define out (prompt-out p))
  (define (plain)
    (when (terminal-port? in) (write-string "> " out) (flush-output out))
    (parameterize ([current-namespace (names p)]) (read-entry in)))
  (define editor
    (and (terminal-port? in) (terminal-port? out) (collection-file-path "main.rkt" "expeditor" #:fail (lambda (_) #f))
         (with-handlers ([exn:fail? (lambda (_) #f)])
           (define (its name) (while-loading (lambda () (dynamic-require 'expeditor name))))
           (define ee (parameterize ([current-input-port in] [current-output-port out]) ((its 'expeditor-open) '())))
           (define usual-ready? ((its 'current-expeditor-ready-checker)))
           (and ee (list ee (its 'expeditor-read) (its 'current-expeditor-reader) (its 'current-expeditor-ready-checker)
                         (lambda (in) (or (regexp-match-peek #px"^\\s*," in) (usual-ready? in))))))))
  (cond
    [editor
     (define-values (ee read-it reader ready-checker ready?) (apply values editor))
     (lambda ()
       (parameterize ([current-input-port in] [current-output-port out] [reader read-entry] [ready-checker (lambda (in) (and (ready? in) #t))]
                      [current-namespace (names p)])
         (read-it ee #:prompt ">")))]
    [else plain]))

(define (names p) (module->namespace (prompt-module p)))
(define (module-name m)
  (define file (if (pair? m) (cadr m) m))
  (define-values (_base name _dir?) (split-path file))
  (if (pair? m) (format "the submodule ~a of ~a" (caddr m) name) (format "~a" name)))

;; ---- evaluating -----------------------------------------------------------------------------------

;; thunk's results as a list, on the interface thread, as a call that Control-C can end
(define (at-a-turn p thunk)
  (set-prompt-at-work! p #t)
  (define answer
    (dynamic-wind
     void
     (lambda ()
       (call-now
        (lambda ()
          (define got #f)
          (define done (make-semaphore 0))
          (invoke-callback #:name 'prompt #:owner #f
                           (lambda ()
                             (when (prompt-limit p) (end-after! p (innermost-call) done))
                             (set! got (with-handlers ([void (lambda (e) (box e))]) (call-with-values thunk list)))))
          (semaphore-post done)
          got)))
     (lambda () (set-prompt-at-work! p #f))))
  (cond [(box? answer) (raise (unbox answer))]
        [(not answer) (error "the program's invoker did not run it")]
        [else answer]))

;; Ends the call c when it goes on for longer than the limit
(define (end-after! p c done)
  (when c
    (void (thread (lambda ()
                    (unless (sync/timeout (/ (prompt-limit p) 1000) done)
                      (when (end-call! c)
                        (say p "ended after ~a seconds, since the windows stood still. ,bg evaluates on a thread of its own." (/ (prompt-limit p) 1000)))))))))

(define (evaluate p stx #:here? [here? #f] #:show [show show])
  (define (run)
    (define ns (names p))
    ;; the numbers it speaks of, in this namespace: a module that was loaded again has a new one
    (for ([n (in-list (numbers-in (syntax->datum stx)))])
      (when (hash-has-key? (prompt-numbers p) n)
        (namespace-set-variable-value! (string->symbol (format "$~a" n)) (hash-ref (prompt-numbers p) n) #t ns)))
    (parameterize ([current-namespace ns] [current-output-port (prompt-out p)] [current-live-redefinition? #t])
      (call-with-continuation-prompt (lambda () (eval stx)))))
  (show p (if here? (call-with-values run list) (at-a-turn p run))))
(define (numbers-in v)
  (cond [(symbol? v) (define m (regexp-match #rx"^[$]([0-9]+)$" (symbol->string v))) (if m (list (string->number (cadr m))) '())]
        [(pair? v) (append (numbers-in (car v)) (numbers-in (cdr v)))]
        [(vector? v) (append-map numbers-in (vector->list v))]
        [else '()]))

;; Control-C, on the program's main thread
(define (interrupt! p reader)
  (define mine
    (let up ([c (innermost-call)])
      (and c (if (eq? (invocation-name (call-invocation c)) 'prompt) c (up (call-outer c))))))
  (cond
    [(and mine (end-call! mine)) (void)]
    [else
     (define busy (and (prompt-at-work p) (innermost-call)))
     (when busy (say p "\nThe program is busy with ~a, and this waits for it. ,stop ends that." (invocation->string (call-invocation busy))))
     (break-thread reader)]))

;; ---- showing --------------------------------------------------------------------------------------

(define (show p vs) (for ([v (in-list vs)] #:unless (void? v)) (show-value p v)))
(define (show-value p v)
  (cond
    [(or (element? v) (window? v)) (say p "~a" (numbered p v))]
    [(and (pair? v) (list? v) (<= (length v) 50) (andmap (lambda (e) (or (element? e) (window? e))) v))
     (for ([e (in-list v)]) (say p "~a" (numbered p e)))]
    [(signal? v) (say p "a signal that holds ~a" (car (at-a-turn p (lambda () (brief (signal-peek v))))))]
    [(and (picture? v) (port-writes-special? (prompt-out p))) (void (write-special v (prompt-out p)) (newline (prompt-out p)))]
    [(picture? v)
     (define file (make-temporary-file "rally-picture-~a.png"))
     (call-with-output-file file #:exists 'truncate (lambda (out) (write-bytes (write-picture v) out)))
     (say p "~a, written to ~a" v file)]
    [else
     (parameterize ([current-output-port (prompt-out p)] [error-print-width 2000] [pretty-print-depth 12] [current-inspector tools-inspector]) (pretty-print v))
     (flush-output (prompt-out p))]))

;; This module is a tool's, and loaded beside the program, not by it
(define tools-inspector (current-inspector))
;; ns: a namespace of the program's, whose modules are asked. The answer may be wanted later, where another is current
(define ((field-names ns) v)
  (struct-field-names v (for*/list ([f (in-list (live-files))]
                                        ;; one that was loaded and is not running here has none
                                        [of-it (in-value (with-handlers ([exn:fail? (lambda (_) #f)]) (parameterize ([current-namespace ns]) (module->namespace f))))]
                                        #:when of-it)
                               of-it)))

;; "$3 button “Save”". What had a number keeps it
(define (numbered p v)
  (define n
    (or (for/first ([(n o) (in-hash (prompt-numbers p))] #:when (eq? o v)) n)
        (let ([n (prompt-next p)])
          (set-prompt-next! p (add1 n))
          (hash-set! (prompt-numbers p) n v)
          (hash-remove! (prompt-numbers p) (- n kept-results))
          n)))
  (format "$~a ~a" n (title v)))
(define (title v)
  (cond [(window? v) (format "window “~a”~a" (or (root-window-title (window-root v)) "") (if (window-closed? v) ", closed" ""))]
        [else (element-title v)]))

(define (show-error p e)
  (define shown (open-output-string))
  (parameterize ([current-error-port shown] [error-print-context-length 6]) ((error-display-handler) (exn-message e) e))
  (say p "~a" (string-trim (get-output-string shown) "\n" #:left? #f)))
(define (note-error! p text)
  (define all (cons text (prompt-errors p)))
  (set-prompt-errors! p (if (> (length all) kept-errors) (take all kept-errors) all)))

;; ---- the commands ---------------------------------------------------------------------------------

(define commands
  '(("help" "" "this list")
    ("windows" "" "the program's windows, each with its number")
    ("tree" "[WINDOW]" "what a window holds, as a screen reader is told it")
    ("find" "ROLE [NAME]" "the elements of a role, such as button, whose name has NAME in it; _ for any role")
    ("pick" "" "the element you click next in a window")
    ("props" "$N" "an element's properties, and where each value came from")
    ("value" "EXPRESSION" "what it gives, as a tree that opens")
    ("source" "$N" "the lines that made an element")
    ("reload" "" "loads what changed in the program's files, as saving one does")
    ("errors" "" "what callbacks raised, the latest last")
    ("in" "FILE" "expressions are then evaluated in another of the program's modules, or in main, its main submodule")
    ("bg" "EXPRESSION" "evaluates it on a thread of its own, for what takes long; it must not touch elements")
    ("stop" "" "ends the callback that the program is in")
    ("quit" "" "ends the program")))

(define (do-command p c)
  (define rest (command-rest c))
  (define (turn proc) (car (at-a-turn p proc)))
  (case (command-name c)
    [("help" "")
     (for ([h (in-list commands)] #:unless (or (and (equal? (car h) "value") (not (prompt-look p))) (and (equal? (car h) "quit") (prompt-look p)))) (say p "  ,~a~a" (pad (string-append (car h) " " (cadr h)) 18) (caddr h)))
     (say p "  $1, $2 and so on are the elements and windows shown so far. ~a" (if (prompt-limit p) "" "Control-C ends an evaluation."))]
    [("windows")
     (define ws (turn (lambda () (prompt-windows p))))
     (when (null? ws) (say p "no window is open"))
     (for ([w (in-list ws)]) (say p "~a" (turn (lambda () (numbered p w)))))]
    [("tree")
     (define w (window-for p rest))
     (define reply (let ([v (prompt-visitor p)])
                     (define all (hash-ref (answer v (hasheq 'op "windows")) 'windows))
                     (define at (index-of (turn (lambda () (prompt-windows p))) w))
                     (answer v (hasheq 'op "tree" 'window (hash-ref (list-ref all at) 'window)))))
     (say p "~a" (if (hash-ref reply 'ok) (tree-outline (hash-ref reply 'root)) (hash-ref (hash-ref reply 'error) 'message)))]
    [("find")
     (define args (with-handlers ([exn:fail? (lambda (_) (usage "find"))]) (port->list read (open-input-string rest))))
     (when (null? args) (usage "find"))
     (define role (format "~a" (car args)))
     (define name (and (pair? (cdr args)) (format "~a" (cadr args))))
     (define found
       (turn (lambda ()
               (for*/list ([w (in-list (prompt-windows p))]
                           [n (in-list (find-nodes (window-tree-of p w) #:role (and (not (equal? role "_")) role) #:name name))]
                           [el (in-value (element-with-id w (hash-ref n 'id)))] #:when el)
                 (numbered p el)))))
     (if (null? found) (say p "nothing") (for ([l (in-list (remove-duplicates found))]) (say p "~a" l)))]
    [("pick")
     (say p "Click an element in one of the windows. Control-C gives up.")
     (define el (pick! p))
     (say p "~a" (turn (lambda () (numbered p el))))]
    [("props")
     (define el (element-for p rest "props"))
     (for ([f (in-list (turn (lambda () (append (property-facts el) (layout-facts el)))))] #:unless (eq? (fact-source f) 'default))
       (say p "  ~a ~a~a" (pad (fact-name f) 18) (fact-value f) (if (fact-source f) (format "   (~a)" (fact-source f)) "")))]
    [("value")
     (define look (or (prompt-look p) (raise-user-error ",value needs a window: racket -l- rally-kit/prompt-window app.rkt")))
     (define stx (parameterize ([current-namespace (names p)]) (read-syntax 'prompt (open-input-string rest))))
     (when (eof-object? stx) (usage "value"))
     (evaluate p stx #:show (lambda (p vs) (for ([v (in-list vs)]) (turn (lambda () (look v (field-names (names p)) tools-inspector) 'shown)))))]
    [("source")
     (define sources (element-sources (element-for p rest "source")))
     (when (null? sources) (say p "it was made by no line of the program's own files"))
     (for ([s (in-list sources)]) (say p "  ~a:~a" (srcloc-source s) (srcloc-line s)))]
    [("reload")
     (define r (turn rally-reload!))
     (say p "~a" (if (null? (reloaded-files r)) "nothing changed" (format "loaded ~a" (string-join (map (lambda (f) (format "~a" f)) (reloaded-files r)) ", "))))
     (for ([e (in-list (reloaded-problems r))]) (say p "~a" (if (exn? e) (exn-message e) e)))]
    [("errors")
     (define es (prompt-errors p))
     (if (null? es) (say p "none") (for ([e (in-list (reverse es))]) (say p "~a" e)))]
    [("in")
     (define m (module-for p rest))
     (cond [m (set-prompt-module! p m) (say p "now in ~a" (module-name m))]
           [else (say p "the program has loaded: ~a" (string-join (sort (map module-name (live-files)) string<?) ", "))])]
    [("bg")
     (define stx (parameterize ([current-namespace (names p)]) (read-syntax 'prompt (open-input-string rest))))
     (when (eof-object? stx) (usage "bg"))
     (thread (lambda () (with-handlers ([exn:fail? (lambda (e) (show-error p e))]) (evaluate p stx #:here? #t) (say p "(,bg is done)"))))
     (void)]
    [("stop")
     (define c (let up ([c (innermost-call)]) (if (and c (call-outer c)) (up (call-outer c)) c)))
     (say p "~a" (if (and c (end-call! c)) (format "ended ~a" (invocation->string (call-invocation c))) "the program is in no callback"))]
    [else (say p "there is no ,~a; ,help lists what there is" (command-name c))]))

(define (usage name)
  (define h (assoc name commands))
  (raise-user-error (format ",~a ~a   ~a" name (cadr h) (caddr h))))
(define (pad s n) (string-append s (make-string (max 1 (- n (string-length s))) #\space)))

;; "$3" or "3" -> what has that number
(define (thing-for p text)
  (define m (regexp-match #px"^[$]?([0-9]+)$" text))
  (and m (hash-ref (prompt-numbers p) (string->number (cadr m)) (lambda () (raise-user-error (format "nothing has the number ~a" text))))))
(define (element-for p text name)
  (define v (thing-for p text))
  (if (element? v) v (usage name)))
(define (window-for p text)
  (define ws (car (at-a-turn p (lambda () (prompt-windows p)))))
  (define v (thing-for p text))
  (cond [(and (window? v) (memq v ws)) v]
        [v (raise-user-error (format "~a is no open window" text))]
        [(null? ws) (raise-user-error "no window is open")]
        [else (or (findf (lambda (w) (car (at-a-turn p (lambda () (window-active? w))))) ws) (car ws))]))
(define (module-for p text)
  (cond [(equal? text "main") (define m `(submod ,(prompt-file p) main)) (and (module-declared? m #f) m)]
        [(equal? text "") #f]
        [else (findf (lambda (f) (or (equal? (module-name f) text) (string-suffix? (path->string f) text))) (live-files))]))

;; On the interface thread
(define (window-tree-of p w)
  (define v (prompt-visitor p))
  (define id (hash-ref (list-ref (hash-ref (answer v (hasheq 'op "windows")) 'windows) (index-of (prompt-windows p) w)) 'window))
  (hash-ref (answer v (hasheq 'op "tree" 'window id)) 'root))
(define (element-with-id w id)
  (define r (window-root w))
  (for*/first ([top (in-list (cons (root-element r) (root-overlays r)))] [el (in-value (accessibility-element top id))] #:when el) el))

;; The element that is pressed next, in any window. The windows do not get that press
(define (pick! p)
  (define chosen (make-channel))
  (define roots
    (car (at-a-turn p
      (lambda ()
        (for/list ([w (in-list (prompt-windows p))] #:unless (root-watcher (window-root w)))      ; an inspector watches those
          (define r (window-root w))
          (define done? #f)
          (define (pointer type x y)
            (when (and (eq? type 'pointer-down) (not done?))
              (define el (element-at r x y))
              (when el (set! done? #t) (thread (lambda () (channel-put chosen el)))))
            #t)
          (root-watch! r (window-watcher (lambda (_e _target) void) void pointer void void))
          r)))))
  (when (null? roots) (raise-user-error "no window is open, or an inspector has them"))
  (dynamic-wind void
                (lambda () (sync/enable-break chosen))
                (lambda () (call-soon (lambda () (for ([r (in-list roots)]) (root-watch! r #f)))))))
