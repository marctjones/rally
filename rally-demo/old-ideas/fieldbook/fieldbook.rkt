#lang racket/base
;; Fieldbook, a demo of paths that FileMaker could have taken: records, their forms and what is worked out from them.
;;
;;   racket rally-demo/old-ideas/fieldbook/fieldbook.rkt          a made-up workshop that repairs guitars and fiddles
;;   racket rally-demo/old-ideas/fieldbook/fieldbook.rkt FILE     a file; FORMAT.md says how other programs read and change it
;;
;; A name that is typed makes the relation. The person who uses a form is the one who makes it, in the same place. A result says how it
;; came about, and never only that it is wrong. Every change has an author, and the whole file can be seen as it was. And an assistant
;; proposes, with what its proposal would do, while a person says yes or no. A result can be typed too, and what leads to it is found. And the
;; whole file can be split in two, to try something in one and hold it against the other.
(module configure-runtime racket/base (require "../../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/file racket/list racket/string compiler/find-exe racket/runtime-path
         (except-in "../../../rally/main.rkt" step-number) "../../../rally/documents.rkt" "../../../rally/door.rkt" "../../../rally-kit/segmented.rkt" "../../../rally-kit/info-bar.rkt"
         "../../../rally/work.rkt" "../../../rally/objects.rkt" "../base/things.rkt" "../base/past.rkt" "model.rkt"
         "sample.rkt" "open-file.rkt" "making.rkt" "book.rkt" "commands.rkt" "worlds.rkt" "planning.rkt" "page.rkt" "lists.rkt" "panel.rkt" "tools.rkt")
(provide (contract-out
          [book-view (-> worlds? (hash/c symbol? action?) element?)]
          [book-actions (->* (worlds?) ((-> any/c)) (hash/c symbol? action?))]
          [open-fieldbook (->* (work?) (#:as string? #:by (or/c #f string?) #:file (or/c #f path-string?)) (values worlds? any/c))]))
(define-runtime-path assistant-program "assistant.rkt")
(define-runtime-path let-in-program "let-in.rkt")

;; ---- what can be done -------------------------------------------------------------------------------

;; window: gives the window that questions are asked over, or #f
(define (book-actions ws [window (lambda () #f)])
  ;; each works on the file or on the world that is seen, whichever it is then
  (define shown (shown-book ws))
  (define (it) (signal-peek shown))
  (define (of-it get) (computed (lambda () (signal-ref (get (signal-ref shown))))))
  (define mode (book-mode (worlds-file ws)))
  (define file-seen? (signal-map (lambda (w) (if w (off-because "Go to the file first: this is a what-if") #t)) (worlds-shown ws)))
  (define open? (of-it open-to-change))
  (define chosen? (signal-map (lambda (r m) (cond [(not (eq? m 'browse)) (off-because "Finish looking first")] [r #t] [else (off-because "No record is chosen")])) (of-it book-current) mode))
  (define browse? (signal-map (lambda (m) (eq? m 'browse)) mode))
  (define (and-open s) (signal-map (lambda (a c) (if (eq? a #t) c a)) open? s))
  (define (moving make icon) (let ([a (make (of-it book-state) #:move (lambda (f) (move! (it) f)))]) (action-with a #:icon icon #:enabled? (and-open (action-enabled? a)))))
  (define asking? (signal #f))
  ;; for an assistant of the person's own, as long as they like. What it may read is theirs to say, at any time.
  (define standing (signal #f))
  (define records? (signal #f))
  (define (let-in!)
    (define d (signal-peek standing))
    (cond [d (door-close! d) (signal-set! standing #f) (say! (it) "No assistant can read this now.")]
          [else (signal-set! standing (open-door (filter values (list (window))) #:name door-name #:without left-out #:operations (operations shown records?)))
                (say! (it) (format "An assistant on this computer can now read the names of your tables and fields, ask and propose. It can change nothing. For Claude Code, once: claude mcp add fieldbook -- racket ~a" (path->string let-in-program)))]))
  (define all
    (list
     (action 'new "&New Record" #:icon 'add #:keys '((meta #\n)) #:enabled? (and-open browse?) #:run (lambda () (new-record! (it) (signal-peek (book-table (it))))))
     (action 'delete "&Delete Record" #:icon 'delete #:enabled? (and-open chosen?) #:run (lambda () (delete-record! (it) (signal-peek (book-record (it))))))
     (action 'find "&Find…" #:icon 'search #:keys '((meta #\f)) #:enabled? open? #:run (lambda () (begin-find! (it))))
     (action 'all "Show &All" #:icon 'apps-list #:enabled? (and-open (computed (lambda () (if (finding? (signal-ref shown)) #t (off-because "All records are shown"))))) #:run (lambda () (show-all! (it))))
     (moving work-undo-action 'arrow-undo)
     (moving work-redo-action 'arrow-redo)
     (action 'paste-rows "Take In &Copied Rows" #:icon 'clipboard-paste #:enabled? open?
             #:run (lambda () (request-clipboard-text (lambda (t) (if t (take-in-rows! (it) "Copied rows" t) (say! (it) "No text was copied."))))))
     (action 'rows "Take In &Rows from a File…" #:icon 'arrow-download #:enabled? open?
             #:run (lambda ()
                     (choose-file (window) 'open #:filters '(("Rows" ("csv" "tsv" "txt")))
                                  (lambda (paths)
                                    (when paths
                                      (define-values (_folder name _dir?) (split-path (first paths)))
                                      (define t (with-handlers ([exn:fail? (lambda (e) (say! (it) (exn-message e)) #f)]) (file->string (first paths))))
                                      (when t (take-in-rows! (it) (path->string (path-replace-extension name #"")) t)))))))
     (action 'sample-rows "Take In &Sample Rows" #:enabled? open? #:run (lambda () (take-in-rows! (it) "Sample rows" sample-rows)))
     (action 'copy "&Bring In a Copy of This File…" #:icon 'arrow-sync #:enabled? (and-open file-seen?)
             #:run (lambda ()
                     (choose-file (window) 'open #:filters '(("Fieldbooks" ("json")))
                                  (lambda (paths)
                                    (when paths
                                      (define-values (_folder name _dir?) (split-path (first paths)))
                                      (define s (with-handlers ([exn:fail? (lambda (e) (say! (it) (exn-message e)) #f)]) (read-fieldbook (first paths))))
                                      (when s (bring-in-copy! (it) s (path->string name))))))))
     (action 'without-history "Save a Copy Without &History…" #:enabled? (and-open file-seen?)
             #:run (lambda ()
                     (choose-file (window) 'save #:name "Workshop, without history.json" #:filters '(("Fieldbooks" ("json")))
                                  (lambda (paths)
                                    (when paths
                                      (define wrong (with-handlers ([exn:fail:filesystem? exn-message]) (write-fieldbook! (without-history (signal-peek (book-state (it)))) (first paths)) #f))
                                      (say! (it) (or wrong "The copy holds the tables as they are now, and nothing of what was there before.")))))))
     (action 'ask "&Ask the Assistant" #:icon 'chat #:enabled? (signal-map (lambda (p a) (cond [(not (eq? p #t)) p] [a (off-because "The assistant is reading the file")] [else #t])) open? asking?)
             #:run (lambda () (ask-assistant! (it) window asking?)))
     (action 'let-in "&Let an Assistant In" #:checked? (signal-map (lambda (d) (and d #t)) standing) #:run let-in!)
     (action 'let-records "It May Read the &Records Too" #:checked? records? #:enabled? (signal-map (lambda (d) (if d #t (off-because "No assistant is let in"))) standing) #:run (lambda () (signal-update! records? not)))))
  (for/hash ([a (in-list all)]) (values (action-id a) a)))

;; What comes in by a door. records?: whether it may read them; if not, it gets no name of one, not even in what a proposal would do. shown: a
;; signal with the book that it works on, which is the one that the person sees.
(define (operations shown records?)
  (define (it) (signal-peek shown))
  (define (fields) (hasheq 'tables (for/list ([t (in-list (tables->jsexpr (now (it))))]) (hash-set (hash-remove t 'records) 'records (length (hash-ref t 'records)))) 'commands (for-assistants (book-commands (it)))))
  (define (suggest input who)
    (define b (it))
    (define before (now b))
    (define x (runs->proposal (hash-ref input 'title) (hash-ref input 'why) who (hash-ref input 'changes)))
    (define wrong (propose! b x))
    (define after ((proposal-change x) before))
    (cond [wrong (format "Not proposed: ~a" wrong)]
          [else (signal-set! (book-panel b) 'proposed)
                (if (signal-peek records?) (format "Proposed, and the person will be asked. It would do this:\n~a" (string-join (effects before after 20) "\n"))
                    (format "Proposed, and the person will be asked.~a" (string-append* (map (lambda (n) (string-append " " n)) (rule-counts before after)))))]))
  (list (door-operation read-fields-tool (lambda (_input _caller) (fields)))
        (door-operation read-tables-tool (lambda (_input _caller) (if (signal-peek records?) (hash-set (fields) 'tables (tables->jsexpr (now (it)))) "The person lets you read the names of tables and fields, and no records.")))
        (door-operation suggest-changes-tool (lambda (input caller) (suggest input (door-caller-name caller))))
        (door-operation ask-person-tool (lambda (input caller) (ask! (it) (hash-ref input 'question) (door-caller-name caller)) "The person will be asked. read_answers has the answer once there is one."))
        (door-operation read-answers-tool (lambda (_input caller) (hasheq 'answers (for/list ([q (in-list (signal-peek (book-questions (it))))] #:when (equal? (door-caller-name caller) (question-author q))) (hasheq 'question (question-words q) 'answer (or (question-answer q) 'null))))))))

;; The assistant that comes with this is another program. It comes in by a door that is there for it alone, and only while it works.
(define (ask-assistant! b window asking?)
  (define before (length (signal-peek (book-proposed b))))
  (define folder (make-temporary-directory "fieldbook-~a"))
  (define door
    (open-door (filter values (list (window))) #:name door-name #:directory folder #:without left-out
               #:operations (operations (signal b) (signal #t))))
  (define finished (signal #f))
  (signal-observe! finished
    (lambda (code)
      (door-close! door)
      (delete-directory/files folder #:must-exist? #f)
      (signal-set! asking? #f)
      (define n (- (length (signal-peek (book-proposed b))) before))
      (say! b (cond [(not (eqv? 0 code)) "The assistant stopped with an error."] [(> n 0) (format "The assistant proposes ~a thing~a. Nothing is done before you say yes." n (if (= n 1) "" "s"))] [else "The assistant found nothing new."]))))
  (signal-set! asking? #t)
  (signal-set! (book-panel b) 'proposed)
  (thread (lambda ()
            (define-values (p out in _err) (subprocess #f #f (current-error-port) (find-exe) assistant-program (path->string folder)))
            (close-output-port in)
            (subprocess-wait p)
            (close-input-port out)
            (signal-post! finished (subprocess-status p))))
  (void))

;; ---- the window -------------------------------------------------------------------------------------

(define (book-view ws as)
  (define (a id) (hash-ref as id))
  (define commands (append (planning-commands ws) (world-commands ws)))
  (column #:align 'stretch #:commands commands
    (toolbar #:name "Records" (a 'new) (a 'delete) menu-separator (a 'find) (a 'all) menu-separator (a 'undo) (a 'redo) menu-separator (a 'rows) (a 'ask) menu-separator (command-called commands 'what-if))
    (worlds-bar ws)
    (signal-view (computed (lambda () (define w (signal-ref (worlds-shown ws))) (list w (and w (signal-ref (worlds-beside? ws)))))) #:grow 1 #:align-self 'stretch
      (lambda (what)
        (define w (first what))
        (if (second what) (both-view ws w) (one-view (if w (world-book w) (worlds-file ws)) (a 'ask) (lambda (name f) (define r (try-in-one! ws name f)) (when (off-because? r) (say! (worlds-file ws) (off-because-why r))))))))
    (toolbar #:name "Status" #:style-class 'status (text (format "~a is at work" (book-author (worlds-file ws)))) (row #:width 24) (hint-line #:grow 1))))

;; The file and what is tried, as tabs. There is no bar before there is a world.
(define (worlds-bar ws)
  (define (tab w name)
    (define on? (signal-map (lambda (s) (eq? s w)) (worlds-shown ws)))
    (button name #:style-class (signal-map (lambda (on?) (if on? 'accent 'subtle)) on?) #:presents w #:action (lambda () (show-world! ws w))))
  (define ((if-seen proc))
    (define w (signal-peek (worlds-shown ws)))
    (when w (define r (proc ws w)) (when (off-because? r) (say! (world-book w) (off-because-why r)))))
  (define tried? (signal-map world? (worlds-shown ws)))
  (row #:padding 8 #:gap 6 #:align 'center #:visible? (signal-map pair? (worlds-others ws))
    (signal-view (worlds-others ws) (lambda (all) (row #:gap 4 (tab #f "The file") (for/list ([w (in-list all)]) (tab w (format "What if: ~a" (world-name w)))))))
    (row #:grow 1)
    (switch "Beside the file" #:checked? (worlds-beside? ws) #:on-change (lambda (on?) (compare! ws on?)))
    (row #:width 8)
    (button "Keep It" #:style-class 'accent #:tooltip "The file becomes as it is here, in one step that can be taken back" #:visible? tried? #:action (if-seen keep-world!))
    (button "Throw It Away" #:visible? tried? #:action (if-seen drop-world!))))

(define (one-view b ask try)
  (column #:align 'stretch
    (notices b)
    (row #:grow 1 #:align 'stretch
      (signal-view (book-then b) #:grow 1 #:align-self 'stretch
        (lambda (t) (workspace (if t (cdr t) b) b)))
      (column #:align 'stretch #:commands (book-commands b) (side-panel b ask #:try try)))))
(define (notices b)
  (define past? (signal-map pair? (book-then b)))
  (define news (book-news b))
  (column #:padding 8 #:gap 6 #:align 'stretch #:visible? (signal-map (lambda (n t m) (or (string? n) (pair? t) (eq? m 'find))) news (book-then b) (book-mode b))
    (info-bar (signal-map (lambda (n) (or n "")) news) #:visible? (signal-map string? news) #:on-dismiss (lambda () (say! b #f)))
    (info-bar "Fill in what to look for, in as many boxes as you like. Also: = for empty, * for anything, <5, >5, 2..5"
              #:visible? (signal-map (lambda (m) (eq? m 'find)) (book-mode b)) #:action (action 'found "Find" #:run (lambda () (leave-mode! b))) #:on-dismiss (lambda () (show-all! b)))
    (column #:align 'stretch #:visible? past?
      (info-bar #:kind 'caution (signal-map (lambda (t) (if t (format "The whole file as it was on ~a, after ~a: ~a. Nothing here can be changed." (clock-text (moment-time (car t))) (moment-author (car t)) (moment-label (car t))) "")) (book-then b))
                #:action (action 'now "Back to Now" #:run (lambda () (back-to-now! b)))))))

;; The same record in the file and in a world, both to be typed in, and at the left what differs between the two in the whole file
(define (both-view ws w)
  (define-values (file other) (values (worlds-file ws) (world-book w)))
  (define (pane b name against its-name)
    (column #:grow 1 #:min-width 0 #:align 'stretch #:commands (book-commands b)
      (row #:padding 12 #:align 'center (text name #:font 'body-strong))
      (notices b)
      (record-page b #:against against #:called its-name)))
  (row #:align 'stretch
    (differences-panel file other)
    (pane file "The file" other "What if")
    (pane other (format "What if: ~a" (world-name w)) file "The file")))

;; The tables and records at the left, and the chosen one. b is the file's own book, or one of the past; own is the file's
(define (workspace b own)
  (define live? (book-live? b))
  (define tables-now (signal-map (lambda (s) (map (lambda (t) (list t (thing-field t 'name) (length (table-records s (thing-id t))))) (tables s))) (book-value b)))
  (define count-text (computed (lambda () (define all (length (signal-ref (book-records b)))) (define some (length (signal-ref (book-found b)))) (if (finding? b) (format "~a found of ~a" some all) (format "~a records" all)))))
  (row #:align 'stretch #:commands (book-commands b)
    (column #:width 240 #:align 'stretch
      (column #:padding 12 #:gap 2 #:align 'stretch
        (text "Tables" #:font 'caption #:style-class 'secondary)
        (signal-view tables-now #:align-self 'stretch
          (lambda (ts)
            (column #:gap 2 #:align 'stretch
              (for/list ([t (in-list ts)])
                (define on? (signal-map (lambda (id) (equal? id (thing-id (first t)))) (book-table b)))
                (button #:center? #f #:min-width 0 #:style-class (signal-map (lambda (on?) (if on? 'accent 'subtle)) on?) #:name (format "~a, ~a records" (second t) (third t)) #:presents (first t) #:action (lambda () (go-to! b (thing-id (first t))))
                        (icon 'table #:look-from 'parent) (text (second t) #:look-from 'parent #:grow 1) (text (number->string (third t)) #:look-from 'parent))))))
        (and live? (row #:height 4)) (and live? (line-for "New table: type its name" "New table" (lambda (t) (make-table! b t)))))
      (column #:grow 1 #:align 'stretch (navigator b)))
    (column #:grow 1 #:align 'stretch
      (row #:padding 10 #:gap 14 #:align 'center
           (segmented '(form list table) #:name "Show as" #:label (lambda (v) (case v [(form) "Form"] [(list) "List"] [else "Table"])) #:selected (book-shown-as b) #:enabled? (signal-map (lambda (m) (eq? m 'browse)) (book-mode b))
                      #:on-change (lambda (v) (signal-set! (book-shown-as b) v)))
           (row #:grow 1)
           (and (not live?) (button "Bring This Record Back" #:tooltip "All its fields get what they held then, as one new step" #:enabled? (signal-map thing? (book-current b)) #:action (lambda () (bring-record-back! own))))
           (text count-text #:style-class 'secondary))
      (signal-view (computed (lambda () (cond [(and live? (signal-ref (book-plan b))) 'import] [(eq? 'find (signal-ref (book-mode b))) 'find] [else (signal-ref (book-shown-as b))]))) #:grow 1 #:align-self 'stretch
        (lambda (what)
          (case what
            [(import) (import-view b)]
            [(find) (find-page b)]
            [(list) (records-list b)]
            [(table) (signal-view (book-table b) #:grow 1 #:align-self 'stretch (lambda (_) (records-table b)))]
            [else (record-page b)]))))))

(define (open-fieldbook start #:as [who (first people)] #:by [by "Status"] #:file [path #f])
  (define b (make-book start #:author who #:by by))
  (define ws (make-worlds b))
  (define file
    ;; the file, and what is tried with it
    (document (computed (lambda () (cons (signal-ref (book-state b)) (worlds->drafts ws)))) #:new (lambda () (list (sample-fieldbook)))
              #:read (lambda (path) (cons (read-fieldbook path) (read-drafts path))) #:write (lambda (all path) (write-fieldbook! (car all) path (cdr all)))
              #:same? (lambda (x y) (and (equal? (work-value (car x)) (work-value (car y))) (equal? (cdr x) (cdr y))))
              #:show! (lambda (all) (set-drafts! ws '()) (show-work! b (car all)) (set-drafts! ws (cdr all)))
              #:file-name "Workshop.json" #:filters '(("Fieldbooks" ("json")))
              #:on-saved (lambda (_) (signal-update! (book-state b) work-pause))))
  (define w #f)
  (define as (book-actions ws (lambda () w)))
  (define (a id) (hash-ref as id))
  (set! w (open-document-window file (book-view ws as) #:width 1360 #:height 860))
  (define tries (append (planning-commands ws) (world-commands ws)))
  (set-menu-bar! (menu-bar (bar-menu "&File" (document-menu file) menu-separator (a 'without-history)) (bar-menu "&Edit" (a 'undo) (a 'redo) menu-separator (edit-menu #:commands '(cut copy paste select-all)))
                           (bar-menu "&Record" (a 'new) (a 'delete) menu-separator (a 'find) (a 'all))
                           (bar-menu "&Try" (for/list ([id '(what-if compare-what-if keep-what-if drop-what-if)]) (command-called tries id)) menu-separator (command-called tries 'plan-week) (command-called tries 'stop-planning))
                           (bar-menu "&Bring In" (a 'rows) (a 'paste-rows) (a 'sample-rows) menu-separator (a 'copy))
                           (bar-menu "&Assistant" (a 'ask) menu-separator (a 'let-in) (a 'let-records))))
  (when path (document-open! file path))
  (values ws w))

(module+ main
  (require racket/cmdline)
  (define who (first people))
  (define path (command-line #:program "fieldbook" #:once-each [("--as") name "Who is at work" (set! who name)] #:args ([file #f]) file))
  (set-app-name! "Fieldbook")
  (call-now (lambda () (open-fieldbook (sample-fieldbook) #:as who #:file path) (void)))
  (wait-for-windows))
