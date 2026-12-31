#lang rally
;; Fieldbook, a demo of paths that FileMaker could have taken: records, their forms and what is worked out from them.
;;
;;   racket rally-demo/old-ideas/fieldbook/fieldbook.rkt          a made-up workshop that repairs guitars and fiddles
;;   racket rally-demo/old-ideas/fieldbook/fieldbook.rkt FILE     a file; FORMAT.md says how other programs read and change it
;;
;; A name that is typed makes the relation. The person who uses a form is the one who makes it, in the same place. A result says how it
;; came about, and never only that it is wrong. Every change has an author, and the whole file can be seen as it was. And an assistant
;; proposes, with what its proposal would do, while a person says yes or no. A result can be typed too, and what leads to it is found. And the
;; whole file can be split in two, to try something in one and hold it against the other.
(require racket/runtime-path (only-in racket/file make-temporary-directory delete-directory/files file->string)
         rally/documents rally/door rally/work (only-in rally/objects hint-line) rally-kit/segmented rally-kit/info-bar "../base/run-apart.rkt" "../base/things.rkt" "../base/past.rkt" (except-in "model.rkt" part)
         "sample.rkt" "open-file.rkt" "making.rkt" "book.rkt" "commands.rkt" "worlds.rkt" "planning.rkt" "page.rkt" "lists.rkt" "panel.rkt" "tools.rkt")
(provide book-view book-actions open-fieldbook)
(define-runtime-path assistant-program "assistant.rkt")
(define-runtime-path let-in-program "let-in.rkt")
(module started-apart racket/base (require (only-in "assistant.rkt") (only-in "let-in.rkt")))   ; never run: it has them compiled with this program

;; ---- what can be done -------------------------------------------------------------------------------

;; Each action works on the file or on the world that is seen, whichever it is then. window: gives the window that questions are asked over, or #f
(define (book-actions ws [window (lambda () #f)])
  (state shown #:from (shown-book ws))
  (state world #:from (worlds-shown ws))
  (state mode #:from (book-mode (worlds-file ws)))
  (derived open? (signal-ref (open-to-change shown)))
  (derived work (signal-ref (book-state shown)))
  (derived chosen? (cond [(not (eq? mode 'browse)) (off-because "Finish looking first")] [(signal-ref (book-current shown)) #t] [else (off-because "No record is chosen")]))
  (derived in-file? (if world (off-because "Go to the file first: this is a what-if") #t))
  (define-syntax-rule (and-open more) (if (eq? open? #t) more open?))
  (define (say-it! words) (say! shown words))
  (define (moving make icon) (let ([a (make (signal-of work) #:move (lambda (f) (move! shown f)))]) (action-with a #:icon icon #:enabled? (and-open (signal-ref (action-enabled? a))))))
  ;; what f gives for the file that a person picks, or #f once it was said why not
  (define (of-picked filters f)
    (choose-file (window) 'open #:filters filters
      (lambda (paths)
        (when paths
          (define-values (_folder name _dir?) (split-path (first paths)))
          (define got (with-handlers ([exn:fail? (lambda (e) (say-it! (exn-message e)) #f)]) (f (first paths))))
          (when got (got name))))))
  (state asking? #f)
  ;; for an assistant of the person's own, as long as they like. What it may read is theirs to say, at any time.
  (state standing #f)
  (state records? #f)
  (define (let-in!)
    (cond [standing (door-close! standing) (set! standing #f) (say-it! "No assistant can read this now.")]
          [else (set! standing (open-door (filter values (list (window))) #:name door-name #:operations (operations (shown-book ws) (signal-of records?))))
                (say-it! (format "An assistant on this computer can now read the names of your tables and fields, ask and propose. It can change nothing. For Claude Code, once: claude mcp add fieldbook -- racket ~a" (path->string let-in-program)))]))
  ;; The assistant that comes with this is another program. It comes in by a door that is there for it alone, and only while it works.
  (define (ask-assistant!)
    (define b shown)
    (define (proposed) (length (signal-peek (book-proposed b))))
    (define before (proposed))
    (define folder (make-temporary-directory "fieldbook-~a"))
    (define door (open-door (filter values (list (window))) #:name door-name #:directory folder #:operations (operations (signal b) (signal #t))))
    (define (finished code)
      (door-close! door)
      (delete-directory/files folder #:must-exist? #f)
      (set! asking? #f)
      (define n (- (proposed) before))
      (say! b (cond [(not (eqv? 0 code)) "The assistant stopped with an error."] [(> n 0) (format "The assistant proposes ~a thing~a. Nothing is done before you say yes." n (if (= n 1) "" "s"))] [else "The assistant found nothing new."])))
    (set! asking? #t)
    (signal-set! (book-panel b) 'proposed)
    (in-background (lambda () (run-apart assistant-program (path->string folder))) #:done finished)
    (void))
  (define all
    (list
     (action 'new "&New Record" #:icon 'add #:keys '((meta #\n)) #:enabled? (and-open (eq? mode 'browse)) #:run (lambda () (run-in shown 'new-record (store-thing (now shown) (signal-peek (book-table shown))) "")))
     (action 'delete "&Delete Record" #:icon 'delete #:enabled? (and-open chosen?) #:run (lambda () (run-in shown 'delete-record (signal-peek (book-current shown)))))
     (action 'find "&Find…" #:icon 'search #:keys '((meta #\f)) #:enabled? open? #:run (lambda () (begin-find! shown)))
     (action 'all "Show &All" #:icon 'apps-list #:enabled? (and-open (if (finding? shown) #t (off-because "All records are shown"))) #:run (lambda () (show-all! shown)))
     (moving work-undo-action 'arrow-undo)
     (moving work-redo-action 'arrow-redo)
     (action 'paste-rows "Take In &Copied Rows" #:icon 'clipboard-paste #:enabled? open? #:run (lambda () (request-clipboard-text (lambda (t) (if t (take-in-rows! shown "Copied rows" t) (say-it! "No text was copied."))))))
     (action 'rows "Take In &Rows from a File…" #:icon 'arrow-download #:enabled? open?
             #:run (lambda () (of-picked '(("Rows" ("csv" "tsv" "txt"))) (lambda (path) (define t (file->string path)) (lambda (name) (take-in-rows! shown (path->string (path-replace-extension name #"")) t))))))
     (action 'sample-rows "Take In &Sample Rows" #:enabled? open? #:run (lambda () (take-in-rows! shown "Sample rows" sample-rows)))
     (action 'copy "&Bring In a Copy of This File…" #:icon 'arrow-sync #:enabled? (and-open in-file?)
             #:run (lambda () (of-picked '(("Fieldbooks" ("json"))) (lambda (path) (define w (read-fieldbook path)) (lambda (name) (bring-in-copy! shown w (path->string name)))))))
     (action 'without-history "Save a Copy Without &History…" #:enabled? (and-open in-file?)
             #:run (lambda ()
                     (choose-file (window) 'save #:name "Workshop, without history.json" #:filters '(("Fieldbooks" ("json")))
                                  (lambda (paths)
                                    (when paths
                                      (define wrong (with-handlers ([exn:fail:filesystem? exn-message]) (write-fieldbook! (without-history work) (first paths)) #f))
                                      (say-it! (or wrong "The copy holds the tables as they are now, and nothing of what was there before.")))))))
     (action 'ask "&Ask the Assistant" #:icon 'chat #:enabled? (and-open (if asking? (off-because "The assistant is reading the file") #t)) #:run ask-assistant!)
     (action 'let-in "&Let an Assistant In" #:checked? (and standing #t) #:run let-in!)
     (action 'let-records "It May Read the &Records Too" #:checked? records? #:enabled? (if standing #t (off-because "No assistant is let in")) #:run (lambda () (set! records? (not records?))))))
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

;; ---- the window -------------------------------------------------------------------------------------

(part (book-view ws as #:windows [windows (lambda () '())])
  (state world #:from (worlds-shown ws))
  (state beside? #:from (worlds-beside? ws))
  (define (a id) (hash-ref as id))
  (define commands (snapshot (append (planning-commands ws) (world-commands ws))))
  (define (try name f) (define r (try-in-one! ws name f)) (when (off-because? r) (say! (worlds-file ws) (off-because-why r))))
  (column #:commands commands
    (toolbar #:name "Records" (a 'new) (a 'delete) menu-separator (a 'find) (a 'all) menu-separator (a 'undo) (a 'redo) menu-separator (a 'rows) (a 'ask) menu-separator (command-called commands 'what-if))
    (worlds-bar ws)
    (column #:grow 1
      (let ([w world])                                     ; another one is seen in views of its own
        (if (and w beside?) (both-view ws w) (one-view (if w (world-book w) (worlds-file ws)) (a 'ask) try windows))))
    (toolbar #:name "Status" #:style-class 'status (text (format "~a is at work" (book-author (worlds-file ws)))) (row #:width 24) (hint-line #:grow 1))))

;; The file and what is tried, as tabs. There is no bar before there is a world.
(part (worlds-bar ws)
  (state world #:from (worlds-shown ws))
  (state others #:from (worlds-others ws))
  (state beside? #:from (worlds-beside? ws))
  (define (tab w name) (button name #:style-class (if (eq? world w) 'accent 'subtle) #:presents w #:action (lambda () (show-world! ws w))))
  (define ((if-seen proc))
    (define w world)
    (when w (define r (proc ws w)) (when (off-because? r) (say! (world-book w) (off-because-why r)))))
  (row #:padding 8 #:gap 6 #:align 'center #:visible? (pair? others)
    (row #:gap 4
      (tab #f "The file")
      (each ([w others]) #:key (values w) #:orientation 'horizontal #:gap 4 (tab w (format "What if: ~a" (world-name w)))))
    (row #:grow 1)
    (switch "Beside the file" #:checked? beside? #:on-change (lambda (on?) (compare! ws on?)))
    (row #:width 8)
    (button "Keep It" #:style-class 'accent #:tooltip "The file becomes as it is here, in one step that can be taken back" #:visible? (and world #t) #:action (if-seen keep-world!))
    (button "Throw It Away" #:visible? (and world #t) #:action (if-seen drop-world!))))

(part (one-view b ask try windows)
  (state then #:from (book-then b))
  (column #:grow 1
    (notices b)
    (row #:grow 1
      (column #:grow 1 (let ([t then]) (workspace (if t (cdr t) b) b)))
      (column #:commands (commands-in b) (side-panel b ask #:try try #:windows windows)))))
(part (notices b)
  (state then #:from (book-then b))
  (state news #:from (book-news b))
  (state mode #:from (book-mode b))
  (column #:padding 8 #:gap 6 #:visible? (or (string? news) (pair? then) (eq? mode 'find))
    (info-bar (or news "") #:visible? (string? news) #:on-dismiss (lambda () (say! b #f)))
    (info-bar "Fill in what to look for, in as many boxes as you like. Also: = for empty, * for anything, <5, >5, 2..5"
              #:visible? (eq? mode 'find) #:action (action 'found "Find" #:run (lambda () (leave-mode! b))) #:on-dismiss (lambda () (show-all! b)))
    (column #:visible? (pair? then)
      (info-bar #:kind 'caution (if then (format "The whole file as it was on ~a, after ~a: ~a. Nothing here can be changed." (clock-text (moment-time (car then))) (moment-author (car then)) (moment-label (car then))) "")
                #:action (action 'now "Back to Now" #:run (lambda () (back-to-now! b)))))))

;; The same record in the file and in a world, both to be typed in, and at the left what differs between the two in the whole file
(define (both-view ws w)
  (define-values (file other) (values (worlds-file ws) (world-book w)))
  (define (pane b name against its-name)
    (column #:grow 1 #:min-width 0 #:commands (commands-in b)
      (row #:padding 12 #:align 'center (text name #:font 'body-strong))
      (notices b)
      (record-page b #:against against #:called its-name)))
  (row #:grow 1
    (differences-panel file other)
    (pane file "The file" other "What if")
    (pane other (format "What if: ~a" (world-name w)) file "The file")))

;; A table's name, with how many records it has
(part (table-button s t on? go!)
  (derived name (thing-field t 'name))
  (derived n (length (table-records s (thing-id t))))
  (button #:center? #f #:min-width 0 #:style-class (if on? 'accent 'subtle) #:name (format "~a, ~a records" name n) #:presents t #:action go!
    (icon 'table #:look-from 'parent) (text name #:look-from 'parent #:grow 1) (text (number->string n) #:look-from 'parent)))
;; The tables and records at the left, and the chosen one. b is the file's own book, or one of the past; own is the file's
(part (workspace b own)
  (state s #:from (book-value b))
  (state table #:from (book-table b))
  (state records #:from (book-records b))
  (state found #:from (book-found b))
  (state current #:from (book-current b))
  (state shown-as #:from (book-shown-as b))
  (state mode #:from (book-mode b))
  (state rows-to-take #:from (book-plan b))
  (derived live? (book-live? b))
  (row #:grow 1 #:commands (commands-in b)
    (column #:width 240
      (column #:padding 12 #:gap 2
        (text "Tables" #:font 'caption #:style-class 'secondary)
        (each ([t (tables s)]) #:key (thing-id t) #:gap 2
          (table-button s t (equal? table (thing-id t)) (lambda () (go-to! b (thing-id t)))))
        (when live? (row #:height 4))
        (when live? (line-for "New table: type its name" "New table" (lambda (t) (make-table! b t)))))
      (column #:grow 1 (navigator b)))
    (column #:grow 1
      (row #:padding 10 #:gap 14 #:align 'center
        (segmented '(form list table) #:name "Show as" #:label (lambda (v) (case v [(form) "Form"] [(list) "List"] [else "Table"])) #:selected shown-as #:enabled? (eq? mode 'browse))
        (row #:grow 1)
        (unless live? (button "Bring This Record Back" #:tooltip "All its fields get what they held then, as one new step" #:enabled? (and current #t) #:action (lambda () (bring-record-back! own))))
        (text (if (finding? b) (format "~a found of ~a" (length found) (length records)) (format "~a records" (length records))) #:style-class 'secondary))
      (column #:grow 1
        (case (cond [(and live? rows-to-take) 'import] [(eq? 'find mode) 'find] [else shown-as])
          [(import) (import-view b)]
          [(find) (find-page b)]
          [(list) (records-list b)]
          [(table) (let ([t table]) (records-table b))]      ; another table has other columns
          [else (record-page b)])))))

(define (open-fieldbook start #:as [who (first people)] #:by [by "Status"] #:file [path #f])
  (define ws (make-worlds (make-book start #:author who #:by by)))
  (values ws (fieldbook-window ws path)))
(window (fieldbook-window ws path) "Fieldbook" #:document file #:width 1360 #:height 860
        #:on-open (lambda () (when path (document-open! file path)))
        #:menus (menu-bar (bar-menu "&File" (document-entries file) menu-separator (a 'without-history)) (bar-menu "&Edit" (a 'undo) (a 'redo) menu-separator (edit-entries #:commands '(cut copy paste select-all)))
                          (bar-menu "&Record" (a 'new) (a 'delete) menu-separator (a 'find) (a 'all))
                          (bar-menu "&Try" (for/list ([id '(what-if compare-what-if keep-what-if drop-what-if)]) (command-called tries id)) menu-separator (command-called tries 'plan-week) (command-called tries 'stop-planning))
                          (bar-menu "&Bring In" (a 'rows) (a 'paste-rows) (a 'sample-rows) menu-separator (a 'copy))
                          (bar-menu "&Assistant" (a 'ask) menu-separator (a 'let-in) (a 'let-records)))
  (define b (worlds-file ws))
  (define tries (append (planning-commands ws) (world-commands ws)))
  (define as (book-actions ws (lambda () this-window)))
  (define (a id) (hash-ref as id))
  (state work #:from (book-state b))
  (derived drafts (worlds->drafts ws))
  (define file                                             ; the file, and what is tried with it
    (document (signal-of (cons work drafts)) #:new (lambda () (list (sample-fieldbook)))
              #:read (lambda (path) (cons (read-fieldbook path) (read-drafts path))) #:write (lambda (all path) (write-fieldbook! (car all) path (cdr all)))
              #:same? (lambda (x y) (and (equal? (work-value (car x)) (work-value (car y))) (equal? (cdr x) (cdr y))))
              #:show! (lambda (all) (set-drafts! ws '()) (show-work! b (car all)) (set-drafts! ws (cdr all)))
              #:file-name "Workshop.json" #:filters '(("Fieldbooks" ("json")))
              #:on-saved (lambda (_) (set! work (work-pause work)))))
  (book-view ws as #:windows (lambda () (list this-window))))

(module+ main
  (require racket/cmdline)
  (define who (first people))
  (define path (command-line #:program "fieldbook" #:once-each [("--as") name "Who is at work" (set! who name)] #:args ([file #f]) file))
  (set-app-name! "Fieldbook")
  (call-now (lambda () (open-fieldbook (sample-fieldbook) #:as who #:file path) (void)))
  (wait-for-windows))
