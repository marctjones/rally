#lang racket/base
;; Fieldbook, a demo of paths that FileMaker could have taken: records, their forms and what is worked out from them.
;;
;;   racket rally-demo/old-ideas/fieldbook/fieldbook.rkt          a made-up workshop that repairs guitars and fiddles
;;   racket rally-demo/old-ideas/fieldbook/fieldbook.rkt FILE     a file; FORMAT.md says how other programs read and change it
;;
;; A name that is typed makes the relation. The person who uses a form is the one who makes it, in the same place. A result says how it
;; came about, and never only that it is wrong. Every change has an author, and the whole file can be seen as it was. And an assistant
;; proposes, with what its proposal would do, while a person says yes or no.
(module configure-runtime racket/base (require "../../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/file racket/list racket/string compiler/find-exe racket/runtime-path
         (except-in "../../../rally/main.rkt" step-number) "../../../rally/documents.rkt" "../../../rally/door.rkt" "../../../rally-kit/segmented.rkt" "../../../rally-kit/info-bar.rkt"
         "../../../rally/work.rkt" "../../../rally/objects.rkt" "../base/things.rkt" "../base/past.rkt" "model.rkt"
         "sample.rkt" "open-file.rkt" "making.rkt" "book.rkt" "commands.rkt" "page.rkt" "lists.rkt" "panel.rkt" "tools.rkt")
(provide (contract-out
          [book-view (-> book? (hash/c symbol? action?) element?)]
          [book-actions (->* (book?) ((-> any/c)) (hash/c symbol? action?))]
          [open-fieldbook (->* (work?) (#:as string? #:by (or/c #f string?) #:file (or/c #f path-string?)) (values book? any/c))]))
(define-runtime-path assistant-program "assistant.rkt")

;; ---- what can be done -------------------------------------------------------------------------------

;; window: gives the window that questions are asked over, or #f
(define (book-actions b [window (lambda () #f)])
  (define open? (open-to-change b))
  (define chosen? (signal-map (lambda (r m) (cond [(not (eq? m 'browse)) (off-because "Finish looking first")] [r #t] [else (off-because "No record is chosen")])) (book-current b) (book-mode b)))
  (define browse? (signal-map (lambda (m) (eq? m 'browse)) (book-mode b)))
  (define (and-open s) (signal-map (lambda (a c) (if (eq? a #t) c a)) open? s))
  (define (moving make icon) (let ([a (make (book-state b) #:move (lambda (f) (move! b f)))]) (action-with a #:icon icon #:enabled? (and-open (action-enabled? a)))))
  (define asking? (signal #f))
  (define all
    (list
     (action 'new "&New Record" #:icon 'add #:keys '((meta #\n)) #:enabled? (and-open browse?) #:run (lambda () (new-record! b (signal-peek (book-table b)))))
     (action 'delete "&Delete Record" #:icon 'delete #:enabled? (and-open chosen?) #:run (lambda () (delete-record! b (signal-peek (book-record b)))))
     (action 'find "&Find…" #:icon 'search #:keys '((meta #\f)) #:enabled? open? #:run (lambda () (begin-find! b)))
     (action 'all "Show &All" #:icon 'apps-list #:enabled? (and-open (computed (lambda () (if (finding? b) #t (off-because "All records are shown"))))) #:run (lambda () (show-all! b)))
     (moving work-undo-action 'arrow-undo)
     (moving work-redo-action 'arrow-redo)
     (action 'paste-rows "Take In &Copied Rows" #:icon 'clipboard-paste #:enabled? open?
             #:run (lambda () (request-clipboard-text (lambda (t) (if t (take-in-rows! b "Copied rows" t) (say! b "No text was copied."))))))
     (action 'rows "Take In &Rows from a File…" #:icon 'arrow-download #:enabled? open?
             #:run (lambda ()
                     (choose-file (window) 'open #:filters '(("Rows" ("csv" "tsv" "txt")))
                                  (lambda (paths)
                                    (when paths
                                      (define-values (_folder name _dir?) (split-path (first paths)))
                                      (define t (with-handlers ([exn:fail? (lambda (e) (say! b (exn-message e)) #f)]) (file->string (first paths))))
                                      (when t (take-in-rows! b (path->string (path-replace-extension name #"")) t)))))))
     (action 'sample-rows "Take In &Sample Rows" #:enabled? open? #:run (lambda () (take-in-rows! b "Sample rows" sample-rows)))
     (action 'copy "&Bring In a Copy of This File…" #:icon 'arrow-sync #:enabled? open?
             #:run (lambda ()
                     (choose-file (window) 'open #:filters '(("Fieldbooks" ("json")))
                                  (lambda (paths)
                                    (when paths
                                      (define-values (_folder name _dir?) (split-path (first paths)))
                                      (define s (with-handlers ([exn:fail? (lambda (e) (say! b (exn-message e)) #f)]) (read-fieldbook (first paths))))
                                      (when s (bring-in-copy! b s (path->string name))))))))
     (action 'without-history "Save a Copy Without &History…" #:enabled? open?
             #:run (lambda ()
                     (choose-file (window) 'save #:name "Workshop, without history.json" #:filters '(("Fieldbooks" ("json")))
                                  (lambda (paths)
                                    (when paths
                                      (define wrong (with-handlers ([exn:fail:filesystem? exn-message]) (write-fieldbook! (without-history (signal-peek (book-state b))) (first paths)) #f))
                                      (say! b (or wrong "The copy holds the tables as they are now, and nothing of what was there before.")))))))
     (action 'ask "&Ask the Assistant" #:icon 'chat #:enabled? (signal-map (lambda (p a) (cond [(not (eq? p #t)) p] [a (off-because "The assistant is reading the file")] [else #t])) open? asking?)
             #:run (lambda () (ask-assistant! b window asking?)))))
  (for/hash ([a (in-list all)]) (values (action-id a) a)))

;; The assistant is another program. It comes in by a door that is there for it alone, and only while it works.
(define (ask-assistant! b window asking?)
  (define before (length (signal-peek (book-proposed b))))
  (define folder (make-temporary-directory "fieldbook-~a"))
  (define door
    (open-door (filter values (list (window))) #:name door-name #:directory folder #:without left-out
               #:operations (list (door-operation read-tables-tool (lambda (_input _caller) (hasheq 'tables (tables->jsexpr (now b)) 'commands (for-assistants (book-commands b)))))
                                  (door-operation suggest-changes-tool (lambda (input _caller) (or (propose! b (runs->proposal (hash-ref input 'title) (hash-ref input 'why) "The assistant" (hash-ref input 'changes))) "The person will be asked."))))))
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

(define (book-view b as)
  (define (a id) (hash-ref as id))
  (define past? (signal-map pair? (book-then b)))
  (define news (book-news b))
  (column #:align 'stretch
    (toolbar #:name "Records" (a 'new) (a 'delete) menu-separator (a 'find) (a 'all) menu-separator (a 'undo) (a 'redo) menu-separator (a 'rows) (a 'ask))
    (column #:padding 8 #:gap 6 #:align 'stretch #:visible? (signal-map (lambda (n t m) (or (string? n) (pair? t) (eq? m 'find))) news (book-then b) (book-mode b))
      (info-bar (signal-map (lambda (n) (or n "")) news) #:visible? (signal-map string? news) #:on-dismiss (lambda () (say! b #f)))
      (info-bar "Fill in what to look for, in as many boxes as you like. Also: = for empty, * for anything, <5, >5, 2..5"
                #:visible? (signal-map (lambda (m) (eq? m 'find)) (book-mode b)) #:action (action 'found "Find" #:run (lambda () (leave-mode! b))) #:on-dismiss (lambda () (show-all! b)))
      (column #:align 'stretch #:visible? past?
        (info-bar #:kind 'caution (signal-map (lambda (t) (if t (format "The whole file as it was on ~a, after ~a: ~a. Nothing here can be changed." (clock-text (moment-time (car t))) (moment-author (car t)) (moment-label (car t))) "")) (book-then b))
                  #:action (action 'now "Back to Now" #:run (lambda () (back-to-now! b))))))
    (row #:grow 1 #:align 'stretch
      (signal-view (book-then b) #:grow 1 #:align-self 'stretch
        (lambda (t) (workspace (if t (cdr t) b) b)))
      (column #:align 'stretch #:commands (book-commands b) (side-panel b (a 'ask))))
    (toolbar #:name "Status" #:style-class 'status (text (format "~a is at work" (book-author b))) (row #:width 24) (hint-line #:grow 1))))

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
  (define file
    (document (book-state b) #:new sample-fieldbook #:read read-fieldbook #:write write-fieldbook! #:same? (lambda (x y) (equal? (work-value x) (work-value y)))
              #:show! (lambda (w) (show-work! b w))
              #:file-name "Workshop.json" #:filters '(("Fieldbooks" ("json")))
              #:on-saved (lambda (_) (signal-update! (book-state b) work-pause))))
  (define w #f)
  (define as (book-actions b (lambda () w)))
  (define (a id) (hash-ref as id))
  (set! w (open-document-window file (book-view b as) #:width 1360 #:height 860))
  (set-menu-bar! (menu-bar (bar-menu "&File" (document-menu file) menu-separator (a 'without-history)) (bar-menu "&Edit" (a 'undo) (a 'redo) menu-separator (edit-menu #:commands '(cut copy paste select-all)))
                           (bar-menu "&Record" (a 'new) (a 'delete) menu-separator (a 'find) (a 'all))
                           (bar-menu "&Bring In" (a 'rows) (a 'paste-rows) (a 'sample-rows) menu-separator (a 'copy) menu-separator (a 'ask))))
  (when path (document-open! file path))
  (values b w))

(module+ main
  (require racket/cmdline)
  (define who (first people))
  (define path (command-line #:program "fieldbook" #:once-each [("--as") name "Who is at work" (set! who name)] #:args ([file #f]) file))
  (set-app-name! "Fieldbook")
  (call-now (lambda () (open-fieldbook (sample-fieldbook) #:as who #:file path) (void)))
  (wait-for-windows))
