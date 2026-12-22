#lang racket/base
;; A small text editor built on Rally alone (rally #125): the text view, the dock, actions and a menu bar put together
;; as an application would. It is an example to read, what tools/editor-bench.rkt times, and what
;; tests/rally-demo-editor-test.rkt drives.
;;
;;   racket demo/editor.rkt [file ...]
;;
;; The state is a few signals and the views read them. A document's text is one signal, so its two views (Split) edit
;; one text; its folds are another, moved with every edit. What the editor knows of the text, headings, comments,
;; strings, matches of the search, are sources of decorations asked about the lines in view. A tab with unsaved text
;; does not close; closing the window does not ask.
(require racket/contract/base racket/file racket/list racket/path racket/string
         "../action.rkt" "../dock-layout.rkt" "../element.rkt" "../layout.rkt" "../menu-bar.rkt" "../root.rkt" "../signal.rkt"
         "../text-decoration.rkt" (except-in "../text-lib.rkt" text?)
         "../controls/simple.rkt" "../controls/toolbar.rkt" "../elements/dock.rkt" "../elements/text-field.rkt" "../elements/text-view.rkt")
(provide
 (contract-out
  [make-editor (->* () (#:choose-path (-> (or/c 'open 'save) string? (-> (or/c #f path-string?) any) any)) editor?)]
  [editor? (-> any/c boolean?)]
  [editor-view (-> editor? element?)]
  [editor-menu-bar (-> editor? menu-bar*?)]
  [editor-action (-> editor? symbol? action?)]
  [editor-open! (->* (editor?) (#:text string? #:path (or/c #f path-string?)) any)]
  [editor-decorate! (-> editor? (listof decoration?) any)]
  [editor-text-view (-> editor? (or/c #f text-view?))]
  [editor-text-views (-> editor? (listof text-view?))]
  [editor-query (-> editor? signal?)]
  [editor-status (-> editor? signal?)]))

;; path, state, saved, marks: signals of the file's path or #f, the document, the text last saved, and the decorations
;; that belong to places in the text and move with them, the folds
(struct doc (id path state saved marks))
;; docs: id -> doc. layout: the dock's, whose panes are (cons doc-id n), n telling the views of one document apart.
;; views: pane -> its text view. active: the pane that had the focus last, or was chosen since.
(struct editor (docs layout views active query status next choose-path [view #:auto #:mutable] [actions #:auto #:mutable]))

(define (make-editor #:choose-path [choose-path (lambda (mode name done) (done #f))])
  (define e (editor (make-hasheqv) (signal (dock-layout (dock-tabs '()))) (make-hash) (signal #f) (signal "") (signal "") (box 0) choose-path))
  (set-editor-actions! e (make-actions e))
  (define (a id) (editor-action e id))
  (set-editor-view! e
    (column #:grow 1
            (toolbar #:name "Editor"
                     (a 'open) (a 'save) menu-separator (a 'split) (a 'fold) (a 'unfold) menu-separator
                     (text-field (editor-query e) #:name "Find" #:placeholder "Find" #:width 180
                                 #:on-change (lambda (s) (signal-set! (editor-query e) s))
                                 #:on-enter (lambda (s) ((a 'find-next)))))
            (dock #:layout (editor-layout e) #:grow 1
                  #:tab (lambda (pane) (dock-tab (title-of (doc-of e pane))))
                  #:pane (lambda (pane) (pane-view e pane))
                  #:on-edit (lambda (edit)
                              (cond [(and (close-edit? edit) (unsaved-last-view? e (close-edit-pane edit)))
                                     (signal-set! (editor-status e) "Not closed: this text is not saved.")]
                                    [else (signal-update! (editor-layout e) (lambda (l) (dock-apply l edit)))])
                              (when (close-edit? edit) (forget-closed! e))
                              (when (select-edit? edit) (signal-set! (editor-active e) (select-edit-pane edit))))
                  #:on-focus-pane (lambda (pane) (signal-set! (editor-active e) pane)))
            (toolbar #:name "Status" #:style-class 'status (text (editor-status e)))))
  e)

(define (doc-of e pane) (hash-ref (editor-docs e) (car pane)))
(define (title-of d)
  (signal-map (lambda (path state saved)
                (string-append (if path (path->string (file-name-from-path path)) "Untitled")
                               (if (eq? (editor-state-text state) saved) "" " \u2022")))
              (doc-path d) (doc-state d) (doc-saved d)))

;; ---- documents and their views ------------------------------------------------------------------------

(define (editor-open! e #:text [text ""] #:path [path #f])
  (define id (unbox (editor-next e))) (set-box! (editor-next e) (add1 id))
  (define state (text-document text))
  (hash-set! (editor-docs e) id
             (doc id (signal (and path (simple-form-path path))) (signal state) (signal (editor-state-text state)) (signal empty-decoration-set)))
  (show-pane! e (cons id 0)))
(define (show-pane! e pane)
  (define l (signal-peek (editor-layout e)))
  (signal-set! (editor-layout e) (dock-insert l pane (or (dock-first-group l 'center) '(center))))
  (signal-set! (editor-active e) pane))

(define (pane-view e pane)
  (define d (doc-of e pane))
  (define view
    (text-view (doc-state d) #:grow 1 #:name "Text" #:gutter '((numbers . 4))
               #:decorations (signal-map (lambda (marks query) (list marks syntax-source (matches-source query) (line-number-source)))
                                         (doc-marks d) (editor-query e))
               #:on-change (lambda (state tr)
                             (with-transaction
                               (signal-set! (doc-state d) state)
                               (signal-update! (doc-marks d) (lambda (s) (decoration-set-map s (transaction-changes tr))))))
               #:on-selection (lambda (from to)
                                (signal-set! (editor-status e) (place-text (editor-state-text (signal-peek (doc-state d))) from to)))))
  (hash-set! (editor-views e) pane view)
  view)
(define (place-text t from to)
  (define line (text-offset->line t to))
  (string-append (format "Line ~a, column ~a" line (add1 (- to (text-line->offset t line))))
                 (if (= from to) "" (format ", ~a selected" (- to from)))))

(define (open-panes e) (dock-panes (signal-peek (editor-layout e))))
(define (unsaved-last-view? e pane)
  (define d (doc-of e pane))
  (and (not (eq? (editor-state-text (signal-peek (doc-state d))) (signal-peek (doc-saved d))))
       (= 1 (count (lambda (p) (eqv? (car p) (car pane))) (open-panes e)))))
(define (forget-closed! e)
  (define panes (open-panes e))
  (for ([p (in-list (hash-keys (editor-views e)))] #:unless (member p panes)) (hash-remove! (editor-views e) p))
  (for ([id (in-list (hash-keys (editor-docs e)))] #:unless (assv id panes)) (hash-remove! (editor-docs e) id)))
(define (active-pane e)
  (define pane (signal-peek (editor-active e)))
  (define panes (open-panes e))
  (cond [(member pane panes) pane] [(pair? panes) (car panes)] [else #f]))
(define (editor-text-view e) (hash-ref (editor-views e) (active-pane e) #f))
(define (editor-text-views e) (filter values (for/list ([p (in-list (open-panes e))]) (hash-ref (editor-views e) p #f))))

;; Adds decorations to the active text, in every view of it.
(define (editor-decorate! e ds)
  (define pane (active-pane e))
  (when pane (signal-update! (doc-marks (doc-of e pane)) (lambda (s) (apply decoration-set-add s ds)))))

;; ---- what it knows of a text ----------------------------------------------------------------------------

;; Headings, comments, strings and links, a line at a time.
(define rules
  '((#px"^#{1,6} .*" . heading) (#px";.*$" . comment) (#px"\"[^\"\n]*\"" . string) (#px"https?://[^ )>]+" . link)
    (#px"\\((define|lambda|let|if|cond|for|require|provide|struct)\\b" . keyword) (#px"\\*\\*[^*\n]+\\*\\*" . strong) (#px"`[^`\n]+`" . code)))
(define longest 4000)   ; of a line's start, so that a line of megabytes costs no more than another
(define (syntax-source t from to)
  (for*/list ([line (in-range (text-offset->line t from) (add1 (text-offset->line t to)))]
              [start (in-value (text-line->offset t line))]
              #:when (<= from (+ start longest))
              [s (in-value (text-ref-string t start (min (text-line-end t line) (+ start longest))))]
              [rule (in-list rules)]
              [m (in-list (regexp-match-positions* (car rule) s))])
    (style-range (+ start (car m)) (+ start (cdr m)) (cdr rule))))

(define ((matches-source query) t from to)
  (cond
    [(string=? query "") '()]
    [else
     (define n (string-length query))
     (define start (max 0 (- from n)))
     (for/list ([m (in-list (regexp-match-positions* (regexp-quote query #f) (text-ref-string t start (min (text-length t) (+ to n)))))])
       (style-range (+ start (car m)) (+ start (cdr m)) 'match #:priority 1))]))

;; The next match after pos, going on from the start: (cons from to), or #f. Reads the text in stretches.
(define (find-next t query pos)
  (define n (string-length query)) (define len (text-length t)) (define stretch 100000)
  (define rx (regexp-quote query #f))
  (define (look from to)
    (and (< from to)
         (let ([m (regexp-match-positions rx (text-ref-string t from (min len (+ from stretch n))))])
           (if m (cons (+ from (caar m)) (+ from (cdar m))) (look (+ from stretch) to)))))
  (and (> n 0) (or (look pos len) (look 0 pos))))

;; ---- actions ----------------------------------------------------------------------------------------

(define (make-actions e)
  (define any-open? (signal-map (lambda (l) (pair? (dock-panes l))) (editor-layout e)))
  ;; run: called with the active view and its document
  (define (on-view id title keys run #:edit [edit #f])
    (action id title #:keys keys #:enabled? any-open? #:edit edit
            #:run (lambda () (define v (editor-text-view e)) (when v (run v (doc-of e (active-pane e)))))))
  (define (command id title keys) (on-view id title keys (lambda (v d) (text-view-run! v id)) #:edit id))
  (define (save-as d)
    ((editor-choose-path e) 'save "Untitled.txt" (lambda (path) (when path (signal-set! (doc-path d) (simple-form-path path)) (write! d)))))
  (define (write! d)
    (define state (signal-peek (doc-state d)))
    (call-with-atomic-output-file (signal-peek (doc-path d)) (lambda (out _) (write-string (editor-state-string state) out)))
    (signal-set! (doc-saved d) (editor-state-text state)))
  (define actions
    (list
     (action 'new "&New" #:keys '((meta #\n)) #:run (lambda () (editor-open! e)))
     (action 'open "&Open\u2026" #:keys '((meta #\o))
             #:run (lambda () ((editor-choose-path e) 'open "" (lambda (p) (when p (editor-open! e #:path p #:text (file->string p)))))))
     (on-view 'save "&Save" '((meta #\s)) (lambda (v d) (if (signal-peek (doc-path d)) (write! d) (save-as d))))
     (on-view 'save-as "Save &As\u2026" '((meta shift #\s)) (lambda (v d) (save-as d)))
     (command 'undo "&Undo" '((meta #\z))) (command 'redo "&Redo" '((meta shift #\z)))
     (command 'cut "Cu&t" '((meta #\x))) (command 'copy "&Copy" '((meta #\c))) (command 'paste "&Paste" '((meta #\v)))
     (command 'select-all "Select &All" '((meta #\a)))
     (on-view 'find-next "Find &Next" '((meta #\g))
              (lambda (v d)
                (define-values (_a caret) (text-view-selection v))
                (define m (find-next (editor-state-text (signal-peek (doc-state d))) (signal-peek (editor-query e)) caret))
                (when m (text-view-select! v (car m) (cdr m)))))
     (on-view 'split "Spl&it" '((meta #\\))
              (lambda (v d)
                (define l (signal-peek (editor-layout e)))
                (define used (for/list ([p (in-list (dock-panes l))] #:when (eqv? (car p) (doc-id d))) (cdr p)))
                (define pane (cons (doc-id d) (add1 (apply max used))))
                (define path (dock-find l (active-pane e)))
                (signal-set! (editor-layout e) (dock-apply (dock-insert l pane path) (split-edit pane path 'end)))
                (signal-set! (editor-active e) pane)))
     (on-view 'fold "&Fold" '((meta alt #\f))
              (lambda (v d)
                (define-values (a b) (text-view-selection v))
                (define from (min a b)) (define to (max a b))
                (when (< from to)
                  (editor-decorate! e (list (replace-range from to " \u2026 " #:style 'dim)))
                  (text-view-select! v from from))))
     (on-view 'unfold "Unfold All" '((meta alt #\u)) (lambda (v d) (signal-set! (doc-marks d) empty-decoration-set)))))
  (for/hasheq ([a (in-list actions)]) (values (action-id a) a)))
(define (editor-action e id) (hash-ref (editor-actions e) id))
(define (editor-menu-bar e)
  (define (a id) (editor-action e id))
  (menu-bar (bar-menu "&File" (a 'new) (a 'open) menu-separator (a 'save) (a 'save-as))
            (bar-menu "&Edit" (a 'undo) (a 'redo) menu-separator (a 'cut) (a 'copy) (a 'paste) (a 'select-all) menu-separator (a 'find-next))
            (bar-menu "&View" (a 'split) menu-separator (a 'fold) (a 'unfold))))

(module+ main
  (require racket/cmdline "../host/window.rkt" "../theme/default.rkt")
  (define paths (command-line #:program "editor" #:args files files))
  (define window #f)
  (define e (make-editor #:choose-path (lambda (mode name done)
                                         (choose-file window mode (lambda (ps) (done (and (pair? ps) (car ps))))
                                                      #:name (and (eq? mode 'save) name)))))
  (for ([p (in-list paths)]) (editor-open! e #:path p #:text (if (file-exists? p) (file->string p) "")))
  (when (null? paths)
    (editor-open! e #:text (string-join '("# Rally's demo editor" "" "Type here. **Split** shows this text twice; **Fold** hides what is selected."
                                          "" "(define (greet name)" "  (string-append \"Hello, \" name))   ; a comment" "") "\n")))
  (set-app-name! "Rally Editor")
  (define (theme mode) (if (eq? mode 'dark) dark-theme light-theme))
  (set! window (open-window (editor-view e) #:title "Rally Editor" #:width 900 #:height 640
                            #:theme (theme (system-appearance)) #:follow-appearance theme))
  (set-menu-bar! (editor-menu-bar e))
  (window-run-frame! window)
  (define v (editor-text-view e))
  (when v (root-focus! (window-root window) v))
  (wait-for-windows))
