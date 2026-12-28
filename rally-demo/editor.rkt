#lang racket/base
;; A small text editor built on Rally alone (rally #125): the text view, the dock, actions and a menu bar put together
;; as an application would. It is an example to read, what rally-tools/editor-bench.rkt times, and what
;; rally-tests/rally-demo-editor-test.rkt drives.
;;
;;   racket rally-demo/editor.rkt [file ...]
;;
;; The state is a few signals and the views read them. A document's text is one signal, so its two views (Split) edit
;; one text; its folds are another, moved with every edit. What the editor knows of the text, headings, comments,
;; strings, matches of the search, are sources of decorations asked about the lines in view. A text that begins with a
;; #lang line is coloured by that language's own lexer (rally-racket-draw, loaded when one is first shown). Each text is a document
;; (windows/documents.rkt): closing its last tab or the window asks about what is not saved, and a copy of that is kept, which is
;; offered at the next start when the program ended without asking. The window opens where it was closed last, and Find is a
;; small window that stays in front of it.
(require racket/contract/base racket/file racket/lazy-require racket/list racket/string
         (only-in "../rally/main.rkt" action action-id action? default-text-keymap dock-close-edit-pane dock-close-edit? column keep-settings! dock dock-apply dock-find dock-first-group dock-insert dock-layout dock-panes dock-tab dock-tabs edit-menu row dock-select-edit-pane dock-select-edit? setting signal signal-map signal-peek signal-set! signal-update! signal? dock-split-edit text text-field text? toolbar with-transaction) "../rally/editor.rkt" "../rally/element.rkt" (except-in "../rally/private/mechanisms/menu-bar.rkt" menu-label-text shortcut-matches?) "../rally/private/windows/documents.rkt")
(provide
 (contract-out
  [make-editor (->* () (#:show-find (-> any) #:choose-path (-> (-> (or/c #f path-string?) any) any) #:keep (or/c #f string?)) editor?)]
  [editor? (-> any/c boolean?)]
  [editor-view (-> editor? element?)]
  [make-find-view (->* (editor?) (#:on-close (-> any)) element?)]
  [editor-menu-bar (-> editor? menu-bar*?)]
  [editor-action (-> editor? symbol? action?)]
  [editor-open! (->* (editor?) (#:text string? #:path (or/c #f path-string?) #:recover (or/c #f recovery?)) any)]
  [editor-leave! (-> editor? (-> any) any)]
  [editor-check! (-> editor? any)]
  [editor-decorate! (-> editor? (listof decoration?) any)]
  [editor-text-view (-> editor? (or/c #f text-view?))]
  [editor-text-views (-> editor? (listof text-view?))]
  [editor-query (-> editor? signal?)]
  [editor-status (-> editor? signal?)]))

;; state, marks: signals of the text's state and of the decorations that belong to places in the text and move with them, the
;; folds. file: the document of that state. colors: the source of decorations that colours the text
(struct doc (id state marks file colors))
;; docs: id -> doc. layout: the dock's, whose panes are (cons doc-id n), n telling the views of one document apart.
;; zoom: a factor of the font's size. show-find: shows make-find-view somewhere. choose-path: asks which file to open.
;; keep: the application that copies of unsaved texts are kept for, or #f. views: pane -> its text view. active: the pane that had the focus last, or was chosen since.
(struct editor (docs layout views active query status zoom next show-find choose-path keep [view #:auto #:mutable] [actions #:auto #:mutable]))

(define (make-editor #:show-find [show-find void] #:choose-path [choose-path (lambda (done) (done #f))] #:keep [keep #f])
  (define e (editor (make-hasheqv) (signal (dock-layout (dock-tabs '()))) (make-hash) (signal #f) (signal "") (signal "") (signal 1) (box 0) show-find choose-path keep))
  (set-editor-actions! e (make-actions e))
  (define (a id) (editor-action e id))
  (set-editor-view! e
    (column #:grow 1
            (toolbar #:name "Editor"
                     (a 'open) (a 'save) menu-separator (a 'split) (a 'fold) (a 'unfold) menu-separator (a 'find))
            (dock #:layout (editor-layout e) #:grow 1
                  #:tab (lambda (pane) (dock-tab (title-of (doc-of e pane))))
                  #:pane (lambda (pane) (pane-view e pane))
                  #:on-edit (lambda (edit)
                              (define (go!) (signal-update! (editor-layout e) (lambda (l) (dock-apply l edit))))
                              (define closing (and (dock-close-edit? edit) (dock-close-edit-pane edit)))
                              (cond [(not closing) (go!)]
                                    [(last-view? e closing) (document-leave! (doc-file (doc-of e closing)) (lambda () (go!) (forget-closed! e)))]
                                    [else (go!) (forget-closed! e)])
                              (when (dock-select-edit? edit) (signal-set! (editor-active e) (dock-select-edit-pane edit))))
                  #:on-focus-pane (lambda (pane) (signal-set! (editor-active e) pane)))
            (toolbar #:name "Status" #:style-class 'status (text (editor-status e)))))
  e)

;; What to find, for a window of its own: Return and the button go to the next match, Escape closes it.
(define (make-find-view e #:on-close [on-close void])
  (define next (editor-action e 'find-next))
  (row #:padding 12 #:gap 8 #:grow 1 #:align 'center
       #:keys (hash 'escape on-close)
       (text-field (editor-query e) #:name "Find" #:placeholder "Find" #:grow 1
                   #:on-change (lambda (s) (signal-set! (editor-query e) s))
                   #:on-enter (lambda (s) (next)))
       (toolbar #:name "Next" next)))

(define (doc-of e pane) (hash-ref (editor-docs e) (car pane)))
(define (title-of d)
  (signal-map (lambda (title unsaved?) (if unsaved? (string-append title " \u2022") title))
              (document-title (doc-file d)) (document-unsaved (doc-file d))))

;; ---- documents and their views ------------------------------------------------------------------------

(define (editor-open! e #:text [text ""] #:path [path #f] #:recover [recovered #f])
  (define id (unbox (editor-next e)))
  (define state (signal (text-document text)))
  (define marks (signal empty-decoration-set))
  (define file
    (document state #:new (lambda () "") #:read file->string #:write write-text! #:same? same-text?
              #:show! (lambda (s) (signal-set! state (text-document s)) (signal-set! marks empty-decoration-set))
              #:file-name "Untitled.txt" #:recovery (editor-keep e)))
  (when (cond [recovered (document-recover! file recovered)] [path (document-open! file path)] [else #t])
    (set-box! (editor-next e) (add1 id))
    (hash-set! (editor-docs e) id (doc id state marks file (syntax-source)))
    (show-pane! e (cons id 0))))
(define (same-text? a b) (eq? (editor-state-text a) (editor-state-text b)))
(define (write-text! state path) (write-file! path (lambda (out) (write-string (editor-state-string state) out))))
;; Tells the person which of the open files another program changed.
(define (editor-check! e) (for ([d (in-hash-values (editor-docs e))]) (document-check! (doc-file d))))
;; Goes on to next once every text's changes are saved or given up.
(define (editor-leave! e next)
  (define files (map doc-file (hash-values (editor-docs e))))
  (leave-documents! files (lambda () (for-each document-close! files) (next))))
(define (show-pane! e pane)
  (define l (signal-peek (editor-layout e)))
  (signal-set! (editor-layout e) (dock-insert l pane (or (dock-first-group l 'center) '(center))))
  (signal-set! (editor-active e) pane))

(define (pane-view e pane)
  (define d (doc-of e pane))
  (define view
    (text-view (doc-state d) #:grow 1 #:name "Text" #:gutter '((numbers . 4))
               #:completions word-completions     ; the words of the text itself, in a list at the caret
               ;; more carets, as other code editors have them; the view binds the rest of its keys itself
               #:keymap (hash-set* (default-text-keymap) '(meta #\d) 'select-next-match '(meta shift #\l) 'select-all-matches)
               #:font (signal-map (lambda (z) (text-style #:size z)) (editor-zoom e)) #:on-zoom (lambda (by) (zoom-by! e by))
               #:decorations (signal-map (lambda (marks query) (list marks (doc-colors d) (search-source (text-search query)) (line-number-source)))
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
  (define line (rope-offset->line t to))
  (string-append (format "Line ~a, column ~a" line (add1 (- to (rope-line->offset t line))))
                 (if (= from to) "" (format ", ~a selected" (- to from)))))

(define (open-panes e) (dock-panes (signal-peek (editor-layout e))))
(define (last-view? e pane) (= 1 (count (lambda (p) (eqv? (car p) (car pane))) (open-panes e))))
(define (forget-closed! e)
  (define panes (open-panes e))
  (for ([p (in-list (hash-keys (editor-views e)))] #:unless (member p panes)) (hash-remove! (editor-views e) p))
  (for ([id (in-list (hash-keys (editor-docs e)))] #:unless (assv id panes))
    (document-close! (doc-file (hash-ref (editor-docs e) id)))
    (hash-remove! (editor-docs e) id)))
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

;; A module of Racket's is read by its language's lexer, any other text by the rules below. Each document has a source of its
;; own, since the lexer's remembers the text it read. A program that has no syntax-color-lib shows no modules.
(lazy-require ["../rally-racket-draw/lang.rkt" (lang-source token-style)])
(define (syntax-source)
  (define by-lexer #f)
  (lambda (t from to)
    (cond [(module-text? t)
           (unless by-lexer (set! by-lexer (lang-source #:style module-style)))
           (by-lexer t from to)]
          [else (rule-source t from to)])))
;; whether the text's first line that is not empty or a comment is a #lang line
(define (module-text? t)
  (regexp-match? #px"^(?:\\s+|;[^\n]*\n)*#(?:lang |!)" (rope-ref-string t 0 (min 2000 (rope-length t)))))
(define definers '("define" "lambda" "\u3bb" "let" "let*" "letrec" "if" "cond" "case" "when" "unless" "for" "match" "require" "provide" "struct" "module"))
(define (module-style type name) (if (and (eq? type 'symbol) (member name definers)) 'keyword (token-style type name)))

;; Headings, comments, strings and links, a line at a time.
(define rules
  '((#px"^#{1,6} .*" . heading) (#px";.*$" . comment) (#px"\"[^\"\n]*\"" . string) (#px"https?://[^ )>]+" . link)
    (#px"\\((define|lambda|let|if|cond|for|require|provide|struct)\\b" . keyword) (#px"\\*\\*[^*\n]+\\*\\*" . strong) (#px"`[^`\n]+`" . code)))
(define longest 4000)   ; of a line's start, so that a line of megabytes costs no more than another
(define (rule-source t from to)
  (for*/list ([line (in-list (rope-lines-in t from to))]
              [start (in-value (vector-ref line 1))]
              #:when (<= from (+ start longest))
              [s (in-value (rope-ref-string t start (min (vector-ref line 2) (+ start longest))))]
              [rule (in-list rules)]
              [m (in-list (regexp-match-positions* (car rule) s))])
    (style-range (+ start (car m)) (+ start (cdr m)) (cdr rule))))

;; ---- actions ----------------------------------------------------------------------------------------

(define (zoom-by! e by) (signal-update! (editor-zoom e) (lambda (z) (max 1/2 (min 4 (* z by))))))
(define (make-actions e)
  (define (zoom-by f) (lambda () (zoom-by! e f)))
  (define any-open? (signal-map (lambda (l) (pair? (dock-panes l))) (editor-layout e)))
  ;; run: called with the active view and its document
  (define (on-view id title keys run)
    (action id title #:keys keys #:enabled? any-open?
            #:run (lambda () (define v (editor-text-view e)) (when v (run v (doc-of e (active-pane e)))))))
  (define actions
    (list
     (action 'new "&New" #:keys '((meta #\n)) #:run (lambda () (editor-open! e)))
     (action 'open "&Open\u2026" #:keys '((meta #\o))
             #:run (lambda () ((editor-choose-path e) (lambda (p) (when p (editor-open! e #:path p))))))
     (on-view 'save "&Save" '((meta #\s)) (lambda (v d) (document-save! (doc-file d))))
     (on-view 'save-as "Save &As\u2026" '((meta shift #\s)) (lambda (v d) (document-save-as! (doc-file d))))
     (action 'find "&Find\u2026" #:keys '((meta #\f)) #:run (editor-show-find e))
     (on-view 'find-next "Find &Next" '((meta #\g))
              (lambda (v d)
                (define-values (_a caret) (text-view-selection v))
                (define m (search-next (text-search (signal-peek (editor-query e))) (editor-state-text (signal-peek (doc-state d))) caret))
                (when m (text-view-select! v (car m) (cdr m)))))
     (on-view 'split "Spl&it" '((meta #\\))
              (lambda (v d)
                (define l (signal-peek (editor-layout e)))
                (define used (for/list ([p (in-list (dock-panes l))] #:when (eqv? (car p) (doc-id d))) (cdr p)))
                (define pane (cons (doc-id d) (add1 (apply max used))))
                (define path (dock-find l (active-pane e)))
                (signal-set! (editor-layout e) (dock-apply (dock-insert l pane path) (dock-split-edit pane path 'end)))
                (signal-set! (editor-active e) pane)))
     (on-view 'fold "&Fold" '((meta alt #\f))
              (lambda (v d)
                (define-values (a b) (text-view-selection v))
                (define from (min a b)) (define to (max a b))
                (when (< from to)
                  (editor-decorate! e (list (replace-range from to " \u2026 " #:style 'dim)))
                  (text-view-select! v from from))))
     (action 'zoom-in "Zoom &In" #:keys '((meta #\=)) #:run (zoom-by 5/4))
     (action 'zoom-out "Zoom &Out" #:keys '((meta #\-)) #:run (zoom-by 4/5))
     (action 'actual-size "&Actual Size" #:keys '((meta #\0)) #:run (lambda () (signal-set! (editor-zoom e) 1)))
     (on-view 'unfold "Unfold All" '((meta alt #\u)) (lambda (v d) (signal-set! (doc-marks d) empty-decoration-set)))))
  (for/hasheq ([a (in-list actions)]) (values (action-id a) a)))
(define (editor-action e id) (hash-ref (editor-actions e) id))
(define (editor-menu-bar e)
  (define (a id) (editor-action e id))
  (menu-bar (bar-menu "&File" (a 'new) (a 'open) menu-separator (a 'save) (a 'save-as))
            (bar-menu "&Edit" (edit-menu #:run (lambda (command) (define v (editor-text-view e)) (when v (text-view-run! v command)))) menu-separator (a 'find) (a 'find-next))
            (bar-menu "&View" (a 'split) menu-separator (a 'fold) (a 'unfold) menu-separator (a 'zoom-in) (a 'zoom-out) (a 'actual-size))))

(module+ main
  (require racket/cmdline "../rally/private/windows/window.rkt" (only-in "../rally/element.rkt" element-children))
  (define paths (command-line #:program "editor" #:args files files))
  (define name "Rally Editor")
  (define window #f)
  (define find-window #f)
  (define (show-find)
    (cond
      [(and find-window (not (window-closed? find-window))) (window-to-front! find-window)]
      [else
       (define view (make-find-view e #:on-close (lambda () (window-close! find-window))))
       (set! find-window (open-window view #:title "Find" #:width 340 #:height 56 #:min-width 240 #:min-height 56 #:owner window
                                      #:menu-bar? #f))
       (focus! (car (element-children view)))]))
  ;; where the window was closed last
  (define place (setting 'window #f))
  (keep-settings! name)
  (define e (make-editor #:show-find show-find #:keep name
                         #:choose-path (lambda (done) (choose-file window 'open (lambda (ps) (done (and ps (car ps))))))))
  (when (null? paths)
    (void
     (editor-open! e #:text (string-join '("# Rally's demo editor" "" "Type here. **Split** shows this text twice; **Fold** hides what is selected."
                                           "" "(define (greet name)" "  (string-append \"Hello, \" name))   ; a comment" "") "\n"))))
  (set-app-name! name)
  (define (open)
    (set! window (open-window (editor-view e) #:title name #:width 900 #:height 640 #:min-width 420 #:min-height 260
                              #:placement (datum->placement (signal-peek place))
                              #:can-close? (lambda (close!) (editor-leave! e close!))
                              #:on-close (lambda () (signal-set! place (placement->datum (window-placement window))))
                              #:on-activate (lambda (on?) (when on? (editor-check! e)))))
    (for ([p (in-list paths)]) (editor-open! e #:path p))
    (set-menu-bar! (editor-menu-bar e))
    (window-run-frame! window)
    (define v (editor-text-view e))
    (when v (focus! v)))
  (void (call-now open))
  (offer-recovery! name (lambda (r) (editor-open! e #:recover r)))
  (wait-for-windows))
