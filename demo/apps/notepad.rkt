#lang racket/base
;; A plain text editor in one window: files, find and replace, word wrap, zoom, a status bar and the usual menus.
;; An example of a whole application, to read from the top.
;;
;;   racket demo/apps/notepad.rkt [file]
;;
;; The state is a handful of signals, made in open-notepad. What can be worked out from them, such as the title and
;; whether there is something to save, is computed, never stored. The views show signals, and the actions change them.
(require racket/contract/base racket/date racket/file racket/list racket/math racket/path racket/string
         "../../action.rkt" (only-in "../../element.rkt" while-attached!) "../../host/window.rkt" "../../layout.rkt" "../../menu-bar.rkt" "../../root.rkt" "../../signal.rkt"
         "../../text-decoration.rkt" (except-in "../../text-lib.rkt" text?) "../../text-style.rkt" "../../theme.rkt"
         "../../controls/simple.rkt" "../../controls/icon-button.rkt" "../../controls/toolbar.rkt"
         "../../elements/text-field.rkt" "../../elements/text-view.rkt" "../../text-view-state.rkt" "../../theme/default.rkt")
(provide (contract-out [open-notepad (->* () ((or/c #f path-string?)) any/c)]))

;; ---- files ------------------------------------------------------------------------------------------

;; Where a text is kept and how: path is #f until it is first saved. The editor's own lines end in a newline alone, so
;; what the file had is remembered and written back.
(struct place (path crlf? bom?) #:transparent)
(define nowhere (place #f #f #f))

;; -> the text and its place. Raises when the file cannot be read or is not UTF-8, which saving would spoil.
(define (read-text path)
  (define s (bytes->string/utf-8 (file->bytes path)))
  (define bom? (string-prefix? s "\uFEFF"))
  (define crlf? (and (regexp-match? #rx"\r\n" s) (not (regexp-match? #rx"(^|[^\r])\n" s))))
  (define text (if bom? (substring s 1) s))
  (values (if crlf? (string-replace text "\r\n" "\n") text)
          (place (simple-form-path path) crlf? bom?)))

;; The whole text or none of it is written, to the file a link leads to, which keeps its permissions.
(define (write-text! s to)
  (define path (normalize-path (place-path to)))
  (define bits (and (file-exists? path) (file-or-directory-permissions path 'bits)))
  (call-with-atomic-output-file path
    (lambda (out _)
      (when (place-bom? to) (write-string "\uFEFF" out))
      (write-string (if (place-crlf? to) (string-replace s "\n" "\r\n") s) out)))
  (file-or-directory-permissions path (or bits #o644)))

;; ---- searching --------------------------------------------------------------------------------------

;; Every match of query in s, as (cons from to), in order.
(define (matches s query case?)
  (if (string=? query "")
      '()
      (regexp-match-positions* (regexp-quote query case?) s)))

;; The match to go to from a selection: the next one after it or the last one before it, round the end of the text.
(define (match-after found to) (or (findf (lambda (m) (>= (car m) to)) found) (and (pair? found) (first found))))
(define (match-before found from) (or (findf (lambda (m) (<= (cdr m) from)) (reverse found)) (and (pair? found) (last found))))

;; Matches as decorations, for a text view, which asks only about the lines in view.
(define ((highlight query case?) t from to)
  (for/list ([m (in-list (matches (text-ref-string t from to) query case?))])
    (style-range (+ from (car m)) (+ from (cdr m)) 'match)))

;; ---- the window -------------------------------------------------------------------------------------

(define zooms '(50 75 90 100 110 125 150 175 200 250 300 400))

;; Opens a window on the file at path, or on an empty text, and returns it.
(define (open-notepad [path #f])
  (define document (signal (text-document)))
  (define saved (signal (editor-state-text (signal-peek document))))   ; the text as the file has it
  (define where (signal nowhere))
  (define selection (signal '(0 . 0)))
  (define wrap? (signal #t))
  (define fixed? (signal #f))
  (define zoom (signal 100))
  (define status? (signal #t))
  (define finding? (signal #f))
  (define query (signal ""))
  (define replacement (signal ""))
  (define case? (signal #f))
  (define found (signal ""))                                           ; what the last search says

  (define unsaved? (signal-map (lambda (d s) (not (changes-empty? (changes-between s (editor-state-text d))))) document saved))
  (define name (signal-map (lambda (w) (if (place-path w) (path->string (file-name-from-path (place-path w))) "Untitled")) where))
  (define title (signal-map (lambda (n unsaved?) (if unsaved? (string-append n " \u2022") n)) name unsaved?))
  (define font
    (signal-map (lambda (percent fixed?)
                  (text-style-font (theme-font light-theme) (text-style #:size (/ percent 100) #:family (and fixed? 'code))))
                zoom fixed?))

  ;; ---- the text
  (define editor
    (text-view document #:name "Text" #:grow 1 #:wrap? wrap? #:font font
               #:decorations (signal-map (lambda (on? q case?) (if on? (highlight q case?) '())) finding? query case?)
               #:on-change (lambda (new _) (signal-set! document new))
               #:on-selection (lambda (from to) (signal-set! selection (cons from to)))))
  (define (edit! command) (lambda () (text-view-run! editor command)))
  (define (insert! s) (text-view-run! editor (lambda (view) (view-replace view s))))
  (define (contents) (editor-state-string (signal-peek document)))
  (define (focus! el) (root-focus! (window-root window) el))
  (define (show-text! s from)
    (define new (text-document s))
    (with-transaction
      (signal-set! document new)
      (signal-set! saved (editor-state-text new))
      (signal-set! where from))
    (text-view-select! editor 0 0)
    (focus! editor))

  ;; ---- files: each step that a person answers takes what to do next
  (define (tell! message e) (ask-choice window message '("OK") void #:detail (exn-message e)))
  (define (open! path)
    (with-handlers ([exn:fail? (lambda (e) (tell! (format "\u201C~a\u201D cannot be opened." (file-name-from-path path)) e))])
      (define-values (s from) (read-text path))
      (show-text! s from)))
  (define (save-to! to next)
    (with-handlers ([exn:fail? (lambda (e) (tell! "The text was not saved." e))])
      (define d (signal-peek document))
      (write-text! (editor-state-string d) to)
      (with-transaction (signal-set! saved (editor-state-text d)) (signal-set! where to))
      (next)))
  (define (save-as! [next void])
    (choose-file window 'save #:name (if (place-path (signal-peek where)) (signal-peek name) "Untitled.txt")
                 (lambda (paths)
                   (when paths
                     (save-to! (struct-copy place (signal-peek where) [path (simple-form-path (first paths))]) next)))))
  (define (save! [next void])
    (if (place-path (signal-peek where)) (save-to! (signal-peek where) next) (save-as! next)))
  ;; Goes on to next once the changes are saved or given up.
  (define (leave-text! next)
    (if (signal-peek unsaved?)
        (ask-choice window (format "Save the changes to \u201C~a\u201D?" (signal-peek name)) '("Save" "Don\u2019t Save" "Cancel")
                    #:detail "They are lost if you don\u2019t save them." #:default 0
                    (lambda (answer) (case answer [(0) (save! next)] [(1) (next)] [else (void)])))
        (next)))

  ;; ---- find and replace
  (define (go-to! choose)
    (define all (matches (contents) (signal-peek query) (signal-peek case?)))
    (define m (choose all))
    (signal-set! found (if m (format "~a of ~a" (add1 (index-of all m)) (length all)) "No match"))
    (when m (text-view-select! editor (car m) (cdr m))))
  (define (find-next!) (go-to! (lambda (all) (match-after all (cdr (signal-peek selection))))))
  (define (find-previous!) (go-to! (lambda (all) (match-before all (car (signal-peek selection))))))
  (define (replace!)
    (when (member (signal-peek selection) (matches (contents) (signal-peek query) (signal-peek case?)))
      (insert! (signal-peek replacement)))
    (find-next!))
  (define (replace-all!)
    (define all (matches (contents) (signal-peek query) (signal-peek case?)))
    (define changes (for/list ([m (in-list all)]) (list (car m) (cdr m) (signal-peek replacement))))
    (text-view-dispatch! editor (make-transaction (signal-peek document) #:changes changes))
    (signal-set! found (format "~a replaced" (length all))))
  (define (show-find!)
    (signal-set! finding? #t)
    (focus! find-field)
    (text-field-select-all! find-field))
  (define (hide-find!) (signal-set! finding? #f) (focus! editor))

  ;; ---- what a person can do
  (define searching? (signal-map non-empty-string? query))
  (define (toggle! s) (lambda () (signal-update! s not)))
  (define (zoom! next) (lambda () (signal-update! zoom (lambda (now) (or (next now) now)))))
  (define new (action 'new "&New" #:keys '((meta #\n)) #:run (lambda () (leave-text! (lambda () (show-text! "" nowhere))))))
  (define open
    (action 'open "&Open\u2026" #:keys '((meta #\o))
            #:run (lambda () (leave-text! (lambda () (choose-file window 'open (lambda (paths) (when paths (open! (first paths))))))))))
  (define save (action 'save "&Save" #:keys '((meta #\s)) #:run save!))
  (define save-as (action 'save-as "Save &As\u2026" #:keys '((meta shift #\s)) #:run save-as!))
  (define close (action 'close "&Close" #:keys '((meta #\w)) #:run (lambda () (leave-text! (lambda () (window-close! window))))))
  (define undo (action 'undo "&Undo" #:keys '((meta #\z)) #:edit 'undo #:run (edit! 'undo)))
  (define redo (action 'redo "&Redo" #:keys '((meta shift #\z)) #:edit 'redo #:run (edit! 'redo)))
  (define cut (action 'cut "Cu&t" #:keys '((meta #\x)) #:edit 'cut #:run (edit! 'cut)))
  (define copy (action 'copy "&Copy" #:keys '((meta #\c)) #:edit 'copy #:run (edit! 'copy)))
  (define paste (action 'paste "&Paste" #:keys '((meta #\v)) #:edit 'paste #:run (edit! 'paste)))
  (define select-all (action 'select-all "Select &All" #:keys '((meta #\a)) #:edit 'select-all #:run (edit! 'select-all)))
  (define time-and-date
    (action 'time "Time and &Date" #:keys '(f5) #:run (lambda () (insert! (date->string (current-date) #t)))))
  (define find (action 'find "&Find and Replace\u2026" #:keys '((meta #\f)) #:run show-find!))
  (define next (action 'find-next "Find &Next" #:keys '((meta #\g)) #:enabled? searching? #:run find-next!))
  (define previous (action 'find-previous "Find Pre&vious" #:keys '((meta shift #\g)) #:enabled? searching? #:run find-previous!))
  (define word-wrap (action 'wrap "&Word Wrap" #:checked? wrap? #:run (toggle! wrap?)))
  (define fixed-width (action 'fixed "&Fixed-Width Font" #:checked? fixed? #:run (toggle! fixed?)))
  (define zoom-in
    (action 'zoom-in "Zoom &In" #:keys '((meta #\=)) #:run (zoom! (lambda (now) (findf (lambda (z) (> z now)) zooms)))))
  (define zoom-out
    (action 'zoom-out "Zoom &Out" #:keys '((meta #\-)) #:run (zoom! (lambda (now) (findf (lambda (z) (< z now)) (reverse zooms))))))
  (define actual-size (action 'zoom-reset "&Actual Size" #:keys '((meta #\0)) #:run (zoom! (lambda (now) 100))))
  (define status-bar (action 'status "&Status Bar" #:checked? status? #:run (toggle! status?)))

  ;; ---- the views
  (define find-field
    (text-field query #:name "Find" #:placeholder "Find" #:width 200
                #:on-change (lambda (s) (signal-set! query s) (signal-set! found "")) #:on-enter (lambda (s) (next))))
  (define find-bar
    (column #:visible? finding? #:padding 6 #:gap 6 #:keys (hash 'escape hide-find!)
            (row #:gap 6 #:align 'center
                 find-field
                 (button "Previous" #:action previous)
                 (button "Next" #:action next)
                 (checkbox "Match case" #:checked? case? #:on-change (lambda (on?) (signal-set! case? on?)))
                 (text found #:live 'polite #:grow 1)
                 (icon-button 'dismiss #:name "Close Find" #:action hide-find!))
            (row #:gap 6 #:align 'center
                 (text-field replacement #:name "Replace with" #:placeholder "Replace with" #:width 200
                             #:on-change (lambda (s) (signal-set! replacement s)) #:on-enter (lambda (s) (replace!)))
                 (button "Replace" #:enabled? searching? #:action replace!)
                 (button "Replace All" #:enabled? searching? #:action replace-all!))))
  (define status
    (toolbar #:name "Status" #:style-class 'status #:visible? status?
             (text (signal-map place-text document selection) #:grow 1)
             (text "Windows line ends" #:visible? (signal-map place-crlf? where))
             (text (signal-map (lambda (percent) (format "~a%" percent)) zoom))))

  (define window
    (open-window (column find-bar editor status) #:title (signal-peek title) #:width 720 #:height 560
                 #:can-close? (lambda ()
                                (define free? (not (signal-peek unsaved?)))
                                (unless free? (close))
                                free?)))
  (define (show-title! t) (set-window-title! window t))
  (while-attached! editor (lambda () (show-title! (signal-peek title)) (signal-observe! title show-title!)))
  (set-menu-bar!
   (menu-bar (bar-menu "&File" new open menu-separator save save-as menu-separator close)
             (bar-menu "&Edit" undo redo menu-separator cut copy paste select-all menu-separator
                       find next previous menu-separator time-and-date)
             (bar-menu "&View" word-wrap fixed-width menu-separator zoom-in zoom-out actual-size menu-separator status-bar)))
  (if path (open! path) (focus! editor))
  window)

;; Where the selection is, as the status bar says it. The two change one after the other, so the place is held to the text.
(define (place-text d selection)
  (define t (editor-state-text d))
  (define to (min (cdr selection) (text-length t)))
  (define line (text-offset->line t to))
  (define selected (- (cdr selection) (car selection)))
  (string-append (format "Line ~a, column ~a" line (add1 (- to (text-line->offset t line))))
                 (if (zero? selected) "" (format " (~a selected)" selected))))

(module+ main
  (require racket/cmdline)
  (define path (command-line #:program "notepad" #:args ([file #f]) file))
  (set-app-name! "Notepad")
  (void (open-notepad path))
  (wait-for-windows))
