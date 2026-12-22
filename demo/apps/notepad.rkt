#lang racket/base
;; A plain text editor in one window: files, find and replace, word wrap, zoom, a status bar and the usual menus.
;; An example of a whole application, to read from the top.
;;
;;   racket demo/apps/notepad.rkt [file]
;;
;; The state is a handful of signals, made in open-notepad. What can be worked out from them, such as the title and
;; whether there is something to save, is computed, never stored. The views show signals, and the actions change them.
(require racket/contract/base racket/date racket/file racket/list racket/string
         "files.rkt" "../../action.rkt" "../../edit-menu.rkt" "../../host/window.rkt" "../../layout.rkt" "../../menu-bar.rkt" "../../root.rkt" "../../signal.rkt"
         "../../text-decoration.rkt" (except-in "../../text-lib.rkt" text?) "../../text-style.rkt"
         "../../controls/simple.rkt" "../../controls/icon-button.rkt" "../../controls/toolbar.rkt"
         "../../elements/text-field.rkt" "../../elements/text-view.rkt" "../../text-view-state.rkt")
(provide (contract-out [open-notepad (->* () ((or/c #f path-string?)) any/c)]))

;; ---- files ------------------------------------------------------------------------------------------

;; How a text is written in its file. The editor's own lines end in a newline alone, so what the file had is remembered
;; and written back.
(struct form (crlf? bom?) #:transparent)
(define plain (form #f #f))

;; -> the text and its form. Raises when the file cannot be read or is not UTF-8, which saving would spoil.
(define (read-text path)
  (define s (bytes->string/utf-8 (file->bytes path)))
  (define bom? (string-prefix? s "\uFEFF"))
  (define crlf? (and (regexp-match? #rx"\r\n" s) (not (regexp-match? #rx"(^|[^\r])\n" s))))
  (define text (if bom? (substring s 1) s))
  (values (if crlf? (string-replace text "\r\n" "\n") text) (form crlf? bom?)))
(define (write-text! path s as)
  (write-file! path
    (lambda (out)
      (when (form-bom? as) (write-string "\uFEFF" out))
      (write-string (if (form-crlf? as) (string-replace s "\n" "\r\n") s) out))))

;; ---- the window -------------------------------------------------------------------------------------

(define zooms '(50 75 90 100 110 125 150 175 200 250 300 400))

;; Opens a window on the file at path, or on an empty text, and returns it.
(define (open-notepad [path #f])
  (define document (signal (text-document)))
  (define saved (signal (editor-state-text (signal-peek document))))   ; the text as the file has it
  (define as (signal plain))
  (define selection (signal '(0 . 0)))
  (define wrap? (signal #t))
  (define fixed? (signal #f))
  (define zoom (signal 100))
  (define status? (signal #t))
  (define finding? (signal #f))
  (define query (signal ""))
  (define replacement (signal ""))
  (define case? (signal #f))
  (define search (signal-map (lambda (q case?) (text-search q #:case? case?)) query case?))
  (define found (signal ""))                                           ; what the last search says

  (define unsaved? (signal-map (lambda (d s) (not (changes-empty? (changes-between s (editor-state-text d))))) document saved))
  (define font
    (signal-map (lambda (percent fixed?)
                  (text-style #:size (/ percent 100) #:family (and fixed? 'code)))
                zoom fixed?))

  ;; ---- the text
  (define editor
    (text-view document #:name "Text" #:grow 1 #:wrap? wrap? #:font font
               #:decorations (signal-map (lambda (on? s) (if on? (search-source s) '())) finding? search)
               #:on-change (lambda (new _) (signal-set! document new))
               #:on-selection (lambda (from to) (signal-set! selection (cons from to)))))
  (define (insert! s) (text-view-run! editor (lambda (view) (view-replace view s))))
  (define (contents) (editor-state-string (signal-peek document)))
  (define (focus! el) (root-focus! (window-root window) el))
  (define (show-text! s form)
    (define new (text-document s))
    (with-transaction
      (signal-set! document new)
      (signal-set! saved (editor-state-text new))
      (signal-set! as form))
    (text-view-select! editor 0 0)
    (focus! editor))

  (define files
    (document-files (lambda () window) #:unsaved? unsaved? #:untitled "Untitled.txt"
                    #:new! (lambda () (show-text! "" plain))
                    #:read! (lambda (path) (call-with-values (lambda () (read-text path)) show-text!))
                    #:write! (lambda (path)
                               (define d (signal-peek document))
                               (write-text! path (editor-state-string d) (signal-peek as))
                               (signal-set! saved (editor-state-text d)))))

  ;; ---- find and replace
  (define (text-now) (editor-state-text (signal-peek document)))
  (define (go-to! m)
    (define s (signal-peek search))
    (signal-set! found (if m (format "~a of ~a" (search-count s (text-now) #:to (cdr m)) (search-count s (text-now))) "No match"))
    (when m (text-view-select! editor (car m) (cdr m))))
  (define (find-next!) (go-to! (search-next (signal-peek search) (text-now) (cdr (signal-peek selection)))))
  (define (find-previous!) (go-to! (search-previous (signal-peek search) (text-now) (car (signal-peek selection)))))
  (define (replace!)
    (define at (signal-peek selection))
    (when (search-match? (signal-peek search) (text-now) (car at) (cdr at))
      (insert! (signal-peek replacement)))
    (find-next!))
  (define (replace-all!)
    (define changes (search-replacements (signal-peek search) (text-now) (signal-peek replacement)))
    (text-view-dispatch! editor (make-transaction (signal-peek document) #:changes changes))
    (signal-set! found (format "~a replaced" (length changes))))
  (define (show-find!)
    (signal-set! finding? #t)
    (focus! find-field)
    (text-field-select-all! find-field))
  (define (hide-find!) (signal-set! finding? #f) (focus! editor))

  ;; ---- what a person can do
  (define searching? (signal-map non-empty-string? query))
  (define (toggle! s) (lambda () (signal-update! s not)))
  (define (zoom! next) (lambda () (signal-update! zoom (lambda (now) (or (next now) now)))))
  (define time-and-date
    (action 'time "Time and &Date" #:keys '(f5) #:run (lambda () (insert! (date->string (current-date) #t)))))
  (define find (action 'find "&Find and Replace\u2026" #:keys '((meta #\f)) #:run show-find!))
  (define next (action 'find-next "Find &Next" #:keys '((meta #\g)) #:enabled? searching? #:run find-next!))
  (define previous (action 'find-previous "Find Pre&vious" #:keys '((meta shift #\g)) #:enabled? searching? #:run find-previous!))
  (define word-wrap (action 'wrap "&Word Wrap" #:checked? wrap? #:run (toggle! wrap?)))
  (define fixed-width (action 'fixed "&Fixed-Width Font" #:checked? fixed? #:run (toggle! fixed?)))
  (define zoom-in
    (action 'zoom-in "Zoom &In" #:keys '((meta #\+) (meta #\=)) #:run (zoom! (lambda (now) (findf (lambda (z) (> z now)) zooms)))))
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
             (text "Windows line ends" #:visible? (signal-map form-crlf? as))
             (text (signal-map (lambda (percent) (format "~a%" percent)) zoom))))

  (define window
    (open-window (column find-bar editor status) #:title (files-name files) #:edited? unsaved? #:file (files-path files)
                 #:width 720 #:height 560 #:can-close? (files-leave! files)))
  (set-menu-bar!
   (menu-bar (bar-menu "&File" (files-new files) (files-open files) menu-separator (files-save files) (files-save-as files) menu-separator
                       (files-close files))
             (bar-menu "&Edit" (edit-menu #:run (lambda (command) (text-view-run! editor command))) menu-separator
                       find next previous menu-separator time-and-date)
             (bar-menu "&View" word-wrap fixed-width menu-separator zoom-in zoom-out actual-size menu-separator status-bar)))
  (if path (files-open-path! files path) (focus! editor))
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
