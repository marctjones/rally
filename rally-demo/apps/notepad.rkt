#lang racket/base
;; A plain text editor in one window: files, find and replace, word wrap, zoom, a status bar and the usual menus.
;; An example of a whole application, to read from the top.
;;
;;   racket rally-demo/apps/notepad.rkt [file]
;;
;; The state is a handful of signals, made in open-notepad. What can be worked out from them, such as the title and
;; whether there is something to save, is computed, never stored. The views show signals, and the actions change them.
(module configure-runtime racket/base (require "../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/date racket/file racket/list racket/math racket/string (only-in net/uri-codec uri-decode)
         "../../rally/main.rkt" "../../rally/print.rkt" "../../rally/documents.rkt" "../../rally/editor.rkt")
(provide (contract-out [open-notepad (->* () ((or/c #f path-string?) #:text string? #:keep (or/c #f string?) #:recover (or/c #f recovery?)) any/c)]))

;; ---- files ------------------------------------------------------------------------------------------

;; How a text is written in its file. The editor's own lines end in a newline alone, so what the file had is remembered
;; and written back.
(struct form (crlf? bom?) #:transparent)
(define plain (form #f #f))

;; What a document is: its text, a string or a rope, and its form.
(struct content (text form))
(define (same-content? a b)
  (and (equal? (content-form a) (content-form b)) (changes-empty? (changes-between (content-text a) (content-text b)))))

;; Raises when the file cannot be read or is not UTF-8, which saving would spoil.
(define (read-text path)
  (define s (bytes->string/utf-8 (file->bytes path)))
  (define bom? (string-prefix? s "\uFEFF"))
  (define crlf? (and (regexp-match? #rx"\r\n" s) (not (regexp-match? #rx"(^|[^\r])\n" s))))
  (define text (if bom? (substring s 1) s))
  (content (if crlf? (string-replace text "\r\n" "\n") text) (form crlf? bom?)))
(define (write-text! c path)
  (define s (rope->string (content-text c)))
  (define as (content-form c))
  (write-file! path
    (lambda (out)
      (when (form-bom? as) (write-string "\uFEFF" out))
      (write-string (if (form-crlf? as) (string-replace s "\n" "\r\n") s) out))))

;; ---- the window -------------------------------------------------------------------------------------

(define zooms '(50 75 90 100 110 125 150 175 200 250 300 400))

;; Opens a window on the file at path, on the copy recovered of one, or on a new text, and returns it. Copies of
;; unsaved text are kept for the application called keep, if any.
(define (open-notepad [path #f] #:text [text-to-start ""] #:keep [keep #f] #:recover [recovered #f])
  (define edited (signal (text-document text-to-start)))
  (define as (signal plain))
  (define selection (signal '(0 . 0)))
  (define wrap? (signal #t))
  (define fixed? (signal #f))
  (define zoom (signal 100))                                           ; percent; a pinch leaves it between two whole ones
  (define status? (signal #t))
  (define finding? (signal #f))
  (define query (signal ""))
  (define replacement (signal ""))
  (define case? (signal #f))
  (define search (signal-map (lambda (q case?) (text-search q #:case? case?)) query case?))
  (define found (signal ""))                                           ; what the last search says

  (define font
    (signal-map (lambda (percent fixed?)
                  (text-style #:size (/ percent 100) #:family (and fixed? 'code)))
                zoom fixed?))

  ;; ---- the text
  (define editor
    (text-view edited #:name "Text" #:grow 1 #:wrap? wrap? #:font font
               #:on-zoom (lambda (by) (signal-update! zoom (lambda (now) (max (first zooms) (min (last zooms) (* now by))))))
               #:decorations (signal-map (lambda (on? s) (if on? (search-source s) '())) finding? search)
               #:on-change (lambda (new _) (signal-set! edited new))
               #:on-selection (lambda (from to) (signal-set! selection (cons from to)))))
  (define (insert! s) (text-view-run! editor (lambda (view) (view-replace view s))))
  (define (show! c)
    (with-transaction
      (signal-set! edited (text-document (content-text c)))
      (signal-set! as (content-form c)))
    (text-view-select! editor 0 0)
    (focus! editor window))

  (define file
    (document (signal-map (lambda (d form) (content (editor-state-text d) form)) edited as)
              #:new (lambda () (content "" plain)) #:read read-text #:write write-text! #:show! show! #:same? same-content?
              #:file-name "Untitled.txt" #:recovery keep))

  ;; ---- find and replace
  (define (text-now) (editor-state-text (signal-peek edited)))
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
    (text-view-dispatch! editor (make-transaction (signal-peek edited) #:changes changes))
    (signal-set! found (format "~a replaced" (length changes))))
  (define (show-find!)
    (signal-set! finding? #t)
    (focus! find-field window)
    (text-field-select-all! find-field))
  (define (hide-find!) (signal-set! finding? #f) (focus! editor))

  ;; ---- what a person can do
  (define searching? (signal-map non-empty-string? query))
  (define (toggle! s) (lambda () (signal-update! s not)))
  (define (zoom! next) (lambda () (signal-update! zoom (lambda (now) (or (next now) now)))))
  (define time-and-date
    (action 'time "Time and &Date" #:keys '(f5) #:run (lambda () (insert! (date->string (current-date) #t)))))
  ;; on paper the text has a size of its own, whatever the zoom
  (define (print!)
    (define font (text-style #:size 3/4 #:family (and (signal-peek fixed?) 'code)))
    (define lines (string-split (rope->string (text-now)) "\n" #:trim? #f))
    (define (pages-on paper)
      (paginate (apply column (for/list ([l (in-list lines)]) (text (if (string=? l "") " " l) #:font font #:wrap? #t)))
                #:paper paper
                #:footer (lambda (n count) (text (format "Page ~a of ~a" n count) #:font font #:align 'center))))
    (unless (print-pages! window (pages-on 'default) #:for-paper (lambda (w h) (pages-on (cons w h))) #:title (signal-peek (document-title file)))
      (ask-choice window "This system has no print dialog that Notepad can use." '("OK") void)))
  (define print (action 'print "&Print\u2026" #:keys '((meta #\p)) #:run print!))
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
             (text (signal-map place-text edited selection) #:grow 1)
             (text "Windows line ends" #:visible? (signal-map form-crlf? as))
             (text (signal-map (lambda (percent) (format "~a%" (exact-round percent))) zoom))))

  ;; the menus are those of the window at the front
  (define menus
    (menu-bar (bar-menu "&File" (document-entries file) menu-separator print)
              (bar-menu "&Edit" (edit-entries #:run (lambda (command) (text-view-run! editor command))) menu-separator
                        find next previous menu-separator time-and-date)
              (bar-menu "&View" word-wrap fixed-width menu-separator zoom-in zoom-out actual-size menu-separator status-bar)))
  (define window
    (open-document-window file (column find-bar editor status) #:width 720 #:height 560
                          #:on-activate (lambda (on?) (when on? (set-menu-bar! menus)))))
  (set-menu-bar! menus)
  (cond [recovered (document-recover! file recovered)] [path (document-open! file path)])
  (focus! editor)
  window)

;; Where the selection is, as the status bar says it. The two change one after the other, so the place is held to the text.
(define (place-text d selection)
  (define t (editor-state-text d))
  (define to (min (cdr selection) (rope-length t)))
  (define line (rope-offset->line t to))
  (define selected (- (cdr selection) (car selection)))
  (string-append (format "Line ~a, column ~a" line (add1 (- to (rope-line->offset t line))))
                 (if (zero? selected) "" (format " (~a selected)" selected))))

(module+ main
  (require racket/cmdline)
  (define paths (command-line #:program "notepad" #:args files files))
  (define name "Rally Notepad")
  (define first? #t)
  ;; at the start, and again when the desktop or a second start has files to open
  (define (open files)
    (if (null? files) (open-notepad #:keep name) (for ([f (in-list files)]) (open-notepad f #:keep name)))
    (when first?
      (set! first? #f)
      (offer-recovery! name (lambda (r) (open-notepad #:keep name #:recover r)))))
  ;; rally-notepad:Buy%20milk is a new note that says so. Anybody can have written it, so it is only shown: nothing is saved, and no file is read
  (define (open-link link)
    (open-notepad #:text (uri-decode (substring link (string-length "rally-notepad:"))) #:keep name))
  (keep-settings! name)
  (void (run-application open #:id "org.rally.notepad" #:name name #:files paths #:link-schemes '("rally-notepad") #:on-link open-link)))
