#lang rally
;; Notes: writes plain texts, finds words in them and keeps them in files
(require racket/file rally/documents rally/editor)
(provide notes)

(define (words-text s)
  (define n (length (string-split s)))
  (if (= n 1) "1 word" (format "~a words" n)))
(define (write-note s path) (write-file! path (lambda (out) (write-string s out))))

;; path: a file to begin with, or #f. tell!: given the document, for a test
(window (notes [path #f] #:tell [tell! void]) #:width 640 #:height 480
        #:document file #:focus area
        #:menus (menu-bar (bar-menu "&File" (document-menu file))
                          (bar-menu "&Edit" (edit-menu) menu-separator find next previous))
        #:on-open (lambda () (tell! file) (when path (document-open! file path)))
  (state note "")
  (state sought "")
  (define file
    (document (signal-of note) #:read file->string #:write write-note #:file-name "Note.txt"
              #:filters '(("Texts" ("txt" "md"))) #:recovery "Notes"))

  (derived search (text-search sought))
  (derived found (if (string=? sought "") #f (search-count search (string->rope note))))
  (derived seeking? (and found #t))
  (define (go! search-from)
    (define-values (anchor caret) (text-view-selection area))
    (define match (search-from search (editor-state-text (text-view-document area)) (min anchor caret) (max anchor caret)))
    (when match (text-view-select! area (car match) (cdr match))))
  (define (next!) (go! (lambda (s text from to) (search-next s text to))))
  (define (previous!) (go! (lambda (s text from to) (search-previous s text from))))
  (define find (action 'find "&Find" #:keys '((meta #\f)) #:run (lambda () (focus! search-field this-window))))
  (define next (action 'find-next "Find &Next" #:keys '((meta #\g)) #:enabled? seeking? #:run next!))
  (define previous (action 'find-previous "Find &Previous" #:keys '((meta shift #\g)) #:enabled? seeking? #:run previous!))

  (define search-field
    (text-field sought #:grow 1 #:name "Search" #:placeholder "Search" #:on-enter (lambda (_) (next!))))
  (define area
    (text-area note #:grow 1 #:name "Note" #:decorations (search-source search)))
  (column #:padding 8 #:gap 8
    (row #:gap 8 #:align 'center
      search-field
      (text (cond [(not found) ""] [(zero? found) "Not found"] [else (format "~a found" found)]))
      (button "Next" #:action next! #:enabled? seeking?))
    area
    (text (words-text note))))

(module+ main
  (require racket/cmdline)
  (define path (command-line #:program "notes" #:args ([file #f]) file))
  (set-app-name! "Notes")
  (keep-settings! "Notes")
  (void (notes path))
  (wait-for-windows))
