#lang racket/base
;; The gallery's page of documents: several texts in tabs, with what a document set keeps of each (rally #392).
(require racket/contract/base racket/list
         "page.rkt" "../../rally/main.rkt" "../../rally/documents.rkt" "../../rally/app.rkt" "../../rally/work.rkt" "../../rally/objects.rkt" "../apps/matters.rkt" "../../rally/dock.rkt" "../../rally/element.rkt" (only-in "../../rally/test.rkt" headless-frame! headless-key! root-focus!))
(provide (contract-out [document-pages (listof page?)]))

;; No copies of unsaved work are kept here (#:recovery), so a page that goes away with its window leaves nothing behind.
(define (documents-view)
  (define layout (signal (dock-layout (dock-tabs '()))))
  (define front (signal #f))
  (define texts (make-hasheqv))   ; id -> the signal of what is edited
  (define (read-text path) (call-with-input-file path (lambda (in) (let ([s (read-string 1000000 in)]) (if (eof-object? s) "" s)))))
  (define files
    (document-set (lambda (id)
                    (define words (signal ""))
                    (hash-set! texts id words)
                    (document words #:read read-text #:write (lambda (s path) (write-file! path (lambda (out) (write-string s out))))
                              #:file-name "Untitled.txt"))
                  #:front front
                  #:show! (lambda (id)
                            (unless (memv id (dock-panes (signal-peek layout)))
                              (signal-update! layout (lambda (l) (dock-insert l id (or (dock-first-group l 'center) '(center))))))
                            (signal-set! front id))
                  #:remove! (lambda (id)
                              (signal-update! layout (lambda (l) (dock-apply l (dock-close-edit id))))
                              (define left (signal-peek (document-set-ids files)))
                              (signal-set! front (and (pair? left) (last left))))
                  #:filters '(("Text" ("*.txt")))))
  ;; The file of the document in front gets another name: the tab, the text and what is unsaved in it stay
  (define (rename!)
    (define d (signal-peek (document-set-front files)))
    (define from (and d (signal-peek (document-path d))))
    (when from
      (define-values (_folder name _dir?) (split-path from))
      (choose-file #f 'save #:name (path->string name) #:filters '(("Text" ("*.txt")))
                   (lambda (paths)
                     (when paths
                       (rename-file-or-directory from (first paths) #t)      ; the person was asked about a file that is there
                       (document-moved! d (first paths)))))))
  (define has-file? (computed (lambda () (define d (signal-ref (document-set-front files))) (and d (signal-ref (document-path d)) #t))))
  (define (of-set id key) (button #:key key #:action (document-set-action files id)))
  (define view
    (column #:gap 6 #:grow 1
            (row #:gap 6 #:align 'center
                 (of-set 'new 'new) (of-set 'open 'open) (of-set 'save 'save) (button "Rename" #:key 'rename #:enabled? has-file? #:action rename!) (of-set 'close 'close)
                 (text (signal-map (lambda (ids) (case (length ids) [(0) "No document is open"] [(1) "One document"] [else (format "~a documents" (length ids))]))
                                   (document-set-ids files))
                       #:key 'count #:live 'polite))
            (dock #:key 'dock #:grow 1 #:layout layout
                  #:pane (lambda (id)
                           (column #:padding 8 #:grow 1
                                   (text-area (hash-ref texts id) #:key (list id 'text) #:name "Text" #:grow 1
                                              #:on-change (lambda (s) (signal-set! (hash-ref texts id) s)))))
                  #:tab (lambda (id) (dock-tab (document-set-tab-title files id)))
                  #:on-focus-pane (lambda (id) (signal-set! front id))
                  #:on-edit (lambda (edit)
                              (if (dock-close-edit? edit)
                                  (document-set-close! files (dock-close-edit-pane edit))
                                  (signal-update! layout (lambda (l) (dock-apply l edit))))))))
  (document-set-new! files)
  view)

(define (tab-titles el)
  (for/list ([e (in-list (element-descendants (part el 'dock)))] #:when (dock-tab? e)) (property e 'title)))
(define (press-button! hl el key) (click! hl (part el key)) (headless-frame! hl))

(define documents
  (page 'documents "Documents" #:icon 'document
        #:about "Texts in tabs. Each knows its file and whether it has changes, and is asked about before they are lost."
        #:view documents-view
        #:exercise (exercise "Type a letter"
                             (lambda (el r)
                               (root-focus! r (part el '(1 text)))
                               (lambda (i) (press! r (integer->char (+ 97 (modulo i 26)))))))
        #:checks
        (list
         (check "New opens a tab of its own, and Close Tab takes the one in front away"
                (lambda (hl el)
                  (expect "at first" (said el 'count) "One document")
                  (press-button! hl el 'new)
                  (expect "two tabs" (tab-titles el) '("Untitled" "Untitled"))
                  (expect "said" (said el 'count) "2 documents")
                  (press-button! hl el 'close) (press-button! hl el 'close)
                  (expect "none" (list (tab-titles el) (said el 'count)) '(() "No document is open"))
                  (expect "nothing to save" (element-enabled? (part el 'save)) #f)))
         (check "a tab has a mark while there is something to save, and taking the change back takes the mark away"
                (lambda (hl el)
                  (define area (part el '(1 text)))
                  (focus-on! hl area) (type! hl "a") (headless-frame! hl)
                  (expect "changed" (tab-titles el) '("Untitled \u2022"))
                  (headless-key! hl 'backspace) (headless-frame! hl)
                  (expect "as it was" (tab-titles el) '("Untitled"))
                  (expect "no file to rename" (element-enabled? (part el 'rename)) #f))))))

;; ---- a whole application (rally/app) ----------------------------------------------------------------------
;; Its window opens beside the gallery's, with a menu bar of its own.
(define (app-view)
  (define opened (signal '()))
  (define (look!) (signal-set! opened (app-opened matters)))
  (column #:gap 10 #:padding 4 #:align 'start
          (text "Matters and their deadlines. The program says what the value is, what can be done to it, how a file has it and what the window shows. Undo by name, New, Open, Save, the menus and several windows come from joining these." #:wrap? #t)
          (button "Open a window" #:key 'open #:action (lambda () (app-open matters) (look!)))
          (button "Add a matter in the window in front" #:key 'add #:enabled? (signal-map pair? opened)
                  #:action (lambda ()
                             (look!)
                             (define o (and (pair? (signal-peek opened)) (car (signal-peek opened))))
                             (when o (command-run-with (car (opened-commands o)) o (hash 'title "Lease" 'due "2027-02-01")))))
          (text "The same command is in that window's menu, where it asks for the name and the day. The program is rally-demo/apps/matters.rkt." #:wrap? #t #:style-class 'secondary)))
(define app-page
  (page 'app "An application from its parts" #:icon 'window-console #:about "One function joins a program's data with undo, its files, its commands and its view, and hands each part back."
        #:view app-view
        #:checks
        (list
         (check "a command run from outside is a step in the window in front, and Undo there takes it back"
                (lambda (hl el)
                  (press-button! hl el 'open) (press-button! hl el 'add)
                  (define o (car (app-opened matters)))
                  (define (how-many) (hash-count (signal-peek (opened-value o))))
                  (expect "one matter" (how-many) 1)
                  ((work-undo-action (opened-work o)))
                  (expect "taken back" (how-many) 0)
                  (window-close! (opened-window o)))))))

(define document-pages (list documents app-page))
