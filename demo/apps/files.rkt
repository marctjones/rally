#lang racket/base
;; What an application that has one document in a window does with files, shared by the examples here: New, Open, Save and
;; Save As, and asking before changes are lost. The window's title names the file and says when there is something to save.
;;
;;   (define files (document-files (lambda () window) #:unsaved? unsaved? #:new! new! #:read! read! #:write! write!))
;;   (bar-menu "&File" (files-new files) (files-open files) menu-separator (files-save files) ...)
;;   (open-window ... #:title (files-name files) #:edited? unsaved? #:file (files-path files) #:can-close? (files-leave! files))
;;
;; The application knows what a document is. read! and write! take a path and raise when it cannot be done, which the person
;; is told; read! then has changed nothing. After either, unsaved? is #f. ready? is asked before saving and before leaving:
;; #f says that something typed is not in the document yet, so it is not saved, and is not left without asking.
(require racket/contract/base racket/file racket/list racket/path
         "../../action.rkt" "../../host/window.rkt" "../../signal.rkt")
(provide
 (contract-out
  [document-files (->* ((-> any/c) #:unsaved? signal? #:new! (-> any) #:read! (-> path? any) #:write! (-> path? any))
                       (#:untitled string? #:ready? (-> any/c))
                       files?)]
  [files? (-> any/c boolean?)]
  [files-new (-> files? action?)] [files-open (-> files? action?)] [files-save (-> files? action?)]
  [files-save-as (-> files? action?)] [files-close (-> files? action?)]
  [files-name (-> files? signal?)] [files-path (-> files? signal?)]
  [files-leave! (-> files? (-> (-> any) any))]
  [files-open-path! (-> files? path-string? any)]
  [write-file! (-> path-string? (-> output-port? any) any)]))

;; Five actions; the file's name and its path, or #f until it is first saved, as signals for the window's title; what
;; open-window asks before it closes, which is given how to go on; and what files-open-path! does.
(struct files (new open save save-as close name path leave! opener))
(define (files-open-path! f path) ((files-opener f) path))

(define (document-files get-window #:unsaved? unsaved? #:new! new! #:read! read! #:write! write! 
                        #:untitled [untitled "Untitled"] #:ready? [ready? (lambda () #t)])
  (define path (signal #f))         ; where the document is kept, or #f until it is first saved
  (define (name-of p) (path->string (file-name-from-path p)))
  (define name (signal-map (lambda (p) (if p (name-of p) "Untitled")) path))

  (define (tell! message e) (ask-choice (get-window) message '("OK") void #:detail (exn-message e)))
  (define (open! given)
    (define p (simple-form-path given))
    (with-handlers ([exn:fail? (lambda (e) (tell! (format "\u201C~a\u201D cannot be opened." (name-of p)) e))])
      (with-transaction (read! p) (signal-set! path p))))

  ;; each step that a person answers takes what to do next
  (define (save-to! p next)
    (when (with-handlers ([exn:fail? (lambda (e) (tell! (format "\u201C~a\u201D was not saved." (name-of p)) e) #f)])
            (with-transaction (write! p) (signal-set! path p))
            #t)
      (next)))
  (define (save-as! [next void])
    (choose-file (get-window) 'save #:name (if (signal-peek path) (signal-peek name) untitled)
                 (lambda (paths) (when paths (save-to! (simple-form-path (first paths)) next)))))
  (define (save! [next void])
    (when (ready?)
      (if (signal-peek path) (save-to! (signal-peek path) next) (save-as! next))))
  ;; Goes on to next once the changes are saved or given up.
  (define (leave! next)
    (if (or (signal-peek unsaved?) (not (ready?)))
        (ask-choice (get-window) (format "Save the changes to \u201C~a\u201D?" (signal-peek name)) '("Save" "Don\u2019t Save" "Cancel")
                    #:detail "They are lost if you don\u2019t save them." #:default 0
                    (lambda (answer) (case answer [(0) (save! next)] [(1) (next)] [else (void)])))
        (next)))
  (define ((leaving next)) (leave! next))

  (files (action 'new "&New" #:keys '((meta #\n)) #:run (leaving (lambda () (with-transaction (new!) (signal-set! path #f)))))
         (action 'open "&Open\u2026" #:keys '((meta #\o))
                 #:run (leaving (lambda () (choose-file (get-window) 'open (lambda (paths) (when paths (open! (first paths))))))))
         (action 'save "&Save" #:keys '((meta #\s)) #:run save!)
         (action 'save-as "Save &As\u2026" #:keys '((meta shift #\s)) #:run (lambda () (when (ready?) (save-as!))))
         (action 'close "&Close" #:keys '((meta #\w)) #:run (lambda () (window-request-close! (get-window))))
         name path leave! open!))

;; All that proc writes to the port, or none of it, becomes the file. A link stays a link, and the file it leads to
;; keeps its permissions.
(define (write-file! given proc)
  (define path (normalize-path given))
  (define bits (and (file-exists? path) (file-or-directory-permissions path 'bits)))
  (call-with-atomic-output-file path (lambda (out _) (proc out)))
  (file-or-directory-permissions path (or bits #o644)))
