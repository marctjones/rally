#lang racket/base
;; What an application that has one document in a window does with files, shared by the examples here: New, Open, Save and
;; Save As, asking before changes are lost, and a title that names the file and says when there is something to save.
;;
;;   (define files (document-files (lambda () window) #:unsaved? unsaved? #:new! new! #:read! read! #:write! write!))
;;   (bar-menu "&File" (files-new files) (files-open files) menu-separator (files-save files) ...)
;;   (open-window ... #:can-close? (files-can-close? files))   and then (files-attach! files)
;;
;; The application knows what a document is. read! and write! take a path and raise when it cannot be done, which the person
;; is told; read! then has changed nothing. After either, unsaved? is #f. ready? is asked before saving and before leaving:
;; #f says that something typed is not in the document yet, so it is not saved, and is not left without asking.
(require racket/contract/base racket/file racket/list racket/path
         "../../action.rkt" "../../element.rkt" "../../host/window.rkt" "../../root.rkt" "../../signal.rkt")
(provide
 (contract-out
  [document-files (->* ((-> any/c) #:unsaved? signal? #:new! (-> any) #:read! (-> path? any) #:write! (-> path? any))
                       (#:untitled string? #:ready? (-> any/c))
                       files?)]
  [files? (-> any/c boolean?)]
  [files-new (-> files? action?)] [files-open (-> files? action?)] [files-save (-> files? action?)]
  [files-save-as (-> files? action?)] [files-close (-> files? action?)]
  [files-can-close? (-> files? (-> boolean?))]
  [files-open-path! (-> files? path-string? any)]
  [files-attach! (-> files? any)]
  [write-file! (-> path-string? (-> output-port? any) any)]))

;; Five actions, what open-window asks before it closes, and what files-open-path! and files-attach! do.
(struct files (new open save save-as close can-close? opener attacher))
(define (files-open-path! f path) ((files-opener f) path))
;; Once the window is there: its title follows the document from now on.
(define (files-attach! f) ((files-attacher f)))

(define (document-files get-window #:unsaved? unsaved? #:new! new! #:read! read! #:write! write! 
                        #:untitled [untitled "Untitled"] #:ready? [ready? (lambda () #t)])
  (define path (signal #f))         ; where the document is kept, or #f until it is first saved
  (define (name-of p) (path->string (file-name-from-path p)))
  (define name (signal-map (lambda (p) (if p (name-of p) "Untitled")) path))
  (define title (signal-map (lambda (n unsaved?) (if unsaved? (string-append n " \u2022") n)) name unsaved?))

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
  (define (close!) (window-close! (get-window)))

  (files (action 'new "&New" #:keys '((meta #\n)) #:run (leaving (lambda () (with-transaction (new!) (signal-set! path #f)))))
         (action 'open "&Open\u2026" #:keys '((meta #\o))
                 #:run (leaving (lambda () (choose-file (get-window) 'open (lambda (paths) (when paths (open! (first paths))))))))
         (action 'save "&Save" #:keys '((meta #\s)) #:run save!)
         (action 'save-as "Save &As\u2026" #:keys '((meta shift #\s)) #:run (lambda () (when (ready?) (save-as!))))
         (action 'close "&Close" #:keys '((meta #\w)) #:run (leaving close!))
         (lambda () (or (and (not (signal-peek unsaved?)) (ready?)) (begin (leave! close!) #f)))
         open!
         (lambda ()
           (define window (get-window))
           (define (show-title! t) (set-window-title! window t))
           (while-attached! (root-element (window-root window))
             (lambda () (show-title! (signal-peek title)) (signal-observe! title show-title!))))))

;; All that proc writes to the port, or none of it, becomes the file. A link stays a link, and the file it leads to
;; keeps its permissions.
(define (write-file! given proc)
  (define path (normalize-path given))
  (define bits (and (file-exists? path) (file-or-directory-permissions path 'bits)))
  (call-with-atomic-output-file path (lambda (out _) (proc out)))
  (file-or-directory-permissions path (or bits #o644)))
