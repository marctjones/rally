#lang racket/base
;; File Manager: a tree of folders beside what is in the one chosen. It only looks: nothing here changes a file.
;; An example of data that comes slowly: a folder is read on a thread of its own, the tree and the list follow what has
;; come, and the window stays live however long a disk or a server takes.
;;
;;   racket demo/apps/file-manager.rkt [folder]      your home folder when none is given
;;
;; A double click opens a document in the program it belongs to, but never runs a program. A file can be dragged out of
;; the list, to a program that takes files.
(require racket/contract/base racket/file racket/list racket/match racket/path racket/string
         "../../action.rkt" "../../drag.rkt" "../../element.rkt" "../../host/window.rkt" "../../item-source.rkt" "../../items.rkt" "../../layout.rkt" "../../menu-bar.rkt"
         "../../root.rkt" "../../signal.rkt" "../../controls/icon-button.rkt" "../../controls/simple.rkt" "../../controls/tree.rkt"
         "../../elements/list-view.rkt" "../../elements/split-pane.rkt"
         "../../rally-platform/rally/platform/files.rkt")
(provide (contract-out
          [struct entry ([path path?] [folder? boolean?] [size (or/c #f exact-nonnegative-integer?)] [seconds (or/c #f exact-integer?)])]
          [read-folder (-> path? (listof entry?))]
          [open-file-manager (->* () (path-string? #:read (-> path? (listof entry?))) any/c)]))

;; ---- what is on the disk ----------------------------------------------------------------------------

;; size and seconds (when it was last changed) are #f where the system does not say.
(struct entry (path folder? size seconds) #:transparent)

(define (read-folder folder)
  (for/list ([p (in-list (directory-list folder #:build? #t))])
    (define folder? (directory-exists? p))
    (define (ask what) (with-handlers ([exn:fail:filesystem? (lambda (_) #f)]) (what p)))     ; a link to nothing
    (entry p folder? (and (not folder?) (ask file-size)) (ask file-or-directory-modify-seconds))))

(define (entry-name e)
  (define name (file-name-from-path (entry-path e)))
  (path->string (or name (entry-path e))))
(define (hidden? e) (string-prefix? (entry-name e) "."))

;; Folders come first, whatever the order.
(define ((entry<? order) a b)
  (define (name e) (string-foldcase (entry-name e)))
  (define (more? what) (let ([x (or (what a) -1)] [y (or (what b) -1)]) (or (> x y) (and (= x y) (string<? (name a) (name b))))))
  (cond [(not (eq? (entry-folder? a) (entry-folder? b))) (entry-folder? a)]
        [else (case order
                [(name) (string<? (name a) (name b))]
                [(size) (more? entry-size)]
                [(date) (more? entry-seconds)])]))

(define (size-text n)
  (define (in unit name) (format "~a ~a" (let ([tenths (quotient (* 10 n) unit)]) (if (< tenths 100) (/ (floor tenths) 10.0) (quotient tenths 10))) name))
  (cond [(not n) ""] [(= n 1) "1 byte"] [(< n 1000) (format "~a bytes" n)] [(< n 1000000) (in 1000 "KB")] [(< n 1000000000) (in 1000000 "MB")]
        [else (in 1000000000 "GB")]))
(define (date-text seconds)
  (define (two n) (if (< n 10) (format "0~a" n) n))
  (cond [(not seconds) ""]
        [else (define d (seconds->date seconds))
              (format "~a-~a-~a ~a:~a" (date-year d) (two (date-month d)) (two (date-day d)) (two (date-hour d)) (two (date-minute d)))]))

;; The one way a folder's path is written here: whole, and without a separator at its end.
(define (plain path)
  (define-values (parent name _dir?) (split-path (simplify-path (path->complete-path path))))
  (if (path? parent) (build-path parent name) (simplify-path (path->complete-path path))))
;; The folders from top down to path, both among them; #f when path is not in top.
(define (way-down top path)
  (let loop ([p path] [below '()])
    (define-values (parent _name _dir?) (split-path p))
    (cond [(equal? p top) (cons p below)]
          [(path? parent) (loop (plain parent) (cons p below))]
          [else #f])))

;; ---- the window -------------------------------------------------------------------------------------

;; A folder that has been looked into. entries: what is in it, as far as is known; folders and files: the same for the tree
;; and for the list. news: 'unread, 'reading, 'read, or a string that says why it could not be.
(struct place (entries folders files news))

(define (open-file-manager [start (find-system-path 'home-dir)] #:read [read-in read-folder])
  (define top (signal (plain start)))            ; the folder at the top of the tree
  (define here (signal (signal-peek top)))       ; the folder in the list
  (define open (signal (hash)))                  ; the folders open in the tree
  (define chosen (signal #f))                    ; the path chosen in the list
  (define trouble (signal #f))                   ; why the last file did not open
  (define order (signal 'name))
  (define hidden-too? (signal #f))

  ;; ---- the folders read so far
  (define shown? (signal-map (lambda (all?) (lambda (e) (or all? (not (hidden? e))))) hidden-too?))
  (define less? (signal-map entry<? order))
  (define places (make-hash))
  (define (place-of path)
    (hash-ref! places path
               (lambda ()
                 (define entries (mutable-items))
                 (define some (items-filter shown? entries))
                 (place entries (items-sort (entry<? 'name) (items-filter entry-folder? some)) (items-sort less? some) (signal 'unread)))))
  (define (read! path)
    (match-define (place entries _ _ news) (place-of path))
    (unless (eq? (signal-peek news) 'reading)
      (signal-set! news 'reading)
      (thread #:pool 'own          ; a call to the system that takes long holds up this thread alone
              (lambda ()
                (define found (with-handlers ([exn:fail? values]) (read-in path)))
                (call-soon (lambda ()
                             (signal-set! news (if (exn? found) "This folder cannot be read." 'read))
                             (items-reset! entries (if (exn? found) '() found))))))
      (void)))
  (define (read-once! path) (when (eq? (signal-peek (place-news (place-of path))) 'unread) (read! path)))

  ;; ---- going about
  (define (go! path)
    (define way (way-down (signal-peek top) path))
    (when way
      (for-each read-once! way)
      (signal-update! open (lambda (o) (for/fold ([o o]) ([p (in-list (drop-right way 1))]) (hash-set o p #t))))
      (choose-entry! #f)
      (signal-set! here path)))
  (define (look-into! path)
    (signal-set! open (hash path #t))
    (signal-set! top path)
    (go! path))
  (define (parent-of path)
    (define way (way-down (signal-peek top) path))
    (and way (pair? (cdr way)) (list-ref way (- (length way) 2))))
  (define (chosen-entry [path (signal-ref chosen)])
    (for/first ([e (in-list (items->list (place-files (place-of (signal-ref here)))))] #:when (equal? (entry-path e) path)) e))

  (define (choose-entry! path)
    (signal-set! trouble #f)
    (signal-set! chosen path))
  (define (open-entry! path)
    (cond [(entry-folder? (chosen-entry path)) (go! path)]
          [else
           (signal-set! trouble #f)
           (define (say why) (call-soon (lambda () (when (equal? (signal-peek chosen) path) (signal-set! trouble (format why (file-name-from-path path)))))))
           (thread (lambda ()          ; the system may take seconds to answer
                     (with-handlers ([exn:fail? (lambda (_) (say "~a could not be opened."))])
                       (if (runs-when-opened? path) (say "~a is a program, and is not run from here.") (open-file path)))))
           (void)]))

  ;; ---- commands
  (define open-chosen
    (action 'open "&Open" #:keys '((meta down)) #:enabled? (signal-map values chosen) #:run (lambda () (open-entry! (signal-peek chosen)))))
  (define up
    (action 'up "&Enclosing Folder" #:keys '((meta up)) #:enabled? (computed (lambda () (signal-ref top) (and (parent-of (signal-ref here)) #t)))
            #:run (lambda () (go! (parent-of (signal-peek here))))))
  (define refresh (action 'refresh "&Refresh" #:keys '((meta #\r)) #:run (lambda () (read! (signal-peek here)))))
  (define choose
    (action 'choose "&Look in Another Folder…" #:keys '((meta #\o))
            #:run (lambda ()
                    (choose-file window 'folder #:directory (signal-peek here)
                                 (lambda (paths) (when paths (look-into! (plain (car paths)))))))))
  (define copy-path
    (action 'copy-path "&Copy Path" #:keys '((meta #\c)) #:edit 'copy
            #:run (lambda () (set-clipboard-text! (path->string (or (signal-peek chosen) (signal-peek here)))))))
  (define (by id title value)
    (action id title #:checked? (signal-map (lambda (o) (eq? o value)) order) #:run (lambda () (signal-set! order value))))
  (define show-hidden
    (action 'show-hidden "Show &Hidden Files" #:checked? hidden-too? #:run (lambda () (signal-update! hidden-too? not))))

  ;; ---- the views
  (define folders
    (tree (signal-map (lambda (p) (list (entry p #t #f #f))) top)
          (lambda (e) (place-folders (place-of (entry-path e))))
          #:label entry-name #:item-key entry-path #:icon (lambda (e) 'folder)
          #:leaf? (lambda (e)          ; not known until it has been read
                    (define p (place-of (entry-path e)))
                    (and (not (memq (signal-peek (place-news p)) '(unread reading))) (zero? (items-count (place-folders p)))))
          #:name "Folders" #:expanded open #:selected here
          #:on-select (lambda (e) (go! (entry-path e)))
          #:on-expand (lambda (e open?)
                        (define p (entry-path e))
                        (when open? (read-once! p))
                        (signal-update! open (lambda (o) (if open? (hash-set o p #t) (hash-remove o p)))))))
  (define news           ; what there is to say in place of the files
    (computed (lambda ()
                (match (signal-ref (place-news (place-of (signal-ref here))))
                  [(? string? why) why]
                  ['read #f]
                  [_ "Reading…"]))))
  (define files
    (list-view #:name "Files" #:grow 1
               #:columns '(("Name" #f) ("Size" 90) ("Changed" 150))
               #:source (signal-map (lambda (path)
                                      (list-source (place-files (place-of path))
                                                   #:label entry-name #:key entry-path
                                                   #:icon (lambda (e) (if (entry-folder? e) 'folder 'document))
                                                   #:cells (lambda (e) (list (size-text (entry-size e)) (date-text (entry-seconds e))))))
                                    here)
               #:empty (signal-map (lambda (news) (or news "Nothing here")) news)
               #:selected chosen
               #:on-select (lambda (e) (choose-entry! (entry-path e)))
               #:on-activate (lambda (e) (open-entry! (entry-path e)))
               #:drag-row (lambda (e) (drag (drag-data #:text (path->string (entry-path e)) #:files (list (entry-path e))) #:actions '(copy)))))
  (define about
    (computed (lambda ()
                (define there (place-files (place-of (signal-ref here))))
                (define revision (items-revision there))
                (when revision (signal-ref revision))
                (define n (items-count there))
                (define e (and (signal-ref chosen) (chosen-entry)))
                (cond [(or (signal-ref news) (signal-ref trouble)) => values]
                      [(and e (entry-size e)) (format "~a, ~a" (entry-name e) (size-text (entry-size e)))]
                      [e (entry-name e)]
                      [else (format "~a ~a" n (if (= n 1) "item" "items"))]))))
  (define (title-of path) (entry-name (entry path #t #f #f)))
  (define window
    (open-window #:title (title-of (signal-peek here)) #:width 860 #:height 540 #:min-width 480 #:min-height 260
      (column
       (row #:padding 8 #:gap 8 #:align 'center
            (icon-button 'arrow-up #:action up)
            (text (signal-map path->string here) #:grow 1))
       (split-pane #:position 240 #:min 140 #:max 480 #:grow 1 folders files)
       (row #:padding 8 (text about #:live 'polite #:style-class 'secondary)))))
  (set-menu-bar! (menu-bar (bar-menu "&File" open-chosen choose up refresh)
                           (bar-menu "&Edit" copy-path)
                           (bar-menu "&View" (by 'by-name "By &Name" 'name) (by 'by-size "By &Size" 'size) (by 'by-date "By &Date Changed" 'date)
                                     menu-separator show-hidden)))
  (while-attached! files
    (lambda () (signal-observe! here (lambda (p) (set-window-title! window (title-of p))))))
  (look-into! (signal-peek top))
  (root-focus! (window-root window) files)
  window)

(module+ main
  (require racket/cmdline)
  (define start (command-line #:program "file-manager" #:args ([folder (find-system-path 'home-dir)]) folder))
  (unless (directory-exists? start) (raise-user-error 'file-manager "there is no folder ~a" start))
  (set-app-name! "File Manager")
  (void (open-file-manager start))
  (wait-for-windows))

(module+ test
  (require rackunit)
  (define (named name #:folder? [folder? #f] #:size [size 0] #:seconds [seconds 0]) (entry (build-path "/t" name) folder? size seconds))
  (test-case "folders first; by name without regard to case; the largest and the latest first"
    (define all (list (named "b" #:size 1 #:seconds 9) (named "Z" #:folder? #t #:size #f) (named "A" #:size 5 #:seconds 1) (named "c" #:size 5)))
    (define (in order) (map entry-name (sort all (entry<? order))))
    (check-equal? (in 'name) '("Z" "A" "b" "c"))
    (check-equal? (in 'size) '("Z" "A" "c" "b"))
    (check-equal? (in 'date) '("Z" "b" "A" "c")))
  (test-case "sizes"
    (check-equal? (map size-text '(#f 0 1 999 1000 1550 15500 2000000 3000000000)) '("" "0 bytes" "1 byte" "999 bytes" "1.0 KB" "1.5 KB" "15 KB" "2.0 MB" "3.0 GB")))
  (test-case "the way down to a folder"
    (define (p s) (string->path s))
    (check-equal? (way-down (p "/a") (p "/a/b/c")) (map p '("/a" "/a/b" "/a/b/c")))
    (check-equal? (way-down (p "/") (p "/a")) (map p '("/" "/a")))
    (check-equal? (way-down (p "/a") (p "/a")) (list (p "/a")))
    (check-false (way-down (p "/a") (p "/b")))
    (check-equal? (map plain '("/a/b/" "/a/../b" "/")) (map p '("/a/b" "/b" "/")))))
