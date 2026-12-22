#lang racket/base
;; File Manager: a tree of folders beside what is in the one chosen. It only looks: nothing here changes a file.
;; An example of data that comes slowly: a folder is read on a thread of its own, the tree and the list follow what has
;; come, and the window stays live however long a disk or a server takes.
;;
;;   racket demo/apps/file-manager.rkt [folder]      your home folder when none is given
;;
;; A double click opens a document in the program it belongs to, but never runs a program. A file can be dragged out of
;; the list, to a program that takes files.
(require racket/contract/base racket/file racket/list racket/match racket/path racket/set racket/string
         "../../action.rkt" "../../drag.rkt" "../../edit-menu.rkt" "../../element.rkt" "../../host/window.rkt" "../../item-source.rkt" "../../items.rkt" "../../layout.rkt" "../../menu-bar.rkt"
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

;; The columns of the list. An order is (cons column direction), as the list has it; folders come first in all of them.
(define columns '(("Name" #f) ("Size" 80 end) ("Changed" 150 end)))
(define by-name '(0 . ascending))
;; It compares what sort-key makes of an entry: its name is worked out once for a sort, not at each comparison.
(define (sort-key e) (cons (string-foldcase (entry-name e)) e))
(define ((key<? order) key-a key-b)
  (match-define (cons name-a a) key-a)
  (match-define (cons name-b b) key-b)
  (define (by what)
    (define-values (x y) (values (or (what a) -1) (or (what b) -1)))
    (cond [(= x y) (string<? name-a name-b)] [up? (< x y)] [else (> x y)]))
  (define up? (eq? (cdr order) 'ascending))
  (cond [(not (eq? (entry-folder? a) (entry-folder? b))) (entry-folder? a)]
        [else (case (car order)
                [(0) (if up? (string<? name-a name-b) (string>? name-a name-b))]
                [(1) (by entry-size)]
                [else (by entry-seconds)])]))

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
  (define current (signal #f))                   ; the path the keyboard is on in the list
  (define chosen (signal (set)))                 ; the paths chosen in it
  (define trouble (signal #f))                   ; why the last file did not open
  (define order (signal by-name))
  (define hidden-too? (signal #f))

  ;; ---- the folders read so far
  (define shown? (signal-map (lambda (all?) (lambda (e) (or all? (not (hidden? e))))) hidden-too?))
  (define less? (signal-map key<? order))
  (define places (make-hash))
  (define (place-of path)
    (hash-ref! places path
               (lambda ()
                 (define entries (mutable-items))
                 (define some (items-filter shown? entries))
                 (place entries (items-sort (key<? by-name) (items-filter entry-folder? some) #:key sort-key) (items-sort less? some #:key sort-key) (signal 'unread)))))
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
      (signal-set! current #f)
      (choose-entries! (set))
      (signal-set! here path)))
  (define (look-into! path)
    (signal-set! open (hash path #t))
    (signal-set! top path)
    (go! path))
  (define (parent-of path)
    (define way (way-down (signal-peek top) path))
    (and way (pair? (cdr way)) (list-ref way (- (length way) 2))))
  (define (files-here)             ; what is computed from them follows them
    (define files (place-files (place-of (signal-ref here))))
    (signal-ref (items-revision files))
    files)
  ;; Made once for what the folder holds, so that a key in the list costs the same however much that is.
  (define by-path (computed (lambda () (for/hash ([e (in-list (items->list (files-here)))]) (values (entry-path e) e)))))
  (define (chosen-entries)         ; in no order
    (define paths (signal-ref chosen))
    (if (set-empty? paths) '() (filter values (for/list ([p (in-set paths)]) (hash-ref (signal-ref by-path) p #f)))))
  (define (chosen-in-order) (sort (chosen-entries) (signal-peek less?) #:key sort-key #:cache-keys? #t))

  (define (choose-entries! paths)
    (signal-set! trouble #f)
    (signal-set! chosen paths))
  (define (open-entry! e)
    (define path (entry-path e))
    (cond [(entry-folder? e) (go! path)]
          [else
           (signal-set! trouble #f)
           (define (say why) (call-soon (lambda () (when (equal? (signal-peek current) path) (signal-set! trouble (format why (file-name-from-path path)))))))
           (thread (lambda ()          ; the system may take seconds to answer
                     (with-handlers ([exn:fail? (lambda (_) (say "~a could not be opened."))])
                       (if (runs-when-opened? path) (say "~a is a program, and is not run from here.") (open-file path)))))
           (void)]))

  ;; ---- commands
  (define open-chosen
    (action 'open "&Open" #:keys '((meta down)) #:enabled? (computed (lambda () (= (length (chosen-entries)) 1)))
            #:run (lambda () (open-entry! (car (chosen-entries))))))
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
            #:run (lambda ()
                    (define paths (map entry-path (chosen-in-order)))
                    (set-clipboard-text! (string-join (map path->string (if (null? paths) (list (signal-peek here)) paths)) "\n")))))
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
               #:columns columns #:sorted order #:on-sort (lambda (column direction) (signal-set! order (cons column direction)))
               #:source (signal-map (lambda (path)
                                      (list-source (place-files (place-of path))
                                                   #:label entry-name #:key entry-path
                                                   #:icon (lambda (e) (if (entry-folder? e) 'folder 'document))
                                                   #:cells (lambda (e) (list (size-text (entry-size e)) (date-text (entry-seconds e))))))
                                    here)
               #:empty (signal-map (lambda (news) (or news "Nothing here")) news)
               #:selection 'many #:selected current #:on-select (lambda (e) (signal-set! current (entry-path e)))
               #:selected-keys chosen #:on-select-keys choose-entries!
               #:on-activate open-entry!
               #:drag-row (lambda (e)         ; all that are chosen, when it is one of them
                             (define es (chosen-in-order))
                             (define paths (map entry-path (if (member e es) es (list e))))
                             (drag (drag-data #:text (string-join (map path->string paths) "\n") #:files paths) #:actions '(copy)))))
  (define about
    (computed (lambda ()
                (define n (items-count (files-here)))
                (define es (chosen-entries))
                (define size (size-text (for/fold ([all #f]) ([e (in-list es)] #:when (entry-size e)) (+ (or all 0) (entry-size e)))))
                (define what
                  (match es
                    ['() (format "~a ~a" n (if (= n 1) "item" "items"))]
                    [(list e) (entry-name e)]
                    [_ (format "~a of ~a chosen" (length es) n)]))
                (or (signal-ref news) (signal-ref trouble) (if (equal? size "") what (string-append what ", " size))))))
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
                           (bar-menu "&Edit" copy-path (edit-menu #:commands '(select-all)))
                           (bar-menu "&View" show-hidden)))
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
  (test-case "folders first; by name without regard to case, by size, by date, and the other way round"
    (define all (list (named "b" #:size 1 #:seconds 9) (named "Z" #:folder? #t #:size #f) (named "A" #:size 5 #:seconds 1) (named "c" #:size 5)))
    (define (in order) (map entry-name (sort all (key<? order) #:key sort-key)))
    (check-equal? (in by-name) '("Z" "A" "b" "c"))
    (check-equal? (in '(0 . descending)) '("Z" "c" "b" "A"))
    (check-equal? (in '(1 . descending)) '("Z" "A" "c" "b"))
    (check-equal? (in '(1 . ascending)) '("Z" "b" "A" "c"))
    (check-equal? (in '(2 . descending)) '("Z" "b" "A" "c")))
  (test-case "sizes"
    (check-equal? (map size-text '(#f 0 1 999 1000 1550 15500 2000000 3000000000)) '("" "0 bytes" "1 byte" "999 bytes" "1.0 KB" "1.5 KB" "15 KB" "2.0 MB" "3.0 GB")))
  (test-case "the way down to a folder"
    (define (p s) (string->path s))
    (check-equal? (way-down (p "/a") (p "/a/b/c")) (map p '("/a" "/a/b" "/a/b/c")))
    (check-equal? (way-down (p "/") (p "/a")) (map p '("/" "/a")))
    (check-equal? (way-down (p "/a") (p "/a")) (list (p "/a")))
    (check-false (way-down (p "/a") (p "/b")))
    (check-equal? (map plain '("/a/b/" "/a/../b" "/")) (map p '("/a/b" "/b" "/")))))
