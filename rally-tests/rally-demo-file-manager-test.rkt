#lang racket/base
;; File Manager (rally-demo/apps/file-manager.rkt) in a window of the headless host, over a temporary folder: the tree, the list,
;; the orders, a folder that is slow and one that cannot be read. How it sorts and writes sizes is tested in the module.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list racket/match racket/string "../rally/private/runtime/display-list.rkt" "../rally-demo/apps/file-manager.rkt" "../rally/private/windows/window.rkt" "../rally/private/entry/test-kit.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/tree/drag.rkt" "../rally/private/tree/element-author.rkt"
         "../rally/platform/files.rkt")

;; top: letters (old (attic (box.txt)), new.txt), pictures (empty), big.bin, a.txt, .hidden
(define (call-in-window proc #:read [read read-folder])
  (define top (make-temporary-directory))
  (define (file! size . parts) (define p (apply build-path top parts)) (make-parent-directory* p) (call-with-output-file p (lambda (o) (write-bytes (make-bytes size 65) o) (void))))
  (dynamic-wind
   (lambda ()
     (file! 3 "letters" "old" "attic" "box.txt") (file! 5 "letters" "new.txt")
     (make-directory (build-path top "pictures"))
     (file! 1500 "big.bin") (file! 1 "a.txt") (file! 1 ".hidden")
     (file-or-directory-modify-seconds (build-path top "a.txt") 0))
   (lambda ()
     (define w (open-file-manager top #:read read))
     (dynamic-wind void (lambda () (proc w top) (void)) (lambda () (window-close! w))))
   (lambda () (delete-directory/files top))))
(define-syntax-rule (with-files (w top option ...) body ...) (call-in-window (lambda (w top) body ...) option ...))

(define (names w role of) (map (lambda (h) (accessibility-node-name (handle-node h))) (find-all (find w #:role role #:name of) #:role (if (eq? role 'tree) 'tree-item 'list-item))))
(define (files w) (names w 'list "Files"))
(define (folders w) (names w 'tree "Folders"))
(define (file w name) (find (find w #:role 'list #:name "Files") #:name (regexp (string-append "^" (regexp-quote name)))))
(define (folder w name) (find (find w #:role 'tree #:name "Folders") #:name name))
(define (says? w text) (pair? (find-all w #:role 'label #:name text)))
(define (until w what done?) (wait-until w done? #:what what))
(define (starts? names . starts)
  (and (= (length names) (length starts)) (andmap (lambda (n s) (regexp-match? (string-append "^" (regexp-quote s)) n)) names starts)))
(define (choose! w menu item)
  (click! (find w #:role 'menu-item #:name menu))
  (click! (find (find w #:role 'menu) #:name item)))

;; the texts that an element draws itself
(define (drawn-texts el)
  (let loop ([ops (element-display-list el)])
    (append-map (match-lambda
                  [(list 'text (list (list (list runs _ ...) ...) _ ...) _ ...) (list (string-append* runs))]
                  [(list (or 'clip 'translate) _ ... inner) (loop inner)]
                  [_ '()])
                ops)))

(test-case "the folder given: its folders in the tree, all of it in the list"
  (with-files (w top)
    (until w "the first folder" (lambda () (says? w "4 items")))
    (check-true (starts? (files w) "letters" "pictures" "a.txt" "big.bin"))
    (check-equal? (cdr (folders w)) '("letters" "pictures"))
    (define drawn (drawn-texts (handle-element (find w #:role 'tree #:name "Folders"))))
    (check-not-false (member "letters" drawn) (format "the names can be read: ~s" drawn))
    (check-not-false (member "pictures" drawn))))

(test-case "a double click goes into a folder, and the tree shows the way; Enclosing Folder comes back"
  (with-files (w top)
    (until w "the first folder" (lambda () (says? w "4 items")))
    (click! (file w "letters") #:clicks 2)
    (until w "letters" (lambda () (says? w "2 items")))
    (press! w 'down) (press! w 'enter)
    (until w "old" (lambda () (starts? (files w) "attic")))
    (check-equal? (cdr (folders w)) '("letters" "old" "pictures") "the focus stayed in the list")
    (press! w '(meta up)) (press! w '(meta up))
    (check-true (says? w "4 items"))
    (press! w '(meta up))
    (check-true (says? w "4 items") "not above the folder at the top")))

(test-case "the tree goes to a folder, and opens one"
  (with-files (w top)
    (until w "the first folder" (lambda () (says? w "4 items")))
    (click! (folder w "pictures"))
    (until w "an empty folder" (lambda () (says? w "0 items")))
    (press! w 'up) (press! w 'right)
    (until w "what is in letters" (lambda () (equal? (cdr (folders w)) '("letters" "old" "pictures"))))
    (check-true (starts? (files w) "old" "new.txt"))))

(test-case "other orders, hidden files, and what is said of the file chosen"
  (with-files (w top)
    (until w "the first folder" (lambda () (says? w "4 items")))
    (define (by-size) (find (find w #:role 'list #:name "Files") #:role 'column-header #:name "Size"))   ; the folders have a size too
    (click! (by-size))
    (check-true (starts? (files w) "letters" "pictures" "a.txt" "big.bin"))
    (click! (by-size))
    (check-true (starts? (files w) "letters" "pictures" "big.bin" "a.txt"))
    (click! (file w "big.bin"))
    (check-true (says? w "big.bin, 1.5 KB"))
    (choose! w "View" "Show Hidden Files")
    (check-equal? (length (files w)) 5)
    (press! w '(meta #\c))
    (check-equal? (wait-for-answer request-clipboard-text) (path->string (simplify-path (build-path top "big.bin"))))))

(test-case "a double click opens a document, and says why it does not run a program"
  (define-values (system said) (make-test-files-backend))        ; a stand-in: nothing is opened
  (parameterize ([current-files-backend system])
    (with-files (w top)
      (display-to-file "" (build-path top "tool.jar"))
      (until w "the first folder" (lambda () (or (says? w "4 items") (says? w "5 items"))))
      (press! w '(meta #\r))
      (until w "the program too" (lambda () (says? w "5 items")))
      (click! (file w "tool.jar") #:clicks 2)
      (until w "the reason" (lambda () (says? w "tool.jar is a program, and is not run from here.")))
      (check-equal? (test-files-calls said) '())
      (click! (file w "a.txt") #:clicks 2)
      (until w "the call" (lambda () (pair? (test-files-calls said))))
      (check-equal? (test-files-calls said) (list (list 'open-file (simplify-path (build-path top "a.txt")))))
      (check-true (says? w "a.txt, 1 byte") "the reason went with the next choice")
      (press! w '(meta down))
      (until w "the second call" (lambda () (= (length (test-files-calls said)) 2))))))

(test-case "several files: said together, copied and dragged together; a drag of another file is of that one"
  (with-files (w top)
    (until w "the first folder" (lambda () (says? w "4 items")))
    (define (path name) (simplify-path (build-path top name)))
    (define (dragged name)
      ((property (handle-element (find w #:role 'list #:name "Files")) 'drag-row)
       (entry (path name) #f 0 0)))
    (click! (file w "a.txt"))
    (click! (file w "big.bin") #:mods '(shift))
    (check-true (says? w "2 of 4 chosen, 1.5 KB"))
    (press! w '(meta #\c))
    (check-equal? (wait-for-answer request-clipboard-text) (format "~a\n~a" (path "a.txt") (path "big.bin")))
    (check-equal? (drag-data-files (drag-dragged (dragged "big.bin"))) (map path->string (list (path "a.txt") (path "big.bin"))))
    (check-equal? (drag-data-files (drag-dragged (dragged "letters"))) (list (path->string (path "letters"))))
    (check-equal? (drag-actions (dragged "a.txt")) '(copy))
    (choose! w "Edit" "Select All")
    (check-true (says? w "4 of 4 chosen, 1.5 KB"))))

(test-case "Refresh shows what has changed since"
  (with-files (w top)
    (until w "the first folder" (lambda () (says? w "4 items")))
    (display-to-file "" (build-path top "later.txt"))
    (press! w '(meta #\r))
    (until w "the new file" (lambda () (says? w "5 items")))))

(test-case "a slow folder does not hold up the window, and its files come when they do"
  (define gate (make-semaphore))
  (define (slow path found!)          ; one file of letters comes, and the others when the gate opens
    (define left 1)
    (read-folder path (lambda (e)
                        (when (and (zero? left) (regexp-match? #rx"letters$" (path->string path))) (semaphore-wait gate))
                        (set! left 0)
                        (found! e))))
  (with-files (w top #:read slow)
    (until w "the first folder" (lambda () (says? w "4 items")))
    (click! (folder w "letters"))
    (until w "the first of its files" (lambda () (= (length (files w)) 1)))
    (check-true (says? w "Reading…"))
    (click! (folder w "pictures"))
    (until w "the other folder" (lambda () (says? w "0 items")))
    (click! (folder w "letters"))
    (semaphore-post gate)
    (until w "the slow one" (lambda () (starts? (files w) "old" "new.txt")))))

(test-case "a folder that cannot be read says so, and the window goes on"
  (define (locked path found!) (if (regexp-match? #rx"letters$" (path->string path)) (error "no") (read-folder path found!)))
  (with-files (w top #:read locked)
    (until w "the first folder" (lambda () (says? w "4 items")))
    (click! (folder w "letters"))
    (until w "the news" (lambda () (says? w "This folder cannot be read.")))
    (press! w '(meta up))
    (check-true (says? w "4 items"))))
