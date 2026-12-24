#lang racket/base
;; Notepad (rally-demo/apps/notepad.rkt) in a window of the headless host, used as a person uses it: the menus, the keys, the
;; dialogs and the files on disk.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list "../rally-demo/apps/notepad.rkt" "../rally/private/windows/window.rkt" "../rally/private/entry/test-kit.rkt" (only-in "../rally/private/tree/keys.rkt" current-key-os) "../rally/private/mechanisms/accessibility.rkt")

(define dir (make-temporary-file "rally-notepad-~a" 'directory))
(define (file name) (build-path dir name))
(define (file-with name bytes) (define p (file name)) (call-with-output-file p #:exists 'truncate (lambda (out) (write-bytes bytes out))) p)

;; What the person answers, and what they were asked, newest first.
(define asked '())
(define (answering answer thunk)
  (set! asked '())
  (parameterize ([current-choice-answer (lambda (message buttons) (set! asked (cons message asked)) (index-of buttons answer))])
    (thunk)))
(define (choosing path thunk)
  (parameterize ([current-file-choice (lambda (mode title directory name filters multiple?) (and path (list path)))]) (thunk)))
(define (turns) (for ([_ 8]) (run-host-step!)))

(define-syntax-rule (with-notepad (w path) body ...)
  (let ([w (open-notepad path)])
    (turns)
    (dynamic-wind void (lambda () body ... (void)) (lambda () (window-close! w)))))
(define (title-of w) ((headless-control) 'title (last ((headless-control) 'windows))))
(define (says? w text) (pair? (find-all w #:role 'label #:name text)))
(define (contents w)          ; what Copy takes after Select All
  (define editor (find w #:name "Text"))
  (press! editor '(meta #\a)) (press! editor '(meta #\c)) (turns)
  (wait-for-answer request-clipboard-text))
(define (choose! w menu item)
  (click! (find w #:role 'menu-item #:name menu))
  (click! (find (find w #:role 'menu) #:name item))
  (turns))

(test-case "the title says that there is something to save, until it is undone"
  (with-notepad (w #f)
    (check-equal? (title-of w) "Untitled")
    (type! w "ab") (turns)
    (check-equal? (title-of w) "\u2022 Untitled")
    (check-true (says? w "Line 1, column 3"))
    (press! w '(meta #\z)) (turns)
    (check-equal? (title-of w) "Untitled")))

(test-case "closing asks about changes, and Save asks for a name"
  (with-notepad (w #f)
    (type! w "keep me")
    (answering "Cancel" (lambda () (headless-close-box! w) (turns)))
    (check-equal? asked '("Save the changes to \u201CUntitled\u201D?"))
    (check-false (window-closed? w))
    (choosing #f (lambda () (answering "Save" (lambda () (headless-close-box! w) (turns)))))
    (check-false (window-closed? w) "no name was chosen, so nothing is lost")
    (choosing (file "kept.txt") (lambda () (answering "Save" (lambda () (headless-close-box! w) (turns)))))
    (check-true (window-closed? w))
    (check-equal? (file->string (file "kept.txt")) "keep me"))
  (with-notepad (w (file "kept.txt"))
    (type! w "x")
    (answering "Don\u2019t Save" (lambda () (headless-close-box! w) (turns)))
    (check-true (window-closed? w))
    (check-equal? (file->string (file "kept.txt")) "keep me")))

(test-case "New and Open ask first, and start with nothing to undo"
  (define other (file-with "other.txt" #"other"))
  (with-notepad (w #f)
    (type! w "draft")
    (answering "Cancel" (lambda () (choose! w "File" "New")))
    (check-equal? (contents w) "draft")
    (choosing other (lambda () (answering "Don\u2019t Save" (lambda () (press! w '(meta #\o)) (turns)))))
    (check-equal? (contents w) "other")
    (check-equal? (title-of w) "other.txt")
    (press! w '(meta #\z)) (turns)
    (check-equal? (contents w) "other")
    (answering #f (lambda () (choose! w "File" "New")))
    (check-equal? asked '() "nothing to save, so nothing to ask")
    (check-equal? (title-of w) "Untitled")))

(test-case "a file keeps its line ends, its byte order mark and its permissions"
  (define p (file-with "dos.txt" (bytes-append #"\357\273\277" #"one\r\ntwo\r\n")))
  (define link (file "link.txt"))
  (unless (eq? (system-type 'os) 'windows)
    (file-or-directory-permissions p #o600)
    (make-file-or-directory-link p link))
  (with-notepad (w (if (link-exists? link) link p))
    (check-true (says? w "Windows line ends"))
    (check-equal? (contents w) "one\ntwo\n")
    ;; to the start of the text, by the keys of the system the test runs on
    (press! (find w #:name "Text") (if (eq? (current-key-os) 'macosx) '(meta up) '(meta home))) (type! w "0") (press! w 'enter)
    (press! w '(meta #\s)) (turns)
    (check-equal? (file->bytes p) (bytes-append #"\357\273\277" #"0\r\none\r\ntwo\r\n"))
    (unless (eq? (system-type 'os) 'windows)
      (check-true (link-exists? link))
      (check-equal? (bitwise-and #o777 (file-or-directory-permissions p 'bits)) #o600))))

(test-case "a file with mixed line ends is written back as it was"
  (define p (file-with "mixed.txt" #"a\r\nb\nc"))
  (with-notepad (w p)
    (check-false (says? w "Windows line ends"))
    (type! w "x") (press! w '(meta #\s)) (turns)
    (check-equal? (file->bytes p) #"xa\r\nb\nc")))

(test-case "what is not text is not opened, and a save that fails loses nothing"
  (define p (file-with "picture.png" #"\211PNG\377\376"))
  (with-notepad (w #f)
    (type! w "mine") (press! w '(meta #\z))
    (choosing p (lambda () (answering "OK" (lambda () (press! w '(meta #\o)) (turns)))))
    (check-equal? asked '("\u201Cpicture.png\u201D cannot be opened."))
    (check-equal? (title-of w) "Untitled")
    (type! w "mine")
    (choosing (build-path dir "nowhere" "x.txt") (lambda () (answering "OK" (lambda () (press! w '(meta #\s)) (turns)))))
    (check-equal? asked '("\u201Cx.txt\u201D was not saved."))
    (check-equal? (title-of w) "\u2022 Untitled")
    (check-equal? (contents w) "mine")))

(test-case "Find goes round, both ways, and Escape goes back to the text"
  (with-notepad (w (file-with "find.txt" #"cat Cat dog cat"))
    (press! w '(meta #\f)) (type! w "cat")
    (define (place) (accessibility-node-name (handle-node (find w #:role 'label #:name #rx"^Line"))))
    (press! w 'enter) (check-true (says? w "1 of 3"))
    (press! w 'enter) (check-equal? (place) "Line 1, column 8 (3 selected)")
    (press! w '(meta #\g)) (press! w '(meta #\g)) (check-true (says? w "1 of 3"))
    (click! (find w #:role 'button #:name "Previous")) (check-true (says? w "3 of 3"))
    (click! (find w #:role 'checkbox #:name "Match case"))
    (click! (find w #:role 'button #:name "Next")) (check-true (says? w "1 of 2"))
    (press! (find w #:name "Find") '(meta #\a)) (type! w "cow") (press! w 'enter)
    (check-true (says? w "No match"))
    (press! w 'escape)
    (check-equal? (find-all w #:name "Find") '())
    (check-equal? (length (find-all w #:name "Text" #:states '(focused))) 1)))

(test-case "Replace takes them one at a time; Replace All is one step of undo"
  (with-notepad (w (file-with "replace.txt" #"a.b a.b a.b"))
    (press! w '(meta #\f)) (type! w "a.b") (press! w 'enter)
    (type! (find w #:name "Replace with") "xy")
    (click! (find w #:role 'button #:name "Replace"))
    (check-true (says? w "1 of 2"))
    (click! (find w #:role 'button #:name "Replace All"))
    (check-true (says? w "2 replaced"))
    (press! w '(meta #\z)) (turns)      ; with the focus where the click left it
    (check-equal? (contents w) "xy a.b a.b")
    (click! (find w #:role 'button #:name "Replace All"))
    (check-equal? (contents w) "xy xy xy")
    (press! w '(meta #\z))
    (check-equal? (contents w) "xy a.b a.b")))

(test-case "the View menu wraps, zooms and hides the status bar"
  (with-notepad (w #f)
    (choose! w "View" "Zoom In") (press! w '(meta #\=))
    (check-true (says? w "125%"))
    (press! w '(meta #\0))
    (check-true (says? w "100%"))
    (choose! w "View" "Fixed-Width Font") (choose! w "View" "Word Wrap") (choose! w "View" "Status Bar")
    (check-equal? (find-all w #:role 'toolbar #:name "Status") '())))

(test-case "F5 puts in the time and date"
  (with-notepad (w #f)
    (press! w 'f5)
    (check-regexp-match #rx"20[0-9][0-9]" (contents w))))

(delete-directory/files dir)
