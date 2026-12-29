#lang racket/base
;; The menu a text field and a text view have of their own, and the words Rally says itself (rally #254). Headless.
(require rackunit "pixels.rkt" racket/class racket/list racket/file racket/path racket/runtime-path
         "../rally/private/tree/action.rkt" "../rally/private/mechanisms/edit-menu.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/base/geom.rkt" "../rally/private/mechanisms/input.rkt" (only-in "../rally/private/tree/clipboard.rkt" current-clipboard memory-clipboard request-clipboard) "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/tree/semantics.rkt" "../rally/private/mechanisms/style.rkt" "../rally/private/drawing/theme.rkt" "../rally/private/base/words.rkt" "../rally/private/mechanisms/accessibility.rkt"
         "../rally/private/controls/menu.rkt" "../rally/private/controls/simple.rkt" "../rally/private/controls/toolbar.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/menu-strip.rkt" "../rally/private/mechanisms/menu-bar.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/elements/progress.rkt"
         "../rally/private/base/text-lib.rkt" (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless) "../rally/private/theme/default.rkt")

(define (show el #:theme [theme light-theme])
  (make-headless (column #:align 'stretch el (button "Elsewhere")) #:width 400 #:height 240 #:theme theme))
(define (with-clipboard proc)
  (parameterize ([current-clipboard (memory-clipboard "")]) (proc)))
;; what a paste would get: this clipboard answers at once
(define (clip) (define got 'none) (request-clipboard '(text) (lambda (form s) (set! got s))) got)
(define (right-press! hl el dx)
  (define b (element-absolute-bounds el))
  (root-pointer! (headless-root hl) 'pointer-down (+ (rect-x b) dx) (+ (rect-y b) 14) #:button 'right)
  (headless-frame! hl))
(define (opened hl) (let ([os (root-overlays (headless-root hl))]) (and (pair? os) (car os))))
(define (offered m) (for/list ([e (menu-entries m)]) (if (menu-item? e) (cons (menu-item-label e) (menu-item-enabled? e)) e)))
(define (choose! hl label)
  (define m (opened hl))
  (menu-activate! m (index-where (menu-entries m) (lambda (e) (and (menu-item? e) (equal? (menu-item-label e) label)))))
  (headless-frame! hl))
(define field-edges 12)   ; a press this far in is before the first letter

(test-case "a right press in a field offers the editing commands, each as the field can do it now"
  (with-clipboard
   (lambda ()
     (define f (text-field "one two"))
     (define hl (show f))
     (right-press! hl f field-edges)
     (check-equal? (offered (opened hl))
                   '(("Undo" . #f) ("Redo" . #f) separator ("Cut" . #f) ("Copy" . #f) ("Paste" . #t) separator ("Select All" . #t)))
     (choose! hl "Select All")
     (check-false (opened hl))
     (check-eq? (root-focused (headless-root hl)) f "the focus is back in the field")
     (right-press! hl f field-edges)   ; on the selection, which stays
     (choose! hl "Cut")
     (check-equal? (list (text-field-value f) (clip)) '("" "one two"))
     (right-press! hl f field-edges) (choose! hl "Paste")
     (check-equal? (text-field-value f) "one two")
     (right-press! hl f field-edges) (choose! hl "Undo")
     (check-equal? (text-field-value f) ""))))

(test-case "the selection shows while the menu about it is open; a press off it puts the caret there"
  (define f (text-field "one two"))
  ;; the part of the field above the pointer, which the menu does not cover; its shadow would show there
  (define hl (show f #:theme (theme-refine light-theme 'menu (element-style [shadow #f]))))
  (root-focus! (headless-root hl) f) (text-field-select-all! f) (headless-frame! hl)
  (define (top-of-field)
    (define px (make-bytes (* 4 200 13)))
    (get-argb-pixels (headless-picture hl) 0 0 200 13 px)
    px)
  (define before (top-of-field))
  (right-press! hl f field-edges)
  (check-true (has-state? f 'menu))
  (check-equal? (top-of-field) before)
  (headless-key! hl 'escape)
  (check-false (opened hl))
  (check-false (has-state? f 'menu))
  (check-true (has-state? f 'focused))
  (check-true (hash-ref (root-edits (headless-root hl)) 'copy))
  (right-press! hl f 300)
  (check-false (hash-ref (root-edits (headless-root hl) #:from f) 'copy)))

(test-case "a password can be put in and not taken out"
  (define f (text-field "secret" #:obscured? #t))
  (define hl (show f))
  (right-press! hl f field-edges)
  (check-equal? (map (lambda (e) (if (pair? e) (car e) e)) (offered (opened hl))) '("Paste" separator "Select All")))

(test-case "a text view offers what its keymap has, and one that is only read what leaves it as it is"
  (define (labels . args)
    (define v (keyword-apply text-view (if (null? args) '() (list (car args))) (if (null? args) '() (cdr args)) (list (text-document "some text"))))
    (define hl (show v))
    (right-press! hl v 20)
    (filter string? (map (lambda (e) (if (pair? e) (car e) e)) (offered (opened hl)))))
  (check-equal? (labels) '("Undo" "Redo" "Cut" "Copy" "Paste" "Select All"))
  (check-equal? (labels '#:read-only? #t) '("Copy" "Select All"))
  (check-equal? (labels '#:keymap (hash 'f5 'paste)) '("Paste")))

(test-case "#:context-menu adds to the menu, takes its place, or takes it away; a procedure may take the element"
  (define fixed #f)
  (define f (text-field "teh" #:context-menu
                        (lambda (el) (append (list (action 'the "the" #:run (lambda () (set! fixed el))) menu-separator) (edit-menu #:commands '(paste))))))
  (define hl (show f))
  (right-press! hl f field-edges)
  (check-equal? (map car (filter pair? (offered (opened hl)))) '("the" "Paste"))
  (choose! hl "the")
  (check-eq? fixed f)
  (define none (text-field "x" #:context-menu #f))
  (define hl2 (show none))
  (right-press! hl2 none field-edges)
  (check-false (opened hl2)))

(test-case "the Menu key opens it at the caret"
  (define f (text-field "one two three"))
  (define hl (show f))
  (root-focus! (headless-root hl) f) (headless-key! hl 'end) (headless-frame! hl)
  (define caret (root-caret-rect (headless-root hl)))
  (headless-key! hl 'menu)
  (check-= (rect-x (element-absolute-bounds (opened hl))) (rect-x caret) 1))

(test-case "Rally's words are the application's to say"
  (parameterize ([current-words (hasheq 'paste "Einfügen" 'select-all "Alles auswählen" 'percent "~a %")])
    (define f (text-field "x"))
    (define hl (show f))
    (right-press! hl f field-edges)
    (check-equal? (filter string? (map (lambda (e) (if (pair? e) (car e) e)) (offered (opened hl))))
                  '("Undo" "Redo" "Cut" "Copy" "Einfügen" "Alles auswählen"))
    (check-equal? (cdr (assq 'value-text (semantics-extras (element-semantics (progress #:value 1/2))))) "50 %")))

;; No other module may hold what a person is told: it would be English in every application. Such a text starts with a
;; capital; the messages of errors, which are for programmers, do not. The list of controls has code for a designer to put into a
;; program, whose words the person who writes the program changes there.
(define-runtime-path rally "../rally/private")
(test-case "no element or control has words of its own"
  (for* ([dir (in-list '("paint-kit" "elements" "controls" "description" "runtime"))] [p (in-list (directory-list (build-path rally dir) #:build? #t))]
         #:when (regexp-match? #rx"[.]rkt$" (path->string p)) #:unless (regexp-match? #rx"control-list[.]rkt$" (path->string p)))
    (define code (regexp-replace* #px"(?m:;[^\n]*$)" (file->string p) ""))
    (check-equal? (regexp-match* #px"\"[A-Z][a-z]{2,}[^\"]*\"" code) '() (path->string (file-name-from-path p)))))

(test-case "one list is the Edit menu, a toolbar and a context menu; what no element takes is grey"
  (with-clipboard
   (lambda ()
     (define commands (edit-menu))
     (define f (text-field "one two" #:context-menu commands))
     (define elsewhere (button "Elsewhere" #:key 'elsewhere))
     (define bar (toolbar commands))
     (define frame (menu-bar-frame (column bar f elsewhere) #:os 'unix #:bar (menu-bar (bar-menu "&Edit" commands))))
     (define hl (make-headless frame #:width 500 #:height 300 #:theme light-theme))
     (define r (headless-root hl))
     (define (edit-menu-opened)
       (headless-key! hl 'f10) (headless-key! hl 'down) (headless-frame! hl)
       (begin0 (filter pair? (offered (opened hl))) (headless-key! hl 'escape) (headless-key! hl 'escape)))
     (root-focus! r f) (headless-frame! hl)
     (check-equal? (edit-menu-opened) '(("Undo" . #f) ("Redo" . #f) ("Cut" . #f) ("Copy" . #f) ("Paste" . #t) ("Select All" . #t)))
     (define (tool title) (findf (lambda (b) (and (button? b) (equal? (button-text b) title))) (element-children bar)))
     (define (press! title)
       (define b (element-absolute-bounds (tool title)))
       (headless-click! hl (+ (rect-x b) 10) (+ (rect-y b) 10)))
     (press! "Select All") (press! "Cut")
     (check-equal? (list (text-field-value f) (clip)) '("" "one two"))
     (headless-key! hl #\z #:mods '(control))
     (check-equal? (text-field-value f) "one two")
     (root-focus! r elsewhere) (headless-frame! hl)
     (check-equal? (map cdr (edit-menu-opened)) '(#f #f #f #f #f #f)))))

(test-case "a text that may be styled offers its styles, those there with a mark, and pasting without any (#497)"
  (define v (text-view (text-document "some text") #:styled? #t #:width 300 #:height 100))
  (define hl (show v))
  (define (marks) (for/list ([e (in-list (menu-entries (opened hl)))] #:when (and (menu-item? e) (member (menu-item-label e) '("Paste as Plain Text" "Bold" "Italic"))))
                    (cons (menu-item-label e) (menu-item-check e))))
  (text-view-select! v 0 9)
  (right-press! hl v 20)
  (define plain (marks))
  (check-equal? (map car plain) '("Paste as Plain Text" "Bold" "Italic"))
  (choose! hl "Bold")
  (check-equal? (text-view-styles v) '(bold))
  (right-press! hl v 20)
  (define bold (marks))
  (check-not-equal? (assoc "Bold" bold) (assoc "Bold" plain))
  (check-equal? (cdr (assoc "Bold" plain)) (cdr (assoc "Italic" bold)) "and the other is as it was")
  (choose! hl "Bold")
  (check-equal? (text-view-styles v) '()))

(test-case "underline, strikethrough and code are in the menu, with a key where there is one (#551); links and headings are the program's (#635)"
  (define v (text-view (text-document "some text") #:styled? #t #:width 300 #:height 600))
  (define hl (show v))
  (text-view-select! v 0 9)
  (right-press! hl v 20)
  (define items (filter menu-item? (menu-entries (opened hl))))
  (define (item label) (findf (lambda (i) (equal? (menu-item-label i) label)) items))
  (define names (map word '(underline strike code)))
  (check-equal? (map menu-item-label (filter values (map item names))) names)
  (check-false (ormap item '("Link" "Heading 1")))
  (choose! hl (word 'strike))
  (check-equal? (text-view-styles v) '(strike)))

(test-case "one that is only read offers no styles, and a keymap only those it has (#497)"
  (define (labels . args)
    (define v (keyword-apply text-view '(#:keymap #:read-only? #:styled?) (append args '(#t)) (list (text-document "some text"))))
    (define hl (show v))
    (right-press! hl v 20)
    (filter string? (map (lambda (e) (if (pair? e) (car e) e)) (offered (opened hl)))))
  (check-equal? (labels (hash 'f5 'copy 'f6 'bold) #f) '("Copy" "Bold"))
  (check-equal? (labels (hash 'f5 'copy 'f6 'bold) #t) '("Copy")))
