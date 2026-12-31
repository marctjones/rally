#lang racket/base
;; The gallery's page of live reload: a small program to edit beside the program as it runs. Saving writes it to a file and
;; loads it again (reload.rkt), as racket -l- rally/live does for an application at each save in an editor.
(require racket/contract/base racket/file racket/list racket/runtime-path racket/string
         "page.rkt" "../../rally/element.rkt" "../../rally/main.rkt" "../../rally/dev.rkt" "../../rally/editor.rkt")
(provide (contract-out [live-pages (listof page?)]))

(define-runtime-path rally "../../rally/private")

(define program #<<END
(provide greeting)

(define (greeting)
  (define name (signal ""))
  (define waves (signal 0))
  (column #:gap 8 #:align 'start
    (text "Who is there?" #:key 'title)
    (text-field name #:key 'name #:name "Your name" #:width 200
                #:on-change (lambda (s) (signal-set! name s)))
    (button "Wave" #:key 'wave
            #:action (lambda () (signal-update! waves add1)))
    (text #:key 'waves
          (signal-map (lambda (n) (format "Waved ~a times" n)) waves))))

END
  )

;; The module that a text shown is the body of. What it requires is put before it on its first line, so lines have the
;; numbers they have on the page.
(define (module-text body)
  (define (file name) (format "(file ~s)" (path->string (simplify-path (build-path rally name)))))
  (format "#lang racket/base (require ~a) ~a"
          (string-join (map file '("tree/signal.rkt" "mechanisms/layout.rkt" "runtime/reload.rkt" "controls/simple.rkt" "elements/text-field.rkt")))
          body))
(define (write-program! dir text)
  (make-directory* dir)
  (display-to-file (module-text text) (build-path dir "greeting.rkt") #:exists 'truncate)
  (display-to-file (module-text "(require \"greeting.rkt\") (provide app) (define (app) (reloadable 'greeting (greeting)))")
                   (build-path dir "app.rkt") #:exists 'truncate))

;; The first line of the message, with the line of the program in place of the file.
(define (what-is-wrong e)
  (regexp-replace #rx"^.*greeting[.]rkt:([0-9]+):[0-9]+: " (first (string-split (exn-message e) "\n")) "Line \\1: "))

(define (live-view)
  (define dir (make-temporary-directory "rally-live-~a"))
  (define document (signal (text-document program)))
  (define said (signal "Change the words, then save."))
  (write-program! dir program)
  (live-require (build-path dir "app.rkt"))
  (define running (parameterize ([current-live-redefinition? #t]) ((dynamic-require (build-path dir "app.rkt") 'app))))
  (define (save!)
    (write-program! dir (editor-state-string (signal-peek document)))
    ;; what is wrong with the program is said here, and is no error of the gallery's
    (define r (parameterize ([current-invoker (lambda (thunk default _i) (with-handlers ([exn:fail? (lambda (e) default)]) (thunk)))])
                (rally-reload!)))
    (signal-set! said
                 (cond [(pair? (reloaded-problems r))
                        (string-append "The old program stays. " (what-is-wrong (first (reloaded-problems r))))]
                       [(null? (reloaded-files r)) "This is the program that is running."]
                       [else "Loaded. What you typed and counted is still there."])))
  (define (put-back!) (signal-set! document (text-document program)) (save!))
  (define (code! step!)
    (step!)
    (define-values (back forward files) (code-changes))
    (signal-set! said (if (null? files) "What runs is what was saved last." "What runs is not what was saved last.")))
  (define all
   (column #:grow 1 #:gap 8
     (row #:grow 1 #:gap 16
          (text-view document #:key 'program #:name "Program" #:grow 1 #:words 'programmer #:font (text-style-font (theme-font light-theme) (text-style #:family 'code))
                     #:on-change (lambda (new _) (signal-set! document new)))
          (column #:width 240 #:gap 8 (text "The program, running" #:style-class 'subtitle) running))
     (row #:gap 8 #:align 'center
          (button "Save" #:key 'save #:style-class 'accent #:action save!)
          (button "Put back" #:key 'back #:action put-back!)
          (button "Undo save" #:key 'undo #:action (lambda () (code! undo-code-change!)))
          (button "Redo save" #:key 'redo #:action (lambda () (code! redo-code-change!)))
          (button "Look at its steps" #:key 'steps #:tooltip "The inspector, with what the program did: go back through it on the page Changes"
                  #:action (lambda () (record-changes! #t) (open-inspector (element-root-of running) #:at running)))
          (text said #:key 'said #:live 'polite #:grow 1))))
  (while-attached! all
   (lambda () (lambda () (delete-directory/files dir #:must-exist? #f)))))

;; Puts text in place of from in the program, and saves.
(define (change! hl el from to)
  (define view (part el 'program))
  (define at (caar (regexp-match-positions (regexp-quote from) (editor-state-string (text-view-document view)))))
  (text-view-select! view at (+ at (string-length from)))
  (focus-on! hl view)
  (type! hl to)
  (click! hl (part el 'save)))

(define live
  (page 'live "Live reload" #:icon 'arrow-redo #:about "Edit a program while it runs, keep what you typed in it, and go back through its code and its steps."
        #:view live-view
        #:checks
        (list
         (check "a saved change shows, and what was typed and counted stays"
                (lambda (hl el)
                  (focus-on! hl (part el 'name)) (type! hl "Ada")
                  (click! hl (part el 'wave)) (click! hl (part el 'wave))
                  (change! hl el "Who is there?" "Come in!")
                  (expect "the title" (said el 'title) "Come in!")
                  (expect "the name" (text-field-text (part el 'name)) "Ada")
                  (expect "the count" (said el 'waves) "Waved 2 times")))
         (check "a save is undone and done again, and what was typed stays"
                (lambda (hl el)
                  (focus-on! hl (part el 'name)) (type! hl "Ada")
                  (change! hl el "Who is there?" "Come in!")
                  (click! hl (part el 'undo))
                  (expect "the title before" (said el 'title) "Who is there?")
                  (expect "the name" (text-field-text (part el 'name)) "Ada")
                  (expect "says so" (said el 'said) "What runs is not what was saved last.")
                  (click! hl (part el 'redo))
                  (expect "the title" (said el 'title) "Come in!")))
         (check "a function that is changed is the one that runs next"
                (lambda (hl el)
                  (change! hl el "add1" "sub1")
                  (click! hl (part el 'wave))
                  (expect "the count" (said el 'waves) "Waved -1 times")))
         (check "a program that does not load leaves the old one running, and says why"
                (lambda (hl el)
                  (change! hl el "add1" "add-one")
                  (expect "says so" (said el 'said) "The old program stays. Line 11: add-one: unbound identifier")
                  (click! hl (part el 'wave))
                  (expect "still runs" (said el 'waves) "Waved 1 times")
                  (click! hl (part el 'back))
                  (expect "as it was" (said el 'said) "This is the program that is running.")
                  (expect "the count" (said el 'waves) "Waved 1 times"))))))

(define live-pages (list live))
