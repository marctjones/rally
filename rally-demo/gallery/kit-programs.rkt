#lang racket/base
;; The gallery's page of what lets other programs and scripts use an application (rally #441, #443): rally-kit's door-control and scripting.
;; The door that a person opens there is a real one, to the gallery's own window: `racket -l- rally/door-mcp Gallery` gives it to a model.
(require racket/contract/base racket/list
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/element.rkt" "../../rally/main.rkt" "../../rally/door.rkt" "../../rally/door-tools.rkt" "../../rally-kit/door-control.rkt" "../../rally-kit/scripting.rkt" "../../rally-kit/console.rkt"
         (only-in "../../rally/editor.rkt" editor-state-string text-view? text-view-document) (only-in "../../rally/test.rkt" headless-frame! headless-key!))
(provide (contract-out [kit-program-pages (listof page?)] [gallery-windows (box/c (listof window?))]))

(define gallery-windows (box '()))     ; gallery.rkt puts its window here

(define scripts
  (example
   (define notes (signal '("Milk" "Bread")))
   (define commands
     (list (script-command 'notes (lambda () (signal-peek notes)) #:help "All the notes")
           (script-command 'add-note (lambda (s) (signal-update! notes (lambda (ns) (append ns (list (format "~a" s))))))
                           #:arguments '("words") #:help "Adds a note")))
   ;; an application starts with #:on? #f, or what the person chose the last time
   (define scripting (make-scripting "Notes" commands (lambda () (unbox gallery-windows)) #:on? #t))
   (column #:gap 10 #:align 'stretch
           (text #:key 'notes (signal-map (lambda (ns) (format "~a notes, the last: ~a" (length ns) (last ns))) notes))
           (column #:key 'console #:height 200 #:align 'stretch (scripting-panel scripting))
           (scripting-switch scripting))))

(define door
  (example
   (define motto (signal "Slow is smooth."))
   ;; a request of the application's own: a program may offer a text, and the person says yes or no
   (define offer
     (door-operation
      (door-tool "offer_motto" 'ask #:description "Offers the person a new motto for this page, and waits for the answer."
                 #:inputs (hasheq 'type "object" 'required '("text") 'properties (hasheq 'text (hasheq 'type "string" 'maxLength 80))))
      (lambda (input caller)
        (define answered (make-channel))
        (define new (hash-ref input 'text))
        (define gone? #f)
        (call-soon
         (lambda ()
           (ask-choice #f (format "Use “~a” as the motto?" new) '("Use It" "Leave It") #:default 1
                       (lambda (n) (when (and (eqv? n 0) (not gone?)) (signal-set! motto new))
                                   (thread (lambda () (channel-put answered (if (eqv? n 0) "It is used." "The person said no."))))))))
        (sync answered (wrap-evt (door-caller-gone caller) (lambda (_) (set! gone? #t) "Nobody waits for it."))))))
   (define outside (make-door-control "Gallery" (lambda () (unbox gallery-windows)) #:operations (list offer)))
   (column #:gap 10 #:align 'stretch
           (door-sign outside)
           (text (signal-map (lambda (m) (string-append "Motto: " m)) motto))
           (door-switch outside))))

(define entries
  (list (list 'scripts "Scripting" "Try (add-note \"Eggs\"), or (for ([n (range 3)]) (add-note n)). (help) lists the commands." scripts)
        (list 'door "Other programs" "Off until you say yes. Then a program of yours, such as an AI assistant's tools, may ask to use this window." door)))

(define programs-page
  (page 'kit-programs "Kit: scripts and programs" #:icon 'link #:about "A scripting prompt, and a door for other programs, from rally-kit, with their code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         ;; a command waits for the interface thread, which is at this check: rally-tests/rally-scripting-test.rkt calls those
         (check "a script is worked out, and its value shown"
                (lambda (hl el)
                  (define shown (part (show-example! hl el entries 'scripts) 'console))
                  (define console (findf text-view? (element-descendants shown)))
                  (click! hl console)
                  (for ([ch (in-string "(apply * '(6 7))")]) (headless-key! hl ch))
                  (headless-key! hl 'enter)
                  (wait-for hl "the value" (lambda () (regexp-match? #rx"\n42\n" (editor-state-string (text-view-document console)))))))
         (check "the door is closed until a person opens it"
                (lambda (hl el)
                  (define shown (show-example! hl el entries 'door))
                  (expect "switched on" (for/or ([e (in-list (element-descendants shown))]) (and (switch? e) (property e 'checked?))) #f)))
         (example-code-check entries))))

(define kit-program-pages (list programs-page))
