#lang racket/base
;; The gallery's page of an extension that nobody vouches for (rally #503): extension-letters.rkt, which runs in a program of its own that the
;; system holds. It adds a command to each client here, shows a view of its own, and may ask for a note to be added.
(require racket/contract/base racket/file racket/runtime-path
         "page.rkt" "kit-programs.rkt" "../../rally/main.rkt" "../../rally/element.rkt" "../../rally/objects.rkt" "../../rally/door.rkt" "../../rally/door-tools.rkt" "../../rally/extensions.rkt"
         "../../rally-kit/extension-control.rkt")
(provide (contract-out [extension-pages (listof page?)]))

(define-runtime-path extension-file "extension-letters.rkt")

(struct client (name city) #:transparent)
(define clients (list (client "Ada Birch" "Leeds") (client "Ben Okafor" "Cork") (client "Clara Voss" "Graz")))

(define (view)
  (define notes (signal '()))
  ;; What an extension may ask for is written as for a door. This one asks the person, and adds nothing by itself
  (define add-note
    (door-operation
     (door-tool "add_note" 'ask #:title "Add a note" #:description "Offers the person a note to keep."
                #:inputs (hasheq 'type "object" 'required '("text") 'properties (hasheq 'text (hasheq 'type "string" 'maxLength 200))))
     (lambda (input caller)
       (define answered (make-channel))
       (define gone? #f)
       (call-soon
        (lambda ()
          (ask-choice #f (format "Add this note from “~a”?" (door-caller-name caller)) '("Add" "Cancel") #:default 0 #:detail (hash-ref input 'text)
                      (lambda (n)
                        (define yes? (and (eqv? n 0) (not gone?)))
                        (when yes? (signal-update! notes (lambda (all) (cons (hash-ref input 'text) all))))
                        (thread (lambda () (channel-put answered (if yes? "It is in the notes." "You said no."))))))))
       (sync answered (wrap-evt (door-caller-gone caller) (lambda (_) (set! gone? #t) "Nobody waits for it."))))))
  (define letters
    (extension-offer (file->string extension-file) "Letters"      ; an application keeps answers by extension-digest, of the extension's folder
                     (lambda (may)
                       (start-extension extension-file #:name "Letters" #:operations (list add-note) #:may may #:patience 3
                                        #:kinds (list (shared-kind 'client client? client-name))))    ; a client's name, and not the city
                     #:operations (list add-note)))
  (define control (make-extension-control "the gallery" (lambda () (unbox gallery-windows)) (list letters)))
  (define running (extension-running control letters))
  (define commands (computed (lambda () (define e (signal-ref running)) (if e (signal-ref (extension-commands e)) '()))))
  (define all
    (column #:gap 12 #:padding 4 #:align 'stretch
            (text "An extension that somebody else wrote runs in a program of its own, which the system holds. Turn it on, then right-click a client: the command in the menu is the extension's."
                  #:wrap? #t #:style-class 'secondary)
            (extension-switches control)
            (column #:key 'clients #:gap 6 #:align 'start #:commands commands
                    (text "Clients" #:style-class 'heading)
                    (apply row #:gap 24 (for/list ([c (in-list clients)]) (text (client-name c) #:key (client-name c) #:presents c))))
            (extension-frame control letters)
            (text #:key 'notes #:wrap? #t (signal-map (lambda (all) (if (null? all) "No notes yet." (format "Newest note: ~a" (car all)))) notes))
            (text (or (extension-problem) "") #:wrap? #t)))
  (while-attached! all (lambda () (lambda () (extension-control-stop! control))))
  all)

(define extensions-page
  (page 'extensions "Extensions apart" #:icon 'lock-closed #:about "Code from somebody else in a program of its own: it shows a view, adds a command, and asks before it does anything."
        #:view view
        #:checks
        (list
         ;; the alert and the requests need a window: rally-tests/rally-kit-extension-test.rkt turns it on in one, and goes through all of it
         (check "nothing runs until a person turns it on"
                (lambda (hl el)
                  (expect "switched on" (for/or ([e (in-list (element-descendants el))]) (and (switch? e) (property e 'checked?))) #f)
                  (expect "commands" (property (part el 'clients) 'commands) '()))))))

(define extension-pages (list extensions-page))
