#lang racket/base
;; The gallery's page of what a program for notes needs of its texts: one that grows as it is written (rally #582), lists as they are typed (rally #571),
;; choices that do something (rally #625) and what was copied before (rally #517).
(require racket/contract/base racket/list racket/string
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/transfer.rkt" "../../rally/element.rkt"
         (only-in "../../rally/test.rkt" headless-frame! headless-key! root-focus! headless-root shortcut-mod))
(provide (contract-out [note-pages (listof page?)]))

(define grows
  (example
   (column #:gap 10
           (text-view (text-document "Write here. The note is as high as its text,\nuntil it is as high as it may be.") #:key 'note #:name "Note"
                      #:lines 'all #:max-height 160)
           (row #:gap 8 (button "Send" #:key 'send) (button "Discard")))))

(define items
  (example
   ;; "- ", "* " or "12. " at the start of a line, with what is before it, is a list's mark
   (define (list-marks doc from to)
     (for/list ([line (in-lines-of doc from to)]
                #:do [(define mark (regexp-match #px"^\\s*([-*]|\\d+[.])\\s+" (cdr line)))]
                #:when mark)
       (line-decoration (car line) #:wrap-prefix (wrap-under (string-length (first mark))))))
   (define (in-lines-of doc from to)      ; (cons start string) for each line that meets from..to
     (let loop ([n (rope-offset->line doc from)])
       (define start (rope-line->offset doc n))
       (cond [(or (> start to) (>= n (rope-line-count doc))) '()]
             [else (cons (cons start (rope-ref-string doc start (rope-line-end doc n))) (loop (add1 n)))])))
   (define trip
     (text-document (string-append "For the trip:\n"
                                   "- the tent, with its poles and pegs, and the large sheet that goes under it when the ground is wet\n"
                                   "- a stove\n"
                                   "10. Leave by nine, so that there is light enough to look for a place\n"
                                   "Text with no mark goes back to the edge, as this line does once it is too long for one row.")))
   (column #:align 'start (text-view trip #:key 'list #:name "Trip" #:lines 'all #:width 340 #:decorations list-marks))))

(define passages
  (example
   (define said (signal "Type ;a and choose"))
   (define (put! view from to s)
     (text-view-dispatch! view (make-transaction (text-view-document view) #:changes (list (list from to s)))))
   (define choices
     (list (completion ";address" "12 Mill Lane\nLeeds")
           ;; these two put in nothing by themselves: they are given the view and the ends of what was typed
           (completion ";again" (lambda (view from to)
                                  (define before (rope-ref-string (editor-state-text (text-view-document view)) 0 from))
                                  (put! view from to (last (string-split before "\n" #:trim? #f)))))
           (completion ";attach" (lambda (view from to)
                                   (put! view from to "")
                                   (signal-set! said "Here a program would ask for a file")))))
   (define (offered doc at)
     (define typed (regexp-match #rx";[a-z]*$" (rope-ref-string (editor-state-text doc) (max 0 (- at 20)) at)))
     (define fitting (if typed (filter (lambda (c) (string-prefix? (completion-label c) (first typed))) choices) '()))
     (and (pair? fitting) (completions (- at (string-length (first typed))) fitting)))
   (column #:gap 8
           (text-view (text-document "Dear Ada,\n") #:key 'letter #:name "Letter" #:lines 6 #:completions offered)
           (text said #:key 'said #:live 'polite))))

(define copied
  (example
   (define before (signal '()))      ; the texts copied while this is shown, the newest first
   (define (remember! c)
     (define s (clip-ref c 'text))
     (when s (signal-update! before (lambda (all) (take-up-to 5 (cons s (remove s all)))))))
   (define (take-up-to n l) (if (> (length l) n) (take l n) l))
   (define shown
     (column #:gap 8
             (text-area "Select a word and copy it.\nThen another." #:key 'source #:name "Text to copy" #:lines 3)
             (text "Copied before")
             (list-view (signal-map list-source before) #:key 'before #:name "Copied before" #:height 110)))
   (while-attached! shown
     (lambda ()
       (define usual (current-clipboard))
       (current-clipboard (clipboard (clipboard-read usual)
                                     (lambda (c) ((clipboard-write usual) c) (remember! c))
                                     (clipboard-forms usual)))
       (lambda () (current-clipboard usual))))))

(define entries
  (list (list 'grows "A note that grows" "The view is as high as its text while there is room, and then it scrolls." grows)
        (list 'items "Lists as typed" "The marks are part of the text. The rows after an item's first start under its first word, however wide its mark is." items)
        (list 'passages "Choices that act" "A choice puts a text in, or runs something: one here writes the line before again, and one would ask for a file." passages)
        (list 'copied "What was copied" "A clipboard of the program's own passes everything on to the system's and sees each clip." copied)))

(define notes-page
  (page 'notes "Text: notes" #:icon 'edit #:about "What a program for notes needs of its texts: one that grows, lists as they are typed, choices that act and what was copied before."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "the note grows with its lines, up to a height"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'grows))
                  (define note (part x 'note))
                  (define (high) (size-h (element-size note)))
                  (define two (high))
                  (focus-on! hl note)
                  (for ([_ 2]) (headless-key! hl 'enter)) (headless-frame! hl)
                  (expect "higher" (> (high) two) #t)
                  (for ([_ 20]) (headless-key! hl 'enter)) (headless-frame! hl)
                  (expect "as high as it may be" (inexact->exact (high)) 160)))
         (check "a choice with a procedure runs it"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'passages))
                  (define letter (part x 'letter))
                  (define (choose! typed)
                    (type! hl typed)
                    (wait-for hl "the one that fits" (lambda () (let ([c (text-view-completions letter)]) (and c (null? (cdr (completions-choices c)))))))
                    (headless-key! hl 'enter) (headless-frame! hl))
                  (focus-on! hl letter)
                  (text-view-select! letter 10 10)
                  (choose! ";at")
                  (expect "said" (said x 'said) "Here a program would ask for a file")
                  (choose! ";ad")
                  (expect "a text" (editor-state-string (text-view-document letter)) "Dear Ada,\n12 Mill Lane\nLeeds")))
         (check "what is copied is listed, the newest first"
                (lambda (hl el)
                  (call-with-own-clipboard
                   (lambda ()
                     (define x (show-example! hl el entries 'copied))
                     (define source (part x 'source))
                     (focus-on! hl source)
                     (define mods (list (shortcut-mod)))
                     (headless-key! hl #\a #:mods mods) (headless-key! hl #\c #:mods mods) (headless-frame! hl)
                     (set-clipboard! (clip (as-text "from the program"))) (headless-frame! hl)
                     (expect "listed" (rows-count (list-view-rows (part x 'before))) 2)))))
         (example-code-check entries))))

(define note-pages (list notes-page))
