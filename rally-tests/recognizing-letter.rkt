#lang rally
;; A letter in which the clients there are become links, for rally-recognizers-test.rkt (rally #698)
(require rally/objects)
(state clients '("Ada"))
(state called "nobody")

(window "Letter" #:width 360 #:height 240
  ;; a recognizer looks on a thread of its own, where no state can be read: it gets the clients of now, and is made again when they change
  (column #:recognizers (let ([known clients]) (list (recognizer known (lambda (name) (and (member name known) (string->symbol name))))))
          #:commands (list (command 'call "Call" #:takes (list (need symbol? "Whom?")) #:run (lambda (c) (set! called (symbol->string c)))))
    (text-area "Ask Ada or Ben." #:key 'letter #:name "Letter")
    (text (string-append "Called: " called))
    (button "Add Ben" #:action (lambda () (set! clients (append clients '("Ben")))))))
