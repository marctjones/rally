#lang racket/base
;; Rally's own words (layer 0; rally #254): every word that Rally itself shows, or tells a screen reader, is in this one
;; table, so that an application can say them in the language it speaks. All others are the application's own.
;;
;;   (word 'cut)               "Cut"
;;   (word 'quit "Notes")      "Quit Notes": where the text has ~a, what is given goes in
;;   (current-words)           a parameter: a table from a word's name to its text, for the words that are to be others.
;;                             A name it has not is said in English
;;   english-words             all of them, in English
;;
;; Set the parameter before the first window opens: a window's own thread takes it over from there.
(require racket/contract/base racket/string)
(provide (contract-out
          [english-words words/c]
          [words/c flat-contract?]
          [current-words (parameter/c words/c)]
          [word (->i ([name (lambda (v) (hash-has-key? english-words v))])
                     ([what (name) (lambda (v) (and (string? v) (takes-one? (hash-ref english-words name))))])
                     [_ string?])]))

(define english-words
  (hasheq
   ;; the editing commands
   'undo "Undo" 'redo "Redo" 'cut "Cut" 'copy "Copy" 'paste "Paste" 'select-all "Select All"
   ;; the application menu on macOS, of an application's name
   'hide "Hide ~a" 'quit "Quit ~a"
   ;; what only a screen reader says
   'menu-bar "Menu bar" 'cell-contents "Cell contents" 'percent "~a%"
   ;; keys, as a menu shows them
   'control "Ctrl" 'alt "Alt" 'shift "Shift"
   'enter "Enter" 'escape "Esc" 'tab "Tab" 'backspace "Backspace" 'delete "Del" 'insert "Ins" 'space "Space"
   'home "Home" 'end "End" 'page-up "PgUp" 'page-down "PgDn" 'left "Left" 'right "Right" 'up "Up" 'down "Down"))

(define (takes-one? text) (regexp-match? #rx"~a" text))
(define words/c
  (flat-named-contract
   'words/c
   (lambda (v)
     (and (hash? v) (immutable? v)
          (for/and ([(name text) (in-hash v)])
            (define english (hash-ref english-words name #f))
            (and english (string? text) (eq? (takes-one? text) (takes-one? english))))))))

(define current-words (make-parameter english-words))
(define (word name [what #f])
  (define text (hash-ref (current-words) name (lambda () (hash-ref english-words name))))
  (if what (string-replace text "~a" what) text))

(module+ test
  (require rackunit)
  (check-equal? (word 'cut) "Cut")
  (check-equal? (word 'quit "a~ab") "Quit a~ab")
  (parameterize ([current-words (hasheq 'cut "Ausschneiden" 'quit "~a beenden")])
    (check-equal? (list (word 'cut) (word 'copy) (word 'quit "Notes")) '("Ausschneiden" "Copy" "Notes beenden")))
  (check-false (words/c (hasheq 'cutt "Cut")) "no such word")
  (check-false (words/c (hasheq 'quit "Beenden")) "it has to say what is quit"))
