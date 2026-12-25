#lang racket/base
;; The gallery's page of a window read as one text (rally #446): a form at one side, and at the other what the window says of it.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/element.rkt")
(provide (contract-out [window-text-pages (listof page?)]))

(define guests (for/list ([i 400]) (format "Guest ~a" (add1 i))))

(define (window-text-view)
  (define document (signal (text-document "Press Read.") #:equal? eq?))
  (define said (signal ""))
  (define last-read (signal #f))
  (define all? (signal #f))
  (define form
    (column #:key 'form #:role 'group #:name "The form" #:gap 8 #:width 300
            (text "The party" #:style-class 'subtitle)
            (text-field "Ada Lovelace" #:key 'name #:name "Host")
            (text-field "secret" #:name "Password" #:obscured? #t)
            (checkbox "Outside, if it is dry" #:checked? #t)
            (list-view #:key 'guests #:name "Guests" #:grow 1 #:columns '(("Guest" #f) ("Chair" 80 end))
                       #:source (list-source guests #:cells (lambda (g) (list (last (string-split g))))))))
  ;; What the form's part of the window says: the text of the whole window, cut to what stands from the form's first line to its last.
  (define (read!)
    (define t (root->text (element-root-of form) #:rows (if (signal-peek all?) 'all 'shown)))
    (define range (root-text-range t (element-id form)))
    (signal-set! last-read (cons t (car range)))
    (signal-set! document (text-document (substring (root-text-string t) (car range) (cdr range)))))
  ;; what the control at the caret is
  (define (tell! state)
    (define t (signal-peek last-read))
    (when t
      (define at (+ (cdr t) (sel-range-head (selection-main (editor-state-selection state)))))
      (define there (filter text-place-name (root-text-at (car t) at)))
      (signal-set! said (if (null? there) "" (format "~a, ~a" (text-place-name (last there)) (text-place-role (last there)))))))
  (row #:gap 16 #:grow 1
       form
       (column #:gap 8 #:grow 1
               (row #:gap 8 #:align 'center
                    (button "Read" #:key 'read #:style-class 'accent #:action read!)
                    (checkbox "Rows out of view too" #:key 'all #:checked? all? #:on-change (lambda (on?) (signal-set! all? on?)))
                    (text said #:key 'said #:style-class 'secondary))
               (text-view document #:key 'text #:name "What the window says" #:grow 1 #:on-change (lambda (new _) (signal-set! document new) (tell! new))))))

(define (read-there el) (editor-state-string (text-view-document (part el 'text))))

(define window-text
  (page 'window-text "A window as text" #:icon 'document
        #:about "What a window says, as one text: for a search, a command that copies all of a dialog, or a model that reads the screen. Click in the text to see which control is there."
        #:view window-text-view
        #:checks
        (list
         (check "names, values and rows are read, and a password is not"
                (lambda (hl el)
                  (click! hl (part el 'read))
                  (define lines (string-split (read-there el) "\n"))
                  (expect "the first lines" (take lines 7)
                          '("The form" "The party" "Host: Ada Lovelace" "Password" "[x] Outside, if it is dry" "Guests" "Guest\tChair"))
                  (expect "a row in view" (and (member "Guest 1\t1" lines) #t) #t)
                  (expect "none out of view" (member "Guest 400\t400" lines) #f)))
         (check "the rows out of view are read when they are asked for"
                (lambda (hl el)
                  (click! hl (part el 'all)) (click! hl (part el 'read))
                  (expect "the last row" (last (string-split (read-there el) "\n")) "Guest 400\t400")))
         (check "what is typed in the form is there when it is read again"
                (lambda (hl el)
                  (focus-on! hl (part el 'name)) (type! hl "Bo")
                  (click! hl (part el 'read))
                  (expect "the host" (and (regexp-match? #rx"Host: [^\n]*Bo" (read-there el)) #t) #t))))))

(define window-text-pages (list window-text))
