#lang racket/base
;; The gallery's pages of the text view, and of what assistive technology is told.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" (only-in "../../rally/test.rkt" accessibility-node-control accessibility-node-action-names accessibility-node-actions accessibility-node-children accessibility-node-id accessibility-node-name accessibility-node-role accessibility-node-states accessibility-node-value accessibility-node? accessibility-nodes headless-frame! headless-key! headless-root root-focus! root-pointer!) "../../rally/element.rkt")
(provide (contract-out [text-pages (listof page?)]))

;; ---- the text view ----------------------------------------------------------------------------------

(define line-count 20000)
(define sample
  (string-join
   (cons "# A long text, shown twice"
         (for/list ([i (in-range 2 (add1 line-count))])
           (case (modulo i 8)
             [(0) (format "## Part ~a" (quotient i 8))]
             [(1) ""]
             [(2) "Only the lines in view are laid out, so a text of any length opens at once and scrolls as a short one does, however long its paragraphs are."]
             [(3) "Words may be **strong**, or `code`, or a link such as https://racket-lang.org."]
             [(4) "(define (greet name) (string-append \"Hello, \" name))   ; a comment"]
             [else (format "Line ~a. The quick brown fox jumps over the lazy dog." i)])))
   "\n"))

;; What the page knows of its text: a style for each match, asked of the lines in view.
(define rules
  '((#px"^#{1,6} .*" . heading) (#px";.*$" . comment) (#px"\"[^\"\n]*\"" . string) (#px"https?://[^ )>]+[^ )>.]" . link)
    (#px"\\*\\*[^*\n]+\\*\\*" . strong) (#px"`[^`\n]+`" . code)))
(define (styles t from to)
  (for*/list ([line (in-list (rope-lines-in t from to))]
              [start (in-value (vector-ref line 1))]
              [s (in-value (rope-ref-string t start (vector-ref line 2)))]
              [rule (in-list rules)]
              [m (in-list (regexp-match-positions* (car rule) s))])
    (style-range (+ start (car m)) (+ start (cdr m)) (cdr rule))))

(define (text-page-view)
  (define document (signal (text-document sample) #:equal? eq?))
  (define wrap? (signal #t))
  (define place (signal ""))
  (define (one key name)
    (text-view document #:key key #:name name #:grow 1 #:wrap? wrap? #:gutter '((numbers . 5)) #:decorations (list styles (line-number-source))
               #:on-change (lambda (d tr) (signal-set! document d))
               #:on-selection (lambda (from to)
                                (define t (editor-state-text (signal-peek document)))
                                (signal-set! place (format "Line ~a~a" (rope-offset->line t to) (if (= from to) "" (format ", ~a selected" (- (max from to) (min from to)))))))))
  (column #:gap 8 #:grow 1
          (row #:gap 12 #:align 'center
               (checkbox "Wrap long lines" #:key 'wrap #:checked? wrap? #:on-change (lambda (v) (signal-set! wrap? v)))
               (text place #:key 'place #:style-class 'secondary))
          (row #:gap 8 #:grow 1 (one 'left "Text") (one 'right "The same text"))))

(define (whole v) (define t (editor-state-text (text-view-document v))) (rope-ref-string t 0 (rope-length t)))
(define (caret v) (define-values (a c) (text-view-selection v)) c)

(define text-pg
  (page 'text "Text view" #:icon 'document #:about "20,000 lines with styles and line numbers. Both sides edit one text, each with its own caret and scroll."
        #:view text-page-view
        #:exercise (exercise "Type a letter, with the text shown twice"
                             (lambda (el r)
                               (define v (part el 'left))
                               (root-focus! r v)
                               (text-view-select! v 28 28)
                               (lambda (i) (press! r (if (= 9 (modulo i 10)) 'backspace #\e)))))
        #:checks
        (list
         (check "what is typed on one side is on the other, and undo takes it back"
                (lambda (hl el)
                  (define a (part el 'left)) (define b (part el 'right))
                  (focus-on! hl a) (text-view-select! a 0 0) (type! hl "New ")
                  (expect "typed" (substring (whole b) 0 6) "New # ")
                  (text-view-run! a 'undo) (headless-frame! hl)
                  (expect "undone" (string=? (whole b) sample) #t)))
         (check "each side keeps its own caret, which moves with the text"
                (lambda (hl el)
                  (define a (part el 'left)) (define b (part el 'right))
                  (text-view-select! b 100 100)
                  (focus-on! hl a) (text-view-select! a 0 0) (type! hl "abc")
                  (expect "the one that typed" (caret a) 3)
                  (expect "the other" (caret b) 103)))
         (check "it goes to the end of 20,000 lines and edits there"
                (lambda (hl el)
                  (define a (part el 'left))
                  (focus-on! hl a) (text-view-select! a (string-length sample) (string-length sample))
                  (type! hl "!")
                  (expect "the last line" (said el 'place) (format "Line ~a" line-count))
                  (expect "typed" (string-suffix? (whole a) "!") #t)))
         (check "Shift and the arrows select, and typing replaces what is selected"
                (lambda (hl el)
                  (define a (part el 'left))
                  (focus-on! hl a) (text-view-select! a 0 0)
                  (for ([_ 6]) (headless-key! hl 'right #:mods '(shift)))
                  (expect "selected" (said el 'place) "Line 1, 6 selected")
                  (type! hl "One")
                  (expect "replaced" (substring (whole a) 0 10) "Oneng text")))
         (check "a line too long for the view goes on in the next row, and does not when wrapping is off"
                (lambda (hl el)
                  (define a (part el 'left))
                  (define start (caar (regexp-match-positions #rx"Only the lines" sample)))
                  (focus-on! hl a) (text-view-select! a start start)
                  (headless-key! hl 'down) (expect "the same line" (said el 'place) "Line 2")
                  (click! hl (part el 'wrap)) (focus-on! hl a) (text-view-select! a start start)
                  (headless-key! hl 'down) (expect "the next line" (said el 'place) "Line 3"))))))

;; ---- words (#877) -------------------------------------------------------------------------------------

(define languages "我们今天去图书馆看书。\n私は図書館で本を読みます。\nสวัสดีครับผม\nI don't know foo.bar, snake_case or 1,234.5. Dr. No does.")
(define (words-view)
  (define programmer? (signal #f))
  (define rule (signal-map (lambda (p?) (if p? 'programmer 'unicode)) programmer?))
  (define selected (signal ""))
  (define document (signal (text-document languages) #:equal? eq?))
  (define view
    (text-view document #:key 'view #:name "Lines in four languages" #:grow 1 #:words rule #:on-change (lambda (d _tr) (signal-set! document d))
               #:on-selection (lambda (from to) (signal-set! selected (rope-ref-string (editor-state-text (signal-peek document)) from to)))))
  (column #:gap 8 #:grow 1
          (row #:gap 12 #:align 'center
               (switch "A programmer's words" #:key 'programmer #:checked? programmer? #:on-change (lambda (v) (signal-set! programmer? v)))
               (button "Select the sentence" #:key 'sentence #:focus-on-press? #f #:action (lambda () (text-view-run! view 'select-sentence)))
               (text (signal-map (lambda (s) (if (string=? s "") "Double-click a word" (format "Selected: ~a" s))) selected) #:key 'selected #:style-class 'secondary))
          view
          (text-field "今天天气很好" #:key 'field #:name "The same in a field" #:words rule)))

(define words-page
  (page 'words "Words" #:icon 'document
        #:about "What a double click takes, and where the keys that go by word stop: a word as Unicode has it, also where a language writes no spaces, or as a programmer does."
        #:view words-view
        #:checks
        (list
         (check "a double click takes a word of Chinese, Japanese or Thai, and with the switch the whole run"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define (double-click! position)
                    (define at (text-view-position-rect v position)) (define box (element-absolute-bounds v))
                    (define-values (x y) (values (+ (rect-x box) (rect-x at) 3) (+ (rect-y box) (rect-y at) (/ (rect-h at) 2))))
                    (for* ([clicks '(1 2)] [type '(pointer-down pointer-up)]) (root-pointer! (headless-root hl) type x y #:clicks clicks))
                    (headless-frame! hl)
                    (said el 'selected))
                  (define (start line) (rope-line->offset (editor-state-text (text-view-document v)) line))
                  (expect "Chinese" (double-click! 2) "Selected: 今天")
                  (expect "Japanese" (double-click! (+ (start 2) 2)) "Selected: 図書館")
                  (expect "Thai" (double-click! (start 3)) "Selected: สวัสดี")
                  (click! hl (part el 'programmer))
                  (expect "the run" (double-click! 2) "Selected: 我们今天去图书馆看书")))
         (check "a sentence is selected by a command"
                (lambda (hl el)
                  (define v (part el 'view))
                  (text-view-select! v 3 3)
                  (click! hl (part el 'sentence))
                  (expect "the first line" (said el 'selected) "Selected: 我们今天去图书馆看书。"))))))

;; ---- accessibility ----------------------------------------------------------------------------------

(define (accessibility-view)
  (define subscribed? (signal #f)) (define name (signal "Ada")) (define saved (signal 0)) (define chosen (signal #f))
  (define again (signal 0))
  (define (changed!) (signal-update! again add1))
  (define name-label (text "Name"))
  (define example
    (column #:key 'example #:gap 8 #:padding 8 #:min-width 260 #:max-width 260
            (text "An example" #:style-class 'heading)
            (row #:gap 8 #:align 'center name-label
                 (text-field name #:key 'name #:labelled-by (list name-label) #:grow 1 #:on-change (lambda (v) (signal-set! name v) (changed!))))
            (checkbox "Subscribe" #:key 'subscribe #:checked? subscribed? #:on-change (lambda (v) (signal-set! subscribed? v) (changed!)))
            (choice '("Daily" "Weekly") #:key 'often #:name "How often" #:on-change (lambda (_) (changed!)))
            (button "Save" #:key 'save #:action (lambda () (signal-update! saved add1) (changed!)))
            (text (signal-map (lambda (n) (format "Saved ~a times" n)) saved) #:key 'saved #:live 'polite)))
  ;; read when shown and after each change
  (define nodes (signal-map (lambda (_) (accessibility-nodes example)) again #:equal? eq?))
  (define (node-now id) (for/or ([n (in-list (signal-ref nodes))]) (find-node n id)))
  (define picked (signal-map (lambda (id _) (and id (node-now id))) chosen nodes #:equal? eq?))
  (define (line f) (signal-map (lambda (n) (if n (f n) "")) picked))
  (define pressable? (signal-map (lambda (n) (and n (memq 'press (accessibility-node-action-names n)) #t)) picked))
  (row #:gap 8 #:grow 1
       example
       (column #:gap 8 #:grow 1
               (row #:gap 8 #:align 'center
                    (text "What a screen reader is told of it" #:style-class 'heading #:grow 1)
                    (button "Read it again" #:key 'again #:action changed!))
               (tree nodes accessibility-node-children #:key 'tree #:grow 1 #:name "What is told"
                     #:item-key accessibility-node-id
                     #:expanded (signal-map (lambda (ns) (for/hash ([id (in-list (all-ids ns))]) (values id #t))) nodes)
                     #:label node-text
                     #:on-select (lambda (n) (signal-set! chosen (and n (if (accessibility-node? n) (accessibility-node-id n) n)))))
               (column #:gap 4 #:min-height 104
                       (text (line (lambda (n) (format "Made as: ~a" (or (accessibility-node-control n) "a row")))) #:key 'control)
                       (text (line (lambda (n) (format "States: ~a" (listing (accessibility-node-states n))))) #:key 'states)
                       (text (line (lambda (n) (format "Can be asked to: ~a" (listing (accessibility-node-action-names n))))) #:key 'actions)
                       (row (button "Press it, as a screen reader does" #:key 'press #:enabled? pressable?
                                    #:action (lambda ()
                                               (define n (signal-peek picked))
                                               ((hash-ref (accessibility-node-actions n) 'press) #f)
                                               (changed!))))))))
(define (listing l) (if (null? l) "nothing" (string-join (map symbol->string l) ", ")))
(define (find-node n id) (if (eqv? id (accessibility-node-id n)) n (for/or ([k (in-list (accessibility-node-children n))]) (find-node k id))))
(define (all-ids ns) (append-map (lambda (n) (cons (accessibility-node-id n) (all-ids (accessibility-node-children n)))) ns))
(define (node-text n)
  (define v (accessibility-node-value n))
  (string-append (symbol->string (accessibility-node-role n)) (let ([s (accessibility-node-name n)]) (if s (format ": ~a" s) ""))
                 (if (and v (not (equal? v ""))) (format " = ~a" v) "")))

(define (nodes-of el) (define (all n) (cons n (append-map all (accessibility-node-children n)))) (append-map all (accessibility-nodes el)))
(define (node-named el role name) (findf (lambda (n) (and (eq? role (accessibility-node-role n)) (equal? name (accessibility-node-name n)))) (nodes-of el)))

(define accessible
  (page 'accessibility "Accessibility" #:icon 'info #:about "What a screen reader is told of the example at the side. Choose a line to see more, and to act as one would."
        #:view accessibility-view
        #:exercise (exercise "Read the example again and show it"
                             (lambda (el r)
                               (root-focus! r (part el 'again))
                               (lambda (i) (press! r 'enter))))
        #:checks
        (list
         (check "each control tells its role, its name and its state"
                (lambda (hl el)
                  (define x (part el 'example))
                  (for ([expected '((text-input "Name") (checkbox "Subscribe") (combo-box "How often") (button "Save"))])
                    (expect (cadr expected) (and (node-named x (car expected) (cadr expected)) #t) #t))
                  (click! hl (part el 'subscribe))
                  (expect "checked" (and (memq 'checked (accessibility-node-states (node-named x 'checkbox "Subscribe"))) #t) #t)))
         (check "a control says which one it is, beside its role"
                (lambda (hl el)
                  (define x (part el 'example))
                  (expect "the choice" (accessibility-node-control (node-named x 'combo-box "How often")) 'choice)
                  (expect "the button" (accessibility-node-control (node-named x 'button "Save")) 'button)))
         (check "asked to press, a control does what a click does"
                (lambda (hl el)
                  (define save (node-named (part el 'example) 'button "Save"))
                  ((hash-ref (accessibility-node-actions save) 'press) #f)
                  (headless-frame! hl)
                  (expect "saved" (said el 'saved) "Saved 1 times")))
         (check "the lines shown follow the example, and one of them can press it"
                (lambda (hl el)
                  (define t (part el 'tree))
                  (focus-on! hl t) (type! hl "button: save")
                  (expect "chosen" (said el 'actions) "Can be asked to: focus, press")
                  (click! hl (part el 'press))
                  (expect "pressed" (said el 'saved) "Saved 1 times"))))
        #:gaps '()))

(define text-pages (list text-pg words-page accessible))
