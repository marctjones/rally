#lang racket/base
;; Text that recognizes things (rally #698; docs/DESIGN.md section 11), through the public modules: a name typed or put into a text becomes
;; the program's thing, once the person pauses; it goes with its letters; a person can refuse one; clicks and keys alone stay the text's;
;; what a screen reader hears; and that no recognizer looks into a text of somebody else's code.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/list racket/string rally rally/objects (prefix-in letter: "recognizing-letter.rkt")
         (only-in rally/transfer request-clipboard)
         (only-in rally/owners call-as-owner make-owner owned-view)
         (only-in rally/draw rect-x rect-y rect-w rect-h)
         (except-in rally/element text-run) (except-in rally/test text-run)
         (only-in rally/editor text-view text-view-document text-view-select! text-view-dispatch! text-view-run! text-view-scroll-to! text-document text-view-selection)
         (only-in rally/text make-transaction changes-single editor-state-length editor-state-string editor-state-properties property-set-count)
         (only-in "../rally/private/controls/menu.rkt" menu-entries menu-item-label menu-activate!)
         (only-in "../rally/private/elements/text/state.rkt" state text-state-recognition))

(struct client (name) #:transparent)
(define ada (client "Ada Birch")) (define ben (client "Ben")) (define ada-too (client "Ada"))
(define asked '())        ; the letters that recognizers were asked about, the last first
(define (named clients)
  (recognizer (map client-name clients) (lambda (s) (set! asked (cons s asked)) (findf (lambda (c) (string=? (client-name c) s)) clients)) #:name client-name))
(define all (list (named (list ada ben ada-too))))

(define (show el #:h [h 200]) (define hl (make-headless el #:width 420 #:height h #:theme light-theme)) (headless-frame! hl) hl)
(define (names hl) (map shown-object-name (shown-objects (headless-root hl))))
;; Frames until what is found is this, or for 10 s
(define-check (check-names hl expected)
  (define end (+ (current-inexact-milliseconds) 10000))
  (let loop ()
    (headless-frame! hl)
    (define now (names hl))
    (unless (equal? now expected)
      (if (< (current-inexact-milliseconds) end)
          (begin (sleep 0.01) (loop))
          (fail-check (format "found ~s, not ~s" now expected))))))
(define (settle! hl [s 0.5])      ; longer than the pause: for what is not to come
  (define end (+ (current-inexact-milliseconds) (* 1000 s)))
  (let loop () (headless-frame! hl) (when (< (current-inexact-milliseconds) end) (sleep 0.01) (loop))))
(define (type! hl s) (for ([c (in-string s)]) (headless-key! hl c)) (headless-frame! hl))
(define (string-of v) (editor-state-string (text-view-document v)))
(define (at hl name [n 0])
  (define b (shown-object-bounds (list-ref (filter (lambda (s) (equal? (shown-object-name s) name)) (shown-objects (headless-root hl))) n)))
  (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))
(define (menu-of hl) (findf menu? (root-overlays (headless-root hl))))
(define (menu-at! hl name [n 0])
  (define-values (x y) (at hl name n))
  (headless-right-click! hl x y) (headless-frame! hl)
  (map (lambda (e) (if (symbol? e) e (menu-item-label e))) (menu-entries (menu-of hl))))
(define (choose! hl label)
  (define m (menu-of hl))
  (menu-activate! m (index-where (menu-entries m) (lambda (e) (and (not (symbol? e)) (equal? (menu-item-label e) label))))) (headless-frame! hl))
(define (a11y-names hl)
  (let walk ([ns (append-map accessibility-nodes (list (root-element (headless-root hl))))])
    (append* (for/list ([n (in-list ns)]) (cons (accessibility-node-name n) (walk (accessibility-node-children n)))))))

(define done '())
(define commands
  (list (command 'write "Write a letter" #:takes (list (need client? "To whom?")) #:keys '((meta shift #\l)) #:press 'double-click #:run (lambda (c) (set! done (cons (list 'write c) done))))
        (command 'remove "Remove" #:takes (list (need client? "Whom?")) #:keys '(delete) #:press '(meta click) #:run (lambda (c) (set! done (cons (list 'remove c) done))))))
(define (desk text #:recognizers [rs all] #:read-only? [read-only? #f] #:more [more '()])
  (define v (text-view (text-document text) #:key 'note #:name "Note" #:height 100 #:read-only? read-only?))
  (define hl (show (apply column #:recognizers rs #:commands commands v more)))
  (root-focus! (headless-root hl) v) (headless-frame! hl)
  (values hl v))

(test-case "names are found in every text of the part of the window that has the recognizers"
  (define-values (hl v) (desk "Ask Ada Birch" #:more (list (text-area "Ben and Ada" #:name "More"))))
  (check-names hl '("Ada Birch" "Ben" "Ada"))
  (check-eq? (shown-object-value (first (shown-objects (headless-root hl)))) ada))

(test-case "a name that is typed is found after a pause, and goes as soon as a letter of it changes"
  (define-values (hl v) (desk ""))
  (type! hl "To Ben")
  (check-equal? (names hl) '() "not while it is typed")
  (check-names hl '("Ben"))
  (type! hl ",") (check-equal? (names hl) '("Ben") "one typed beside stays, without a blink")
  (text-view-select! v 5 5) (type! hl "x")
  (check-equal? (names hl) '())
  (headless-key! hl 'backspace)
  (check-names hl '("Ben")))

(test-case "a name that is pasted, or put in by the program, is found; undo has only the edits"
  (define-values (hl v) (desk "a"))
  (check-names hl '())
  (text-view-dispatch! v (make-transaction (text-view-document v) #:changes (changes-single 1 1 1 " Ben and Ada Birch")))
  (check-names hl '("Ben" "Ada Birch"))
  (check-equal? (property-set-count (editor-state-properties (text-view-document v))) 0 "the document has nothing of it")
  (text-view-run! v 'undo) (headless-frame! hl)
  (check-equal? (string-of v) "a")
  (check-names hl '())
  (text-view-run! v 'redo)
  (check-names hl '("Ben" "Ada Birch")))

(test-case "text before a name moves it"
  (define-values (hl v) (desk "To Ben"))
  (check-names hl '("Ben"))
  (define-values (x _y) (at hl "Ben"))
  (text-view-select! v 0 0) (type! hl "wwww ")
  (define-values (x2 _y2) (at hl "Ben"))
  (check-true (> x2 (+ x 10))))

(test-case "the thing's commands are in the menu, on a shortcut and on a click with a key; a key or a click alone is the text's"
  (define-values (hl v) (desk "Ben is here"))
  (check-names hl '("Ben"))
  (set! done '())
  (check-equal? (take (menu-at! hl "Ben") 4) '("Write a letter" "Remove" separator "Don\u2019t Link \u201CBen\u201D"))
  (choose! hl "Write a letter")
  (check-equal? done (list (list 'write ben)))
  (set! done '())
  (text-view-select! v 1 1) (headless-frame! hl)
  (headless-key! hl #\l #:mods '(meta shift))
  (check-equal? done (list (list 'write ben)) "by the caret")
  (set! done '())
  (define-values (x y) (at hl "Ben"))
  (define (click! n mods)
    (for* ([c (in-range 1 (add1 n))] [type '(pointer-move pointer-down pointer-up)]) (root-pointer! (headless-root hl) type x y #:clicks c #:mods mods))
    (headless-frame! hl))
  (click! 2 '())
  (check-equal? done '())
  (check-equal? (call-with-values (lambda () (text-view-selection v)) list) '(0 3) "a double click selects the word")
  (click! 1 '(meta))
  (check-equal? done (list (list 'remove ben)))
  (set! done '())
  (text-view-select! v 0 0) (headless-key! hl 'delete)
  (check-equal? (list done (string-of v)) '(() "en is here") "Delete deletes a letter"))

(test-case "in a text that is only read a click and a key are the thing's"
  (define-values (hl v) (desk "Ben is here" #:read-only? #t))
  (check-names hl '("Ben"))
  (set! done '())
  (define-values (x y) (at hl "Ben"))
  (for* ([c '(1 2)] [type '(pointer-move pointer-down pointer-up)]) (root-pointer! (headless-root hl) type x y #:clicks c))
  (check-equal? done (list (list 'write ben)))
  (check-equal? (take (menu-at! hl "Ben") 3) '("Write a letter" "Remove" separator)))

(test-case "a person refuses one, and takes that back"
  (define-values (hl v) (desk "Ben, Ben"))
  (check-names hl '("Ben" "Ben"))
  (menu-at! hl "Ben" 0)
  (choose! hl "Don\u2019t Link \u201CBen\u201D")
  (check-names hl '("Ben"))
  (text-view-select! v 0 0) (type! hl "So ")
  (settle! hl)
  (check-equal? (names hl) '("Ben") "it stays so while the text around it changes")
  (check-equal? (property-set-count (editor-state-properties (text-view-document v))) 0 "and leaves no trace in the document")
  (text-view-select! v 4 4)
  (check-true (text-view-run! v 'link-again)) (check-names hl '("Ben" "Ben"))
  (check-false (text-view-run! v 'link-again))
  (text-view-run! v 'dont-link) (check-names hl '("Ben"))
  (text-view-select! v 4 5) (type! hl "e")
  (check-names hl '("Ben" "Ben")) )

(test-case "other recognizers look again, and none forget; '() keeps them out of a part"
  (define rs (signal all))
  (define v (text-view (text-document "Ben, Eve") #:height 60)) (define w (text-view (text-document "Ben") #:height 60 #:recognizers '()))
  (define c (column #:recognizers rs v w))
  (define hl (show c))
  (check-names hl '("Ben"))
  (signal-set! rs (list (named (list (client "Eve")))))
  (check-names hl '("Eve"))
  (signal-set! rs #f)
  (check-names hl '())
  (set-property! w 'recognizers all)
  (check-names hl '("Ben")))

(test-case "only what is in sight is looked at, also in one very long paragraph"
  (define lines (string-append* (for/list ([i 3000]) (if (= (modulo i 100) 50) "Ben was here\n" "nothing to see\n"))))
  (set! asked '())
  (define-values (hl v) (desk lines))
  (settle! hl 0.1)
  (check-equal? asked '() "none is on the first page")
  (text-view-scroll-to! v (* 15 2850))
  (settle! hl 0.2)
  (check-true (<= (length asked) 1))
  (define long (string-append (make-string 20000 #\x) " Ada Birch " (string-append* (for/list ([_ 3000]) "word ")) "Ben"))
  (set! asked '())
  (define-values (hl2 v2) (desk long))
  (settle! hl2 0.2)
  (check-equal? asked '())
  (text-view-scroll-to! v2 20000)
  (check-names hl2 '("Ada Birch"))
  (check-equal? asked '("Ada Birch")))

(test-case "a program's procedure that is slow holds nothing up, and one that fails is told once"
  (define slow (list (recognizer '("Ben") (lambda (s) (sleep 1) ben))))
  (define-values (hl v) (desk "Ben" #:recognizers slow))
  (define began (current-inexact-milliseconds))
  (text-view-select! v 3 3) (type! hl " and more")
  (check-true (< (- (current-inexact-milliseconds) began) 700))
  (check-names hl '("Ben"))
  (define told '())
  (parameterize ([current-invoker (lambda (thunk default i) (with-handlers ([exn:fail? (lambda (e) (set! told (cons (exn-message e) told)) default)]) (thunk)))])
    (define-values (hl v) (desk "Ben" #:recognizers (cons (recognizer #rx"B" (lambda (s) (error "broken"))) all)))
    (check-names hl '("Ben"))
    (settle! hl 0.2))
  (check-equal? told '("broken")))

(test-case "a kind of thing is enough: its things, their names and their commands (rally #714)"
  (struct matter (number title))
  (define matters (signal (list (matter 21 "Lease") (matter 22 "Audit"))))
  (define places '()) (define threads '()) (define ran '())
  (define matter-kind
    (kind 'matter matter? #:label matter-title #:key matter-number
          #:find (lambda (n place)
                   (set! places (cons place places)) (set! threads (cons (current-thread) threads))
                   (findf (lambda (m) (= (matter-number m) n)) (signal-peek matters)))))
  (define rs (list (recognizer #rx"#[0-9]+" matter-kind #:key (lambda (s) (string->number (substring s 1))))))
  (define v (text-view (text-document "Ask about #21, #22 and #99.") #:key 'note #:name "Note" #:height 100))
  (define hl (show (column #:recognizers rs #:commands (list (command 'close "Close it" #:takes (list (need matter-kind "Which?")) #:run (lambda (m) (set! ran (cons (matter-title m) ran))))) v)))
  (check-names hl '("Lease" "Audit"))
  (check-equal? (remove-duplicates places) (list v) "the kind is asked from the text")
  (check-equal? (remove-duplicates threads) (list (current-thread)) "and on the interface thread")
  (menu-at! hl "Lease") (choose! hl "Close it")
  ;; the command has the thing as it is by then
  (signal-set! matters (list (matter 21 "Lease, signed")))
  (menu-at! hl "Lease") (choose! hl "Close it")
  (check-equal? ran '("Lease, signed" "Lease"))
  ;; what is remembered of a line is no thing: written again, the line is looked up again
  (text-view-select! v 0 27) (text-view-dispatch! v (make-transaction (text-view-document v) #:changes (changes-single 27 0 27 "Nothing.")))
  (check-names hl '())
  (text-view-dispatch! v (make-transaction (text-view-document v) #:changes (changes-single 8 0 8 "Ask about #21, #22 and #99.")))
  (check-names hl '("Lease, signed")))

(test-case "letters that are the key themselves need no more"
  (define people (kind 'person client? #:label (lambda (c) (string-append "Client " (client-name c))) #:key client-name
                       #:find (lambda (name place) (findf (lambda (c) (equal? (client-name c) name)) (list ada ben)))))
  (define-values (hl v) (desk "Ask Ben or Eve." #:recognizers (list (recognizer '("Ben" "Eve") people))))
  (check-names hl '("Client Ben"))
  (check-not-false (member "Write a letter" (menu-at! hl "Client Ben")) "a command that takes a client by a test has it too"))

(test-case "a screen reader hears that a name is linked as the caret comes onto it, and the names once"
  (define-values (hl v) (desk "Ben is here"))
  (check-names hl '("Ben"))
  (text-view-select! v 8 8) (headless-frame! hl)
  (check-false (member "Ben, linked" (a11y-names hl)))
  (check-false (member "Ben" (a11y-names hl)) "the text has it")
  (text-view-select! v 3 3) (headless-frame! hl)
  (check-not-false (member "Ben, linked" (a11y-names hl))))

(test-case "no recognizer looks into a text of somebody else's code"
  (define o (make-owner 'notes))
  (define-values (theirs mine) (values '() '()))
  (define panel
    (owned-view o (lambda () (column #:recognizers (list (recognizer '("Ada") (lambda (s) (set! theirs (cons s theirs)) s)))
                                     (text-view (text-document "Ada of theirs") #:height 40)
                                     (text-view (text-document "Ben of theirs") #:height 40)))))
  (define plain (owned-view o (lambda () (text-view (text-document "Ben, Ada Birch") #:height 40))))
  (define hl (show (column #:recognizers all (text-view (text-document "Ben of mine") #:height 40) panel plain)))
  (check-names hl '("Ben" "Ada"))
  (settle! hl 0.2)
  (check-equal? theirs '("Ada"))
  (check-exn #rx"owner" (lambda () (call-as-owner o (lambda () (shown-objects (headless-root hl)))))))

(test-case "a kind without keys, a name for a kind and a key without one are refused"
  (check-exn #rx"#:key and a #:find" (lambda () (recognizer '("Ben") (kind 'person client?))))
  (define people (kind 'person client? #:key client-name #:find (lambda (n p) #f)))
  (check-exn #rx"#:name is for a procedure" (lambda () (recognizer '("Ben") people #:name client-name)))
  (check-exn #rx"#:key is for a kind" (lambda () (recognizer '("Ben") values #:key values))))

(test-case "what is no recognizer, and a procedure that gives no places"
  (check-exn #rx"recognizer" (lambda () (recognizer 5 values)))
  (check-exn exn:fail? (lambda () (recognizer '("") values)))
  (check-exn exn:fail? (lambda () (column #:recognizers '(5)))))

(test-case "a view without recognizers keeps nothing for them"
  (define v (text-view (text-document "Ben")))
  (define hl (show v))
  (check-false (text-state-recognition (state v))))

(test-case "what is copied is the text alone"
  (define-values (hl v) (desk "Ask Ben"))
  (define (copied) (for/list ([form '(text html rtf)]) (define got #f) (request-clipboard (list form) (lambda (f x) (set! got x))) got))
  (text-view-select! v 0 7)
  (text-view-run! v 'copy)
  (define before (copied))
  (check-equal? (car before) "Ask Ben")
  (check-names hl '("Ben"))
  (text-view-run! v 'copy)
  (check-equal? (copied) before))

(test-case "what an input method composes is left alone, and is looked at when it is done"
  (define-values (hl v) (desk "Ask "))
  (text-view-select! v 4 4)
  (define (send! type s) (root-text-input! (headless-root hl) type s #:start (if (eq? type 'compose) (string-length s) 0) #:length 0) (headless-frame! hl))
  (send! 'compose "Ben")
  (settle! hl)
  (check-equal? (names hl) '())
  (send! 'commit "Ben")
  (check-names hl '("Ben")))

(test-case "two views of one document each have their own, and one taken away is let go"
  (define d (text-document "Ben"))
  (define-values (a b) (values (text-view d #:height 40) (text-view d #:height 40 #:recognizers '())))
  (define both (column a b))
  (define hl (show (column #:recognizers all both)))
  (check-names hl '("Ben"))
  (text-view-select! a 3 3) (root-focus! (headless-root hl) a) (type! hl " x")
  (set-children! both (list b))      ; while it waits to look
  (settle! hl)
  (check-equal? (names hl) '())
  (set-children! both (list b a))
  (check-names hl '("Ben")))

(test-case "the hint line says what the shortcut does, and leaves out what the text keeps"
  (define line (hint-line))
  (define-values (hl v) (desk "Ben is here" #:more (list line)))
  (check-names hl '("Ben"))
  (define-values (x y) (at hl "Ben"))
  (headless-move! hl x y) (headless-frame! hl) (headless-frame! hl)
  (define said (property (car (element-children line)) 'text))
  (check-regexp-match #rx": Remove .*: Write a letter .*: Menu$" said)
  (check-false (regexp-match? #rx"Double-click|Del" said)))

(test-case "in the language the recognizers follow the state"
  (define w (letter:open-main-window))
  (define (labels) (map shown-object-name (shown-objects w symbol?)))   ; the menus of the bar are there too, once another test gave the program one
  (wait-until w (lambda () (equal? (labels) '("Ada"))) #:timeout 30)
  (click! (find w #:role 'button #:name "Add Ben"))
  (wait-until w (lambda () (equal? (labels) '("Ada" "Ben"))) #:timeout 30)
  (window-close! w))
