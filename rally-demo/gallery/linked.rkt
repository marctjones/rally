#lang racket/base
;; The gallery's page of names that stay linked to what they stand for (rally #647): the same lawyers and matters in a table, a note
;; and a drawing. A right press offers what can be done with one, a command asks for one by pointing, and one is dragged and copied as itself.
(require racket/contract/base racket/list racket/match racket/string
         "page.rkt" "../../rally/main.rkt"
         (only-in "../../rally/transfer.rkt" as-own as-text clip drag drag-data drag-data-value drop-event-data drop-target request-clipboard set-clipboard!)
         (only-in "../../rally/grid.rkt" grid-source grid-view)
         (only-in "../../rally-kit/command-palette.rkt" command-palette)
         "../../rally/objects.rkt" "../../rally/draw.rkt" "../../rally/element.rkt"
         (only-in "../../rally/editor.rkt" text-document text-view text-view-document text-view-range-rects)
         (only-in "../../rally/text.rkt" editor-state-properties make-transaction property-set->list set-property-effect state-dispatch effect)
         (only-in "../../rally/test.rkt" headless-down! headless-frame! headless-key! headless-move! headless-right-click! headless-root headless-up! root-overlays)
         (only-in "../../rally/private/controls/menu.rkt" menu-activate! menu-entries menu-item-label))
(provide (contract-out [linked-pages (listof page?)]))

(struct lawyer (id name color) #:transparent)
(struct matter (id title lawyer) #:transparent)
(define lawyers (list (lawyer 1 "Ada Birch" "#2f6fd6") (lawyer 2 "Ben Okafor" "#b85a14") (lawyer 3 "Clara Voss" "#23804f")))
(define matters (list (matter 21 "Lease renewal" 1) (matter 22 "Trademark filing" 1) (matter 23 "Supply contract" 2) (matter 24 "License audit" 3) (matter 25 "Data request" 1)))
(define (lawyer-of id) (findf (lambda (l) (= (lawyer-id l) id)) lawyers))
(define (name-of v) (if (lawyer? v) (lawyer-name v) (matter-title v)))
(define note-text "Ada Birch is in court until noon. Ask Clara Voss whether License audit can move to Ben Okafor.")

;; Other programs get the name. This one gets the number, by a form of its own, and looks up what it stands for now.
(define form "org.rally-gallery.lawyer")
(define (copied l) (clip (as-text (lawyer-name l)) (as-own form (string->bytes/utf-8 (number->string (lawyer-id l))))))

(define (linked-view)
  (define now (signal matters))
  (define heard (signal "Right-click a name, or double-click a lawyer."))
  (define (say! f . args) (signal-set! heard (apply format f args)))
  (define (current m) (findf (lambda (x) (= (matter-id x) (matter-id m))) (signal-peek now)))
  (define (hand-over! m l)
    ;; what was pointed at is as it was drawn: the matter is looked up again
    (cond [(current m)
           (signal-update! now (lambda (ms) (for/list ([x (in-list ms)]) (if (= (matter-id x) (matter-id m)) (struct-copy matter x [lawyer (lawyer-id l)]) x))))
           (say! "~a is now with ~a." (matter-title m) (lawyer-name l))]
          [else (say! "~a no longer exists." (matter-title m))]))
  (define (at r) (list-ref (signal-peek now) r))
  (define (cell r c) (if (= c 0) (at r) (lawyer-of (matter-lawyer (at r)))))
  (define table
    (grid-view #:key 'table #:name "Matters" #:height 150 #:column-widths (hash 0 200 1 160)
               #:source (grid-source #:rows (lambda () (length (signal-peek now))) #:columns (lambda () 2)
                                     #:cell (lambda (r c) (name-of (cell r c))) #:presents cell #:editable? (lambda (r c) #f)
                                     #:column-label (lambda (c) (if (= c 0) "Matter" "Lawyer")) #:revision now)))
  ;; the note holds the numbers of what it names: they move with the text as it is edited
  (define named
    (for*/list ([v (in-list (append lawyers matters))] [m (in-list (regexp-match-positions* (regexp-quote (name-of v)) note-text))]) (list (car m) (cdr m) v)))
  (define document
    (let ([d (text-document note-text)])
      (state-dispatch d (make-transaction d #:effects
        (for/list ([n (in-list named)]) (effect set-property-effect (list (first n) (second n) 'names (if (lawyer? (third n)) (lawyer-id (third n)) (matter-id (third n))))))))))
  (define (thing id) (or (lawyer-of id) (findf (lambda (m) (= (matter-id m) id)) (signal-peek now))))
  (define note
    (text-view document #:key 'note #:name "Note" #:height 64
               #:objects (lambda (el)
                           (for*/list ([p (in-list (property-set->list (editor-state-properties (text-view-document el))))] #:when (eq? (third p) 'names)
                                       [v (in-value (thing (fourth p)))] #:when v
                                       [b (in-list (text-view-range-rects el (first p) (second p)))])
                             (object-mark v (name-of v) b)))))
  ;; a line for each lawyer, a block in it for each matter
  (define (blocks)
    (for/fold ([out '()] #:result (reverse out)) ([l (in-list lawyers)] [i (in-naturals)])
      (define y (+ 4 (* i 34)))
      (append (reverse (for/list ([m (in-list (filter (lambda (m) (= (matter-lawyer m) (lawyer-id l))) (signal-peek now)))] [j (in-naturals)])
                         (object-mark m (matter-title m) (rect (+ 104 (* j 128)) y 122 28))))
              (cons (object-mark l (lawyer-name l) (rect 4 y 94 28)) out))))
  (define drawing
    (canvas (signal-map
             (lambda (_)
               (lambda (g w h look)
                 (for ([b (in-list (blocks))])
                   (match-define (object-mark v name (rect x y bw bh)) b)
                   (when (matter? v) (fill-rounded-rect! g (lawyer-color (lawyer-of (matter-lawyer v))) x y bw bh 5))
                   (call-with-translation g (+ x 6) y (lambda () (draw-text! g (- bw 10) bh name (if (matter? v) (hash-set look 'foreground "white") look)))))))
             now)
            #:key 'drawing #:name "Work by lawyer" #:height 108 #:objects (lambda (el) (blocks))
            #:drag (lambda (x y) (dragged drawing x y))))
  (define (dragged el x y)
    (define b (element-absolute-bounds el))
    (define s (shown-object-at el (+ x (rect-x b)) (+ y (rect-y b)) matter?))
    (and s (drag (drag-data #:text (shown-object-name s) #:value (shown-object-value s)) #:actions '(move))))
  ;; a matter dropped on a lawyer goes to that lawyer
  (define box
    (column #:key 'box #:name "Ben's desk" #:role 'group #:padding 10 #:gap 6
            #:drop (drop-target #:over (lambda (e) (and (matter? (drag-data-value (drop-event-data e))) 'move))
                                #:on-drop (lambda (e action) (hand-over! (drag-data-value (drop-event-data e)) (second lawyers))))
            (text "Drag a matter from the drawing to here, and Ben Okafor gets it.")
            (row #:gap 8 #:align 'center
                 (button "Paste a lawyer" #:key 'paste
                         #:action (lambda ()
                                    (request-clipboard (list form)
                                      (lambda (f v)
                                        (define l (and f (lawyer-of (string->number (bytes->string/utf-8 v #\?)))))
                                        (if l (say! "Pasted: ~a, number ~a." (lawyer-name l) (lawyer-id l)) (say! "Copy a lawyer first."))))))
                 (text heard #:key 'heard #:live 'polite))))
  ;; each command is declared once: it is in the menu of a thing, on its key or its click there, in the palette and in the line above the table
  (define commands
    (list (command 'hand-over "Hand over…" #:keys '((meta shift #\h))
                   #:takes (list (need matter? "Hand over which matter?")
                                 (need lawyer? (lambda (m) (format "Hand over ~a to" (matter-title m)))
                                       ;; a matter leads to who has it
                                       #:conversions (list (conversion (lambda (l) (format "~a, who has it" (lawyer-name l))) matter? (lambda (m) (lawyer-of (matter-lawyer (or (current m) m))))))))
                   #:run hand-over!)
          (command 'copy-lawyer "Copy lawyer" #:takes (list (need lawyer? "Copy which lawyer?")) #:press 'double-click
                   #:run (lambda (l) (set-clipboard! (copied l)) (say! "Copied: ~a." (lawyer-name l))))))
  (define finding? (signal #f))
  (signal-observe! now (lambda (_) (for ([el (in-list (list note drawing))]) (invalidate! el '(paint accessibility)))))
  (column #:gap 12 #:padding 4 #:grow 1 #:commands commands
          note drawing box
          (row #:gap 12 #:align 'center (hint-line #:key 'line #:grow 1) (button "Find a command…" #:key 'find #:action (lambda () (signal-set! finding? #t))))
          table         ; after them: Tab goes through its cells
          (command-palette (for/list ([c (in-list commands)]) (command-action c table)) #:open? finding? #:on-dismiss (lambda () (signal-set! finding? #f)))))

(define (place el name [n 0])
  (define s (list-ref (filter (lambda (s) (equal? (shown-object-name s) name)) (shown-objects el)) n))
  (define b (shown-object-bounds s))
  (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))
(define (press-at! hl el name [n 0]) (define-values (x y) (place el name n)) (headless-down! hl x y) (headless-up! hl x y) (headless-frame! hl))
(define (menu-at! hl el name n entry)
  (define-values (x y) (place el name n)) (headless-right-click! hl x y) (headless-frame! hl)
  (define m (findf menu? (root-overlays (headless-root hl))))
  (expect "the menu's first entry" (menu-item-label (car (menu-entries m))) entry)
  (menu-activate! m 0) (headless-frame! hl))

(define linked-page
  (page 'linked "Linked names" #:icon 'link
        #:about "The same lawyers and matters in a table, a note and a drawing. Right-click one, or hand a matter over and point at a lawyer. The line above the table says what a click or a key will do."
        #:view linked-view
        #:exercise (exercise "Ask, and go from one to the next"
                             (lambda (el r)
                               (ask-for-object! el lawyer? #:prompt "Which lawyer?" #:on-answer void)
                               (lambda (i) (press! r 'down))))
        #:checks
        (list
         (check "a matter is handed over from the note, to a lawyer in the drawing"
                (lambda (hl el)
                  (menu-at! hl el "License audit" 0 "Hand over…")
                  (expect "it asks" (asking-for-object? el) #t)
                  (press-at! hl el "Ben Okafor" 1)
                  (expect "said" (said el 'heard) "License audit is now with Ben Okafor.")))
         (check "Escape changes nothing"
                (lambda (hl el)
                  (menu-at! hl el "Lease renewal" 0 "Hand over…")
                  (headless-key! hl 'escape)
                  (expect "it asks no more" (asking-for-object? el) #f)
                  (expect "said" (said el 'heard) "Right-click a name, or double-click a lawyer.")))
         (check "a matter leads to its lawyer, and the line says what a double-click does"
                (lambda (hl el)
                  (menu-at! hl el "License audit" 0 "Hand over…")
                  (press-at! hl el "Supply contract" 0)
                  (expect "said" (said el 'heard) "License audit is now with Ben Okafor.")
                  (define-values (x y) (place el "Ada Birch" 0))
                  (headless-move! hl x y) (headless-frame! hl) (headless-frame! hl)
                  (expect "the line" (property (car (element-children (part el 'line))) 'text) "Double-click: Copy lawyer   Right-click: Menu")))
         (check "a matter is dragged as itself"
                (lambda (hl el)
                  (define-values (x y) (place el "Data request" 0))
                  (define-values (tx ty) (middle (part el 'box)))
                  (headless-down! hl x y) (headless-move! hl (+ x 9) y) (headless-frame! hl)
                  (headless-move! hl tx ty) (headless-frame! hl) (headless-up! hl tx ty) (headless-frame! hl)
                  (expect "said" (said el 'heard) "Data request is now with Ben Okafor.")))
         (check "a lawyer is copied as text for others and as itself for this program"
                (lambda (hl el)
                  (call-with-own-clipboard
                   (lambda ()
                     (menu-at! hl el "Clara Voss" 0 "Copy lawyer")
                     (define text #f) (request-clipboard '(text) (lambda (f v) (set! text v)))
                     (expect "the text" text "Clara Voss")
                     (click! hl (part el 'paste))
                     (expect "said" (said el 'heard) "Pasted: Clara Voss, number 3."))))))))

;; ---- names as they are typed (rally #698) -------------------------------------------------------------

;; Nothing in the note says what is a name: the program says how one looks and what it stands for, and Rally finds them in what is written.
(define (typed-view)
  (define known (signal lawyers))
  (define heard (signal "Write a lawyer's name or a matter's number in the note."))
  (define (say! f . args) (signal-set! heard (apply format f args)))
  ;; each kind says once what its things are called and how one is found, for the commands and for the names in the text (rally #714)
  (define matter-kind (kind 'matter matter? #:label matter-title #:key matter-id #:find (lambda (id place) (findf (lambda (m) (eqv? (matter-id m) id)) matters))))
  (define lawyer-kind (kind 'lawyer lawyer? #:label lawyer-name #:key lawyer-name #:find (lambda (name place) (findf (lambda (l) (string=? (lawyer-name l) name)) (signal-peek known)))))
  ;; the names of the lawyers there are now, which are their keys; and a number after #, where a matter has it
  (define by-number (recognizer #rx"#[0-9]+" matter-kind #:key (lambda (s) (string->number (substring s 1)))))
  (define finders (signal-map (lambda (ls) (list (recognizer (map lawyer-name ls) lawyer-kind) by-number)) known))
  (define note (text-view (text-document "Ask Ada Birch whether #24 can wait. Dana Reyes joins on Monday and takes #22.")
                          #:key 'typed #:name "Note" #:height 96))
  (define (add! name)
    (define n (string-trim name))
    (cond [(string=? n "") (say! "Write a name first.")]
          [(findf (lambda (l) (string=? (lawyer-name l) n)) (signal-peek known)) (say! "~a is there already." n)]
          [else (signal-update! known (lambda (ls) (append ls (list (lawyer (add1 (length ls)) n "#7a4fd0"))))) (say! "~a is a lawyer now." n)]))
  (define field (text-field "Dana Reyes" #:key 'new #:name "New lawyer" #:width 200))
  (define commands
    (list (command 'who "Who has it?" #:takes (list (need matter-kind "Which matter?")) #:keys '((meta shift #\i))
                   #:run (lambda (m) (say! "~a is with ~a." (matter-title m) (lawyer-name (lawyer-of (matter-lawyer m))))))
          (command 'matters-of "Show matters" #:takes (list (need lawyer-kind "Whose matters?")) #:press '(meta click)
                   #:run (lambda (l)
                           (define theirs (filter (lambda (m) (= (matter-lawyer m) (lawyer-id l))) matters))
                           (say! "~a: ~a." (lawyer-name l) (if (null? theirs) "no matters yet" (string-join (map matter-title theirs) ", ")))))))
  (column #:gap 12 #:padding 4 #:commands commands #:recognizers finders
          note
          (row #:gap 8 #:align 'center (text "New lawyer") field (button "Add" #:key 'add #:action (lambda () (add! (text-field-text field)))))
          (text heard #:key 'heard #:live 'polite)
          (hint-line)))
;; They are looked for once the person pauses.
(define (await-names hl el wanted)
  (wait-for hl (format "the names ~s" wanted) (lambda () (equal? (map shown-object-name (shown-objects (part el 'typed))) wanted)) #:seconds 30))

(define typed-page
  (page 'typed-names "Names as you type" #:icon 'link
        #:about "Write a lawyer's name or a matter's number, such as #23, and after a pause it is the real thing. Right-click one for what can be done with it, or to have it as plain text. Add a lawyer, and the name in the note is found too."
        #:view typed-view
        #:checks
        (list
         (check "names and numbers are found in what is written, and a matter's command runs from there"
                (lambda (hl el)
                  (await-names hl el '("Ada Birch" "License audit" "Trademark filing"))
                  (menu-at! hl el "License audit" 0 "Who has it?")
                  (expect "said" (said el 'heard) "License audit is with Clara Voss.")))
         (check "a new lawyer is found where the name was written before"
                (lambda (hl el)
                  (await-names hl el '("Ada Birch" "License audit" "Trademark filing"))
                  (click! hl (part el 'add))
                  (await-names hl el '("Ada Birch" "License audit" "Dana Reyes" "Trademark filing"))
                  (expect "said" (said el 'heard) "Dana Reyes is a lawyer now."))))))

(define linked-pages (list linked-page typed-page))
