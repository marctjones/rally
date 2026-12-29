#lang racket/base
;; The gallery's page of drag and drop: rows put in order and moved between lists, text and files to and from other
;; applications, and controls that keep their press inside something that drags.
(require racket/contract/base (only-in racket/file delete-directory/files make-temporary-directory) racket/list racket/path racket/string
         "page.rkt" "../../rally/main.rkt" "../../rally/transfer.rkt" "../../rally/element.rkt" (only-in "../../rally/test.rkt" element-theme headless-down! headless-frame! headless-key! headless-move! headless-root headless-up! root-dragged root-drop! root-pointer!) "../../rally/draw.rkt")
(provide (contract-out [drag-pages (listof page?)]))

(define chores '("Water the plants" "Answer Ada" "Book the train" "Mend the gate"))

;; A row is dragged as its text, for other applications, and as itself with the items it is in, for the lists here.
(struct chore (text from))
(define (chore-of e) (let ([v (drag-data-value (drop-event-data e))]) (and (chore? v) v)))

;; Takes a chore out of its list, and puts it before or after item in data, or alone in an empty one.
(define (move! c data item place)
  (unless (and (eq? (chore-from c) data) (equal? item (chore-text c)))
    (items-remove! (chore-from c) (index-of (items->list (chore-from c)) (chore-text c)))
    (define at (index-of (items->list data) item))
    (items-insert! data (cond [(not at) 0] [(eq? place 'after) (add1 at)] [else at]) (chore-text c))))

(define (chore-list key name data)
  (list-view #:key key #:name name #:grow 1 #:source (list-source data) #:empty "Drop a row here"
             #:drag-row (lambda (item) (drag (drag-data #:text item #:value (chore item data)) #:actions '(move copy)))
             #:drop-row (row-drop #:over (lambda (e item place) (and (chore-of e) (or (not item) (not (eq? place 'on))) 'move))
                                  #:on-drop (lambda (e action item place) (move! (chore-of e) data item place)))))

;; A panel's box, with a stronger edge while a drag over it would be taken.
(define (box el g w h)
  (define t (element-theme el))
  (define over? (has-state? el 'drop-target))
  (fill-rounded-rect! g (theme-color t 'surface) 1 1 (- w 2) (- h 2) 6)
  (stroke-rounded-rect! g (theme-color t (if over? 'accent 'stroke)) (if over? 2 1) 1 1 (- w 2) (- h 2) 6))

(define (dragging-view)
  (define to-do (mutable-items chores)) (define done (mutable-items '("Buy bread")))
  (define heard (signal "Nothing dropped yet"))
  (define level (signal 30)) (define count (signal 3))
  (define dropped (signal 0))
  (define (names files) (string-join (for/list ([f (in-list files)]) (path->string (file-name-from-path f))) ", "))
  (define (takes? d) (or (drag-data-text d) (memq 'files (drag-data-forms d))))
  (define (take! e action)
    (define d (drop-event-data e))
    (define files (drag-data-files d))
    (cond [(pair? files) (signal-set! heard (string-append "Files: " (names files)))]
          [(memq 'files (drag-data-forms d)) (take-promised! d)]
          [(drag-data-text d) => (lambda (s) (signal-set! heard (string-append "Text: " s)))]
          [else (signal-set! heard "Something else")]))
  ;; an attachment out of a mail, or a picture out of an album, is no file before it is asked for
  (define (take-promised! d)
    (define folder (make-temporary-directory "rally-dropped-~a"))
    (signal-set! heard "Files are on their way")
    (request-drag-data d '(files) #:folder folder
                       (lambda (_form files)
                         (signal-set! heard (if files (string-append "Files written for this: " (names files)) "The files did not come"))
                         (delete-directory/files folder #:must-exist? #f))))
  (column #:gap 12 #:padding 4 #:grow 1
          (row #:gap 24 #:grow 3
               (column #:gap 6 #:grow 1 (text "To do" #:style-class 'heading) (chore-list 'to-do "To do" to-do))
               (column #:gap 6 #:grow 1 (text "Done" #:style-class 'heading) (chore-list 'done "Done" done)))
          (row #:gap 24 #:grow 1
               (column #:key 'target #:name "Drop here" #:role 'group #:grow 1 #:gap 6 #:padding 12 #:backdrop box
                       #:drop (drop-target #:over (lambda (e) (and (memq 'copy (drop-event-actions e)) (takes? (drop-event-data e)) 'copy))
                                           #:on-drop take!)
                       (text "Drop a row here, or text, files or a mail's attachment out of another application" #:wrap? #t)
                       (text heard #:key 'heard))
               (column #:key 'card #:name "A card" #:role 'group #:grow 1 #:gap 6 #:padding 12 #:backdrop box
                       #:drag (lambda (x y)
                                (signal-update! dropped add1)
                                (drag (drag-data #:text (format "Level ~a, count ~a" (signal-ref level) (signal-ref count))) #:actions '(copy)))
                       (text "Drag this card by any part but its controls" #:key 'card-label)
                       (row #:gap 12 #:align 'center
                            (slider #:key 'level #:name "Level" #:width 140 #:value level #:step 5 #:on-change (lambda (v) (signal-set! level v)))
                            (number-field count #:key 'count #:name "Count" #:width 80 #:min 0 #:max 99 #:on-change (lambda (v) (signal-set! count v))))
                       (text (signal-map (lambda (n) (format "Dragged ~a times" n)) dropped) #:key 'dragged)))))

;; Presses at a, moves to b and lets go there; each is an x and a y.
(define (drag-from! hl a b)
  (define-values (x y tx ty) (values (car a) (cdr a) (car b) (cdr b)))
  (headless-down! hl x y)
  (headless-move! hl (+ x 9) y) (headless-frame! hl)
  (headless-move! hl tx ty) (headless-frame! hl)
  (headless-up! hl tx ty) (headless-frame! hl))
;; A place in el, so far across and down it.
(define (in el [across 1/2] [down 1/2])
  (define b (element-absolute-bounds el))
  (cons (+ (rect-x b) (* across (rect-w b))) (+ (rect-y b) (* down (rect-h b)))))
(define (in-row el i [down 1/2])
  (define b (element-absolute-bounds el)) (define r (list-view-row-rect el i))
  (cons (+ (rect-x b) 30) (+ (rect-y b) (rect-y r) (* down (rect-h r)))))
(define (rows el)
  (define rs (list-view-rows el))
  (for/list ([i (in-range (rows-count rs))]) (source-row-item (rows-ref rs i))))

(define dragging
  (page 'dragging "Drag and drop" #:icon 'copy
        #:about "Put rows in order, move them between the lists, and drag text and files between this window and other applications."
        #:view dragging-view
        #:exercise (exercise "Drag a row over the others"
                             (lambda (el r)
                               (define l (part el 'to-do)) (define from (in-row l 0))
                               (root-pointer! r 'pointer-down (car from) (cdr from))
                               (lambda (i) (define to (in-row l (modulo i 4) 9/10)) (root-pointer! r 'pointer-move (car to) (cdr to)))))
        #:checks
        (list
         (check "a row is put before or after another"
                (lambda (hl el)
                  (define l (part el 'to-do))
                  (drag-from! hl (in-row l 0) (in-row l 2 9/10))
                  (expect "last but one" (rows l) '("Answer Ada" "Book the train" "Water the plants" "Mend the gate"))
                  (drag-from! hl (in-row l 3) (in-row l 0 1/10))
                  (expect "the first" (car (rows l)) "Mend the gate")))
         (check "a row goes to the other list, and to an empty one"
                (lambda (hl el)
                  (define-values (a b) (values (part el 'to-do) (part el 'done)))
                  (drag-from! hl (in-row b 0) (in-row a 0 1/10))
                  (expect "moved" (list (car (rows a)) (rows b)) '("Buy bread" ()))
                  (drag-from! hl (in-row a 1) (in b))
                  (expect "into the empty one" (list (length (rows a)) (rows b)) '(4 ("Water the plants")))))
         (check "Escape ends a drag, and nothing moves"
                (lambda (hl el)
                  (define l (part el 'to-do)) (define-values (from to) (values (in-row l 0) (in-row l 2 9/10)))
                  (headless-down! hl (car from) (cdr from)) (headless-move! hl (car to) (cdr to)) (headless-move! hl (car to) (cdr to))
                  (expect "it is dragged" (and (root-dragged (headless-root hl)) #t) #t)
                  (headless-key! hl 'escape) (headless-up! hl (car to) (cdr to))
                  (expect "as it was" (rows l) chores)))
         (check "a row dropped on the box is its text, and stays in its list"
                (lambda (hl el)
                  (define l (part el 'to-do))
                  (drag-from! hl (in-row l 1) (in (part el 'target)))
                  (expect "heard" (said el 'heard) "Text: Answer Ada")
                  (expect "still there" (rows l) chores)))
         (check "files of another application are taken by name"
                (lambda (hl el)
                  (define at (in (part el 'target)))
                  (define files (drag-data #:files (list "/tmp/one.txt" "/tmp/two.txt")))
                  (expect "taken" (root-drop! (headless-root hl) (car at) (cdr at) files #:actions '(copy)) 'copy)
                  (expect "heard" (said el 'heard) "Files: one.txt, two.txt")
                  (define over-list (in (part el 'done)))
                  (expect "a list of chores takes none" (root-drop! (headless-root hl) (car over-list) (cdr over-list) files #:actions '(copy)) #f)))
         (check "a slider and a number's arrows in a card that drags keep their press"
                (lambda (hl el)
                  (define target (in (part el 'target)))
                  (define level (part el 'level))
                  (drag-from! hl (in level 3/10) (in level 9/10))
                  (expect "the slider moved" (> (slider-value level) 60) #t)
                  (drag-from! hl (in (findf stepper? (element-descendants (part el 'count))) 1/2 1/4) target)
                  (expect "no drag" (said el 'dragged) "Dragged 0 times")
                  (drag-from! hl (in (part el 'card-label)) target)
                  (expect "the card's own" (regexp-match? #rx"^Text: Level .*, count 4$" (said el 'heard)) #t))))))

(define drag-pages (list dragging))
