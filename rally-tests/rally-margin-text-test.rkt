#lang racket/base
;; What stands at a page's foot in a view and in print (rally #520), and a text in a margin or at the foot that is edited in its place (#622). Where the pages end is
;; rally-page-foot-test.rkt's.
(require rackunit racket/list racket/string "../rally/main.rkt" "../rally/editor.rkt" "../rally/print.rkt" "../rally/test.rkt" "../rally/element.rkt"
         (only-in "../rally/private/drawing/picture.rkt" picture-pixels))

(define gap 16)
(define-values (width height) (values 360 460))
(define (rich text [properties empty-property-set]) (make-editor-state text #:properties properties #:extensions (list (history-extension) (rich-text-extension))))
;; a text with a name at each digit
(define (noted s) (rich s (for/fold ([p empty-property-set]) ([m (regexp-match-positions* #rx"[0-9]" s)]) (property-set-put p (car m) (cdr m) 'foot (string->number (substring s (car m) (cdr m)))))))
(define (lines n [start 0]) (for/list ([i n]) (format "line ~a" (string-append* (map (lambda (c) (string (integer->char (+ 97 (- (char->integer c) 48))))) (string->list (number->string (+ start i))))))))

;; A program with a document, a header for all pages and texts at the foot, which edits go to
(struct program (view window notes header seen) #:mutable)
(define (start d notes0 #:header [header0 "Report\n"] #:zoom [zoom 1] #:height [h height] #:more [more values] #:separator [separator #f])
  (define document (signal d #:equal? eq?))
  (define notes (signal notes0 #:equal? eq?))        ; name -> editor state
  (define header (signal (rich header0) #:equal? eq?))
  (define seen '())
  (define (setup notes header)
    (page-setup #:paper '(300 . 400) #:margins 50
                #:header (lambda (n _count) (if (= n 1) (margin-text header #:on-change (lambda (d _tr) (signal-set! (program-header p) d))) "Not this one"))
                #:foot (lambda (name) (define d (hash-ref notes name #f)) (and d (margin-text d #:on-change (lambda (d _tr) (signal-set! (program-notes p) (hash-set (signal-peek (program-notes p)) name d))))))
                #:foot-separator separator))
  (define view (more (text-view document #:styled? #t #:on-change (lambda (d _tr) (signal-set! document d)) #:zoom zoom
                                #:pages (signal-map setup notes header) #:on-margin (lambda (v) (set! seen (cons (and v #t) seen)) (set-program-seen! p seen)))))
  (define p (program view #f notes header '()))
  (define hl (make-headless view #:width width #:height h #:theme light-theme))
  (set-program-window! p hl)
  (root-focus! (headless-root hl) view) (headless-frame! hl) (rest! p)
  p)
(define (frame! p) (headless-frame! (program-window p)))
(define (rest! p) (define r (headless-root (program-window p))) (let loop ([n 0]) (define at (root-next-deadline r)) (when (and at (< n 500)) (root-tick! r at) (frame! p) (loop (add1 n)))))
(define (key! p key . mods) (root-key! (headless-root (program-window p)) 'key-down key #:mods mods) (frame! p))
(define (type! p s) (for ([c s]) (key! p c)))
(define (click! p x y [n 1]) (for* ([i n] [type '(pointer-down pointer-up)]) (root-pointer! (headless-root (program-window p)) type x y #:clicks (add1 i))) (frame! p))
(define (note p name) (editor-state-string (hash-ref (signal-peek (program-notes p)) name)))
(define (inner p) (text-view-margin-view (program-view p)))
(define (caret v) (define-values (_a c) (text-view-selection v)) c)
(define (nodes p) (let flat ([l (accessibility-nodes (program-view p))]) (append-map (lambda (n) (cons n (flat (filter accessibility-node? (accessibility-node-children n))))) l)))
(define (label p text) (for/first ([n (nodes p)] #:when (and (eq? (accessibility-node-role n) 'label) (equal? (accessibility-node-name n) text))) n))
(define (label-box p text) (define n (label p text)) (and n (accessibility-node-bounds n)))
(define (focused p) (root-focused (headless-root (program-window p))))
(define (pixels p) (let-values ([(_w _h bytes) (picture-pixels (headless-picture (program-window p)))]) bytes))
;; the caret of a view in the window's coordinates
(define (caret-box v) (define b (element-absolute-bounds v)) (define r (text-view-position-rect v (caret v) 'before)) (and r (rect (+ (rect-x b) (rect-x r)) (+ (rect-y b) (rect-y r)) 1 (rect-h r))))

(define notes (hash 1 (rich "The first note\n") 2 (rich "The second\n")))
(define body (string-join (append '("one1 word" "two2 words") (lines 30)) "\n"))

(test-case "a text at the foot ends where the page's text may, and is told of; the text above leaves it its room"
  (define p (start (noted body) notes))
  (define first-one (label-box p "The first note")) (define second-one (label-box p "The second"))
  (check-= (rect-bottom second-one) (+ gap 350) 0.01)
  (check-= (rect-bottom first-one) (rect-y second-one) 0.01)
  (define v (program-view p))
  (define last-line (for/last ([i (in-range 0 (string-length body))] #:when (= 1 (text-view-page-at v i))) i))
  (check-true (<= (rect-bottom (text-view-position-rect v last-line)) (rect-y first-one))))

(test-case "a press at the foot opens the text there, and what is typed goes to its document; Escape goes back"
  (define p (start (noted body) notes))
  (define box (label-box p "The first note"))
  (click! p (+ (rect-x box) 1) (+ (rect-y box) 5))
  (check-true (text-view? (inner p))) (check-eq? (focused p) (inner p)) (check-equal? (caret (inner p)) 0)
  (check-equal? (program-seen p) '(#t))
  (check-false (label p "The first note") "its view tells of it now")
  (type! p "Oh. ")
  (check-equal? (note p 1) "Oh. The first note\n") (check-equal? (note p 2) "The second\n")
  (check-equal? (editor-state-string (text-view-document (program-view p))) body)
  (key! p #\z 'meta) (check-equal? (note p 1) "The first note\n" "Undo is the note's")
  (key! p 'escape)
  (check-false (inner p)) (check-eq? (focused p) (program-view p)) (check-equal? (program-seen p) '(#f #t))
  (check-not-false (label p "The first note")))

(test-case "the text stays where it is when it is opened, at every zoom, and looks the same but for the caret"
  (for ([zoom '(1 3/2 2/3 4/3)])
    (define p (start (noted body) notes #:zoom zoom #:height 800 #:more (lambda (v) (set-property! v 'font 'bold) v)))
    (define (unfocused) (root-focus! (headless-root (program-window p)) #f) (frame! p) (pixels p))   ; no caret without the focus
    (define before (unfocused))
    (define v (text-view-edit-margin! (program-view p) 'foot 1)) (frame! p)
    (define box (caret-box v))
    (check-true (equal? before (unfocused)) (format "at ~a" zoom))
    (define h (text-view-edit-margin! (program-view p) 'header 1)) (frame! p)
    (check-true (equal? before (unfocused)) (format "the header at ~a" zoom))
    (check-true (< (* zoom 17) (rect-h box) (* zoom 30)) (format "~a" box))))

(test-case "a header opens with a double click, and not with one; a press on the text closes it"
  (define p (start (noted body) notes))
  (define v (program-view p))
  (click! p 60 (+ gap 25)) (check-false (inner p))
  (click! p 300 (+ gap 25) 2) (check-true (text-view? (inner p)))
  (check-equal? (caret (inner p)) 6)
  (type! p " 7") (check-equal? (editor-state-string (signal-peek (program-header p))) "Report 7\n")
  (define at (text-view-position-rect v 20))
  (click! p (rect-x at) (+ 3 (rect-y at)))
  (check-false (inner p)) (check-eq? (focused p) v) (check-equal? (caret v) 20)
  (check-not-false (label p "Report 7"))
  (text-view-scroll-to-page! v 2) (frame! p)
  (check-false (text-view-edit-margin! v 'header 2) "a string is not edited") (check-false (text-view-edit-margin! v 'header 99)) (check-false (text-view-edit-margin! v 'footer 1))
  (check-false (text-view-edit-margin! v 'foot 77))
  (check-exn exn:fail:contract? (lambda () (text-view-edit-margin! v 'header 'one))))

(test-case "the last line break stays: nothing goes behind it, and all of the text can go"
  (define p (start (noted body) notes))
  (define v (text-view-edit-margin! (program-view p) 'foot 2)) (frame! p)
  (check-equal? (caret v) 10 "the end of its last line")
  (key! p 'delete) (check-equal? (note p 2) "The second\n")
  (key! p 'down) (check-equal? (caret v) 10)
  (key! p 'enter) (type! p "x") (check-equal? (note p 2) "The second\nx\n")
  (key! p #\a 'meta) (key! p 'backspace) (check-equal? (note p 2) "\n")
  (type! p "y") (check-equal? (note p 2) "y\n")
  (check-exn exn:fail:contract? (lambda () (margin-text (rich "no break")))))

(test-case "as a text at the foot grows the page gives it room, and its line and it go to the next page together"
  (define many (string-join (append (lines 11) '("here1") (lines 20 40)) "\n"))
  (define p (start (noted many) notes))
  (define v (program-view p))
  (define place (caar (regexp-match-positions #rx"1" many)))
  (check-equal? (text-view-page-at v place) 1)
  (define in (text-view-edit-margin! v 'foot 1)) (frame! p)
  (for ([i 4]) (key! p 'enter) (type! p "more")
    (define box (caret-box in))
    (check-true (and box (<= 0 (rect-y box)) (<= (rect-bottom box) height)) (format "the caret is in sight: ~a" box)))
  (check-eq? (focused p) in)
  (check-equal? (note p 1) "The first note\nmore\nmore\nmore\nmore\n")
  ;; the rows at the foot are all there are, on the page of the place or after it
  (check-true (>= (text-view-page-at v place) 1)))

(test-case "a text that goes on over pages is edited on the page that has the caret"
  (define long (string-append (string-join (lines 40) "\n") "\n"))
  (define p (start (noted "a1\nb\nc") (hash 1 (rich long))))
  (define v (program-view p))
  (check-equal? (text-view-page-count v) 4)
  (define in (text-view-edit-margin! v 'foot 1)) (frame! p) (frame! p)
  (define (caret-in-sight say)
    (define box (caret-box in)) (define b (element-absolute-bounds in))
    (check-true (and box (<= -0.01 (rect-y box)) (<= (rect-bottom box) (+ height 0.01)) (<= (- (rect-y b) 0.01) (rect-y box)) (<= (rect-bottom box) (+ 1 (rect-bottom b)))) (format "~a: ~a in ~a" say box b)))
  (caret-in-sight "the end")
  (for ([i 39]) (key! p 'up) (caret-in-sight i))
  (for ([i 39]) (key! p 'down) (caret-in-sight i))
  (key! p #\x) (caret-in-sight "typed")
  (check-equal? (note p 1) (string-append (substring long 0 (sub1 (string-length long))) "x\n")))

(test-case "it closes when its place goes, and shows what the program changes meanwhile"
  (define p (start (noted body) notes))
  (define v (program-view p))
  (define in (text-view-edit-margin! v 'foot 1)) (frame! p)
  (signal-set! (program-notes p) (hash-set notes 1 (rich "Another\n"))) (frame! p)
  (check-equal? (editor-state-string (text-view-document in)) "Another\n")
  (text-view-dispatch! v (make-transaction (text-view-document v) #:changes '((3 4 "")))) (frame! p) (frame! p)
  (check-false (inner p)) (check-eq? (focused p) v) (check-false (label p "Another")))

(test-case "a view that is only read, or a text without a procedure, is not changed"
  (define p (start (noted body) notes #:more (lambda (v) (set-property! v 'read-only? #t) v)))
  (text-view-edit-margin! (program-view p) 'foot 1) (frame! p) (type! p "x")
  (check-equal? (note p 1) "The first note\n"))

(test-case "what stands above the foot is the program's, and it knows of what goes on from the page before; print has the same"
  (define asked '())
  (define (separator goes-on?) (set! asked (cons goes-on? asked)) (if goes-on? "goes on" "----"))
  (define long (string-append (string-join (lines 30) "\n") "\n"))
  (define p (start (noted "a1\nb\nc") (hash 1 (rich long)) #:separator separator #:height 900))
  (check-not-false (label p "----")) (check-not-false (label p "goes on"))
  (define v (program-view p))
  (check-equal? (length (paginate-text (text-view-document v) (property v 'pages))) (text-view-page-count v)))

(test-case "scrolling over pages that have only the rest of a note goes evenly, down and up, also from afresh"
  (define long (string-append (string-join (lines 60) "\n") "\n"))
  (define p (start (noted "a1\nb\nc") (hash 1 (rich long)) #:height 200))
  (define v (program-view p))
  (define (place) (define s (text-view-state-of v)) (cons (text-view-state-top s) (text-view-state-offset s)))
  (define (wheel! dy) (root-pointer! (headless-root (program-window p)) 'wheel 100 100 #:dy dy) (frame! p))
  (define (run dy) (let loop ([l (list (place))]) (wheel! dy) (if (or (equal? (place) (car l)) (> (length l) 2000)) l (loop (cons (place) l)))))
  (define down (run 0.7)) (define up (run -0.7))
  (check-equal? (length down) (length up)) (check-equal? (place) '(0 . 0))
  (check-= (length down) (add1 (ceiling (/ (- (+ gap (* (text-view-page-count v) 416)) 200) (* 0.7 16)))) (length down))
  ;; presses there go to the text's last page, and break nothing
  (for ([y '(10 100 190)]) (click! p 340 y))
  (for ([n (in-range 1 (add1 (text-view-page-count v)))]) (text-view-scroll-to-page! v n) (frame! p) (click! p 3 100) (key! p 'down)))
