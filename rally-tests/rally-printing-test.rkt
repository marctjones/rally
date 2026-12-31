#lang racket/base
;; A tree as pages (pages.rkt), as a PDF (print-page.rkt), and the print dialog on the headless host (windows/print.rkt); #283.
(void (putenv "RALLY_HOST" "headless"))
(require (only-in "../rally/private/tree/print-service.rkt" pages-on page-turned pdf-file-soon) "temp.rkt" racket/file rackunit racket/list racket/match "../rally/private/windows/pages.rkt" "../rally/private/drawing/print-page.rkt" "../rally/private/windows/print.rkt" "../rally/private/windows/window.rkt" "../rally/private/mechanisms/layout.rkt"
         "../rally/private/elements/text.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) "../rally/private/drawing/shaped-text.rkt"
         "../rally/private/tree/element-author.rkt" "../rally/private/base/geom.rkt" "../rally/private/drawing/gfx.rkt" "../rally/private/drawing/path.rkt"
         "../rally/private/drawing/picture.rkt" (only-in "../rally/private/base/text-lib.rkt" make-editor-state) "../rally/private/mechanisms/page-layout.rkt" racket/string (only-in "../rally/private/theme/default.rkt" light-theme))

(define (paper lines) (apply column (for/list ([i (in-range lines)]) (text (format "line ~a" i)))))
;; the texts a page draws, in order
(define (texts-of page)
  (define g (make-gfx (print-page-width page) (print-page-height page) 1))
  ((print-page-draw page) g)
  (let loop ([ops (recorded g)])
    (append-map (match-lambda
                  [(vector 'text shaped _ ...) (map styled-run-text (shaped-text-runs shaped))]
                  [(vector 'translate _ _ inner) (loop inner)]
                  [(vector (or 'part 'letters) _ inner) (loop inner)]
                  [(vector 'clip _ _ _ _ inner) (loop inner)]
                  [(vector 'opacity _ _ _ _ _ inner) (loop inner)]
                  [_ '()])
                ops)))

(test-case "every line is on one page, in order"
  (define pages (paginate (paper 200) #:paper 'a4))
  (check-true (> (length pages) 1))
  (check-equal? (append-map texts-of pages) (for/list ([i 200]) (format "line ~a" i))))

(test-case "a short tree is one page of the paper asked for, and so is an empty one"
  (define pages (paginate (paper 1) #:paper '(300 . 200)))
  (check-equal? (map (lambda (p) (cons (print-page-width p) (print-page-height p))) pages) '((300 . 200)))
  (check-equal? (length (paginate (column))) 1))

(test-case "an element with #:page-break-before? is the first on its page, wherever it is, and makes no empty page (#637)"
  (define (pages-of tree) (map texts-of (paginate tree #:paper 'a5 #:margins 40)))
  (check-equal? (pages-of (column #:gap 10 #:page-break-before? #t (text "a") (column (text "b") (text "c" #:page-break-before? #t)) (text "d")))
                '(("a" "b") ("c" "d")))
  (check-equal? (pages-of (column (text "a" #:page-break-before? #t))) '(("a"))))

(test-case "a header and a footer are given the page and the count"
  (define pages (paginate (paper 200) #:paper 'a5 #:header (lambda (n count) (and (= n 1) (text "Title")))
                          #:footer (lambda (n count) (text (format "~a/~a" n count)))))
  (check-not-false (member "Title" (texts-of (first pages))))
  (check-false (member "Title" (texts-of (second pages))))
  (check-not-false (member (format "2/~a" (length pages)) (texts-of (second pages)))))

(test-case "margins that leave no room are an error"
  (check-exn #rx"no room" (lambda () (paginate (paper 1) #:paper '(100 . 100) #:margins 50))))

(test-case "a page that lies on its side is turned for paper that stands, its upper edge at the left, and no other is (#621)"
  (define lying (print-page 300 200 (lambda (g) (fill-rect! g "white" 0 0 300 200) (fill-rect! g "black" 0 0 100 10))))
  (define turned (page-turned lying 210 297))
  (check-equal? (list (print-page-width turned) (print-page-height turned)) '(200 300))
  (define-values (w _h px) (picture-pixels (render-picture 200 300 (print-page-draw turned))))
  (define (dark? x y) (< (bytes-ref px (* 4 (+ x (* w y)))) 100))
  (check-equal? (list (dark? 5 295) (dark? 5 205) (dark? 5 195) (dark? 15 295) (dark? 195 5)) '(#t #t #f #f #f))
  (check-eq? (page-turned lying 297 210) lying)
  (check-eq? (page-turned lying 200 200) lying))
(test-case "pages of two sizes make one PDF"
  (check-regexp-match #rx#"^%PDF" (pages->pdf (append (paginate (paper 1) #:paper 'a4) (paginate (paper 1) #:paper '(300 . 200))))))

(test-case "pages make an XPS document, whose text is text, as Windows prints it (#557)"
  (define-values (page! end!) (start-xps))
  (define xps (bytes-append (apply bytes-append (map page! (paginate (text "Findable & <plain>") #:paper 'a4))) (end! "A title")))
  (check-regexp-match #rx#"^PK" xps)
  (check-regexp-match #rx#"UnicodeString=\"Findable &amp; &lt;plain&gt;\"" xps)
  (check-regexp-match #rx#"Width=\"793[.][0-9]*\" Height=\"1122[.][0-9]*\"" xps))

(define (long-document) (make-editor-state (string-append* (for/list ([i 400]) (format "Paragraph ~a has a few words of its own, and enough of them for two lines.\n" i)))))
(define numbered (page-setup #:paper '(300 . 400) #:margins 50 #:footer (lambda (n count) (format "~a/~a" n count))))
(define (turn-until done?) (let loop ([n 0]) (unless (done?) (if (> n 20000) (error "it never came") (begin (run-host-step!) (loop (add1 n)))))))

(test-case "pages made a piece at a time are those made at once, and the loop goes on meanwhile (#630)"
  (define d (long-document))
  (define pages #f)
  (define told '())
  (define turns 0)
  (define (turn!) (unless pages (set! turns (add1 turns)) (call-soon turn!)))
  (turn!)
  (paginate-text-soon d numbered (lambda (l) (set! pages l)) #:on-progress (lambda (done) (set! told (cons done told))) #:line-spacing 1.5)
  (check-false pages "it returns at once")
  (turn-until (lambda () pages))
  (define at-once (paginate-text d numbered #:line-spacing 1.5))
  (check-true (> (length pages) 20))
  (check-equal? (map texts-of pages) (map texts-of at-once))
  (check-true (> turns 5) (format "~a turns" turns))
  (check-true (and (pair? (cdr told)) (apply > told)) "what is told only rises")
  (check-true (and (<= 0 (last told)) (< (first told) 1))))

(test-case "each piece gets on, also when its time is up before it starts"
  (define-values (go! close!) (text-paging (long-document) numbered #f 1.25 'both '() light-theme))
  (define-values (pages told)
    (let loop ([told '()]) (define-values (pages done) (go! (lambda () #t))) (if pages (values pages told) (loop (cons done told)))))
  (close!)
  (check-true (apply > told))
  (check-equal? (map texts-of pages) (map texts-of (paginate-text (long-document) numbered))))

;; ---- a PDF a page at a time (#661) ---------------------------------------------------------------------

(define (noise seed) (define r (make-pseudo-random-generator)) (parameterize ([current-pseudo-random-generator r]) (random-seed seed) (pixels->picture 200 200 (apply bytes (for/list ([i 160000]) (if (= 3 (modulo i 4)) 255 (random 256)))))))
;; pages that say when they are drawn, each with a picture of its own
(define (noisy-pages count on-draw)
  (for/list ([i count]) (print-page 200 200 (lambda (g) (on-draw i) (draw-image! g (noise i) 0 0)))))

(test-case "a PDF made a page at a turn is the one made at once, and each page is drawn and written before the next"
  (define out (open-output-bytes))
  (define-values (sizes told turns done?) (values '() '() 0 #f))
  (define pages (noisy-pages 5 (lambda (_) (set! sizes (cons (file-position out) sizes)))))
  (define (turn!) (unless done? (set! turns (add1 turns)) (call-soon turn!)))
  (turn!)
  (pages->pdf-soon pages out #:title "Noise" #:on-progress (lambda (d) (set! told (cons d told))) (lambda () (set! done? #t)))
  (check-equal? sizes '() "it returns at once")
  (turn-until (lambda () done?))
  (define (undated b) (regexp-replace* #rx#"(D:[0-9]+|/ID [^\n]*|uuid:[-0-9a-f]+)" b #""))
  (check-equal? (undated (get-output-bytes out)) (undated (pages->pdf (noisy-pages 5 void) #:title "Noise")))
  (define in-order (reverse sizes))
  (check-equal? (length in-order) 5)
  (for ([a in-order] [b (cdr in-order)]) (check-true (> (- b a) 100000) "the last page's picture was written"))
  (check-equal? (reverse told) '(1/6 1/3 1/2 2/3 5/6))
  (check-true (>= turns 5) (format "~a turns" turns)))

;; what the loop says of a callback that failed
(define (reported thunk)
  (define heard (make-log-receiver (current-logger) 'error 'rally))
  (thunk)
  (let loop ([said ""]) (define v (sync/timeout 0 heard)) (if v (loop (string-append said (vector-ref v 1))) said)))

(test-case "a PDF that is stopped, or whose page fails, ends there"
  (define-values (drawn done?) (values 0 #f))
  (define (start pages) (pages->pdf-soon pages (open-output-bytes) (lambda () (set! done? #t))))
  (define stop! (start (noisy-pages 5 (lambda (i) (set! drawn (add1 drawn)) (when (= i 1) (call-soon (lambda () (stop!))))))))
  (turn-until (lambda () (= drawn 2)))
  (for ([_ 20]) (run-host-step!))
  (stop!)
  (check-true (<= drawn 3) (format "~a drawn" drawn))
  (check-regexp-match #rx"no such scan" (reported (lambda ()
                                                    (start (noisy-pages 3 (lambda (i) (when (= i 1) (error "no such scan")))))
                                                    (for ([_ 20]) (run-host-step!)))))
  (check-false done?)
  (define problems '())
  (define (problem! x) (set! problems (cons (exn-message x) problems)))
  (check-equal? (reported (lambda ()
                            (pages->pdf-soon (noisy-pages 3 (lambda (i) (when (= i 1) (error "no such scan")))) (open-output-bytes) #:on-problem problem! (lambda () (set! done? #t)))
                            (paginate-text-soon (long-document) (page-setup #:paper '(300 . 400) #:margins 50 #:footer (lambda (_n _count) (error "no such footer")))
                                                #:on-problem problem! (lambda (_) (set! done? #t)))
                            (turn-until (lambda () (= 2 (length problems))))
                            (for ([_ 20]) (run-host-step!)))) "")
  (check-equal? (sort problems string<?) '("no such footer" "no such scan") "each program hears it once (#769)")
  (check-false done?))

(test-case "the file for the system's dialog is whole when it is given, and none is left of one that fails"
  (define (left-over) (filter (lambda (f) (regexp-match? #rx"^rally-print-" f)) (map path->string (directory-list test-temp-dir))))
  (define told '())
  (define (made pages)
    (define got 'none)
    (set! told '())
    (define raised (reported (lambda ()
                               (pdf-file-soon pages "T" call-soon (lambda (d) (set! told (cons d told))) (lambda (f) (set! got f)))
                               (turn-until (lambda () (not (eq? got 'none)))) (for ([_ 5]) (run-host-step!)))))
    (values got raised))
  (define-values (file wrong) (made (noisy-pages 2 void)))
  (check-equal? wrong "")
  (check-regexp-match #rx#"^%PDF.*%%EOF\n?$" (file->bytes file))
  (unless (eq? (system-type) 'windows) (check-equal? (file-or-directory-permissions file 'bits) #o600))
  (check-equal? (length (left-over)) 1)
  (check-equal? (reverse told) '(1/3 2/3 1) "1 once the file is whole")
  (delete-file file)
  (define-values (none raised) (made (noisy-pages 2 (lambda (i) (when (= i 1) (error "no such scan"))))))
  (check-false none)
  (check-equal? told '(1/3) "never 1")
  (check-regexp-match #rx"no such scan" raised)
  (check-equal? (left-over) '()))

(test-case "pages that nobody wants any more are not made"
  (define given? #f)
  (define told 0)
  (define stop! (paginate-text-soon (long-document) numbered (lambda (_) (set! given? #t)) #:on-progress (lambda (_) (set! told (add1 told)) (when (= told 2) (stop!)))))
  (turn-until (lambda () (= told 2)))
  (for ([_ 50]) (run-host-step!))
  (check-equal? (list given? told) '(#f 2))
  (define stop-first! (paginate-text-soon (long-document) numbered (lambda (_) (set! given? #t))))
  (stop-first!) (stop-first!)
  (for ([_ 50]) (run-host-step!))
  (check-false given?))

(test-case "the dialog's answer comes back"
  (define w (open-window (text "a window")))
  (define pages (paginate (paper 1)))
  (define-values (said told) (values '() '()))
  (define (ask) (check-true (print-pages! w pages #:title "Report" #:on-progress (lambda (d) (set! told (cons d told))) #:then (lambda (printed?) (set! said (cons printed? said))))))
  (define (turns) (for ([_ 4]) (run-host-step!)))
  (turns)
  (ask) (turns)
  (define asked #f)
  (parameterize ([current-print-answer (lambda (title pages) (set! asked (list title (length pages))) #t)]) (ask) (turns))
  (check-equal? said '(#t #f))
  (check-equal? asked '("Report" 1))
  (check-equal? told '(1) "nothing is drawn for a person who cancels")
  (window-close! w)
  (check-exn exn:fail:contract? (lambda () (print-pages! w pages))))

(test-case "pages are laid out again for other paper that the person chose, and only then (#558)"
  (define w (open-window (text "a window")))
  (define pages (paginate (paper 1) #:paper 'a4))
  (define asked '())
  (define said '())
  (define (print-on size)
    (parameterize ([current-print-answer (lambda (title pages) size)])
      (print-pages! w pages #:for-paper (lambda (w h) (set! asked (cons (cons w h) asked)) (paginate (paper 1) #:paper (cons w h)))
                    #:then (lambda (printed?) (set! said (cons printed? said))))
      (for ([_ 4]) (run-host-step!))))
  (print-on '(612 . 792))
  (print-on (cons 595 842))                ; A4, as a printer rounds it
  (print-on #f)
  (check-equal? asked '((612 . 792)))
  (check-equal? said '(#f #t #t))
  (window-close! w)
  (define (sizes for-paper w h) (map (lambda (p) (cons (print-page-width p) (print-page-height p))) (pages-on pages for-paper w h)))
  (check-equal? (sizes (lambda (w h) (paginate (paper 1) #:paper (cons w h))) 300 400) '((300 . 400)))
  (check-equal? (pages-on pages #f 300 400) pages)
  (check-equal? (pages-on pages void 300 400) pages "what is no pages, as when for-paper failed, leaves those there are"))

;; ---- what a page may not end in (#498) ----------------------------------------------------------------

;; An element of 200 by high that draws what draw does.
(define-element drawn
  #:properties (properties [high 400 measure] [draw void paint])
  #:intrinsic (lambda (el) (size 200 (property el 'high)))
  #:paint (lambda (el g w h) ((property el 'draw) g)))
(define red-square (pixels->picture 10 10 (apply bytes-append (make-list 100 (bytes 255 0 0 255)))))
;; How far down the drawing each page starts, on paper with 160 between its margins, and the kinds of operation on each.
(define (pages-of draw #:high [high 400]) (paginate (drawn #:high high #:draw draw) #:paper '(240 . 200) #:margins 20))
(define (shown-on page)
  (define g (make-gfx 240 200 1))
  ((print-page-draw page) g)
  (match (recorded g)
    [(list (vector 'clip 0 20 240 160 (list (vector 'translate 20 dy ops)))) (cons (- 20 dy) ops)]
    [(list (vector 'clip 0 20 240 160 '())) (cons #f '())]))
(define (starts draw #:high [high 400]) (map (lambda (p) (car (shown-on p))) (pages-of draw #:high high)))
;; draw, and a line far below, so that there is more than one page
(define ((and-below draw) g) (draw g) (fill-rect! g "black" 0 390 10 1))
(define (kinds page) (let loop ([ops (cdr (shown-on page))])
                       (append-map (match-lambda [(vector 'translate _ _ inner) (loop inner)]
                                                 [(vector (and k (or 'clip 'opacity)) _ ... (? list? inner)) (cons k (loop inner))]
                                                 [op (list (vector-ref op 0))]) ops)))

(test-case "a page ends above a picture and above every kind of small shape that would not fit whole"
  (for ([draw (list (lambda (g) (draw-image! g red-square 0 150 #:size '(10 . 30)))
                    (lambda (g) (draw-image! g red-square 0 155))
                    (lambda (g) (draw-image! g red-square 0 155 #:part '(0 0 5 8)))
                    (lambda (g) (draw-image-scaled! g red-square 0 150 10 30))
                    (lambda (g) (fill-rect! g "red" 0 150 10 30))
                    (lambda (g) (fill-rounded-rect! g "red" 0 150 10 30 4))
                    (lambda (g) (stroke-rect! g "red" 2 0 151 10 30))
                    (lambda (g) (stroke-rounded-rect! g "red" 2 0 151 10 30 4))
                    (lambda (g) (stroke-line! g "red" 2 0 180 10 151))
                    (lambda (g) (fill-path! g "red" (path '((move 0 0) (line 10 5) (curve 1 2 3 4 5 30) (close))) 0 150)))]
        [top '(150 155 155 150 150 150 150 150 150 150)] [i (in-naturals)])
    (check-equal? (take (starts (and-below draw)) 2) (list 0 top) (format "shape ~a" i))))

(test-case "what is in a moved, cut or half clear group counts where it shows"
  (define (square g) (fill-rect! g "red" 0 0 10 30))
  (check-equal? (second (starts (and-below (lambda (g) (call-with-translation g 5 150 (lambda () (square g))))))) 150)
  (check-equal? (second (starts (and-below (lambda (g) (call-with-opacity g 0.5 0 0 200 300 (lambda () (call-with-translation g 0 150 (lambda () (square g))))))))) 150)
  (check-equal? (second (starts (and-below (lambda (g) (call-with-clip g 0 158 200 100 (lambda () (call-with-translation g 0 150 (lambda () (square g))))))))) 158)
  (check-equal? (second (starts (and-below (lambda (g) (call-with-clip g 0 0 200 155 (lambda () (call-with-translation g 0 150 (lambda () (square g))))))))) 160
                "nothing of it shows below the cut"))

(test-case "a tall shape is a ground, which a page may end in, and is drawn on each page that it is on"
  (define pages (pages-of (lambda (g) (fill-rect! g "white" 0 0 200 400) (fill-rect! g "red" 0 150 10 30) (stroke-line! g "red" 1 0 300 9 300))))
  (check-equal? (map (lambda (p) (car (shown-on p))) pages) '(0 150 310))
  (check-equal? (map kinds pages) '((fill-rect) (fill-rect fill-rect stroke-line) (fill-rect))))

(test-case "a group is on the pages that some of it shows on, and an empty outline on none"
  (define pages
    (pages-of (lambda (g)
                (call-with-clip g 0 0 200 100 (lambda () (fill-rect! g "red" 0 10 10 10)))
                (call-with-opacity g 0.5 0 200 200 50 (lambda () (fill-rect! g "red" 0 210 10 10)))
                (fill-path! g "red" (path '()) 0 0)
                (fill-rect! g "black" 0 390 10 1))))
  (check-equal? (map kinds pages) '((clip fill-rect) (opacity fill-rect) (fill-rect))))
