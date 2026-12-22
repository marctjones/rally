#lang racket/base
;; Rally MVP 3 (issue #18): one list-view over a data source, for flat lists and trees. Headless.
(require rackunit (only-in racket/class send) (only-in racket/math exact-floor) racket/list racket/string
         "../geom.rkt" "../element.rkt" "../layout.rkt" "../root.rkt" "../input.rkt" "../item-source.rkt" "../accessibility.rkt" (only-in "../private/display-list.rkt" call-with-replay-check)
         "../controls/base.rkt" "../elements/list-view.rkt" (only-in "../theme.rkt" theme-metric) "../theme/default.rkt" "../host/headless.rkt")

;; A file tree: an item is a path (a list of names); a folder is one with children.
(define fs
  (hash '() '("src" "docs" "README.md")
        '("src") '("main.rkt" "lib" "util.rkt")
        '("src" "lib") '("a.rkt" "b.rkt")
        '("docs") '("guide.md")))
(define (kids p) (for/list ([n (in-list (hash-ref fs p '()))]) (append p (list n))))
(define (folder? p) (hash-has-key? fs p))
(define files (tree-source (kids '()) kids #:label last #:leaf? (lambda (p) (not (folder? p)))
                           #:icon (lambda (p) (if (folder? p) 'folder 'document))))

(define (labels el)
  (define rs (list-view-rows el))
  (for/list ([i (in-range (rows-count rs))])
    (define r (rows-ref rs i))
    (string-append (make-string (* 2 (source-row-depth r)) #\space) (last (source-row-key r))
                   (case (source-row-kind r) [(expanded) " -"] [(collapsed) " +"] [else ""]))))

(define tree-view
  (make-keyword-procedure
   (lambda (kws vals)
     (define el (keyword-apply list-view kws vals '()))
     (set-property! el 'source files)
     el)))
(define (setup el [w 240] [h 200])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (headless-frame! hl)
  (root-focus! (headless-root hl) el)
  hl)

(test-case "sources: a flat list is made a row at a time; a tree walks its open branches"
  (define asked 0)
  (define big (list-source (build-vector 100000 values) #:label (lambda (i) (set! asked (add1 asked)) (format "Row ~a" i))))
  (define rs (source-rows big (hash)))
  (check-equal? (rows-count rs) 100000)
  (check-equal? asked 0 "nothing is labelled up front")
  (check-equal? (source-row-key (rows-ref rs 99999)) 99999)
  (check-equal? (rows-index rs 500) 500)
  (define t (source-rows files (hash '("src") #t)))
  (check-equal? (map source-row-key (for/list ([i (in-range (rows-count t))]) (rows-ref t i)))
                '(("src") ("src" "main.rkt") ("src" "lib") ("src" "util.rkt") ("docs") ("README.md")))
  (check-equal? (rows-parent-index t 2) 0)
  (check-false (rows-parent-index t 4)))

(test-case "keyboard: Right opens then enters, Left closes then climbs, Home and End"
  (define el (tree-view #:selected '("src")))
  (define hl (setup el))
  (check-equal? (labels el) '("src +" "docs +" "README.md"))
  (headless-key! hl 'right)
  (check-equal? (labels el) '("src -" "  main.rkt" "  lib +" "  util.rkt" "docs +" "README.md"))
  (check-equal? (property el 'selected) '("src") "opening does not move the selection")
  (headless-key! hl 'right)
  (check-equal? (property el 'selected) '("src" "main.rkt") "Right on an open row: its first child")
  (headless-key! hl 'down) (headless-key! hl 'right)
  (check-equal? (property el 'selected) '("src" "lib"))
  (check-equal? (length (labels el)) 8 "lib opened")
  (headless-key! hl 'right) (headless-key! hl 'right)
  (check-equal? (property el 'selected) '("src" "lib" "a.rkt") "Right on a leaf stays")
  (headless-key! hl 'left)
  (check-equal? (property el 'selected) '("src" "lib") "Left on a leaf: its parent")
  (headless-key! hl 'left)
  (check-equal? (labels el) '("src -" "  main.rkt" "  lib +" "  util.rkt" "docs +" "README.md") "Left on an open row closes it")
  (headless-key! hl 'end)
  (check-equal? (property el 'selected) '("README.md"))
  (headless-key! hl 'home)
  (check-equal? (property el 'selected) '("src")))

(test-case "closing a branch over the selection moves it to the row that closed"
  (define el (tree-view #:selected '("src" "lib" "b.rkt") #:expanded (hash '("src") #t '("src" "lib") #t)))
  (define hl (setup el))
  (list-view-expand! el '("src") #f)
  (check-equal? (property el 'selected) '("src"))
  (list-view-expand! el '("src") #t)
  (check-equal? (length (labels el)) 8 "the inner branch stays open")
  (check-equal? (property el 'selected) '("src")))

(test-case "type-ahead: a letter jumps to the next match; letters typed together add up"
  (define el (tree-view #:selected '("src") #:expanded (hash '("src") #t)))
  (define hl (setup el))
  (define (pause!) (hash-remove! (element-data el) 'type-ahead))   ; as if a second went by
  (headless-key! hl #\u)
  (check-equal? (property el 'selected) '("src" "util.rkt"))
  (pause!) (headless-key! hl #\r)
  (check-equal? (property el 'selected) '("README.md"))
  (pause!) (headless-key! hl #\m)
  (check-equal? (property el 'selected) '("src" "main.rkt") "wraps round")
  (pause!) (headless-key! hl #\d) (headless-key! hl #\o)
  (check-equal? (property el 'selected) '("docs") "d then o: one prefix")
  (headless-key! hl #\x)
  (check-equal? (property el 'selected) '("docs") "no match: the selection stays"))

(test-case "the pointer: a press selects, the chevron toggles, a double click opens and activates"
  (define activated '())
  (define el (tree-view #:on-activate (lambda (it) (set! activated (cons it activated)))))
  (define hl (setup el))
  (define rh (look-ref (element-look el) 'control-height))
  (headless-click! hl 120 (+ rh (quotient rh 2)))
  (check-equal? (property el 'selected) '("docs"))
  (headless-click! hl 14 (quotient rh 2))
  (check-equal? (take (labels el) 2) '("src -" "  main.rkt") "the chevron opened src")
  (check-equal? (property el 'selected) '("docs") "without selecting it")
  (root-pointer! (headless-root hl) 'pointer-down 120 (+ (* 4 rh) 3))
  (root-pointer! (headless-root hl) 'pointer-up 120 (+ (* 4 rh) 3))
  (root-pointer! (headless-root hl) 'pointer-down 120 (+ (* 4 rh) 3) #:clicks 2)
  (root-pointer! (headless-root hl) 'pointer-up 120 (+ (* 4 rh) 3) #:clicks 2)
  (headless-frame! hl)
  (check-equal? (property el 'selected) '("docs"))
  (check-equal? activated '(("docs")))
  (check-equal? (list-ref (labels el) 5) "  guide.md" "the double click opened docs"))

(test-case "#:activate-on 'click: one click activates a row, once; the chevron still only toggles"
  (define activated '())
  (define el (tree-view #:activate-on 'click #:on-activate (lambda (it) (set! activated (cons it activated)))))
  (define hl (setup el))
  (define rh (look-ref (element-look el) 'control-height))
  (headless-click! hl 120 (+ (* 2 rh) (quotient rh 2)))
  (check-equal? activated '(("README.md")))
  (headless-click! hl 14 (quotient rh 2))
  (check-equal? activated '(("README.md")) "the chevron activates nothing")
  (check-equal? (take (labels el) 2) '("src -" "  main.rkt"))
  ;; a double click is one activation, not two
  (define y (+ rh (quotient rh 2)))
  (root-pointer! (headless-root hl) 'pointer-down 120 y)
  (root-pointer! (headless-root hl) 'pointer-up 120 y)
  (root-pointer! (headless-root hl) 'pointer-down 120 y #:clicks 2)
  (root-pointer! (headless-root hl) 'pointer-up 120 y #:clicks 2)
  (check-equal? activated '(("src" "main.rkt") ("README.md"))))

(test-case "virtualized: 100,000 rows draw and scroll; only the rows in view are reported"
  (define el (list-view #:source (list-source (build-vector 100000 values) #:label (lambda (i) (format "Row ~a" i)))))
  (define hl (setup el 200 240))
  (headless-key! hl 'end)
  (check-equal? (property el 'selected) 99999)
  (define n (list-view-visible-rows el))
  (check-equal? (list-view-top el) (- 100000 n))
  (define t (accessibility-tree el))
  (check-equal? (first t) 'list)
  (check-equal? (length (fifth t)) n)
  (check-equal? (second (last (fifth t))) "Row 99999"))

(test-case "virtualized: paging, the wheel and a click draw only a page of rows at a time"
  (define drawn 0)
  (define el (list-view #:row-height 20 #:grow 1
                    #:source (list-source (build-vector 100000 values)
                                          #:label (lambda (i) (set! drawn (add1 drawn)) (format "Row ~a" i)))))
  (define hl (make-headless (column el) #:width 300 #:height 200 #:theme light-theme))
  (check-equal? (list-view-visible-rows el) 10)
  (check-true (<= drawn 11) "the first frame draws the ten rows in view and the next, partly shown")
  (root-focus! (headless-root hl) el)
  (set! drawn 0)
  (define t0 (current-inexact-milliseconds))
  (for ([i 50]) (headless-key! hl 'page-down))
  (check-true (< (- (current-inexact-milliseconds) t0) 2000) "fifty pages in well under two seconds")
  (check-true (<= drawn (* 51 11)) "each frame draws one page of rows")
  (define top (list-view-top el))
  (root-pointer! (headless-root hl) 'wheel 50 50 #:dy 3)
  (headless-frame! hl)
  ;; a notch is 48 px, two rows and eight pixels of the next: it shows in part, and a click below it finds its row
  (check-equal? (list-view-top el) (+ top 2))
  (check-equal? (rect-y (list-view-row-rect el (+ top 2))) -8)
  (headless-click! hl 50 45)
  (check-equal? (property el 'selected) (+ (list-view-top el) 2)))

(test-case "a list scrolls by pixels: a slow trackpad adds up, the ends hold, and a key shows the whole row (#267)"
  (define el (list-view #:row-height 20 #:grow 1 #:columns '(("Name" #f))
                        #:source (list-source (build-vector 100 values) #:label number->string)))
  (define hl (make-headless (column el) #:width 300 #:height 130 #:theme light-theme))   ; 110 px of rows: five and a half
  (define (wheel! pixels) (root-pointer! (headless-root hl) 'wheel 50 50 #:dy (/ pixels wheel-step)) (headless-frame! hl))
  (define (top-y) (- (rect-y (list-view-row-rect el 0)) 20))    ; the headings are a row high
  (for ([i 40]) (wheel! 1/4))
  (check-equal? (top-y) -10)
  (check-equal? (list-view-top el) 0)
  (wheel! 15)
  (check-equal? (list-view-top el) 1)
  (wheel! 100000)
  (check-equal? (rect-bottom (list-view-row-rect el 99)) 130 "the last row ends at the bottom")
  (wheel! -100000)
  (check-equal? (top-y) 0)
  ;; the row under the headings that shows in part is brought into view whole, by no more than that takes
  (root-focus! (headless-root hl) el)
  (list-view-select! el 5)
  (check-equal? (top-y) -10 "row 5 was cut at the bottom")
  (wheel! 25)
  (list-view-select! el 1)
  (check-equal? (rect-y (list-view-row-rect el 1)) 20 "row 1 was cut at the headings")
  ;; what is on screen is what a full paint draws, part rows and all
  (define-values (stale compared) (call-with-replay-check (lambda () (for ([i 12]) (wheel! 7)))))
  (check-equal? stale '())
  ;; the rows told to assistive technology are the ones that show, the first and the last in part
  (wheel! -100000) (wheel! 10)
  (check-equal? (map second (fifth (accessibility-tree el))) '("0" "1" "2" "3" "4" "5")))

(test-case "a menu is as wide as its titles beside a column for check marks and icons (#266)"
  (define (menu-of . checks)
    (list-view #:role 'menu
               #:source (list-source '("Cut the selection" "Wrap long lines") #:label values
                                     #:detail (lambda (s) "Ctrl+X")
                                     #:checked? (lambda (s) (and (equal? s "Wrap long lines") (pair? checks) (car checks))))))
  (define (width el)
    (define hl (make-headless (row el) #:width 600 #:height 200 #:theme light-theme))
    (headless-frame! hl)
    (rect-w (element-bounds el)))
  (define plain (width (menu-of)))
  (check-equal? (width (menu-of 'off)) (+ plain 22) "every row is set in, the longest one too")
  (check-equal? (width (menu-of 'on)) (+ plain 22)))

(test-case "every theme draws it: selection, hover, the chevron, right to left"
  (for ([th (list light-theme dark-theme high-contrast-theme)])
    (define el (tree-view #:selected '("docs") #:expanded (hash '("src") #t)))
    (define hl (make-headless el #:width 240 #:height 200 #:theme th))
    (headless-frame! hl)
    (headless-move! hl 100 10)
    (headless-paint-all! hl)
    (check-true (positive? (rows-count (list-view-rows el)))))
  (define el (tree-view #:expanded (hash '("src") #t) #:direction 'rtl #:selected '("src")))
  (define hl (setup el))
  (headless-key! hl 'left)
  (check-equal? (property el 'selected) '("src" "main.rkt") "right to left: Left goes in")
  (headless-paint-all! hl))

(test-case "columns: a heading row above the rows, cells from the source, dimmed rows still chosen"
  (define picked #f)
  (define cmds '(("Save" "File" "Ctrl+S") ("Undo" "Edit" "Ctrl+Z") ("Wrap" "View" "")))
  (define lv (list-view #:source (list-source cmds #:label first #:cells cdr #:key first
                                              #:dimmed? (lambda (c) (equal? (first c) "Undo")))
                        #:columns '(("Command" #f) ("Category" 80) ("Shortcut" 80))
                        #:on-activate (lambda (c) (set! picked (first c)))))
  (define hl (make-headless (column #:padding 0 lv) #:width 360 #:height 200 #:theme light-theme))
  (define rh (rect-h (list-view-row-rect lv 0)))
  (check-true (> (rect-y (list-view-row-rect lv 0)) 0) "the first row is below the headings")
  (define b (element-absolute-bounds lv))
  (headless-click! hl (+ (rect-x b) 20) (+ (rect-y b) 2))
  (check-false (property lv 'selected) "a click on the headings chooses nothing")
  (define r1 (list-view-row-rect lv 1))
  (headless-click! hl (+ (rect-x b) 20) (+ (rect-y b) (rect-y r1) (/ rh 2)))
  (headless-key! hl 'enter)
  (check-equal? picked "Undo" "a dimmed row is chosen like any other"))

(test-case "columns: each at its start, its middle or its end, the heading over it too; the start follows the direction (#304)"
  ;; for the heading and for the row: the middle of the ink in the second column, as a part of its width
  (define (inks align direction #:sorted [sorted #f])
    (define lv (list-view #:source (list-source '(x) #:label (lambda (_) "") #:cells (lambda (_) '("i"))) #:row-height 30
                          #:columns `(("" #f) ("i" 100 ,align)) #:sorted sorted #:direction direction))
    (define hl (make-headless (column #:padding 0 lv) #:width 300 #:height 60 #:theme light-theme))
    (define bm (headless-bitmap hl))
    (define w (send bm get-width))
    (define scale (/ w 300))
    (define inset (theme-metric light-theme 'list-inset))
    (define from (if (eq? direction 'ltr) (- 300 100 inset) inset))
    (for/list ([band '((8 22) (38 52))])
      (define columns
        (for*/list ([x (in-range (* scale (- from 2)) (* scale (+ from 100)))]
                    #:when (let ([px (lambda (y) (let ([b (make-bytes 4)]) (send bm get-argb-pixels (exact-floor x) y 1 1 b) b))])
                             (define paper (px (exact-floor (* scale (car band)))))
                             (for/or ([y (in-range (exact-floor (* scale (car band))) (exact-floor (* scale (cadr band))))]) (not (equal? (px y) paper)))))
          (/ x scale)))
      (define at (- (/ (+ (apply min columns) (apply max columns)) 2) from))
      (cond [(< at 12) 'left] [(< 38 at 58) 'middle] [(> at 85) 'right] [else at])))
  (check-equal? (for/list ([a '(start center end)]) (inks a 'ltr)) '((left left) (middle middle) (right right)))
  (check-equal? (for/list ([a '(start center end)]) (inks a 'rtl)) '((right right) (middle middle) (left left))))

(test-case "empty: a list with no rows says so"
  (define lv (list-view #:source (list-source '()) #:empty "Nothing matches"))
  (define hl (make-headless (column lv) #:width 200 #:height 100 #:theme light-theme))
  (check-equal? (property lv 'empty) "Nothing matches")
  (check-not-exn (lambda () (headless-paint-all! hl))))
