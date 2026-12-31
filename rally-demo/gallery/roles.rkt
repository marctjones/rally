#lang racket/base
;; The gallery's page of what a screen reader is told that things are (P3-1): headings, landmarks, notices and the rest, each beside its word.
(require racket/contract/base racket/list
         "page.rkt" "../../rally/main.rkt" "../../rally/element.rkt" (only-in "../../rally/draw.rkt" fill-rect!)
         "../../rally-kit/calendar.rkt" "../../rally-kit/color-picker.rkt" "../../rally-kit/console.rkt" "../../rally-kit/failure-bar.rkt" "../../rally-kit/info-bar.rkt"
         "../../rally-kit/nav-sidebar.rkt" "../../rally-kit/time-picker.rkt"
         (only-in "../../rally/describe.rkt" table/data item) (only-in "../../rally/description.rkt" render-view)
         (only-in "../../rally/test.rkt" headless-frame!))
(provide (contract-out [role-pages (listof page?)]))

;; What is shown for each word, as text or as the element that says it by itself.
(define (samples)
  (define talk (make-transcript #:prompt #f))
  (transcript-add! talk "Copied 3 files\n")
  (define (words role s . more) (text s #:role role #:key role #:wrap? #t))
  (define (place role s) (column #:role role #:key role #:name s (text s)))
  (list
   (cons 'heading (column #:gap 4 (text "The workshop" #:role 'heading #:level 1 #:key 'heading #:style-class 'heading) (text "Tools" #:role 'heading #:key 'plain-heading)))
   (cons 'paragraph (words 'paragraph "Saws are on the left, planes on the right."))
   (cons 'document (place 'document "Letter to Ada"))
   (cons 'article (place 'article "A review of a plane"))
   (cons 'figure (column #:role 'figure #:key 'figure #:name "Sales in May" #:gap 4
                         (canvas (lambda (g w h look) (for ([v (in-list '(10 18 26))] [i (in-naturals)]) (fill-rect! g "#0F6CBD" (* i 22) (- h v) 16 v)))
                                 #:key 'canvas #:name "Bars that grow" #:width 70 #:height 28)
                         (words 'caption "Sales grew each week")))
   (cons 'list-marker (row #:gap 6 (text "1." #:role 'list-marker #:key 'list-marker) (text "Cut the boards")))
   (cons 'table (render-view (table/data #:key 'table #:name "Parts" #:columns '("Part" "Price") #:height 80 (list (item 'wheel "Wheel" #:cells '("12")) (item 'bell "Bell" #:cells '("3"))))))
   (cons 'main (place 'main "The letter"))
   (cons 'search (row #:role 'search #:key 'search (text-field "" #:name "Find" #:width 160)))
   (cons 'region (place 'region "Orders"))
   (cons 'navigation (nav-sidebar (list (tab "General" (lambda () (text "General"))) (tab "Accounts" (lambda () (text "Accounts")))) #:sidebar-width 130 #:height 80))
   (cons 'alert (row #:role 'alert #:key 'alert (text "The letter could not be sent")))
   (cons 'status (info-bar "This file is read-only."))
   (cons 'log (console talk #:height 50))
   (cons 'meter (progress #:key 'meter #:name "Disk in use" #:value 0.7 #:role 'meter))
   (cons 'scroll-bar (scroll-area #:key 'area #:height 50 (column (for/list ([i (in-range 1 9)]) (text (format "Line ~a" i))))))
   (cons 'status-bar (row #:role 'status-bar #:key 'status-bar (text "Page 3 of 12")))
   (cons 'date-field (date-picker #:name "Due" #:value (day 2026 12 22)))
   (cons 'time-field (time-picker #:name "Starts" #:value (date 0 30 9 22 12 2026 2 355 #f 0)))
   (cons 'color-well (color-picker #:value "#107C10"))
   (cons 'application (place 'application "A game board"))))

(define (roles-view)
  (scroll-area #:grow 1 #:key 'page
               (grid #:columns (list (px 120) (fr 1)) #:rows (map (lambda (_) auto) (samples)) #:column-gap 12 #:row-gap 14 #:padding 12
                     (for/list ([s (in-list (samples))] [i (in-naturals)])
                       (list (text (symbol->string (car s)) #:grid-row i #:grid-column 0 #:style-class 'secondary)
                             (column #:grid-row i #:grid-column 1 #:align 'start (cdr s)))))))

;; Every node that a screen reader is given.
(define (nodes el)
  (append-map (let all ([n #f]) (lambda (n) (cons n (append-map (all n) (accessibility-node-children n))))) (accessibility-nodes el)))
(define (with-role el role) (filter (lambda (n) (eq? (accessibility-node-role n) role)) (nodes el)))
(define (level-of n) (cdr (assq 'level (accessibility-node-extras n))))

(define (says role) (check (format "something says that it is ~a" role) (lambda (hl el) (expect (symbol->string role) (pair? (with-role el role)) #t))))
(define new-roles
  '(heading paragraph document article figure caption list-marker table main navigation search region alert status log meter scroll-bar status-bar
            date-field time-field color-well application canvas))

(define role-pages
  (list
   (page 'roles "Roles" #:icon 'info
         #:about "What a screen reader is told that a thing is. It jumps from heading to heading and from landmark to landmark, and says a notice when it comes. Each word is beside something that says it."
         #:view roles-view
         #:checks
         (append
          (list (check "a heading says its level, and one without is of the second"
                       (lambda (hl el) (expect "levels" (map level-of (with-role el 'heading)) '(1 2))))
                (check "a table has rows of cells"
                       (lambda (hl el)
                         (define rows (filter (lambda (n) (eq? (accessibility-node-role n) 'row)) (accessibility-node-children (car (with-role el 'table)))))
                         (expect "cells" (map (lambda (r) (map accessibility-node-name (accessibility-node-children r))) rows) '(("Wheel" "12") ("Bell" "3"))))))
          (map says new-roles)))))
