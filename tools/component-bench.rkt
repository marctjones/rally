#lang racket/base
;; What each control costs, and which functions take the time (rally #429). Headless: it opens no window.
;;
;;   racket tools/component-bench.rkt [--only NAME,...] [--copies 100] [--runs 5]    every control
;;   racket tools/component-bench.rkt --pages [--only ID,...]                        the gallery's pages, each by its own exercise
;;   racket tools/component-bench.rkt --profile NAME [--seconds 5] [--top 25]        a control, a page or a hot spot, by function
;;
;; For each control, with --copies of it in one window that shows them all:
;;   elements   that one copy is made of
;;   make us    to make a copy, before it is in a window
;;   first us   the first frame, for each copy: its style, layout and paint
;;   KB         that Racket holds for a copy once it has been shown; what Skia holds is not in it
;;   change ms  one copy given another value, and the frame after it: the median and the slowest of 100
;;   alloc KB   allocated by that change and its frame
;; make, first and KB are less what the same window takes with nothing in it. The times are the median of --runs.
;;
;; The hot spots, for --profile: keyed (a row put first in a keyed list of 10,000), tree-open (a branch among 100,000 rows),
;; theme (light and dark in turn over a form), typing-large (a letter in 60,000 lines in the demo editor).
;; The profiler asks every thread each millisecond where it is, so what takes a few samples only is noise. It sees Racket's
;; functions, those that the compiler did not put into their callers; a call to Skia counts for the function that makes it.
(require racket/list racket/format racket/string racket/cmdline racket/runtime-path
         "../main.rkt" "../element.rkt" "../editor.rkt" "../draw.rkt" "../host/headless.rkt"
         (only-in "../view.rkt" keyed-children!))
(define-runtime-path page.rkt "../demo/gallery/page.rkt")
(define-runtime-path gallery.rkt "../demo/gallery.rkt")
(define-runtime-path editor.rkt "../demo/editor.rkt")

(define only #f) (define copies 100) (define runs 5) (define pages? #f) (define profiled #f) (define seconds 5) (define top 25)
(command-line #:program "component-bench"
              #:once-each
              ["--only" names "these controls or pages, with commas between" (set! only (map string->symbol (string-split names ",")))]
              ["--copies" n "of each control" (set! copies (string->number n))]
              ["--runs" n "timed for each figure" (set! runs (string->number n))]
              ["--pages" "the gallery's pages, by their exercises" (set! pages? #t)]
              ["--profile" name "the functions that take the time in this one" (set! profiled (string->symbol name))]
              ["--seconds" n "to profile for" (set! seconds (string->number n))]
              ["--top" n "functions shown" (set! top (string->number n))])
(define (wanted? name) (or (not only) (memq name only)))

;; ---- the controls -----------------------------------------------------------------------------------

;; make: -> an element, and a procedure of a step's number that changes it
(struct control (name make))
;; a control that shows a signal, which holds a and b in turn
(define (shows name a b make)
  (control name (lambda ()
                  (define s (signal a #:equal? eq?))
                  (values (make s) (lambda (i) (signal-set! s (if (even? i) b a)))))))
;; one that a procedure of the element changes
(define (changed name make change!)
  (control name (lambda () (define el (make)) (values el (lambda (i) (change! el i))))))

(define sizes '("Small" "Medium" "Large"))
(define rows (for/list ([i 200]) (format "Row ~a" i)))
(define (a-tree i) (if (< i 20) (for/list ([j 9]) (+ 100 (* 10 i) j)) '()))
(define cells (grid-source #:rows (lambda () 200) #:columns (lambda () 20) #:cell (lambda (r c) (format "~a, ~a" r c))))
(struct person (name age) #:transparent)
(define one-side (dock-layout (dock-tabs '(a b))))
(define other-side (dock-apply one-side (dock-select-edit 'b)))
(define ((filled color) g w h _look) (fill-rect! g 0 0 w h color))

(define controls
  (list
   (shows 'text "One" "Two" (lambda (s) (text s)))
   (shows 'icon 'document 'edit (lambda (s) (icon s)))
   (shows 'canvas (filled "red") (filled "blue") (lambda (s) (canvas s #:width 40 #:height 20)))
   (shows 'button "One" "Two" (lambda (s) (button s #:action void)))
   (shows 'icon-button #t #f (lambda (s) (icon-button 'edit #:name "Edit" #:action void #:enabled? s)))
   (shows 'checkbox #f #t (lambda (s) (checkbox "Option" #:checked? s)))
   (shows 'switch #f #t (lambda (s) (switch "Option" #:checked? s)))
   (shows 'radio-group 0 1 (lambda (s) (radio-group sizes #:name "Size" #:selection s)))
   (shows 'choice 0 1 (lambda (s) (choice sizes #:name "Size" #:selection s)))
   (shows 'text-field "One" "Two" (lambda (s) (text-field s #:name "Name" #:width 100)))
   (shows 'number-field 1 2 (lambda (s) (number-field s #:name "Guests" #:width 90)))
   (shows 'combo-box "Small" "Large" (lambda (s) (combo-box s sizes #:name "Size" #:width 100)))
   (shows 'text-area "One\nline" "Two\nlines" (lambda (s) (text-area s #:name "Note" #:lines 3 #:width 150)))
   (shows 'stepper #t #f (lambda (s) (stepper #:enabled? s)))
   (shows 'slider 20 70 (lambda (s) (slider #:name "Zoom" #:value s #:width 100)))
   (shows 'progress 1/4 3/4 (lambda (s) (progress #:name "Copying" #:value s #:width 100)))
   (shows 'reveal #f #t (lambda (s) (reveal #:open? s (text "Inside"))))
   (shows 'split-pane 40 60 (lambda (s) (split-pane (text "One") (text "Two") #:position s #:width 150 #:height 60)))
   (changed 'scroll-area
            (lambda () (scroll-area (apply column (for/list ([r (in-list (take rows 30))]) (text r))) #:width 150 #:height 100))
            (lambda (el i) (scroll-area-scroll-to! el (if (even? i) 40 0))))
   (shows 'tabs 0 1 (lambda (s) (tabs (list (tab "One" (text "First")) (tab "Two" (text "Second"))) #:name "Pages" #:selected s #:width 150 #:height 80)))
   (shows 'toolbar #t #f
          (lambda (s)
            (define (act id title icon) (action id title #:run void #:icon icon #:enabled? s))
            (toolbar #:name "Tools" (act 'open "Open" 'document) (act 'edit "Edit" 'edit) 'separator (act 'close "Close" 'dismiss))))
   (changed 'list-view
            (lambda () (list-view #:source (list-source rows) #:name "Rows" #:width 150 #:height 100))
            (lambda (el i) (list-view-scroll-to! el (list-ref rows (if (even? i) 100 0)))))
   (changed 'tree
            (lambda () (tree (range 20) a-tree #:name "Tree" #:width 150 #:height 100))
            (lambda (el i) (list-view-expand! el 0 (even? i))))
   (changed 'grid-view
            (lambda () (grid-view #:source cells #:name "Cells" #:width 250 #:height 100))
            (lambda (el i) (grid-view-scroll-to! el (if (even? i) 100 0) 0)))
   (changed 'data-grid
            (lambda () (data-grid #:source cells #:name "Cells" #:width 250 #:height 140))
            (lambda (el i) (grid-view-scroll-to! (data-grid-view el) (if (even? i) 100 0) 0)))
   (shows 'text-view (text-document "One\nline") (text-document "Two\nlines") (lambda (s) (text-view s #:name "Text" #:width 150 #:height 60)))
   (shows 'dock one-side other-side
          (lambda (s) (dock #:layout s #:pane (lambda (id) (text (format "Pane ~a" id))) #:tab (lambda (id) (dock-tab (format "~a" id)))
                            #:width 200 #:height 100)))
   (shows 'record-form (person "Ann" 30) (person "Bob" 40)
          (lambda (s) (record-form (list (record-field person name "Name") (record-field person age "Age" (number-entry #:min 0 #:max 120))) s #:width 220)))
   (shows 'popup #f #t (lambda (s) (row (text "Under it") (popup (text "Inside") #:open? s))))
   (shows 'dialog #f #t (lambda (s) (dialog #:title "New folder" #:open? s (text "Inside") (button "OK" #:action void))))))

;; ---- measuring --------------------------------------------------------------------------------------

(define (now) (current-inexact-milliseconds))
(define (allocated) (current-memory-use 'cumulative))
(define (held) (for ([_ 3]) (collect-garbage)) (current-memory-use))
(define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))
(define (count-elements el) (add1 (for/sum ([k (in-list (element-children el))]) (count-elements k))))
(define-syntax-rule (ms body ...) (let ([t0 (now)]) body ... (- (now) t0)))
;; tall enough that all the copies show
(define (shown els) (make-headless (apply wrap-row #:gap 4 #:align 'start els) #:width 1600 #:height 4000 #:theme light-theme))

;; -> ms to make n copies, ms of their first frame, and bytes held, the medians
(define (made make n)
  (define results
    (for/list ([_ runs])
      (define before (held))
      (define els #f)
      (define making (ms (set! els (for/list ([_ n]) (make)))))
      (define hl #f)
      (define showing (ms (set! hl (shown els))))
      (define bytes (- (held) before))
      (root-close! (headless-root hl))   ; hl is needed until here, so it was held
      (list making showing bytes)))
  (apply values (for/list ([i 3]) (median (map (lambda (r) (list-ref r i)) results)))))

;; steps of change!, each with its frame -> the times, and the bytes a step allocates
(define warm-up 10)
(define (stepped change! frame! [steps 100])
  (for ([i warm-up]) (change! i) (frame!))
  (collect-garbage)
  (define before (allocated))
  (define times (for/list ([i (in-range warm-up (+ warm-up steps))]) (ms (change! i) (frame!))))
  (values times (/ (- (allocated) before) steps)))

(define (number v [digits 1] [width 10]) (~r v #:precision (list '= digits) #:min-width width))
(define (measure-controls)
  (void (made void 0))
  (define-values (_making empty-showing empty-bytes) (made void 0))
  (printf "~a copies, ~a runs; a window with nothing in it: ~a ms, ~a KB\n" copies runs (number empty-showing 1 0) (number (/ empty-bytes 1000) 0 0))
  (printf "~a~a\n" (~a "control" #:width 14)
          (string-append* (for/list ([h '("elements" "make us" "first us" "KB" "change ms" "slowest" "alloc KB")]) (~a h #:min-width 10 #:align 'right))))
  (for ([c (in-list controls)] #:when (wanted? (control-name c)))
    (define (make) (let-values ([(el _change!) ((control-make c))]) el))
    (void (make-headless (make) #:theme light-theme))   ; the fonts and looks that the first one makes are not a copy's
    (define-values (making showing bytes) (made make copies))
    (define-values (el change!) ((control-make c)))
    (define hl (shown (cons el (for/list ([_ (sub1 copies)]) (make)))))
    (define-values (times step-bytes) (stepped change! (lambda () (headless-frame! hl))))
    (root-close! (headless-root hl))
    (define (each v) (/ v copies))
    (printf "~a~a~a~a~a~a~a~a\n" (~a (control-name c) #:width 14) (number (count-elements el) 0)
            (number (* 1000 (each making)) 0) (number (* 1000 (each (- showing empty-showing))) 0) (number (/ (each (- bytes empty-bytes)) 1000))
            (number (median times) 2) (number (apply max times) 2) (number (/ step-bytes 1000)))
    (flush-output)))

;; ---- the gallery's pages ----------------------------------------------------------------------------

;; Loaded when asked for: it brings rally/test, which no figure of a control should have in it.
(define (page-steps)
  (define (from name) (dynamic-require page.rkt name))
  (define exercise-start (from 'exercise-start))
  (for/list ([p (in-list (dynamic-require gallery.rkt 'gallery-pages))] #:when ((from 'page-exercise) p))
    (list ((from 'page-id) p) ((from 'exercise-what) ((from 'page-exercise) p))
          (lambda ()
            (define-values (hl el) ((from 'open-offscreen) p))
            (values ((exercise-start ((from 'page-exercise) p)) el (headless-root hl)) (lambda () (headless-frame! hl)))))))
(define (measure-pages)
  (printf "~a~a  the exercise\n" (~a "page" #:width 16) (string-append* (for/list ([h '("median ms" "p95" "slowest" "alloc KB")]) (~a h #:min-width 10 #:align 'right))))
  (for ([p (in-list (page-steps))] #:when (wanted? (first p)))
    (define-values (step! frame!) ((third p)))
    (define-values (times bytes) (stepped step! frame!))
    (define sorted (sort times <))
    (printf "~a~a~a~a~a  ~a\n" (~a (first p) #:width 16) (number (median times) 2) (number (list-ref sorted (quotient (* 95 (length sorted)) 100)) 2)
            (number (last sorted) 2) (number (/ bytes 1000)) (second p))
    (flush-output)))

;; ---- by function ------------------------------------------------------------------------------------

(define (in-window el change! #:width [w 1200] #:height [h 800])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (values (change! hl) (lambda () (headless-frame! hl))))
(define hot-spots
  (list
   (cons 'keyed
         (lambda ()
           (define items (signal (range 10000)))
           (define p (column))
           (keyed-children! p items #:key values #:make (lambda (_i) (canvas #f #:width 2 #:height 2)))
           (in-window p (lambda (_hl) (lambda (i) (signal-update! items (lambda (l) (if (even? i) (cons -1 l) (cdr l)))))))))
   (cons 'tree-open
         (lambda ()
           (define roots (range 0 100000 100))
           (define t (tree roots (lambda (i) (if (zero? (modulo i 100)) (range (+ i 1) (+ i 100)) '())) #:expanded roots #:name "Tree" #:grow 1))
           (in-window (column t) (lambda (_hl) (lambda (i) (list-view-expand! t 0 (odd? i)))))))
   (cons 'theme
         (lambda ()
           (define form (apply column #:gap 4 (for/list ([i 24]) (row #:gap 8 (text "Setting" #:width 100) (text-field "value" #:name "Value" #:width 260) (checkbox "Option")))))
           (in-window form (lambda (hl) (lambda (i) (root-set-theme! (headless-root hl) (if (even? i) dark-theme light-theme)))))))
   (cons 'typing-large
         (lambda ()
           (define (from name) (dynamic-require editor.rkt name))
           (define e ((from 'make-editor)))
           (define line "(define (a-function-~a first second) (list first second))\n")
           (define content (string-append* (for/list ([i 60000]) (format line i))))
           ((from 'editor-open!) e #:text content)
           (define el ((from 'editor-view) e))
           (in-window el
                      (lambda (hl)
                        (define v ((from 'editor-text-view) e))
                        (define r (headless-root hl))
                        (define middle (quotient (string-length content) 2))
                        (root-focus! r v)
                        (text-view-select! v middle middle)
                        ;; as a person types, so that what a key starts on another thread can run
                        (lambda (i) (sleep 0.05) (root-key! r 'key-down (integer->char (+ 97 (modulo (* 7 i) 26)))))))))))

(define (profile-one name)
  (define-values (step! frame!)
    (cond
      [(assq name hot-spots) => (lambda (h) ((cdr h)))]
      [(findf (lambda (c) (eq? name (control-name c))) controls)
       => (lambda (c)
            (define-values (el change!) ((control-make c)))
            (define hl (shown (cons el (for/list ([_ (sub1 copies)]) (let-values ([(el _c) ((control-make c))]) el)))))
            (values change! (lambda () (headless-frame! hl))))]
      [(assq name (page-steps)) => (lambda (p) ((third p)))]
      [else (raise-user-error 'component-bench "there is no control, page or hot spot ~a" name)]))
  (for ([i warm-up]) (step! i) (frame!))
  (define steps 0)
  (define (run)
    (define end (+ (now) (* 1000 seconds)))
    (let loop ([i warm-up]) (when (< (now) end) (step! i) (frame!) (set! steps (add1 steps)) (loop (add1 i)))))
  ;; the profiler is not among what Rally's package needs, so it is asked for only here
  (define (of name) (dynamic-require 'profile/structs name))
  (define node-self (of 'node-self))
  (define (show p _order)
    (define nodes (filter (lambda (n) ((of 'node-id) n)) ((of 'profile-nodes) p)))
    (define total ((of 'profile-total-time) p))
    (printf "~a: ~a steps, ~a samples, ~a ms of them\n" name steps ((of 'profile-sample-number) p) total)
    (define (list-by key title)
      (printf "\n~a\n" title)
      (for ([n (in-list (sort nodes > #:key key))] [_ top])
        (define at ((of 'node-src) n))
        (printf "~a%~a%  ~a  ~a\n" (number (* 100 (/ ((of 'node-self) n) (max 1 total)))) (number (* 100 (/ ((of 'node-total) n) (max 1 total))))
                ((of 'node-id) n) (if at (format "~a:~a" (let ([s (srcloc-source at)]) (if (path? s) (let-values ([(_b f _d) (split-path s)]) f) s)) (srcloc-line at)) ""))))
    (list-by node-self "own time first (own, with what it calls)")
    (list-by (of 'node-total) "with what it calls first"))
  ((dynamic-require 'profile 'profile-thunk) run #:delay 0.001 #:threads #t #:render show #:order 'self))

(module+ main
  (cond [profiled (profile-one profiled)]
        [pages? (measure-pages)]
        [else (measure-controls)]))
