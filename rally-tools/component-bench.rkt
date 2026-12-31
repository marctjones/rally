#lang racket/base
;; What each control costs, compared with what it cost before, and which functions take the time (rally #429). Headless: it opens
;; no window. rally-tests/rally-component-budget-test.rkt holds the figures that hardly change to those saved.
;;
;;   racket rally-tools/component-bench.rkt [--only NAME,...] [--copies 100] [--runs 5]    every control, beside the saved figures
;;   racket rally-tools/component-bench.rkt --save                                         and saves them, in rally-tools/component-bench.rktd
;;   racket rally-tools/component-bench.rkt --pages [--only ID,...]                        the gallery's pages, each by its own exercise
;;   racket rally-tools/component-bench.rkt --profile NAME [--seconds 5] [--top 25]        a control, a page or a hot spot, by function
;;
;; For each control, with --copies of it in one window that shows them all:
;;   elements   that one copy is made of
;;   new KB     allocated to make a copy and to show it for the first time
;;   held KB    that Racket holds for a copy once it has been shown; what Skia holds is not in it
;;   alloc KB   allocated by one copy given another value, and the frame after it: a turn of the driver's loop, as in a window
;;   make us    to make a copy, before it is in a window
;;   first us   the first frame, for each copy: its style, layout and paint
;;   change ms  the change and its frame: the median of 100, and the slowest
;;   cpu ms     of processor time for the same, all threads together
;; new, held, make and first are less what the same window takes with nothing in it. Times are the median of --runs.
;; A dialog dims the whole window, which is 1600x4000 here, so its change is mostly that.
;; The first four hardly change from run to run. Times do, with the machine and what else it does: compare those of one quiet
;; machine only. A figure more than a tenth over the saved one, or a time more than a quarter, is marked with a +.
;;
;; The hot spots, for --profile: keyed (a row put first in a keyed list of 10,000, most of it past
;; the window's edge), keyed-scrolled (the same in a scroll area), tree-open (a branch among 100,000 rows),
;; theme (light and dark in turn over a form), typing-large (a letter in 60,000 lines in the demo editor).
;; The profiler asks every thread each millisecond where it is, so what takes a few samples only is noise. It sees Racket's
;; functions, those that the compiler did not put into their callers; a call to Skia counts for the function that makes it.
(require racket/list racket/format racket/string racket/runtime-path racket/pretty
         "../rally/main.rkt" "../rally/owners.rkt" "../rally/grid.rkt" "../rally/forms.rkt" "../rally/dock.rkt" "../rally/element.rkt" "../rally/editor.rkt" "../rally/draw.rkt" (only-in "../rally/description.rkt" column/data description-view text/data)
         "../rally/private/host/headless.rkt" (only-in "../rally/private/runtime/view.rkt" keyed-children!) (only-in "../rally/private/elements/menu-strip.rkt" menu-bar-frame menu-bar-frame-set-bar!))
(provide control-names left-out measure-control control-elements saved-figures saved-machine this-machine counted
         page-names measure-page
         copies runs)
(define-runtime-path page.rkt "../rally-demo/gallery/page.rkt")
(define-runtime-path gallery.rkt "../rally-demo/gallery.rkt")
(define-runtime-path editor.rkt "../rally-demo/editor.rkt")
(define-runtime-path saved.rktd "component-bench.rktd")

(define copies (make-parameter 100))
(define runs (make-parameter 5))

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
(define-record person [name "Name" (text-value)] [age "Age" (number-value)])
(define one-side (dock-layout (dock-tabs '(a b))))
(define other-side (dock-apply one-side (dock-select-edit 'b)))
(define ((filled color) g w h _look) (fill-rect! g color 0 0 w h))

;; 16 pixels of a colour, a description of two texts, and two menu bars, each to be told from the other
(define (square color) (render-picture 16 16 (lambda (g) (fill-rect! g color 0 0 16 16))))
(define (described s) (column/data (text/data s) (text/data "b")))
(define (a-bar title) (menu-bar (bar-menu title (action 'open "Open" #:run void)) (bar-menu "Edit" (action 'cut "Cut" #:run void))))
(define one-bar (a-bar "File")) (define other-bar (a-bar "View"))

;; The constructors of the manual that have no figures here, and why.
(define left-out
  (hasheq 'dock-tab "it is measured in the dock"
          'diagram "what it takes goes by its parts, and docs/BENCHMARKS.md has that for 200 to 3,000"
          'task-view "it is a signal-view, and what it takes besides is the work it is given"
          'hint-line "it is one text, and what it takes besides is finding the thing it speaks of, which docs/BENCHMARKS.md has"
          'extension-view "what it shows comes from another program, and what that takes is in docs/BENCHMARKS.md"
          'owned-view "what it shows is made by other code, and what it adds is one element that clips"
          'place-view "what it shows comes from another place, whose time is not the control's"))

(define controls
  (list
   (shows 'text "One" "Two" (lambda (s) (text s)))
   (shows 'icon 'document 'edit (lambda (s) (icon s)))
   (shows 'canvas (filled "red") (filled "blue") (lambda (s) (canvas s #:width 40 #:height 20)))
   (shows 'button "One" "Two" (lambda (s) (button s #:action void)))
   (shows 'icon-button #t #f (lambda (s) (icon-button 'edit #:name "Edit" #:action void #:enabled? s)))
   (shows 'checkbox #f #t (lambda (s) (checkbox "Option" #:checked? s)))
   (shows 'switch #f #t (lambda (s) (switch "Option" #:checked? s)))
   (shows 'radio-group "Small" "Medium" (lambda (s) (radio-group sizes #:name "Size" #:selected s)))
   (shows 'choice "Small" "Medium" (lambda (s) (choice sizes #:name "Size" #:selected s)))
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
   (shows 'tabs 0 1 (lambda (s) (tabs (list (tab 0 "One" (text "First")) (tab 1 "Two" (text "Second"))) #:name "Pages" #:value s #:width 150 #:height 80)))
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
   ;; one value of a grid that shows 240, changed (#644)
   (control 'grid-cell
            (lambda ()
              (define revision (signal 0))
              (define changed (grid-source #:rows (lambda () 200) #:columns (lambda () 20) #:revision revision
                                           #:cell (lambda (r c) (if (and (= r 3) (= c 2)) (format "~a" (signal-peek revision)) (format "~a, ~a" r c)))))
              (values (grid-view #:source changed #:name "Cells" #:column-width 60 #:width 800 #:height 500)
                      (lambda (_i) (signal-update! revision add1)))))
   (changed 'data-grid
            (lambda () (data-grid #:source cells #:name "Cells" #:width 250 #:height 140))
            (lambda (el i) (grid-view-scroll-to! (data-grid-view el) (if (even? i) 100 0) 0)))
   (shows 'text-view (text-document "One\nline") (text-document "Two\nlines") (lambda (s) (text-view s #:name "Text" #:width 150 #:height 60)))
   (shows 'dock one-side other-side
          (lambda (s) (dock #:layout s #:pane (lambda (id) (text (format "Pane ~a" id))) #:tab (lambda (id) (dock-tab (format "~a" id)))
                            #:width 200 #:height 100)))
   (shows 'record-form (person "Ann" 30) (person "Bob" 40)
          (lambda (s) (record-form (list (record-field person name "Name") (record-field person age "Age" (number-entry #:min 0 #:max 120))) s #:width 220)))
   (shows 'record-table (list (person "Ann" 30)) (list (person "Bob" 40)) (lambda (s) (record-table person-record s #:width 220 #:height 100)))
   (shows 'image (square "red") (square "blue") (lambda (s) (image s)))
   (shows 'row "One" "Two" (lambda (s) (row #:gap 4 (text s) (text "b") (text "c"))))
   (shows 'column "One" "Two" (lambda (s) (column #:gap 4 (text s) (text "b") (text "c"))))
   (shows 'wrap-row "One" "Two" (lambda (s) (wrap-row #:gap 4 (text s) (text "b") (text "c"))))
   (shows 'grid "One" "Two" (lambda (s) (grid #:columns (list 'auto 'auto) (text s) (text "b") (text "c") (text "d"))))
   (shows 'stack "One" "Two" (lambda (s) (stack (text s) (text "b"))))
   (shows 'signal-view "One" "Two" (lambda (s) (signal-view s (lambda (v) (text v)))))
   (shows 'description-view (described "One") (described "Two") (lambda (s) (description-view s)))
   (shows 'menu #t #f (lambda (s) (menu (list (action 'open "Open" #:run void #:enabled? s) menu-separator (action 'close "Close" #:run void)))))
   (changed 'menu-bar-frame
            (lambda () (menu-bar-frame (text "Inside") #:bar one-bar #:os 'windows))
            (lambda (el i) (menu-bar-frame-set-bar! el (if (even? i) other-bar one-bar))))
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

;; Of n copies: ms to make them, ms of their first frame, bytes allocated by both and bytes held then; the medians.
(define (made make n)
  (define results
    (for/list ([_ (runs)])
      (define before (held))
      (define allocated-before (allocated))
      (define els #f)
      (define making (ms (set! els (for/list ([_ n]) (make)))))
      (define hl #f)
      (define showing (ms (set! hl (shown els))))
      (define new (- (allocated) allocated-before))
      (define bytes (- (held) before))
      (root-close! (headless-root hl))   ; hl is needed until here, so it was held
      (list making showing new bytes)))
  (apply values (for/list ([i 4]) (median (map (lambda (r) (list-ref r i)) results)))))

;; steps of change!, each with its frame -> the times, and what a step allocates and takes of the processor
(define warm-up 10)
(define (stepped change! frame! [steps 100])
  (for ([i warm-up]) (change! i) (frame!))
  (collect-garbage)
  (define before (allocated))
  (define worked (current-process-milliseconds #f))
  (define times (for/list ([i (in-range warm-up (+ warm-up steps))]) (ms (change! i) (frame!))))
  (define cpu (- (current-process-milliseconds #f) worked))
  (values times (/ (- (allocated) before) steps) (/ cpu steps)))

;; The figures, in the order they are shown, with their digits; the counted ones are what a test can hold a control to.
(define counted '(elements new held alloc))
(define columns '((elements "elements" 0) (new "new KB" 1) (held "held KB" 1) (alloc "alloc KB" 1)
                  (make "make us" 0) (first "first us" 0) (change "change ms" 2) (slowest "slowest" 2) (cpu "cpu ms" 2)))
(define control-names (map control-name controls))

;; What a window takes with nothing in it, measured once for each number of runs.
(define nothing (make-hasheqv))
(define (measure-nothing)
  (hash-ref! nothing (runs) (lambda ()
                              (made void 0)
                              (let-values ([(_making showing new bytes) (made void 0)]) (list showing new bytes)))))

;; How many elements one copy is made of: the one figure that is the same on every machine, and quick to have.
(define (control-elements name)
  (define-values (el _change!) ((control-make (findf (lambda (c) (eq? name (control-name c))) controls))))
  (count-elements el))

;; -> a hash of a figure's name to its number
(define (measure-control name)
  (define c (or (findf (lambda (c) (eq? name (control-name c))) controls) (raise-arguments-error 'measure-control "no such control" "name" name)))
  (define (make) (let-values ([(el _change!) ((control-make c))]) el))
  (define nothing (measure-nothing))
  (root-close! (headless-root (make-headless (make) #:theme light-theme)))   ; the fonts and looks that the first one makes are not a copy's
  (define-values (making showing new bytes) (made make (copies)))
  (define-values (el change!) ((control-make c)))
  (define elements (count-elements el))   ; as control-elements
  (define hl (shown (cons el (for/list ([_ (sub1 (copies))]) (make)))))
  (define-values (times step-bytes cpu) (stepped change! (lambda () (headless-frame! hl))))
  (root-close! (headless-root hl))
  (define (each v) (exact->inexact (/ v (copies))))
  (hasheq 'elements elements
          'new (/ (each (- new (second nothing))) 1000) 'held (/ (each (- bytes (third nothing))) 1000) 'alloc (exact->inexact (/ step-bytes 1000))
          'make (* 1000 (each making)) 'first (* 1000 (each (- showing (first nothing))))
          'change (median times) 'slowest (apply max times) 'cpu (exact->inexact cpu)))

;; ---- the saved figures ------------------------------------------------------------------------------

;; The kind of machine this is, and the one that the figures are of (#f when none are saved)
(define this-machine (~a (system-type 'os) " " (system-type 'arch)))
(define (saved-machine) (and (file-exists? saved.rktd) (cadr (assq 'machine (call-with-input-file saved.rktd read)))))
;; -> a hash of a control's name to its figures, empty when none are saved
(define (saved-figures)
  (if (file-exists? saved.rktd)
      (for/hasheq ([entry (in-list (cdr (assq 'controls (call-with-input-file saved.rktd read))))])
        (values (car entry) (make-immutable-hasheq (cdr entry))))
      (hasheq)))
;; New figures take the place of the old ones of the same controls.
(define (save! figures)
  (define all (for/fold ([all (saved-figures)]) ([(name f) (in-hash figures)]) (hash-set all name f)))
  (define (rounded v) (if (exact-integer? v) v (/ (round (* v 100)) 100.0)))
  (call-with-output-file saved.rktd #:exists 'truncate
    (lambda (out)
      (fprintf out ";; Written by racket rally-tools/component-bench.rkt --save. KB are 1,000 bytes; the times are of the machine named here.\n")
      (pretty-write `((machine ,this-machine ,(version))
                      (controls ,@(for*/list ([name (in-list control-names)] [f (in-value (hash-ref all name #f))] #:when f)
                                    (cons name (for/list ([c (in-list columns)]) (cons (car c) (rounded (hash-ref f (car c)))))))))
                    out))))
;; Whether v is so much over the saved figure, old, that it is no chance: a time that small is mostly noise
(define (over? key v old)
  (if (memq key counted)
      (> v (+ (* 1.1 old) 0.5))
      (and (not (eq? key 'slowest)) (> v (+ (* 1.25 old) (if (memq key '(make first)) 5 0.05))))))

(define (number v [digits 1] [width 10])
  (~a (~r (if (zero? digits) (inexact->exact (round v)) v) #:precision (if (zero? digits) 0 (list '= digits))) #:min-width width #:align 'right))
;; -> the figures of the controls named, which it prints
(define (measure-controls names)
  (define saved (saved-figures))
  (printf "~a copies, ~a runs. ~a\n" (copies) (runs)
          (if (hash-empty? saved) "No figures are saved" "+ is clearly over the saved figure, which is on the line below it"))
  (printf "~a~a\n" (~a "control" #:width 17) (string-append* (for/list ([c (in-list columns)]) (~a (second c) #:min-width 10 #:align 'right))))
  (for/hasheq ([name (in-list names)])
    (define f (measure-control name))
    (define old (hash-ref saved name #f))
    (define marks (for/list ([c (in-list columns)]) (and old (over? (car c) (hash-ref f (car c)) (hash-ref old (car c) +inf.0)))))
    (define (line title h) (printf "~a~a\n" (~a title #:width 17) (string-append* (for/list ([c (in-list columns)]) (number (hash-ref h (car c)) (third c))))))
    (line name f)
    (when (ormap values marks)
      (printf "~a~a\n" (~a "  saved" #:width 17)
              (string-append* (for/list ([c (in-list columns)] [m (in-list marks)])
                                (if m (~a "+" (number (hash-ref old (car c)) (third c) 0) #:min-width 10 #:align 'right) (~a "" #:width 10))))))
    (flush-output)
    (values name f)))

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
;; The ids of the gallery's pages that have an exercise.
(define (page-names) (map first (page-steps)))

;; -> a hash of a figure's name to its number, of one page's exercise
(define (measure-page id)
  (define p (or (assq id (page-steps)) (raise-arguments-error 'measure-page "no such page, or it has no exercise" "id" id)))
  (define-values (step! frame!) ((third p)))
  (define-values (times bytes cpu) (stepped step! frame!))
  (define sorted (sort times <))
  (hasheq 'change (median times)
          'p95 (list-ref sorted (quotient (* 95 (length sorted)) 100))
          'slowest (last sorted)
          'cpu cpu
          'alloc (exact->inexact (/ bytes 1000))
          'what (second p)))

(define (measure-pages wanted?)
  (printf "~a~a  the exercise\n" (~a "page" #:width 16) (string-append* (for/list ([h '("median ms" "p95" "slowest" "cpu ms" "alloc KB")]) (~a h #:min-width 10 #:align 'right))))
  (for ([id (in-list (page-names))] #:when (wanted? id))
    (define f (measure-page id))
    (printf "~a~a~a~a~a~a  ~a\n" (~a id #:width 16) (number (hash-ref f 'change) 2) (number (hash-ref f 'p95) 2)
            (number (hash-ref f 'slowest) 2) (number (hash-ref f 'cpu) 2) (number (hash-ref f 'alloc)) (hash-ref f 'what))
    (flush-output)))

;; ---- by function ------------------------------------------------------------------------------------

(define (in-window el change! #:width [w 1200] #:height [h 800])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (values (change! hl) (lambda () (headless-frame! hl))))
;; A row put first in a keyed list of 10,000 or taken away again, in what around makes of its column
(define (keyed-list around)
  (define items (signal (range 10000)))
  (define p (column))
  (keyed-children! p items #:key values #:make (lambda (_i) (canvas #f #:width 2 #:height 2)))
  (in-window (column (around p)) (lambda (_hl) (lambda (i) (signal-update! items (lambda (l) (if (even? i) (cons -1 l) (cdr l))))))))
(define hot-spots
  (list
   (cons 'keyed (lambda () (keyed-list values)))
   (cons 'keyed-scrolled (lambda () (keyed-list (lambda (p) (scroll-area p #:grow 1)))))
   (cons 'tree-open
         (lambda ()
           (define roots (range 0 100000 100))
           (define t (tree roots (lambda (i) (if (zero? (modulo i 100)) (range (+ i 1) (+ i 100)) '())) #:expanded (for/hash ([i (in-list roots)]) (values i #t)) #:name "Tree" #:grow 1))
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

(define (profile-one name seconds top)
  (define-values (step! frame!)
    (cond
      [(assq name hot-spots) => (lambda (h) ((cdr h)))]
      [(findf (lambda (c) (eq? name (control-name c))) controls)
       => (lambda (c)
            (define-values (el change!) ((control-make c)))
            (define hl (shown (cons el (for/list ([_ (sub1 (copies))]) (let-values ([(el _c) ((control-make c))]) el)))))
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
  ;; in a thread of its own: of all threads the profiler asks those that are made while it runs, and not the one that calls it
  ((dynamic-require 'profile 'profile-thunk) (lambda () (thread-wait (thread run))) #:delay 0.001 #:threads #t #:render show #:order 'self))

(module+ main
  (require racket/cmdline)
  (define only #f) (define what 'controls) (define profiled #f) (define seconds 5) (define top 25) (define save? #f)
  (command-line #:program "component-bench"
                #:once-each
                ["--only" names "these controls or pages, with commas between" (set! only (map string->symbol (string-split names ",")))]
                ["--copies" n "of each control" (copies (string->number n))]
                ["--runs" n "timed for each figure" (runs (string->number n))]
                ["--save" "save the figures of the controls, to compare with later" (set! save? #t)]
                ["--pages" "the gallery's pages, by their exercises" (set! what 'pages)]
                ["--profile" name "the functions that take the time in this one" (set! what 'profile) (set! profiled (string->symbol name))]
                ["--seconds" n "to profile for" (set! seconds (string->number n))]
                ["--top" n "functions shown" (set! top (string->number n))])
  (define (wanted? name) (or (not only) (memq name only)))
  (case what
    [(profile) (profile-one profiled seconds top)]
    [(pages) (measure-pages wanted?)]
    [else
     (define figures (measure-controls (filter wanted? control-names)))
     (when save? (save! figures))]))
