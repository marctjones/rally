#lang racket/base
;; Frame time and memory on the host RALLY_HOST names (rally #14, #26, #52, #376): the same tree and inputs on every host.
;; rally-tools/avalonia-bench has the same window and scenarios in Avalonia, to compare with the headless host.
;;
;;   RALLY_HOST=headless racket rally-tools/host-bench.rkt [option ...]
;;   RALLY_HOST=cocoa RALLY_HIDDEN=1 racket rally-tools/host-bench.rkt [option ...]        a window that nobody sees
;;       --frames n     timed in each scenario (200)       --only a,b   these scenarios
;;       --size WxH     points (1200x800)                  --rows n     in the list, the tree and the grid (100000)
;;       --scale s      of the headless host's window (2); a real one has its display's
;;       --windows n    no scenarios: what the process holds with n windows at rest
;;       --accessible   the headless host's window tells a screen reader of each frame, as a window on a Mac does once it was asked
;;       --list-memory  no scenarios: what a list, a tree and a grid hold beside their data, of 1,000 rows to 1,000,000
;;   RALLY_GPU=off keeps the Mac's drawing on the processor, and PLTSTDERR="info@rally" says which it was.
;;
;; The window is a form of 24 rows (a label, a text field, a checkbox each) beside a list. Each scenario runs its frames
;; after 20 to warm up:
;;   typing   a character typed into a text field per frame: a small damage rectangle
;;   hover    the pointer moving between two checkboxes: two small rectangles
;;   scroll   the list moved two rows or so a frame, as by a trackpad, which it follows at once: the list's area
;;   full     everything restyled and repainted in the same theme
;;   theme    light and dark in turn
;;   ground   the ground under it all in two colours in turn: everything is repainted, and as good as nothing restyled
;;   tree     as scroll, over a tree in a window of its own: branches of 99 leaves, all open, as many rows as the list has
;;   tree-open      the tree's first branch closed and opened in turn
;;   grid     as scroll, over a grid of 50 columns in a window of its own
;;   grid-styled    the same with rows of different heights, a merged range in every tenth row, and a style on every third cell
;;   glass    the list scrolled under a pane of glass, the window's width and 120 points high, in a window of its own
;;   layout-first   10,000 boxes in 100 rows put in a window and laid out
;;   layout-one     one of those boxes made another width
;; frame: from the input to the pixels handed to the window system (style, layout, paint, and the host's present, which on
;; the GPU waits until it is done). loop: that and the host's own turn, which adds the compositor's commit.
;; Prints milliseconds and how many frames took over 8 ms and how many had something to paint, a line of S-expression for each scenario, and on a Mac the
;; process's footprint, which counts the memory of the GPU and of what the window shows; Racket's own figure does not.
(require racket/list racket/format racket/string racket/port racket/system racket/cmdline racket/match racket/os
         "../rally/private/tree/element.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/base/geom.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/style.rkt" "../rally/private/drawing/theme.rkt" "../rally/private/drawing/material.rkt" "../rally/private/drawing/effect.rkt" "../rally/private/drawing/text-style.rkt"
         "../rally/private/controls/simple.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/list-view.rkt" "../rally/private/elements/grid-view.rkt" "../rally/private/mechanisms/grid-source.rkt"
         "../rally/private/theme/default.rkt" "../rally/private/windows/window.rkt" (only-in "../rally/private/host/native/driver.rkt" open-native-window native-window-root native-window-render! native-window-frame-times native-window-close! native-host-step!)
         (only-in "../rally/private/host/native/test-backend.rkt" make-test-backend) "../rally-tests/on-screen.rkt")

(define frames 200) (define only #f) (define width 1200) (define height 800) (define rows 100000) (define scale 2) (define windows #f) (define list-memory? #f) (define listened? #f)
(command-line #:program "host-bench"
              #:once-each
              [("--frames") n "timed in each scenario" (set! frames (string->number n))]
              [("--only") names "these scenarios, with commas between" (set! only (map string->symbol (string-split names ",")))]
              [("--size") size "the window's, as 1200x800" (match-let ([(list w h) (map string->number (string-split size "x"))]) (set! width w) (set! height h))]
              [("--rows") n "in the list, the tree and the grid" (set! rows (string->number n))]
              [("--scale") s "of the headless host's window" (set! scale (string->number s))]
              [("--windows") n "the memory of n windows at rest" (set! windows (string->number n))]
              [("--accessible") "the headless host has a screen reader" (set! listened? #t)]
              [("--list-memory") "what a list, a tree and a grid hold beside their data" (set! list-memory? #t)])
(when (eq? (current-host) 'cocoa) (unless (on-screen? "host-bench") (exit 0)))
(current-host-loop 'stepped)

;; ---- the windows ----------------------------------------------------------------------------------

;; The headless host here has the scale asked for, and a screen reader only when asked.
(define headless (and (eq? (current-host) 'headless) (let-values ([(b _) (make-test-backend #:scale scale #:accessibility? listened?)]) b)))
(define (turn #:timeout [s 0]) (if headless (native-host-step! headless #:timeout s) (run-host-step! #:timeout s)))
(define (settle w) (for ([_ 10]) (turn) (native-window-render! w)))
(define (show tree [theme light-theme])
  (define title (format "Rally host bench (~a)" (current-host)))
  (define w (if headless
                (open-native-window headless tree #:title title #:width width #:height height #:theme theme)
                (open-window tree #:title title #:width width #:height height #:theme theme)))
  (settle w)
  w)
(define (make-list) (list-view #:source (list-source (build-vector rows (lambda (i) (format "Row ~a: some text in a list" i)))) #:grow 1))
;; n rows: each hundredth is a branch, and the 99 after it are its leaves.
(define (branch? i) (zero? (modulo i 100)))
(define (branches n) (build-vector (quotient (+ n 99) 100) (lambda (b) (* b 100))))
(define (all-open roots) (for/hash ([b (in-vector roots)]) (values b #t)))
(define (make-tree n roots open)
  (list-view #:source (tree-source roots (lambda (i) (build-vector (min 99 (- n i 1)) (lambda (j) (+ i j 1))))
                                   #:leaf? (lambda (i) (not (branch? i))) #:label (lambda (i) (format "Row ~a: some text in a tree" i)))
             #:role 'tree #:expanded open #:grow 1))
(define (make-grid n)
  (grid-view #:source (grid-source #:rows (lambda () n) #:columns (lambda () 50) #:cell (lambda (r c) (format "~a, ~a" r c))) #:grow 1))
(define (make-styled-grid n)
  (define styles (vector (cell-style #:text (text-style #:weight 700) #:fill 'accent-soft) (cell-style #:text (text-style #:slant 'italic)) (cell-style #:wrap? #t)))
  (define (merges r)   ; columns 2 to 4 of each tenth row
    (for/list ([row (in-range (* 10 (quotient (+ (grid-range-top r) 9) 10)) (add1 (grid-range-bottom r)) 10)]
               #:when (and (<= (grid-range-left r) 4) (>= (grid-range-right r) 2)))
      (grid-range row 2 row 4)))
  (grid-view #:source (grid-source #:rows (lambda () n) #:columns (lambda () 50) #:cell (lambda (r c) (format "~a, ~a" r c))
                                   #:cell-style (lambda (r c) (and (zero? (modulo (+ r c) 3)) (vector-ref styles (modulo (quotient (+ r c) 3) 3))))
                                   #:merges merges)
             #:row-height (lambda (r) (+ 22 (modulo (* r 7) 20))) #:grow 1))
(define (make-form)
  (define fields (for/list ([i 24]) (text-field #:value (format "value ~a" i) #:width 260)))
  (define boxes (for/list ([i 24]) (checkbox (format "Option ~a" i))))
  (define the-list (make-list))
  (values (row #:padding 10 #:gap 12 #:align 'stretch
               (apply column #:gap 4 #:align 'start (for/list ([i 24] [f fields] [b boxes]) (row #:gap 8 (text (format "Setting ~a" i) #:width 100) f b)))
               the-list)
          fields boxes the-list))
(define (center el) (let ([b (element-absolute-bounds el)]) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2)))))

;; ---- measuring --------------------------------------------------------------------------------------

(define (ms thunk) (define t0 (current-inexact-milliseconds)) (thunk) (- (current-inexact-milliseconds) t0))
(define (percentile l p) (list-ref l (min (sub1 (length l)) (inexact->exact (floor (* p (length l)))))))
(define (wanted? name) (or (not only) (memq name only)))
(define (measure name w input #:prepare [prepare void] #:frames [frames frames])
  (when (wanted? name)
    (define (frame! i) (input i) (native-window-render! w))
    (for ([i 20]) (prepare i) (frame! i) (turn))
    (collect-garbage)
    (define painted 0)
    (define frame
      (sort (for/list ([i frames])
              (prepare i)
              (define before (native-window-frame-times w))   ; another list once a frame had something to paint
              (begin0 (ms (lambda () (frame! i)))
                      (unless (eq? before (native-window-frame-times w)) (set! painted (add1 painted)))))
            <))
    (define loop (sort (for/list ([i frames]) (prepare i) (ms (lambda () (frame! i) (turn)))) <))
    (define row (list (percentile frame 1/2) (percentile frame 95/100) (last frame) (percentile loop 1/2) (percentile loop 95/100)))
    (define over (count (lambda (t) (> t 8)) frame))
    (printf "~a~a~a~a\n" (~a name #:width 13) (string-append* (for/list ([v row]) (~r v #:precision '(= 2) #:min-width 10))) (~a over #:min-width 10 #:align 'right) (~a painted #:min-width 10 #:align 'right))
    (printf ";; ~s\n" `(bench (host ,(current-host)) (scenario ,name) ,@(map list '(frame-p50 frame-p95 frame-max loop-p50 loop-p95) row) (over-8 ,over) (painted ,painted)))
    (flush-output)))

;; MB, by macOS's own count, or #f elsewhere
(define (footprint)
  (define tool "/usr/bin/footprint")
  (and (file-exists? tool)
       (let ([said (with-output-to-string (lambda () (system* tool "-f" "bytes" "-p" (number->string (getpid)))))])
         (match (regexp-match #px"phys_footprint: (\\d+)" said)
           [(list _ bytes) (/ (string->number bytes) 1e6)]
           [_ #f]))))
(define (report-memory what)
  (for ([_ 3]) (collect-garbage))
  (define mb (footprint))
  (printf "~a: Racket holds ~a MB~a\n" what (~r (/ (current-memory-use) 1e6) #:precision '(= 1))
          (if mb (format ", the process ~a MB" (~r mb #:precision '(= 1))) "")))

;; ---- the scenarios ------------------------------------------------------------------------------------

(define (wheel r el) (let-values ([(x y) (center el)]) (lambda (i) (root-pointer! r 'wheel x y #:phase 'changed #:dy (if (< (modulo i 400) 200) 3 -3)))))

(define (bench)
  (define-values (tree fields boxes the-list) (make-form))
  (define w (show tree))
  (define r (native-window-root w))
  (printf "host ~a, window ~ax~a at scale ~a, ~a frames a scenario, a list of ~a rows\n"
          (current-host) (root-width r) (root-height r) (root-scale r) frames rows)
  (printf "~a~a\n" (~a "scenario" #:width 13)
          (string-append* (for/list ([h '("frame p50" "frame p95" "frame max" "loop p50" "loop p95" "over 8 ms" "painted")]) (~a h #:min-width 10 #:align 'right))))
  (root-focus! r (car fields))
  (measure 'typing w (lambda (i) (root-key! r 'key-down (integer->char (+ 97 (modulo i 26))))))
  (measure 'hover w (let-values ([(x1 y1) (center (list-ref boxes 3))] [(x2 y2) (center (list-ref boxes 4))])
                      (lambda (i) (if (even? i) (root-pointer! r 'pointer-move x1 y1) (root-pointer! r 'pointer-move x2 y2)))))
  (measure 'scroll w (wheel r the-list))
  (measure 'full w (lambda (i) (root-theme-changed! r)))
  (measure 'theme w (lambda (i) (root-set-theme! r (if (even? i) dark-theme light-theme))))
  (root-set-theme! r light-theme)
  (define style-one (element-style [background "white"])) (define style-two (element-style [background "whitesmoke"]))
  (root-set-theme! r (theme-refine (theme-refine light-theme 'ground-one style-one) 'ground-two style-two))
  (measure 'ground w (lambda (i) (set-property! tree 'style (if (even? i) 'ground-one 'ground-two))))
  (native-window-close! w)
  (when (or (wanted? 'tree) (wanted? 'tree-open)) (tree-rows))
  (when (wanted? 'grid)
    (define g (make-grid rows))
    (define w (show g))
    (measure 'grid w (wheel (native-window-root w) g))
    (native-window-close! w))
  (when (wanted? 'grid-styled)
    (define g (make-styled-grid rows))
    (define w (show g))
    (measure 'grid-styled w (wheel (native-window-root w) g))
    (native-window-close! w))
  (when (wanted? 'glass) (glass))
  (when (or (wanted? 'layout-first) (wanted? 'layout-one)) (layout))
  (report-memory "at the end"))

(define (tree-rows)
  (define roots (branches rows))
  (define t (make-tree rows roots (all-open roots)))
  (define w (show t))
  (measure 'tree w (wheel (native-window-root w) t))
  (list-view-scroll-to! t 0)
  (measure 'tree-open w (lambda (i) (list-view-expand! t 0 (odd? i))))
  (native-window-close! w))

(define (glass)
  (define the-list (make-list))
  (define pane (row #:height 120 #:grid-row 0 #:grid-column 0
                    #:style 'pane))
  (define theme
    (theme-refine light-theme 'pane
                  (element-style [background (material (list (blur-filter 24) (saturate-filter 1.6) (tint-filter 'surface 0.72)) #:fallback 'surface)])))
  (set-property! the-list 'grid-row 0) (set-property! the-list 'grid-column 0) (set-property! the-list 'row-span 2)
  (define w (show (grid #:rows (list auto (fr 1)) #:columns (list (fr 1)) the-list pane) theme))
  (define r (native-window-root w))
  (define (turn! i) (root-pointer! r 'wheel (/ (root-width r) 2) (- (root-height r) 100) #:phase 'changed #:dy (if (< (modulo i 400) 200) 3 -3)))
  (measure 'glass w turn!)
  (native-window-close! w))

(define (layout)
  (define (box) (column #:width 8 #:height 4))
  (define (boxes) (apply column (for/list ([_ 100]) (apply row (for/list ([_ 100]) (box))))))
  (define holder (column))
  (define w (show holder))
  (define fresh #f)
  (measure 'layout-first w #:frames (min frames 30)
           #:prepare (lambda (i) (set! fresh (boxes)))
           (lambda (i) (set-children! holder (list fresh))))
  (set-children! holder (list (boxes)))
  (define one (last (element-children (last (element-children (car (element-children holder)))))))
  (measure 'layout-one w (lambda (i) (set-property! one 'width (if (even? i) 6 8))))
  (native-window-close! w))

(define (at-rest)
  (report-memory "before a window")
  (define ws (for/list ([_ windows]) (define-values (tree _f _b _l) (make-form)) (show tree)))
  (for ([_ 10]) (turn #:timeout 0.02))
  (report-memory (format "~a window~a at rest" windows (if (= windows 1) "" "s")))
  (for-each native-window-close! ws))

;; Whether what a list, a tree or a grid keeps follows its viewport or its rows (#14): what Racket holds with the window open, less what it held
;; with only the data, of which a tree's open branches are a part; then again once the view has been at as many places as --frames says, from its first row to its last.
(define (list-memory)
  (define (used) (for ([_ 3]) (collect-garbage)) (current-memory-use))
  (define (kb bytes) (~a (~r (/ bytes 1e3) #:precision 0) #:min-width 12 #:align 'right))
  ;; each: n -> what makes the view, over data that is made by then
  (define ((list-of height) n)
    (define data (build-vector n values))
    (define (label i) (format "Row ~a: some text in a list" i))
    (lambda ()
      (list-view #:source (list-source data #:label label) #:row-height height
                 #:row (and (eq? height 'content) (lambda (i selected?) (text (label i) #:wrap? #t))))))
  (define (tree-of n)
    (define roots (branches n))
    (define open (all-open roots))
    (lambda () (make-tree n roots open)))
  (define (grid-of n) (lambda () (make-grid n)))
  (define kinds
    `((equal ,(list-of #f)) (told ,(list-of (lambda (i) (+ 20 (modulo (* i 7) 30))))) (content ,(list-of 'content)) (tree ,tree-of) (grid ,grid-of)))
  (printf "KB held beside the data, window ~ax~a at scale ~a\n" width height scale)
  (printf "~a~a~a~a~a\n" (~a "view" #:width 10) (~a "rows" #:min-width 10 #:align 'right) (~a "shown" #:min-width 12 #:align 'right)
          (~a "scrolled" #:min-width 12 #:align 'right) (~a "elements" #:min-width 12 #:align 'right))
  (define places frames)
  (define (one kind n)
    (define make ((second kind) n))
    (define before (used))
    (define view (make))
    (define w (show view))
    (define shown (used))
    (for ([i places])
      (define row (quotient (* i (sub1 n)) (sub1 places)))
      (if (grid-view? view) (grid-view-scroll-to! view row 0) (list-view-scroll-to! view row))
      (native-window-render! w) (turn))
    (define scrolled (used))
    (define elements (length (element-descendants view)))
    (native-window-close! w)
    (list (- shown before) (- scrolled before) elements))
  (one (first kinds) 1000)   ; what the first window leaves behind, fonts and caches, is not the list's
  (for* ([kind kinds] [n '(1000 100000 1000000)])
    (match-define (list shown scrolled elements) (one kind n))
    (printf "~a~a~a~a~a\n" (~a (first kind) #:width 10) (~a n #:min-width 10 #:align 'right) (kb shown) (kb scrolled) (~a elements #:min-width 12 #:align 'right))
    (flush-output)))

(cond [list-memory? (list-memory)] [windows (at-rest)] [else (bench)])
