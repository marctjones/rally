#lang racket/base
;; Whether a change that only moves code changed what Rally does (rally #454): the same input on every page of the gallery, in two
;; checkouts, compared as text. To be run by hand at such a change; a copy of this file
;; lies beside the other checkout's tools meanwhile, and no result is kept.
;;
;;   git worktree add /tmp/before SOME-COMMIT          and compile what is in it, or the first run takes minutes
;;   racket rally-tools/behaviour.rkt /tmp/before      compares it with this checkout: prints how many steps were alike, and of each
;;                                                     page that differs the first step that does and its first lines that do
;;   ... --only lists,grid                             some pages
;;
;; Both sides run this file, and not a copy of their own, on the modules of their own; so the paths it requires must be in both.
;; What a page is given: Tab, keys, text and shortcuts at what takes the focus; the pointer moved, pressed, dragged, turned and
;; right-pressed over what is there; a finger; the system's gestures; time, another size, another theme and direction. Once at the
;; root itself, and once through the host's driver, on the backend that has no window system.
;; What is compared after each step: what was drawn, and in which parts; the accessibility tree with its places; what has the
;; focus and the hover, the pointer's shape and the caret; which element was offered each event and which took it; how many
;; frames ended; and what callbacks raised.
;; Not covered: how fast a finger's scroll runs on, and what other threads post, since both go by the computer's clock.
(require racket/cmdline racket/list racket/string racket/path racket/file racket/runtime-path racket/system racket/port file/sha1)
(define-runtime-path this-file "behaviour.rkt")
(define here (simple-form-path (build-path this-file 'up 'up)))
(module+ main
  (define-values (mode only out texts? before)
    (let ([mode #f] [only #f] [out #f] [texts? #f])
      (command-line
       #:once-each
       ["--only" ids "the pages, by id, with commas" (set! only (map string->symbol (string-split ids ",")))]
       ["--trace" file "write this checkout's trace to file, for the comparison itself" (set! mode 'trace) (set! out file)]
       ["--texts" "with the trace, each step's text and not its checksum" (set! texts? #t)]
       #:args ([checkout #f])
       (values mode only out texts? checkout))))
  (cond
    [(eq? mode 'trace) (write-trace out only texts?)]
    [before (exit (if (compare (simple-form-path before) only) 0 1))]
    [else (eprintf "which checkout to compare with? see the top of rally-tools/behaviour.rkt\n") (exit 2)]))

;; ---- the two runs -----------------------------------------------------------------------------------

;; Runs the traces of both checkouts beside each other, four pages at a time. -> whether nothing differs
(define (compare before only)
  (define dir (make-temporary-directory "rally-behaviour-~a"))
  (define racket (find-exe))
  ;; this file beside the other's tools, so that its relative paths are the other's modules
  (define other (build-path before "rally-tools" "behaviour-of-another.rkt"))
  (define (trace-of side pages texts?)
    (define file (build-path dir (format "~a-~a~a" side (car pages) (if texts? "-texts" ""))))
    (define-values (p _o _i _e)
      (apply subprocess (current-output-port) #f (current-error-port) racket
             `(,(if (eq? side 'before) other this-file) ,@(if texts? '("--texts") '())
               "--only" ,(string-join (map symbol->string pages) ",") "--trace" ,file)))
    (cons p file))
  (define (finish! started)
    (subprocess-wait (car started))
    (unless (zero? (subprocess-status (car started))) (error 'behaviour "a run failed: ~a" (cdr started)))
    (call-with-input-file (cdr started) read))
  (define pages (or only (page-ids)))
  (define groups (for/list ([i (in-range 2)]) (for/list ([p (in-list pages)] [j (in-naturals)] #:when (= i (modulo j 2))) p)))
  (dynamic-wind
   (lambda () (unless (equal? before here) (copy-file this-file other #t)))
   (lambda ()
     (define started (for*/list ([side '(before now)] [g (in-list groups)] #:unless (null? g)) (cons side (trace-of side g #f))))
     (define traces (for/list ([s (in-list started)]) (cons (car s) (finish! (cdr s)))))
     (define (steps-of side) (append-map cdr (filter (lambda (t) (eq? (car t) side)) traces)))
     (define was (steps-of 'before)) (define now (steps-of 'now))
     (define differing
       (for/list ([a (in-list was)] [b (in-list now)] #:unless (equal? a b)) (car a)))
     (printf "~a pages, ~a steps; ~a pages differ\n" (length pages) (apply + (map (lambda (p) (length (cdr p))) now))
             (length (remove-duplicates (map car differing))))
     (for ([id (in-list (remove-duplicates (map car differing)))])
       (define sides (for/list ([side '(before now)]) (trace-of side (list id) #t)))
       (apply say-first-difference id (map finish! sides)))
     (null? differing))
   (lambda ()
     (unless (equal? before here) (when (file-exists? other) (delete-file other)))
     (delete-directory/files dir))))
(define (find-exe) (let ([p (find-system-path 'exec-file)]) (or (find-executable-path p) p)))

;; Two traces of a page, with their texts.
(define (say-first-difference id was now)
  (define found
    (for*/first ([(a b) (in-parallel was now)] [(p q) (in-parallel (padded (cdr a) (cdr b)) (padded (cdr b) (cdr a)))] #:unless (equal? p q))
      (list (car a) p q)))
  (cond
    [(not found) (printf "\n~a: differed in the first run and not in a second one\n" id)]
    [else
     (define-values (where p q) (apply values found))
     (printf "\n~a, ~a, step ~s\n" id (cadr where) (car (or p q)))
     (define (lines s) (if s (string-split (cdr s) "\n") '()))
     (define-values (a b) (values (lines p) (lines q)))
     (define differ (for/list ([x (in-list (padded a b))] [y (in-list (padded b a))] #:unless (equal? x y)) (cons x y)))
     (for ([d (in-list (if (> (length differ) 3) (take differ 3) differ))])
       (printf "  before: ~a\n  now:    ~a\n" (cut (car d) (cdr d)) (cut (cdr d) (car d))))
     (printf "  ~a lines differ\n" (length differ))]))
(define (padded a b) (append a (for/list ([_ (in-range (max 0 (- (length b) (length a))))]) #f)))
;; the part of a long line round where it first differs from other
(define (cut line other)
  (cond
    [(not line) "nothing"]
    [else
     (define at (or (for/first ([i (in-naturals)] [c (in-string line)] #:unless (and other (< i (string-length other)) (eqv? c (string-ref other i)))) i) 0))
     (substring line (max 0 (- at 60)) (min (string-length line) (+ at 100)))]))

;; ---- one run ----------------------------------------------------------------------------------------

(require "../rally-demo/gallery.rkt" "../rally-demo/gallery/page.rkt"
         "../rally/private/runtime/root.rkt" "../rally/private/runtime/display-list.rkt" "../rally/private/runtime/accessibility-bridge.rkt"
         "../rally/private/tree/element.rkt" "../rally/private/tree/invoker.rkt" (only-in "../rally/private/tree/clipboard.rkt" current-clipboard memory-clipboard)
         "../rally/private/tree/keys.rkt" "../rally/private/mechanisms/input.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/mechanisms/accessibility.rkt"
         "../rally/private/base/geom.rkt" "../rally/private/drawing/current-backend.rkt" "../rally/private/drawing/drawing-backend.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/host/native/backend.rkt" "../rally/private/host/native/driver.rkt" "../rally/private/host/native/test-backend.rkt"
         racket/runtime-path (for-syntax racket/base))
(define-runtime-module-path-index menu-module "../rally/private/controls/menu.rkt")

(define (page-ids) (map page-id gallery-pages))
(define-values (wide high) (values 780 460))

;; Pages that do something by the computer's clock, as a theme with motion or a worker's answer: only at the root
(define by-the-clock '(themes described motion))

;; ((page way) (step . text) ...) for each page, in both ways
(define (write-trace file only texts?)
  (define traces
    (for*/list ([p (in-list gallery-pages)] #:when (or (not only) (memq (page-id p) only)) [way '(root driver)]
                #:unless (and (eq? way 'driver) (memq (page-id p) by-the-clock)))
      (define steps '())
      (define (note! name text)
        (set! steps (cons (cons name (if texts? text (sha1 (open-input-string text)))) steps)))
      (run-page p way note!)
      (cons (list (page-id p) way) (reverse steps))))
  (call-with-output-file file #:exists 'truncate (lambda (out) (write traces out))))

;; What a page is driven by: its root, a procedure for each kind of input, one for a turn of time, and one for a frame.
(struct drive (root dark pointer! wheel! gesture! key! text! tick! resize! frame! close!))

(define (run-page p way note!)
  (define said '())     ; what happened since the last step, as lines, newest first
  (define (say! . what) (set! said (cons (apply format what) said)))
  (define skia (current-drawing-backend))
  (define logging
    (struct-copy drawing-backend skia
      [make-frame (lambda args (struct-copy frame (apply (drawing-backend-make-frame skia) args) [backend logging]))]
      ;; nothing is drawn, so that no step's time depends on it
      [paint (lambda (f ops clear)
               (say! "paint ~ax~a clear ~s" (frame-wide f) (frame-high f) (map places clear))
               ;; the parts that are painted come in no fixed order
               (for ([part (in-list (sort (map (lambda (op) (format "~s" op)) (comparable-display-list ops)) string<?))]) (say! "  ~a" part))
               #t)]))
  (define (noting-invoker thunk default)
    (with-handlers ([exn:fail? (lambda (e) (say! "raised ~a" (exn-message e)) default)]) (thunk)))
  (parameterize ([current-drawing-backend logging] [current-invoker noting-invoker] [current-clipboard (memory-clipboard)])
    (define page-element ((page-view p)))
    (define d ((if (eq? way 'root) at-root at-driver) (column page-element) logging))
    (define r (drive-root d))
    (root-watch! r (window-watcher
                    (lambda (e target)
                      (define event (event-line e))
                      (define where (path-of r target))
                      (lambda (taker) (say! "event ~a to ~a, taken by ~a" event where (if (element? taker) (path-of r taker) taker))))
                    void (lambda (type x y) #f) void (lambda () (say! "closed"))))
    (define hooks 0)
    (root-add-frame-hook! r (lambda (r) (set! hooks (add1 hooks))))
    (define (step! name thunk)
      ;; a fault in Rally is a difference like any other when only one side has it
      (with-handlers ([exn:fail? (lambda (e) (say! "failed ~a" (car (string-split (exn-message e) "\n"))))])
        (thunk)
        ((drive-frame! d)))
      (say! "frames ~a" hooks)
      (say! "focus ~a, hover ~a, cursor ~a, caret ~a" (path-of r (root-focused r)) (path-of r (root-hovered r)) (root-cursor r) (places (root-caret-rect r)))
      (say! "order ~a" (map (lambda (e) (path-of r e)) (focus-order r)))
      (say-tree! say! (window-node r))
      (note! name (string-join (reverse said) "\n"))
      (set! said '()))
    (exercise-page! d page-element step!)
    ((drive-close! d))))

;; A root or a window with Rally's menus. In a checkout from before 0.15 it takes none: loading them was enough.
(define with-menus
  (let ([menus (dynamic-require menu-module 'menus (lambda () #f))])
    (make-keyword-procedure
     (lambda (kws vals make . args)
       (if menus
           (let ([all (sort (cons (cons '#:menus menus) (map cons kws vals)) keyword<? #:key car)])
             (keyword-apply make (map car all) (map cdr all) args))
           (keyword-apply make kws vals args))))))

;; The root itself, by a clock that goes on 16 ms a frame.
(define (at-root el backend)
  (define now 0)
  (define r (with-menus make-root el #:width wide #:height high #:theme light-theme #:clock (lambda () now)))
  (define (paper) ((drawing-backend-make-frame backend) (exact-ceiling* (root-width r)) (exact-ceiling* (root-height r)) 1 #f '()))
  (define fr (paper))
  (drive r dark-theme
         (lambda (type x y button mods device) (root-pointer! r type x y #:button button #:mods mods #:device device))
         (lambda (x y dx dy phase) (root-pointer! r 'wheel x y #:dx dx #:dy dy #:phase phase))
         (lambda (type x y phase scale angle direction) (root-gesture! r type x y #:phase phase #:scale scale #:angle angle #:direction direction))
         (lambda (key mods) (root-key! r 'key-down key #:mods mods) (root-key! r 'key-up key #:mods mods))
         (lambda (type text) (root-text-input! r type text))
         (lambda (ms) (root-tick! r (+ (current-inexact-milliseconds) ms)))
         (lambda (w h) (root-resize! r w h 1) (set! fr (paper)))
         (lambda () (set! now (+ now 16)) (root-paint! r fr (root-frame! r)))
         (lambda () (root-close! r))))
(define (exact-ceiling* v) (inexact->exact (ceiling v)))

;; A window of the driver's, whose loop takes its turns here. Its clock is the computer's, so nothing is animated in it, and
;; no time passes by itself: what is due is due by at least half a second.
(define (at-driver el backend)
  (define-values (b control) (make-test-backend))
  (define w (with-menus open-native-window b el #:width wide #:height high #:theme (fluent-theme #:reduced-motion? #t)))
  (define h (native-window-handle w))
  (define (post! e) (control 'post! e))
  (drive (native-window-root w) (fluent-theme #:scheme 'dark #:reduced-motion? #t)
         (lambda (type x y button mods device) (post! (make-host-pointer h type x y #:button button #:mods mods #:device device)))
         (lambda (x y dx dy phase) (post! (make-host-wheel h x y #:dx dx #:dy dy #:phase phase)))
         (lambda (type x y phase scale angle direction) (post! (make-host-gesture h type x y #:phase phase #:scale scale #:angle angle #:direction direction)))
         (lambda (key mods) (post! (host-key h 'key-down key mods #f)) (post! (host-key h 'key-up key mods #f)))
         (lambda (type text) (post! (host-text h type text 0 0)))
         void
         (lambda (w h2) (control 'resize! h w h2))
         (lambda () (for ([_ (in-range 3)]) (native-host-step! b #:timeout 0)))
         (lambda () (native-window-close! w))))

;; ---- the input --------------------------------------------------------------------------------------

;; At most n of l, from all over it
(define (some-of l n)
  (define many (length l))
  (if (<= many n) l (for/list ([i (in-range n)]) (list-ref l (quotient (* i many) n)))))
(define (middle-of el)
  (define b (rect-intersect (element-absolute-bounds el) (rect 0 0 wide high)))
  (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))
(define (on-screen? el) (not (rect-empty? (rect-intersect (element-absolute-bounds el) (rect 0 0 wide high)))))

;; (step! name thunk) does one thing, and what followed is noted.
(define (exercise-page! d page-element step!)
  (define r (drive-root d))
  (define pointer! (drive-pointer! d)) (define key! (drive-key! d)) (define text! (drive-text! d))
  (define-syntax-rule (step name ... body) (step! (list name ...) (lambda () body)))
  (define (point type x y #:button [button 'left] #:mods [mods '()] #:device [device 'mouse])
    (step type x y (pointer! type x y button mods device)))
  (define shortcut (shortcut-mod))
  (step "opened" (void))
  (step "again" (void))
  ;; the keys, at what Tab stops at
  (for ([i (in-range (min 12 (length (focus-order r))))]) (step 'tab i (key! 'tab '())))
  (for ([el (in-list (some-of (focus-order r) 5))] [i (in-naturals)])
    (when (eq? (element-root-of el) r)
      (step 'focus i (root-focus! r el))
      (for ([key (in-list '(down down right end up left home page-down enter escape #\space escape delete))]) (step i key (key! key '())))
      (step i 'shift-down (key! 'down '(shift)))
      (step i 'select-all (key! #\a (list shortcut)))
      (step i 'copy (key! #\c (list shortcut)))
      (step i 'left-again (key! 'left '()))     ; so that not all that a page has is written over
      (step i 'compose (text! 'compose "e"))
      (step i 'commit (text! 'commit "\u00e9"))
      (step i 'letter (key! #\b '()))
      (step i 'backspace (key! 'backspace '()))
      (step i 'paste (key! #\v (list shortcut)))
      (step i 'undo (key! #\z (list shortcut)))
      (step i 'menu (key! 'menu '()))
      (step i 'closes (key! 'escape '()))))
  ;; the pointer, over what is there now
  (define-values (px py) (middle-of page-element))
  (for ([el (in-list (some-of (filter on-screen? (element-descendants page-element)) 9))] [i (in-naturals)])
    (when (and (eq? (element-root-of el) r) (on-screen? el))
      (define-values (x y) (middle-of el))
      (point 'pointer-move x y)
      (point 'pointer-down x y) (point 'pointer-up x y)
      (step i 'closes (key! 'escape '()))
      (point 'pointer-down x y) (point 'pointer-move (+ x 3) y) (point 'pointer-move (+ x 14) (+ y 9)) (point 'pointer-move px py)
      (if (even? i) (point 'pointer-up px py) (step i 'gives-up (key! 'escape '())))
      (point 'pointer-up x y)
      (point 'pointer-down x y #:mods '(shift)) (point 'pointer-up x y #:mods '(shift))
      (point 'pointer-down x y #:button 'right) (point 'pointer-up x y #:button 'right)
      (step i 'closes (key! 'escape '()))
      (step i 'wheel ((drive-wheel! d) x y 0 2 #f))))
  (for ([phase (in-list '(began changed ended))]) (step 'wheel phase ((drive-wheel! d) px py 0 (if (eq? phase 'ended) 0 1) phase)))
  (for ([phase (in-list '(began changed ended))])
    (step 'pinch phase ((drive-gesture! d) 'pinch px py phase 5/4 0 #f))
    (step 'rotate phase ((drive-gesture! d) 'rotate px py phase 1 10 #f)))
  (step 'swipe ((drive-gesture! d) 'swipe px py #f 1 0 'left))
  ;; a finger: a tap, and a scroll that has come to rest before it is lifted
  (point 'pointer-down px py #:device 'touch) (point 'pointer-up px py #:device 'touch)
  (point 'pointer-down px py #:device 'touch)
  (point 'pointer-move px (- py 30) #:device 'touch) (point 'pointer-move px (- py 60) #:device 'touch)
  (sleep 0.2)
  (point 'pointer-move px (- py 60) #:device 'touch) (point 'pointer-up px (- py 60) #:device 'touch)
  ;; time: a tooltip, a caret that blinks, a transition
  (point 'pointer-move px py)
  (step 'waits ((drive-tick! d) 700))
  (step 'waits-more ((drive-tick! d) 1500))
  (for ([i (in-range 4)]) (step 'later i (void)))
  (step 'narrower ((drive-resize! d) 500 400))
  (step 'as-before ((drive-resize! d) wide high))
  (step 'dark (root-set-theme! r (drive-dark d)))
  (step 'rtl (set-property! (root-element r) 'direction 'rtl))
  (step 'tab-at-last (key! 'tab '())))

(define (places b) (if (rect? b) (map exact->inexact (list (rect-x b) (rect-y b) (rect-w b) (rect-h b))) b))
;; Which overlay, or the window's own tree, and the way down in it; and the element's type.
(define (path-of r el)
  (cond
    [(not (element? el)) el]
    [else
     (define top (let up ([e el]) (if (element-parent e) (up (element-parent e)) e)))
     (define down
       (let up ([e el] [path '()])
         (define parent (element-parent e))
         (if parent (up parent (cons (index-of (element-children parent) e eq?) path)) path)))
     (list* (element-type-name (element-type el)) (if (eq? top (root-element r)) 'window (or (index-of (root-overlays r) top eq?) 'gone)) down)]))
;; An event without its time.
(define (event-line e)
  (define v (struct->vector e))
  (define time (event-time* e))
  (for/list ([x (in-vector v)] #:unless (and time (eqv? x time))) x))
(define (event-time* e) (with-handlers ([exn:fail? (lambda (_) #f)]) (event-time e)))
;; Without ids, which are only different in each run, and without what the node is made of.
(define (say-tree! say! n)
  (let down ([n n] [indent ""])
    (say! "~a~a ~s ~s ~a ~a ~a ~a" indent (accessibility-node-role n) (accessibility-node-name n) (accessibility-node-value n) (accessibility-node-states n)
          (places (accessibility-node-bounds n)) (sort (accessibility-node-action-names n) symbol<?) (accessibility-node-extras n))
    ;; not of what holds others: a table's is all of its cells
    (define text (if (null? (accessibility-node-children n)) (accessibility-node-read-text n) ""))
    (unless (equal? text "") (say! "~a  text ~s" indent (sha1 (open-input-string text))))
    (for ([k (in-list (accessibility-node-children n))]) (down k (string-append indent " ")))))
