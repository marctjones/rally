#lang racket/base
;; The inspector (layer 9; docs/DESIGN.md §11, rally #15): a second window that shows what a window of the program is made
;; of, and why it looks as it does. For developers.
;;
;;   (open-inspector w)                  opens it for that window, or closes the one there is; a root will do too. #:at el: with that element of the
;;                                       window chosen, and then the one there is stays
;;   (inspect-on-key!)                   Mod-Alt-I does so in each window opened from now on; rally/live turns it on
;;   (make-window-inspector root)        without a window of its own, for a test: window-inspector-view is what it shows
;;   (window-inspector-choose! i el)     shows el, as a click on it in the tree does
;;   (current-source-opener)             a parameter: what opens a line of code, given a srcloc. Gives what to say, or #f
;;
;; It watches the root (root.rkt's window-watcher), reads what it shows through runtime/inspection.rkt, and changes nothing in
;; the window: the outline of the chosen element is painted over it. It reads again after a frame, `refresh-ms` later
;; at the soonest, and holds the elements it lists until then; the chosen one it holds weakly.
(require "../base/contract.rkt" racket/list racket/string (only-in racket/format ~r)
         "../tree/element.rkt" "../runtime/inspection.rkt" "../base/geom.rkt" "../drawing/gfx.rkt" "../mechanisms/input.rkt" "../mechanisms/item-source.rkt" "../tree/keys.rkt" "../mechanisms/layout.rkt"
         (only-in "../runtime/reload.rkt" element-sources undo-code-change! redo-code-change! code-changes) "../tree/changes.rkt" "../runtime/root.rkt" "../tree/signal.rkt" (only-in (submod "../tree/signal.rkt" tools) signal-sources) "../base/words.rkt" "../controls/simple.rkt" "../controls/tabs.rkt" "../controls/tree.rkt"
         "../elements/button.rkt" "../elements/list-view.rkt" "../elements/split-pane.rkt" "../elements/text.rkt" "../windows/window.rkt"
         (only-in "../tree/owner.rkt" check-program))
(provide
 (contract-out
  [open-inspector (->* ((or/c window? root?)) (#:at (or/c #f element?)) void?)]
  [inspect-on-key! (-> void?)]
  [make-window-inspector (->* (root?) (#:later (-> (-> any) any) #:on-close (-> any)) window-inspector?)]
  [window-inspector? (-> any/c boolean?)]
  [window-inspector-view (-> window-inspector? element?)]
  [window-inspector-chosen (-> window-inspector? (or/c #f element?))]
  [window-inspector-choose! (-> window-inspector? element? void?)]
  [window-inspector-close! (-> window-inspector? void?)]
  [current-source-opener (parameter/c (-> srcloc? (or/c #f string?)))]))

;; chosen*: a weak box of an element, or #f. tick: goes up when what is shown may have changed. events, frames: the newest first.
;; pick: #f, 'on, or 'pressed until the button that chose is let go. outlined: the rectangle the outline was last drawn round.
;; step: the id of the chosen step of the record of changes (tree/changes.rkt), or #f.
(struct window-inspector (root chosen* tick expanded events frames moves? status pick* step [outlined #:mutable] [due? #:mutable] later [view #:auto #:mutable] [tree #:auto #:mutable]))
(struct happening (title target-title [outcome #:mutable]))
(define events-kept 200)
(define frames-kept 120)
(define refresh-ms 100)

(define (make-window-inspector r #:later [later (lambda (thunk) (thunk))] #:on-close [on-close void]) (unrecorded (make-one r later on-close)))
(define (make-one r later on-close)
  (define i (window-inspector r (signal #f #:equal? eq?) (signal 0) (signal (hash)) (signal '()) (signal '()) (signal #f) (signal "") (signal #f) (signal #f) #f #f later))
  (signal-set! (window-inspector-expanded i) (for/hash ([el (in-list (first-levels r 5))]) (values (element-id el) #t)))
  (set-window-inspector-view! i (whole-view i))
  ;; the names in the tree are read from the elements, so a step that reached them is news before the window's next frame
  (hash-set! views (window-inspector-view i) (signal-observe! changes-signal (lambda (_) (unrecorded (later-refresh! i)))))
  (set-unrecorded-elements! in-an-inspector?)
  (root-watch! r (window-watcher (lambda (e target) (unrecorded (note-event! i e target))) (lambda (work) (unrecorded (note-frame! i work)))
                                 (lambda (type x y) (unrecorded (picking! i type x y))) (lambda (g) (paint-outline! i g))
                                 (lambda () (unrecorded (signal-set! (window-inspector-chosen* i) #f) (refresh! i)) (on-close))))
  i)
;; What an inspector changes in itself is not in the record that it shows. The view of each -> what ends its watch on the record
(define views (make-weak-hasheq))
(define (in-an-inspector? el) (and (element? el) (or (hash-ref views el #f) (ormap (lambda (a) (hash-ref views a #f)) (element-ancestors el)))))

(define (window-inspector-close! i)
  ((hash-ref views (window-inspector-view i) void))
  (outline! i #f)
  (root-watch! (window-inspector-root i) #f))

(define (tops r) (cons (root-element r) (root-overlays r)))
(define (first-levels r n)
  (let walk ([els (tops r)] [n n])
    (if (zero? n) '() (append els (append-map (lambda (el) (walk (element-children el) (sub1 n))) els)))))
(define (in-window? i el) (eq? (element-root-of el) (window-inspector-root i)))

;; ---- what is chosen ---------------------------------------------------------------------------------

(define (window-inspector-chosen i)
  (define b (signal-peek (window-inspector-chosen* i)))
  (define el (and b (weak-box-value b)))
  (and el (in-window? i el) el))
(define (window-inspector-choose! i el)
  (unrecorded (with-transaction
    (signal-update! (window-inspector-expanded i) (lambda (h) (for/fold ([h h]) ([a (in-list (element-ancestors el))]) (hash-set h (element-id a) #t))))
    (signal-set! (window-inspector-chosen* i) (make-weak-box el))
    (signal-set! (window-inspector-status i) "")
    (refresh! i)))
  (when (window-inspector-tree i) (list-view-scroll-to! (window-inspector-tree i) (element-id el)))
  (outline! i el))

;; Pick: the pointer is the inspector's until a press chose what is under it. -> whether the window does not get it
(define (picking! i type x y)
  (define pick (signal-peek (window-inspector-pick* i)))
  (case (and pick type)
    [(#f) #f]
    [(pointer-down) (define el (element-at (window-inspector-root i) x y))
                    (when el (window-inspector-choose! i el))
                    (signal-set! (window-inspector-pick* i) 'pressed)
                    #t]
    [(pointer-up) (when (eq? pick 'pressed) (signal-set! (window-inspector-pick* i) #f)) #t]
    [(pointer-move) (when (eq? pick 'on) (outline! i (element-at (window-inspector-root i) x y))) #t]
    [else #t]))

;; ---- the outline over the window --------------------------------------------------------------------

(define (outline! i el)
  (define was (window-inspector-outlined i))
  (define now (and el (in-window? i el) (element-shown? el) (element-absolute-bounds el)))
  (unless (equal? was now)
    (set-window-inspector-outlined! i now)
    (for ([b (in-list (list was now))] #:when b) (root-damage! (window-inspector-root i) (rect-inflate b 2)))))
(define (rect-inflate b by) (rect (- (rect-x b) by) (- (rect-y b) by) (+ (rect-w b) (* 2 by)) (+ (rect-h b) (* 2 by))))
(define (paint-outline! i g)
  (define b (window-inspector-outlined i))
  (when b
    (fill-rect! g "#330078D4" (rect-x b) (rect-y b) (rect-w b) (rect-h b))
    (stroke-rect! g "#FF0078D4" 1 (rect-x b) (rect-y b) (rect-w b) (rect-h b))))

;; ---- what happens in the window ---------------------------------------------------------------------

(define (put! s v kept) (signal-update! s (lambda (l) (cons v (if (>= (length l) kept) (take l (sub1 kept)) l)))))

(define (note-event! i e target)
  (cond
    [(and (memq (event-type e) '(pointer-move wheel)) (not (signal-peek (window-inspector-moves? i)))) void]
    [else
     (define h (happening (event-title e) (and target (element-title target)) (word 'not-taken)))
     (put! (window-inspector-events i) h events-kept)
     (lambda (taker)
       (when taker
         (set-happening-outcome! h (if (element? taker) (word 'took (element-title taker)) (word 'shortcut)))
         (unrecorded (later-refresh! i))))]))

(define (note-frame! i work)
  ;; the chosen element may have moved: the next frame draws the outline where it is
  (define el (window-inspector-chosen i))
  (unless (signal-peek (window-inspector-pick* i)) (outline! i el))
  (put! (window-inspector-frames i) work frames-kept)
  (later-refresh! i))
(define (later-refresh! i)
  (unless (window-inspector-due? i)
    (set-window-inspector-due?! i #t)
    ((window-inspector-later i) (lambda () (set-window-inspector-due?! i #f) (refresh! i)))))
(define (refresh! i) (unrecorded (signal-update! (window-inspector-tick i) add1)))

;; ---- the view ---------------------------------------------------------------------------------------

(define (whole-view i)
  (define r (window-inspector-root i))
  (define pick (window-inspector-pick* i))
  (column #:grow 1 #:padding 8 #:gap 8 #:align 'stretch
          (row #:gap 8 #:align 'center
               (button (word 'pick) #:key 'pick #:toggle? #t #:checked? (signal-map (lambda (p) (and p #t)) pick) #:tooltip (word 'pick-tip)
                       #:on-change (lambda (on?) (signal-set! pick (and on? 'on)) (outline! i (window-inspector-chosen i))))
               (text (window-inspector-status i) #:key 'status #:live 'polite #:grow 1 #:style-class 'secondary))
          (split-pane #:grow 1 #:position 340 #:min 160
                      (element-tree i)
                      (tabs #:key 'details
                            (list (tab 'properties (word 'properties) (lambda () (fact-list i 'properties property-facts)))
                                  (tab 'layout (word 'layout) (lambda () (fact-list i 'layout layout-facts)))
                                  (tab 'accessibility (word 'accessibility) (lambda () (fact-list i 'accessibility accessibility-facts)))
                                  (tab 'source (word 'source) (lambda () (source-list i)))
                                  (tab 'why (word 'why) (lambda () (why-list i)))
                                  (tab 'changes (word 'changes) (lambda () (changes-view i)))
                                  (tab 'events (word 'events) (lambda () (event-list i)))
                                  (tab 'frames (word 'frames) (lambda () (frame-list i))))))))

(define (element-tree i)
  (define r (window-inspector-root i))
  (define children element-children)
  (define shown
    (tree #:key 'tree #:name (word 'elements) #:grow 1
          ;; a new list each time, so that the tree reads again
          (signal-map (lambda (_) (tops r)) (window-inspector-tick i) #:equal? eq?)
          children
          #:label element-title #:item-key element-id #:leaf? (lambda (el) (null? (children el)))
          #:expanded (window-inspector-expanded i)
          #:on-expand (lambda (el open?) (signal-update! (window-inspector-expanded i) (lambda (h) (if open? (hash-set h (element-id el) #t) (hash-remove h (element-id el))))))
          #:selected (signal-map (lambda (b) (let ([el (and b (weak-box-value b))]) (and el (element-id el)))) (window-inspector-chosen* i))
          #:on-select (lambda (el) (when (and el (in-window? i el)) (window-inspector-choose! i el)))))
  (set-window-inspector-tree! i shown)
  shown)

;; A list of what `items` gives, read again at each tick; of the chosen element, or in its place why there is none.
(define (item-list name items #:key key #:label label #:detail [detail (lambda (x) #f)] #:on-activate [on-activate #f] #:empty empty #:grow [grow 1])
  (list-view #:key key #:name name #:grow grow #:empty empty #:on-activate (and on-activate (lambda (p) (on-activate (cdr p))))
             #:source (signal-map (lambda (xs) (list-source (for/list ([x (in-list xs)] [n (in-naturals)]) (cons n x))
                                                            #:key car #:label (lambda (p) (label (cdr p))) #:detail (lambda (p) (detail (cdr p)))))
                                  items #:equal? eq?)))
(define (of-chosen i what)
  (signal-map (lambda (_tick _chosen) (define el (window-inspector-chosen i)) (if el (what el) '())) (window-inspector-tick i) (window-inspector-chosen* i)))
(define (why-none i)
  (signal-map (lambda (b _) (word (if (and b (not (window-inspector-chosen i))) 'element-gone 'nothing-chosen))) (window-inspector-chosen* i) (window-inspector-tick i)))

(define (fact-list i key facts)
  (item-list (word key) (of-chosen i facts) #:key key #:empty (why-none i)
             #:label (lambda (f) (format "~a: ~a" (fact-name f) (fact-value f)))
             #:detail (lambda (f) (case (fact-source f)
                                    [(#f) #f] [(argument) (word 'from-argument)] [(signal) (word 'from-signal)] [(style) (word 'from-style)]
                                    [(context) (word 'from-context)] [else (word 'from-default)]))))
(define (source-list i)
  (item-list (word 'source) (of-chosen i element-sources) #:key 'source
             #:empty (signal-map (lambda (why _) (if (window-inspector-chosen i) (word 'no-source) why)) (why-none i) (window-inspector-tick i))
             ;; the file and the directory it is in
             #:label (lambda (at)
                       (define parts (explode-path (srcloc-source at)))
                       (format "~a:~a" (apply build-path (take-right parts (min 2 (length parts)))) (srcloc-line at)))
             #:on-activate (lambda (at) (signal-set! (window-inspector-status i) (or ((current-source-opener) at) "")))))
(define (event-list i)
  (column #:grow 1 #:gap 6 #:align 'stretch
          (row #:gap 8 #:align 'center
               (checkbox (word 'pointer-moves) #:key 'moves #:checked? (window-inspector-moves? i) #:on-change (lambda (on?) (signal-set! (window-inspector-moves? i) on?)))
               (button (word 'clear) #:key 'clear #:action (lambda () (signal-set! (window-inspector-events i) '()))))
          (item-list (word 'events) (signal-map (lambda (es _) (append es '())) (window-inspector-events i) (window-inspector-tick i) #:equal? eq?)
                     #:key 'events #:empty (word 'none)
                     #:label (lambda (h) (if (happening-target-title h) (format "~a: ~a" (happening-title h) (happening-target-title h)) (happening-title h)))
                     #:detail happening-outcome)))
(define (frame-list i)
  (define r (window-inspector-root i))
  (item-list (word 'frames) (signal-map (lambda (fs _) fs) (window-inspector-frames i) (window-inspector-tick i)) #:key 'frames #:empty (word 'none)
             #:label (lambda (w) (word 'frame-line (~r (frame-work-ms w) #:precision '(= 1)) (number->string (frame-work-layouts w)) (number->string (frame-work-paints w))))
             #:detail (lambda (w) (word 'drawn (~r (min 100 (* 100 (/ (for/sum ([b (in-list (frame-work-damage w))]) (* (rect-w b) (rect-h b)))
                                                                    (max 1 (* (root-width r) (root-height r)))))) #:precision 0)))))

;; ---- what the program did, step by step -------------------------------------------------------------

;; Of a signal, the name of its definition or a number
(define (signal-title s) (format "~a" (or (object-name s) 'signal)))
(define (cut s most) (if (> (string-length s) most) (string-append (substring s 0 (sub1 most)) "\u2026") s))
;; This module is loaded before a program that rally/live runs, so it sees into the program's structs
(define tools-inspector (current-inspector))
(define (short v) (cut (parameterize ([current-inspector tools-inspector]) (brief v)) 40))
(define (step-title s)
  (cond [(step-went-to s) => (lambda (id) (if (find-step id) (word 'went-to (number->string id)) (word 'went-to-start)))]
        [(step-element s) => (lambda (el) (if (element? el) (word 'call-of (symbol->string (step-name s)) (element-title el)) (step-cause s)))]
        [else (or (step-cause s) (word 'not-in-a-call))]))
(define (find-step id) (findf (lambda (s) (= (step-id s) id)) (change-steps)))
(define (change-line c) (word 'changed-to (signal-title (change-signal c)) (short (change-old c)) (short (change-new c))))

(define (changes-view i)
  (define chosen (window-inspector-step i))
  (define steps (signal-map (lambda (_) (reverse (change-steps))) changes-signal #:equal? eq?))
  (define can (lambda (f) (signal-map (lambda (_) (and (f) #t)) changes-signal)))
  (define (choose! id) (unrecorded (signal-set! chosen id)))
  (define (go! id) (when id (show-step! id) (choose! (shown-step))))
  (column #:grow 1 #:gap 6 #:align 'stretch
          (row #:gap 8 #:align 'center
               (button (word 'step-back) #:key 'back #:enabled? (can step-before) #:action (lambda () (go! (step-before))))
               (button (word 'step-forward) #:key 'forward #:enabled? (can step-after) #:action (lambda () (go! (step-after))))
               (button (word 'last-step) #:key 'latest #:enabled? (can step-after) #:action (lambda () (go! (latest))))
               (checkbox (word 'record) #:key 'record #:checked? (signal-map (lambda (_) (recording-changes?)) changes-signal) #:on-change (lambda (on?) (record-changes! on?)))
               (button (word 'clear) #:key 'clear-changes #:action (lambda () (clear-changes!))))
          (list-view #:key 'steps #:name (word 'changes) #:grow 3
                     #:empty (signal-map (lambda (_) (word (if (recording-changes?) 'no-changes 'not-recorded))) changes-signal)
                     #:source (signal-map (lambda (ss) (list-source ss #:key step-id #:label (lambda (s) (format "~a  ~a" (step-id s) (step-title s)))
                                                                    #:detail (lambda (s)
                                                                               (define line (cut (string-join (map change-line (step-changes s)) "; ") 48))      ; the step's own lines have it all
                                                                               (if (eqv? (step-id s) (shown-step)) (string-append (word 'shown-now) ". " line) line))))
                                          steps #:equal? eq?)
                     #:selected chosen #:on-select (lambda (s) (choose! (and s (step-id s))))
                     #:on-activate (lambda (s) (go! (step-id s))))
          (item-list (word 'properties) (signal-map (lambda (id _) (let ([s (and id (find-step id))]) (if s (step-lines s) '()))) chosen changes-signal) #:key 'step
                     #:empty (word 'choose-step) #:grow 2
                     #:label car #:detail cadr
                     #:on-activate (lambda (l) (define el (caddr l)) (when (and el (in-window? i el)) (window-inspector-choose! i el))))
          (code-row i)))
;; The newest step that began something, however often one went back since
(define (latest) (for/last ([s (in-list (change-steps))] #:unless (step-went-to s)) (step-id s)))
;; The signals of a step and the elements that followed, each (list label detail element-or-#f)
(define (step-lines s)
  (append (for/list ([c (in-list (step-changes s))])
            (list (change-line c) (and (or (eq? #t (can-change-inside? (change-old c))) (eq? #t (can-change-inside? (change-new c)))) (word 'may-differ)) #f))
          (for/list ([f (in-list (step-followers s))])
            (list (element-title (car f)) (word 'followed (string-join (map symbol->string (cdr f)) ", ")) (car f)))))

;; Why the chosen element is as it is: the steps that it followed, the newest first, with the signals behind each property
(define (why-lines el)
  (for*/list ([s (in-list (reverse (change-steps)))] [f (in-value (assq el (step-followers s)))] #:when f [name (in-list (cdr f))])
    (define from (let ([b (and (not (eq? name 'children)) (element-binding el name))]) (if b (signal-sources b) '())))
    (define lines (for/list ([c (in-list (step-changes s))] #:when (or (null? from) (memq (change-signal c) from))) (change-line c)))
    (list (format "~a: ~a" name (string-join lines "; ")) (word 'by-step (number->string (step-id s)) (step-title s)) (step-id s))))
(define (why-list i)
  (item-list (word 'why) (signal-map (lambda (lines _) lines) (of-chosen i why-lines) changes-signal) #:key 'why
             #:empty (signal-map (lambda (why _) (if (window-inspector-chosen i) (word 'no-reason) why)) (why-none i) (window-inspector-tick i))
             #:label car #:detail cadr))

;; Code that was loaded again while the program ran, undone and done again
(define (code-row i)
  (define now (signal-map (lambda (_) (call-with-values code-changes list)) (window-inspector-tick i)))
  (define (after! r) (refresh! i))
  (row #:gap 8 #:align 'center #:visible? (signal-map (lambda (n) (or (positive? (car n)) (positive? (cadr n)))) now)
       (button (word 'undo-code) #:key 'undo-code #:enabled? (signal-map (lambda (n) (positive? (car n))) now) #:action (lambda () (after! (undo-code-change!))))
       (button (word 'redo-code) #:key 'redo-code #:enabled? (signal-map (lambda (n) (positive? (cadr n))) now) #:action (lambda () (after! (redo-code-change!))))
       (text (signal-map (lambda (n) (if (null? (caddr n)) (word 'code-as-saved) (word 'code-differs (string-join (map file-title (caddr n)) ", ")))) now)
             #:key 'code #:live 'polite #:grow 1 #:style-class 'secondary)))
(define (file-title p) (let-values ([(_base name _dir?) (split-path p)]) (path->string name)))

;; ---- opening a line of code -------------------------------------------------------------------------

;; RALLY_EDITOR is a command with ~a for the file and then the line, "code -g ~a:~a". Without it the place goes to the clipboard.
(define (open-source at)
  (define file (path->string (srcloc-source at)))
  (define place (format "~a:~a" file (srcloc-line at)))
  (define command (getenv "RALLY_EDITOR"))
  (cond
    [command
     (define words (string-split command))
     (define program (and (pair? words) (find-executable-path (car words))))
     ;; the file fills the first ~a, wherever it is, and the line the second
     (define-values (arguments _left)
       (for/fold ([done '()] [left (list file (number->string (srcloc-line at)))] #:result (values (reverse done) left)) ([w (in-list (if program (cdr words) '()))])
         (define parts (string-split w "~a" #:trim? #f))
         (define n (min (length left) (sub1 (length parts))))
         (values (cons (string-append* (car parts) (append-map list (append (take left n) (make-list (- (length parts) 1 n) "")) (cdr parts))) done) (drop left n))))
     (cond
       [program
        (define-values (process _out in _err) (apply subprocess (current-output-port*) #f (current-error-port*) program arguments))
        (when in (close-output-port in))
        (word 'opened place)]
       [else (word 'not-opened place)])]
    [else (set-clipboard-text! place) (word 'copied place)]))
;; The program's own ports, when a process can write to them.
(define (current-output-port*) (let ([p (current-output-port)]) (and (file-stream-port? p) p)))
(define (current-error-port*) (let ([p (current-error-port)]) (and (file-stream-port? p) p)))
(define current-source-opener (make-parameter open-source))

;; ---- its window -------------------------------------------------------------------------------------

(define open-ones (make-weak-hasheq))   ; the root looked at -> its inspector and a thunk that closes it
(define (open-inspector of #:at [el #f])
  (check-program 'open-inspector)
  (define r (if (root? of) of (window-root of)))
  (define there (hash-ref open-ones r #f))
  (cond
    [(and there el) (window-inspector-choose! (car there) el)]
    [there ((cdr there))]
    [else
     ;; it goes with the window it looks at, which may be the program's last
     (define i (make-window-inspector r #:later (lambda (thunk) (call-after refresh-ms thunk)) #:on-close (lambda () (call-soon close-it!))))
     (define w (open-window (window-inspector-view i) #:title (word 'inspector-of (or (root-window-title r) (element-title (root-element r)))) #:width 860 #:height 560 #:menu-bar? #f
                            #:on-close (lambda () (let-go!))))
     ;; on-close is for a person's closing it, not for window-close!
     (define (let-go!) (hash-remove! open-ones r) (window-inspector-close! i))
     (define (close-it!) (let-go!) (unless (window-closed? w) (window-close! w)))
     (hash-set! open-ones r (cons i close-it!))
     (when el (window-inspector-choose! i el))])
  (void))

(define inspector-key (hash '(meta alt #\i) #t))
(define (inspect-on-key!)
  (set-root-made-hook!
   (lambda (r)
     (root-add-key-hook! r (lambda (type key mods)
                             (and (eq? type 'key-down) (key-lookup inspector-key key mods)
                                  ;; not while the key is still on its way through the window
                                  (begin (call-soon (lambda () (open-inspector r))) #t)))))))
