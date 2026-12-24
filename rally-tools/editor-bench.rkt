#lang racket/base
;; From a keystroke to the screen, in the demo editor (rally-demo/editor.rkt) and in a long rich text, on the host RALLY_HOST names
;; (rally #125, #406).
;;
;;   RALLY_HOST=cocoa RALLY_ON_SCREEN=1 racket rally-tools/editor-bench.rkt [--only a,b] [--keys n] [--budget ms] [--report]
;;
;; With RALLY_HIDDEN=1 nothing shows on a Mac's screen.
;;
;; The editor's whole window, 1000 x 700 points, with line numbers, syntax styles, a status bar that follows the caret,
;; and its menu bar. Each scenario types into a text, a new line now and then, after 30 keys to warm up:
;;   note        a page of prose
;;   program     5,000 lines of code
;;   large       60,000 lines
;;   long-line   one line of 100,000 characters
;;   split       the program, shown twice
;;   decorated   1,000 styled ranges in view over the program, moved by every key
;; The others are of one rich text of 100,000 words, about 200 pages, with a table of 500 rows and 4 columns in its middle, in
;; a text view that fills a window of the same size:
;;   rich        in a paragraph a quarter of the way down, the table far out of view
;;   rich-cell   at the end of a cell in the table's middle row
;;   rich-marked at the end of words that are bold and have a property of the program's, so that each key sets the two beside
;;               equal ones, as bold typing and tracked changes do. No new line: the styles would end there
;;
;; Each scenario types its keys twice. First as a test does, each key and then its frame at once:
;;   key    from the key event to the frame handed to the window system: the edit, the application's signals, style, layout,
;;          paint and present
;;   loop   the wall time of a key and the host's own turn after it, which adds the compositor's commit
;; Then through the host: the key is queued as an event is, and the host says when the frame may come. The keys are 40 to 56 ms
;; apart, so that they do not fall in step with the display. The system's own way with a key, from the keyboard to the
;; program, is in neither.
;;   host   from the queued key to its frame handed to the window system
;;   work   the part of it that the program worked for the key: the edit and the frame
;;   wait   the rest: for the host's loop and, on GTK, for the frame clock. Elsewhere a window at rest gets its frame at once
;; Prints a table of milliseconds and a line of S-expression for each scenario. The exit code is 1 when the median key
;; of any is over the budget, 16 ms unless --budget says otherwise; --report only prints.
(require racket/cmdline racket/format racket/list racket/string
         "../rally-demo/editor.rkt" "../rally/private/mechanisms/edit-menu.rkt" "../rally/private/mechanisms/menu-bar.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/base/rich-text.rkt" "../rally/private/runtime/root.rkt"
         "../rally/private/tree/signal.rkt" "../rally/private/tree/text-decoration.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/theme/default.rkt" "../rally/private/windows/window.rkt"
         (only-in "../rally/private/host/native/driver.rkt" native-window-frame-times) "../rally-tests/on-screen.rkt")
(when (eq? (current-host) 'cocoa) (unless (on-screen? "editor-bench") (exit 0)))

(define keys 200) (define budget 16) (define report-only? #f) (define only #f)
(command-line #:program "editor-bench"
              #:once-each
              [("--only") names "these scenarios, with commas between" (set! only (map string->symbol (string-split names ",")))]
              [("--keys") n "keys timed in each scenario" (set! keys (string->number n))]
              [("--budget") ms "the most a median key may take" (set! budget (string->number ms))]
              [("--report") "print only: exit with 0 whatever the times" (set! report-only? #t)])

(define prose "The caret, a click and the selection agree with what is drawn, in any script and either direction. ")
(define (paragraphs n) (string-join (for/list ([i n]) (string-append* (for/list ([_ (+ 2 (modulo i 5))]) prose))) "\n\n"))
(define (code n)
  (string-join (for/list ([i n]) (case (modulo i 5)
                                   [(0) (format "(define (step-~a state x)" i)]
                                   [(1) "  (if (> x 0) \"positive\"   ; the usual case"]
                                   [(2) "      (let ([y (* x 2)])"]
                                   [(3) "        (list state y \"negative or zero\"))))"]
                                   [else ""]))
               "\n"))

;; What a scenario types into. view: what the window shows. text-view: -> the one that has the keyboard. at: where the caret
;; goes. bar: the menu bar. prepare!: done once the caret is there. kept: a hash of the properties that each typed character must
;; have in the end, or #f where a key now and then is a new line.
(struct scene (view text-view at bar prepare! kept))

(define ((in-editor text [prepare! void]))
  (define e (make-editor))
  (editor-open! e #:text text)
  (scene (editor-view e) (lambda () (editor-text-view e)) (quotient (string-length text) 2) (editor-menu-bar e) (lambda () (prepare! e)) #f))
(define (decorate! e)
  (define-values (_a caret) (text-view-selection (editor-text-view e)))
  (editor-decorate! e (for/list ([i 1000])
                        (define from (+ caret -400 i))
                        (style-range from (+ from 2) (list-ref '(strong link match) (modulo i 3)) #:priority (modulo i 4)))))

;; ---- the rich text --------------------------------------------------------------------------------

(define paragraph-count 1250) (define paragraph-words 80)
(define table-rows 500)
(define words (string-split "the rows of a table and the lines of a paragraph are laid out only where a person can see them so a long text opens at once"))
(define (some-words from n) (string-join (for/list ([i (in-range from (+ from n))]) (list-ref words (modulo i (length words))))))
(define rich-paragraphs (for/list ([i (in-range paragraph-count)]) (some-words (* 7 i) paragraph-words)))
(define marked (hash 'bold #t 'reviewer "Ann"))     ; on the first 40 characters of each paragraph
(define marked-size 40)

;; d after what a command of rich text gives, which Undo does not take back
(define (written d change)
  (apply-transaction d (rich-text-transaction d change #f #:annotations (list (cons add-to-history-annotation #f)))))
;; The document, where its paragraph a quarter of the way down starts, and a place in its table. Made when first asked for.
(define the-rich-text #f)
(define (rich-text-parts)
  (unless the-rich-text
    (define starts (for/fold ([l '(0)] #:result (reverse l)) ([p (in-list rich-paragraphs)]) (cons (+ (car l) (string-length p) 1) l)))
    (define d0 (text-document (string-append (string-join rich-paragraphs "\n") "\n") #:extensions (list (rich-text-extension))))
    (define steps
      (append* (for/list ([from (in-list starts)] [p (in-list rich-paragraphs)] [i (in-naturals)])
                 (define end (+ from (string-length p)))
                 (append (for/list ([(key value) (in-hash marked)]) (property-step from (+ from marked-size) key value))
                         (list (property-step (- end 20) (- end 5) 'italic #t) (property-step end (add1 end) 'space-after 8))
                         (if (= 0 (modulo i 10)) (list (property-step end (add1 end) 'align 'center)) '())))))
    (define d1 (written d0 (rich-text-change (changes-empty (editor-state-length d0)) steps)))
    (define at (list-ref starts (quotient paragraph-count 2)))
    (define table
      (table-text (for/list ([i (in-range table-rows)]) (list (format "Row ~a" i) (some-words i 4) (some-words (* 3 i) 6) (number->string (* 5 i))))
                  #:column-widths '(90 #f #f 80)))
    (define-values (change _selection) (insert-table (state-rich-text d1) at table))
    (set! the-rich-text (list (written d1 change) (list-ref starts (quotient paragraph-count 4)) at)))
  (apply values the-rich-text))
;; place: the document, the start of a paragraph and of the table -> where the caret goes
(define ((in-rich-text place [kept #f]))
  (define-values (d paragraph table) (rich-text-parts))
  (define document (signal d #:equal? eq?))
  (define v (text-view document #:name "Report" #:grow 1 #:styled? #t #:typed-properties '(reviewer) #:on-change (lambda (d _tr) (signal-set! document d))))
  (scene v (lambda () v) (place d paragraph table) (menu-bar (bar-menu "Edit" (edit-menu))) void kept))
(define (in-the-middle-cell d _paragraph table)
  (text-table-cell-to (text-table-cell-ref (text-table-at (state-rich-text d) table) (quotient table-rows 2) 1)))

;; name -> a scene, made when its turn comes
(define scenarios
  (list (cons 'note (in-editor (paragraphs 6)))
        (cons 'program (in-editor (code 5000)))
        (cons 'large (in-editor (code 60000)))
        (cons 'long-line (in-editor (string-append* (for/list ([_ (quotient 100000 (string-length prose))]) prose))))
        (cons 'split (in-editor (code 5000) (lambda (e) ((editor-action e 'split)))))
        (cons 'decorated (in-editor (code 5000) decorate!))
        (cons 'rich (in-rich-text (lambda (_d paragraph _table) (+ paragraph 200))))
        (cons 'rich-cell (in-rich-text in-the-middle-cell))
        (cons 'rich-marked (in-rich-text (lambda (_d paragraph _table) (+ paragraph marked-size)) marked))))

(define (percentile l p) (list-ref l (min (sub1 (length l)) (inexact->exact (floor (* p (length l)))))))
(define (now) (current-inexact-milliseconds))

(current-host-loop 'stepped)
(define warm-up 30)
(define (run name make)
  (define s (make))
  (define w (open-window (scene-view s) #:title (format "Rally editor bench: ~a" name) #:width 1000 #:height 700 #:theme light-theme))
  (set-menu-bar! (scene-bar s))
  (define r (window-root w))
  (define (view) ((scene-text-view s)))
  (define (turn) (run-host-step! #:timeout 0))
  (define (settle) (for ([_ 10]) (turn) (window-run-frame! w)))
  (settle)
  (text-view-select! (view) (scene-at s) (scene-at s))
  (settle)
  ((scene-prepare! s))
  (settle)
  (root-focus! r (view))
  (settle)
  (define (typed-length) (editor-state-length (text-view-document (view))))
  (define before (typed-length))
  ;; by: 7 or 11, so that the second time no word is typed that the first time put in. The demo editor would offer that one, and Enter
  ;; take it instead of a new line
  (define (press! i by)
    (root-key! r 'key-down (if (and (not (scene-kept s)) (= 39 (modulo i 40))) 'enter (integer->char (+ 97 (modulo (* i by) 26))))))

  ;; -> ms to the frame, and to the end of the host's turn
  (define (type! i)
    (define t0 (now))
    (press! i 7)
    (window-run-frame! w)
    (define t1 (now))
    (turn)
    (list (- t1 t0) (- (now) t0)))
  ;; The same key through the host: -> ms to the frame, those worked, and those waited.
  (define (send! i)
    (define pause-end (+ (now) 40 (modulo (* i 7) 17)))
    (let loop () (define left (- pause-end (now))) (when (> left 0) (run-host-step! #:timeout (/ left 1000.0)) (loop)))
    (define edit #f)          ; ms the key's own event took
    (define frames #f)        ; the window's frame times then, newest first: a new list with each frame
    (define t0 (now))
    (call-soon (lambda ()
                 (define t (now))
                 (press! i 11)
                 (set! edit (- (now) t))
                 (set! frames (native-window-frame-times w))))
    (let loop ()
      (run-host-step! #:timeout 0.1)
      (when (or (not frames) (eq? frames (native-window-frame-times w)))
        (when (> (- (now) t0) 5000) (error 'editor-bench "~a: the host gave the window no frame for a key" name))
        (loop)))
    (define all (- (now) t0))
    (define work (+ edit (car (native-window-frame-times w))))
    (list all work (max 0 (- all work))))

  (for ([i warm-up]) (type! i))
  (collect-garbage)
  (define at-once (for/list ([i keys]) (type! i)))
  (collect-garbage)
  (define through-host (for/list ([i keys]) (send! i)))
  (check-typed name s (- (typed-length) before))
  (window-close! w)
  (for ([_ 5]) (turn))
  (define (times l get) (sort (map get l) <))
  (define columns
    (list (times at-once first) (times at-once second) (times through-host first) (times through-host second) (times through-host third)))
  (define-values (key loop host work wait) (apply values columns))
  (define row
    (list (percentile key 1/2) (percentile key 95/100) (last key) (percentile loop 1/2) (percentile loop 95/100)
          (percentile host 1/2) (percentile host 95/100) (percentile work 1/2) (percentile wait 1/2) (percentile wait 95/100)))
  (printf "~a~a\n" (~a name #:width 12) (string-append* (for/list ([v row]) (~r v #:precision '(= 2) #:min-width 10))))
  (printf ";; ~s\n" `(editor-bench (host ,(current-host)) (scenario ,name)
                                   ,@(map list '(key-p50 key-p95 key-max loop-p50 loop-p95 host-p50 host-p95 work-p50 wait-p50 wait-p95) row)))
  (flush-output)     ; one that is stopped has said how far it got
  (car row))

;; Every key put one character in, with the properties it was to have: else what was timed is not what the scenario says.
(define (check-typed name s typed)
  (define pressed (+ warm-up keys keys))
  (unless (= typed pressed) (error 'editor-bench "~a: ~a keys typed ~a characters" name pressed typed))
  (when (scene-kept s)
    (define properties (editor-state-properties (text-view-document ((scene-text-view s)))))
    (for* ([p (in-range (scene-at s) (+ (scene-at s) typed))] [(key value) (in-hash (scene-kept s))])
      (unless (equal? (hash-ref (property-set-at properties p) key #f) value)
        (error 'editor-bench "~a: the character typed at ~a is not ~a" name p key)))))

(define chosen
  (if only
      (for/list ([name (in-list only)]) (or (assq name scenarios) (error 'editor-bench "no scenario ~a" name)))
      scenarios))
(printf "host ~a, window 1000x700 at scale ~a, ~a keys a scenario each way, budget ~a ms\n" (current-host)
        (let ([s (screens)]) (if (pair? s) (host-screen-scale (car s)) 1)) keys budget)
(printf "~a~a\n" (~a "scenario" #:width 12)
        (string-append* (for/list ([h '("key p50" "key p95" "key max" "loop p50" "loop p95" "host p50" "host p95" "work p50" "wait p50" "wait p95")])
                          (~a h #:min-width 10 #:align 'right))))
(define medians (for/list ([s (in-list chosen)]) (cons (car s) (run (car s) (cdr s)))))
(define over (filter (lambda (m) (> (cdr m) budget)) medians))
(unless (null? over) (printf "over ~a ms: ~a\n" budget (string-join (map (lambda (m) (symbol->string (car m))) over) ", ")))
(exit (if (or report-only? (null? over)) 0 1))
