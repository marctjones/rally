#lang racket/base
;; What one key costs in a text field and a text view (rally #873). Headless: a window of the test backend, and nothing on a screen.
;;
;;   racket rally-tools/text-keys-bench.rkt                      every scenario
;;   racket rally-tools/text-keys-bench.rkt --save FILE          and writes the figures, to compare with later
;;   racket rally-tools/text-keys-bench.rkt --against FILE       and each figure as a ratio to the saved one
;;   racket rally-tools/text-keys-bench.rkt --profile SCENARIO   the ten functions that take most of the time in this one
;;
;; A key is what the host sends for it and the frame after it: a typed character is committed text, as a host sends it where
;; there is a caret; an arrow is a key down and a key up. For each scenario:
;;   ms       the median time of a key
;;   KB       allocated for a key: what (current-memory-use 'cumulative) grew by over the keys, divided by their number
;;   paints   how many times an element's painters ran for a key
;; What puts a scene back between two keys is not counted. Nothing fails on a figure: a person or a session compares. Figures
;; are compared with those of the same machine only. The theme is that of rally/test's test-theme (Inter, the Linux look), so
;; that the fonts and measures are the same everywhere, except where a scenario says another.
;;
;; This is the cost on the interface thread. rally-tools/key-to-screen.rkt adds the host and the display (docs/BENCHMARKS.md).
(require racket/cmdline racket/format racket/list racket/pretty racket/runtime-path racket/string
         "../rally/main.rkt" "../rally/editor.rkt" (only-in "../rally/element.rkt" element-look element-absolute-bounds look-ref)
         "../rally/private/host/headless.rkt"
         (only-in "../rally/private/host/native/driver.rkt" native-window-hear! native-window-handle)
         (only-in "../rally/private/host/native/backend.rkt" host-text make-host-pointer)
         (only-in "../rally/private/drawing/fonts.rkt" ensure-inter!)
         (only-in "../rally/private/base/geom.rkt" rect-x rect-y rect-h)
         (only-in "../rally/private/runtime/root.rkt" root-focus! root-close!)
         (only-in (submod "../rally/private/runtime/root/paint.rkt" counting) painter-runs))
(provide text-scenario-names measure-text)
(define-runtime-path here ".")

;; ---- scenes -----------------------------------------------------------------------------------------

;; keys: how many are timed. warm-up: how many are pressed first. key!: a step's number -> the key, with its frame.
;; restore!: a step's number -> puts back what the key changed, untimed. check: -> #f, or why the keys did not do what they should.
(struct scene (hl keys warm-up key! restore! check))

(define (theme [scheme 'light])
  (unless (ensure-inter!) (error 'text-keys-bench "the bundled font, Inter, cannot be used on this system"))
  (rally-theme #:scheme scheme #:os 'linux #:font-face "Inter" #:reduced-motion? #t))

(define (show el #:scheme [scheme 'light])
  (define hl (make-headless el #:width 800 #:height 600 #:theme (theme scheme)))
  (root-focus! (headless-root hl) el)
  (headless-frame! hl)
  hl)
(define (commit! hl s)
  (native-window-hear! hl (host-text (native-window-handle hl) 'commit s 0 0))
  (headless-frame! hl))
(define (letter i) (if (= 5 (modulo i 6)) " " (string (integer->char (+ 97 (modulo (* i 7) 26))))))
(define (length-of el) (editor-state-length (text-view-document el)))
(define (view-on s) (text-view (text-document s) #:name "Text"))
(define (select! hl el from [to from])
  (text-view-select! el from to)
  (headless-frame! hl))

;; Lines of 59 characters, and a new line after each. 10,000 of them are 600,000 characters, 9,833 are 590,000.
(define line "the caret, a click and the selection agree with the drawing")
(define (lines n) (string-append* (for/list ([_ n]) (string-append line "\n"))))
(define big-lines 9833)
(define (twenty) (lines 20))
(define (big) (lines big-lines))
(define (wrapped)
  (string-join (for/list ([_ 2000]) (string-join (for/list ([_ 4]) line) " ")) "\n"))

;; a text field that holds five characters: what is typed is taken out again
(define (field-scene kind)
  (define el (text-field "abcde" #:name "Field"))
  (define hl (show el))
  (headless-key! hl 'end)
  (case kind
    [(typing) (scene hl 200 30 (lambda (i) (commit! hl "x")) (lambda (i) (headless-key! hl 'backspace))
                     (lambda () (and (not (equal? (text-field-text el) "abcde")) (format "the field holds ~s" (text-field-text el)))))]
    [(arrow) (scene hl 200 30 (lambda (i) (headless-key! hl (if (even? i) 'left 'right))) void
                    (lambda () (and (not (equal? (text-field-text el) "abcde")) "the field changed")))]))

;; a view with the caret at the end of a line in the middle of the text, or at pos
(define (view-scene s kind #:at [pos #f])
  (define el (view-on s))
  (define hl (show el))
  (define n (string-length s))
  (define middle (or pos (let loop ([i (quotient n 2)]) (if (or (= i n) (char=? (string-ref s i) #\newline)) i (loop (add1 i))))))
  (select! hl el middle)
  (define (grew by) (lambda () (and (not (= (length-of el) (+ n by))) (format "the text grew by ~a, not ~a" (- (length-of el) n) by))))
  (case kind
    [(typing) (scene hl 200 30 (lambda (i) (commit! hl (letter i))) void (grew 230))]
    [(arrow) (scene hl 200 30 (lambda (i) (headless-key! hl (if (even? i) 'left 'right))) void (grew 0))]
    [(idle) (scene hl 200 30 (lambda (i) (headless-frame! hl)) void (grew 0))]))

;; 1,800 characters typed into an empty first line of the large text
(define (long-line-scene)
  (define s (string-append "\n" (big)))
  (define el (view-on s))
  (define hl (show el))
  (define keys 1800)
  (define warm 30)
  (define typed 0)
  (select! hl el 0)
  (scene hl keys warm
         (lambda (i) (commit! hl (letter i)) (set! typed (add1 typed)))
         ;; the warm-up's characters are taken out again, so that the line starts empty
         (lambda (i) (when (= typed warm)
                       (select! hl el 0 warm)
                       (headless-key! hl 'backspace)
                       (set! typed (add1 typed))))
         (lambda () (and (not (= (length-of el) (+ (string-length s) keys)))
                         (format "the text grew by ~a, not ~a" (- (length-of el) (string-length s)) keys)))))

;; Shift and an arrow, so that the selection stays, in high contrast, whose selected text has an ink of its own
(define (selection-arrow-scene)
  (define el (view-on (twenty)))
  (define hl (show el #:scheme 'high-contrast))
  (define from 70)
  (define to (* 12 60))
  (select! hl el from to)
  (when (equal? (look-ref (element-look el 'selection) 'foreground #f) (look-ref (element-look el) 'foreground #f))
    (error "the selection's ink is the text's"))
  (scene hl 200 30 (lambda (i) (headless-key! hl (if (even? i) 'left 'right) #:mods '(shift))) void
         (lambda () (let-values ([(a b) (text-view-selection el)]) (and (= a b) "the selection is gone")))))

;; a character typed at the ends of the first 1,000 of 2,000 lines
(define (carets-scene)
  (define n 1000)
  (define s (lines (* 2 n)))
  (define el (view-on s))
  (define hl (show el))
  (define keys 10)
  (define warm 2)
  (text-view-set-selection! el (make-selection (for/list ([i n]) (caret (+ (* i 60) 59)))))
  (headless-frame! hl)
  (scene hl keys warm (lambda (i) (commit! hl "x")) void
         (lambda () (and (not (= (length-of el) (+ (string-length s) (* n (+ keys warm)))))
                         (format "the text grew by ~a, not ~a" (- (length-of el) (string-length s)) (* n (+ keys warm)))))))

;; two presses in the middle of a paragraph of 2,000 Han characters
(define (han-scene)
  (define some "天地玄黄宇宙洪荒日月盈昃辰宿列张寒来暑往秋收冬藏")
  (define s (build-string 2000 (lambda (i) (string-ref some (modulo i (string-length some))))))
  (define el (view-on s))
  (define hl (show el))
  (select! hl el 0)
  (define at (text-view-position-rect el 60))
  (define box (element-absolute-bounds el))
  (define x (+ (rect-x box) (rect-x at) 2))
  (define y (+ (rect-y box) (rect-y at) (/ (rect-h at) 2)))
  (define (pointer! type clicks)
    (native-window-hear! hl (make-host-pointer (native-window-handle hl) type x y #:button 'left #:clicks clicks #:mods '())))
  (define selected 0)
  (scene hl 30 5
         (lambda (i)
           (pointer! 'pointer-move 1)
           (for ([clicks (in-list '(1 2))])
             (pointer! 'pointer-down clicks)
             (pointer! 'pointer-up clicks))
           (headless-frame! hl))
         (lambda (i)
           (let-values ([(a b) (text-view-selection el)]) (unless (= a b) (set! selected (add1 selected))))
           (select! hl el 0))
         (lambda () (and (not (= selected 35)) (format "~a double clicks of 35 selected a word" selected)))))

;; five steps of a composition and its commit, each as a host event: an event is a key
(define (composition-scene)
  (define s (twenty))
  (define el (view-on s))
  (define hl (show el))
  (select! hl el 599)
  (define steps (vector "n" "ni" "nih" "niha" "nihao"))
  (define (event! type text)
    (native-window-hear! hl (host-text (native-window-handle hl) type text (if (eq? type 'compose) (string-length text) 0) 0))
    (headless-frame! hl))
  (define rounds 20)
  (define warm 2)
  (scene hl (* 6 rounds) (* 6 warm)
         (lambda (i) (define k (modulo i 6)) (if (< k 5) (event! 'compose (vector-ref steps k)) (event! 'commit "你好")))
         void
         (lambda () (and (not (= (length-of el) (+ (string-length s) (* 2 (+ rounds warm)))))
                         (format "the text grew by ~a" (- (length-of el) (string-length s)))))))

;; name, what it is, and its scene, made when its turn comes
(define scenarios
  (list (list 'field-typing "field holding five characters, typing" (lambda () (field-scene 'typing)))
        (list 'field-arrow "field, arrow key, no edit" (lambda () (field-scene 'arrow)))
        (list 'view-typing "view, 20 lines, typing" (lambda () (view-scene (twenty) 'typing)))
        (list 'large-typing "view, 590,000 characters, typing" (lambda () (view-scene (big) 'typing)))
        (list 'wrapped-typing "view, 2,000 wrapped paragraphs, typing" (lambda () (view-scene (wrapped) 'typing)))
        (list 'large-arrow "view, 590,000 characters, arrow key, no edit" (lambda () (view-scene (big) 'arrow)))
        (list 'large-idle "view, 590,000 characters, frame with nothing changed" (lambda () (view-scene (big) 'idle)))
        (list 'long-line "one line that grows to 1,800 characters, typing" long-line-scene)
        (list 'selection-arrow "selection in another ink, Shift and an arrow key" selection-arrow-scene)
        (list 'carets-1000 "one key at 1,000 carets" carets-scene)
        (list 'han-double-click "double click in 2,000 Han characters" han-scene)
        (list 'composition "composition of five steps and a commit, each event" composition-scene)))
(define text-scenario-names (map first scenarios))
(define (scenario name)
  (or (assq name scenarios) (raise-user-error 'text-keys-bench "no scenario ~a; there are ~a" name (string-join (map symbol->string text-scenario-names) ", "))))

;; ---- measuring --------------------------------------------------------------------------------------

(define (allocated) (current-memory-use 'cumulative))
(define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))

(define (warm-up! s)
  (for ([i (scene-warm-up s)]) ((scene-key! s) i) ((scene-restore! s) i)))

;; -> a hash of 'ms (the median), 'alloc (KB, 1,000 bytes), 'paints and 'keys
(define (measure name)
  (define s ((third (scenario name))))
  (warm-up! s)
  (collect-garbage)
  (define bytes 0)
  (define paints 0)
  (define times
    (for/list ([i (in-range (scene-warm-up s) (+ (scene-warm-up s) (scene-keys s)))])
      (define runs (painter-runs))
      (define before (allocated))
      (define t0 (current-inexact-milliseconds))
      ((scene-key! s) i)
      (define ms (- (current-inexact-milliseconds) t0))
      (set! bytes (+ bytes (- (allocated) before)))
      (set! paints (+ paints (- (painter-runs) runs)))
      ((scene-restore! s) i)
      ms))
  (define wrong ((scene-check s)))
  (root-close! (headless-root (scene-hl s)))
  (when wrong (error wrong))
  (define (each v) (exact->inexact (/ v (scene-keys s))))
  (hasheq 'ms (median times) 'alloc (/ (each bytes) 1000) 'paints (each paints) 'keys (scene-keys s)))

(define (number v digits [width 10])
  (~a (~r v #:precision (list '= digits)) #:min-width width #:align 'right))

;; Measures the scenarios named, or all, and prints a line for each. -> a list of (name . figures); one that could not be driven has none
(define (measure-text [only #f])
  (printf "~a~a~a~a\n" (~a "text scenario" #:width 18) (~a "ms/key" #:width 10 #:align 'right)
          (~a "KB/key" #:width 10 #:align 'right) (~a "paints" #:width 8 #:align 'right))
  (for*/list ([name (in-list text-scenario-names)] #:when (or (not only) (memq name only)))
    (define figures
      (with-handlers ([exn:fail? (lambda (e) (printf "~anot measured: ~a\n" (~a name #:width 18) (exn-message e)) #f)])
        (define f (measure name))
        (printf "~a~a~a~a  ~a\n" (~a name #:width 18) (number (hash-ref f 'ms) 3) (number (hash-ref f 'alloc) 1)
                (number (hash-ref f 'paints) 2 8) (second (scenario name)))
        f))
    (flush-output)
    (cons name (or figures (hasheq)))))

;; ---- the saved figures ------------------------------------------------------------------------------

(define keys '(ms alloc paints keys))
(define (rounded v) (if (exact-integer? v) v (/ (round (* v 1000)) 1000.0)))

(define (save! results file)
  (call-with-output-file file #:exists 'truncate
    (lambda (out)
      (fprintf out ";; Written by racket rally-tools/text-keys-bench.rkt --save. KB are 1,000 bytes; the times are of the machine named here.\n")
      (pretty-write `((when ,(let ([d (seconds->date (current-seconds) #f)])
                               (format "~a-~a-~a" (date-year d) (~r (date-month d) #:min-width 2 #:pad-string "0") (~r (date-day d) #:min-width 2 #:pad-string "0"))))
                      (machine ,(~a (system-type 'os) " " (system-type 'arch)) ,(version))
                      (scenarios ,@(for/list ([r (in-list results)] #:unless (hash-empty? (cdr r)))
                                     (cons (car r) (for/list ([k (in-list keys)]) (cons k (rounded (hash-ref (cdr r) k))))))))
                    out))))

(define (compare results file)
  (define saved (call-with-input-file file read))
  (define old (cdr (assq 'scenarios saved)))
  (printf "\nas a ratio to ~a, of ~a on ~a\n" file (cadr (assq 'when saved)) (cadr (assq 'machine saved)))
  (printf "~a~a\n" (~a "text scenario" #:width 18) (string-append* (for/list ([h '("ms/key" "KB/key" "paints")]) (~a h #:width 10 #:align 'right))))
  (for ([r (in-list results)])
    (define was (assq (car r) old))
    (printf "~a~a\n" (~a (car r) #:width 18)
            (string-append* (for/list ([k '(ms alloc paints)])
                              (define a (hash-ref (cdr r) k #f))
                              (define b (and was (let ([p (assq k (cdr was))]) (and p (cdr p)))))
                              (if (and a b (not (zero? b))) (number (/ a b) 2) (~a "-" #:width 10 #:align 'right)))))))

;; ---- the profile ------------------------------------------------------------------------------------

;; Runs the scenario's keys, again and again from a new scene, for some seconds, under the sampler. Making the scenes is sampled too,
;; so the scenes that are quick to type through are slow to make in comparison only where the text is large.
(define (profile-one name)
  (define make (third (scenario name)))
  (define first-scene (make))
  (warm-up! first-scene)
  (define (run)
    (define end (+ (current-inexact-milliseconds) 5000))
    (let loop ([s first-scene])
      (for ([i (in-range (scene-warm-up s) (+ (scene-warm-up s) (scene-keys s)))])
        ((scene-key! s) i)
        ((scene-restore! s) i))
      (when (< (current-inexact-milliseconds) end)
        (define next (make))
        (warm-up! next)
        (loop next))))
  ;; the profiler is not among what Rally's package needs, so it is asked for only here
  (define (of what) (dynamic-require 'profile/structs what))
  (define (show p _order)
    (define nodes (filter (lambda (n) ((of 'node-id) n)) ((of 'profile-nodes) p)))
    (define total (max 1 ((of 'profile-total-time) p)))
    (printf "~a: ~a samples, ~a ms\n     own  with calls  function\n" name ((of 'profile-sample-number) p) total)
    (for ([n (in-list (sort nodes > #:key (of 'node-self)))] [_ 10])
      (define at ((of 'node-src) n))
      (printf "~a%~a%  ~a  ~a\n" (number (* 100 (/ ((of 'node-self) n) total)) 1 7) (number (* 100 (/ ((of 'node-total) n) total)) 1 10)
              ((of 'node-id) n)
              (if at (format "~a:~a" (let ([s (srcloc-source at)]) (if (path? s) (let-values ([(_b f _d) (split-path s)]) f) s)) (srcloc-line at)) ""))))
  ;; in a thread of its own: of all threads the profiler asks those that are made while it runs, and not the one that calls it
  ((dynamic-require 'profile 'profile-thunk) (lambda () (thread-wait (thread run))) #:delay 0.001 #:threads #t #:render show #:order 'self))

(module+ main
  (define save-to #f) (define against #f) (define profiled #f)
  (command-line #:program "text-keys-bench"
                #:once-each
                ["--save" file "write the figures, to compare with later" (set! save-to file)]
                ["--against" file "print each figure as a ratio to the saved one" (set! against file)]
                ["--profile" name "the functions that take the time in this scenario" (set! profiled (string->symbol name))])
  (cond
    [profiled (profile-one profiled)]
    [else
     (define results (measure-text))
     (when against (compare results against))
     (when save-to (save! results save-to))]))
