#lang racket/base
;; The test kit (layer 9; docs/DESIGN.md §10, rally #141): a test names what it acts on as a screen reader
;; does, by role and name, and acts on it as a person does, with the pointer and the keys. So a test does not
;; break when a button moves, and it fails when a person could not reach the button.
;;
;; A target is a headless host (host/headless.rkt) or a window of the headless window host (windows/window.rkt with
;; RALLY_HOST=headless). Both are the driver's windows, and nothing here asks which of the two it is. A handle is a node of a target's accessibility tree: an element, or a row or a cell that
;; has no element of its own. It keeps the node's id, so it is good for as long as the node is there, whatever
;; changes about it.
;;
;;   (find t #:role 'button #:name "OK")      the one handle that matches; none, or several, is an error that shows
;;                                            what there is. t: a target, or a handle, to look inside it
;;   (find-all t ...)                         every one, in tree order
;;   (handle-node h) (handle-element h)       what it is now
;;   (click! h) (press! h key) (type! h text) the pointer in the middle of what shows of it; a key, and text, with
;;                                            the focus on it. (press! t key) and (type! t text) go to what has the focus
;;   (act! h 'expand [arg])                   an action of the node, as assistive technology asks for it
;;   (semantics-snapshot t)                   the tree as a list to read and compare; (check-semantics-snapshot t list)
;;
;;   (drag! from to #:at '(1/2 1/2))         presses from, moves to `to` and lets go there; #:at: where in what shows of it
;;   (drop! to data)                          what is dragged in from another application is dropped on it; -> the action or #f
;;   (wait-until t ok? #:what "the answer" #:on evt)  frames, as things happen, until (ok?) holds; -> what it returned.
;;                                            It blocks on what can change the tree, and never polls. The timeout is a
;;                                            guard: running into it is an error
;;   test-theme                               a #:theme whose fonts and measures are the same on every system
;;
;; Each act runs the frames it asks for before it returns.
(require "../base/contract.rkt" racket/list racket/pretty racket/string rackunit
         "../base/geom.rkt" "../mechanisms/accessibility.rkt" "../runtime/accessibility-bridge.rkt" "../tree/keys.rkt" "../tree/element.rkt" (only-in "../base/accessibility-words.rkt" wanted-role/c state/c) "../runtime/root.rkt"
         "../tree/signal.rkt" "../tree/drag.rkt" "../drawing/theme.rkt" "../drawing/fonts.rkt" (only-in "../theme/default.rkt" rally-theme)
         (only-in "../host/native/driver.rkt" native-window? native-window-handle native-window-root native-window-backend native-host-step! native-host-queue!)
         (only-in "../host/native/backend.rkt" make-host-pointer host-key host-text)
         (only-in "../host/native/test-backend.rkt" test-backend-control))

(define target? native-window?)
(define place/c (or/c target? (lambda (v) (handle? v))))
(define name/c (or/c #f string? regexp?))
(define finder/c
  (->* (place/c) (#:role wanted-role/c #:name name/c #:value (or/c #f string? real? regexp?)
                  #:states (listof state/c) #:without (listof state/c))
       any))
(provide
 check-semantics-snapshot
 (contract-out
  [target? (-> any/c boolean?)]
  [handle? (-> any/c boolean?)]
  [find finder/c]
  [find-all finder/c]
  [handle-node (-> handle? accessibility-node?)]
  [handle-element (-> handle? element?)]
  [click! (->* (handle?) (#:button (or/c 'left 'right 'middle) #:clicks exact-positive-integer?
                          #:mods (listof (or/c 'shift 'control 'alt 'meta)))
               void?)]
  [press! (-> place/c shortcut/c void?)]
  [type! (-> place/c string? void?)]
  [act! (->* (handle? symbol?) (any/c) void?)]
  [drag! (->* (handle? handle?) (#:at (list/c (real-in 0 1) (real-in 0 1)) #:mods (listof symbol?) #:drop? any/c) void?)]
  [drop! (->* (handle? drag-data?) (#:at (list/c (real-in 0 1) (real-in 0 1)) #:actions (non-empty-listof drop-action/c)
                                    #:mods (listof symbol?))
              (or/c #f drop-action/c))]
  [wait-until (->* (target? (-> any/c)) (#:what string? #:timeout (>/c 0) #:on evt?) any/c)]
  [test-theme (-> theme?)]
  [semantics-snapshot (-> place/c list?)]))

;; said: the node as it was found, for the message when it is gone
(struct handle (target id said)
  #:property prop:custom-write
  (lambda (h port mode) (fprintf port "#<handle: ~a>" (describe (handle-said h)))))

(define (target-of p) (if (handle? p) (handle-target p) p))
(define (root-of t) (native-window-root t))
;; The root as a person would see it: what the test itself changed is laid out first, and a new window drawn.
(define (root-now t)
  (when (root-needs-frame? (root-of t)) (settle! t))
  (root-of t))
(define (tree-of p) (if (handle? p) (handle-node p) (window-node (root-now p))))
(define (tops r) (cons (root-element r) (root-overlays r)))

;; ---- finding ----------------------------------------------------------------------------------------

(define (find-all p #:role [role #f] #:name [name #f] #:value [value #f] #:states [states '()] #:without [without '()])
  (define (same? wanted v)
    (cond [(not wanted) #t]
          [(regexp? wanted) (and (string? v) (regexp-match? wanted v))]
          [else (equal? wanted v)]))
  (define t (target-of p))
  (for/list ([n (in-list (let ([top (tree-of p)]) (if (handle? p) (nodes-under top) (cons top (nodes-under top)))))]
             #:when (and (or (not role) (eq? role (accessibility-node-role n)))
                         (same? name (accessibility-node-name n))
                         (same? value (accessibility-node-value n))
                         (for/and ([s (in-list states)]) (memq s (accessibility-node-states n)))
                         (not (for/or ([s (in-list without)]) (memq s (accessibility-node-states n))))))
    (handle t (accessibility-node-id n) n)))

(define (find p #:role [role #f] #:name [name #f] #:value [value #f] #:states [states '()] #:without [without '()])
  (define found (find-all p #:role role #:name name #:value value #:states states #:without without))
  (cond
    [(null? found)
     (raise-arguments-error 'find "nothing matches"
                            "wanted" (unquoted-printing-string (wanted-text role name value states without))
                            "there is" (unquoted-printing-string (tree-text p)))]
    [(pair? (cdr found))
     (raise-arguments-error 'find "several match; say more, or use find-all"
                            "wanted" (unquoted-printing-string (wanted-text role name value states without))
                            "found" (unquoted-printing-string (string-join (map (lambda (h) (describe (handle-said h))) found) ", ")))]
    [else (car found)]))

;; What is under n, without n itself, in tree order.
(define (nodes-under n)
  (append-map (lambda (k) (cons k (nodes-under k))) (filter-not accessibility-node-out-of-view? (accessibility-node-children n))))

(define (wanted-text role name value states without)
  (string-join (for/list ([label (in-list '("#:role" "#:name" "#:value" "#:states" "#:without"))]
                          [v (in-list (list role name value states without))] #:unless (member v '(#f ())))
                 (format "~a ~s" label v))))
(define (describe n)
  (string-append (symbol->string (accessibility-node-role n))
                 (if (accessibility-node-name n) (format " ~s" (accessibility-node-name n)) "")))
(define (tree-text p) (string-trim (pretty-format (semantics-snapshot p))))

(define (handle-node h)
  (define id (handle-id h))
  (define top (window-node (root-now (handle-target h))))
  (or (for/first ([n (in-list (cons top (nodes-under top)))] #:when (eqv? (accessibility-node-id n) id)) n)
      (gone h)))
(define (handle-element h)
  (or (for/or ([top (in-list (tops (root-now (handle-target h))))]) (accessibility-element top (handle-id h)))
      (gone h)))
(define (gone h)
  (raise-arguments-error 'handle "it is no longer there" "handle" h))

;; ---- acting -----------------------------------------------------------------------------------------

;; Frames until no more are asked for: what an act changed, and what that change made another thing ask. Something
;; that moves asks for ever, so there is an end to it.
(define most-frames 10)
(define (settle! t)
  (define r (root-of t))
  (for ([i (in-range most-frames)] #:break (and (>= i 2) (not (root-needs-frame? r))))
    (native-host-step! (native-window-backend t) #:timeout 0)))

;; An event as the window system sends it, after those that wait already.
(define (post! t e) ((test-backend-control (native-window-backend t)) 'post! e))
(define (pointer! t type x y button clicks mods)
  (post! t (make-host-pointer (native-window-handle t) type x y #:button button #:clicks clicks #:mods mods))
  (settle! t))

(define (click! h #:button [button 'left] #:clicks [clicks 1] #:mods [mods '()])
  (define t (handle-target h))
  (define-values (x y) (point-of h))
  (pointer! t 'pointer-move x y 'left 1 mods)
  (for ([i (in-range 1 (add1 clicks))])
    (pointer! t 'pointer-down x y button i mods)
    (pointer! t 'pointer-up x y button i mods)))

;; The middle of what shows of h, where a press must reach it: an error says why a person could not.
(define (point-of h [part '(1/2 1/2)])
  (define r (root-now (handle-target h)))
  (define el (handle-element h))
  (define at (element-absolute-bounds el))
  ;; a row shows inside its element, and an element inside those around it
  (define seen
    (for/fold ([b (accessibility-node-bounds (handle-node h))])
              ([c (in-list (list (rect 0 0 (root-width r) (root-height r)) (element-clip-bounds el)
                                 (rect-translate (element-clip-rect el) (rect-x at) (rect-y at))))])
      (rect-intersect b c)))
  (when (rect-empty? seen)
    (raise-arguments-error 'click! "it is out of view; scroll to it first" "handle" h
                           "bounds" (accessibility-node-bounds (handle-node h))))
  (define x (+ (rect-x seen) (* (rect-w seen) (car part))))
  (define y (+ (rect-y seen) (* (rect-h seen) (cadr part))))
  (define hit (root-hit r x y))
  ;; what is in it, or what holds it: a press on a label in a row is the row's
  (unless (and hit (or (eq? hit el) (memq hit (element-ancestors el)) (memq el (element-ancestors hit))))
    (raise-arguments-error 'click! "something else is in front of it" "handle" h "in front" (or hit 'nothing)))
  (values x y))

(define (drag! from to #:at [at '(1/2 1/2)] #:mods [mods '()] #:drop? [drop? #t])
  (define t (handle-target from))
  (define-values (x0 y0) (point-of from))
  (define-values (x y) (point-of to at))
  (pointer! t 'pointer-move x0 y0 'left 1 mods)
  (pointer! t 'pointer-down x0 y0 'left 1 mods)
  (pointer! t 'pointer-move (+ x0 8) y0 'left 1 mods)
  (pointer! t 'pointer-move x y 'left 1 mods)
  (when drop? (pointer! t 'pointer-up x y 'left 1 mods)))
(define (drop! to data #:at [at '(1/2 1/2)] #:actions [actions '(move copy)] #:mods [mods '()])
  (define t (handle-target to))
  (define-values (x y) (point-of to at))
  (root-drag-over! (root-of t) x y data #:actions actions #:mods mods)
  (settle! t)
  (begin0 (root-drop! (root-of t) x y data #:actions actions #:mods mods)
          (settle! t)))

;; The focus goes to h's element, unless it has it or holds what does.
(define (focus! who h)
  (define r (root-now (handle-target h)))
  (define el (handle-element h))
  (define now (root-focused r))
  (unless (and now (or (eq? now el) (memq el (element-ancestors now))))
    (unless (element-focusable? el) (raise-arguments-error who "it does not take the focus" "handle" h))
    (root-focus! r el)
    (settle! (handle-target h))))

(define (press! p key)
  (when (handle? p) (focus! 'press! p))
  (for ([k (in-list (shortcut-keys key))])      ; a sequence: one after the other
    (define chord (key-chord k))
    (key! (target-of p) (if (pair? chord) (last chord) chord) (if (pair? chord) (drop-right chord 1) '()))))
(define (key! t key mods)
  (for ([type (in-list '(key-down key-up))])
    (post! t (host-key (native-window-handle t) type key mods #f)))
  (settle! t))

;; Text arrives as a host sends it: committed by the input method where an element shows a caret, else as keys.
(define (type! p text)
  (when (handle? p) (focus! 'type! p))
  (define t (target-of p))
  (for ([c (in-string text)])
    (cond
      [(memv c '(#\newline #\return)) (key! t 'enter '())]
      [(eqv? c #\tab) (key! t 'tab '())]
      [(not (root-caret-rect (root-of t))) (key! t c '())]
      [else (post! t (host-text (native-window-handle t) 'commit (string c) 0 0)) (settle! t)])))

(define (act! h action [arg #f])
  (define n (handle-node h))
  (define actions (accessibility-node-actions n))
  (unless (hash-has-key? actions action)
    (raise-arguments-error 'act! "it has no such action" "handle" h "action" action
                           "its actions" (accessibility-node-action-names n)))
  (define f (hash-ref actions action))
  (if f (f arg) (root-focus! (root-of (handle-target h)) (handle-element h)))
  (settle! (handle-target h)))


;; ---- waiting ----------------------------------------------------------------------------------------

(define (wait-until t ok? #:what [what "what the test waits for"] #:timeout [timeout 10] #:on [on never-evt])
  (define end (+ (current-inexact-milliseconds) (* 1000 timeout)))
  (define b (native-window-backend t))
  (define (sleep-until-something! seconds)
    (define due (root-next-deadline (root-of t)))
    (define until-due (if due (max 0 (/ (- due (current-inexact-milliseconds)) 1000)) seconds))
    ;; the host's loop waits on its own events; the test's is told to it as work
    (define ear (thread (lambda () (sync on) (native-host-queue! b void))))
    (native-host-step! b #:timeout (min seconds until-due))
    (kill-thread ear)
    (root-tick! (root-of t) (current-inexact-milliseconds)))   ; the loop does not tell the time to a headless host's root
  (let loop ()
    (settle! t)
    (define left (/ (- end (current-inexact-milliseconds)) 1000))
    (cond
      [(ok?) => values]
      [(positive? left) (sleep-until-something! left) (loop)]
      [else (raise-arguments-error 'wait-until "it did not come" "waited for" (unquoted-printing-string what)
                                   "seconds" timeout "there is" (unquoted-printing-string (tree-text t)))])))

;; ---- the same on every system -----------------------------------------------------------------------

(define the-test-theme #f)
(define (test-theme)
  (unless the-test-theme
    (unless (ensure-inter!) (error 'test-theme "the bundled font, Inter, cannot be used on this system"))
    (set! the-test-theme (rally-theme #:os 'linux #:font-face "Inter" #:reduced-motion? #t)))
  the-test-theme)

;; ---- snapshots --------------------------------------------------------------------------------------

;; (role name #:value v #:states (s ...) child ...), without what a node does not have.
(define (semantics-snapshot p)
  (let loop ([n (tree-of p)])
    (define v (accessibility-node-value n))
    (define states (accessibility-node-states n))
    `(,(accessibility-node-role n)
      ,@(let ([name (accessibility-node-name n)]) (if name (list name) '()))
      ,@(if v (list '#:value v) '())
      ,@(if (null? states) '() (list '#:states states))
      ,@(map loop (accessibility-node-children n)))))

(define-check (check-semantics-snapshot place expected)
  (define actual (semantics-snapshot place))
  (unless (equal? actual expected)
    (with-check-info* (list (make-check-actual actual) (make-check-expected expected)) fail-check)))
