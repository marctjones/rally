#lang racket/base
;; What the person did to an element is there in the one made in its place (carry-state!, rally #151). Every public element
;; and control is tried, the next one too: the modules are asked which there are, and one without a sample here fails.
;;
;; A sample is used at random (clicks, drags, the wheel, keys), left alone, and made again as a reload makes it. The new
;; one has to look, and read to a screen reader, as the old one does, and still do so after both are used alike, which
;; finds state that did not show. What is not kept, and so is put away first: the focus, the hover, and what is open on top.
(require (only-in "../rally/private/elements/split-view.rkt" split-item) (only-in "../rally/private/elements/tab-strip.rkt" tab-item) rackunit "pixels.rkt" racket/class racket/list racket/match racket/runtime-path racket/string
         "../rally/private/tree/element-author.rkt" (only-in "../rally/private/tree/element.rkt" carry-state!) "../rally/private/tree/owner.rkt" "../rally/private/tree/signal.rkt" "../rally/private/tree/invoker.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/mechanisms/dock-layout.rkt" "../rally/private/description/describe.rkt"
         (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless) "../rally/private/entry/test-kit.rkt" "../rally/private/controls/record-form.rkt" "../rally/private/mechanisms/input.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/controls/text-area.rkt" "../rally/private/controls/tabs.rkt" "../rally/private/controls/simple.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/text-view.rkt")
(require (only-in "../rally/private/elements/tab-strip.rkt" tab-item) (only-in "../rally/private/mechanisms/diagram-source.rkt" diagram-source) (only-in "../rally/private/runtime/root/objects.rkt" shown-object) (only-in "../rally/private/base/geom.rkt" rect) (only-in "../rally/private/base/record.rkt" define-record text-value number-value))
(define-runtime-path here "../rally/private")
;; RALLY_LONG_TESTS=1: many random uses of each sample, about a minute; for a control that is new or has new state.
(define long? (and (getenv "RALLY_LONG_TESTS") #t))

;; ---- a sample of each -------------------------------------------------------------------------------

(define names (for/list ([i 40]) (format "Row ~a" i)))
(define (rows-of n) (for/list ([i n]) (text-field (format "field ~a" i))))
(define layout-1 (dock-layout (dock-tabs '(notes plan)) (dock-side 'start (dock-tabs '(files)))))
(define-record sample [name "Name" (text-value)] [count "Count" (number-value)])
(define entry-fields
  (list (form-field "Name" car (lambda (r v) (cons v (cdr r))) (text-entry))
        (form-field "Age" cadr (lambda (r v) (list* (car r) v (cddr r))) (number-entry #:min 0 #:max 90))
        (form-field "Old" cddr (lambda (r v) (list* (car r) (cadr r) v)) (check-entry))))
(define sources (hasheq 'grid (grid-source #:rows (lambda () 30) #:columns (lambda () 12) #:cell (lambda (r c) (format "~a.~a" r c)))))
;; A procedure that is given the constructor. An option that brings state of its own, which nothing here can find
;; out, needs a sample of its own: then it is a list of them.
(define notes (make-owner 'notes))
(define samples
  (hasheq 'row (lambda (f) (apply f (rows-of 2)))
          'column (lambda (f) (apply f (rows-of 3)))
          'stack (lambda (f) (apply f (rows-of 1)))
          'wrap-row (lambda (f) (apply f (rows-of 3)))
          'grid (lambda (f) (apply f #:columns (list 100 100) (for/list ([el (rows-of 2)] [i 2]) (set-property! el 'grid-column i) el)))
          'text (lambda (f) (f "a few words"))
          'image (lambda (f) (f 'folder))
          'canvas (lambda (f) (f void))
          'button (lambda (f) (f "OK"))
          'text-field (lambda (f) (f "some text that is a good deal longer than the field is wide, so it scrolls"))
          'text-view (lambda (f) (f (text-document (string-join names "\n"))))
          'text-area (lambda (f) (f "a note\nof several\nlines"))
          'scroll-area (lambda (f) (f (apply column (rows-of 12))))
          'split-pane (lambda (f) (f #:position 100 (text-field "a") (text-field "b")))
          'split-view (lambda (f) (f (split-item #:id 'a (text-field "a")) (split-item #:id 'b (text-field "b"))))
          'split-item (lambda (f) (f (text-field "a")))
          'popup (lambda (f) (f #:open? #f (text "a")))
          'dialog (lambda (f) (f #:open? #f #:title "a" (text-field "b")))
          'list-view (list (lambda (f) (f #:source (list-source names)))
                           (lambda (f) (f #:source (list-source names) #:selection 'many))
                           (lambda (f) (f #:source (list-source names) #:row (lambda (item selected?) (text-field item)))))
          'diagram (lambda (f) (f #:source (diagram-source (list (car names)) (lambda (n) (let ([rest (member n names)]) (if (pair? (cdr rest)) (list (cadr rest)) '()))))))
          'grid-view (lambda (f) (f #:source (hash-ref sources 'grid)))
          'signal-view (lambda (f) (f (signal "a") text-field))
          'keyed-view (lambda (f) (f (signal '("a" "b")) text-field #:key values))
          'dock (lambda (f) (f #:layout layout-1 #:pane (lambda (p) (text-field (symbol->string p)))))
          'tab-strip (lambda (f) (f #:tabs (list (tab-item 'a "One") (tab-item 'b "Two"))))
          'dock-tab (lambda (f) ((hash-ref constructors 'dock) #:layout layout-1 #:tab (lambda (p) (f (symbol->string p))) #:pane (lambda (p) (text "a"))))
          'reveal (lambda (f) (f #:open? #t (text-field "a")))
          'slider (lambda (f) (f #:value 20 #:min 0 #:max 100))
          'progress (lambda (f) (f #:value 0.5))
          'stepper (lambda (f) (f))
          'checkbox (lambda (f) (f "a"))
          'radio-group (lambda (f) (f '("a" "b" "c")))
          'choice (lambda (f) (f '("a" "b" "c") #:selected "b"))
          'combo-box (lambda (f) (f "" (list "one" "two" "three")))
          'number-field (lambda (f) (f 5 #:min 0 #:max 90))
          'icon-button (lambda (f) (f 'folder #:name "Open"))
          'tabs (lambda (f) (f (for/list ([n '("One" "Two")]) (tab n n (lambda () (text-field n)))) #:name "Pages"))
          'tree (lambda (f) (f '(1 2 3) (lambda (v) (if (< v 100) (for/list ([i 6]) (+ (* v 10) i)) '()))))
          'owned-view (lambda (f) (f notes (lambda () (column (text-field "a") (button "b")))))
          'icon (lambda (f) (f 'folder))
          'page-break (lambda (f) (f))
          'switch (lambda (f) (f "a"))
          'ring (lambda (f) (f))
          'hint-line (lambda (f) (f))
          'object-question (lambda (f) (f #:marks (list (shown-object 'ada "Ada" (rect 10 60 40 16)) (shown-object 'ben "Ben" (rect 80 90 40 16)))
                                          ((hash-ref constructors 'ring)) (text "Which one?")))
          'toolbar (lambda (f) (f (button "a") 'separator (checkbox "b")))
          'toolbar-panel (lambda (f) (f (button "a") (checkbox "b")))
          'data-grid (lambda (f) (f #:source (hash-ref sources 'grid) #:grow 1))
          'description-view (lambda (f) (f (column/data (field/data "a" #:label "A") (field/data #t #:kind 'check #:label "B") (field/data "x" #:kind 'choice #:choices '(("x" . "X") ("y" . "Y")) #:label "C"))))
          'record-table (lambda (f) (f sample-record (list (sample "a" 1) (sample "b" 2)) #:height 90))
          'record-form (lambda (f) (f entry-fields '("Ada" 5 . #f)))))

;; What these show comes in later, from a thread or a place: they have tests of their own, in rally-task-test.rkt and
;; rally-place-view-test.rkt.
(define in-time '(task-view place-view))

;; What a module exports by this name, or #f for a form: a constructor is exported as syntax, which checks its options (#346).
(define (exported-value path name) (with-handlers ([exn:fail:syntax? (lambda (e) #f)]) (dynamic-require path name)))
;; Every constructor that elements/, controls/ and the layouts provide: its name -> itself.
(define (samples-of name) (let ([s (hash-ref samples name)]) (if (list? s) s (list s))))
(define constructors
  (for*/hasheq ([file (in-list (cons (build-path here "mechanisms" "layout.rkt")
                                     (append* (for/list ([dir '("elements" "controls")]) (directory-list (build-path here dir) #:build? #t)))))]
                #:when (regexp-match? #rx"[.]rkt$" file)
                [name (in-list (let-values ([(vars stxs) (begin (dynamic-require file #f) (module->exports file))])
                                 (append* (for/list ([phase (append vars stxs)] #:when (eqv? (car phase) 0)) (map car (cdr phase))))))]
                [v (in-value (exported-value file name))]
                #:when (constructor? v))
    (values name v)))
(test-case "each has a sample"
  (check-equal? (sort (for/list ([name (in-hash-keys constructors)] #:unless (or (hash-ref samples name #f) (memq name in-time))) name) symbol<?) '()))

;; ---- using one ----------------------------------------------------------------------------------------

(define w 260) (define h 150)
(define (show el) (make-headless el #:width w #:height h #:theme (test-theme)))
(define keys '(up down left right home end page-up page-down enter tab backspace escape #\space #\7 #\x))
(define (one-of xs) (list-ref xs (random (length xs))))
;; Some of what a person does, as data, so that two can be used alike.
(define (some-acts n)
  (define (x) (random w)) (define (y) (random h))
  (for/list ([_ n])
    (case (random 6)
      [(0 1) (list 'click (x) (y) (one-of '(1 1 2)) (one-of '(() () (shift))))]
      [(2) (list 'drag (x) (y) (x) (y))]
      [(3) (list 'wheel (x) (y) (* 7.3 (- (random 9) 2)) (* 7.3 (- (random 9) 2)))]
      [else (list 'keys (one-of '(() () (shift))) (for/list ([_ (add1 (random 3))]) (one-of keys)))])))
(define (act! hl a)
  (define r (headless-root hl))
  (define (point! type x y #:clicks [n 1] #:mods [mods '()]) (root-pointer! r type x y #:clicks n #:mods mods) (headless-frame! hl))
  (case (car a)
    [(click) (for ([n (in-range 1 (add1 (fourth a)))])
               (for ([type '(pointer-move pointer-down pointer-up)]) (point! type (second a) (third a) #:clicks n #:mods (fifth a))))]
    [(drag) (point! 'pointer-move (second a) (third a))
            (point! 'pointer-down (second a) (third a))
            (point! 'pointer-move (fourth a) (fifth a))
            (point! 'pointer-up (fourth a) (fifth a))]
    [(wheel) (root-pointer! r 'wheel (second a) (third a) #:dx (fourth a) #:dy (fifth a)) (headless-frame! hl)]
    [(keys) (for ([k (third a)]) (headless-key! hl k #:mods (second a)) (headless-frame! hl))]))
;; Left alone: nothing open, no focus, the pointer elsewhere.
(define (leave! hl)
  (define r (headless-root hl))
  (for ([_ 5] #:unless (null? (root-overlays r))) (act! hl '(keys () (escape))))
  (root-focus! r #f)
  (root-pointer! r 'pointer-leave -1 -1)
  (for ([_ 3]) (headless-frame! hl)))
(define (seen hl)
  (headless-paint-all! hl)
  (define pixels (make-bytes (* 4 w h)))
  (get-argb-pixels (window-picture hl) 0 0 w h pixels)
  (list (semantics-snapshot hl) pixels))

;; -> #f, or what was done to it that was lost; and whether anything that was done shows
(define (lost make seed)
  (random-seed seed)
  (define old (show (make)))
  (define untouched (seen old))
  (define before (some-acts 5))
  (for ([a before]) (act! old a))
  (leave! old)
  (define changed? (not (equal? untouched (seen old))))
  (define el (make))
  (carry-state! (root-element (headless-root old)) el)
  (define new (show el))
  (leave! new)
  (define after (some-acts 3))
  (define (differ)
    (match-define (list words pixels) (seen old))
    (match-define (list new-words new-pixels) (seen new))
    (cond [(not (equal? words new-words)) (list words new-words)] [(equal? pixels new-pixels) #f] [else 'pixels]))
  (define first-loss (differ))
  (define later-loss
    (and (not first-loss)
         (begin (for* ([hl (list old new)]) (for ([a after]) (act! hl a)) (leave! hl)) (differ))))
  (values (cond [first-loss (list seed before first-loss)] [later-loss (list seed before 'then after later-loss)] [else #f])
          changed?))

;; Those that show nothing of what is done to them. A sample that does not belong here has to be one that can be used.
(define inert '(button canvas dialog dock-tab hint-line icon icon-button image popup progress ring stepper text))
(for ([name (in-list (sort (hash-keys constructors) symbol<?))]
      #:when (hash-ref samples name #f)
      [sample (in-list (samples-of name))])
  (define (make) (column #:align 'stretch (sample (hash-ref constructors name))))
  (test-case (format "~a keeps what was done to it" name)
    (parameterize ([current-invoker (lambda (thunk default _i) (thunk))])
      (define-values (loss changed?)
        (for/fold ([loss #f] [changed? #f]) ([seed (if long? 150 2)] #:unless (or loss (and changed? (>= seed 40))))
          (define-values (l c?) (lost make seed))
          (values l (or changed? c?))))
      (when loss (fail (format "~s" loss)))
      (when long? (check-equal? changed? (not (memq name inert)) "whether what is done to the sample shows")))))

;; A document that the code makes anew each time is equal to none: what was typed stays all the same, unless the code's text is another (rally #659).
(test-case "a text view whose code makes its document keeps what was typed, with its undo"
  (define (made s) (column (text-view (text-document s)) (text-area s)))
  (define old (show (made "one\n")))
  (for ([v (in-list (element-children (root-element (headless-root old))))])
    (root-focus! (headless-root old) v)
    (headless-key! old #\x))
  (define (texts hl) (for/list ([v (in-list (element-children (root-element (headless-root hl))))]) (editor-state-string (text-view-document v))))
  (define (again hl s) (define el (made s)) (carry-state! (root-element (headless-root hl)) el) (show el))
  (check-equal? (texts old) '("xone\n" "xone\n"))
  (define second (again old "one\n"))
  (check-equal? (texts second) '("xone\n" "xone\n"))
  (define third (again second "one\n"))
  (check-equal? (texts third) '("xone\n" "xone\n") "and after another reload")
  (define v (car (element-children (root-element (headless-root third)))))
  (root-focus! (headless-root third) v)
  (headless-key! third #\z #:mods (list (shortcut-mod)))
  (check-equal? (car (texts third)) "one\n")
  (check-equal? (texts (again old "two\n")) '("two\n" "two\n") "the code has another text now"))

;; The pointer passing over it and leaving changes nothing: no row, tab or button half stays lit. Not so in the question of a linked
;; name (#647): the last thing pointed at keeps the ring, since Return takes it.
(for ([name (in-list (sort (hash-keys constructors) symbol<?))]
      #:when (hash-ref samples name #f) #:unless (eq? name 'object-question)
      [sample (in-list (samples-of name))])
  (test-case (format "~a looks as before when the pointer has left" name)
    (define hl (show (column #:align 'stretch (sample (hash-ref constructors name)))))
    (define before (seen hl))
    (for* ([y (in-range 5 h (if long? 9 24))] [x (in-range 5 w (if long? 25 60))])
      (root-pointer! (headless-root hl) 'pointer-move x y)
      (headless-frame! hl)
      (root-pointer! (headless-root hl) 'pointer-leave -1 -1))
    (headless-frame! hl)
    (check-true (equal? before (seen hl)))))
