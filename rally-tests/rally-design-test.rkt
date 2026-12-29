#lang racket/base
;; What a designer of windows calls (rally #657): the list of controls, a design that is not worked, and the way from a control to its code.
(require "temp.rkt" rackunit racket/file racket/list racket/runtime-path racket/string
         "../rally/main.rkt" "../rally/design.rkt" "../rally/dev.rkt" "../rally/element.rkt" "../rally/records.rkt" "../rally/test.rkt" (only-in "../rally/transfer.rkt" drag drag-data)
         )
(define-runtime-path rally "../rally")
(define (rally-file name) (simplify-path (build-path rally name)))
(define-namespace-anchor anchor)
(define here (namespace-anchor->empty-namespace anchor))
(define (module-file m) (rally-file (if (eq? m 'rally) "main.rkt" (string-append (substring (symbol->string m) 6) ".rkt"))))

;; ---- the list ---------------------------------------------------------------------------------------

;; Public constructors that a designer does not place, and why
(define left-out
  '((dialog popup "opens over the window")
    (keyed-view signal-view task-view "made from a signal by a procedure: code")
    (image "a picture is read or drawn first: code")
    (stack "a column or a row")
    (dock dock-tab "a window's frame, whose layout a person changes")
    (record-form "made from a declaration")
    (hint-line owned-view design-view description-view place-view "for a program, and no control")))

(test-case "every public constructor is in the list, or left out for a reason"
  (define listed (map control-name (controls)))
  (define out (filter symbol? (append* left-out)))
  (define public
    (remove-duplicates
     (for*/list ([m (in-list '(rally rally/grid rally/diagram rally/dock rally/editor rally/forms rally/objects rally/owners rally/design rally/description))]
                 [names (in-value (let-values ([(vars macros) (begin (dynamic-require (module-file m) (void)) (module->exports (module-file m)))]) (append vars macros)))]
                 [phase (in-list names)] #:when (eqv? (car phase) 0) [n (in-list (map car (cdr phase)))]
                 #:when (constructor? (with-handlers ([exn:fail? (lambda (e) #f)]) (dynamic-require (module-file m) n))))
       n)))
  (check-equal? (sort (remove* (append listed out) public) symbol<?) '())
  (check-equal? (remove* public (append listed out)) '() "nothing that is no longer there")
  (check-equal? (check-duplicates listed) #f))

(test-case "every sample makes the control, which can be shown, and is known again"
  (define ns (make-base-namespace))
  (for ([m (in-list '(rally rally/grid rally/editor rally/diagram))]) (dynamic-require (module-file m) (void)) (namespace-attach-module here (module-file m) ns))
  (parameterize ([current-namespace ns]) (for ([m (in-list '(rally rally/grid rally/editor rally/diagram))]) (namespace-require (list 'file (path->string (module-file m))))))
  (for ([c (in-list (controls))])
    (define code (read (open-input-string (control-sample c))))
    (define el (eval code ns))
    (check-eq? (control-of el) c (format "~a" (control-name c)))
    (check-eq? (car code) (control-name c))
    (check-not-exn (lambda () (headless-frame! (make-headless el #:width 300 #:height 200 #:theme light-theme))) (format "~a" (control-name c)))))

(test-case "a control's properties and events"
  (define b (control-of 'button))
  (define (named c n) (findf (lambda (p) (eq? (control-property-name p) n)) (control-properties c)))
  (check-equal? (map control-property-name (filter (lambda (p) (eq? (control-property-group p) 'event)) (control-properties b))) '(action on-change))
  (check-equal? (control-property-group (named b 'width)) 'common)
  (check-equal? (control-property-group (named b 'background)) 'look)
  (check-equal? (control-property-group (named b 'toggle?)) 'own)
  (check-equal? (control-property-default (named b 'enabled?)) #t)
  (check-true (control-property-accepts? (named b 'enabled?) #f))
  (check-false (control-property-accepts? (named b 'enabled?) 3))
  (check-equal? (control-property-takes (named b 'direction)) '(or/c 'ltr 'rtl))
  (check-pred value-kind? (control-property-kind (named b 'direction)))
  (check-false (control-property-kind (named b 'action)))
  ;; what a kind gives is right for its property
  (for* ([c (in-list (controls))] [p (in-list (control-properties c))] #:when (control-property-kind p))
    (define d (control-property-default p))
    (check-true (control-property-accepts? p d) (format "~a ~a" (control-name c) (control-property-name p)))))

;; ---- a design from a file ---------------------------------------------------------------------------

(define dir (make-temporary-directory "rally-design-~a"))
(define file (build-path dir "window.rkt"))
(define (write! . lines)
  (display-lines-to-file
   (list* "#lang racket/base" (format "(require (file ~s))" (path->string (rally-file "main.rkt"))) "(provide view)" lines) file #:exists 'truncate))
(define (text-of part)
  (define from (sub1 (srcloc-position part)))
  (substring (file->string file) from (+ from (srcloc-span part))))
(define pressed 0)
(define (press-count) pressed)

(write! "(define (view)"
        "  (column #:gap 10 #:padding 10 #:align 'start"
        "    (text \"Name\")   ; stays"
        "    (row #:gap 10 (button \"OK\" #:action (lambda () (error \"worked\"))) (checkbox \"Yes\"))"
        "    (text-field #:name \"Field\" #:width 100)))")
(live-require file)
(define chosen (signal #f))
(define heard '())
(define (hear! . what) (set! heard (cons what heard)))
(define view (parameterize ([current-live-redefinition? #t]) (reloadable 'design ((dynamic-require file 'view)))))
(define design (design-view view #:name "Design" #:grow 1 #:selected chosen
                            #:on-select (lambda (p) (signal-set! chosen p) (hear! 'select (and p (text-of p))))
                            #:on-open (lambda (p) (hear! 'open (text-of p)))
                            #:takes? (lambda (v) (or (symbol? v) (design-part? v)))
                            #:on-drop (lambda (v at) (hear! 'drop v (and (design-place-in at) (text-of (design-place-in at))) (and (design-place-before at) (text-of (design-place-before at)))))))
(define palette (text "Palette" #:drag (lambda (x y) (drag (drag-data #:value 'field)))))
(define wrong (text "Other" #:drag (lambda (x y) (drag (drag-data #:value "other")))))
(define hl (make-headless (column palette wrong design) #:width 400 #:height 300 #:theme light-theme))
(headless-frame! hl)
(define (the ? [in design]) (findf ? (element-descendants in)))
(define (middle el) (define b (element-absolute-bounds el)) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))
(define (click-on el #:clicks [n 1]) (define-values (x y) (middle el)) (for ([i n]) (root-pointer! (headless-root hl) 'pointer-down x y #:button 'left #:clicks (add1 i)) (root-pointer! (headless-root hl) 'pointer-up x y #:button 'left #:clicks (add1 i))) (headless-frame! hl))
(define (drag-to from x y)
  (define-values (x0 y0) (middle from))
  (headless-down! hl x0 y0) (headless-move! hl (+ x0 8) y0) (headless-move! hl x y) (headless-frame! hl) (headless-up! hl x y) (headless-frame! hl))
(define (last-heard) (car heard))

(test-case "a click chooses and does not work the control; the part is the whole call"
  (click-on (the button?))
  (check-equal? (last-heard) '(select "(button \"OK\" #:action (lambda () (error \"worked\")))"))
  (click-on (the text-field?))
  (check-equal? (last-heard) '(select "(text-field #:name \"Field\" #:width 100)"))
  (check-false (memq (the text-field?) (list (root-focused (headless-root hl)))) "it does not get the focus"))

(test-case "a double click opens, and so does Return"
  (click-on (the button?) #:clicks 2)
  (check-equal? (first (last-heard)) 'open)
  (set! heard '())
  (headless-key! hl 'enter)
  (check-equal? (map first heard) '(open)))

(test-case "the keys go from part to part, and out and in"
  (click-on (the button?))
  (headless-key! hl 'left) (check-regexp-match #rx"^[(]row" (second (last-heard)))
  (headless-key! hl 'left) (check-regexp-match #rx"^[(]column" (second (last-heard)))
  (headless-key! hl 'right) (check-equal? (second (last-heard)) "(text \"Name\")")
  (headless-key! hl 'end) (check-regexp-match #rx"^[(]text-field" (second (last-heard)))
  (check-equal? (length (focus-order (headless-root hl))) 1 "Tab stops once at the design, and not at what is in it"))

(test-case "a drop says into which part, and before which"
  (define ok (element-absolute-bounds (the button?)))
  (drag-to palette (+ (rect-x ok) 2) (+ (rect-y ok) 5))
  (check-equal? (first (last-heard)) 'drop)
  (check-equal? (second (last-heard)) 'field)
  (check-regexp-match #rx"^[(]row" (third (last-heard)))
  (check-regexp-match #rx"^[(]button" (fourth (last-heard)))
  (define field (element-absolute-bounds (the text-field?)))
  (drag-to palette (+ (rect-x field) 5) (- (rect-bottom field) 2))
  (check-regexp-match #rx"^[(]column" (third (last-heard)))
  (check-false (fourth (last-heard)))
  (set! heard '())
  (drag-to wrong (+ (rect-x field) 5) (- (rect-bottom field) 2))
  (check-equal? heard '() "what the program does not take"))

(test-case "a part is moved, but not into itself nor to where it is"
  (define label (element-absolute-bounds (the (lambda (e) (and (text? e) (equal? (property e 'text) "Name"))))))
  (drag-to (the text-field?) (+ (rect-x label) 2) (+ (rect-y label) 2))
  (check-pred design-part? (second (last-heard)))
  (check-equal? (fourth (last-heard)) "(text \"Name\")")
  (set! heard '())
  (define field (element-absolute-bounds (the text-field?)))
  (drag-to (the text-field?) (+ (rect-x field) 90) (- (rect-bottom field) 2))
  (check-equal? (filter (lambda (h) (eq? (car h) 'drop)) heard) '()))

(test-case "a screen reader gets the parts as a tree, and what is chosen"
  (click-on (the text-field?))
  (define nodes (let all ([n (accessibility-root design)]) (cons n (append-map all (accessibility-node-children n)))))
  (define items (filter (lambda (n) (eq? (accessibility-node-role n) 'tree-item)) nodes))
  (check-equal? (length items) 6)
  (check-equal? (filter (lambda (n) (eq? (accessibility-node-role n) 'button)) nodes) '())
  (check-equal? (for/list ([n items] #:when (memq 'selected (accessibility-node-states n))) (accessibility-node-name n)) '("text-field “Field”")))

(test-case "the file changed by hand shows, with its places"
  (write! "(define (view)" "  (column #:padding 4 (switch \"On\")))")
  (check-equal? (reloaded-problems (rally-reload!)) '())
  (headless-frame! hl)
  (click-on (the switch?))
  (check-equal? (last-heard) '(select "(switch \"On\")")))

(test-case "an empty design takes the first control, and parts can be the program's own"
  (define got #f)
  (define empty (design-view (column) #:grow 1 #:on-drop (lambda (v at) (set! got at))))
  (define from (text "P" #:drag (lambda (x y) (drag (drag-data #:value 1)))))
  (define h (make-headless (column from empty) #:width 200 #:height 200 #:theme light-theme))
  (headless-frame! h)
  (headless-down! h 3 3) (headless-move! h 12 3) (headless-move! h 50 100) (headless-up! h 50 100)
  (check-equal? got (design-place #f #f))
  (define own #f)
  (define keyed (design-view (column (button "A" #:key 'a)) #:part-of element-key #:on-select (lambda (p) (set! own p))))
  (define h2 (make-headless keyed #:width 200 #:height 200 #:theme light-theme))
  (headless-frame! h2) (headless-click! h2 10 10)
  (check-equal? own 'a))
(delete-directory/files dir)
