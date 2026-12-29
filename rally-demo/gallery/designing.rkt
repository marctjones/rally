#lang racket/base
;; The gallery's page of designing a window (rally #657, a trial): a small designer on rally/design. A control is dragged from the list into the
;; design, a double click on it goes to its code, and the design runs. What is kept is the program's text and nothing else, so what is
;; written there by hand shows in the design too.
(require racket/contract/base racket/file racket/list racket/runtime-path racket/string
         "page.rkt" "../../rally/element.rkt" "../../rally/main.rkt" "../../rally/dev.rkt" "../../rally/design.rkt" "../../rally/editor.rkt" "../../rally/draw.rkt"
         (only-in "../../rally/transfer.rkt" drag drag-data) (only-in "../../rally/test.rkt" headless-down! headless-frame! headless-move! headless-root headless-up! root-pointer!))
(provide (contract-out [design-pages (listof page?)]))

(define-runtime-path rally.rkt "../../rally/main.rkt")
(define program #<<END
(define (window)
  (define said (signal "Nothing yet"))
  (column #:gap 8 #:align 'start
    (text said)))
END
  )
;; What the module has before the text shown, on its first line, so that lines have the numbers they have on the page
(define before (format "#lang racket/base (require (file ~s)) (provide window) " (path->string (simplify-path rally.rkt))))
(define offered '(text text-field button checkbox choice slider row column))

;; ---- changing the text ------------------------------------------------------------------------------

;; A part's first and last place in the text shown
(define (part-from p) (- (srcloc-position p) 1 (string-length before)))
(define (part-to p) (+ (part-from p) (srcloc-span p)))
(define (put s at new) (string-append (substring s 0 at) new (substring s at)))
(define (new-line column) (string-append "\n" (make-string column #\space)))
;; code at a place of the design: on a line before the part that comes next, or on one at the end
(define (insert s code place)
  (define next (design-place-before place))
  (define in (design-place-in place))
  (cond [next (put s (part-from next) (string-append code (new-line (srcloc-column next))))]
        [in (put s (sub1 (part-to in)) (string-append (new-line (+ (srcloc-column in) 2)) code))]
        [else s]))
;; without a part, and without the line it leaves empty
(define (without s p)
  (define from (let back ([i (part-from p)]) (if (and (positive? i) (char-whitespace? (string-ref s (sub1 i)))) (back (sub1 i)) i)))
  (string-append (substring s 0 from) (substring s (part-to p))))
(define (move s p place)
  (define code (substring s (part-from p) (part-to p)))
  (define mark (string (integer->char #xE000)))      ; stands where it goes while it is taken out
  (define marked (insert s mark place))
  (define at (part-from (or (design-place-before place) (design-place-in place))))
  (define later? (if (design-place-before place) (<= at (part-from p)) (<= (part-to (design-place-in place)) (part-from p))))
  (define moved (if later? (struct-copy srcloc p [position (+ (srcloc-position p) (- (string-length marked) (string-length s)))]) p))
  (string-replace (without marked moved) mark code))

;; ---- the page ---------------------------------------------------------------------------------------

(define (design-page-view)
  (define dir (make-temporary-directory "rally-design-~a"))
  (define file (build-path dir "window.rkt"))
  (define document (signal (text-document program)))
  (define chosen (signal #f))
  (define running? (signal #f))
  (define heard (signal "Drag a control into the design. Double-click one for its code."))
  (define (text-now) (editor-state-string (signal-peek document)))
  (define (write!) (display-to-file (string-append before (text-now)) file #:exists 'truncate))
  (write!)
  (live-require file)
  (define (window) (parameterize ([current-live-redefinition? #t]) (reloadable 'window ((dynamic-require file 'window)))))

  (define (show! said)
    (signal-set! chosen #f)         ; the places of the parts are others now
    (write!)
    (define r (parameterize ([current-invoker (lambda (thunk default _i) (with-handlers ([exn:fail? (lambda (e) default)]) (thunk)))]) (rally-reload!)))
    (define problems (reloaded-problems r))
    (signal-set! heard (if (null? problems) said (string-append "The design stays as it was. " (first (string-split (exn-message (first problems)) "\n"))))))
  (define (change! new said) (signal-set! document (text-document new)) (show! said))

  (define (drop! v place)
    (if (design-part? v)
        (change! (move (text-now) (design-part-part v) place) "Moved.")
        (change! (insert (text-now) (control-sample (control-of v)) place) (format "Added a ~a." v))))
  (define (remove!) (define p (signal-peek chosen)) (when p (change! (without (text-now) p) "Taken out.")))
  ;; A button without an action gets one, and the caret is where its line is written
  (define (open! p)
    (define s (text-now))
    (define call (substring s (part-from p) (part-to p)))
    (define at
      (cond [(and (regexp-match? #rx"^[(]button " call) (not (regexp-match? #rx"#:action" call)))
             (define end (sub1 (part-to p)))
             (signal-set! document (text-document (put s end " #:action (lambda () )")))
             (+ end (string-length " #:action (lambda () "))]
            [else (part-from p)]))
    (define r (element-root-of code))
    (when r (root-focus! r code))
    (text-view-select! code at at)
    (signal-set! heard "Write what it does, then press Show."))

  (define code
    (text-view document #:key 'code #:name "Program" #:grow 1 #:font (text-style-font (theme-font light-theme) (text-style #:family 'code))
               #:on-change (lambda (new _) (signal-set! document new))))
  (define palette
    (column #:gap 4 #:width 110
      (text "Controls" #:style-class 'subtitle)
      (for/list ([name (in-list offered)])
        (row #:key name #:padding 6 #:drag (lambda (x y) (drag (drag-data #:value name) #:actions '(copy))) #:cursor 'grab
             (text (symbol->string name))))))
  (define (design)
    (design-view (window) #:key 'design #:name "Design" #:grow 1 #:selected chosen #:keys (hash 'delete remove! 'backspace remove!)
                 #:on-select (lambda (p) (signal-set! chosen p))
                 #:on-open open! #:takes? (lambda (v) (or (design-part? v) (and (symbol? v) (control-of v) #t))) #:on-drop drop!))
  (define about
    (signal-map (lambda (p)
                  (cond [p (define c (control-of (string->symbol (cadr (regexp-match #px"^\\(([^\\s()]+)" (substring (text-now) (part-from p) (part-to p)))))))
                           (define its (if c (control-properties c) '()))
                           (define (names group) (string-join (for/list ([q (in-list its)] #:when (eq? (control-property-group q) group)) (symbol->string (control-property-name q))) ", "))
                           (if c (format "~a, line ~a. Events: ~a. Its own: ~a." (control-name c) (srcloc-line p) (names 'event) (names 'own)) (format "Line ~a" (srcloc-line p)))]
                        [else "Nothing is chosen."]))
                chosen))
  (define all
    (column #:grow 1 #:gap 8
      (row #:grow 1 #:gap 16
           palette
           (column #:grow 1 #:gap 6
             (text (signal-map (lambda (on?) (if on? "The window, running" "The design")) running?) #:style-class 'subtitle)
             (signal-view running? (lambda (on?) (if on? (column #:key 'running #:grow 1 (window)) (design))) #:grow 1))
           (column #:grow 1 #:gap 6 (text "Its code" #:style-class 'subtitle) code))
      (text about #:key 'about #:wrap? #t #:style-class 'secondary)
      (row #:gap 8 #:align 'center
           (button "Show" #:key 'show #:style-class 'accent #:tooltip "Shows what the code says now" #:action (lambda () (show! "This is what the code says.")))
           (button "Run" #:key 'run #:toggle? #t #:checked? running? #:on-change (lambda (on?) (signal-set! chosen #f) (signal-set! running? on?)))
           (button "Start again" #:key 'again #:action (lambda () (change! program "As it was at first.")))
           (text heard #:key 'heard #:live 'polite #:grow 1))))
  (while-attached! all (lambda () (lambda () (delete-directory/files dir #:must-exist? #f)))))

(define (drag-to! hl from to-x to-y)
  (define-values (x y) (middle from))
  (headless-down! hl x y) (headless-move! hl (+ x 8) y) (headless-move! hl to-x to-y) (headless-up! hl to-x to-y) (headless-frame! hl))
;; into the design, at its lower end
(define (drop-in! hl el name)
  (define b (element-absolute-bounds (part el 'design)))
  (drag-to! hl (part el name) (+ (rect-x b) 20) (- (rect-bottom b) 4)))
(define (double! hl el)
  (define-values (x y) (middle el))
  (for ([n '(1 2)]) (for ([type '(pointer-down pointer-up)]) (root-pointer! (headless-root hl) type x y #:button 'left #:clicks n)))
  (headless-frame! hl))
(define (inside el key ?) (findf ? (element-descendants (part el key))))
(define (code-of el) (editor-state-string (text-view-document (part el 'code))))

(define designing
  (page 'design "Design a window" #:icon 'edit #:about "A trial: drag controls into a window, double-click one for its code, and run it."
        #:view design-page-view
        #:checks
        (list
         (check "a field and a button are dragged in, the button gets one line, and the window runs"
                (lambda (hl el)
                  (drop-in! hl el 'text-field) (drop-in! hl el 'button)
                  (expect "the code" (regexp-match? #rx"\\(text-field #:name \"Field\" #:width 200\\)\n    \\(button \"Button\"\\)" (code-of el)) #t)
                  (double! hl (inside el 'design button?))
                  (type! hl "(signal-set! said \"Hello\")")
                  (click! hl (part el 'show)) (click! hl (part el 'run))
                  (click! hl (inside el 'running button?))
                  (expect "it works" (property (inside el 'running text?) 'text) "Hello")))
         (check "in the design a button is chosen and does nothing, and Delete takes it out"
                (lambda (hl el)
                  (drop-in! hl el 'checkbox)
                  (click! hl (inside el 'design checkbox?))
                  (expect "chosen" (regexp-match? #rx"^checkbox, line 5" (said el 'about)) #t)
                  (press! (headless-root hl) 'delete) (headless-frame! hl)
                  (expect "gone" (code-of el) program)))
         (check "a control is moved before another"
                (lambda (hl el)
                  (drop-in! hl el 'button)
                  (define b (element-absolute-bounds (inside el 'design text?)))
                  (drag-to! hl (inside el 'design button?) (+ (rect-x b) 4) (+ (rect-y b) 2))
                  (expect "the code" (regexp-match? #rx"\\(button \"Button\"\\)\n    \\(text said\\)\\)\\)$" (code-of el)) #t)))
         (check "what is written by hand shows, and what is wrong is said"
                (lambda (hl el)
                  (define at (caar (regexp-match-positions #rx"\\(text said\\)" (code-of el))))
                  (define (replace! new) (text-view-select! (part el 'code) at (+ at 11)) (focus-on! hl (part el 'code)) (type! hl new) (click! hl (part el 'show)))
                  (replace! "(switch \"A\")")
                  (expect "a switch" (and (inside el 'design switch?) #t) #t)
                  (replace! "(swatch \"B)")
                  (expect "says so" (regexp-match? #rx"^The design stays" (said el 'heard)) #t))))))

(define design-pages (list designing))
