#lang racket/base
;; The slider, the progress bar, the switch, radio buttons and a password's field: input, state, and what
;; assistive technology is told.
(require rackunit racket/list "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/tree/signal.rkt" "../rally/private/base/geom.rkt" "../rally/private/runtime/root.rkt" "../rally/private/tree/semantics.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/runtime/accessibility-bridge.rkt"
         "../rally/private/host/headless.rkt" "../rally/private/host/native/accesskit.rkt" "../rally/private/controls/simple.rkt" "../rally/private/controls/choice.rkt" "../rally/private/elements/slider.rkt" "../rally/private/elements/progress.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/mechanisms/input.rkt" (only-in "../rally/private/tree/clipboard.rkt" current-clipboard memory-clipboard clipboard-read) "../rally/private/theme/default.rkt")

(define (open el #:width [w 300] #:height [h 200]) (make-headless (column #:align 'start el) #:width w #:height h #:theme light-theme))
(define (focus! hl el) (root-focus! (headless-root hl) el) (headless-frame! hl))
(define (middle el) (define b (element-absolute-bounds el)) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))
(define (node-of hl el)
  (headless-frame! hl)
  (car (accessibility-nodes el)))
(define (act! hl el name [arg #f]) ((hash-ref (accessibility-node-actions (node-of hl el)) name) arg))

;; ---- slider -----------------------------------------------------------------------------------------

(test-case "slider: keys move it by steps and stop at the ends"
  (define seen '())
  (define s (slider #:name "Volume" #:value 50 #:step 5 #:on-change (lambda (v) (set! seen (cons v seen)))))
  (define hl (open s)) (focus! hl s)
  (for ([k '(right up left page-up home left end right)] [v '(55 60 55 65 0 0 100 100)])
    (headless-key! hl k) (check-equal? (slider-value s) v (format "~a" k)))
  (check-equal? (reverse seen) '(55 60 55 65 0 100) "a key at an end reports nothing")
  (check-false (root-key! (headless-root hl) 'key-down 'right #:mods '(meta)) "a shortcut is left to others"))

(test-case "slider: right to left, Left goes up; Up always does"
  (define s (slider #:name "Volume" #:value 50 #:direction 'rtl))
  (define hl (open s)) (focus! hl s)
  (headless-key! hl 'left) (check-equal? (slider-value s) 51)
  (headless-key! hl 'up) (check-equal? (slider-value s) 52))

(test-case "slider: a press on the track moves it there, and a drag follows, past the ends too"
  (define s (slider #:name "Volume" #:width 222))      ; the thumb's middle goes from 11 to 211
  (define hl (open s)) (define r (headless-root hl))
  (root-pointer! r 'pointer-down 111 11) (check-equal? (slider-value s) 50)
  (root-pointer! r 'pointer-move 131 11) (check-equal? (slider-value s) 60)
  (root-pointer! r 'pointer-move 900 11) (check-equal? (slider-value s) 100)
  (root-pointer! r 'pointer-up 900 11)
  (root-pointer! r 'pointer-move 50 11) (check-equal? (slider-value s) 100 "let go"))

(test-case "slider: a press on the thumb's edge does not move it"
  (define s (slider #:name "Volume" #:width 222 #:value 50))
  (define hl (open s)) (define r (headless-root hl))
  (root-pointer! r 'pointer-down 117 11) (check-equal? (slider-value s) 50)
  (root-pointer! r 'pointer-move 119 11) (check-equal? (slider-value s) 51)
  (root-pointer! r 'pointer-up 119 11))

(test-case "slider: vertical, the most is at the top"
  (define s (slider #:name "Volume" #:orientation 'vertical #:height 216))
  (define hl (open s #:height 300)) (define r (headless-root hl))
  (root-pointer! r 'pointer-down 8 28) (check-equal? (slider-value s) 90)
  (root-pointer! r 'pointer-up 8 28))

(test-case "slider: given a signal, it shows what the caller stores"
  (define v (signal 10)) (define asked #f)
  (define s (slider #:name "Volume" #:value v #:on-change (lambda (x) (set! asked x))))
  (define hl (open s)) (focus! hl s)
  (headless-key! hl 'right)
  (check-equal? asked 11) (check-equal? (slider-value s) 10)
  (signal-set! v 42) (headless-frame! hl) (check-equal? (slider-value s) 42))

(test-case "slider: what assistive technology is told, and can do"
  (define s (slider #:name "Zoom" #:value 1 #:min 0.5 #:max 4 #:step 0.5 #:format (lambda (v) (format "~a times" v))))
  (define hl (open s)) (define n (node-of hl s))
  (check-equal? (list (accessibility-node-role n) (accessibility-node-name n) (accessibility-node-value n)) '(slider "Zoom" 1.0))
  (check-equal? (accessibility-node-extras n) '((min . 0.5) (max . 4.0) (step . 0.5) (value-text . "1.0 times")))
  (act! hl s 'increment) (check-equal? (slider-value s) 1.5)
  (act! hl s 'set-value 3.1) (check-equal? (slider-value s) 3.0)
  (act! hl s 'set-value "no") (check-equal? (slider-value s) 3.0))

(test-case "slider: disabled, it does nothing"
  (define s (slider #:name "Volume" #:value 5 #:enabled? #f)) (define hl (open s))
  (define-values (x y) (middle s)) (headless-click! hl x y)
  (check-equal? (slider-value s) 5))

;; ---- as AccessKit's JSON ----------------------------------------------------------------------------

(test-case "accesskit: roles, ranges and which way a slider lies"
  (define s (slider #:name "Volume" #:value 20 #:step 5 #:format (lambda (v) (format "~a%" v))))
  (define p (progress #:name "Copying" #:value 0.5))
  (define w (switch "Dark")) (define g (radio-group '("S" "M") #:name "Size")) (define f (text-field "abc" #:name "P" #:obscured? #t))
  (define hl (make-headless (column s p w g f) #:theme light-theme))
  (define got #f)
  (detach-accessibility! (attach-accessibility! (headless-root hl) (lambda (u) (set! got u))))
  (define nodes (hash-ref (update->json got #t) 'nodes))
  (define (role el) (hash-ref (cadr (assv (element-id el) nodes)) 'role))
  (define (props el . ks) (define h (hash-ref (cadr (assv (element-id el) nodes)) 'properties)) (for/list ([k ks]) (hash-ref h k #f)))
  (check-equal? (map role (list* s p w g f (element-children g)))
                '("slider" "progressIndicator" "switch" "radioGroup" "passwordInput" "radioButton" "radioButton"))
  (check-equal? (props s 'numericValue 'minNumericValue 'maxNumericValue 'numericValueStep 'value 'orientation) '(20.0 0.0 100.0 5.0 "20%" "horizontal"))
  (check-equal? (props p 'numericValue 'value) '(50.0 "50%"))
  (check-equal? (append (props w 'toggled) (append-map (lambda (b) (props b 'toggled)) (element-children g))) '("false" "true" "false")))

;; ---- progress ---------------------------------------------------------------------------------------

(test-case "progress: its value in percent, or busy; it takes no focus"
  (define v (signal 0.25)) (define p (progress #:name "Copying" #:value v)) (define hl (open p))
  (define n (node-of hl p))
  (check-equal? (list (accessibility-node-role n) (accessibility-node-value n) (accessibility-node-states n)) '(progress 25 (read-only)))
  (signal-set! v #f) (headless-frame! hl)
  (check-false (accessibility-node-value (node-of hl p)))
  (check-not-false (memq 'busy (accessibility-node-states (node-of hl p))))
  (headless-key! hl 'tab) (check-false (root-focused (headless-root hl))))

;; ---- switch -----------------------------------------------------------------------------------------

(test-case "switch: a click and Space turn it; its role is a switch's"
  (define seen '())
  (define s (switch "Dark" #:on-change (lambda (on?) (set! seen (cons on? seen))))) (define hl (open s))
  (define-values (x y) (middle s)) (headless-click! hl x y)
  (focus! hl s) (headless-key! hl #\space)
  (check-equal? seen '(#f #t))
  (check-equal? (list (accessibility-node-role (node-of hl s)) (accessibility-node-name (node-of hl s))) '(switch "Dark"))
  (check-true (switch? s)) (check-false (checkbox? s)))

;; ---- radio buttons ----------------------------------------------------------------------------------

(define (checked g) (for/list ([b (element-children g)]) (property b 'checked?)))
(test-case "radio group: a click chooses one; the chosen one again changes and reports nothing"
  (define seen '())
  (define g (radio-group '("S" "M" "L") #:name "Size" #:on-change (lambda (i) (set! seen (cons i seen))))) (define hl (open g))
  (define (click! i) (define-values (x y) (middle (list-ref (element-children g) i))) (headless-click! hl x y))
  (click! 2) (check-equal? (checked g) '(#f #f #t))
  (click! 2) (check-equal? (checked g) '(#f #f #t)) (check-equal? seen '("L"))
  (check-equal? (radio-group-selected g) "L"))

(test-case "radio group: one Tab stop, at the chosen one; the arrows of both axes choose, and wrap"
  (define g (radio-group '("S" "M" "L") #:name "Size" #:selected "M"))
  (define hl (make-headless (column #:align 'start g (button "After")) #:width 300 #:height 200 #:theme light-theme)) (define r (headless-root hl))
  (headless-key! hl 'tab) (check-eq? (root-focused r) (second (element-children g)))
  (headless-key! hl 'down) (check-equal? (radio-group-selected g) "L")
  (headless-key! hl 'right) (check-equal? (radio-group-selected g) "S")
  (headless-key! hl 'up) (check-equal? (radio-group-selected g) "L")
  (check-eq? (root-focused r) (third (element-children g)))
  (headless-key! hl 'tab) (check-true (button? (root-focused r))) (check-false (memq (root-focused r) (element-children g)))
  (define n (node-of hl g)) (check-equal? (list (accessibility-node-role n) (accessibility-node-name n)) '(radio-group "Size")))

(test-case "radio group: Tab stops at the first when none is chosen; a signal decides what shows"
  (define s (signal #f)) (define g (radio-group '("S" "M") #:name "Size" #:selected s)) (define hl (open g))
  (headless-key! hl 'tab) (check-eq? (root-focused (headless-root hl)) (first (element-children g)))
  (headless-key! hl 'down) (check-equal? (checked g) '(#f #f) "the caller did not store it")
  (signal-set! s "S") (headless-frame! hl) (check-equal? (checked g) '(#t #f)))

;; ---- choices of any value (rally #699) ----------------------------------------------------------------

(struct person (id name) #:transparent)
(define ada (person 1 "Ada")) (define bo (person 2 "Bo"))
(test-case "choice and radio group: any values, each shown by its label, and the value itself is reported"
  (for ([make (list choice radio-group)] [selected (list choice-selected radio-group-selected)])
    (define seen '())
    (define c (make (list ada bo) #:label person-name #:name "Who" #:on-change (lambda (p) (set! seen (cons p seen)))))
    (define hl (open c))
    (check-equal? (selected c) ada "the first, when none is given")
    (focus! hl (if (choice? c) c (first (element-children c)))) (headless-key! hl 'down)
    (check-equal? seen (list bo))
    (check-equal? (selected c) bo)))
(test-case "choice and radio group: the chosen value stays chosen when the choices come in another order"
  (define chosen (signal (person 2 "Bo")))      ; equal to one of them, not the same
  (for ([choices (list (list ada bo) (list bo ada))])
    (define c (choice choices #:label person-name #:selected chosen))
    (define hl (open c))
    (check-equal? (accessibility-node-value (node-of hl c)) "Bo")))
(test-case "choice and radio group: a value that is none of the choices shows as nothing chosen, and there may be no choices"
  (check-equal? (checked (radio-group '(a b) #:selected 'c)) '(#f #f))
  (define c (choice '(a b) #:selected 'c)) (define hl (open c))
  (check-equal? (accessibility-node-value (node-of hl c)) "")
  (focus! hl c) (headless-key! hl 'down) (check-equal? (choice-selected c) 'a)
  (check-false (choice-selected (choice '())))
  (check-false (radio-group-selected (radio-group '()))))

;; ---- a column's start, right to left ----------------------------------------------------------------

(test-case "a column's start is the right where the direction is right to left"
  (define (left-of align) (define b (button "One")) (make-headless (column #:direction 'rtl #:align align b) #:width 300 #:height 100 #:theme light-theme)
    (rect-x (element-bounds b)))
  (check-true (> (left-of 'start) 200)) (check-equal? (left-of 'end) 0))

;; ---- a password -------------------------------------------------------------------------------------

(test-case "password: dots are drawn and told, and it cannot be copied"
  (define own (memory-clipboard "before"))
  (define f (text-field "" #:name "Password" #:obscured? #t)) (define hl (open f)) (focus! hl f)
  (for ([c "my secret"]) (headless-key! hl c))
  (check-equal? (text-field-value f) "my secret")
  (define n (node-of hl f))
  (check-equal? (accessibility-node-value n) (make-string 9 #\u2022))
  (check-not-false (memq 'protected (accessibility-node-states n)))
  (check-equal? (hash-ref (root-edits (headless-root hl)) 'copy) #f)
  (parameterize ([current-clipboard own])
    (text-field-select-all! f)
    (for ([k "cx"]) (headless-key! hl k #:mods (list (shortcut-mod)))))
  (define kept (let ([got #f]) ((clipboard-read own) '(text) (lambda (form s) (set! got s))) got))
  (check-equal? kept "before") (check-equal? (text-field-value f) "my secret"))

(test-case "password: a key that goes by word goes to the end, so it does not show where words are"
  (define f (text-field "my secret" #:name "Password" #:obscured? #t)) (define hl (open f)) (focus! hl f)
  (headless-key! hl 'end) (headless-key! hl 'backspace #:mods (if (eq? (system-type) 'macosx) '(alt) '(control)))
  (check-equal? (text-field-value f) ""))
