#lang racket/base
;; A calculator: a memory, percent, square root, the keyboard and Copy and Paste.
;; An example of a program whose working part is a pure function, press, from one state to the next.
;;
;;   racket demo/apps/calculator.rkt
;;
;; Numbers are exact, so 0.1 + 0.2 is 0.3; only a square root is rounded, to what a machine number holds.
(require racket/contract/base racket/match racket/math racket/string
         "../../action.rkt" "../../host/window.rkt" "../../layout.rkt" "../../menu-bar.rkt" "../../signal.rkt"
         "../../controls/simple.rkt")
(define op/c (or/c '+ '- '* '/))
(define key/c (or/c (integer-in 0 9) op/c 'point 'equals 'percent 'root 'reciprocal 'negate 'back 'clear-entry 'clear
                    'memory-clear 'memory-recall 'memory-store 'memory-add))
(provide (contract-out [start calc?] [calc? (-> any/c boolean?)]
                       [press (-> calc? key/c calc?)]
                       [enter (-> calc? string? calc?)]
                       [calc-text (-> calc? string?)]
                       [calc-pending (-> calc? string?)]
                       [open-calculator (-> any/c)]))

;; ---- how it calculates ------------------------------------------------------------------------------

;; typed: the number being typed, as text, or #f. shown: the number shown when none is, or 'error.
;; op, left: the operation that waits for its second number, and its first; fresh?: that number has not been given.
;; again: the last operation and its second number, which = does again. memory: a number.
(struct calc (typed shown op left fresh? again memory) #:transparent)
(define start (calc #f 0 #f #f #f #f 0))
(define longest 16)      ; digits typed, and digits shown

(define (calc-value c) (if (calc-typed c) (text->number (calc-typed c)) (calc-shown c)))
(define (text->number s) (or (string->number (string-trim s "." #:left? #f) 10 'number-or-false 'decimal-as-exact) 0))

(define (show c v) (struct-copy calc c [typed #f] [shown v] [fresh? #f]))
(define (type c s) (struct-copy calc c [typed s] [fresh? #f]))
(define (calculate op a b)
  (match op ['+ (+ a b)] ['- (- a b)] ['* (* a b)] ['/ (if (zero? b) 'error (/ a b))]))
(define (root v) (if (negative? v) 'error (inexact->exact (sqrt v))))

(define (press c key)
  (define v (calc-value c))
  (define typed (calc-typed c))
  (match key
    ['clear (struct-copy calc start [memory (calc-memory c)])]
    [_ #:when (eq? v 'error) c]                      ; until it is cleared
    [(? integer?)
     (cond [(member typed '(#f "0")) (type c (number->string key))]
           [(< (digit-count typed) longest) (type c (string-append typed (number->string key)))]
           [else c])]
    ['point (cond [(not typed) (type c "0.")] [(string-contains? typed ".") c] [else (type c (string-append typed "."))])]
    ['back (if typed (type c (if (regexp-match? #rx"^-?.$" typed) "0" (substring typed 0 (sub1 (string-length typed))))) c)]
    ['clear-entry (type c "0")]
    ['negate (cond [(not typed) (show c (- v))]
                   [(string-prefix? typed "-") (type c (substring typed 1))]
                   [else (type c (string-append "-" typed))])]
    [(or '+ '- '* '/)
     (define total (if (and (calc-op c) (not (calc-fresh? c))) (calculate (calc-op c) (calc-left c) v) v))
     (struct-copy calc (show c total) [op key] [left total] [fresh? #t])]
    ['equals
     (match* ((calc-op c) (calc-again c))
       [((? values op) _) (struct-copy calc (show c (calculate op (calc-left c) v)) [op #f] [left #f] [again (cons op v)])]
       [(#f (cons op b)) (show c (calculate op v b))]
       [(#f #f) (show c v)])]
    ['percent (show c (/ (* v (or (calc-left c) 1)) 100))]
    ['root (show c (root v))]
    ['reciprocal (show c (calculate '/ 1 v))]
    ['memory-clear (struct-copy calc c [memory 0])]
    ['memory-recall (show c (calc-memory c))]
    ['memory-store (struct-copy calc (show c v) [memory v])]
    ['memory-add (struct-copy calc (show c v) [memory (+ (calc-memory c) v)])]))
(define (digit-count s) (for/sum ([ch (in-string s)]) (if (char-numeric? ch) 1 0)))

;; The number a text says, as if it had been typed; a text that is none changes nothing.
(define (enter c s)
  (define n (string->number (string-replace (string-trim s) "," "") 10 'number-or-false 'decimal-as-exact))
  (if (and (rational? n) (exact? n) (not (eq? (calc-value c) 'error))) (show c n) c))

;; ---- how numbers are written ------------------------------------------------------------------------

(define (calc-text c)
  (match (calc-value c) ['error "Error"] [v (if (calc-typed c) (with-commas (calc-typed c)) (number->text v))]))
;; What waits, above the number: "12 +".
(define (calc-pending c)
  (if (and (calc-op c) (rational? (calc-left c))) (string-append (number->text (calc-left c)) " " (sign (calc-op c))) ""))
(define (sign op) (match op ['+ "+"] ['- "\u2212"] ['* "\u00D7"] ['/ "\u00F7"]))

;; A number to as many digits as there is room for, without the zeros it does not need; a very large or small one as 1.5e20.
(define (number->text v)
  (define (places e) (- longest 1 e))
  (define (tidy s) (if (string-contains? s ".") (string-trim (string-trim s "0" #:left? #f #:repeat? #t) "." #:left? #f) s))
  (cond
    [(zero? v) "0"]
    [else
     (define unit (expt 10 (places (order-of-magnitude (abs v)))))
     (define r (/ (round (* v unit)) unit))
     (define e (order-of-magnitude (abs r)))
     (if (< -7 e longest)
         (with-commas (tidy (real->decimal-string r (max 0 (places e)))))
         (format "~ae~a" (tidy (real->decimal-string (/ r (expt 10 e)) (sub1 longest))) e))]))
(define (with-commas s)
  (match-define (list _ whole rest) (regexp-match #rx"^(-?[0-9]*)(.*)$" s))
  (string-append (let loop ([w whole])
                   (define next (regexp-replace #rx"([0-9])([0-9][0-9][0-9])($|,)" w "\\1,\\2\\3"))
                   (if (string=? next w) w (loop next)))
                 rest))

;; ---- the window -------------------------------------------------------------------------------------

;; Each button: its key, its face, what it is called when the face does not say it, and the keyboard's keys for it.
(define buttons
  `(((memory-clear "MC" "Clear memory") (memory-recall "MR" "Recall memory") (memory-store "MS" "Store in memory") (memory-add "M+" "Add to memory"))
    ((percent "%" "Percent" #\%) (root "\u221A" "Square root") (reciprocal "1/x" "Reciprocal") (back "\u232B" "Backspace" backspace))
    ((clear "C" "Clear" escape) (clear-entry "CE" "Clear entry" delete) (negate "\u00B1" "Change sign") (/ "\u00F7" "Divide" #\/))
    ((7 "7" #f #\7) (8 "8" #f #\8) (9 "9" #f #\9) (* "\u00D7" "Multiply" #\*))
    ((4 "4" #f #\4) (5 "5" #f #\5) (6 "6" #f #\6) (- "\u2212" "Subtract" #\-))
    ((1 "1" #f #\1) (2 "2" #f #\2) (3 "3" #f #\3) (+ "+" "Add" #\+))
    ((0 "0" #f #\0) (point "." "Point" #\. #\,) (equals "=" "Equals" #\= enter))))
(define (look key) (cond [(eq? key 'equals) 'accent] [(or (integer? key) (eq? key 'point)) #f] [else 'subtle]))

(define (open-calculator)
  (define state (signal start))
  (define (press! key) (signal-update! state (lambda (c) (press c key))))
  (define (show-of f) (signal-map f state))
  (define face (show-of calc-text))

  (define (key-button spec row column)
    (match-define (list* key label name _) spec)
    (button label #:name (or name label) #:grid-row row #:grid-column column #:column-span (if (eqv? key 0) 2 1)
            #:style-class (look key) #:font (if (or (integer? key) (memq key '(+ - * / equals point))) 'subtitle 'body) #:control-height 40 #:padding-x 0 #:focus-on-press? #f
            #:enabled? (if (memq key '(memory-clear memory-recall)) (show-of (lambda (c) (not (zero? (calc-memory c))))) #t)
            #:action (lambda () (press! key))))
  (define keypad
    (apply grid #:columns (list (fr 1) (fr 1) (fr 1) (fr 1)) #:rows (for/list ([_ (in-list buttons)]) auto)
          (for*/list ([(specs row) (in-indexed buttons)] [(spec i) (in-indexed specs)])
            ;; 0 is two buttons wide
            (key-button spec row (if (and (= row 6) (> i 0)) (add1 i) i)))))
  ;; + is typed with Shift on one keyboard and without on another, and to Rally these are two keys (rally #288)
  (define keys
    (for*/hash ([specs (in-list buttons)] [spec (in-list specs)] [k (in-list (cdddr spec))] [chord (list k (list 'shift k))])
      (values chord (lambda () (press! (car spec))))))
  ;; a label is written at its start, so these are pushed to the end
  (define (at-end label) (row (text "" #:grow 1) label))

  (define window
    (open-window #:title "Calculator" #:width 280 #:height 420
      (column #:padding 8 #:gap 4 #:keys keys
              (at-end (text (show-of calc-pending) #:style-class 'secondary))
              (at-end (text face #:font (signal-map (lambda (s) (if (> (string-length s) 14) 'subtitle 'title)) face) #:live 'polite))
              keypad)))
  (set-menu-bar!
   (menu-bar
    (bar-menu "&Edit"
              (action 'copy "&Copy" #:keys '((meta #\c)) #:edit 'copy
                      #:run (lambda () (set-clipboard-text! (string-replace (signal-peek face) "," ""))))
              (action 'paste "&Paste" #:keys '((meta #\v)) #:edit 'paste
                      #:run (lambda () (request-clipboard-text (lambda (s) (signal-update! state (lambda (c) (enter c (or s "")))))))))))
  window)

(module+ main
  (set-app-name! "Calculator")
  (void (open-calculator))
  (wait-for-windows))

(module+ test
  (require rackunit)
  ;; Presses each key; -> what is shown.
  (define (after . keys) (calc-text (foldl (lambda (k c) (press c k)) start keys)))
  (test-case "it works from left to right, exactly"
    (check-equal? (after 2 '+ 3 '* 4 'equals) "20")
    (check-equal? (after 'point 1 '+ 'point 2 'equals) "0.3")
    (check-equal? (after 1 '/ 3 '* 3 'equals) "1")
    (check-equal? (after 5 '+ '* 2 'equals) "10" "the last operation pressed is the one meant"))
  (test-case "= again does it again, and what follows it starts from it"
    (check-equal? (after 2 '* 3 'equals 'equals) "18")
    (check-equal? (after 5 '+ 'equals) "10")
    (check-equal? (after 2 '+ 3 'equals '+ 1 'equals) "6")
    (check-equal? (after 2 '+ 3 'equals 7) "7"))
  (test-case "typing"
    (check-equal? (after 0 0 5 'point 'point 0) "5.0")
    (check-equal? (after 1 2 'back 'back) "0")
    (check-equal? (after 5 'negate 'back) "0")
    (check-equal? (after 5 'negate) "-5")
    (check-equal? (after 5 '+ 7 'clear-entry 2 'equals) "7")
    (check-equal? (apply after (for/list ([_ 20]) 9)) "9,999,999,999,999,999"))
  (test-case "one-number keys, percent and memory"
    (check-equal? (after 2 'root) "1.414213562373095")
    (check-equal? (after 8 'reciprocal) "0.125")
    (check-equal? (after 2 0 0 '+ 1 0 'percent 'equals) "220")
    (check-equal? (after 7 'memory-store 3 'memory-add 'clear 'memory-recall) "10")
    (check-equal? (after 7 'memory-store '* 'memory-recall 'equals) "49"))
  (test-case "an error stays until it is cleared"
    (check-equal? (after 1 '/ 0 'equals 5) "Error")
    (check-equal? (after 1 'negate 'root '+ 1 'equals) "Error")
    (check-equal? (after 0 'reciprocal 'clear 5) "5"))
  (test-case "large and small numbers"
    (define big (for/fold ([c (enter start "1.5")]) ([_ 20]) (press (foldl (lambda (k c) (press c k)) (press c '*) '(1 0)) 'equals)))
    (check-equal? (calc-text big) "1.5e20")
    (check-equal? (calc-text (enter start "-0.00000025")) "-2.5e-7")
    (check-equal? (calc-text (enter start "0.99999999999999999")) "1")
    (check-equal? (calc-text (enter start " 1,234,567.89 ")) "1,234,567.89")
    (check-equal? (calc-text (enter start "twelve")) "0")))
