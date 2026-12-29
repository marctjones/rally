#lang racket/base
;; The gallery's page of what a developer looks into a running program with (rally #594, #656, #474): a value as a tree, and what failed.
(require racket/contract/base racket/string
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/element.rkt" "../../rally/main.rkt" "../../rally/owners.rkt" "../../rally-kit/value-view.rkt" "../../rally-kit/failure-bar.rkt" "../../rally-kit/look-inside.rkt"
         (only-in "../../rally/test.rkt" accessibility-node-children accessibility-node-name accessibility-nodes headless-frame! headless-key!))
(provide (contract-out [kit-looking-pages (listof page?)]))

(define value
  (example
   (struct letter (to pages) #:transparent)
   (define now (signal (hash 'letters (list (letter "Ada" 2) (letter "Ben" 1)) 'numbers (for/list ([n 1000]) n) 'open? #t)))
   (column #:gap 10 #:grow 1
           (value-view now #:key 'tree #:grow 1 #:fields (lambda (v) (and (letter? v) '(to pages))))
           (button "Write one more" #:key 'more
                   #:action (lambda () (signal-update! now (lambda (h) (hash-update h 'letters (lambda (ls) (cons (letter "Clara" 3) ls))))))))))

(define failing
  (example
   ;; an application sets this once, before its first window: (current-invoker (failure-log-invoker failed)). Here it is for one button alone
   (define failed (make-failure-log #:otherwise (lambda (thunk default _what) (with-handlers ([exn:fail? (lambda (_) default)]) (thunk)))))
   (define tries 0)
   (define said (signal "Nothing fetched yet."))
   (define (fetch!)
     (set! tries (add1 tries))
     (when (odd? tries) (error "the letter box did not answer"))
     (signal-set! said (format "Fetched at try ~a." tries)))
   (column #:gap 10
           (failure-bar failed #:key 'bar #:look-inside look-inside)
           (text said #:key 'said)
           (button "Fetch" #:key 'fetch #:action (lambda ()
                             (parameterize ([current-invoker (failure-log-invoker failed)])
                               (invoke-callback #:name 'fetch #:default #f call-retryable fetch!)))))))

(define fault
  (example
   ;; The program shows what an extension wrote. Each gives the other something, under a contract between the two.
   (define notes (make-owner "Notes"))
   (define failed (make-failure-log #:otherwise (lambda (thunk default _what) (with-handlers ([exn:fail? (lambda (_) default)]) (thunk)))))
   (define count (value-from-owner notes (-> string? exact-nonnegative-integer?)
                                   (lambda (s) (if (string=? s "") "none" (string-length s))) #:name 'count))
   (define save! (value-for-owner notes (-> string? any) void #:name 'save!))
   (define-syntax-rule (watched body) (lambda () (parameterize ([current-invoker (failure-log-invoker failed)]) body)))
   (column #:gap 10
           (failure-bar failed #:key 'bar #:look-inside look-inside)
           (button "The program asks the extension to count" #:key 'ask #:action (watched (invoke-callback #:name 'count count "")))
           (button "The extension saves a number, not a text" #:key 'save #:action (watched (invoke-callback #:name 'save! #:owner notes save! 7))))))

(define entries
  (list (list 'value "A value as a tree" "What a signal holds, opened where you open it. A list of a thousand comes in ranges, and what is open stays open when the value changes." value)
        (list 'failing "Something failed" "The first try fails. Try it again, skip it, or look inside: what was raised, and the inspector at the button." failing)
        (list 'fault "Whose fault it was" "Program and extension pass each other values under a contract. The bar names the one that broke it, whoever was called." fault)))

(define looking-page
  (page 'kit-looking "Kit: looking inside" #:icon 'search
        #:about "Values and failures of a running program, from rally-kit, with their code. racket -l- rally-kit/prompt-window app.rkt has a prompt beside a program of yours."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "a value's parts show once it is open, and the tree follows the signal"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'value))
                  (define shown (part x 'tree))
                  (define (says? rx)
                    (let any ([n (car (accessibility-nodes shown))])
                      (or (regexp-match? rx (or (accessibility-node-name n) "")) (ormap any (accessibility-node-children n)))))
                  (focus-on! hl shown)
                  (headless-key! hl 'home) (headless-key! hl 'right) (headless-frame! hl)
                  (expect "the hash's parts" (says? #rx"letters") #t)
                  (click! hl (part x 'more)) (headless-frame! hl)
                  (expect "what was written" (says? #rx"Clara") #t)))
         (check "what failed is said, and trying again deals with it"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'failing))
                  (define bar (part x 'bar))
                  (define (visible?) (property bar 'visible?))
                  (expect "nothing failed yet" (visible?) #f)
                  (click! hl (part x 'fetch)) (headless-frame! hl) (headless-frame! hl)
                  (expect "it failed" (visible?) #t)
                  (click! hl (for/first ([e (in-list (element-descendants bar))] #:when (and (button? e) (equal? (button-text e) "Try Again"))) e))
                  (headless-frame! hl) (headless-frame! hl)
                  (expect "it was dealt with" (visible?) #f)
                  (expect "it was fetched" (regexp-match? #rx"try 2" (said x 'said)) #t)))
         (check "the bar names the one at fault"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'fault))
                  (define bar (part x 'bar))
                  (click! hl (part x 'ask)) (headless-frame! hl) (headless-frame! hl)
                  (expect "the extension is named" (for/or ([e (in-list (element-descendants bar))])
                                                     (and (text? e) (regexp-match? #rx"Notes" (format "~a" (property e 'text))))) #t)))
         (example-code-check entries))))
(define kit-looking-pages (list looking-page))
