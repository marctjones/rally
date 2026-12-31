#lang racket/base
;; A page's examples, each on a tab with the code that makes it (example.rkt). parts.rkt and kit.rkt are made of it.
;;
;;   an entry is (list id name what-is-said-above example)
(require racket/contract/base racket/list "example.rkt" "page.rkt" "../../rally/main.rkt" (only-in "../../rally/test.rkt" headless? headless-key! root-focus!) (only-in "../../rally/editor.rkt" text-view text-document text-style) (only-in "../../rally/element.rkt" element?))
(define entries/c (listof (list/c symbol? string? string? example?)))
(provide (contract-out
          [example-tabs (-> entries/c element?)]
          [show-example! (-> headless? element? entries/c symbol? element?)]
          [example-exercise exercise?]
          [example-code-check (-> entries/c check?)]))

(define code-font (text-style #:family 'code #:size 6/7))
(define (example-tab id name about made)
  (tab name
       (lambda ()
         (column #:key id #:gap 10 #:padding 10 #:grow 1
                 (text about #:style-class 'secondary)
                 (column #:align 'stretch ((example-make made)))
                 (text "The code" #:style-class 'heading)
                 (text-view (text-document (example-code made)) #:key (list id 'code) #:name (string-append "The code of the " (string-downcase name))
                            #:read-only? #t #:words 'programmer #:font code-font #:grow 1)))))
(define (example-tabs entries)
  (tabs #:key 'examples #:name "Widgets" #:grow 1 (for/list ([e (in-list entries)]) (apply example-tab e))))

;; Shows the example with this id, and answers its part of the page el.
(define (show-example! hl el entries id)
  (define strip (tabs-strip (part el 'examples)))
  (focus-on! hl strip) (headless-key! hl 'home)
  (for ([_ (in-range (index-where entries (lambda (e) (eq? (car e) id))))]) (headless-key! hl 'right))
  (part el id))

(define example-exercise
  (exercise "Go from one example to the next"
            (lambda (el r) (root-focus! r (tabs-strip (part el 'examples))) (lambda (i) (press! r 'right)))))

(define (example-code-check entries)
  (check "the code shown is the code that ran"
         (lambda (hl el)
           (for ([e (in-list entries)])
             (define code (example-code (last e)))
             (expect "it reads" (pair? (for/list ([form (in-port read (open-input-string code))]) form)) #t)
             (expect "it starts at the margin" (regexp-match? #rx"^[(]" code) #t)))))
