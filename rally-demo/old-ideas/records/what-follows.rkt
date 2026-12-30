#lang racket/base
;; Old ideas, a demo after FileMaker Pro and Prolog: the same register of open source components, with rules that work out what follows from
;; it. What a person typed is on the form. What follows is beside it, never mixed with it, and says why.
;;
;;   racket rally-demo/old-ideas/records/what-follows.rkt [FILE]
;;
;; A SAMPLE of a program, not legal advice: the rules (../rules/licenses.rkt) are much simpler than the licenses.
;;
;; What the assistant proposes is no fact until a person confirms it. No rule uses it before, but the window says what would follow.
(module configure-runtime racket/base (require "../../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/list racket/set racket/string
         (except-in "../../../rally/main.rkt" step-number) "../../../rally/documents.rkt" "../../../rally-kit/segmented.rkt"
         "../base/store.rkt" "../base/file.rkt" "../rules/derive.rkt" "../rules/licenses.rkt" "model.rkt" "desk.rkt" "window.rkt" "sample.rkt")
(provide (contract-out
          [store-facts-for-rules (-> store? (listof list?))]
          [what-follows (-> store? derived?)]
          [conclusions (-> derived? (or/c #f string?) (listof list?))]
          [fact-words (-> store? list? string?)]
          [propose-samples (-> store? store?)]
          [confirm-fact (-> store? fact? store?)]
          [follows-view (-> desk? element?)]
          [open-register (->* (store?) (#:file (or/c #f path-string?)) any)]))

;; ---- from records to facts and back to words --------------------------------------------------------------

;; What is typed in the fields of the records, and nothing else: what is only proposed is no field yet
(define (store-facts-for-rules s)
  (for*/list ([r (in-list (store-things s 'record))] [(k v) (in-hash (thing-fields r))] #:unless (or (eq? k 'table) (equal? v ""))) (list k (thing-id r) v)))
(define (what-follows s) (derive (store-facts-for-rules s) license-rules))

(define (conclusion? f) (memq (car f) '(must ask clash)))
;; What follows about a record: what names it, or for a license, what stands on it. With #f, all.
(define (conclusions d id)
  (define all (filter conclusion? (derived-facts d)))
  (define named (filter (lambda (f) (or (not id) (member id (cdr f)))) all))
  (define found (if (pair? named) named (filter (lambda (f) (ormap (lambda (g) (member id (cdr g))) (stated-behind d f))) all)))
  (append (filter (lambda (f) (not (eq? 'must (car f)))) found) (filter (lambda (f) (eq? 'must (car f))) found)))

(define (fact-words s f)
  (define (name id) (if (and (string? id) (store-thing s id)) (record-title s id) (format "~a" id)))
  (define-values (a b) (values (name (cadr f)) (and (pair? (cddr f)) (name (caddr f)))))
  (case (car f)
    [(must) (format "~a, in ~a: ~a" b a (uncapitalized (cadddr f)))]
    [(ask) (format "~a, in ~a: ~a" b a (uncapitalized (cadddr f)))]
    [(clash) (format "~a: may the licenses of ~a and ~a be joined in one program?" a b (name (cadddr f)))]
    [(goes-out) (format "~a goes out with ~a" b a)]
    [(strong) (format "~a is a strong copyleft license" a)]
    [else
     (define r (store-thing s (cadr f)))
     (define field (and r (findf (lambda (x) (eq? (car f) (field-key x))) (table-fields s (thing-field r 'table)))))
     (if field (format "~a, ~a: ~a" a (field-label field) (value-text s field (caddr f))) (format "~s" f))]))
(define (uncapitalized t) (string-append (string-downcase (substring t 0 1)) (substring t 1)))
;; Who gave a field the value that it has
(define (who-said s f)
  (for*/first ([x (in-list (store-steps s))] [c (in-list (step-changes x))] #:when (and (equal? (cadr f) (change-id c)) (eq? (car f) (change-field c)))) (step-author x)))

;; ---- what the assistant proposes --------------------------------------------------------------------------

(define assistant "The assistant")
;; Two proposals as an assistant might make them after reading the components' folders. These are written by hand.
(define (propose-samples s)
  (store-change s "Propose two facts" #:author assistant
    (lambda (s)
      (define-values (s1 _a) (add-fact s (record-named s "Harbor") 'changed #t #:state 'proposed #:author assistant #:why "Its folder has a file login.patch that is not in the release."))
      (define-values (s2 _b) (add-fact s1 (record-named s "Driftwood") 'license (ref (record-named s "MIT")) #:state 'proposed #:author assistant #:why "The page it came from has the text of the MIT license."))
      s2)))
(define (object-value f) (if (ref? (fact-object f)) (ref-id (fact-object f)) (fact-object f)))
;; A confirmed fact is typed into its field, in the same step, so that there is one place to change it
(define (confirm-fact s f) (set-field (set-fact-state s (fact-id f) 'confirmed) (fact-subject f) (fact-relation f) (object-value f)))
(define (proposals s id) (store-facts s #:from id #:states '(proposed)))
(define (judge! d f yes?)
  (change! d (format "~a: ~a" (if yes? "Confirm" "Refuse") (fact-words (desk-now d) (as-given f)))
           (lambda (s) (if yes? (confirm-fact s f) (set-fact-state s (fact-id f) 'refused)))))
(define (as-given f) (list (fact-relation f) (fact-subject f) (object-value f)))

;; ---- the panel --------------------------------------------------------------------------------------------

(define (follows-view d)
  (define now (signal-map what-follows (desk-store d) #:equal? eq?))
  (define page (signal 'record))
  (define asked (signal (set)))               ; the conclusions whose reasons are open
  (column #:width 380 #:padding 16 #:gap 12 #:align 'stretch
          (segmented '(record all rules) #:name "What follows" #:label (lambda (p) (case p [(record) "This record"] [(all) "Everything"] [else "The rules"]))
                     #:selected page #:on-change (lambda (p) (signal-set! page p)))
          (text "A sample, not legal advice. The rules are much simpler than the licenses." #:style-class 'secondary #:font 'caption #:wrap? #t)
          (scroll-area #:grow 1
                       (signal-view page #:align-self 'stretch
                                    (lambda (p) (if (eq? p 'rules) (rules-list) (conclusions-list d now asked (eq? p 'all))))))))

(define (conclusions-list d now asked all?)
  (define shown (computed (lambda () (list (signal-ref now) (signal-ref (desk-store d)) (if all? #f (or (signal-ref (desk-record d)) "")) (signal-ref asked))) #:name 'shown))
  (signal-view shown #:align-self 'stretch
    (lambda (v)
      (define-values (what s id open) (apply values v))
      (define found (conclusions what id))
      (define-values (musts asks) (partition (lambda (f) (eq? 'must (car f))) found))
      (define proposed (if id (proposals s id) (store-facts s #:states '(proposed))))
      (column #:gap 16 #:align 'stretch
              (if (and (null? found) (null? proposed)) (text "Nothing follows from what is on this record." #:style-class 'secondary #:wrap? #t) #f)
              (if (pair? asks) (group "For a person to judge" (for/list ([f (in-list asks)]) (conclusion-view d what s f open asked))) #f)
              (if (pair? musts) (group "What has to be done" (for/list ([f (in-list musts)]) (conclusion-view d what s f open asked))) #f)
              (if (pair? proposed) (group "Proposed, and not used by any rule yet" (for/list ([f (in-list proposed)]) (proposal-view d what s f))) #f)))))
(define (group title views) (column #:gap 10 #:align 'stretch (text title #:font 'body-strong) views))

(define (conclusion-view d what s f open asked)
  (define open? (set-member? open f))
  (column #:gap 4 #:align 'stretch #:key f
          (row #:gap 8 #:align 'start
               (icon (if (eq? 'must (car f)) 'checkmark-circle 'question-circle) #:foreground (if (eq? 'must (car f)) 'accent 'caution))
               (text (fact-words s f) #:grow 1 #:wrap? #t)
               (button (if open? "Hide" "Why?") #:style-class 'subtle #:name (format "Why: ~a" (fact-words s f)) #:expanded? open?
                       #:action (lambda () (signal-update! asked (lambda (a) (if (set-member? a f) (set-remove a f) (set-add a f)))))))
          (if open? (reasons-view d what s f) #f)))
;; The rule in words, and under it what it needed: what was typed, with who typed it, or what followed itself, with its own reasons
(define (reasons-view d what s f)
  (define r (why what f))
  (row #:align 'stretch
       (row #:width 20)
       (column #:gap 4 #:grow 1 #:align 'stretch
               (text (list "Rule: " (rule-words (reason-rule r))) #:style-class 'secondary #:wrap? #t)
               (for/list ([g (in-list (reason-from r))])
                 (define from-rule? (derived-fact? what g))
                 (define said (fact-words s g))
                 (column #:gap 4 #:align 'stretch
                         (row #:gap 6 #:align 'start
                              (icon (if from-rule? 'chevron-down 'edit) #:size 14 #:foreground 'text-2)
                              (text (if from-rule? said (list (text-link said (lambda () (go-to! d (cadr g)))) (format "  (~a)" (or (who-said s g) "")))) #:grow 1 #:wrap? #t))
                         (if from-rule? (reasons-view d what s g) #f))))))

(define (proposal-view d what s f)
  (define after (what-follows (confirm-fact s f)))
  (define-values (before-all after-all) (values (list->set (conclusions what #f)) (list->set (conclusions after #f))))
  (define (lines title fs) (for/list ([x (in-list fs)]) (text (format "~a ~a" title (fact-words s x)) #:style-class 'secondary #:wrap? #t)))
  (define changes (append (lines "Then also:" (filter (lambda (x) (not (set-member? before-all x))) (conclusions after #f)))
                          (lines "No longer:" (filter (lambda (x) (not (set-member? after-all x))) (conclusions what #f)))))
  (column #:gap 6 #:align 'stretch #:key (fact-id f)
          (text (fact-words s (as-given f)) #:wrap? #t)
          (text (format "~a: ~a" (fact-author f) (fact-why f)) #:style-class 'secondary #:wrap? #t)
          (if (null? changes) (text "Nothing else would follow." #:style-class 'secondary) changes)
          (row #:gap 8 (button "Confirm" #:action (lambda () (judge! d f #t))) (button "Refuse" #:action (lambda () (judge! d f #f))))))

(define (rules-list)
  (define (literal l) (format "~a(~a)" (car l) (string-join (map (lambda (t) (if (symbol? t) (symbol->string t) (format "~s" t))) (cdr l)) ", ")))
  (column #:gap 16 #:align 'stretch
          (for/list ([r (in-list license-rules)])
            (column #:gap 4 #:align 'stretch
                    (text (rule-words r) #:wrap? #t)
                    (text (format "~a :- ~a." (literal (rule-head r)) (string-join (map literal (rule-body r)) ", ")) #:style-class 'secondary #:font 'caption #:wrap? #t)))))

;; ---- the window -------------------------------------------------------------------------------------------

(define (open-register start #:file [path #f])
  (define d (make-desk start #:author (car people) #:by "Product"))
  (define file
    (document (desk-store d) #:new sample-store #:read read-store #:write write-store! #:show! (lambda (s) (show-store! d s)) #:same? store-same?
              #:file-name "Register.json" #:filters '(("Registers" ("json"))) #:on-saved (lambda (_) (signal-update! (desk-round d) add1))))
  (define w (open-document-window file (desk-view d #:aside (follows-view d)) #:width 1240 #:height 780))
  (set-menu-bar! (apply menu-bar (bar-menu "&File" (document-menu file)) (desk-menus d (desk-actions d))))
  (when path (document-open! file path))
  w)

(module+ main
  (require racket/cmdline)
  (define path (command-line #:program "what-follows" #:args ([file #f]) file))
  (set-app-name! "What Follows")
  (void (call-now (lambda () (open-register (propose-samples (sample-store)) #:file path))))
  (wait-for-windows))
