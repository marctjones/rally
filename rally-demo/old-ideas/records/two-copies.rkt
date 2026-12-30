#lang racket/base
;; Old ideas, a demo after FileMaker Pro and Lotus Notes: a register of open source components that two people keep, each in a copy of
;; their own, on computers that need not see each other.
;;
;;   racket rally-demo/old-ideas/records/two-copies.rkt                        two copies of a made-up register, changed apart
;;   racket rally-demo/old-ideas/records/two-copies.rkt --as "Your name" FILE  one copy, in a file
;;
;; From FileMaker: records as a form, a list or a table; find by filling in the empty form; and a form that the person changes, with the
;; data following it. From Notes: whole copies that are changed apart and brought together, where they disagree shown and not lost; views
;; by category; and links from both ends.
(module configure-runtime racket/base (require "../../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/list
         (except-in "../../../rally/main.rkt" step-number) "../../../rally/documents.rkt" "../../../rally/forms.rkt" "../../../rally-kit/info-bar.rkt"
         "../base/store.rkt" "../base/merge.rkt" "../base/file.rkt" "model.rkt" "desk.rkt" "window.rkt" "sample.rkt")
(provide (contract-out
          [struct copy ([desk desk?] [file document?] [news signal?] [window any/c])]
          [open-copy (->* (store? string?) (#:by (or/c #f string?) #:file (or/c #f path-string?)) copy?)]
          [copy-view (-> desk? signal? (listof action?) element?)]
          [disagreements (-> desk? element?)]
          [bring-together! (-> copy? copy? any)]
          [bring-in! (-> copy? store? string? any)]))

;; news: what the last meeting brought, in words, or #f
(struct copy (desk file news [window #:mutable]))
(define open-copies (signal '()))
(define-record person [name "Name" (text-value #:validate (lambda (s) (and (string=? s "") "Whose copy is it?")))])

;; ---- meeting --------------------------------------------------------------------------------------------

(define (steps-words n) (if (= n 1) "1 step" (format "~a steps" n)))
(define (disagree-words d)
  (define n (length (signal-peek (desk-conflicts d))))
  (cond [(= n 0) "The copies agree."] [(= n 1) "One thing was changed in both."] [else (format "~a things were changed in both." n)]))
;; Both copies get what the other has, as when two Notes servers replicate
(define (bring-together! a b)
  (define-values (sa sb) (values (desk-now (copy-desk a)) (desk-now (copy-desk b))))
  (define-values (to-a to-b) (values (new-steps sa sb) (new-steps sb sa)))
  (show-store! (copy-desk a) (merge-stores sa sb))
  (show-store! (copy-desk b) (merge-stores sb sa))
  (define (tell! c other in out) (signal-set! (copy-news c) (format "~a came from ~a's copy, ~a went there. ~a" (steps-words in) (desk-author (copy-desk other)) (steps-words out) (disagree-words (copy-desk c)))))
  (tell! a b to-a to-b)
  (tell! b a to-b to-a))
;; A copy that came as a file, by mail or on a stick
(define (bring-in! c s name)
  (define d (copy-desk c))
  (define n (new-steps (desk-now d) s))
  (show-store! d (merge-stores (desk-now d) s))
  (signal-set! (copy-news c) (format "~a came from ~a. ~a" (steps-words n) name (disagree-words d))))

;; ---- the panel at the side ------------------------------------------------------------------------------

(define (disagreements d)
  (signal-view (computed (lambda () (cons (signal-ref (desk-store d)) (signal-ref (desk-conflicts d)))) ) #:align-self 'stretch
    (lambda (now)
      (define s (car now))
      (column #:gap 12 #:align 'stretch
              (text "Changed in both copies" #:font 'body-strong)
              (if (null? (cdr now)) (text "Nothing to choose." #:style-class 'secondary) #f)
              (for/list ([c (in-list (cdr now))])
                (define there? (store-thing s (conflict-id c)))
                (column #:gap 6 #:align 'stretch #:key (list (conflict-id c) (conflict-field c))
                        (text (if (and there? (conflict-table s c)) (text-link (conflict-title s c) (lambda () (go-to! d (conflict-id c)))) (conflict-title s c)) #:wrap? #t)
                        (for/list ([v (in-list (conflict-versions c))])
                          (row #:gap 8 #:align 'center
                               (column #:grow 1 #:align 'stretch
                                       (text (version-words s c v) #:wrap? #t)
                                       (text (format "~a, ~a" (version-author v) (clock-text (version-time v))) #:style-class 'secondary #:font 'caption))
                               (button "Keep" #:name (format "Keep ~a, by ~a" (version-words s c v) (version-author v)) #:action (lambda () (settle! d c v)))))))))))

(define shown-steps 12)
;; Also of a record that was removed
(define (name-of s id)
  (define table (store-value s id 'table))
  (define fields (if (string? table) (table-fields s table) '()))
  (define words (if (pair? fields) (value-text s (first fields) (store-value s id (field-key (first fields)))) ""))
  (if (string=? words "") "Untitled" words))
(define (last-steps d)
  (define refused (signal #f))          ; the store in which a step could not be taken back, and why
  (define problem (signal-map (lambda (r s) (and r (eq? (car r) s) (cdr r))) refused (desk-store d)))
  (column #:gap 8 #:align 'stretch
          (text "What was done" #:font 'body-strong)
          (text (signal-map (lambda (p) (or p "")) problem) #:foreground 'caution #:wrap? #t #:live 'polite #:visible? (signal-map string? problem))
          (signal-view (desk-store d)
            (lambda (s)
              ;; by the clock here, since a person looks for "yesterday". What follows from what never goes by a clock.
              (define steps (sort (filter (lambda (x) (not (string=? "" (step-label x)))) (store-steps s)) > #:key step-time))
              (column #:gap 8 #:align 'stretch
                      (for/list ([x (in-list (take steps (min shown-steps (length steps))))])
                        (define about (findf (lambda (id) (eq? 'record (store-value s id 'kind))) (map change-id (step-changes x))))
                        (define only? (and about (andmap (lambda (c) (equal? about (change-id c))) (step-changes x))))
                        (row #:gap 8 #:align 'center
                             (column #:grow 1 #:align 'stretch
                                     (text (if only? (format "~a: ~a" (name-of s about) (step-label x)) (step-label x)))
                                     (text (format "~a, ~a" (step-author x) (clock-text (step-time x))) #:style-class 'secondary #:font 'caption))
                             (icon-button 'arrow-undo #:name (format "Take back ~a" (step-label x)) #:enabled? (step-standing? s x)
                                          #:action (lambda () (define wrong (take-back! d x)) (signal-set! refused (and wrong (cons (desk-now d) wrong))))))))))))

(define (copy-view d news more)
  (column
   (column #:padding 8 #:align 'stretch #:visible? (signal-map string? news)
           (info-bar (signal-map (lambda (n) (or n "")) news) #:on-dismiss (lambda () (signal-set! news #f))))
   (desk-view d #:more more
              #:aside (scroll-area #:width 300 (column #:padding 16 #:gap 24 #:align 'stretch (disagreements d) (last-steps d))))))

;; ---- a window -------------------------------------------------------------------------------------------

(define (open-copy start author #:by [by "Product"] #:file [path #f])
  (define d (make-desk start #:author author #:by by))
  (define news (signal #f))
  (define file
    (document (desk-store d) #:new sample-store #:read read-store #:write write-store! #:show! (lambda (s) (signal-set! news #f) (show-store! d s)) #:same? store-same?
              #:file-name (format "Register of ~a.json" author) #:filters '(("Registers" ("json")))
              ;; what is in the file may be read by others, so typing goes on in a step of its own
              #:on-saved (lambda (_) (signal-update! (desk-round d) add1))))
  (define c (copy d file news #f))
  (define others (signal-map (lambda (all) (remq c all)) open-copies))
  (define meet
    (action 'meet "Bring the Copies &Together" #:icon 'arrow-sync #:keys '((meta shift #\b))
            #:enabled? (signal-map (lambda (o) (if (pair? o) #t (off-because "No other copy is open"))) others)
            #:run (lambda () (for ([o (in-list (signal-peek others))]) (bring-together! c o)))))
  (define from-file
    (action 'from-file "Bring In a &File…"
            #:run (lambda ()
                    (choose-file (copy-window c) 'open #:filters '(("Registers" ("json")))
                                 (lambda (paths)
                                   (when paths
                                     (define s (with-handlers ([exn:fail? (lambda (e) (signal-set! news (exn-message e)) #f)]) (read-store (first paths))))
                                     (when s (bring-in! c s (let-values ([(_folder name _dir?) (split-path (first paths))]) (path->string name))))))))))
  (define another
    (action 'another "Open a &Copy for Somebody…"
            #:run (lambda () (ask-for-record! (copy-window c) person-record #:title "Whose copy?" #:done "Open" #:on-answer (lambda (p) (when p (open-copy (store-fork (desk-now d)) (person-name p) #:by by)))))))
  (define bar
    (let ([as (desk-actions d)])
      (apply menu-bar (append (list (bar-menu "&File" (document-menu file))) (desk-menus d as) (list (bar-menu "&Copies" meet from-file menu-separator another))))))
  (define w
    (open-document-window file (copy-view d news (list meet)) #:width 1180 #:height 760
                          #:on-activate (lambda (front?) (when front? (set-menu-bar! bar)))
                          #:on-close (lambda () (signal-update! open-copies (lambda (all) (remq c all))))))
  (set-copy-window! c w)
  (set-menu-bar! bar)
  (signal-update! open-copies (lambda (all) (append all (list c))))
  (when path (document-open! file path))
  c)

(module+ main
  (require racket/cmdline)
  (define who (car people))
  (define path (command-line #:program "two-copies" #:once-each [("--as") name "Whose copy it is" (set! who name)] #:args ([file #f]) file))
  (set-app-name! "Two Copies")
  (call-now (lambda ()
              (cond [path (void (open-copy (sample-store) who #:file path))]
                    [else (define-values (office laptop) (sample-apart))
                          (open-copy laptop (cadr people))
                          (void (open-copy office (car people)))])))
  (wait-for-windows))
