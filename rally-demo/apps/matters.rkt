#lang racket/base
;; Matters and their deadlines, in files: a whole application made by `app` (rally/app). What it is about, how a file has it, what a person can
;; do and what the window shows are here. Undo by name, New, Open, Save, recovery after a crash, the menus and several windows come with `app`.
;;
;;   racket rally-demo/apps/matters.rkt [file ...]
;;
;; The file is JSON. It has the matters alone, and not what they were before: see #:steps? in the manual.
(module configure-runtime racket/base (require "../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/list json
         "../../rally/main.rkt" "../../rally/app.rkt" "../../rally/objects.rkt" "../../rally/forms.rkt" "../../rally/documents.rkt")
(provide (contract-out [matters app?] [struct matter ([id exact-positive-integer?] [title string?] [due string?] [open? boolean?])]))

;; The value is a hash: a matter's number -> the matter
(struct matter (id title due open?) #:transparent)
(define (put all m) (hash-set all (matter-id m) m))
(define (in-order all) (sort (hash-values all) string<? #:key matter-due))

;; ---- its files --------------------------------------------------------------------------------------
(define (write-matters all path)
  (write-file! path (lambda (out) (write-json (for/list ([m (in-list (in-order all))]) (hasheq 'title (matter-title m) 'due (matter-due m) 'open (matter-open? m))) out #:indent 2))))
(define (read-matters path)
  (define v (call-with-input-file path read-json))
  (define (right? h) (and (hash? h) (string? (hash-ref h 'title #f)) (string? (hash-ref h 'due #f)) (boolean? (hash-ref h 'open #t))))
  (unless (and (list? v) (andmap right? v)) (error "It is not a file of matters."))
  (for/hash ([h (in-list v)] [id (in-naturals 1)]) (values id (matter id (hash-ref h 'title) (hash-ref h 'due) (hash-ref h 'open #t)))))

;; ---- what a person can do ---------------------------------------------------------------------------
(define matter-kind (kind 'matter matter? #:label matter-title #:key matter-id #:find (find-in-work (lambda (all id) (hash-ref all id #f)))))
(define one (list (need matter-kind "Which matter?")))
(define a-day (text-value #:validate (lambda (s) (and (not (regexp-match? #px"^\\d{4}-\\d\\d-\\d\\d$" s)) "Year-month-day, as 2027-01-15"))))
(define commands
  (list (change-command 'new "&New Matter\u2026" #:icon 'add #:help "Adds a matter with its deadline."
                        #:takes (list (value-need 'title "What is it called?" (text-value)) (value-need 'due "Until when?" a-day))
                        (lambda (all title due) (put all (matter (add1 (apply max 0 (hash-keys all))) title due #t))))
        (change-command 'close "&Close Matter" #:takes one #:keys '((meta #\k)) #:help "Closes a matter."
                        #:enabled? (lambda (m) (or (matter-open? m) (off-because "It is closed already")))
                        (lambda (all m) (put all (struct-copy matter m [open? #f]))))
        (change-command 'put-off "&Put Off\u2026" #:help "Gives a matter another deadline." #:takes (list (first one) (value-need 'due "Until when?" a-day))
                        (lambda (all m due) (put all (struct-copy matter m [due due]))))
        (change-command 'delete "&Delete Matter" #:icon 'delete #:takes one #:help "Deletes a matter."
                        (lambda (all m) (hash-remove all (matter-id m))))))

;; ---- what it shows ----------------------------------------------------------------------------------
(define (view o)
  (column #:grow 1 #:padding 12 #:gap 8
          (list-view #:grow 1 #:name "Matters" #:columns '(("Matter" #f) ("Until" 100) ("" 70)) #:empty "No matters yet: New Matter in the menu Commands makes one"
                     #:source (signal-map (lambda (all) (list-source (in-order all) #:key matter-id #:label matter-title
                                                                     #:cells (lambda (m) (list (matter-due m) (if (matter-open? m) "" "Closed")))))
                                          (opened-value o)))
          (text (signal-map (lambda (all) (format "~a open" (count matter-open? (hash-values all)))) (opened-value o)) #:style-class 'secondary)))

(define matters
  (app "Matters" #:id "org.example.matters" #:start hash #:commands commands #:view view
       #:keep (in-files #:read read-matters #:write write-matters #:filters '(("Matters" ("*.json"))))))

(module+ main
  (require racket/cmdline)
  (void (app-run matters (command-line #:program "matters" #:args files files))))
