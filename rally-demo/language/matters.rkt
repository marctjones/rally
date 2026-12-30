#lang rally
;; Matters and their deadlines, in files: a whole application in the language. `kept` is what the window keeps: with undo by name, New, Open,
;; Save and recovery after a crash. rally-demo/apps/matters.rkt is the same in plain Racket.
;;
;;   racket rally-demo/language/matters.rkt [file ...]
(require (only-in rally/forms text-value))

(struct matter (id title due open?) #:prefab)      ; #:prefab, so that a file can have it as it is
(define (put all m) (hash-set all (matter-id m) m))
(define (in-order all) (sort (hash-values all) string<? #:key matter-due))
(define a-day (text-value #:validate (lambda (s) (and (not (regexp-match? #px"^\\d{4}-\\d\\d-\\d\\d$" s)) "Year-month-day, as 2027-01-15"))))

(window "Matters" #:id "org.example.matters" #:files '(("Matters" ("*.matters")))
  (kept all (hash))                                ; a matter's number -> the matter
  (define a-matter (kind 'matter matter? #:label matter-title #:key matter-id #:find (lambda (id _) (hash-ref all id #f))))

  (command (new [title (text-value) "What is it called?"] [due a-day "Until when?"]) "&New Matter…" #:icon 'add
    (set! all (put all (matter (add1 (apply max 0 (hash-keys all))) title due #t))))
  (command (close [m a-matter "Which matter?"]) "&Close Matter" #:keys '((meta #\k))
           #:enabled? (or (matter-open? m) (off-because "It is closed already"))
    (set! all (put all (struct-copy matter m [open? #f]))))
  (command (put-off [m a-matter "Which matter?"] [due a-day "Until when?"]) "&Put Off…"
    (set! all (put all (struct-copy matter m [due due]))))
  (command (delete [m a-matter "Which matter?"]) "&Delete Matter" #:icon 'delete
    (set! all (hash-remove all (matter-id m))))

  (column #:grow 1 #:padding 12 #:gap 8
    (list-view #:grow 1 #:name "Matters" #:columns '(("Matter" #f) ("Until" 100) ("" 70))
               #:empty "No matters yet: New Matter in the menu Commands makes one"
               #:source (list-source (in-order all) #:key matter-id #:label matter-title
                                     #:cells (lambda (m) (list (matter-due m) (if (matter-open? m) "" "Closed")))))
    (text (format "~a open" (count matter-open? (hash-values all))) #:style-class 'secondary)))
