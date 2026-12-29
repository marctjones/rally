#lang racket/base
;; Expenses, a small racket/gui program after its move to Rally. rally/scribblings/coming-from.scrbl shows both.
(require racket/string
         "../../rally/main.rkt" "../../rally/documents.rkt")
(provide open-expenses)

(struct expense (id what amount) #:transparent)
(define (amount-text n) (number->text n 2))
(define (total-text all)
  (format "Total ~a" (amount-text (apply + (map expense-amount all)))))

(define (open-expenses)
  ;; ---- the state ----
  (define expenses (signal '()))
  (define chosen (signal #f))        ; the id of the chosen expense, or #f
  (define what (signal ""))
  (define amount (signal 0))

  ;; ---- what can be done ----
  (define (add!)
    (with-transaction
      (signal-update! expenses
                      (lambda (all)
                        (append all (list (expense (gensym) (string-trim (signal-peek what)) (signal-peek amount))))))
      (signal-set! what "")
      (signal-set! amount 0)))
  (define (delete!)
    (define id (signal-peek chosen))
    (with-transaction
      (signal-update! expenses (lambda (all) (filter (lambda (e) (not (eq? (expense-id e) id))) all)))
      (signal-set! chosen #f)))
  (define (save!)
    (choose-file window 'save #:title "Save the expenses" #:name "expenses.txt"
                 (lambda (paths)     ; later, or #f when the person cancels
                   (when paths
                     (write-file! (car paths)
                                  (lambda (out)
                                    (for ([e (in-list (signal-peek expenses))])
                                      (fprintf out "~a\t~a\n" (expense-what e) (amount-text (expense-amount e))))))))))
  (define add (action 'add "&Add" #:enabled? (signal-map positive? amount) #:run add!))
  (define delete (action 'delete "&Delete" #:enabled? (signal-map symbol? chosen) #:run delete!))
  (define save (action 'save "&Save As..." #:keys '((meta #\s)) #:run save!))

  ;; ---- what is shown ----
  (define fields
    (row #:gap 8 #:align 'center
         (text-field what #:grow 1 #:name "For" #:placeholder "For"
                     #:on-change (lambda (new) (signal-set! what new)))
         (number-field amount #:name "Amount" #:min 0 #:decimals 2
                       #:on-change (lambda (new) (signal-set! amount new)))
         (button #:action add)))
  (define rows
    (list-view #:grow 1 #:name "Expenses" #:columns '(("For" #f) ("Amount" 100))
               #:source (signal-map (lambda (all)
                                      (list-source all #:key expense-id #:label expense-what
                                                   #:cells (lambda (e) (list (amount-text (expense-amount e))))))
                                    expenses)
               #:selected chosen
               #:on-select (lambda (e) (signal-set! chosen (and e (expense-id e))))))
  (define window
    (open-window (column #:padding 12 #:gap 8
                         fields
                         rows
                         (row #:gap 8 #:align 'center
                              (text (signal-map total-text expenses) #:grow 1)
                              (button #:action delete)))
                 #:title "Expenses" #:width 420 #:height 420))
  (set-menu-bar! (menu-bar (bar-menu "&File" save)
                           (bar-menu "&Edit" (edit-menu))))
  window)

(module+ main
  (set-app-name! "Expenses")
  (void (call-now open-expenses))
  (wait-for-windows))
