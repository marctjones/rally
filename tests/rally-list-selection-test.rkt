#lang racket/base
;; Choosing several rows of a list or a tree (rally #218).
(require rackunit racket/list racket/set
         "../drag.rkt" "../element.rkt" "../root.rkt" "../layout.rkt" "../signal.rkt" "../keys.rkt" "../items.rkt" "../item-source.rkt"
         "../accessibility.rkt" "../action.rkt" "../elements/list-view.rkt" "../elements/text.rkt" "../host/headless.rkt" "../theme/default.rkt")

(define (press! hl x y . mods)
  (root-pointer! (headless-root hl) 'pointer-down x y #:mods mods)
  (root-pointer! (headless-root hl) 'pointer-up x y #:mods mods)
  (void (headless-frame! hl)))
(define (row-y i) (+ (* i 20) 10))
;; A list of several over a to f, with any other keywords of list-view.
(define make
  (make-keyword-procedure
   (lambda (kws vals)
     (define heard '())
     (define given (map cons kws vals))
     (define all (sort (append (if (assq '#:source given) '() (list (cons '#:source (list-source '(a b c d e f)))))
                               (list (cons '#:row-height 20) (cons '#:grow 1) (cons '#:selection 'many)
                                     (cons '#:on-select-keys (lambda (keys) (set! heard (cons keys heard)))))
                               given)
                       keyword<? #:key car))
     (define el (keyword-apply list-view (map car all) (map cdr all) '()))
     (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
     (values el hl (lambda () (if (null? heard) #f (car heard)))))))
(define (chosen el) (sort (set->list (property el 'selected-keys)) symbol<?))
(define-syntax-rule (on-mac body ...) (parameterize ([current-key-os 'macosx]) body ...))

(test-case "a click chooses one row; the shortcut modifier adds and takes away; Shift chooses from the anchor"
  (on-mac
   (define-values (el hl last-heard) (make))
   (press! hl 40 (row-y 1))
   (check-equal? (chosen el) '(b))
   (check-equal? (property el 'selected) 'b)
   (press! hl 40 (row-y 3) 'meta)
   (check-equal? (chosen el) '(b d))
   (check-equal? (property el 'selected) 'd "the row last pressed is the current one")
   (press! hl 40 (row-y 1) 'meta)
   (check-equal? (chosen el) '(d))
   (press! hl 40 (row-y 5) 'shift)                 ; from b, the row last added or taken away, as the systems have it
   (check-equal? (chosen el) '(b c d e f))
   (press! hl 40 (row-y 2) 'shift)                 ; the anchor stays: another range replaces the first
   (check-equal? (chosen el) '(b c))
   (check-equal? (last-heard) (set 'b 'c))
   (press! hl 40 (row-y 0))
   (check-equal? (chosen el) '(a))))

(test-case "the keyboard: an arrow chooses one row, Shift with one a range, Space adds or takes away, the shortcut with A all"
  (on-mac
   (define-values (el hl last-heard) (make #:source (list-source '(a b c d e f) #:enabled? (lambda (x) (not (eq? x 'e))))))
   (root-focus! (headless-root hl) el)
   (headless-key! hl 'down) (headless-key! hl 'down)
   (check-equal? (chosen el) '(b))
   (headless-key! hl 'down #:mods '(shift)) (headless-key! hl 'down #:mods '(shift))
   (check-equal? (chosen el) '(b c d))
   (headless-key! hl 'up #:mods '(shift))
   (check-equal? (chosen el) '(b c))
   (headless-key! hl 'end #:mods '(shift))
   (check-equal? (chosen el) '(b c d f) "a row that cannot be chosen is not among them")
   (headless-key! hl #\space)
   (check-equal? (chosen el) '(b c d))
   (check-equal? (property el 'selected) 'f)
   (headless-key! hl #\a #:mods '(meta))
   (check-equal? (chosen el) '(a b c d f))
   (headless-key! hl 'home)
   (check-equal? (chosen el) '(a))))

(test-case "a controlled set changes only when the application sets it"
  (on-mac
   (define keys (signal (set 'b)))
   (define asked '())
   (define el (list-view #:row-height 20 #:grow 1 #:selection 'many #:source (list-source '(a b c))
                         #:selected-keys keys #:on-select-keys (lambda (ks) (set! asked (cons ks asked)))))
   (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
   (press! hl 40 (row-y 2) 'meta)
   (check-equal? asked (list (set 'b 'c)))
   (check-equal? (chosen el) '(b))
   (signal-set! keys (set 'b 'c))
   (headless-frame! hl)
   (check-equal? (chosen el) '(b c))))

(test-case "what is told: the list can have several chosen, each chosen row is selected, and a row's element hears it"
  (on-mac
   (define-values (el hl last-heard)
     (make #:row (lambda (item selected?) (text (format "~a~a" item (if selected? "!" ""))))))
   (press! hl 40 (row-y 0)) (press! hl 40 (row-y 2) 'meta)
   (define tree (accessibility-tree el))
   (check-true (and (memq 'multi-selectable (fourth tree)) #t))
   (check-equal? (for/list ([r (in-list (fifth tree))] #:when (memq 'selected (fourth r))) (second r)) '("a" "c"))
   (check-equal? (for/list ([k (in-list (element-children el))]) (property k 'text)) '("a!" "b" "c!" "d" "e" "f"))))

(test-case "a press on one of several chosen rows keeps them, so that they can all be dragged; its click chooses the one"
  (on-mac
   (define dragged #f)
   (define-values (el hl last-heard)
     (make #:drag-row (lambda (item)
                        (set! dragged (if (set-member? (property el 'selected-keys) item) (chosen el) (list item)))
                        (drag (drag-data #:value dragged)))))
   (press! hl 40 (row-y 1)) (press! hl 40 (row-y 3) 'shift)
   (check-equal? (chosen el) '(b c d))
   (headless-down! hl 40 (row-y 2)) (headless-move! hl 52 (row-y 2))
   (check-equal? dragged '(b c d))
   (headless-up! hl 52 (row-y 2))
   (check-equal? (chosen el) '(b c d) "a drag is no click")
   (root-pointer! (headless-root hl) 'pointer-down 40 (row-y 2))
   (check-equal? (chosen el) '(b c d))
   (root-pointer! (headless-root hl) 'pointer-up 40 (row-y 2))
   (check-equal? (chosen el) '(c))))

(test-case "a list of one is as before: no set, and the properties of several do nothing"
  (define el (list-view #:row-height 20 #:grow 1 #:source (list-source '(a b c))))
  (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
  (press! hl 40 (row-y 1) 'shift)
  (check-equal? (property el 'selected) 'b)
  (check-true (set-empty? (property el 'selected-keys)))
  (check-false (memq 'multi-selectable (fourth (accessibility-tree el)))))

(test-case "in a tree a range is the rows that show between the two"
  (on-mac
   (define kids (hasheq 'a '(a1 a2) 'b '(b1)))
   (define-values (el hl last-heard)
     (make #:source (tree-source '(a b) (lambda (it) (hash-ref kids it '()))) #:expanded (hash 'a #t)))
   (press! hl 60 (row-y 1)) (press! hl 60 (row-y 3) 'shift)
   (check-equal? (chosen el) '(a1 a2 b))))

(test-case "a set the application changes reaches the rows' elements"
  (define keys (signal (set)))
  (define el (list-view #:row-height 20 #:grow 1 #:selection 'many #:source (list-source '(a b c)) #:selected-keys keys
                        #:row (lambda (item selected?) (text (format "~a~a" item (if selected? "!" ""))))))
  (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
  (signal-set! keys (set 'a 'c))
  (headless-frame! hl)
  (check-equal? (for/list ([k (in-list (element-children el))]) (property k 'text)) '("a!" "b" "c!")))

(test-case "elsewhere the shortcut modifier is Control"
  (parameterize ([current-key-os 'windows])
    (define-values (el hl last-heard) (make))
    (press! hl 40 (row-y 0)) (press! hl 40 (row-y 2) 'control)
    (check-equal? (chosen el) '(a c))
    (press! hl 40 (row-y 4) 'meta)
    (check-equal? (chosen el) '(e) "the other key is no modifier of the choice")
    (root-focus! (headless-root hl) el)
    (headless-key! hl #\a #:mods '(control))
    (check-equal? (length (chosen el)) 6)))

(test-case "Shift with nothing chosen yet ranges from the current row; in a tree Shift with Right goes on choosing"
  (on-mac
   (define kids (hasheq 'a '(a1 a2)))
   (define-values (el hl last-heard)
     (make #:source (tree-source '(a b) (lambda (it) (hash-ref kids it '()))) #:expanded (hash 'a #t) #:selected 'a))
   (root-focus! (headless-root hl) el)
   (headless-key! hl 'right #:mods '(shift))          ; an open branch: to its first child
   (check-equal? (chosen el) '(a a1))
   (headless-key! hl 'down #:mods '(shift))
   (check-equal? (chosen el) '(a a1 a2))
   ;; closing the branch hides two chosen rows: the list takes nothing away, and the branch is the current row
   (list-view-expand! el 'a #f)
   (headless-frame! hl)
   (check-equal? (chosen el) '(a a1 a2))
   (check-equal? (property el 'selected) 'a)))

(test-case "a press on a chosen row that is let go on another row chooses neither alone"
  (on-mac
   (define-values (el hl last-heard) (make))
   (press! hl 40 (row-y 1)) (press! hl 40 (row-y 3) 'shift)
   (root-pointer! (headless-root hl) 'pointer-down 40 (row-y 2))
   (root-pointer! (headless-root hl) 'pointer-move 42 (row-y 3))
   (root-pointer! (headless-root hl) 'pointer-up 42 (row-y 3))
   (check-equal? (chosen el) '(b c d))))

(test-case "Select All from a menu reaches a list of several, and no other"
  (on-mac
   (define-values (el hl last-heard) (make))
   (root-focus! (headless-root hl) el)
   (check-equal? (root-edits (headless-root hl)) (hasheq 'select-all #t))
   (root-perform! (headless-root hl) (action 'select-all "Select All" #:run void #:edit 'select-all))
   (check-equal? (length (chosen el)) 6)
   (define one (list-view #:row-height 20 #:grow 1 #:source (list-source '(a))))
   (define hl1 (make-headless (column one) #:width 200 #:height 200 #:theme light-theme))
   (root-focus! (headless-root hl1) one)
   (check-equal? (root-edits (headless-root hl1)) (hasheq))))

(test-case "a menu or a list with separators refuses several"
  (check-exn #rx"#:selection 'many is for a list or a tree"
             (lambda ()
               (make-headless (column (list-view #:role 'menu #:selection 'many #:source (list-source '(a b))))
                              #:width 200 #:height 200 #:theme light-theme))))
