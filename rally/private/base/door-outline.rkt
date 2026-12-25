#lang racket/base
;; A window's tree as text a person or a model reads (layer 0; docs/DESIGN.md §13.6, rally #441): what the door sends, a line for each
;; node that says something. The prompt (entry/prompt.rkt) and Claude's tools (rally/door-mcp) both show it, so they see the same.
;;
;;   (tree-outline node #:role r #:name n #:most lines)   node: a hash as the door has it (door-link.rkt's door-tree)
;;       window “Notes” 3
;;         text-input “Title” 7 = "Groceries" [focused] (focus, set-value)
;;       the role, the name, the id, the value, the states and the actions. A group with no name and nothing to do is left out,
;;       and what is in it moves up. #:role and #:name: only the nodes that match, each on a line of its own, name as a part
;;       of it in any case. #:most: how many lines at the most; the last then says how many there are more
;;   (node-line node)       that line of one node
;;   (find-nodes node #:role r #:name n)   those nodes, in tree order
(require racket/contract/base racket/list racket/string)
(define word/c (or/c #f string?))
(provide
 (contract-out
  [tree-outline (->* (hash?) (#:role word/c #:name word/c #:most exact-positive-integer?) string?)]
  [node-line (-> hash? string?)]
  [find-nodes (->* (hash?) (#:role word/c #:name word/c) (listof hash?))]))

(define (short s [most 200])
  (if (> (string-length s) most) (string-append (substring s 0 most) "\u2026") s))
;; On one line: a name or a value is the program's, and may hold anything
(define (one-line s) (string-replace (string-replace (short s) "\r" "\\r") "\n" "\\n"))
(define (text n key) (let ([v (hash-ref n key #f)]) (and (string? v) (not (string=? v "")) v)))
(define (words n key) (filter string? (let ([v (hash-ref n key '())]) (if (list? v) v '()))))
(define (children n) (filter hash? (let ([v (hash-ref n 'children '())]) (if (list? v) v '()))))

(define (node-line n)
  (define name (text n 'name))
  (define value (hash-ref n 'value #f))
  (define states (words n 'states))
  (define actions (words n 'actions))
  (string-append
   (or (text n 'role) "?")
   (if name (format " “~a”" (one-line name)) "")
   (format " ~a" (hash-ref n 'id "?"))
   (cond [(and (string? value) (not (equal? value name))) (format " = ~s" (short value))] [(real? value) (format " = ~a" value)] [else ""])
   (if (pair? states) (format " [~a]" (string-join states ", ")) "")
   (if (pair? actions) (format " (~a)" (string-join actions ", ")) "")))

(define (says-something? n)
  (or (text n 'name) (string? (hash-ref n 'value #f)) (real? (hash-ref n 'value #f)) (pair? (words n 'actions)) (pair? (words n 'states))
      (not (member (text n 'role) '("group" "generic-container")))))

(define (find-nodes n #:role [role #f] #:name [name #f])
  (define wanted (and name (string-foldcase name)))
  (let walk ([n n])
    (append (if (and (or (not role) (equal? role (text n 'role)))
                     (or (not wanted) (let ([own (text n 'name)]) (and own (string-contains? (string-foldcase own) wanted)))))
                (list n) '())
            (append-map walk (children n)))))

(define (tree-outline top #:role [role #f] #:name [name #f] #:most [most 400])
  (define lines
    (if (or role name)
        (map node-line (find-nodes top #:role role #:name name))
        (let walk ([n top] [depth 0])
          (define says? (says-something? n))
          (append (if says? (list (string-append (make-string (* 2 depth) #\space) (node-line n))) '())
                  (append-map (lambda (k) (walk k (if says? (add1 depth) depth))) (children n))))))
  (cond [(null? lines) (if (or role name) "nothing in the window is that" "the window is empty")]
        [(> (length lines) most)
         (string-join (append (take lines most) (list (format "\u2026 and ~a more" (- (length lines) most)))) "\n")]
        [else (string-join lines "\n")]))

(module+ test
  (require rackunit)
  (define tree
    (hasheq 'id 1 'role "group" 'name 'null 'value 'null 'states '() 'actions '()
            'children (list (hasheq 'id 2 'role "button" 'name "Save all" 'states '("focused") 'actions '("focus" "press") 'children '())
                            (hasheq 'id 3 'role "text-field" 'name "Ti\ntle" 'value "a \"b\"" 'states '() 'actions '() 'children '()))))
  (check-equal? (tree-outline tree) "button “Save all” 2 [focused] (focus, press)\ntext-field “Ti\\ntle” 3 = \"a \\\"b\\\"\"")
  (check-equal? (tree-outline tree #:name "SAVE") "button “Save all” 2 [focused] (focus, press)")
  (check-equal? (tree-outline tree #:role "button" #:name "x") "nothing in the window is that")
  (check-equal? (tree-outline tree #:most 1) "button “Save all” 2 [focused] (focus, press)\n… and 1 more"))
