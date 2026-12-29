#lang racket/base
;; What a diagram shows (layer 2; docs/DESIGN.md section 11, "Diagrams"; rally #642): a program's things and what each leads to.
;;
;;   (diagram-source things joined #:label ~a #:key values #:detail #:icon #:shape #:color #:presents)
;;       things   a list. The parts are these and all that is reached from them, each once by its key: the first one found counts
;;       joined   thing -> what it leads to: a list of things, or of diagram-links for lines that say something
;;       #:detail thing -> a second, smaller line under the label, or #f; #:icon thing -> an icon's name or #f
;;       #:shape  thing -> 'box 'round 'ellipse 'diamond; #:color thing -> a color for the part's ground, or #f for the theme's
;;       #:presents thing -> what it stands for, for menus, commands and asking (rally #647)
;;   (diagram-link thing #:label #f #:dashed? #f #:arrow? #t)
;;
;;   (source-graph s) -> graph     what they are now: (graph parts links index), a vector of part, a vector of link and key -> index
(require "../base/contract.rkt" racket/format (only-in "../drawing/color.rkt" color/c))
(define shape/c (or/c 'box 'round 'ellipse 'diamond))
(define ((always v) _) v)
(provide
 shape/c diagram-source? diagram-link?
 (rename-out [diagram-source*-key source-key-of])
 (struct-out part) (struct-out link) (struct-out graph)
 (contract-out
  [diagram-source (->* (list? (-> any/c list?))
                       (#:label (-> any/c any/c) #:key (-> any/c any/c) #:detail (-> any/c any/c) #:icon (-> any/c any/c)
                        #:shape (-> any/c any/c) #:color (-> any/c any/c) #:presents (-> any/c any/c))
                       diagram-source?)]
  [diagram-link (->* (any/c) (#:label (or/c #f string?) #:dashed? boolean? #:arrow? boolean?) diagram-link?)]
  [source-graph (-> diagram-source? graph?)]))

(struct diagram-source* (things joined label key detail icon shape color presents))
(define diagram-source? diagram-source*?)
(define (diagram-source things joined #:label [label ~a] #:key [key values] #:detail [detail (always #f)] #:icon [icon (always #f)]
                        #:shape [shape (always 'box)] #:color [color (always #f)] #:presents [presents values])
  (diagram-source* things joined label key detail icon shape color presents))
(struct diagram-link* (to label dashed? arrow?))
(define diagram-link? diagram-link*?)
(define (diagram-link to #:label [label #f] #:dashed? [dashed? #f] #:arrow? [arrow? #t]) (diagram-link* to label dashed? arrow?))

(struct part (thing key label detail icon shape color presents) #:transparent)
(struct link (from to label dashed? arrow?) #:transparent)     ; from, to: indices of parts
(struct graph (parts links index))

;; What a procedure of the program's gave, looked at where it comes in, so that a wrong one is named here
(define (checked what ok? expected thing v)
  (unless (ok? v)
    (raise-arguments-error 'diagram-source (format "~a did not give ~a" what expected) "thing" thing "it gave" v))
  v)
(define (string-or-none? v) (or (not v) (string? v)))

(define (source-graph s)
  (define (part-of thing k)
    (part thing k
          (checked "#:label" string? "a string" thing ((diagram-source*-label s) thing))
          (checked "#:detail" string-or-none? "a string or #f" thing ((diagram-source*-detail s) thing))
          (checked "#:icon" (lambda (v) (or (not v) (symbol? v))) "an icon's name or #f" thing ((diagram-source*-icon s) thing))
          (checked "#:shape" shape/c "'box, 'round, 'ellipse or 'diamond" thing ((diagram-source*-shape s) thing))
          (checked "#:color" (lambda (v) (or (not v) (color/c v))) "a color or #f" thing ((diagram-source*-color s) thing))
          ((diagram-source*-presents s) thing)))
  (define index (make-hash))
  (define parts '())
  ;; -> the part's index, and whether it is new
  (define (found! thing)
    (define k ((diagram-source*-key s) thing))
    (define known (hash-ref index k #f))
    (cond [known (values known #f)]
          [else (define i (hash-count index))
                (hash-set! index k i)
                (set! parts (cons (part-of thing k) parts))
                (values i #t)]))
  (define links '())
  ;; the things given first, in their order, then what they lead to, one step further each time
  (let loop ([now (for*/list ([t (in-list (diagram-source*-things s))]
                              [i (in-value (let-values ([(i new?) (found! t)]) (and new? i)))] #:when i)
                    (cons i t))])
    (unless (null? now)
      (define next '())
      (for ([p (in-list now)])
        (for ([j (in-list (checked "what gives the things joined" list? "a list" (cdr p) ((diagram-source*-joined s) (cdr p))))])
          (define l (if (diagram-link? j) j (diagram-link j)))
          (define-values (i new?) (found! (diagram-link*-to l)))
          (when new? (set! next (cons (cons i (diagram-link*-to l)) next)))
          (set! links (cons (link (car p) i (diagram-link*-label l) (diagram-link*-dashed? l) (diagram-link*-arrow? l)) links))))
      (loop (reverse next))))
  (graph (list->vector (reverse parts)) (list->vector (reverse links)) index))

(module+ test
  (require rackunit)
  (define next (hash 'a '(b c) 'b '(d) 'c (list (diagram-link 'd #:label "then"))  'd '(a)))
  (define g (source-graph (diagram-source '(a) (lambda (t) (hash-ref next t '())))))
  (check-equal? (map part-key (vector->list (graph-parts g))) '(a b c d) "all that is reached, each once")
  (check-equal? (for/list ([l (in-vector (graph-links g))]) (list (link-from l) (link-to l) (link-label l)))
                '((0 1 #f) (0 2 #f) (1 3 #f) (2 3 "then") (3 0 #f)))
  (check-exn #rx"#:label did not give a string" (lambda () (source-graph (diagram-source '(a) (lambda (_) '()) #:label (lambda (_) 5))))))
