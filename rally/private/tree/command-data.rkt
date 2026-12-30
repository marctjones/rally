#lang racket/base
;; A command reached with plain data (layer 1; rally #706): from a script, or a request at the door, which have no thing to point at. What it takes is
;; declared already: a thing of a kind by its key (kind.rkt), and a record by its parts.
;;
;;   (command-inputs c)       an input for each: its name, what it is called, whether it may be left out, and, for a thing, its kind. A command that takes
;;                            something which only a test tells has no such form. That is an error here, so a program hears of it when it starts
;;   (command-schema c)       the same as a JSON schema of an object, in the words that a door checks (base/door-own.rkt)
;;   (command-run-with c place h)     h: name -> data. What command-run-on gives. What is wrong with h is raised as exn:fail:command-input, in words that who
;;                            sent it can use, and what the program raises is raised too, since there may be no person at the windows to see it.
;;                            A thing itself does for its key
;;   (command-gave c v)       what c gave, for who can't look into a thing: each thing of the kind that c #:gives as a command-thing, with its key and label
(require racket/contract/base racket/list "../base/record.rkt" "../base/words.rkt" "action.rkt" "command.rkt" "kind.rkt"
         (only-in "../base/door-own.rkt" record-schema hash->input wrong-input? wrong-input-what))
(provide
 (contract-out
  [struct command-input ([name symbol?] [label string?] [optional? boolean?] [kind (or/c #f kind?)])]
  [struct command-thing ([value any/c] [kind kind?] [key key-data?] [label string?])]
  [struct (exn:fail:command-input exn:fail) ([message string?] [continuation-marks continuation-mark-set?])]
  [command-inputs (-> command? (listof command-input?))]
  [command-schema (-> command? hash?)]
  [command-run-with (-> command? any/c (hash/c symbol? any/c) any)]
  [command-gave (-> command? any/c any)]))

(struct command-input (name label optional? kind) #:transparent)
(struct command-thing (value kind key label))
(struct exn:fail:command-input exn:fail ())
(define (wrong what . more) (raise (exn:fail:command-input (apply format what more) (current-continuation-marks))))

(define (needs-of c)
  (define needs (command-takes c))
  (for ([n (in-list needs)] [i (in-naturals 1)])
    (unless (or (asked-need? n) (and (kind-need? n) (kind-keyed? (kind-need-kind n))))
      (raise-arguments-error 'command "a script or a request can't say which thing is meant: the need has no kind with a #:key and a #:find" "command" (command-id c) "need" i)))
  needs)
(define (label-of n) (let ([p (need-prompt n)]) (if (string? p) p (symbol->string (kind-need-name n)))))
(define (parts-of n) (record-declaration-fields (asked-need-declaration n)))

(define (command-inputs c)
  (define all
    (append*
     (for/list ([n (in-list (needs-of c))])
       (if (asked-need? n)
           (for/list ([p (in-list (parts-of n))]) (command-input (record-part-key p) (record-part-label p) (and (or (record-part-default p) (boolean-kind? (record-part-kind p))) #t) #f))
           (list (command-input (kind-need-name n) (label-of n) #f (kind-need-kind n)))))))
  (define twice (check-duplicates (map command-input-name all)))
  (when twice (raise-arguments-error 'command "two things that it takes have one name: give a need a #:name" "command" (command-id c) "name" twice))
  all)

(define (command-schema c)
  (define all (command-inputs c))
  (hasheq 'type "object"
          'properties
          (for*/fold ([h (hasheq)]) ([n (in-list (needs-of c))])
            (if (asked-need? n)
                (for/fold ([h h]) ([(k s) (in-hash (hash-ref (record-schema (asked-need-declaration n)) 'properties))]) (hash-set h k s))
                (hash-set h (kind-need-name n) (thing-schema n))))
          'required (for/list ([i (in-list all)] #:unless (command-input-optional? i)) (symbol->string (command-input-name i)))))

(define (thing-schema n)
  (define s (hasheq 'title (label-of n)))
  (define help (kind-key-help (kind-need-kind n)))
  (if help (hash-set s 'description help) s))

(define (command-run-with c place h)
  (define inputs (command-inputs c))
  (for ([k (in-list (sort (hash-keys h) symbol<?))] #:unless (memq k (map command-input-name inputs))) (wrong "there is nothing called ~a" k))
  (for ([i (in-list inputs)] #:unless (or (command-input-optional? i) (hash-has-key? h (command-input-name i)))) (wrong "~a is missing" (command-input-name i)))
  (let find ([ns (command-takes c)] [things '()])
    (cond [(null? ns) (run-command c place (reverse things) #:raise? #t)]
          [(asked-need? (first ns)) (find (rest ns) (cons (record-from (first ns) h) things))]
          [(thing-from (first ns) h place) => (lambda (v) (find (rest ns) (cons v things)))]
          [else (gone)])))
(define (thing-from n h place)
  (define k (kind-need-kind n))
  (define v (hash-ref h (kind-need-name n)))
  (cond [(kind-of? k v) v]
        [(key-data? v) (kind-find k v place)]
        [else (wrong "~a: expected the key of a thing" (kind-need-name n))]))
(define (record-from n h)
  (define d (asked-need-declaration n))
  (define own (for*/hasheq ([p (in-list (parts-of n))] [k (in-value (record-part-key p))] #:when (hash-has-key? h k)) (values k (hash-ref h k))))
  ;; at a door the schema has seen to it, and in a script nobody has
  (for* ([p (in-list (parts-of n))] [k (in-value (record-part-key p))] #:when (hash-has-key? own k)) (check-type k (record-part-kind p) (hash-ref own k)))
  (define made (hash->input d own))
  (when (wrong-input? made) (wrong "~a" (wrong-input-what made)))
  (define problem (and (asked-need-check n) (perform #:default #f #:owner #f #:name 'check (asked-need-check n) made)))
  (when problem (wrong "~a" problem))
  ((asked-need-value n) made))
(define (check-type name k v)
  (define-values (right? expected)
    (cond [(number-kind? k) (values (rational? v) "a number")]
          [(boolean-kind? k) (values (boolean? v) "true or false")]
          [(choice-kind? k) (define labels (map (choice-kind-label k) (choice-kind-options k)))
                            (values (member v labels) (format "one of ~s" labels))]
          [else (values (string? v) "a text")]))
  (unless right? (wrong "~a: expected ~a" name expected)))

(define (command-gave c v)
  (define k (command-gives c))
  (let show ([v v])
    (cond [(and k (kind-keyed? k) (kind-of? k v)) (command-thing v k (kind-key k v) (kind-label k v))]
          [(and k (pair? v) (list? v)) (map show v)]
          [else v])))
