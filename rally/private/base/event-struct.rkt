#lang racket/base
;; Structs that may get more fields later without breaking a program (layer 0; rally #360): Rally's input events
;; (input.rkt) and a host's (host/native/backend.rkt).
;;
;;   (define-event-struct pointer-event (type x y ...) #:constructor build #:make make-pointer-event)
;;
;; defines a transparent struct and provides its name, predicate and accessors. The name is for what goes by field,
;; struct* in a match and struct-copy. A pattern or a call that goes by position does not compile, and the error says
;; what to write. build takes every field in order and is for the defining module only, which makes the function named
;; by #:make of it, with keywords for what may be left out.
(require racket/match (for-syntax racket/base racket/match racket/struct-info syntax/parse racket/syntax))
(provide define-event-struct)

(begin-for-syntax
  ;; info: the identifier bound to the struct's own information; fields, maker: symbols, for the message
  (struct event-name (info fields maker)
    #:property prop:struct-info (lambda (n) (extract-struct-info (syntax-local-value (event-name-info n))))
    #:property prop:struct-field-info (lambda (n) (event-name-fields n))
    #:property prop:match-expander
    (lambda (n stx)
      (define name (syntax-e (car (syntax-e stx))))
      (raise-syntax-error name (format "an event is matched by field: (struct* ~a ([field pattern] ...)), with the fields ~a"
                                       name (reverse (event-name-fields n)))
                          stx))
    #:property prop:procedure
    (lambda (n stx)
      (define name (syntax-case stx () [(id . _) (syntax-e #'id)] [id (syntax-e #'id)]))
      (raise-syntax-error name (format "an event is made with ~a, and matched by field with struct*" (event-name-maker n))
                          stx))))

(define-syntax (define-event-struct stx)
  (syntax-parse stx
    [(_ name:id (field:id ...) #:constructor build:id #:make maker:id)
     #:with (backwards ...) (reverse (syntax->list #'(field ...)))   ; struct information has its fields so
     #:with name? (format-id #'name "~a?" #'name)
     #:with (accessor ...) (for/list ([f (in-list (syntax->list #'(field ...)))]) (format-id #'name "~a-~a" #'name f))
     #'(begin
         (provide name name? accessor ...)
         (struct name (field ...) #:transparent #:name info #:constructor-name build)
         (define-syntax name (event-name #'info '(backwards ...) 'maker)))]))
