#lang racket/base
;; Who asked for a paste, and whether it may be done (layer 1; docs/DESIGN.md section 5, "Views from other code"; rally #503). A program
;; that shows views made by other code sets the check; every paste into an element asks it before the clipboard is read.
;;
;;   (set-paste-check! f)       f: (element who) -> whether it may, who 'person or 'program; or #f, and everything may, as at first
;;   (may-paste? el)            asks it, for the paste that el is about to do
;;   (may-paste-heard?)         the same for a paste by a text command that knows no element, as of an earlier cut (cut-history.rkt): the
;;                              element is the one that hears the person's key for it. Where a check is set and there is none, it may not
;;
;; It is the person where the person did what everybody knows as Paste, and the paste is into the element that heard of it: the
;; system's key for it, or an entry or a button that is called Paste. Everything else is the program, which other code cannot
;; make look like the person: what it does itself, and what it has the program's code do, are never a person's.
;;
;;   (call-as-input kind thunk)     the person's input is heard in thunk. kind: 'paste-key, or #f for any other
;;   (call-as-no-input thunk)       what runs in thunk is nobody's input: other work of the loop, inside a callback of an input
;;   (call-as-pressed el thunk)     the same as thunk alone, but no input where el has an owner: what is on it may say anything
;;   (call-as-paste thunk)          thunk routes a paste, the person's where this is their input: each element is told of it by
;;   (call-as-hearing el thunk)     so that a paste in thunk into el, and into no other, is the person's: one only
;;   (chosen-paste? a)              whether the person chose a, an action, and it is a Paste
;;
;; All of it is the interface thread's, and no parameter, as callbacks run in the parameterization of the code that gave them.
(require "../base/contract.rkt" "../base/words.rkt" "owner.rkt" "action.rkt" "element.rkt")
(provide (contract-out
          [set-paste-check! (-> (or/c #f (-> element? (or/c 'person 'program) any/c)) void?)]
          [may-paste? (-> element? boolean?)]
          [may-paste-heard? (-> boolean?)]
          [call-as-input (-> (or/c 'paste-key #f) (-> any) any)]
          [call-as-no-input (-> (-> any) any)]
          [call-as-pressed (-> element? (-> any) any)]
          [call-as-paste (-> (-> any) any)]
          [chosen-paste? (-> any/c boolean?)])
         ;; without a contract: it is on the way of every event
         call-as-hearing)

;; One for the program and no parameter: a window or a timer keeps the settings it was opened or given with, and would go on with the
;; check of then.
(define check #f)
(define (set-paste-check! f)
  (check-program 'set-paste-check!)
  (set! check f))

(define input #f)       ; #f, 'input or 'paste-key
(define routing? #f)    ; whether what is routed now is a paste of the person's
(define hearing #f)     ; the element that hears of it now, or #f

(define (with new-input new-routing? thunk)
  (define-values (i r h) (values input routing? hearing))
  (dynamic-wind (lambda () (set! input new-input) (set! routing? new-routing?) (set! hearing #f))
                thunk
                (lambda () (set! input i) (set! routing? r) (set! hearing h))))
;; Input that an owner's code makes up is none.
(define (call-as-input kind thunk) (with (and (not (owner-behind)) (or kind 'input)) #f thunk))
(define (call-as-no-input thunk) (if input (with #f #f thunk) (thunk)))
(define (call-as-pressed el thunk) (if (element-owner el) (call-as-no-input thunk) (thunk)))
(define (call-as-paste thunk) (if input (with input #t thunk) (thunk)))
(define (call-as-hearing el thunk)
  (cond [routing? (define before hearing)
                  (dynamic-wind (lambda () (set! hearing el)) thunk (lambda () (set! hearing before)))]
        [else (thunk)]))

;; Its title is what the person read. The key is known to everybody, whatever a menu calls what it runs.
(define (chosen-paste? a)
  (and input (not (owner-behind)) (action? a)
       (or (and (eq? (action-edit a) 'paste) (or (eq? input 'paste-key) (called? a 'paste)))
           (and (eq? (action-id a) 'paste) (called? a 'paste))
           (and (eq? (action-id a) 'paste-plain) (called? a 'paste-plain)))))
(define (called? a name) (equal? (regexp-replace* #rx"&(.)" (action-title a) "\\1") (word name)))

(define (may-paste? el)
  (define who (if (eq? hearing el) 'person 'program))
  (when (eq? who 'person) (set! hearing #f) (set! routing? #f))   ; one paste for one key or choice
  (or (not check) (and (perform #:default #f #:name 'paste-check #:owner #f check el who) #t)))
(define (may-paste-heard?)
  (cond [(not check) #t] [hearing (may-paste? hearing)] [else #f]))
