#lang racket/base
;; The clipboard (layer 1; docs/DESIGN.md §9, rally #43): what is copied is a clip, one immutable value that holds the
;; same content in several forms, and a reader asks for the forms it understands, best first.
;;
;;   (clip (as-text "Total: 12") (as-html "<b>Total:</b> 12") (as-picture chart))
;;   (set-clipboard! c)
;;   (request-clipboard '(html text) (lambda (form value) ...))     form #f: it holds none of them
;;   (request-clipboard-forms (lambda (forms) ...))
;;
;; Forms, and the value of each:
;;   'text     a string                    'html    a string, a fragment or a document
;;   'rtf      a string (RTF is ASCII)     'picture a picture
;;   'files    a non-empty list of complete paths, as strings
;;   a string  a program's own type, named as a reverse domain name ("org.example.rows"); bytes
;; A part's value may be a procedure of no arguments that makes it, called at most once and only when the form is
;; wanted; a host that cannot wait for another program to ask calls it when the clip is copied.
;;
;; A clipboard is a host service (host/service.rkt): three procedures, none of which waits.
;;   (read wanted on-answer)   calls (on-answer form value) once, at once or later: the first form of wanted it holds,
;;                             or #f and #f. A system may answer only after another program has handed it over (#61)
;;   (write clip)              sets it
;;   (forms on-forms)          calls (on-forms forms) once, at once or later: what it holds, best first
;; current-clipboard is the one elements and programs use: the system's once a host has started, and before then, as in
;; a tree with no window, one in memory. A program or a test may set its own (memory-clipboard).
(require racket/contract/base racket/promise (only-in "picture.rkt" picture?) "host/service.rkt")

(define own-form/c (and/c string? (lambda (s) (regexp-match? #rx"^[A-Za-z0-9-]+([.][A-Za-z0-9-]+)+$" s))))
(define form/c (or/c 'text 'html 'rtf 'picture 'files own-form/c))
(define files/c (non-empty-listof (and/c path-string? complete-path?)))
(define (or-made c) (or/c c (-> c)))
(define on-answer/c (-> (or/c #f form/c) any/c any))

(provide
 current-clipboard
 (contract-out
  [rename form/c clip-form/c flat-contract?]
  [rename make-clip clip (->* () #:rest (listof clip-part?) clip?)]
  [clip? (-> any/c boolean?)]
  [clip-part? (-> any/c boolean?)]
  [as-text (-> (or-made string?) clip-part?)]
  [as-html (-> (or-made string?) clip-part?)]
  [as-rtf (-> (or-made string?) clip-part?)]
  [as-picture (-> (or-made picture?) clip-part?)]
  [as-files (-> (or-made files/c) clip-part?)]
  [as-own (-> own-form/c (or-made bytes?) clip-part?)]
  [clip-forms (-> clip? (listof form/c))]
  [clip-ref (-> clip? form/c any/c)]
  [clip-first (-> clip? (listof form/c) (values (or/c #f form/c) any/c))]
  [struct clipboard ([read (-> (listof form/c) on-answer/c any)]
                     [write (-> clip? any)]
                     [forms (-> (-> (listof form/c) any) any)])]
  [memory-clipboard (->* () ((or/c #f string? clip?)) clipboard?)]
  [text-clipboard (-> (-> string? any) (-> (-> (or/c #f string?) any) any) clipboard?)]
  [set-system-clipboard! (-> clipboard? void?)]
  [set-clipboard! (-> clip? any)]
  [request-clipboard (-> (listof form/c) on-answer/c any)]
  [request-clipboard-forms (-> (-> (listof form/c) any) any)]
  [call-with-clipboard-text (-> (-> (or/c #f string?) any) any)]
  [copy-to-clipboard! (-> string? any)]))

;; ---- the value ---------------------------------------------------------------------------------------

;; made: a promise of the value, so that one made by a procedure is made once
(struct clip-part (form made))
(define ((as form ok?) v)
  (clip-part form (if (procedure? v)
                      (delay (let ([made (v)])
                               (unless (ok? made)
                                 (raise-arguments-error 'clip "a part's procedure made a value its form does not take"
                                                        "form" form "value" made))
                               made))
                      (delay v))))
(define (files? v) (and (pair? v) (list? v) (andmap (lambda (p) (and (path-string? p) (complete-path? p))) v)))
(define as-text (as 'text string?))
(define as-html (as 'html string?))
(define as-rtf (as 'rtf string?))
(define as-picture (as 'picture picture?))
(define as-files (as 'files files?))
(define (as-own type v) ((as type bytes?) v))

;; parts: in the order given, which is the order of preference; of two parts of one form the first counts
(struct clip (parts)
  #:property prop:custom-write
  (lambda (c out mode) (fprintf out "#<clip~a>" (apply string-append (for/list ([f (in-list (clip-forms c))]) (format " ~a" f))))))
(define (make-clip . parts)
  (clip (for/fold ([kept '()] #:result (reverse kept)) ([p (in-list parts)])
          (if (for/or ([k (in-list kept)]) (equal? (clip-part-form k) (clip-part-form p))) kept (cons p kept)))))
(define (clip-forms c) (map clip-part-form (clip-parts c)))
(define (file-string p) (if (path? p) (path->string p) p))
;; The value of form, or #f when the clip has no such form.
(define (clip-ref c form)
  (define p (for/first ([p (in-list (clip-parts c))] #:when (equal? (clip-part-form p) form)) p))
  (define v (and p (force (clip-part-made p))))
  (if (eq? form 'files) (and v (map file-string v)) v))
;; The first of wanted that the clip has, and its value; or #f and #f.
(define (clip-first c wanted)
  (define form (for/first ([f (in-list wanted)] #:when (member f (clip-forms c))) f))
  (values form (and form (clip-ref c form))))

;; ---- clipboards --------------------------------------------------------------------------------------

(struct clipboard (read write forms) #:property prop:host-service #t)

;; One that keeps a clip in memory and answers at once: the headless stand-in, and a program's or a test's own.
(define (memory-clipboard [content #f])
  (define held (cond [(clip? content) content] [content (make-clip (as-text content))] [else (make-clip)]))
  (clipboard (lambda (wanted on-answer) (call-with-values (lambda () (clip-first held wanted)) on-answer))
             (lambda (c) (set! held c))
             (lambda (on-forms) (on-forms (clip-forms held)))))

;; A system's clipboard that a host reaches for plain text only: write! takes a string, and (request! on-text) calls
;; on-text with the string or #f, at once or later. A clip without text is not written.
(define (text-clipboard write! request!)
  (clipboard (lambda (wanted on-answer)
               (if (memq 'text wanted)
                   (request! (lambda (s) (if s (on-answer 'text s) (on-answer #f #f))))
                   (on-answer #f #f)))
             (lambda (c) (define s (clip-ref c 'text)) (when s (write! s)))
             (lambda (on-forms) (request! (lambda (s) (on-forms (if s '(text) '())))))))

(define system-clipboard (memory-clipboard))
(define (set-system-clipboard! c) (set! system-clipboard c))
(define current-clipboard
  (make-parameter (clipboard (lambda (wanted on-answer) ((clipboard-read system-clipboard) wanted on-answer))
                             (lambda (c) ((clipboard-write system-clipboard) c))
                             (lambda (on-forms) ((clipboard-forms system-clipboard) on-forms)))
                  #f 'current-clipboard))

(define (set-clipboard! c) ((clipboard-write (current-clipboard)) c))
(define (request-clipboard wanted on-answer) ((clipboard-read (current-clipboard)) wanted on-answer))
(define (request-clipboard-forms on-forms) ((clipboard-forms (current-clipboard)) on-forms))
;; Plain text, as text fields and text views copy and paste it.
(define (call-with-clipboard-text on-text) (request-clipboard '(text) (lambda (form s) (on-text s))))
(define (copy-to-clipboard! s) (set-clipboard! (make-clip (as-text s))))
