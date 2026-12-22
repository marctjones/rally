#lang racket/base
;; A shortcut recorder (#245): a button that takes the next keys pressed as a shortcut.
;;
;;   (shortcut-recorder #:name "Save" #:value keys #:on-change (lambda (spec) (signal-set! keys spec)))
;;
;; Press it, then the keys: they show as this system writes them. Escape leaves what there was, and Tab goes on. While it
;; waits it takes every other key, before the menu bar's shortcuts do. A shortcut is a key spec, as #:keys takes, or #f.
(require racket/contract/base "../main.rkt" "../element.rkt" "words.rkt" "private/parts.rkt")
(provide shortcut-recorder)

(define shortcut-recorder
  (control-procedure 'shortcut-recorder button-type #:without '(action)
    (properties [value #f #:contract any/c]
                [on-change #f #:contract (or/c #f (takes/c (-> any/c any)))]
                [name #f #:contract (or/c #f string?)])
    (lambda (opts pass)
      (define name (hash-ref opts '#:name))
      (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
      (define waiting? (signal #f))
      (define shown
        (computed (lambda ()
                    (cond [(signal-ref waiting?) (kit-word 'press-keys)]
                          [(signal-ref current) => shortcut->string]
                          [else (kit-word 'no-shortcut)]))))
      (define (record!)
        (define r (element-root-of el))
        (when (and r (not (signal-peek waiting?)))
          (define taken #f)   ; the key recorded, until it is released
          (define (done!)
            (signal-set! waiting? #f)
            (root-remove-key-hook! r hook)
            (root-remove-frame-hook! r watch))
          (define (hook type key mods)
            (cond
              [(not (eq? (root-focused r) el)) (done!) #f]
              ;; what follows the recorded key is its own, up to its release
              [taken (cond [(eq? type 'key-down) (done!) #f]
                           [else (when (and (eq? type 'key-up) (equal? key taken)) (done!)) #t])]
              [(eq? type 'key-up) #f]
              [(eq? type 'char) #t]
              [(eq? key 'tab) (done!) #f]
              [(eq? key 'escape) (done!) #t]
              [(memq key '(alt menu)) #t]
              [else (set! taken key)
                    (signal-set! waiting? #f)
                    (choose! (pressed-chord key mods))
                    #t]))
          ;; the focus went elsewhere: stop waiting
          (define (watch _root) (unless (eq? (root-focused r) el) (done!)))
          (signal-set! waiting? #t)
          (root-add-key-hook! r hook)
          (root-add-frame-hook! r watch)))
      (define el
        (pass button shown #:action record!
              #:name (signal-map (lambda (s) (if name (string-append name ", " s) s)) shown)))
      el)))
