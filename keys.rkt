#lang racket/base
;; Key conventions (layer 1; rally #40, #163): one place turns a key as an application writes it into the key
;; as it arrives from a host, so an element's #:keys, a menu bar's shortcuts and a described view's keys all
;; mean the same key.
;;
;; A key is written as a character or a symbol ('enter, 'f5), or as a list of modifiers ending in one:
;; '(meta #\s), '(shift meta #\z). The modifiers may come in any order. 'meta is Mod: Command on macOS, and
;; the Control key elsewhere, where '(meta #\s) and '(control #\s) are one key. A letter's case comes from
;; Shift, so letters are compared without it.
;;
;;   (current-key-os)                 the system whose conventions hold: 'macosx 'windows 'unix. A parameter,
;;                                    so a test can try each.
;;   (key-chord spec [#:os os])       the key as written -> the chord it stands for
;;   (pressed-chord key mods [#:os])  a key-down's key and modifiers -> its chord
;;
;; Two chords are the same key when they are equal?. A chord is the key alone when there are no modifiers,
;; else the modifiers, in a fixed order, then the key.
(require racket/contract/base racket/list)
(define os/c (or/c 'macosx 'windows 'unix))
(define key/c (or/c char? symbol?))
(define mod/c (or/c 'shift 'control 'alt 'meta))
(define key-spec/c (or/c key/c (*list/c mod/c key/c)))
(provide
 (contract-out
  [os/c contract?]
  [current-key-os (parameter/c os/c)]
  [key-chord (->* (key-spec/c) (#:os os/c) any/c)]
  [pressed-chord (->* (key/c (listof symbol?)) (#:os os/c) any/c)]
  [key-mods-on (-> (listof symbol?) os/c (listof symbol?))]))

(define current-key-os
  (make-parameter (let ([o (system-type 'os)]) (if (memq o '(macosx windows)) o 'unix))))

;; The modifiers as they count on os, each once, in a fixed order: Mod and Control are one key outside macOS.
(define (key-mods-on mods os)
  (define ms (for/list ([m (in-list mods)]) (if (and (eq? m 'meta) (not (eq? os 'macosx))) 'control m)))
  (for/list ([m (in-list '(alt control meta shift))] #:when (memq m ms)) m))

(define (pressed-chord key mods #:os [os (current-key-os)])
  (define k (if (char? key) (char-downcase key) key))
  (define ms (key-mods-on mods os))
  (if (null? ms) k (append ms (list k))))

(define (key-chord spec #:os [os (current-key-os)])
  (if (pair? spec)
      (pressed-chord (last spec) (drop-right spec 1) #:os os)
      (pressed-chord spec '() #:os os)))

(module+ test
  (require rackunit)
  (check-equal? (key-chord '(meta shift #\s) #:os 'macosx) '(meta shift #\s))
  (check-equal? (key-chord '(shift meta #\s) #:os 'macosx) '(meta shift #\s))
  (check-equal? (key-chord '(shift meta #\S) #:os 'unix) '(control shift #\s))
  (check-equal? (key-chord '(control meta #\f) #:os 'windows) '(control #\f))
  (check-equal? (key-chord '(control meta #\f) #:os 'macosx) '(control meta #\f))
  (check-equal? (key-chord 'enter) 'enter)
  (check-equal? (key-chord #\a) #\a)
  (check-equal? (key-chord '(f5)) 'f5)
  (check-equal? (pressed-chord #\S '(shift control) #:os 'unix) (key-chord '(meta shift #\s) #:os 'unix))
  (check-not-equal? (pressed-chord #\s '(control) #:os 'macosx) (key-chord '(meta #\s) #:os 'macosx))
  (check-equal? (pressed-chord #\s '(meta) #:os 'macosx) (key-chord '(meta #\s) #:os 'macosx))
  (check-equal? (pressed-chord 'left '(shift caps) #:os 'unix) '(shift left) "a modifier that is none of the four counts for nothing")
  (check-equal? (parameterize ([current-key-os 'windows]) (key-chord '(meta #\o))) '(control #\o)))
