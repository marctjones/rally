#lang racket/base
;; A key profile picker (#691): the sets of shortcuts that a person can choose from, by name.
;;
;;   (define chosen (setting 'keys 'system))
;;   (set-key-profile! (signal-map (lambda (id) (or (find-key-profile id) system-key-profile)) chosen))
;;   (key-profile-picker #:value chosen #:on-change (lambda (id) (signal-set! chosen id)))
;;
;; What it takes and gives is a profile's id, which can be kept among a program's settings. #:profiles is what there is to choose
;; from, for a program with profiles of its own. It is a group of radio buttons, one below the other.
(require racket/contract/base racket/list "../rally/main.rkt" "../rally/element.rkt" "words.rkt" "private/parts.rkt")
(provide key-profile-picker)

(define-control key-profile-picker stack-type #:without '(orientation roving role)
  (properties [value 'system #:contract (or/c symbol? signal?)]
              [on-change #f #:contract (or/c #f (takes/c (-> symbol? any)))]
              [profiles key-profiles #:contract (non-empty-listof key-profile?)])
  (lambda (opts pass)
    (define profiles (hash-ref opts '#:profiles))
    (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
    (define (name-of p) (if (eq? p system-key-profile) (kit-word 'system-keys) (key-profile-name p)))
    (apply pass radio-group #:name (kit-word 'key-profiles)
           #:selection (signal-map (lambda (id) (index-where profiles (lambda (p) (eq? (key-profile-id p) id)))) current)
           #:on-change (lambda (i) (choose! (key-profile-id (list-ref profiles i))))
           (list (map name-of profiles)))))
