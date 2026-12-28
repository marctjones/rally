#lang racket/base
;; Loading while other threads run (layer 0). Racket does not keep two threads from loading or instantiating one module at the same moment:
;; the second runs its body again, or finds its variables empty. They must hold the lock of Racket's module registry, all of them:
;; one that loads without it spoils it for the others. racket/lazy-require holds it, and so does everything here (rally #441).
;;
;;   (load-late module name)   what module, a runtime module path index, gives under name; loads it when it is first asked for
;;   (while-loading thunk)     thunk's results, with the lock held. It is no place for what waits for another thread, which may want to load
;;
;; Give what is loaded late a plain name: no contract-out and no function with keywords. Either is a macro to Racket, and to look one up it
;; loads the compile-time part of every module there is. That stayed in memory, 31 MB of it and the empty memory beside it, and took a
;; quarter of a second. rally-tests/rally-late-names-test.rkt looks at each name.
;;
;; What loads is in the namespace of Rally's own modules, whatever the program's current-namespace is then.
(require racket/contract/base)
(provide
 (contract-out
  [load-late (-> module-path-index? symbol? any)]
  [while-loading (-> (-> any) any)]))

(define (while-loading thunk)
  (namespace-call-with-registry-lock (variable-reference->empty-namespace (#%variable-reference)) thunk))

(define (load-late module name)
  (parameterize ([current-namespace (variable-reference->empty-namespace (#%variable-reference))])
    (while-loading (lambda () (dynamic-require module name)))))
