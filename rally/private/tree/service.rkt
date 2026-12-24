#lang racket/base
;; Host services (layer 1; design §9, rally #38): what a window system offers besides windows, each as a value a host
;; has or lacks. A service is a struct of procedures with the property prop:host-service, defined in a module of its
;; own beside its contract and its headless stand-in. A backend (host/native/backend.rkt) lists the ones it has; nothing
;; else of the backend, the driver or the other hosts changes when a service is added.
;;
;; Adding one:
;;   1. A module that defines the struct, with contracts on its fields, and a stand-in that needs no window system:
;;        (struct tray-service (show! hide!) #:property prop:host-service #t)
;;        (define (memory-tray) (tray-service ...))
;;      and the functions a program calls, which ask for the service and say what happens without it:
;;        (define (show-tray! icon) (define s (host-service tray-service?)) (when s ((tray-service-show! s) icon)))
;;   2. One element in the services list of each backend that has it, and the stand-in in test-backend.rkt's.
;;   3. What the system says later, unasked (a click on a notification) comes back as a (host-call thunk) event that the
;;      backend queues like any other; the driver runs the thunk on the interface thread. A procedure a program gave goes
;;      through host-callback first, so that it runs as an event of the program's, in the parameters of who gave it.
;;
;;   (host-service pred) -> the running host's service that satisfies pred, or #f: the host lacks it, or no host has
;;       started (a tree with no window), and then a service's module uses its stand-in or does nothing.
;;       #:start? #t starts the host first, for a service a program may use before its first window; only on the
;;       interface thread.
;;   (host-offers? name) -> whether the host, which is started for it, has the service of this name. The property's value is that
;;       name, a symbol; or a procedure of the service that gives it, or #f while the system it runs on has none; or #t: no name
;;   (program-id) (program-name)     what the running application is called (windows/application.rkt says so), each a string or #f
;;   (host-callback proc) -> a procedure that calls proc as an event, in the parameters of now; for the interface thread
;;   (find-host-service services pred) -> the first of the list that satisfies pred, or #f
;;   (set-host-service-source! services callback)    windows/window.rkt's, once: services is (start? -> list)
(require racket/contract/base)
(provide prop:host-service
         (contract-out
          [host-service? (-> any/c boolean?)]
          [find-host-service (-> (listof host-service?) (-> any/c any/c) (or/c #f host-service?))]
          [host-service (->* ((-> any/c any/c)) (#:start? boolean?) (or/c #f host-service?))]
          [host-offers? (-> symbol? boolean?)]
          [program-id (-> (or/c #f string?))]
          [program-name (-> (or/c #f string?))]
          [set-program! (-> (or/c #f string?) (or/c #f string?) void?)]
          [host-callback (-> procedure? procedure?)]
          [set-host-service-source! (-> (-> boolean? (listof host-service?)) (-> procedure? procedure?) void?)]))

(define-values (prop:host-service host-service? host-service-ref) (make-struct-type-property 'host-service))
(define (offered-name s)
  (define v (host-service-ref s))
  (if (procedure? v) (v s) v))

(define (find-host-service services pred)
  (for/first ([s (in-list services)] #:when (pred s)) s))

;; Without a host: no services, and a callback is called as it is.
(define (no-services start?) '())
(define services-of no-services)
(define callback-of values)
(define (set-host-service-source! services callback)
  (set! services-of services)
  (set! callback-of callback))

(define (host-service pred #:start? [start? #f]) (find-host-service (services-of start?) pred))
(define (host-offers? name) (for/or ([s (in-list (services-of #t))]) (eq? (offered-name s) name)))
(define (host-callback proc) (callback-of proc))

(define id #f)
(define name #f)
(define (program-id) id)
(define (program-name) name)
(define (set-program! new-id new-name) (set! id new-id) (set! name new-name))
