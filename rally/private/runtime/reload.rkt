#lang racket/base
;; Changing a running program's code (layer 3; docs/DESIGN.md §11 "Live redefinition", rally #151, #152). A file is
;; edited and saved, and the program shows the change at its next frame, with what the person typed, chose and scrolled
;; kept. For developing: an application that is started as usual has none of this and pays nothing for it.
;;
;;   racket -l- rally/live app.rkt      runs app.rkt so, and reloads it at each save (live.rkt)
;;
;; What can change:
;;   an element type (define-element)   every element of it, on screen or not, is of the new type
;;   a view, a function that makes elements   what stands in a (reloadable id body ...) is made again
;;   a theme                            in each window that was given a way to make it: a procedure as its #:theme, or
;;                                      #:follow-appearance
;;   any other function                 whatever calls it calls the new one
;;
;;   (reloadable 'files (files-panel state))
;;       what body makes, in a place of its own that is made again when code that body uses has changed. Its body
;;       is best a call of a view function: the body itself is part of the code around it, and changes when that is
;;       made again. body may give inputs (element.rkt), and then the elements stay and take what differs.
;;       In a program that is not being developed it is body, and nothing more.
;;   (view-state 'cache make-hash)
;;       in body: state of the view's own, made the first time and kept when body runs again. (define name (signal ...))
;;       in a view does so by itself, until that definition is edited
;;   (define-once cache (make-hash))
;;       at a module's level: a definition that keeps its value when the module is loaded again. A signal defined there
;;       does so by itself. Either starts again when its definition is edited
;;
;;   (live-require path #:under dirs)   loads a program's module so that it, and those it requires under dirs, can be loaded
;;                                      again. #:under is the module's own directory unless given
;;   (rally-reload!) -> reloaded        loads what has changed, and brings what is on screen up to date
;;   (undo-code-change!) (redo-code-change!) -> reloaded     runs the code from before the last save that changed any, and on back, and forward again. The
;;                                      files stay as they are, and the next save brings back what they say
;;   (code-changes)                     -> how many can be undone, how many done again, and the files that run as they are not on the disk
;;   (element-sources el)               where el was made: the calls going on then, the innermost first. Of a program that is not loaded so, the
;;                                      constructor's call alone, or that of what el is in
;;
;; A changed module and all that require it are loaded again, but not their main submodules (tree/live-loader.rkt
;; says what stays as it was). Code that does not load is reported, and the old code stays. Values that are there already
;; keep the shape they have, so after a struct's fields change, start again.
(require "../base/contract.rkt" racket/lazy-require racket/list "../base/geom.rkt" "../tree/element.rkt" "root.rkt" "../mechanisms/layout.rkt" "../tree/invoker.rkt"
         (for-syntax racket/base)
         (only-in "../tree/owner.rkt" check-program))
;; loaded for a program that is being developed, and not at every start (rally #431): it needs Racket's compiler tools
(lazy-require ["../tree/live-loader.rkt" (live-loader load-program! reload-files! undo-code! redo-code! code-steps live-uses call-with-view-state view-state-table call-sites)])
;; So that `raco make` of a program compiles these too (#506). A submodule, since it is not loaded with the module: what is required for-label is.
(module compiled-too racket/base
  (require (for-label (only-in "../tree/live-loader.rkt"))))
(provide
 reloadable define-once stand-for!      ; stand-for!: for another element that only holds one (private/language/live.rkt)
 (contract-out
  [live-require (->* (path-string?) (#:under (listof path-string?)) void?)]
  [rally-reload! (-> reloaded?)]
  [undo-code-change! (-> reloaded?)]
  [redo-code-change! (-> reloaded?)]
  [code-changes (-> (values exact-nonnegative-integer? exact-nonnegative-integer? (listof path?)))]
  [struct reloaded ([files (listof path?)] [types (listof symbol?)] [views list?] [problems list?])]
  [view-state (-> any/c (-> any) any)]
  [current-live-redefinition? (parameter/c any/c boolean?)]
  [element-sources (-> element? (listof srcloc?))]))

;; files: those loaded again. types: the names of the element types replaced. views: the ids of the reloadables made
;; again. problems: what was raised on the way; each has gone to the invoker too.
(struct reloaded (files types views problems) #:transparent)

;; ---- a place that is made again ---------------------------------------------------------------------

;; make: -> an element or inputs. uses: the files whose code make runs, or #f when that is not known. state: the
;; view-state of what is in it: a key -> its value, and (vector id) -> the state of a place inside.
(struct place (id make uses state))
(define places (make-weak-hasheq))   ; the element of each -> #t

(define-element reload-place
  #:properties (properties [place #f #:contract any/c])
  #:intrinsic (lambda (el) (intrinsic-size (content el)))
  #:layout (lambda (el c)
             (define k (content el))
             (define s (layout-child! k c))
             (place-child! k 0 0)
             s))
(define (content el) (car (element-children el)))
(define (place-of el) (property el 'place))

;; Its container reads these of the element that body made.
(define attached '(visible? grow align-self grid-row grid-column row-span column-span))
(define (stand-for! el k)
  (define (follow!)
    (when (eq? (element-parent k) el)
      (for ([n (in-list attached)]) (set-property! el n (property k n)))))
  (set-element-key! el (element-key k))
  (watch-properties! k attached follow!)
  (follow!))

(define (run-place p)
  (define v (call-with-view-state (place-state p) (place-make p)))
  (unless (or (element? v) (inputs? v)) (raise-result-error 'reloadable "(or/c element? inputs?)" v))
  v)
(define (make-place id make uses)
  (define outer (view-state-table))
  (define p (place id make uses (if outer (hash-ref! outer (vector id) make-hash) (make-hash))))
  (define v (run-place p))
  (define k (if (inputs? v) (inputs->element v) v))
  (define el (reload-place #:place p k))
  (hash-set! places el #t)
  (stand-for! el k)
  el)

;; Runs el's body again. The element it makes takes the place, the person's state and the focus of the one before.
(define (remake! el)
  (define old (content el))
  (define v (run-place (place-of el)))
  (define r (element-root-of el))
  (define focused (and r (root-focused r)))
  (define new
    (cond
      [(inputs? v) (update-element! old v)]
      [else
       (carry-state! old v (lambda (from to) (when (and focused (eq? from focused)) (root-focus! r to))))
       v]))
  (unless (eq? new old)
    (for ([e (in-list (element-descendants old))]) (hash-remove! places e))
    (set-children! el (list new))
    (stand-for! el new)))

(define (view-state key make)
  (define state (and (current-live-redefinition?) (view-state-table)))    ; no other program has any
  (if state (hash-ref! state (box-immutable key) make) (make)))

;; What body uses is read off its names when it is compiled: the modules that the imported ones come from; the module it
;; is in, for one defined there; and nothing can be said when it calls what a variable around it holds.
(define-syntax (reloadable stx)
  (syntax-case stx ()
    [(_ id body0 body ...)
     (let ()
       (define (chain index)   ; the module paths from here to the module, the outermost first
         (let loop ([i index] [names '()])
           (define-values (name base) (if (module-path-index? i) (module-path-index-split i) (values #f #f)))
           (if name (loop base (cons name names)) names)))
       (define-values (uses known?)
         (let walk ([s #'(begin body0 body ...)] [uses '()] [known? #t])
           (define e (if (syntax? s) (syntax-e s) s))
           (cond
             [(identifier? s)
              (define b (identifier-binding s))
              (values (if (list? b) (cons (chain (caddr b)) uses) uses) known?)]
             [(pair? e)
              (define calls-variable? (and (identifier? (car e)) (eq? (identifier-binding (car e)) 'lexical)))
              (define-values (uses1 known1?) (walk (car e) uses (and known? (not calls-variable?))))
              ;; the rest of a list is no call of its own first
              (let rest ([t (cdr e)] [uses uses1] [known? known1?])
                (define te (if (syntax? t) (syntax-e t) t))
                (cond [(pair? te)
                       (define-values (u k) (walk (car te) uses known?))
                       (rest (cdr te) u k)]
                      [else (values uses known?)]))]
             [else (values uses known?)])))
       (with-syntax ([(use ...) (let loop ([us uses] [seen '()])
                                  (cond [(null? us) seen] [(member (car us) seen) (loop (cdr us) seen)] [else (loop (cdr us) (cons (car us) seen))]))]
                     [known? known?])
         #'(let ([make (lambda () body0 body ...)])
             (if (current-live-redefinition?)
                 (make-place id make (and known? (used-files (#%variable-reference) '(use ...))))
                 (make)))))]))

;; The files of module paths, each a chain of them that starts from the module the variable reference is in; #f for a
;; module in no file.
(define (used-files here chains)
  (define name (resolved-module-path-name (variable-reference->resolved-module-path here)))
  (define start (module-path-index-join (cond [(pair? name) (cons 'submod name)] [(symbol? name) (list 'quote name)] [else name]) #f))
  (define files
    (for/list ([c (in-list chains)])
      (define r (resolved-module-path-name (module-path-index-resolve (for/fold ([base start]) ([m (in-list c)]) (module-path-index-join m base)))))
      (if (pair? r) (car r) r)))
  (and (or (path? name) (pair? name)) (filter path? files)))
(define (variable-reference->resolved-module-path here)
  (module-path-index-resolve (variable-reference->module-path-index here)))

;; ---- definitions that stay --------------------------------------------------------------------------

;; A plain definition, which the loader knows by this mark (tree/live-loader.rkt).
(define-syntax (define-once stx)
  (syntax-case stx ()
    [(_ name e)
     (identifier? #'name)
     (syntax-property (syntax/loc stx (define-values (name) e)) 'rally-once #t)]))

;; ---- loading and reloading --------------------------------------------------------------------------

(define live? #f)      ; whether live-require has loaded anything
(define (live-require path #:under [dirs (let-values ([(dir _name _dir?) (split-path (path->complete-path path))]) (list dir))])
  (record-sources!)
  (set! live? #t)
  (parameterize ([current-live-redefinition? #t] [current-load/use-compiled (live-loader dirs)])
    (load-program! (simplify-path (path->complete-path path))))
  (void))

(define (record-sources!)
  (set-element-made-hook! (lambda (el)
                            (define sites (call-sites))
                            (when (pair? sites) (hash-set! (element-data el) 'sources sites)))))
(define (element-sources el)
  (or (element-datum el 'sources #f) (cond [(element-made-at el) => list] [else '()])))

(define (rally-reload!) (check-program 'rally-reload!) (load-and-show! (lambda () (reload-files!))))
(define (undo-code-change!) (check-program 'undo-code-change!) (load-and-show! (lambda () (undo-code!))))
(define (redo-code-change!) (check-program 'redo-code-change!) (load-and-show! (lambda () (redo-code!))))
(define (code-changes) (if (or live? (current-live-redefinition?)) (code-steps) (values 0 0 '())))

;; load!: -> the files edited, those loaded again, and what was raised or #f
(define (load-and-show! load!)
  (define types (element-types))
  (define themes (for/list ([r (in-list (all-roots))]) (cons r (root-current-theme r))))
  (define-values (edited files problem) (parameterize ([current-live-redefinition? #t]) (load!)))
  (define changed (filter (lambda (f) (member f files)) edited))   ; one that did not load has changed nothing
  (define replaced (filter element-type-replaced? types))
  (when (pair? replaced)
    (for* ([r (in-list (all-roots))] [top (in-list (cons (root-element r) (root-overlays r)))] [el (in-list (cons top (element-descendants top)))])
      (refresh-type! el)))
  (when (pair? files) (for ([t (in-list themes)]) (root-renew-theme! (car t) (cdr t))))
  ;; the places whose code changed, the outermost of those inside one another
  (define (stale? el)
    (define uses (place-uses (place-of el)))
    (or (not uses) (let ([all (live-uses uses)]) (ormap (lambda (f) (member f all)) changed))))
  (define stale (if (null? changed) '() (filter stale? (hash-keys places))))
  (define outermost (filter (lambda (el) (not (ormap (lambda (a) (memq a stale)) (element-ancestors el)))) stale))
  (define-values (made failed)
    (for/fold ([made '()] [failed '()] #:result (values (reverse made) (reverse failed))) ([el (in-list (sort outermost < #:key element-id))])
      (define e (with-handlers ([exn:fail? values]) (parameterize ([current-live-redefinition? #t]) (remake! el)) #f))
      (if e (values made (cons e failed)) (values (cons (place-id (place-of el)) made) failed))))
  (define problems (if problem (cons problem failed) failed))
  (for ([p (in-list problems)]) (invoke-callback (lambda () (raise p))))
  (reloaded files (map element-type-name replaced) made problems))
