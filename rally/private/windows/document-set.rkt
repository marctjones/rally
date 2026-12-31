#lang racket/base
;; Several documents in one window (layer 8; rally #392): the File menu, the open documents, and what the window says and asks
;; of them, for a program that shows each in a tab. documents.rkt is about one document.
;;
;;   (define layout (signal (dock-layout (dock-tabs '()))))
;;   (define files
;;     (document-set make-notes                                  an id -> a document
;;                   #:front (signal-map front-pane layout)      a signal of the id in front, or #f
;;                   #:show! (lambda (id) ...)                   puts it in front, in a tab of its own when it has none
;;                   #:remove! (lambda (id) ...)))               takes its tab away
;;   (open-document-set-window files (dock #:layout layout ...))
;;   (set-menu-bar! (menu-bar (document-set-menu files) ...))
;;
;; An id is a positive integer that is never used again in one run, so it can be the name of a dock's pane. Where the tabs are
;; is the program's; the set knows which documents there are. It begins and ends them, so nothing else calls document-close!.
(require "../base/contract.rkt" racket/list racket/path
         "window.rkt" "application.rkt" "documents.rkt" (submod "documents.rkt" for-set)
         "../tree/action.rkt" "../tree/signal.rkt" "../base/words.rkt" "../mechanisms/menu-bar.rkt" (only-in "../tree/element-author.rkt" element?))
(define id/c exact-positive-integer?)
(provide
 open-document-set-window
 (contract-out
  [document-set (->* ((-> id/c document?) #:front signal? #:show! (-> id/c any) #:remove! (-> id/c any))
                     (#:filters (listof (list/c string? (listof string?))))
                     document-set?)]
  [document-set? (-> any/c boolean?)]
  [document-set-ids (-> document-set? signal?)]
  [document-set-ref (-> document-set? id/c (or/c #f document?))]
  [document-set-front (-> document-set? signal?)]
  [document-set-tab-title (-> document-set? id/c signal?)]
  [document-set-new! (-> document-set? id/c)]
  [document-set-open! (-> document-set? path-string? (or/c #f id/c))]
  [document-set-recover! (-> document-set? recovery? (or/c #f id/c))]
  [document-set-close! (->* (document-set? id/c) ((-> any) #:ask? any/c) void?)]
  [document-set-leave! (-> document-set? (-> any) void?)]
  [document-set-action (-> document-set? (or/c 'new 'open 'save 'save-as 'close) action?)]
  [document-set-menu (->* (document-set?) (#:title string?) bar-menu*?)]
  [document-set-entries (-> document-set? (listof menu-entry?))]))

;; ids: a signal of the open ones, in the order they were opened. table: id -> document, also of one that is just being opened,
;; whose content may already be asked for. front: a signal of a document or #f
(struct documents (make show! remove! filters ids table front [actions #:mutable] [last #:mutable] [window #:mutable]))
(define document-set? documents?)
(define document-set-ids documents-ids)
(define document-set-front documents-front)
(define (document-set-ref s id) (hash-ref (documents-table s) id #f))

(define (document-set make #:front front #:show! show! #:remove! remove! #:filters [filters '()])
  (define ids (signal '()))
  (define table (make-hasheqv))
  (define front-document
    (computed (lambda ()
                (define id (signal-ref front))
                (and (memv id (signal-ref ids)) (hash-ref table id #f)))
              #:equal? eq?))
  (define s (documents make show! remove! filters ids table front-document #f 0 #f))
  (define any-front? (signal-map (lambda (d) (and d #t)) front-document))
  (define (act id name keys run #:enabled? [enabled? #t]) (cons id (action id (word name) #:keys keys #:enabled? enabled? #:run run)))
  (define (on-front id name keys run)
    (act id name keys #:enabled? any-front? (lambda () (define d (signal-peek front-document)) (when d (run d)))))
  (set-documents-actions! s
    (list (act 'new 'new '((meta #\n)) (lambda () (document-set-new! s)))
          (act 'open 'open '((meta #\o)) (lambda () (choose! s)))
          (on-front 'save 'save '((meta #\s)) document-save!)
          (on-front 'save-as 'save-as '((meta shift #\s)) document-save-as!)
          (on-front 'close 'close-tab '((meta #\w)) (lambda (_) (document-set-close! s (signal-peek front))))))
  s)

(define (document-set-action s id) (cdr (assq id (documents-actions s))))
(define (document-set-menu s #:title [title (word 'file-menu)]) (bar-menu title (document-set-entries s)))
(define (document-set-entries s)
  (define (a id) (document-set-action s id))
  (list (a 'new) (a 'open) (recent-files-menu (lambda (p) (document-set-open! s p))) menu-separator
        (a 'save) (a 'save-as) menu-separator (a 'close)))

;; The title with a mark while there is something to save. A tab that is going away may still ask for its title.
(define (document-set-tab-title s id)
  (define d (document-set-ref s id))
  (if d
      (signal-map (lambda (title unsaved?) (if unsaved? (string-append title " \u2022") title)) (document-title d) (document-unsaved d))
      (signal "")))

(define (window-of s) (let ([w (documents-window s)]) (and w (not (window-closed? w)) w)))

;; ---- opening ------------------------------------------------------------------------------------------

;; Makes a document and gives it to start!, which shows something in it. Its id, or #f when it did not.
(define (add! s start!)
  (define id (add1 (documents-last s)))
  (set-documents-last! s id)
  (define d ((documents-make s) id))
  (document-in-window! d (lambda () (window-of s)))
  (hash-set! (documents-table s) id d)
  (define started?
    (with-handlers ([void (lambda (e) (end! s id) (raise e))]) (start! d)))
  (cond
    [started?
     (signal-update! (documents-ids s) (lambda (ids) (append ids (list id))))
     ((documents-show! s) id)
     id]
    [else (end! s id) #f]))
;; The document is over, and the set does not have it any more.
(define (end! s id)
  (define d (document-set-ref s id))
  (when d
    (hash-remove! (documents-table s) id)
    (document-close! d)
    (signal-update! (documents-ids s) (lambda (ids) (remv id ids)))))

(define (document-set-new! s) (add! s (lambda (d) (document-new! d) #t)))
;; A file that is open already is shown, not opened again.
(define (document-set-open! s path)
  (define whole (simple-form-path path))
  (define open-id
    (for/first ([id (in-list (signal-peek (documents-ids s)))]
                #:when (equal? (signal-peek (document-path (document-set-ref s id))) whole))
      id))
  (cond [open-id ((documents-show! s) open-id) open-id]
        [else (add! s (lambda (d) (document-open! d whole)))]))
(define (document-set-recover! s r) (add! s (lambda (d) (document-recover! d r))))
(define (choose! s)
  (choose-file (window-of s) 'open #:filters (documents-filters s)
               (lambda (paths) (when paths (for ([p (in-list paths)]) (document-set-open! s p))))))

;; ---- closing ------------------------------------------------------------------------------------------

(define (drop! s id) (when (document-set-ref s id) (end! s id) ((documents-remove! s) id)))
(define (document-set-close! s id [next void] #:ask? [ask? #t])
  (define d (document-set-ref s id))
  (define (close!) (drop! s id) (next))
  (cond [(not d) (void)] [ask? (document-leave! d close!)] [else (close!)])
  (void))
;; Goes on once the changes of every one are saved or given up. One that is asked about is in front, so it can be seen.
(define (document-set-leave! s next)
  (let leave ([ids (signal-peek (documents-ids s))])
    (cond
      [(null? ids) (next)]
      [else
       (define d (document-set-ref s (car ids)))
       (cond
         [(and d (signal-peek (document-unsaved d)))
          ((documents-show! s) (car ids))
          (document-leave! d (lambda () (leave (cdr ids))))]
         [else (leave (cdr ids))])]))
  (void))

;; ---- the window ---------------------------------------------------------------------------------------

;; open-window, with all that a window says and asks of the documents in it. It takes open-window's arguments, after the set.
;; A title that is given shows while no document is open.
(define open-document-set-window
  (make-keyword-procedure
   (lambda (keywords arguments s tree)
     (unless (document-set? s) (raise-argument-error 'open-document-set-window "document-set?" s))
     (unless (element? tree) (raise-argument-error 'open-document-set-window "element?" tree))
     (define (of-front select otherwise)
       (computed (lambda ()
                   (define d (signal-ref (documents-front s)))
                   (cond [d (signal-ref (select d))] [(signal? otherwise) (signal-ref otherwise)] [else otherwise]))))
     (define-values (titles others) (partition (lambda (k+v) (eq? (car k+v) '#:title)) (map cons keywords arguments)))
     (define all (lambda () (map (lambda (id) (document-set-ref s id)) (signal-peek (documents-ids s)))))
     (define w
       (open-window-saying (map car others) (map cdr others) tree
                           (hasheq '#:title (of-front document-title (if (pair? titles) (cdar titles) ""))
                                   '#:edited? (of-front document-unsaved #f) '#:file (of-front document-path #f)
                                   '#:can-close? (lambda (close!) (document-set-leave! s close!)))
                           (lambda () (for ([id (in-list (signal-peek (documents-ids s)))]) (drop! s id)))
                           (lambda () (for ([d (in-list (all))]) (document-check! d)))))
     (set-documents-window! s w)
     w)
   (lambda _ (raise-arguments-error 'open-document-set-window "needs a document set and an element"))))
