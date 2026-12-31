#lang racket/base
;; Documents (layer 8; rally #347): what every program that edits files does with them. New, Open, Save and Save As; asking
;; before changes are lost, also when the program quits; a copy of unsaved work that outlives a crash; and noticing that
;; another program changed the file.
;;
;;   (define d (document content #:read read-notes #:write write-notes #:recovery "Notes"))
;;   (open-document-window d (column editor))
;;   (set-menu-bar! (menu-bar (document-menu d) ...))
;;
;; The program says what a document is: content is a signal of what a person edits, an immutable value; read makes such a
;; value from a file and write puts one in a file. Everything else follows. What the document is to the outside, its
;; standing, is one immutable value in a signal: the file it is, the content that file has, what the file was then, and
;; when a copy was last kept. Whether there is something to save is a comparison, so undoing a change undoes that too.
;;
;; Copies go to rally/platform/recovery's folders, never over the person's file unless #:autosave? says so. They are written
;; on a thread, from the content as it was, so typing goes on meanwhile.
(require "../base/contract.rkt" racket/file racket/list racket/path
         (except-in "window.rkt" open-window) (only-in (submod "window.rkt" checked) open-window) "application.rkt" "../tree/action.rkt" "../tree/signal.rkt" "../base/words.rkt" "../mechanisms/menu-bar.rkt"
         (only-in "../base/platform-lib.rkt" app-name? flush-to-disk! write-whole-file!
                  recoveries recovery? recovery-discard! recovery-file recovery-path recovery-slot recovery-stamp recovery-time
                  slot-delete! slot-moved! slot-release! slot-write! take-slot) (only-in "../tree/element-author.rkt" element?))
(provide
 open-document-window
 recovery? recovery-path recovery-time recovery-discard! recoveries
 (contract-out
  [document (->* (signal? #:read (-> path? any/c) #:write (-> any/c path? any))
                 (#:new (-> any/c) #:show! (or/c #f (-> any/c any)) #:same? (-> any/c any/c any/c) #:ready? (-> any/c)
                  #:file-name string? #:filters (listof (list/c string? (listof string?))) #:add-ending? (or/c boolean? (-> string? any/c))
                  #:window (-> (or/c #f window?))
                  #:recovery (or/c #f app-name?) #:autosave? boolean? #:autosave-after (>=/c 0) #:on-saved (-> path? any) #:recent? any/c)
                 document?)]
  [document? (-> any/c boolean?)]
  [document-title (-> document? signal?)]
  [document-path (-> document? signal?)]
  [document-stamp (-> document? signal?)]
  [document-unsaved (-> document? signal?)]
  [document-kept (-> document? signal?)]
  [document-not-kept (-> document? signal?)]
  [document-action (-> document? (or/c 'new 'open 'save 'save-as 'close) action?)]
  [document-menu (->* (document?) (#:title string?) bar-menu?)]
  [document-entries (-> document? (listof menu-entry?))]
  [document-new! (-> document? void?)]
  [document-open! (-> document? path-string? boolean?)]
  [document-save! (->* (document?) ((-> any)) void?)]
  [document-save-as! (->* (document?) ((-> any)) void?)]
  [document-save-copy! (->* (document?) (#:content (-> any/c any/c)) void?)]
  [document-leave! (-> document? (-> any) void?)]
  [leave-documents! (-> (listof document?) (-> any) void?)]
  [document-check! (-> document? void?)]
  [document-close! (-> document? void?)]
  [document-moved! (-> document? path-string? void?)]
  [document-recover! (-> document? recovery? boolean?)]
  [offer-recovery! (-> app-name? (-> recovery? any) void?)]
  [write-file! (-> path-string? (-> output-port? any) void?)]))

(define-logger rally-document)

;; path: the document's file, or #f until it is first saved. saved: the content that file has. stamp: what the file was
;; when it was read or written here. kept: when the last copy of unsaved work was made, in seconds, or #f. not-kept: why the last try to make one
;; failed, as a string, or #f
(struct standing (path saved stamp kept not-kept) #:transparent)

;; Settings, then signals. slot: the folder of its copy, once it has one. timer: stops the wait for the next copy, or #f.
;; worker: the custodian of the thread that writes one, or #f. asking?: whether a question about it is open. custodian: that
;; of whoever made the document, whose end is taken as the program's: what was kept stays
(struct document* (content new read write show! same? ready? file-name filters add-ending? recovery autosave? after on-saved recent?
                   standing title path stamp unsaved kept not-kept custodian
                   [actions #:mutable] [window #:mutable] [slot #:mutable] [timer #:mutable] [worker #:mutable]
                   [asking? #:mutable] [closed? #:mutable] [stop #:mutable])
  #:property prop:custom-write
  (lambda (d out _mode) (fprintf out "#<document ~s>" (signal-peek (document*-title d)))))
(define document? document*?)
(define document-title document*-title)
(define document-path document*-path)
(define document-stamp document*-stamp)
(define document-unsaved document*-unsaved)
(define document-kept document*-kept)
(define document-not-kept document*-not-kept)

(define (name-of p) (path->string (file-name-from-path p)))

(define (document content #:read read #:write write #:new [new #f] #:show! [show! #f] #:same? [same? equal?]
                  #:ready? [ready? (lambda () #t)] #:file-name [file-name (word 'untitled)] #:filters [filters '()]
                  #:add-ending? [add-ending? #t] #:window [window (lambda () #f)] #:recovery [recovery #f] #:autosave? [autosave? #f]
                  #:autosave-after [after 5000] #:on-saved [on-saved void] #:recent? [recent? #t])
  (unless (or show! (writable-signal? content))
    (raise-arguments-error 'document "a computed content needs #:show!, which puts another in its place" "content" content))
  (define first-content (signal-peek content))
  (define st (signal (standing #f first-content #f #f #f) #:equal? eq?))
  (define path (signal-map standing-path st))
  (define saved (signal-map standing-saved st #:equal? eq?))
  (define d
    (document* content (or new (lambda () first-content)) read write (or show! (lambda (v) (signal-set! content v)))
               same? ready? file-name filters add-ending? recovery autosave? after on-saved recent?
               st (signal-map (lambda (p) (if p (name-of p) (word 'untitled))) path) path (signal-map standing-stamp st)
               (signal-map (lambda (then now) (not (same? then now))) saved content)
               (signal-map standing-kept st) (signal-map standing-not-kept st) (current-custodian)
               #f window #f #f #f #f #f void))
  (define (act id keys run) (cons id (action id (word id) #:keys keys #:run run)))
  (set-document*-actions! d
    (list (act 'new '((meta #\n)) (lambda () (document-leave! d (lambda () (document-new! d)))))
          (act 'open '((meta #\o)) (lambda () (document-leave! d (lambda () (choose! d)))))
          (act 'save '((meta #\s)) (lambda () (document-save! d)))
          (act 'save-as '((meta shift #\s)) (lambda () (document-save-as! d)))
          (act 'close '((meta #\w)) (lambda () (define w (window-of d)) (when w (window-request-close! w))))))
  (when (or recovery autosave?)
    (set-document*-stop! d (signal-observe! content (lambda (_) (keep-later! d)))))
  d)

(define (document-action d id) (cdr (assq id (document*-actions d))))
(define (document-menu d #:title [title (word 'file-menu)]) (bar-menu title (document-entries d)))
(define (document-entries d)
  (define (a id) (document-action d id))
  (define (reopen p) (document-leave! d (lambda () (document-open! d p))))
  (list (a 'new) (a 'open) (recent-files-menu reopen) menu-separator (a 'save) (a 'save-as) menu-separator (a 'close)))

;; The window its questions are over; with #f they are over the oldest one, or alone.
(define (window-of d)
  (define w ((document*-window d)))
  (and w (not (window-closed? w)) w))

;; open-window, with all that a window says and asks of its document. It takes open-window's arguments, after the document.
(define open-document-window
  (make-keyword-procedure
   (lambda (keywords arguments d tree)
     (unless (document? d) (raise-argument-error 'open-document-window "document?" d))
     (unless (element? tree) (raise-argument-error 'open-document-window "element?" tree))
     (define w
       (open-window-saying keywords arguments tree
                           (hasheq '#:title (document-title d) '#:edited? (document-unsaved d) '#:file (document-path d)
                                   '#:can-close? (lambda (close!) (document-leave! d close!)))
                           (lambda () (document-close! d))
                           (lambda () (document-check! d))))
     (set-document*-window! d (lambda () w))
     w)
   (lambda _ (raise-arguments-error 'open-document-window "needs a document and an element"))))

;; open-window with the caller's keywords, and with `usual`, a hash of others, for those the caller did not give. closed! is
;; called when it has closed, and front! when it comes to the front, after what the caller gave for that.
(define (open-window-saying keywords arguments tree usual closed! front!)
  (define given (for/hasheq ([k (in-list keywords)] [a (in-list arguments)]) (values k a)))
  (define on-close (hash-ref given '#:on-close (lambda () void)))
  (define on-activate (hash-ref given '#:on-activate (lambda () void)))
  (define all
    (hash-set* (for/fold ([all usual]) ([(k v) (in-hash given)]) (hash-set all k v))
               '#:on-close (lambda () (on-close) (closed!))
               '#:on-activate (lambda (on?) (on-activate on?) (when on? (front!)))))
  (define names (sort (hash-keys all) keyword<?))
  (keyword-apply open-window names (for/list ([k (in-list names)]) (hash-ref all k)) (list tree)))
;; For document-set.rkt. window-of-set: gives the set's window, or #f for the document's own.
(module+ for-set
  (provide open-window-saying document-in-window!)
  (define (document-in-window! d window-of-set)
    (define own (document*-window d))
    (set-document*-window! d (lambda () (or (window-of-set) (own))))))

;; ---- its file -------------------------------------------------------------------------------------------

;; What tells one state of a file from another, or #f when there is none.
(define (stamp-of p)
  (with-handlers ([exn:fail:filesystem? (lambda (_) #f)])
    (define s (file-or-directory-stat p))
    (list (hash-ref s 'modify-time-nanoseconds) (hash-ref s 'size))))

;; Whether another program wrote the file since it was read or written here. One that is gone is no loss to write again.
(define (changed-outside? d)
  (define st (signal-peek (document*-standing d)))
  (define now (and (standing-path st) (stamp-of (standing-path st))))
  (and now (not (equal? now (standing-stamp st)))))

;; What thunk returns; when it raises, the person is told and the answer is #f.
(define (attempt d what p thunk)
  (with-handlers ([exn:fail? (lambda (e)
                               (ask-choice (window-of d) (word what (name-of p)) (list (word 'ok)) void #:detail (exn-message e))
                               #f)])
    (thunk)))

;; The content that shows now is that of path, whose file was then stamp.
(define (start! d path stamp)
  (drop-copy! d)
  (signal-set! (document*-standing d) (standing path (signal-peek (document*-content d)) stamp #f #f)))

(define (document-new! d)
  (with-transaction ((document*-show! d) ((document*-new d))) (start! d #f #f))
  (void))
(define (document-open! d given)
  (define p (simple-form-path given))
  (attempt d 'cannot-open p
    (lambda ()
      (define stamp (stamp-of p))       ; before it is read: a change meanwhile is noticed
      (define v ((document*-read d) p))
      (with-transaction ((document*-show! d) v) (start! d p stamp))
      (when (document*-recent? d) (note-recent-file! p))
      #t)))
(define (choose! d)
  (choose-file (window-of d) 'open #:filters (document*-filters d)
               (lambda (paths) (when paths (document-open! d (first paths))))))

(define (write-to! d p)
  (define v (signal-peek (document*-content d)))
  ((document*-write d) v p)
  ;; the copy goes only when the disk has the file, which the program may have written in a way of its own (#442)
  (when (and (document*-slot d) (file-exists? p)) (flush-to-disk! p))
  (drop-copy! d)
  (signal-set! (document*-standing d) (standing p v (stamp-of p) #f #f))
  #t)
(define (save-to! d p next)
  (when (attempt d 'not-saved p (lambda () (write-to! d p)))
    (when (document*-recent? d) (note-recent-file! p))
    (perform (document*-on-saved d) p)
    (next)
    (void)))
(define (choose-and-save! d next)
  (define p (signal-peek (document-path d)))
  (choose-file (window-of d) 'save #:name (if p (name-of p) (document*-file-name d)) #:filters (document*-filters d)
               #:add-ending? (document*-add-ending? d)
               (lambda (paths) (when paths (save-to! d (simple-form-path (first paths)) next)))))
(define (document-save-as! d [next void]) (when ((document*-ready? d)) (choose-and-save! d next)))
(define (document-save! d [next void])
  (when ((document*-ready? d))
    (define p (signal-peek (document-path d)))
    (cond
      [(not p) (choose-and-save! d next)]
      [(changed-outside? d)
       (ask! d (word 'changed-outside (name-of p)) (map word '(save-anyway save-as cancel)) (word 'saving-replaces)
             (lambda (answer) (case answer [(0) (save-to! d (signal-peek (document-path d)) next)]      ; it may have moved meanwhile
                               [(1) (choose-and-save! d next)] [else (void)])))]
      [else (save-to! d p next)])))

;; Another file with the content as it is now, or with what `content` makes of it, such as one without its history. The document stays with its own file.
(define (document-save-copy! d #:content [content values])
  (when ((document*-ready? d))
    (define own (signal-peek (document-path d)))
    (choose-file (window-of d) 'save #:name (if own (name-of own) (document*-file-name d)) #:filters (document*-filters d) #:add-ending? (document*-add-ending? d)
                 (lambda (paths)
                   (when paths
                     (define p (simple-form-path (first paths)))
                     (attempt d 'not-saved p
                       (lambda ()
                         (define now (signal-peek (document-path d)))
                         (when (and now (or (equal? p now) (and (file-exists? p) (file-exists? now) (= (file-or-directory-identity p) (file-or-directory-identity now)))))
                           (error (word 'copy-is-itself)))
                         ((document*-write d) (content (signal-peek (document*-content d))) p))))))
    (void)))

;; Its file has another name, or is in another folder: nothing else changes, and the copy of what is unsaved is one of that file, at no moment gone.
(define (document-moved! d given)
  (unless (signal-peek (document-path d)) (raise-arguments-error 'document-moved! "the document has no file yet" "document" d))
  (define p (simple-form-path given))
  (define stamp (stamp-of p))
  ;; a copy that is being written would say the old name
  (define writing? (and (document*-worker d) #t))
  (when writing? (custodian-shutdown-all (document*-worker d)) (set-document*-worker! d #f))
  (signal-update! (document*-standing d) (lambda (st) (struct-copy standing st [path p] [stamp stamp])))
  (when (document*-slot d)
    (with-handlers ([exn:fail? (lambda (e) (log-rally-document-warning "the copy of ~a says its old name: ~a" d (exn-message e)))])
      (slot-moved! (document*-slot d) #:path p #:stamp stamp)))
  (when writing? (keep! d))
  (when (document*-recent? d) (note-recent-file! p)))

;; ---- what the person is asked ---------------------------------------------------------------------------

;; One question about a document at a time: closing it again while it asks does not ask twice.
(define (ask! d message buttons detail on-answer)
  (unless (document*-asking? d)
    (set-document*-asking?! d #t)
    (ask-choice (window-of d) message buttons #:detail detail #:default 0
                (lambda (answer) (set-document*-asking?! d #f) (on-answer answer)))))

;; Goes on to next once the changes are saved or given up.
(define (document-leave! d next)
  (define (unsaved?) (signal-peek (document-unsaved d)))
  (when (and (unsaved?) (document*-autosave? d)) (save-own-file! d))
  (cond
    [(unsaved?)
     (ask! d (word 'save-changes (signal-peek (document-title d))) (map word '(save dont-save cancel)) (word 'changes-lost)
           (lambda (answer) (case answer [(0) (document-save! d next)] [(1) (next)] [else (void)])))]
    [else (next)])
  (void))
(define (leave-documents! ds next)
  (if (null? ds)
      (void (next))
      (document-leave! (car ds) (lambda () (leave-documents! (cdr ds) next)))))

;; Tells the person when another program wrote the file, once for each time it did. One who keeps theirs knows what saving does.
(define (document-check! d)
  (when (and (not (document*-asking? d)) (changed-outside? d))
    (define st (signal-peek (document*-standing d)))
    (define p (standing-path st))
    (define now (stamp-of p))
    (ask! d (word 'changed-outside (name-of p)) (map word '(reload keep-mine)) (word 'reload-or-keep)
          (lambda (answer)
            (if (eqv? answer 0)
                (document-open! d (signal-peek (document-path d)))
                (signal-update! (document*-standing d) (lambda (st) (struct-copy standing st [stamp now])))))))
  (void))

;; ---- copies of unsaved work -----------------------------------------------------------------------------

(define (keep-later! d)
  (unless (or (document*-timer d) (document*-closed? d))
    (set-document*-timer! d (call-after (document*-after d) (lambda () (set-document*-timer! d #f) (keep! d))))))

(define (keep! d)
  (when (and (not (document*-closed? d)) (not (custodian-shut-down? (document*-custodian d))) (signal-peek (document-unsaved d)))
    (unless (and (document*-autosave? d) (save-own-file! d))
      (when (document*-recovery d)
        (if (document*-worker d)
            (keep-later! d)             ; the last one is still being written
            (keep-copy! d))))))

;; In the person's own file, where there is one and nobody else wrote it. Whether it could.
(define (save-own-file! d)
  (define p (signal-peek (document-path d)))
  (and p (not (changed-outside? d))
       (with-handlers ([exn:fail? (lambda (e) (log-rally-document-warning "~a is not saved by itself: ~a" p (exn-message e)) #f)])
         (write-to! d p))
       (begin (perform (document*-on-saved d) p) #t)))

(define (keep-copy! d)
  (define st (signal-peek (document*-standing d)))
  (define v (signal-peek (document*-content d)))
  (define path (standing-path st))
  (define extension (or (path-get-extension (or path (string->path (document*-file-name d)))) #""))
  (define worker (make-custodian (document*-custodian d)))
  (set-document*-worker! d worker)
  (define (write-copy!)
    (unless (document*-slot d)
      (set-document*-slot! d (parameterize ([current-custodian (document*-custodian d)]) (take-slot (document*-recovery d)))))
    (slot-write! (document*-slot d) #:extension extension #:path path #:stamp (standing-stamp st)
                 (lambda (file) ((document*-write d) v file)))
    #f)
  ;; why: what went wrong, or #f. Tried again after a while, since a full disk may have room then
  (define (done! why)
    (when (eq? (document*-worker d) worker)          ; else the copy was dropped meanwhile
      (set-document*-worker! d #f)
      (custodian-shutdown-all worker)
      (signal-update! (document*-standing d)
                      (lambda (st) (struct-copy standing st [kept (if why (standing-kept st) (current-seconds))] [not-kept why])))
      (when why (keep-later! d))))
  (parameterize ([current-custodian worker])
    (void
     (thread
      (lambda ()
        (define why
          (with-handlers ([exn:fail? (lambda (e) (log-rally-document-warning "no copy of ~a is kept: ~a" d (exn-message e)) (exn-message e))])
            (write-copy!)))
        (parameterize ([current-custodian (document*-custodian d)])
          (call-soon (lambda () (done! why)))))))))

;; There is nothing unsaved any more, so no copy of it.
(define (drop-copy! d)
  (when (document*-timer d) ((document*-timer d)) (set-document*-timer! d #f))
  (when (document*-worker d) (custodian-shutdown-all (document*-worker d)) (set-document*-worker! d #f))
  (define s (document*-slot d))
  (when s
    (set-document*-slot! d #f)
    (with-handlers ([exn:fail:filesystem? (lambda (e) (log-rally-document-warning "a copy stays: ~a" (exn-message e)))])
      (slot-delete! s))))

(define (document-close! d)
  (unless (document*-closed? d)
    (set-document*-closed?! d #t)
    ((document*-stop d))
    (drop-copy! d)))

;; d becomes the document that r is a copy of, with its unsaved changes; the copy is d's from now on. #f when it cannot
;; be read, which the person is told, or another program took it.
(define (document-recover! d r)
  (define s (recovery-slot r))
  (define path (recovery-path r))
  (define taken?
    (and s
         (attempt d 'cannot-open (or path (recovery-file r))
           (lambda ()
             (define v ((document*-read d) (recovery-file r)))
             ;; what its file has now is what is saved; where that cannot be read, nothing is
             (define own (with-handlers ([exn:fail? (lambda (_) #f)]) (and path (box ((document*-read d) path)))))
             (with-transaction
               ((document*-show! d) (if own (unbox own) ((document*-new d))))
               (start! d path (recovery-stamp r))
               ((document*-show! d) v))
             (set-document*-slot! d s)
             #t))))
  (when (and s (not taken?)) (slot-release! s))
  (and taken? #t))

(define (offer-recovery! name recover!)
  (define found (recoveries name))
  (define (title r) (if (recovery-path r) (name-of (recovery-path r)) (word 'untitled)))
  (unless (null? found)
    (ask-choice #f
                (if (null? (cdr found)) (word 'recover-one (title (car found))) (word 'recover-many (length found)))
                (map word '(recover discard not-now))
                #:detail (word 'recover-detail) #:default 0
                (lambda (answer)
                  (case answer
                    [(0) (for-each recover! found)]
                    [(1) (for-each recovery-discard! found)]
                    [else (void)]))))
  (void))

;; All that proc writes to the port, or none of it, becomes the file, also when the power fails (rally/platform/disk). A link stays a link, and the file it leads to
;; keeps its permissions.
(define (write-file! given proc)
  (define path (normalize-path given))
  (define bits (and (file-exists? path) (file-or-directory-permissions path 'bits)))
  (write-whole-file! path proc)
  ;; a new file's own are those of the temporary one, only its owner's; Windows has no such bits and takes them from the folder
  (define wanted (or bits (and (not (eq? (system-type 'os) 'windows)) #o644)))
  (when wanted (file-or-directory-permissions path wanted))
  (void))
