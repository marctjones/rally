#lang racket/base
;; The Cocoa host's open and save panels (layer 3, macOS only): NSOpenPanel and NSSavePanel as a
;; sheet on a window, without blocking. The completion handler runs inside AppKit's event dispatch
;; (atomic mode, like every other callback of this host), so it only reads the chosen paths and
;; hands them to `done`, which must queue them and return.
;;
;;   (begin-file-panel! ns-window mode title directory name filters multiple? done)
;;       mode: 'open, 'save or 'folder (an open panel that chooses one folder); directory, name: strings or #f
;;       filters: (listof (list label (listof glob))); only "*.ext" globs restrict the panel,
;;                and "*" or "*.*" in any filter allows every type
;;       done: called once with a list of path strings, or #f when the panel was cancelled
;;   (begin-alert! ns-window message detail buttons default done)
;;       NSAlert as a sheet on ns-window, or in a window of its own when it is #f: buttons 1 to 3 labels, the
;;       first rightmost; default the index of the button Return presses (or #f for none); done is
;;       called once with the chosen index (or #f, which a sheet ended without a button gives)
;;   (filter-extensions filters) -> (values extensions any-allowed?)   (pure; tested on every OS)
(require ffi/unsafe racket/list racket/string "ffi.rkt" (only-in "app.rkt" no-activate?))
(provide begin-file-panel! begin-alert! filter-extensions)

(import-class NSObject NSOpenPanel NSSavePanel NSURL NSArray NSAlert)
;; opened for its class, which is macOS 11's and later
(void (ffi-lib "/System/Library/Frameworks/UniformTypeIdentifiers.framework/UniformTypeIdentifiers" #:fail (lambda () #f)))
(define UTType (objc_lookUpClass "UTType"))

(define (filter-extensions filters)
  (define globs (append* (map cadr filters)))
  (values (remove-duplicates
           (for*/list ([g (in-list globs)]
                       [m (in-value (regexp-match #rx"^[*][.]([^.*?]+)$" g))]
                       #:when m)
             (cadr m)))
          (and (for/or ([g (in-list globs)]) (member g '("*" "*.*"))) #t)))

(define (ns-array type vs)
  (tell NSArray arrayWithObjects: #:type (_list i type) vs count: #:type _NSUInteger (length vs)))
(define (url->path-string url) (ns->string (tell url path)))

(define (begin-file-panel! ns-window mode title directory name filters multiple? done)
  (with-autorelease
    (define panel (if (eq? mode 'save) (tell NSSavePanel savePanel) (tell NSOpenPanel openPanel)))
    (retain panel)
    (define-values (exts any?) (filter-extensions filters))
    (unless (null? exts)
      (cond
        [UTType
         (define types (filter values (for/list ([e (in-list exts)])
                                        (tell UTType typeWithFilenameExtension: #:type _NSString e))))
         (tellv panel setAllowedContentTypes: (ns-array _id types))]
        [else (tellv panel setAllowedFileTypes: (ns-array _NSString exts))])   ; macOS 10.15 and before
      (tellv panel setAllowsOtherFileTypes: #:type _BOOL any?))
    (case mode
      [(open)
       (tellv panel setCanChooseFiles: #:type _BOOL #t)
       (tellv panel setAllowsMultipleSelection: #:type _BOOL multiple?)]
      [(folder)
       (tellv panel setCanChooseFiles: #:type _BOOL #f)
       (tellv panel setCanChooseDirectories: #:type _BOOL #t)
       (tellv panel setAllowsMultipleSelection: #:type _BOOL #f)]
      [else (void)])
    (tellv panel setCanCreateDirectories: #:type _BOOL #t)
    (when (and title (not (string=? title "")))
      (tellv panel setMessage: #:type _NSString title))
    (when directory
      (tellv panel setDirectoryURL: (tell NSURL fileURLWithPath: #:type _NSString directory
                                          isDirectory: #:type _BOOL #t)))
    (when (and name (eq? mode 'save))
      (tellv panel setNameFieldStringValue: #:type _NSString name))
    ;; whatever goes wrong in reading the answer, done hears one: the caller may be waiting on it
    (define (finished result)
      (define paths
        (guarded #f
          (and (= result 1) ; NSModalResponseOK
               (if (memq mode '(open folder))
                   (let ([urls (tell panel URLs)])
                     (for*/list ([i (in-range (tell #:type _NSUInteger urls count))]
                                 [p (in-value (url->path-string (tell urls objectAtIndex: #:type _NSUInteger i)))]
                                 #:when p)
                       p))
                   (let ([p (url->path-string (tell panel URL))]) (and p (list p)))))))
      (release panel)
      (done (and (pair? paths) paths)))
    (define handler (completion-block finished))
    (if ns-window
        (tellv panel beginSheetModalForWindow: ns-window completionHandler: #:type _pointer handler)
        (tellv panel beginWithCompletionHandler: #:type _pointer handler))))

(define NSAlertFirstButtonReturn 1000)

(define (begin-alert! ns-window message detail buttons default done)
  (with-autorelease
    (define alert (tell (tell NSAlert alloc) init))
    (tellv alert setMessageText: #:type _NSString message)
    (when detail (tellv alert setInformativeText: #:type _NSString detail))
    (define bs (for/list ([b (in-list buttons)]) (tell alert addButtonWithTitle: #:type _NSString b)))
    ;; AppKit makes the first button the default; the caller's default (or none) instead
    (for ([b (in-list bs)] [i (in-naturals)])
      (cond
        [(eqv? i default) (tellv b setKeyEquivalent: #:type _NSString "\r")]
        [(equal? (tell #:type _NSString b keyEquivalent) "\r") (tellv b setKeyEquivalent: #:type _NSString "")]))
    (define (finished response)
      (define i (- response NSAlertFirstButtonReturn))
      (tellv alert autorelease)
      (done (and (<= 0 i) (< i (length buttons)) i)))
    (cond
      [ns-window
       (tellv alert beginSheetModalForWindow: ns-window
              completionHandler: #:type _pointer
              (completion-block finished))]
      [else
       ;; No window to attach a sheet to: the alert's own window is shown as any window is, so the host's loop
       ;; goes on, where runModal would run AppKit's until the answer (#75). Its buttons answer to us.
       (define answerer (tell (tell RallyAlertAnswerer alloc) init))
       (define ns-window (tell alert window))
       (hash-set! standing answerer
                  (lambda (response)
                    (hash-remove! standing answerer)
                    (tellv ns-window orderOut: #f)
                    (tellv answerer autorelease)     ; it is the receiver of the call this runs in
                    (finished response)))
       (for ([b (in-list bs)] [i (in-naturals)])
         (tellv b setTag: #:type _NSInteger (+ NSAlertFirstButtonReturn i))
         (tellv b setTarget: answerer)
         (tellv b setAction: #:type _SEL (selector answered:)))
       (tellv alert layout)
       (tellv ns-window center)
       (if no-activate? (tellv ns-window orderFrontRegardless) (tellv ns-window makeKeyAndOrderFront: #f))])))

;; The alerts standing in windows of their own: the target of the buttons -> what a response does.
(define standing (make-hash))
(define-callback-class RallyAlertAnswerer NSObject
  []
  [-a _void (answered: [_id sender])
      (guarded (void)
        (define answer (hash-ref standing self #f))
        (when answer (answer (tell #:type _NSInteger sender tag))))])
