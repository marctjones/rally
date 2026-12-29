#lang racket/base
;; The Cocoa host's open and save panels (layer 3, macOS only): NSOpenPanel and NSSavePanel as a
;; sheet on a window, without blocking. The completion handler runs inside AppKit's event dispatch
;; (atomic mode, like every other callback of this host), so it only reads the chosen paths and
;; hands them to `done`, which must queue them and return.
;;
;;   (begin-file-panel! ns-window mode title directory name filters multiple? done)
;;       what to ask is file-panel.rkt's make-panel-request's
;;       done: called once with a list of path strings, or #f when the panel was cancelled
;;   (begin-alert! ns-window message detail buttons default done)
;;       NSAlert as a sheet on ns-window, or in a window of its own when it is #f: buttons 1 to 3 labels, the
;;       first rightmost; default the index of the button Return presses (or #f for none); done is
;;       called once with the chosen index (or #f, which a sheet ended without a button gives). -> a thunk that ends an alert
;;       which is still open, without a button
;;   (use-stand-in-panel! show!)   file panels are show!'s from now on: it takes file-panel.rkt's panel-request, the
;;       window and done. For checks: AppKit has another process make the real ones, full of the person's own files,
;;       and RALLY_HIDDEN is not known to hide them (#309)
(require ffi/unsafe racket/string "ffi.rkt" "file-panel.rkt" (only-in "app.rkt" show! show-panel!))
(provide begin-file-panel! use-stand-in-panel! begin-alert!)

(import-class NSObject NSOpenPanel NSSavePanel NSURL NSArray NSAlert)
;; opened for its class, which is macOS 11's and later
(void (ffi-lib "/System/Library/Frameworks/UniformTypeIdentifiers.framework/UniformTypeIdentifiers" #:fail (lambda () #f)))
(define UTType (objc_lookUpClass "UTType"))

(define (ns-array type vs)
  (tell NSArray arrayWithObjects: #:type (_list i type) vs count: #:type _NSUInteger (length vs)))

(define (begin-file-panel! ns-window mode title directory name filters multiple? done)
  ((or stand-in show-file-panel!) (make-panel-request mode title directory name filters multiple?) ns-window done))
(define stand-in #f)
(define (use-stand-in-panel! show!) (set! stand-in show!))

(define (show-file-panel! req ns-window done)
  (with-autorelease
    (define panel (if (panel-request-save? req) (tell NSSavePanel savePanel) (tell NSOpenPanel openPanel)))
    (retain panel)
    (define types (panel-request-types req))
    (unless (null? types)
      (cond
        [UTType
         (tellv panel setAllowedContentTypes:
                (ns-array _id (filter values (for/list ([e (in-list types)])
                                               (tell UTType typeWithFilenameExtension: #:type _NSString e)))))]
        [else (tellv panel setAllowedFileTypes: (ns-array _NSString types))])   ; macOS 10.15 and before
      (tellv panel setAllowsOtherFileTypes: #:type _BOOL (panel-request-any-type? req)))
    (unless (panel-request-save? req)
      (tellv panel setCanChooseFiles: #:type _BOOL (panel-request-files? req))
      (tellv panel setCanChooseDirectories: #:type _BOOL (panel-request-folders? req))
      (tellv panel setAllowsMultipleSelection: #:type _BOOL (panel-request-multiple? req)))
    (tellv panel setCanCreateDirectories: #:type _BOOL #t)
    (when (panel-request-message req) (tellv panel setMessage: #:type _NSString (panel-request-message req)))
    (when (panel-request-directory req)
      (tellv panel setDirectoryURL: (tell NSURL fileURLWithPath: #:type _NSString (panel-request-directory req)
                                          isDirectory: #:type _BOOL #t)))
    (when (panel-request-name req) (tellv panel setNameFieldStringValue: #:type _NSString (panel-request-name req)))
    (define (path-of url) (and url (ns->string (tell url path))))
    (define (named)
      (cond [(panel-request-save? req) (list (path-of (tell panel URL)))]
            [else (define urls (tell panel URLs))
                  (for/list ([i (in-range (tell #:type _NSUInteger urls count))])
                    (path-of (tell urls objectAtIndex: #:type _NSUInteger i)))]))
    ;; whatever goes wrong in reading the answer, done hears one: the caller may be waiting on it
    (define (finished response)
      (define paths (guarded #f (panel-answer response named)))
      (release panel)
      (done paths))
    (show-panel! panel panel ns-window (completion-block finished))))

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
    (define open? #t)
    (define (finished response)
      (define i (- response NSAlertFirstButtonReturn))
      (set! open? #f)
      (tellv alert autorelease)
      (done (and (<= 0 i) (< i (length buttons)) i)))
    (cond
      [ns-window
       (define sheet (tell alert window))
       (show-panel! alert sheet ns-window (completion-block finished))
       (lambda () (when open? (with-autorelease (tellv ns-window endSheet: sheet returnCode: #:type _NSInteger 0))))]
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
       (show! ns-window)
       (lambda ()
         (define answer (hash-ref standing answerer #f))
         (when answer (with-autorelease (answer 0))))])))

;; The alerts standing in windows of their own: the target of the buttons -> what a response does.
(define standing (make-hash))
(define-callback-class RallyAlertAnswerer NSObject
  []
  [-a _void (answered: [_id sender])
      (guarded (void)
        (define answer (hash-ref standing self #f))
        (when answer (answer (tell #:type _NSInteger sender tag))))])
