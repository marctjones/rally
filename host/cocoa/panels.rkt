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
;;       NSAlert as a sheet on ns-window (or app-modal when it is #f): buttons 1 to 3 labels, the
;;       first rightmost; default the index of the button Return presses (or #f for none); done is
;;       called once with the chosen index (or #f, which a sheet ended without a button gives)
;;   (filter-extensions filters) -> (values extensions any-allowed?)   (pure; tested on every OS)
(require ffi/unsafe racket/list racket/string "ffi.rkt")
(provide begin-file-panel! begin-alert! filter-extensions)

(import-class NSOpenPanel NSSavePanel NSURL NSArray NSAlert)

(define (filter-extensions filters)
  (define globs (append* (map cadr filters)))
  (values (remove-duplicates
           (for*/list ([g (in-list globs)]
                       [m (in-value (regexp-match #rx"^[*][.]([^.*?]+)$" g))]
                       #:when m)
             (cadr m)))
          (and (for/or ([g (in-list globs)]) (member g '("*" "*.*"))) #t)))

(define (url->path-string url) (ns->string (tell url path)))

;; The blocks given to AppKit stay reachable until their handler has run.
(define pending (make-hasheq))

(define (begin-file-panel! ns-window mode title directory name filters multiple? done)
  (with-autorelease
    (define panel (if (eq? mode 'save) (tell NSSavePanel savePanel) (tell NSOpenPanel openPanel)))
    (retain panel)
    (define-values (exts any?) (filter-extensions filters))
    (unless (null? exts)
      (tellv panel setAllowedFileTypes:
             (tell NSArray arrayWithObjects: #:type (_list i _NSString) exts
                   count: #:type _NSUInteger (length exts)))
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
    (define keep (box null))
    (define (finished blk result)
      (define paths
        (and (= result 1) ; NSModalResponseOK
             (if (memq mode '(open folder))
                 (let ([urls (tell panel URLs)])
                   (for/list ([i (in-range (tell #:type _NSUInteger urls count))])
                     (url->path-string (tell urls objectAtIndex: #:type _NSUInteger i))))
                 (list (url->path-string (tell panel URL))))))
      (hash-remove! pending keep)
      (release panel)
      (done paths))
    (hash-set! pending keep #t)
    (define handler
      (objc-block (_fun #:atomic? #t #:keep keep _pointer _NSInteger -> _void) finished #:keep keep))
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
    (define keep (box null))
    (define (finished blk response)
      (define i (- response NSAlertFirstButtonReturn))
      (hash-remove! pending keep)
      (release alert)
      (done (and (<= 0 i) (< i (length buttons)) i)))
    (hash-set! pending keep #t)
    (cond
      [ns-window
       (tellv alert beginSheetModalForWindow: ns-window
              completionHandler: #:type _pointer
              (objc-block (_fun #:atomic? #t #:keep keep _pointer _NSInteger -> _void) finished #:keep keep))]
      [else
       ;; no window to attach a sheet to: app-modal, which runs AppKit's loop until it is answered
       (finished #f (tell #:type _NSInteger alert runModal))])))
