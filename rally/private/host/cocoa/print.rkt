#lang racket/base
;; The Cocoa host's print dialog (layer 3, macOS only; rally #283): the pages as a PDF, printed by PDFKit with AppKit's panel as a
;; sheet on the window. The panel offers no other paper than the pages', so for-paper is not asked. AppKit draws the preview and the pages itself, so no callback of ours runs meanwhile but the last.
;;
;;   (cocoa-print-service post! ns-window-of)     post! queues a host event; ns-window-of: window -> its NSWindow, or #f when closed
(require ffi/unsafe "ffi.rkt" (only-in "app.rkt" hidden?) "../../tree/print-service.rkt" "../../drawing/print-page.rkt" (only-in "../native/backend.rkt" host-call))
(provide cocoa-print-service)

(import-class NSObject NSData NSPrintInfo)
;; opened for its class, when something is first printed
(define (pdf-document)
  (ffi-lib "/System/Library/Frameworks/PDFKit.framework/PDFKit" #:fail (lambda () #f))
  (objc_lookUpClass "PDFDocument"))
(define kPDFPrintPageScaleDownToFit 2)
(define NSPaperOrientationLandscape 1)

(define ((print-pages! post! ns-window-of) window title pages _for-paper done)
  (define ns-window (ns-window-of window))
  (define PDFDocument (pdf-document))
  (define pdf (pages->pdf pages #:title title))
  (with-autorelease
    (define document
      (and ns-window PDFDocument
           (tell (tell PDFDocument alloc)
                 initWithData: (tell NSData dataWithBytes: #:type _bytes pdf length: #:type _NSUInteger (bytes-length pdf)))))
    (define operation
      (and document
           (tell document printOperationForPrintInfo: (print-info (car pages))
                 scalingMode: #:type _NSInteger kPDFPrintPageScaleDownToFit autoRotate: #:type _BOOL #t)))
    (cond
      ;; AppKit shows the sheet itself, and it could not be made transparent before it does: nobody is there to answer (#560)
      [(and operation hidden?)
       (release document)
       (post! (host-call (lambda () (done #f))))
       #t]
      [operation
       (retain operation)
       (define watcher (tell (tell RallyPrintWatcher alloc) init))
       (hash-set! watching watcher
                  (lambda (printed?)
                    (hash-remove! watching watcher)
                    ;; the operation is running and the watcher is the receiver of the call this runs in
                    (for ([o (in-list (list operation document watcher))]) (tellv o autorelease))
                    (post! (host-call (lambda () (done printed?))))))
       (tellv operation setJobTitle: #:type _NSString title)
       (tellv operation runOperationModalForWindow: ns-window delegate: watcher
              didRunSelector: #:type _SEL (selector printOperationDidRun:success:contextInfo:) contextInfo: #:type _pointer #f)
       #t]
      [else (release document) #f])))

;; The person's own print settings, on the paper of the first page. The pages have their margins in them.
(define (print-info page)
  (define info (tell (tell (tell NSPrintInfo sharedPrintInfo) copy) autorelease))
  (define-values (name landscape?) (page-paper page))
  (tellv info setPaperSize: #:type _NSSize (make-NSSize (exact->inexact (print-page-width page)) (exact->inexact (print-page-height page))))
  (when landscape? (tellv info setOrientation: #:type _NSInteger NSPaperOrientationLandscape))
  (tellv info setTopMargin: #:type _CGFloat 0.0)
  (tellv info setBottomMargin: #:type _CGFloat 0.0)
  (tellv info setLeftMargin: #:type _CGFloat 0.0)
  (tellv info setRightMargin: #:type _CGFloat 0.0)
  info)

(define watching (make-hash))   ; the delegate of an operation that runs -> what its answer does
(define-callback-class RallyPrintWatcher NSObject
  []
  [-a _void (printOperationDidRun: [_id operation] success: [_BOOL printed?] contextInfo: [_pointer info])
      (guarded (void)
        (define answer (hash-ref watching self #f))
        (when answer (answer printed?)))])

(define (cocoa-print-service post! ns-window-of) (print-service (print-pages! post! ns-window-of)))
