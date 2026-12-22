#lang racket/base
;; Drag and drop as AppKit has it (layer 3, macOS only; rally #16): what a dragging pasteboard holds as Rally's
;; drag-data and back, NSDragOperation masks as actions, and the start of a dragging session. backend.rkt's view is the
;; session's source and the destination of every drag over it.
;;
;;   (accept-drags! view)              the view hears of drags that carry text, files, or a Rally drag of this process
;;   (pasteboard-data pb)              -> drag-data, or #f when it holds neither text nor files
;;   (drag-items data)                 -> retained NSPasteboardItems: one for each file, or one; the text is in the first
;;   (mask->actions m) (actions->mask as) (action->operation a)
;;   (begin-session! view event data picture x y)
;;                                     picture: a bitmap or #f, its top left at (x, y) in the view. From the pump's thread
(require ffi/unsafe racket/class racket/list "ffi.rkt" (only-in "present.rkt" bitmap->ns-image) "../../drag.rkt")
(provide accept-drags! pasteboard-data drag-items mask->actions actions->mask action->operation begin-session!)

(import-class NSArray NSPasteboardItem NSDraggingItem NSURL)
(define-appkit NSPasteboardTypeString _id)
(define-appkit NSPasteboardTypeFileURL _id)
;; What only this program's windows know: a drag that has neither text nor files is still one to them.
(define rally-type "io.github.marctjones.rally.drag")

(define copy-operation 1) (define generic-operation 4) (define move-operation 16) (define delete-operation 32)
;; "generic" lets the destination choose, and Command asks for it: a move. The Trash answers "delete": it was taken away.
(define (mask->actions m)
  (define (any? . bits) (for/or ([b (in-list bits)]) (not (zero? (bitwise-and m b)))))
  (append (if (any? move-operation generic-operation delete-operation) '(move) '()) (if (any? copy-operation) '(copy) '())))
(define (action->operation a) (case a [(move) move-operation] [(copy) copy-operation] [else 0]))
(define (actions->mask as)
  (for/fold ([m 0]) ([a (in-list as)])
    (bitwise-ior m (action->operation a) (if (eq? a 'move) (bitwise-ior generic-operation delete-operation) 0))))

(define (ns-array ids) (tell NSArray arrayWithObjects: #:type (_list i _id) ids count: #:type _NSUInteger (length ids)))
(define (items-of a) (if a (for/list ([i (in-range (tell #:type _NSUInteger a count))]) (tell a objectAtIndex: #:type _NSUInteger i)) '()))

(define (accept-drags! view)
  (with-autorelease
    (tellv view registerForDraggedTypes:
           (tell NSArray arrayWithObjects: #:type (_list i _id)
                 (list NSPasteboardTypeString NSPasteboardTypeFileURL (cast rally-type _NSString _id))
                 count: #:type _NSUInteger 3))))

(define (pasteboard-data pb)
  (define files
    (for*/list ([item (in-list (items-of (tell pb pasteboardItems)))]
                [s (in-value (tell item stringForType: NSPasteboardTypeFileURL))] #:when s
                [url (in-value (tell NSURL URLWithString: s))] #:when url
                [path (in-value (ns->string (tell url path)))] #:when path)   ; a file reference is resolved
      path))
  (define text (ns->string (tell pb stringForType: NSPasteboardTypeString)))
  (and (or text (pair? files)) (drag-data #:text text #:files files)))

(define (drag-items data)
  (define (item) (tell (tell NSPasteboardItem alloc) init))
  (define (set-string! i s type) (void (tell #:type _BOOL i setString: #:type _NSString s forType: type)))
  (define files (drag-data-files data))
  (define items
    (if (null? files)
        (list (item))
        (for/list ([f (in-list files)])
          (define i (item))
          (define path (path->string (path->complete-path f)))
          (set-string! i (ns->string (tell (tell NSURL fileURLWithPath: #:type _NSString path) absoluteString)) NSPasteboardTypeFileURL)
          i)))
  (when (drag-data-text data) (set-string! (first items) (drag-data-text data) NSPasteboardTypeString))
  (set-string! (first items) "" (cast rally-type _NSString _id))
  items)

(define (begin-session! view event data picture x y)
  (define-values (w h) (if picture (values (send picture get-width) (send picture get-height)) (values 1 1)))
  (define frame (make-NSRect (make-NSPoint (exact->inexact x) (exact->inexact y)) (make-NSSize (exact->inexact w) (exact->inexact h))))
  (define image (and picture (bitmap->ns-image picture)))
  (define dragged
    (for/list ([i (in-list (drag-items data))] [n (in-naturals)])
      (define d (tell (tell NSDraggingItem alloc) initWithPasteboardWriter: i))
      (tellv i release)
      (tellv d setDraggingFrame: #:type _NSRect frame contents: (and (zero? n) image))
      d))
  (void (tell view beginDraggingSessionWithItems: (ns-array dragged) event: event source: view))
  (for ([d (in-list dragged)]) (tellv d release))
  (when image (tellv image release)))
