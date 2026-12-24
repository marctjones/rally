#lang racket/base
;; Drag and drop as AppKit has it (layer 3, macOS only; rally #16): what a dragging pasteboard holds as Rally's
;; drag-data and back, NSDragOperation masks as actions, and the start of a dragging session. backend.rkt's view is the
;; session's source and the destination of every drag over it.
;;
;;   (accept-drags! view)              the view hears of drags that carry a form of the clipboard's, files that are only
;;                                     promised, or a Rally drag, of this process or another
;;   (pasteboard-data pb)              -> drag-data, or #f when it holds no form: the text and the files are read, and the rest
;;                                     when it is asked for, for as long as pb holds this same drag
;;   (promised-files? pb)              whether its files are yet to be written by who drags them (rally #293)
;;   (drag-items data)                 -> retained NSPasteboardItems, as a clip is copied. Makes the clip's values, so it is
;;                                     not to be called in a pool or on the pump's thread
;;   (mask->actions m) (actions->mask as) (action->operation a)
;;   (begin-session! view event items picture x y)
;;                                     picture: a picture or #f, its top left at (x, y) in the view. From the pump's thread
(require ffi/unsafe racket/list (only-in racket/file make-temporary-directory) "ffi.rkt" (only-in "app.rkt" queue-event! post-dummy-event)
         (only-in "present.rkt" picture->ns-image) (only-in "../../drawing/picture.rkt" picture-size) "../../tree/drag.rkt"
         (only-in "../native/backend.rkt" host-call) "pasteboard.rkt")
(provide accept-drags! pasteboard-data promised-files? drag-items mask->actions actions->mask action->operation begin-session!)

(import-class NSArray NSDictionary NSDraggingItem NSURL NSPasteboard NSFilePromiseReceiver NSOperationQueue)
(define-appkit NSPasteboardTypeString _id)
(define-appkit NSPasteboardTypeHTML _id)
(define-appkit NSPasteboardTypeRTF _id)
(define-appkit NSPasteboardTypePNG _id)
(define-appkit NSPasteboardTypeTIFF _id)
(define-appkit NSPasteboardTypeFileURL _id)
;; Every drag of Rally's has it, so that a view hears of one with a form of a program's own, or with only a value.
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
           (ns-array (append (list NSPasteboardTypeString NSPasteboardTypeHTML NSPasteboardTypeRTF NSPasteboardTypePNG
                                   NSPasteboardTypeTIFF NSPasteboardTypeFileURL (cast rally-type _NSString _id))
                             (items-of (tell NSFilePromiseReceiver readableDraggedTypes)))))))

;; ---- what a drag from elsewhere carries -----------------------------------------------------------------

(define (promised-files? pb)
  (and (null? (pasteboard-files pb)) (tell pb availableTypeFromArray: (tell NSFilePromiseReceiver readableDraggedTypes)) #t))

(define (pasteboard-data pb)
  (define files (pasteboard-files pb))
  (define held (pasteboard-forms pb))
  (define forms (if (and (not (memq 'files held)) (promised-files? pb)) (append held '(files)) held))
  (and (pair? forms)
       (arriving-drag-data #:text (ns->string (tell pb stringForType: NSPasteboardTypeString)) #:files files #:forms forms
                           #:read (reader (tell #:type _NSString pb name) (tell #:type _NSInteger pb changeCount)))))

;; Reads the pasteboard of that name for as long as its contents are what they were: the next drag has the same one.
(define ((reader name count) wanted folder on-answer)
  (define (pasteboard) (tell NSPasteboard pasteboardWithName: #:type _NSString name))
  (define (same?) (with-autorelease (= count (tell #:type _NSInteger (pasteboard) changeCount))))
  (let next ([wanted wanted])
    (define (answer form v) (if v (on-answer form v) (next (cdr wanted))))
    (cond
      [(or (null? wanted) (not (same?))) (on-answer #f #f)]
      [(and (eq? (car wanted) 'files) (with-autorelease (promised-files? (pasteboard))))
       (take-promised! pasteboard (or folder (make-temporary-directory "rally-drop-~a"))
                       (lambda (paths) (answer 'files (and (pair? paths) paths))))]
      [else (answer (car wanted) (pasteboard-ref pasteboard (car wanted)))])))

;; Has the source write the files it promised into folder. (done paths) runs once, on the interface thread, when the last
;; of them is there or has failed; paths are those that came. A source may give each file a receiver of its own, or all of
;; them one, which says how many there are once it has been asked (NSFilePromiseReceiver.h).
(define (take-promised! pasteboard folder done)
  (define paths '())     ; newest first
  (define waiting #f)    ; how many are still to come, once that is known
  (define came 0)
  (define receivers '())
  (define (finish!)
    (for-each release receivers)
    (queue-event! (host-call (lambda () (done (reverse paths)))))
    (post-dummy-event))
  (define (over?) (and waiting (>= came waiting)))
  (define (arrived! path)
    (set! came (add1 came))
    (when path (set! paths (cons path paths)))
    (define last? (over?))
    (when last? (finish!))
    (not last?))
  (with-autorelease
    (set! receivers
          (map retain (items-of (tell (pasteboard) readObjectsForClasses: (ns-array (list (tell NSFilePromiseReceiver class)))
                                      options: (tell NSDictionary dictionary)))))
    (define to (tell NSURL fileURLWithPath: #:type _NSString (if (path? folder) (path->string folder) folder)))
    (define read (and (pair? receivers) (file-block arrived!)))
    (for ([r (in-list receivers)])
      (tellv r receivePromisedFilesAtDestination: to options: (tell NSDictionary dictionary)
             operationQueue: (tell NSOperationQueue mainQueue) reader: read))
    (set! waiting (for/sum ([r (in-list receivers)]) (max 1 (tell #:type _NSUInteger (tell r fileNames) count))))
    ;; none to come, or all of them came while they were asked for
    (when (over?) (finish!))))

;; ---- a drag of our own ------------------------------------------------------------------------------------

(define (drag-items data)
  (define made (made-parts (drag-data-clip data)))
  (with-autorelease
    (define items (pasteboard-items made))
    (void (tell #:type _BOOL (first items) setString: #:type _NSString "" forType: #:type _NSString rally-type))
    items))

;; Lets go of the items.
(define (begin-session! view event items picture x y)
  (define-values (w h) (if picture (picture-size picture) (values 1 1)))
  (define frame (make-NSRect (make-NSPoint (exact->inexact x) (exact->inexact y)) (make-NSSize (exact->inexact w) (exact->inexact h))))
  (define image (and picture (picture->ns-image picture)))
  (define dragged
    (for/list ([i (in-list items)] [n (in-naturals)])
      (define d (tell (tell NSDraggingItem alloc) initWithPasteboardWriter: i))
      (tellv i release)
      (tellv d setDraggingFrame: #:type _NSRect frame contents: (and (zero? n) image))
      d))
  (void (tell view beginDraggingSessionWithItems: (ns-array dragged) event: event source: view))
  (for ([d (in-list dragged)]) (tellv d release))
  (when image (tellv image release)))
