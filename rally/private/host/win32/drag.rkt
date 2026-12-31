#lang racket/base
;; Drag and drop with other applications, through OLE (layer 3, Windows only; rally #311).
;;
;;   (start-drags!)                    before any window opens
;;   (make-target window hwnd scale post! closed?)   the window takes drags; scale and closed? are thunks
;;   (target-closes! t)                before the window goes
;;   (answer-drag! t action)           the driver's answer to the last host-drag-over or host-drop: an action or #f
;;   (begin-drag! data)                -> what run-drag! needs, or #f: a drag is under way, or the left button is up. Runs the
;;                                     program's code for the forms, so not in a callback. run-drag! must follow
;;   (run-drag! prepared hwnd actions picture scale)   -> the action done, or #f. Called where the pump dispatches: Windows loops until
;;                                     the drag is over, and dispatches timers meanwhile. picture: a picture or #f
;;
;; Our own drags need no COM object of ours: the shell makes the data object, which holds whatever format it is given, and the drop
;; source. A window's IDropTarget is one of ours. The picture beside the pointer is the shell's too: over our windows it shows when
;; we tell the shell's helper what our target is told.
(require (only-in racket/file make-temporary-directory) ffi/unsafe ffi/unsafe/atomic "ffi.rkt" "promised.rkt" (only-in "com.rkt" guid) "com-object.rkt" "clip.rkt" (only-in "surface.rkt" make-dib)
         "../native/turns.rkt" (only-in "../native/backend.rkt" host-drag-over host-drag-leave host-drop) "../../tree/drag.rkt"
         (submod "../../drawing/picture.rkt" stored))
(provide start-drags! make-target target-closes! answer-drag! begin-drag! run-drag!)

(define _POINTL _int64)   ; two 32-bit numbers in one register: x is the lower
(define-ole32 OleInitialize (_wfun _pointer -> _HRESULT))
(define-ole32 RegisterDragDrop (_wfun _HWND _pointer -> _HRESULT))
(define-ole32 RevokeDragDrop (_wfun _HWND -> _HRESULT))
(define-ole32 ReleaseStgMedium (_wfun _pointer -> _void))
(define-shell32 SHCreateDataObject (_wfun _pointer _UINT _pointer _pointer _pointer (object : (_ptr o _pointer atomic-interior))
                                          -> (result : _HRESULT) -> (and (not (negative? result)) object)))
(define-shell32 SHDoDragDrop (_wfun _HWND _pointer _pointer _DWORD _pointer -> _HRESULT))

(define IID_IDataObject (guid "0000010E-0000-0000-C000-000000000046"))
(define IID_IDropTarget (guid "00000122-0000-0000-C000-000000000046"))
(define CLSID_DragDropHelper (guid "4657278A-411B-11D2-839A-00C04FD918D0"))
(define IID_IDragSourceHelper (guid "DE5BF786-477A-11D2-839D-00C04FD918D0"))
(define IID_IDropTargetHelper (guid "4657278B-411B-11D2-839A-00C04FD918D0"))
(define DRAGDROP_S_DROP #x00040100)
(define S_OK 0)

(define (start-drags!)
  (define result (OleInitialize #f))
  (when (negative? result) (log-warning "rally win32: no drags with other applications (~a)" (hresult-text result))))
(define (hresult-text r) (string-append "0x" (number->string (bitwise-and r #xFFFFFFFF) 16)))

;; ---- effects and actions -------------------------------------------------------------------------------

(define (effects->actions e) (append (if (bitwise-bit-set? e 1) '(move) '()) (if (bitwise-bit-set? e 0) '(copy) '())))
(define (action->effect a) (case a [(copy) 1] [(move) 2] [else 0]))
(define (effect->action e) (let ([actions (effects->actions e)]) (and (pair? actions) (car actions))))
;; The keys as the drag has them, which may be another program's
(define (keys->mods keys)
  (for/list ([bit (in-list '(2 3 5))] [mod (in-list '(shift control alt))] #:when (bitwise-bit-set? keys bit)) mod))

;; ---- an IDataObject ------------------------------------------------------------------------------------

(define get-data! (com-call 3 'IDataObject::GetData _pointer _pointer))
(define set-data! (com-call 7 'IDataObject::SetData _pointer _pointer _BOOL))
(define enumerate! (com-call 8 'IDataObject::EnumFormatEtc _DWORD _pointer))
(define next! (com-call 3 'IEnumFORMATETC::Next _ULONG _pointer _pointer))

(define TYMED_HGLOBAL 1) (define DVASPECT_CONTENT 1) (define DATADIR_GET 1)
(define (zeroed n) (define p (malloc n 'atomic-interior)) (memset p 0 n) p)
(define (format-etc format) (make-FORMATETC format #f DVASPECT_CONTENT -1 TYMED_HGLOBAL))   ; -1: all of it

;; Another program tells these, and one that never says it is done would hold the interface.
(define most-formats 1000)
(define (object-formats object)
  (define out (zeroed (ctype-sizeof _pointer)))
  (define enumerator (and (not (negative? (enumerate! object DATADIR_GET out))) (ptr-ref out _pointer)))
  (define p (make-FORMATETC 0 #f 0 0 0))
  (define fetched (zeroed (ctype-sizeof _ULONG)))
  (cond
    [enumerator
     (begin0
       (let loop ([left most-formats])
         (cond
           [(and (positive? left) (= S_OK (next! enumerator 1 p fetched)))
            (define device (FORMATETC-ptd p))
            (when device (CoTaskMemFree device))
            (define format (FORMATETC-cfFormat p))
            (define memory? (bitwise-bit-set? (FORMATETC-tymed p) 0))
            (let ([more (loop (sub1 left))]) (if memory? (cons format more) more))]
           [else '()]))
       (com-give-back! enumerator))]
    [else '()]))
(define (object-ref object format proc)
  (define medium (make-STGMEDIUM 0 #f #f))
  (and (not (negative? (get-data! object (format-etc format) medium)))
       (begin0
         (and (= TYMED_HGLOBAL (STGMEDIUM-tymed medium)) (call-with-global (STGMEDIUM-hGlobal medium) proc))
         (ReleaseStgMedium medium))))
(define (object-source object)
  (source (lambda () (object-formats object)) (lambda (format proc) (object-ref object format proc))))

(define (object-set! object format bs)
  (define h (global-of bs))
  (when h
    (define medium (make-STGMEDIUM TYMED_HGLOBAL h #f))
    ;; the object owns the memory once it takes it
    (when (negative? (set-data! object (format-etc format) medium 1)) (GlobalFree h))))

;; ---- drags over a window -------------------------------------------------------------------------------

;; object: the IDropTarget. over: the data object of the drag that is over the window, kept, or #f; data: what it carries, a
;; drag-data or 'own, or #f; answer: 'asked, or what the driver said last
(struct target (window hwnd scale post! closed? [object #:mutable] [over #:mutable] [data #:mutable] [answer #:mutable]))

(define slowest-answer 50)   ; ms: Windows asks again many times a second, and gets the last answer meanwhile
(define slowest-drop 2000)   ; ms for the target to take what was dropped, since the source lets go of it then

(define dragging? #f)        ; one of our own is under way

(define (make-target window hwnd scale post! closed?)
  (define t (target window hwnd scale post! closed? #f #f #f #f))
  (call-as-atomic
   (lambda ()
     (define object (com-make drop-target-class t))
     (cond [(negative? (RegisterDragDrop hwnd object)) (com-give-back! object)]
           [else (set-target-object! t object)])))
  t)
(define (target-closes! t)
  (when (target-object t)
    (RevokeDragDrop (target-hwnd t))
    (com-give-back! (target-object t))
    (set-target-object! t #f))
  (let-go! t))
(define (answer-drag! t action) (set-target-answer! t action))

(define (let-go! t)
  (define object (target-over t))
  (set-target-over! t #f)
  (set-target-data! t #f)
  (set-target-answer! t #f)
  (when object (com-give-back! object)))

(define (arriving t object)
  (define from (object-source object))
  (define held (held-forms from))
  (define promised? (promised-files? ((source-formats from))))
  (define forms (if (and promised? (not (memq 'files held))) (append held '(files)) held))
  (define (now form) (and (memq form held) (let ([raw (raw-form form from)]) (and raw (decoded form raw)))))
  (define (there?) (and (target-over t) (ptr-equal? object (target-over t))))
  ;; Has the source give what it promised (#577). That can take longer than the drop may, so the object is kept until it is done.
  (define (promised-paths folder)
    (define files (call-as-atomic (lambda () (if (there?) (begin (com-keep! object) (promised-in (source-ref from))) #f))))
    (and files
         (let ([paths (dynamic-wind
                       void
                       (lambda () (write-promised! object files (or folder (make-temporary-directory "rally-drop-~a"))))
                       (lambda () (call-as-atomic (lambda () (com-give-back! object)))))])
           (and (pair? paths) paths))))
  ;; what is asked for in the target's #:on-drop, on another thread that has its turn meanwhile
  (define (read wanted folder on-answer)
    (define-values (form value)
      (for/fold ([form #f] [value #f]) ([w (in-list wanted)] #:break form)
        (define v
          (cond [(and promised? (eq? w 'files)) (promised-paths folder)]
                [else (define raw (call-as-atomic (lambda () (and (there?) (raw-form w from)))))
                      (and raw (decoded w raw))]))
        (if v (values w v) (values #f #f))))
    (on-answer form value))
  (and (pair? forms) (arriving-drag-data #:text (now 'text) #:files (or (now 'files) '()) #:forms forms #:read read)))

;; Tells the driver, and waits for what it says; otherwise is the answer when it takes too long.
(define (ask! t make keys place actions most otherwise)
  (define at (make-POINT (signed32 place) (signed32 (arithmetic-shift place -32))))
  (ScreenToClient (target-hwnd t) at)
  (define s ((target-scale t)))
  (set-target-answer! t 'asked)
  ((target-post! t) (make (target-window t) (/ (POINT-x at) s) (/ (POINT-y at) s) (target-data t) actions (keys->mods keys)))
  (give-turns #:until (lambda () (or ((target-closed? t)) (not (eq? (target-answer t) 'asked)))) #:most most)
  (when (eq? (target-answer t) 'asked) (set-target-answer! t otherwise))
  (target-answer t))
(define (signed32 n) (let ([low (bitwise-and n #xFFFFFFFF)]) (if (> low #x7FFFFFFF) (- low #x100000000) low)))

(define (over! t keys place effect)
  (define actions (effects->actions (ptr-ref effect _uint32)))
  (define answer (and (target-data t) (pair? actions) (ask! t host-drag-over keys place actions slowest-answer (target-answer t))))
  (unless answer (set-target-answer! t #f))
  (ptr-set! effect _uint32 (action->effect answer)))

(define (entered t object keys place effect)
  (let-go! t)
  (com-keep! object)
  (set-target-over! t object)
  (set-target-data! t (if dragging? 'own (arriving t object)))
  (over! t keys place effect)
  (help helper-enter! (target-hwnd t) object (place-pointer place) (ptr-ref effect _uint32))
  S_OK)
(define (moved t keys place effect)
  (over! t keys place effect)
  (help helper-over! (place-pointer place) (ptr-ref effect _uint32))
  S_OK)
(define (left t)
  (define told? (target-data t))
  (let-go! t)
  (when told? ((target-post! t) (host-drag-leave (target-window t))))
  (help helper-leave!)
  S_OK)
(define (dropped t object keys place effect)
  (define actions (effects->actions (ptr-ref effect _uint32)))
  (define taken? (and (target-data t) (target-answer t) (pair? actions)))
  (help helper-drop! object (place-pointer place) (if taken? (action->effect (target-answer t)) 0))
  (cond
    [taken?
     (ptr-set! effect _uint32 (action->effect (ask! t host-drop keys place actions slowest-drop #f)))
     (let-go! t)]
    [else
     (ptr-set! effect _uint32 0)
     (define told? (target-data t))
     (let-go! t)
     (when told? ((target-post! t) (host-drag-leave (target-window t))))])
  S_OK)
(define drop-target-class
  (com-class IID_IDropTarget
             'IDropTarget::DragEnter entered (com-type _pointer _DWORD _POINTL _pointer)
             'IDropTarget::DragOver moved (com-type _DWORD _POINTL _pointer)
             'IDropTarget::DragLeave left (com-type)
             'IDropTarget::Drop dropped (com-type _pointer _DWORD _POINTL _pointer)))

;; ---- the picture over our windows -----------------------------------------------------------------------

(define helper 'unasked)     ; the shell's IDropTargetHelper, or #f
(define helper-enter! (com-call 3 'IDropTargetHelper::DragEnter _HWND _pointer _pointer _DWORD))
(define helper-leave! (com-call 4 'IDropTargetHelper::DragLeave))
(define helper-over! (com-call 5 'IDropTargetHelper::DragOver _pointer _DWORD))
(define helper-drop! (com-call 6 'IDropTargetHelper::Drop _pointer _pointer _DWORD))
(define (help call . arguments)
  (when (eq? helper 'unasked) (set! helper (com-create CLSID_DragDropHelper IID_IDropTargetHelper)))
  (when helper (apply call helper arguments)))
(define (place-pointer place)
  (make-POINT (signed32 place) (signed32 (arithmetic-shift place -32))))

;; ---- a drag of our own ---------------------------------------------------------------------------------

;; Every drag of Rally's has this format, so that one with only a value is one too.
(define (rally-format) (RegisterClipboardFormatW "Rally Drag"))
(define (begin-drag! data)
  (cond
    [(or dragging? (not (key-down? VK_LBUTTON))) #f]
    [else
     (define formats (cons (cons (rally-format) (bytes 0)) (clip->formats (drag-data-clip data))))
     (set! dragging? #t)
     formats]))

(define (run-drag! formats hwnd actions picture scale)
  (dynamic-wind void (lambda () (drag-until-over! formats hwnd actions picture scale)) (lambda () (set! dragging? #f))))
(define (drag-until-over! formats hwnd actions picture scale)
  (define object (SHCreateDataObject #f 0 #f #f IID_IDataObject))
  (define effect (zeroed (ctype-sizeof _DWORD)))
  (define done
    (and object
         (begin
           (for ([f (in-list formats)]) (object-set! object (car f) (cdr f)))
           (when picture (set-picture! object picture scale))
           (= DRAGDROP_S_DROP (SHDoDragDrop hwnd object #f (apply bitwise-ior (map action->effect actions)) effect)))
         (or (effect->action (ptr-ref effect _uint32)) (moved-by-itself object))))
  (when object (com-give-back! object))
  done)
;; Explorer moves files itself. So that nobody deletes them again it answers that nothing was done, and says what was in here.
(define (moved-by-itself object)
  (effect->action (or (object-ref object (RegisterClipboardFormatW "Logical Performed DropEffect")
                                  (lambda (h p size) (if (>= size 4) (ptr-ref p _uint32) 0)))
                      0)))

(define init-from-bitmap! (com-call 3 'IDragSourceHelper::InitializeFromBitmap _pointer _pointer))
(define beside 12)           ; points from the pointer to the picture's corner
(define CLR_NONE #xFFFFFFFF)
;; ptOffset: where the pointer is in the picture; crColorKey: a colour that is not shown
(define-cstruct _SIZE ([cx _LONG] [cy _LONG]) #:malloc-mode 'atomic-interior)
(define-cstruct _SHDRAGIMAGE ([sizeDragImage _SIZE] [ptOffset _POINT] [hbmpDragImage _HBITMAP] [crColorKey _DWORD]) #:malloc-mode 'atomic-interior)
(define (set-picture! object picture scale)
  (define source-helper (com-create CLSID_DragDropHelper IID_IDragSourceHelper))
  (when source-helper
    (define-values (wide high) (values (picture-wide picture) (picture-high picture)))
    (define pixels (picture-stored picture))
    (define-values (bitmap bits) (make-dib wide high))
    (memcpy bits pixels (bytes-length pixels))
    (define offset (- (round (inexact->exact (* beside scale)))))
    (define image (make-SHDRAGIMAGE (make-SIZE wide high) (make-POINT offset offset) bitmap CLR_NONE))
    ;; the helper owns the bitmap once it takes it
    (when (negative? (init-from-bitmap! source-helper image object)) (DeleteObject bitmap))
    (com-give-back! source-helper)))
