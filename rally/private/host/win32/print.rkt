#lang racket/base
;; The Windows backend's print dialog (layer 3; rally #283): comdlg32's PrintDlgW, on an OS thread of its own as the other dialogs
;; are (dialogs.rkt). Windows prints no PDF by itself, so each page goes to the printer as a picture, as fine as the printer
;; is up to most-dpi, on the interface thread once the person has answered.
;;
;;   (win32-print-service show-dialog! owner)     backend.rkt's: (show-dialog! dialog answer->event); owner: window -> its HWND or #f
(require ffi/unsafe "ffi.rkt" "dialogs.rkt" "../../tree/print-service.rkt" "../../drawing/print-page.rkt"
         (only-in "../../drawing/gfx.rkt" render-picture fill-rect!) (only-in "../../drawing/color.rkt" rgba) (submod "../../drawing/picture.rkt" stored)
         (only-in "../native/backend.rkt" host-call))
(provide win32-print-service)

(define most-dpi 300)

(define-cstruct _PRINTDLGW
  ([lStructSize _DWORD] [hwndOwner _HWND] [hDevMode _HGLOBAL] [hDevNames _HGLOBAL] [hDC _HDC] [Flags _DWORD]
   [nFromPage _WORD] [nToPage _WORD] [nMinPage _WORD] [nMaxPage _WORD] [nCopies _WORD]
   [hInstance _HINSTANCE] [lCustData _intptr] [lpfnPrintHook _pointer] [lpfnSetupHook _pointer]
   [lpPrintTemplateName _pointer] [lpSetupTemplateName _pointer] [hPrintTemplate _HGLOBAL] [hSetupTemplate _HGLOBAL])
  #:malloc-mode 'raw)
(define-cstruct _DOCINFOW ([cbSize _int] [lpszDocName _pointer] [lpszOutput _pointer] [lpszDatatype _pointer] [fwType _DWORD])
  #:malloc-mode 'raw)
(define-comdlg32 PrintDlgW (_wfun #:blocking? #t _PRINTDLGW-pointer -> _BOOL))
;; a printer that is a file asks here where to put it
(define-gdi32 StartDocW (_wfun #:blocking? #t _HDC _DOCINFOW-pointer -> _int))
(define-gdi32 StartPage (_wfun _HDC -> _int))
(define-gdi32 EndPage (_wfun _HDC -> _int))
(define-gdi32 EndDoc (_wfun _HDC -> _int))
(define-gdi32 AbortDoc (_wfun _HDC -> _int))
(define-gdi32 GetDeviceCaps (_wfun _HDC _int -> _int))
(define-gdi32 SetStretchBltMode (_wfun _HDC _int -> _int))
(define-gdi32 StretchDIBits (_wfun _HDC _int _int _int _int _int _int _int _int _bytes _BITMAPINFOHEADER-pointer _UINT _DWORD -> _int))
(define PD_PAGENUMS #x2) (define PD_NOSELECTION #x4) (define PD_RETURNDC #x100) (define PD_RETURNDEFAULT #x400)
(define PD_USEDEVMODECOPIESANDCOLLATE #x40000)
(define DM_ORIENTATION #x1) (define DM_PAPERSIZE #x2) (define DMORIENT_PORTRAIT 1) (define DMORIENT_LANDSCAPE 2)
(define HORZ-DPI 88) (define VERT-DPI 90) (define PHYSICALWIDTH 110) (define PHYSICALHEIGHT 111) (define PHYSICALOFFSETX 112) (define PHYSICALOFFSETY 113)
(define HALFTONE 4)

(define ((print-pages! show-dialog! owner) window title pages done)
  (define hwnd (owner window))
  (and hwnd
       (let-values ([(name landscape?) (page-paper (car pages))])
         (show-dialog! (print-dialog hwnd title (length pages) name landscape?)
                       ;; answer: the printer's device context, with the document begun, and the first and last page; or #f
                       (lambda (answer) (host-call (lambda () (done (and answer (print-to! (car answer) (pages-asked pages answer))))))))
         #t)))
(define (pages-asked pages answer)
  (for/list ([p (in-list pages)] [n (in-naturals 1)] #:when (<= (cadr answer) n (caddr answer))) p))

(define (print-dialog hwnd title count paper landscape?)
  (define most (min count 65535))
  (define asked
    (make-PRINTDLGW (ctype-sizeof _PRINTDLGW) #f #f #f #f PD_RETURNDEFAULT 1 most 1 most 1 #f 0 #f #f #f #f #f #f))
  (define name (wide-string title))
  (define job (make-DOCINFOW (ctype-sizeof _DOCINFOW) name #f #f 0))
  (make-dialog
   (lambda ()
     ;; the default printer's settings first, without a dialog, to say in them what paper the pages are for
     (unless (zero? (PrintDlgW asked)) (set-paper! (PRINTDLGW-hDevMode asked) paper landscape?))
     (set-PRINTDLGW-hwndOwner! asked hwnd)
     (set-PRINTDLGW-Flags! asked (bitwise-ior PD_RETURNDC PD_NOSELECTION PD_USEDEVMODECOPIESANDCOLLATE))
     (cond [(zero? (PrintDlgW asked)) (CommDlgExtendedError)]
           [else (positive? (StartDocW (PRINTDLGW-hDC asked) job))]))
   ;; result: a number, comdlg32's error or 0 for cancelled; or whether the document has begun
   (lambda (result)
     (for ([h (in-list (list (PRINTDLGW-hDevMode asked) (PRINTDLGW-hDevNames asked)))] #:when h) (GlobalFree h))
     (define dc (PRINTDLGW-hDC asked))
     (cond [(eq? result #t)
            (if (zero? (bitwise-and (PRINTDLGW-Flags asked) PD_PAGENUMS))
                (list dc 1 count)
                (list dc (PRINTDLGW-nFromPage asked) (PRINTDLGW-nToPage asked)))]
           [else (when (and (number? result) (positive? result)) (log-warning "rally win32: print dialog failed: CommDlgExtendedError ~a" result))
                 (when dc (DeleteDC dc))
                 #f]))
   (list name asked job)))

;; Says the paper in a DEVMODEW, whose fields are at these places in wingdi.h. Paper Windows has no code for stays the printer's.
(define (set-paper! handle paper landscape?)
  (define mode (and handle (GlobalLock handle)))
  (when mode
    (define code (assq paper '((letter . 1) (legal . 5) (a3 . 8) (a4 . 9) (a5 . 11))))
    (ptr-set! mode _int16 'abs 76 (if landscape? DMORIENT_LANDSCAPE DMORIENT_PORTRAIT))
    (when code (ptr-set! mode _int16 'abs 78 (cdr code)))
    (ptr-set! mode _DWORD 'abs 72 (bitwise-ior (ptr-ref mode _DWORD 'abs 72) DM_ORIENTATION (if code DM_PAPERSIZE 0)))
    (GlobalUnlock handle)
    (void)))

;; Prints the pages in the document that has begun on dc, and lets go of dc -> whether all of them went.
(define (print-to! dc pages)
  (define ended? #f)
  (dynamic-wind
   void
   (lambda ()
     (SetStretchBltMode dc HALFTONE)
     (define printed? (for/and ([p (in-list pages)]) (print-page! dc p)))
     (set! ended? (and printed? (positive? (EndDoc dc))))
     ended?)
   (lambda ()
     (unless ended? (AbortDoc dc))
     (DeleteDC dc))))

;; In the middle of the paper, smaller when the paper is.
(define (print-page! dc page)
  (define (cap n) (GetDeviceCaps dc n))
  (define-values (dots-x dots-y) (values (/ (cap HORZ-DPI) 72) (/ (cap VERT-DPI) 72)))
  (define-values (paper-w paper-h) (values (cap PHYSICALWIDTH) (cap PHYSICALHEIGHT)))
  ;; whole points, so that the picture is as large as what is drawn
  (define (whole v) (inexact->exact (ceiling v)))
  (define-values (w h) (values (whole (print-page-width page)) (whole (print-page-height page))))
  (define fit (min 1 (/ (+ paper-w 1) (* (print-page-width page) dots-x)) (/ (+ paper-h 1) (* (print-page-height page) dots-y))))
  (define-values (to-w to-h) (values (whole (* w dots-x fit)) (whole (* h dots-y fit))))
  (define (middle room size offset) (- (whole (/ (- room size) 2)) (cap offset)))
  (define picture
    (render-picture w h #:scale (/ (min most-dpi (cap HORZ-DPI)) 72)
                    (lambda (g) (fill-rect! g (rgba 255 255 255) 0 0 w h) ((print-page-draw page) g))))
  (define-values (wide high) (values (picture-wide picture) (picture-high picture)))
  (define header (make-BITMAPINFOHEADER (ctype-sizeof _BITMAPINFOHEADER) wide (- high) 1 32 BI_RGB 0 0 0 0 0))
  (and (positive? (StartPage dc))
       (positive? (StretchDIBits dc (middle paper-w to-w PHYSICALOFFSETX) (middle paper-h to-h PHYSICALOFFSETY) to-w to-h
                                 0 0 wide high (picture-stored picture) header DIB_RGB_COLORS SRCCOPY))
       (positive? (EndPage dc))))

(define (win32-print-service show-dialog! owner) (print-service (print-pages! show-dialog! owner)))
