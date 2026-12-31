#lang racket/base
;; The Windows backend's print dialog (layer 3; rally #283): comdlg32's PrintDlgW, on an OS thread of its own as the other dialogs
;; are (dialogs.rkt). Once the person has answered, the pages go to the printer as an XPS document, whose text is text (xps-print.rkt, #557).
;; Where Windows does not take one, each page goes as a picture, as fine as the printer is up to most-dpi.
;;
;;   (win32-print-service show-dialog! owner)     backend.rkt's: (show-dialog! dialog answer->event); owner: window -> its HWND or #f
;;   (printer dc name output mode title)          what the person chose, for the host's checks: the device context, the printer's name, the
;;                                                file it prints to or #f, its DEVMODEW as bytes or #f, and the document's name
;;   (print-to! printer pages show-dialog! done #:pictures? #f #:on-progress void)   prints, and lets go of the device context; for the checks
;;                                                too. on-progress: how much of the pages is drawn, after each
(require "../../../platform/private/system-library.rkt" ffi/unsafe ffi/unsafe/define "ffi.rkt" "dialogs.rkt" "../../tree/print-service.rkt" "../../drawing/print-page.rkt" "xps-print.rkt"
         (only-in "../../drawing/gfx.rkt" render-picture fill-rect! call-with-transform call-with-translation) (only-in "../../drawing/color.rkt" rgba) (submod "../../drawing/picture.rkt" stored)
         (only-in "../native/backend.rkt" host-call))
(provide win32-print-service (struct-out printer) print-to!)

(struct printer (dc name output mode title))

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
(define winspool (and (eq? (system-type 'os) 'windows) (system-library "winspool.drv" #:fail (lambda () #f))))
(define-ffi-definer define-winspool winspool #:default-make-fail make-not-available)
(define-winspool OpenPrinterW (_wfun #:blocking? #t _pointer _pointer _pointer -> _BOOL))
(define-winspool ClosePrinter (_wfun #:blocking? #t _pointer -> _BOOL))
;; a printer that is a file asks here where to put it
(define-winspool StartDocDlgW (_wfun #:blocking? #t _pointer _DOCINFOW-pointer -> _intptr))
(define-gdi32 StartDocW (_wfun #:blocking? #t _HDC _DOCINFOW-pointer -> _int))
(define-gdi32 StartPage (_wfun #:blocking? #t _HDC -> _int))
(define-gdi32 EndPage (_wfun #:blocking? #t _HDC -> _int))
(define-gdi32 EndDoc (_wfun #:blocking? #t _HDC -> _int))
(define-gdi32 AbortDoc (_wfun #:blocking? #t _HDC -> _int))
(define-gdi32 GetDeviceCaps (_wfun _HDC _int -> _int))
(define-gdi32 SetStretchBltMode (_wfun _HDC _int -> _int))
(define-gdi32 StretchDIBits (_wfun #:blocking? #t _HDC _int _int _int _int _int _int _int _int _pointer _pointer _UINT _DWORD -> _int))
(define PD_PAGENUMS #x2) (define PD_NOSELECTION #x4) (define PD_RETURNDC #x100) (define PD_RETURNDEFAULT #x400)
(define PD_USEDEVMODECOPIESANDCOLLATE #x40000)
(define DM_ORIENTATION #x1) (define DM_PAPERSIZE #x2) (define DMORIENT_PORTRAIT 1) (define DMORIENT_LANDSCAPE 2)
(define HORZ-DPI 88) (define VERT-DPI 90) (define PHYSICALWIDTH 110) (define PHYSICALHEIGHT 111) (define PHYSICALOFFSETX 112) (define PHYSICALOFFSETY 113)
(define HALFTONE 4)

(define ((print-pages! show-dialog! owner) window title pages for-paper on-progress done)
  (define hwnd (owner window))
  (and hwnd
       (let-values ([(name landscape?) (page-paper (car pages))])
         (show-dialog! (print-dialog hwnd title (length pages) name landscape?)
                       ;; answer: the printer, and the first and last page; or #f
                       (lambda (answer)
                         (host-call
                          (lambda ()
                            (cond [answer
                                   (define-values (w h) (paper-points (printer-dc (car answer))))
                                   (print-to! (car answer) (pages-asked (pages-on pages for-paper w h) answer) show-dialog! done #:on-progress on-progress)]
                                  [else (done #f)])))))
         #t)))
(define (paper-points dc)
  (define (points size dots) (/ (* 72 (GetDeviceCaps dc size)) (GetDeviceCaps dc dots)))
  (values (points PHYSICALWIDTH HORZ-DPI) (points PHYSICALHEIGHT VERT-DPI)))
(define (pages-asked pages answer)
  (for/list ([p (in-list pages)] [n (in-naturals 1)] #:when (<= (cadr answer) n (caddr answer))) p))

(define (print-dialog hwnd title count paper landscape?)
  (define most (min count 65535))
  (define asked
    (make-PRINTDLGW (ctype-sizeof _PRINTDLGW) #f #f #f #f PD_RETURNDEFAULT 1 most 1 most 1 #f 0 #f #f #f #f #f #f))
  (define name (wide-string title))
  (define job (make-DOCINFOW (ctype-sizeof _DOCINFOW) name #f #f 0))
  (define handle (malloc _pointer 'raw))
  (make-dialog
   (lambda ()
     ;; the default printer's settings first, without a dialog, to say in them what paper the pages are for
     (unless (zero? (PrintDlgW asked)) (set-paper! (PRINTDLGW-hDevMode asked) paper landscape?))
     (set-PRINTDLGW-hwndOwner! asked hwnd)
     (set-PRINTDLGW-Flags! asked (bitwise-ior PD_RETURNDC PD_NOSELECTION PD_USEDEVMODECOPIESANDCOLLATE))
     (cond [(zero? (PrintDlgW asked)) (CommDlgExtendedError)]
           [else (ask-output (PRINTDLGW-hDevNames asked) job handle)]))
   ;; result: a number, comdlg32's error or 0 for cancelled; or what ask-output found
   (lambda (result)
     (define dc (PRINTDLGW-hDC asked))
     (define-values (names mode) (values (PRINTDLGW-hDevNames asked) (PRINTDLGW-hDevMode asked)))
     (define chosen
       (cond [(and (pair? result) dc names)
              (define-values (first last)
                (if (zero? (bitwise-and (PRINTDLGW-Flags asked) PD_PAGENUMS)) (values 1 +inf.0) (values (PRINTDLGW-nFromPage asked) (PRINTDLGW-nToPage asked))))
              (list (printer dc (device-name names) (and (cdr result) (wide-at (cast (cdr result) _intptr _pointer))) (and mode (mode-bytes mode)) title) first last)]
             [else (when (and (number? result) (positive? result)) (log-warning "rally win32: print dialog failed: CommDlgExtendedError ~a" result))
                   (when dc (DeleteDC dc))
                   #f]))
     (for ([h (in-list (list mode names))] #:when h) (GlobalFree h))
     chosen)
   (list name asked job handle)))

;; On the dialog's thread. -> (cons 'output address), the address of the name of the file that the person chose for a printer that is
;; one, #f for any other printer; or #f when they chose none. What Windows made for the name is not freed: nothing says how.
(define (ask-output names job handle)
  (define p (GlobalLock names))
  (define output (named-at p OUTPUT-NAME))
  ;; Print to file is a mark in the dialog, and then the port is this
  (when (for/and ([c (in-list FILE-PORT)] [i (in-naturals)]) (= c (ptr-ref output _uint16 i))) (set-DOCINFOW-lpszOutput! job output))
  (define chosen
    (if (zero? (OpenPrinterW (named-at p DEVICE-NAME) handle #f)) 0
        (begin0 (StartDocDlgW (ptr-ref handle _pointer) job)
                (ClosePrinter (ptr-ref handle _pointer)))))
  (GlobalUnlock names)
  (cond [(or (= chosen SP_APPABORT) (= chosen SP_USERABORT)) #f]
        [(<= last-error chosen 0) (cons 'output #f)]
        [else (cons 'output chosen)]))
(define FILE-PORT (map char->integer (string->list "FILE:\0")))
(define SP_APPABORT -2) (define SP_USERABORT -3) (define last-error -5)

(define (wide-at p) (wide->string p (let loop ([n 0]) (if (zero? (ptr-ref p _uint16 n)) n (loop (add1 n))))))
;; DEVNAMES: where in it the names of the driver, the printer and the port are, in units
(define-abi-fact DEVICE-NAME 2 #:c "offsetof(DEVNAMES, wDeviceOffset)")
(define-abi-fact OUTPUT-NAME 4 #:c "offsetof(DEVNAMES, wOutputOffset)")
(define (named-at names which) (ptr-add names (* 2 (ptr-ref names _uint16 'abs which))))
(define (device-name names)
  (define p (GlobalLock names))
  (begin0 (wide-at (named-at p DEVICE-NAME)) (GlobalUnlock names)))
;; DEVMODEW: its own size, and that of what the driver adds; then what says the paper
(define-abi-fact MODE-SIZE 68 #:c "offsetof(DEVMODEW, dmSize)")
(define-abi-fact MODE-EXTRA 70 #:c "offsetof(DEVMODEW, dmDriverExtra)")
(define-abi-fact MODE-FIELDS 72 #:c "offsetof(DEVMODEW, dmFields)")
(define-abi-fact MODE-ORIENTATION 76 #:c "offsetof(DEVMODEW, dmOrientation)")
(define-abi-fact MODE-PAPER 78 #:c "offsetof(DEVMODEW, dmPaperSize)")
(define (mode-bytes handle)
  (define p (GlobalLock handle))
  (define bs (make-bytes (min (GlobalSize handle) (+ (ptr-ref p _uint16 'abs MODE-SIZE) (ptr-ref p _uint16 'abs MODE-EXTRA)))))
  (memcpy bs p (bytes-length bs))
  (GlobalUnlock handle)
  bs)

;; Says the paper in a DEVMODEW. Paper Windows has no code for stays the printer's.
(define (set-paper! handle paper landscape?)
  (define mode (and handle (GlobalLock handle)))
  (when mode
    (define code (assq paper '((letter . 1) (legal . 5) (a3 . 8) (a4 . 9) (a5 . 11))))
    (ptr-set! mode _int16 'abs MODE-ORIENTATION (if landscape? DMORIENT_LANDSCAPE DMORIENT_PORTRAIT))
    (when code (ptr-set! mode _int16 'abs MODE-PAPER (cdr code)))
    (ptr-set! mode _DWORD 'abs MODE-FIELDS (bitwise-ior (ptr-ref mode _DWORD 'abs MODE-FIELDS) DM_ORIENTATION (if code DM_PAPERSIZE 0)))
    (GlobalUnlock handle)
    (void)))

;; Prints the pages and lets go of the device context; then done hears whether all of them went. A page is drawn on the interface
;; thread, in a turn of its own, and what goes to the printer goes on an OS thread while the windows go on (#559). A program that ends
;; meanwhile sends the rest first. next-step is what comes after a step with this result: foreign calls to make and memory to free after
;; them, or whether all is printed.
(define (print-to! p asked show-dialog! done #:pictures? [pictures? #f] #:on-progress [on-progress void])
  (define-values (drawn told) (values 0 0))
  (define pages
    (for/list ([page (in-list asked)])
      (print-page (print-page-width page) (print-page-height page) (lambda (g) ((print-page-draw page) g) (set! drawn (add1 drawn))))))
  (define (tell-progress!)
    (when (> drawn told)
      (set! told drawn)
      (on-progress (/ drawn (length pages)))))
  (define dc (printer-dc p))
  (define next-step (if (or pictures? (not (xps-prints?))) (picture-steps p pages) (xps-steps p pages)))
  (define over? #f)
  (define sent 'none)          ; what the last step came to, 'none while it is on its way
  (define (finish! printed?)
    (set! over? #t)
    (plumber-flush-handle-remove! at-exit)
    (unless printed? (AbortDoc dc))
    (DeleteDC dc))
  (define (step! result)
    ;; the program's own drawing may fail
    (define-values (calls memory) (with-handlers ([exn:fail? (lambda (e) (finish! #f) (done #f) (raise e))]) (next-step result)))
    (tell-progress!)
    (cond
      [(procedure? calls)
       (set! sent 'none)
       (show-dialog! (make-dialog (lambda () (let ([r (calls)]) (set! sent r) r)) values memory)
                     (lambda (result) (host-call (lambda () (unless over? (step! result))))))]
      [else (finish! calls) (done calls)]))
  (define at-exit
    (plumber-add-flush! (current-plumber)
                        (lambda (_handle)
                          (let wait () (when (eq? sent 'none) (sleep 0.01) (wait)))
                          (finish!
                           (let loop ([result sent])
                             (define-values (calls memory) (next-step result))
                             (cond [(procedure? calls)
                                    (define r (calls))
                                    (for-each free memory)
                                    (loop r)]
                                   [else calls]))))))
  (step! 'first))

;; As a document, a page at a time: what a page's pictures take is let go of before the next one is drawn.
(define (xps-steps p pages)
  (define-values (w h) (paper-points (printer-dc p)))
  (define-values (start send end) (xps-job (printer-name p) (printer-title p) (printer-output p) (printer-mode p)))
  (define-values (page! end!) (start-xps))
  (define left pages)
  (define stage 'pages)        ; then 'last once the document's end was sent, and 'over once the job was ended
  (define wrong #f)            ; what a page raised as it was drawn, which the program hears once the job is given up
  (define pictures #f)         ; the steps that send pictures, when Windows takes no document
  (define (over! whole?)
    (when (eq? stage 'pages) (end! ""))      ; the document is given up
    (set! stage 'over)
    (end whole?))
  (define (next-page!)
    (define bs (with-handlers ([exn:fail? (lambda (e) (set! wrong e) #f)]) (page! (on-paper (car left) w h))))
    (set! left (cdr left))
    (if bs (send bs) (over! #f)))
  (lambda (result)
    (cond
      [pictures (pictures result)]
      [(eq? result 'first) (start)]
      [(eq? result 'not-started)
       (end! "")
       (log-warning "rally win32: Windows took no XPS document for ~a, so the pages go as pictures" (printer-name p))
       (set! pictures (picture-steps p pages))
       (pictures 'first)]
      [(eq? stage 'over) (when wrong (raise wrong)) (values (eq? result 'printed) '())]
      [(eq? result 'failed) (over! #f)]
      [(eq? stage 'last) (over! #t)]
      [(pair? left) (next-page!)]
      [else (define bs (end! (printer-title p)))
            (set! stage 'last)
            (send bs)])))

(define (picture-steps p pages)
  (define dc (printer-dc p))
  (define left pages)
  (define ended? #f)           ; whether the last step was the document's end
  (lambda (result)
    (cond
      [(eq? result 'first)
       (define name (wide-string (printer-title p)))
       (define output (and (printer-output p) (wide-string (printer-output p))))
       (define job (make-DOCINFOW (ctype-sizeof _DOCINFOW) name output #f 0))
       (SetStretchBltMode dc HALFTONE)
       (values (lambda () (positive? (StartDocW dc job))) (filter values (list name output job)))]
      [(not result) (values #f '())]
      [ended? (values #t '())]
      [(null? left) (set! ended? #t) (values (lambda () (positive? (EndDoc dc))) '())]
      [else (define page (car left))
            (set! left (cdr left))
            (page-calls dc page)])))

;; A page for paper of w by h points: in its middle, smaller when the paper is. The paper lies as the first page does, and a page that lies
;; otherwise is turned.
(define (on-paper page0 w h)
  (define page (page-turned page0 w h))
  (define-values (page-w page-h) (values (print-page-width page) (print-page-height page)))
  ;; a printer's paper may be a hair smaller than its name says
  (define fit (min 1 (/ (+ w 1) page-w) (/ (+ h 1) page-h)))
  (print-page w h (lambda (g)
                    (call-with-translation g (/ (- w (* page-w fit)) 2) (/ (- h (* page-h fit)) 2)
                                           (lambda () (call-with-transform g 0 0 #:scale fit (lambda () ((print-page-draw page) g))))))))

;; In the middle of the paper, smaller when the paper is. The paper lies as the first page does, and one that lies otherwise is turned.
(define (page-calls dc page0)
  (define (cap n) (GetDeviceCaps dc n))
  (define-values (dots-x dots-y) (values (/ (cap HORZ-DPI) 72) (/ (cap VERT-DPI) 72)))
  (define-values (paper-w paper-h) (values (cap PHYSICALWIDTH) (cap PHYSICALHEIGHT)))
  (define page (page-turned page0 paper-w paper-h))
  ;; whole points, so that the picture is as large as what is drawn
  (define (whole v) (inexact->exact (ceiling v)))
  (define-values (w h) (values (whole (print-page-width page)) (whole (print-page-height page))))
  (define fit (min 1 (/ (+ paper-w 1) (* (print-page-width page) dots-x)) (/ (+ paper-h 1) (* (print-page-height page) dots-y))))
  (define-values (to-w to-h) (values (whole (* w dots-x fit)) (whole (* h dots-y fit))))
  (define (middle room size offset) (- (whole (/ (- room size) 2)) (cap offset)))
  (define-values (x y) (values (middle paper-w to-w PHYSICALOFFSETX) (middle paper-h to-h PHYSICALOFFSETY)))
  (define picture
    (render-picture w h #:scale (/ (min most-dpi (cap HORZ-DPI)) 72)
                    (lambda (g) (fill-rect! g (rgba 255 255 255) 0 0 w h) ((print-page-draw page) g))))
  (define-values (wide high) (values (picture-wide picture) (picture-high picture)))
  ;; memory that stays where it is while other threads run
  (define size (bytes-length (picture-stored picture)))
  (define pixels (malloc size 'raw))
  (memcpy pixels (picture-stored picture) size)
  (define header (malloc (ctype-sizeof _BITMAPINFOHEADER) 'raw))
  (memcpy header (make-BITMAPINFOHEADER (ctype-sizeof _BITMAPINFOHEADER) wide (- high) 1 32 BI_RGB 0 0 0 0 0) (ctype-sizeof _BITMAPINFOHEADER))
  (values (lambda ()
            (and (positive? (StartPage dc))
                 (positive? (StretchDIBits dc x y to-w to-h 0 0 wide high pixels header DIB_RGB_COLORS SRCCOPY))
                 (positive? (EndPage dc))))
          (list pixels header)))

(define (win32-print-service show-dialog! owner) (print-service (print-pages! show-dialog! owner)))
