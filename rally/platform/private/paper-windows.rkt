#lang racket/base
;; Paper size on Windows. First the default printer's own setting, from its DEVMODE; without a printer, the user's region setting LOCALE_IPAPERSIZE (Settings > Time & language >
;; Region), the same DMPAPER_ codes a printer's DEVMODE uses: 1 Letter, 5 Legal, 8 A3, 9 A4, 11 A5.
(require "system-library.rkt" (rename-in racket/contract/base [-> c->]) ffi/unsafe "../paper.rkt")
(provide windows-paper-backend
         (contract-out [dmpaper->paper-size (c-> exact-integer? paper-size?)]))

(define kernel32 (and (eq? (system-type) 'windows) (system-library "kernel32.dll")))
(define GetLocaleInfoEx
  (and kernel32 (get-ffi-obj "GetLocaleInfoEx" kernel32 (_fun _pointer _uint32 _pointer _int -> _int))))
(define LOCALE_IPAPERSIZE #x100A)
(define LOCALE_RETURN_NUMBER #x20000000)

(define (dmpaper->paper-size code)
  (case code
    [(1) paper-letter] [(5) paper-legal] [(8) paper-a3] [(9) paper-a4] [(11) paper-a5]
    [else paper-a4]))

;; ---- the default printer --------------------------------------------------------------------
(define winspool (and (eq? (system-type) 'windows) (system-library "winspool.drv" #:fail (lambda () #f))))
(define-syntax-rule (define-spool name type)
  (define name (and winspool (get-ffi-obj (symbol->string 'name) winspool type (lambda () #f)))))
(define-spool GetDefaultPrinterW (_fun _pointer _pointer -> _int))
(define-spool OpenPrinterW (_fun _pointer (out : (_ptr o _pointer)) _pointer -> (ok : _int) -> (and (not (zero? ok)) out)))
(define-spool DocumentPropertiesW (_fun _pointer _pointer _pointer _pointer _pointer _uint32 -> _int32))
(define-spool ClosePrinter (_fun _pointer -> _int))
(define DM_OUT_BUFFER 2)
;; the fields of a DEVMODEW that say the paper: which are set, the DMPAPER_ code, and the length
;; and the width in tenths of a millimetre
(define-abi-fact FIELDS-AT 72 #:c "offsetof(DEVMODEW, dmFields)")
(define-abi-fact PAPER-AT 78 #:c "offsetof(DEVMODEW, dmPaperSize)")
(define-abi-fact LENGTH-AT 80 #:c "offsetof(DEVMODEW, dmPaperLength)")
(define-abi-fact WIDTH-AT 82 #:c "offsetof(DEVMODEW, dmPaperWidth)")
(define (devmode-paper dm)
  (define fields (ptr-ref dm _uint32 'abs FIELDS-AT))
  (define (field at) (ptr-ref dm _int16 'abs at))
  (define (has? bit) (not (zero? (bitwise-and fields bit))))
  (define known (and (has? 2) (memv (field PAPER-AT) '(1 5 8 9 11)) (dmpaper->paper-size (field PAPER-AT))))
  (define (points tenths) (* tenths 72 (/ 1 254)))
  (or known (and (has? 4) (has? 8) (positive? (field LENGTH-AT)) (positive? (field WIDTH-AT))
                 (paper-size-from-points (points (field WIDTH-AT)) (points (field LENGTH-AT))))))
(define (printer-paper-size)
  (define name (malloc 'atomic-interior 512 _uint16))
  (define units (malloc _uint32 'atomic-interior))
  (ptr-set! units _uint32 512)
  (define printer
    (and GetDefaultPrinterW OpenPrinterW DocumentPropertiesW ClosePrinter
         (not (zero? (GetDefaultPrinterW name units))) (OpenPrinterW name #f)))
  (and printer
       (let* ([size (DocumentPropertiesW #f printer name #f #f 0)]
              [dm (and (positive? size) (malloc size 'atomic-interior))]
              [got? (and dm (positive? (DocumentPropertiesW #f printer name dm #f DM_OUT_BUFFER)))])
         (ClosePrinter printer)
         (and got? (devmode-paper dm)))))

(define (windows-paper-size) (or (printer-paper-size) (region-paper-size)))
(define (region-paper-size)
  (define out (malloc _uint32 'atomic-interior))
  ;; NULL locale name: the user's default locale; with LOCALE_RETURN_NUMBER the answer is a DWORD
  ;; and the buffer's size is counted in WCHARs (2)
  (if (zero? (GetLocaleInfoEx #f (bitwise-ior LOCALE_IPAPERSIZE LOCALE_RETURN_NUMBER) out 2))
      paper-a4
      (dmpaper->paper-size (ptr-ref out _uint32))))

(define (windows-paper-backend)
  (make-paper-backend #:name 'windows #:default-paper-size windows-paper-size))
