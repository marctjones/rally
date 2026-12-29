#lang racket/base
;; Sending an XPS document to a printer (layer 3; rally #557), so that its text stays text: Windows gives it as it is to a printer driver that
;; takes XPS, as "Microsoft Print to PDF" does, and turns it into the calls of GDI for any other.
;;
;;   (xps-prints?)           whether this Windows can
;;   (xps-calls printer title output mode document)   -> a procedure of foreign calls only, which waits until the job has ended, and the raw
;;                           memory it needs. printer: its name; output: the file to print to, or #f; mode: the bytes of its DEVMODEW, or #f
;;                           for the printer's own settings. The procedure answers 'printed, 'failed, or 'not-started when nothing went
;;
;; Microsoft calls StartXpsPrintJob unsupported and names an interface of a dozen objects in its place, but every Windows since 7 has it. Where
;; it is gone, or does not start, print.rkt sends pictures.
(require (rename-in racket/contract/base [-> c:->]) ffi/unsafe "ffi.rkt" "com.rkt")
(provide (contract-out [xps-prints? (c:-> boolean?)]
                       [xps-calls (c:-> string? string? (or/c #f string?) (or/c #f bytes?) bytes? (values procedure? (listof cpointer?)))]))

(define (from library name type)
  (define lib (and (eq? (system-type 'os) 'windows) (ffi-lib library #:fail (lambda () #f))))
  (and lib (get-ffi-obj name lib type (lambda () #f))))

;; printer, job, file, progress event, completion event, which pages and how many, then the job, the document's stream and the ticket's
(define start! (from "XpsPrint" "StartXpsPrintJob" (_fun #:blocking? #t _pointer _pointer _pointer _pointer _pointer _pointer _uint32 _pointer _pointer _pointer -> _int32)))
(define open-provider! (from "prntvpt" "PTOpenProvider" (_fun #:blocking? #t _pointer _uint32 _pointer -> _int32)))
(define write-ticket! (from "prntvpt" "PTConvertDevModeToPrintTicket" (_fun #:blocking? #t _pointer _uint32 _pointer _int _pointer -> _int32)))
(define close-provider! (from "prntvpt" "PTCloseProvider" (_fun #:blocking? #t _pointer -> _int32)))
(define make-stream! (from "ole32" "CreateStreamOnHGlobal" (_fun #:blocking? #t _pointer _int _pointer -> _int32)))
(define make-event (from "kernel32" "CreateEventW" (_fun _pointer _int _int _pointer -> _pointer)))
(define close-handle! (from "kernel32" "CloseHandle" (_fun _pointer -> _int)))
(define wait! (from "kernel32" "WaitForSingleObject" (_fun #:blocking? #t _pointer _uint32 -> _uint32)))
(define (xps-prints?) (and start! open-provider! write-ticket! close-provider! make-stream! #t))

(define PRINT-SCHEMA 1) (define WHOLE-JOB 2) (define INFINITE #xFFFFFFFF) (define COMPLETED 1)
(define write! (com-method 4 _pointer _uint32 _pointer))
(define close! (com-method 5))                    ; IXpsPrintJobStream's
(define seek! (com-method 5 _int64 _uint32 _pointer))
(define copy-to! (com-method 7 _pointer _uint64 _pointer _pointer))
(define cancel! (com-method 3))
(define status! (com-method 4 _pointer))
(define piece (* 1024 1024))

(define (xps-calls printer title output mode document)
  (define (kept bs) (define p (malloc (max 1 (bytes-length bs)) 'raw)) (memcpy p bs (bytes-length bs)) p)
  (define-values (name* title* output* mode* document*)
    (values (wide-string printer) (wide-string title) (and output (wide-string output)) (and mode (kept mode)) (kept document)))
  (define size (bytes-length document))
  ;; what calls write their answers to: four pointers, a count, and an XPS_JOB_STATUS, six numbers of 32 bits
  (define out (malloc 80 'raw))
  (memset out 0 80)
  (define (pointer n) (ptr-ref out _pointer n))
  (define (place n) (ptr-add out (* 8 n)))
  (define ok? (lambda (hr) (>= hr 0)))
  ;; The settings as a print ticket. -> a stream at its start, or #f
  (define (ticket)
    (and (ok? (make-stream! #f 1 (place 3)))
         (let ([stream (pointer 3)])
           (define made?
             (and (ok? (open-provider! name* PRINT-SCHEMA (place 0)))
                  (let* ([provider (pointer 0)] [hr (write-ticket! provider (bytes-length mode) mode* WHOLE-JOB stream)])
                    (close-provider! provider)
                    (ok? hr))
                  (ok? (seek! stream 0 0 #f))))
           (cond [made? stream] [else (com-release! stream) #f]))))
  (define (write-document! to)
    (let loop ([at 0])
      (or (= at size)
          (let ([n (min piece (- size at))])
            (and (ok? (write! to (ptr-add document* at) n (place 4))) (loop (+ at n)))))))
  (define (send!)
    (define settings (and mode (ticket)))
    (cond
      [(and mode (not settings)) 'not-started]
      [else
       (define ended (make-event #f 1 0 #f))
       (memset out 0 24)
       (define result
         (cond
           [(ok? (start! name* title* output* #f ended #f 0 (place 0) (place 1) (if settings (place 2) #f)))
            (define-values (job to settings-to) (values (pointer 0) (pointer 1) (and settings (pointer 2))))
            (define sent?
              (and (or (not settings) (and (ok? (copy-to! settings settings-to #xFFFFFFFFFFFFFFFF #f #f)) (ok? (close! settings-to))))
                   (write-document! to)
                   (ok? (close! to))))
            (unless sent? (cancel! job))
            (wait! ended INFINITE)
            (define printed? (and (ok? (status! job (place 5))) (= COMPLETED (ptr-ref out _int32 'abs (+ 40 16))) sent?))
            (com-release! to)
            (when settings (com-release! settings-to))
            (com-release! job)
            (if printed? 'printed 'failed)]
           [else (when (pointer 0) (com-release! (pointer 0))) 'not-started]))
       (close-handle! ended)
       (when settings (com-release! settings))
       result]))
  (values send! (filter values (list name* title* output* mode* document* out))))
