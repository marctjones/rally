#lang racket/base
;; Sending an XPS document to a printer (layer 3; rally #557), so that its text stays text: Windows gives it as it is to a printer driver that
;; takes XPS, as "Microsoft Print to PDF" does, and turns it into the calls of GDI for any other.
;;
;;   (xps-prints?)           whether this Windows can
;;   (xps-job printer title output mode)   -> three procedures that send a document a piece at a time, so that none of it is held here. Each
;;                           answers a procedure of foreign calls only, for an OS thread, and the raw memory to free after it
;;                           printer: its name; output: the file to print to, or #f; mode: the bytes of its DEVMODEW, or #f for the
;;                           printer's own settings
;;       (start)             'started, or 'not-started when nothing went and there is nothing to end
;;       (send bytes)        'sent or 'failed. The bytes are one after another the document's file
;;       (end whole?)        once, after 'started: waits until the job has ended. 'printed or 'failed; whole? #f: gives it up
;;
;; Microsoft calls StartXpsPrintJob unsupported and names an interface of a dozen objects in its place, but every Windows since 7 has it. Where
;; it is gone, or does not start, print.rkt sends pictures.
(require "../../../platform/private/system-library.rkt" (rename-in racket/contract/base [-> c:->]) ffi/unsafe "ffi.rkt" "com.rkt")
(provide (contract-out [xps-prints? (c:-> boolean?)]
                       [xps-job (c:-> string? string? (or/c #f string?) (or/c #f bytes?) (values procedure? procedure? procedure?))]))

(define (from library name type)
  (define lib (and (eq? (system-type 'os) 'windows) (system-library library #:fail (lambda () #f))))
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

(define PRINT-SCHEMA 1) (define WHOLE-JOB 2) (define INFINITE #xFFFFFFFF) (define XPS_JOB_COMPLETED 1)
(define write! (com-method 4 'IXpsPrintJobStream::Write _pointer _uint32 _pointer))
(define close! (com-method 5 'IXpsPrintJobStream::Close))                    ; IXpsPrintJobStream's
(define seek! (com-method 5 'IStream::Seek _int64 _uint32 _pointer))
(define copy-to! (com-method 7 'IStream::CopyTo _pointer _uint64 _pointer _pointer))
(define cancel! (com-method 3 'IXpsPrintJob::Cancel))
(define status! (com-method 4 'IXpsPrintJob::GetJobStatus _pointer))
(define piece (* 1024 1024))

(define (ok? hr) (>= hr 0))
(define (kept bs) (define p (malloc (max 1 (bytes-length bs)) 'raw)) (memcpy p bs (bytes-length bs)) p)
(define-abi-fact STATUS-SIZE 24 #:c "sizeof(XPS_JOB_STATUS)")
(define-abi-fact STATUS-COMPLETION 16 #:c "offsetof(XPS_JOB_STATUS, completion)")
(define answers-size (max STATUS-SIZE (* 4 (ctype-sizeof _pointer))))
(define (answers) (define p (malloc answers-size 'raw)) (memset p 0 answers-size) p)      ; what calls write their answers to: four pointers, or a job's status
(define (pointer out n) (ptr-ref out _pointer n))
(define (place out n) (ptr-add out (* (ctype-sizeof _pointer) n)))

(define (xps-job printer title output mode)
  (define-values (job to ended) (values #f #f #f))      ; the job, its document's stream, and the event that says it has ended
  (define (start)
    (define-values (name* title* output* mode* out)
      (values (wide-string printer) (wide-string title) (and output (wide-string output)) (and mode (kept mode)) (answers)))
    ;; The settings as a print ticket. -> a stream at its start, or #f
    (define (ticket)
      (and (ok? (make-stream! #f 1 (place out 3)))
           (let ([stream (pointer out 3)])
             (define made?
               (and (ok? (open-provider! name* PRINT-SCHEMA (place out 0)))
                    (let* ([provider (pointer out 0)] [hr (write-ticket! provider (bytes-length mode) mode* WHOLE-JOB stream)])
                      (close-provider! provider)
                      (ok? hr))
                    (ok? (seek! stream 0 0 #f))))
             (cond [made? stream] [else (com-release! stream) #f]))))
    (define (start-calls)
      (define settings (and mode (ticket)))
      (cond
        [(and mode (not settings)) 'not-started]
        [else
         (set! ended (make-event #f 1 0 #f))
         (memset out 0 answers-size)
         (define started? (ok? (start! name* title* output* #f ended #f 0 (place out 0) (place out 1) (if settings (place out 2) #f))))
         (cond
           [started?
            (set! job (pointer out 0))
            (set! to (pointer out 1))
            (define settings-to (and settings (pointer out 2)))
            ;; a job whose settings did not go is ended as one that failed
            (define told? (or (not settings) (and (ok? (copy-to! settings settings-to #xFFFFFFFFFFFFFFFF #f #f)) (ok? (close! settings-to)))))
            (when settings (com-release! settings-to) (com-release! settings))
            (if told? 'started 'failed)]
           [else
            (when (pointer out 0) (com-release! (pointer out 0)))
            (when settings (com-release! settings))
            (close-handle! ended)
            'not-started])]))
    (values start-calls (filter values (list name* title* output* mode* out))))
  (define (send bs)
    (define-values (document size out) (values (kept bs) (bytes-length bs) (answers)))
    (values (lambda ()
              (let loop ([at 0])
                (if (= at size) 'sent
                    (let ([n (min piece (- size at))])
                      (if (ok? (write! to (ptr-add document at) n out)) (loop (+ at n)) 'failed)))))
            (list document out)))
  (define (end whole?)
    (define out (answers))
    (values (lambda ()
              (define sent? (and whole? (ok? (close! to))))
              (unless sent? (cancel! job))
              (wait! ended INFINITE)
              (define printed? (and (ok? (status! job out)) (= XPS_JOB_COMPLETED (ptr-ref out _int32 'abs STATUS-COMPLETION)) sent?))
              (com-release! to)
              (com-release! job)
              (close-handle! ended)
              (if printed? 'printed 'failed))
            (list out)))
  (values start send end))
