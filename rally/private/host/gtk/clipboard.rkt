#lang racket/base
;; The system's clipboard (layer 3, Linux only), and the answers of what is read from another program, a paste or a drag, which come from the pump
;; (clip.rkt reads and offers the forms).
(require ffi/unsafe/atomic "ffi.rkt" "../native/clip-parts.rkt" "../../tree/clipboard.rkt" "clip.rkt")
(provide answers-sema answer-later! deliver-answers! system-clipboard)

(define (gdk-clipboard) (gdk_display_get_clipboard (gdk_display_get_default)))
;; A paste does not wait (rally #61): the answer reaches on-answer from the pump once GTK has it, however long the
;; clipboard's owner takes. What reads it (clip.rkt) runs atomically inside a GLib iteration, so it only files the answer;
;; what a drag still holds is asked for in the same way.
(define answers '())             ; (vector on-answer form raw), newest first
(define answers-sema (make-semaphore 0))
(define (answer-later! on-answer form raw)
  (set! answers (cons (vector on-answer form raw) answers))
  (semaphore-post answers-sema))
(define (deliver-answers!)
  (define ready (reverse answers))
  (set! answers '())
  (for ([a (in-list ready)])
    (semaphore-try-wait? answers-sema)
    (define form (vector-ref a 1))
    (call-with-decoded form (lambda () (and form (decoded form (vector-ref a 2))))
                       (lambda (value) ((vector-ref a 0) (and value form) value)))))

(define system-clipboard
  (clipboard
   (lambda (wanted on-answer)
     (call-as-atomic
      (lambda ()
        (read-forms! (clipboard-source (gdk-clipboard)) wanted (lambda (form raw) (answer-later! on-answer form raw))))))
   (lambda (c)
     (define made (made-parts c))
     (call-as-atomic
      (lambda ()
        (define content (made->content made #f))
        (gdk_clipboard_set_content (gdk-clipboard) content)
        (g_object_unref content))))
   (lambda (on-forms)
     (on-forms (call-as-atomic (lambda () (formats->forms (gdk_clipboard_get_formats (gdk-clipboard)))))))))
