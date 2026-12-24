#lang racket/base
;; What GNOME's shell is told of an application, beside its windows (rally #344).
(require ffi/unsafe ffi/unsafe/atomic "ffi.rkt" net/url-string net/url-structs)
(provide note-recent-document!)

(define-gtk gtk_recent_manager_get_default (_fun -> _pointer))
(define-gtk gtk_recent_manager_add_item (_fun _pointer _string/utf-8 -> _bool))

;; Once GTK has started. It files the entry under the application's name.
(define (note-recent-document! path)
  (define uri (url->string (path->url path)))
  (call-as-atomic (lambda () (gtk_recent_manager_add_item (gtk_recent_manager_get_default) uri)))
  (void))
