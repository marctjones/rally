#lang racket/base
;; Drag and drop as GDK has it (layer 3, Linux only; rally #16): what a drop carries as Rally's drag-data and back,
;; GdkDragAction as actions, and the start and end of a drag. backend.rkt keeps a window's state and tells the driver.
;; Everything here is called in atomic mode.
;;
;;   (mask->actions m) (actions->mask as) (action->mask a)      a: 'move, 'copy or #f
;;   (read-drop! drop done)      reads what drop carries, as GTK gets it; then (done data) once, in a callback: a drag-data,
;;                               or #f when it holds neither text nor files
;;   (own-drop? drop)            whether a window of this process began it
;;   (begin-gdk-drag! surface device data actions picture)      -> a GdkDrag, ours to unref, or #f. picture: a bitmap or #f
;;   (keyboard-state)            the modifiers held now, as a GdkModifierType: GTK's drag events do not say
(require ffi/unsafe racket/class "../native/callback.rkt" "../../drag.rkt" "ffi.rkt")
(provide mask->actions actions->mask action->mask read-drop! own-drop? begin-gdk-drag! keyboard-state)

(define GDK_ACTION_COPY 1) (define GDK_ACTION_MOVE 2)
(define (mask->actions m)
  (append (if (zero? (bitwise-and m GDK_ACTION_MOVE)) '() '(move)) (if (zero? (bitwise-and m GDK_ACTION_COPY)) '() '(copy))))
(define (action->mask a) (case a [(move) GDK_ACTION_MOVE] [(copy) GDK_ACTION_COPY] [else 0]))
(define (actions->mask as) (for/fold ([m 0]) ([a (in-list as)]) (bitwise-ior m (action->mask a))))

(define (keyboard-state)
  (define seat (gdk_display_get_default_seat (gdk_display_get_default)))
  (define keyboard (and seat (gdk_seat_get_keyboard seat)))
  (if keyboard (gdk_device_get_modifier_state keyboard) 0))

;; ---- what a drop carries ------------------------------------------------------------------------------
(define (own-drop? drop) (and (gdk_drop_get_drag drop) #t))

(define async-type (callback-type (_fun _pointer _pointer _intptr -> _void) (void)))
(define reads (make-hasheqv))   ; number -> what takes the value, until it comes
(define read-count 0)
(define read-done
  (foreign-callback
   (lambda (drop result n)
     (define take (hash-ref reads n))
     (hash-remove! reads n)
     (take (gdk_drop_read_value_finish drop result #f)))   ; a GValue the result owns, or #f
   async-type))
(define (read-value! drop type take)
  (set! read-count (add1 read-count))
  (hash-set! reads read-count take)
  (gdk_drop_read_value_async drop type 0 #f read-done read-count))

(define (read-drop! drop done)
  ;; the types GTK can make of the formats that are offered
  (define formats (gdk_content_formats_union_deserialize_gtypes (gdk_content_formats_ref (gdk_drop_get_formats drop))))
  (define files? (gdk_content_formats_contain_gtype formats (gdk_file_list_get_type)))
  (define text? (gdk_content_formats_contain_gtype formats G_TYPE_STRING))
  (gdk_content_formats_unref formats)
  (define (finish files text) (done (and (or text (pair? files)) (drag-data #:text text #:files files))))
  (define (then-text files)
    (if text?
        (read-value! drop G_TYPE_STRING (lambda (v) (finish files (and v (guarded #f (g_value_get_string v))))))
        (finish files #f)))
  (if files?
      (read-value! drop (gdk_file_list_get_type) (lambda (v) (then-text (if v (guarded '() (paths-of v)) '()))))
      (then-text '())))

;; The local paths in a GValue that holds a GdkFileList; a file with none (on a share that is not mounted) is left out.
(define (paths-of value)
  (define all (gdk_file_list_get_files (g_value_get_boxed value)))   ; a GSList, ours; the files are not
  (define paths
    (let loop ([node all])
      (cond
        [(not node) '()]
        [else
         (define p (g_file_get_path (ptr-ref node _pointer 0)))
         (define rest (loop (ptr-ref node _pointer 1)))
         (if p (cons (begin0 (path->string (cast p _pointer _path)) (g_free p)) rest) rest)])))
  (g_slist_free all)
  paths)

;; ---- a drag of our own ---------------------------------------------------------------------------------
;; What only a drag from Rally has: one with neither text nor files is still a drag.
(define rally-type "application/x-rally-drag")

(define (value-provider type set-value!)
  (define v (malloc 'raw 24))   ; a GValue: a GType and two 8-byte unions
  (memset v 0 24)
  (g_value_init v type)
  (set-value! v)
  (begin0 (gdk_content_provider_new_for_value v)   ; copies it
          (g_value_unset v)
          (free v)))
(define (file-list paths)
  (define files (for/list ([p (in-list paths)]) (g_file_new_for_path (path->complete-path p))))
  (begin0 (gdk_file_list_new_from_array files (length files))
          (for-each g_object_unref files)))

(define (content-of data)
  (define mark (g_bytes_new #"1" 1))
  (define text (drag-data-text data))
  (define files (drag-data-files data))
  ;; the text before the files: GDK makes text/plain of a list of files too, their paths, and another
  ;; application gets the first provider that can make what it asks for
  (define providers
    (append (if text (list (value-provider G_TYPE_STRING (lambda (v) (g_value_set_string v text)))) '())
            (if (pair? files)
                (list (value-provider (gdk_file_list_get_type) (lambda (v) (g_value_take_boxed v (file-list files)))))
                '())
            (list (gdk_content_provider_new_for_bytes rally-type mark))))
  (g_bytes_unref mark)
  (gdk_content_provider_new_union providers (length providers)))   ; takes them

(define preview-offset 12)   ; right of and below the pointer, as the root shows a preview
(define (begin-gdk-drag! surface device data actions picture)
  (define content (content-of data))
  (define drag (gdk_drag_begin surface device content (actions->mask actions) 0.0 0.0))
  (g_object_unref content)
  (when (and drag picture)
    (define paintable (picture->paintable picture))
    (gtk_drag_icon_set_from_paintable drag paintable (- preview-offset) (- preview-offset))
    (g_object_unref paintable))
  drag)

;; bm (racket/draw) at its size in logical pixels, whatever its scale. A Cairo ARGB32 surface has the layout GDK calls
;; its default: premultiplied, in the byte order of a little-endian machine.
(define (picture->paintable bm)
  (define s (send bm get-handle))
  (cairo_surface_flush s)
  (define-values (w h stride) (values (cairo_image_surface_get_width s) (cairo_image_surface_get_height s) (cairo_image_surface_get_stride s)))
  (define bytes (g_bytes_new (cairo_image_surface_get_data s) (* stride h)))
  (define texture (gdk_memory_texture_new w h GDK_MEMORY_DEFAULT bytes stride))
  (g_bytes_unref bytes)
  (define snapshot (gtk_snapshot_new))
  (define-values (lw lh) (values (exact->inexact (send bm get-width)) (exact->inexact (send bm get-height))))
  (gtk_snapshot_append_texture snapshot texture (list 0.0 0.0 lw lh))
  (g_object_unref texture)
  (gtk_snapshot_free_to_paintable snapshot (list lw lh)))
