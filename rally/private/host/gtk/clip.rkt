#lang racket/base
;; What GDK's clipboard and its drags carry, as Rally's clips (layer 3, Linux only; rally #380): each form by its MIME
;; types, and text and files by the types GTK converts by itself. backend.rkt's clipboard and drag.rkt are over this.
;;
;;   (made->content made mark)    made: a clip's made-parts -> a GdkContentProvider, the caller's: one with all of them; mark: a MIME type to add, or #f
;;   (formats->forms formats)     the forms that a GdkContentFormats has, best first
;;   (read-forms! from wanted done)    from: a clip-source; reads the first of wanted it holds, then (done form raw), once, in a
;;                                callback; form #f: none. A form that cannot be read gives way to the next
;;   (decoded form raw)           raw as a clip's value, or #f. Runs a decoder, so not in a callback
;;   clipboard-source  drop-source     GDK's two kinds: (clip-source pointer formats read-async read-finish value-async value-finish)
;;
;; All but decoded are called in atomic mode.
(require ffi/unsafe racket/list "ffi.rkt" "../native/callback.rkt" "../native/clip-parts.rkt")
(provide made->content formats->forms read-forms! decoded clipboard-source drop-source)

;; ---- names ---------------------------------------------------------------------------------------------

(define picture-types '("image/png" "image/jpeg" "image/bmp" "image/gif"))   ; those that read-picture reads
(define own-prefix "application/x-")
(define (types-of form)
  (case form
    [(html) '("text/html")]
    [(rtf) '("text/rtf" "application/rtf")]
    [(picture) picture-types]
    [(text) '("text/plain;charset=utf-8")]               ; as bytes, whose number can be watched. Else by GTK's own type
    [(files) '()]                                        ; by GTK's own type
    [else (list (string-append own-prefix form))]))      ; a MIME type has a slash, or GDK passes it over
(define (own-form type)
  (define m (regexp-match #rx"^application/x-([A-Za-z0-9-]+([.][A-Za-z0-9-]+)+)$" type))
  (and m (cadr m)))
(define (gtype-of form) (case form [(text) G_TYPE_STRING] [(files) (gdk_file_list_get_type)] [else #f]))

(define (has-gtype? formats type)
  (define all (gdk_content_formats_union_deserialize_gtypes (gdk_content_formats_ref formats)))
  (begin0 (gdk_content_formats_contain_gtype all type) (gdk_content_formats_unref all)))
(define (has-type? formats type) (gdk_content_formats_contain_mime_type formats type))
(define (mime-types formats)
  (define-values (all n) (gdk_content_formats_get_mime_types formats))
  (if all (for/list ([i (in-range n)]) (bytes->string/utf-8 (ptr-ref all _bytes i) #\?)) '()))

(define (holds? formats form)
  (define type (gtype-of form))
  (if type (has-gtype? formats type) (ormap (lambda (t) (has-type? formats t)) (types-of form))))
(define (formats->forms formats)
  (append (filter (lambda (form) (holds? formats form)) '(text html rtf picture files))
          (remove-duplicates (filter-map own-form (mime-types formats)))))

;; ---- writing ---------------------------------------------------------------------------------------------

(define-abi-fact GVALUE-SIZE 24 #:c "sizeof(GValue)")
(define (value-provider type set-value!)
  (define v (malloc 'raw GVALUE-SIZE))
  (memset v 0 GVALUE-SIZE)
  (g_value_init v type)
  (set-value! v)
  (begin0 (gdk_content_provider_new_for_value v)   ; copies it
          (g_value_unset v)
          (free v)))
(define (bytes-provider type bs)
  (define held (g_bytes_new bs (bytes-length bs)))
  (begin0 (gdk_content_provider_new_for_bytes type held) (g_bytes_unref held)))
(define (file-list paths)
  (define files (for/list ([p (in-list paths)]) (g_file_new_for_path (string->path p))))
  (begin0 (gdk_file_list_new_from_array files (length files))
          (for-each g_object_unref files)))

(define (made->content made mark)
  (define (providers-of part)
    (define v (cdr part))
    (case (car part)
      [(text) (list (value-provider G_TYPE_STRING (lambda (to) (g_value_set_string to v))))]
      [(files) (list (value-provider (gdk_file_list_get_type) (lambda (to) (g_value_take_boxed to (file-list v)))))]
      [(html) (list (bytes-provider "text/html" (string->bytes/utf-8 v)))]
      [(rtf) (define bs (string->bytes/latin-1 v (char->integer #\?)))
             (for/list ([t (in-list (types-of 'rtf))]) (bytes-provider t bs))]
      [(picture) (list (bytes-provider "image/png" v))]
      [else (list (bytes-provider (car (types-of (car part))) v))]))
  ;; the text before the files: GDK makes text/plain of a list of files too, their paths, and another application gets the
  ;; first provider that can make what it asks for
  (define-values (files others) (partition (lambda (part) (eq? (car part) 'files)) made))
  (define providers
    (append (append-map providers-of (append others files)) (if mark (list (bytes-provider mark #"1")) '())))
  (gdk_content_provider_new_union providers (length providers)))   ; takes them

;; ---- reading ---------------------------------------------------------------------------------------------

(struct clip-source (pointer formats read-async read-finish value-async value-finish))
(define (clipboard-source c)
  (clip-source c (gdk_clipboard_get_formats c) gdk_clipboard_read_async gdk_clipboard_read_finish
               gdk_clipboard_read_value_async gdk_clipboard_read_value_finish))
(define (drop-source d)
  (clip-source d (gdk_drop_get_formats d) gdk_drop_read_async gdk_drop_read_finish
               gdk_drop_read_value_async gdk_drop_read_value_finish))

;; Every GAsyncReadyCallback here is one function, whose user data is a number: which wait it ends.
(define async-type (callback-type (c-type "GAsyncReadyCallback" (_fun _pointer _pointer _intptr -> _void)) (void)))
(define waits (make-hasheqv))   ; number -> (object result -> any)
(define waited 0)
(define ready
  (foreign-callback
   (lambda (object result n)
     (define then (hash-ref waits n))
     (hash-remove! waits n)
     (then object result))
   async-type))
(define (when-ready then)
  (set! waited (add1 waited))
  (hash-set! waits waited then)
  waited)

(define (read-forms! from wanted done)
  ;; the formats go when the clipboard's owner changes: what is wanted of them is settled now
  (define held (filter (lambda (form) (holds? (clip-source-formats from) form)) wanted))
  (define types (for/list ([form (in-list held)])
                  (filter (lambda (t) (has-type? (clip-source-formats from) t)) (types-of form))))
  (let next ([held held] [types types])
    (cond
      [(null? held) (done #f #f)]
      [else
       (define form (car held))
       (define (answer raw) (if raw (done form raw) (next (cdr held) (cdr types))))
       (define type (gtype-of form))
       (cond
         [(pair? (car types)) (read-bytes! from form (car types) (if (eq? form 'text) (lambda (bs) (answer (and bs (utf-8-text bs)))) answer))]
         [(eq? form 'text) (read-value! from type (lambda (v) (define s (and v (g_value_get_string v))) (answer (and s (fits? 'text (string-length s)) s))))]
         [else (read-value! from type (lambda (v) (answer (and v (paths-of v)))))])])))
;; A program that ends its text with a zero, as C does, says so with the bytes too.
(define (utf-8-text bs)
  (define s (bytes->string/utf-8 (car (regexp-match #rx#"^[^\0]*" bs)) #\uFFFD))
  (and (fits? 'text (string-length s)) s))

(define normal-priority 0)
(define (read-value! from type take)
  ((clip-source-value-async from) (clip-source-pointer from) type normal-priority #f ready
   (when-ready (lambda (object result)
                 (define v ((clip-source-value-finish from) object result #f))   ; a GValue the result owns, or #f
                 (take v)))))

;; The bytes of the first of these MIME types, or #f. GDK gives a stream, which is read into memory.
(define (read-bytes! from form types take)
  (define names (malloc 'raw _pointer (add1 (length types))))
  (define strings (for/list ([t (in-list types)]) (raw-string t)))
  (for ([s (in-list (append strings (list #f)))] [i (in-naturals)]) (ptr-set! names _pointer i s))
  ((clip-source-read-async from) (clip-source-pointer from) names normal-priority #f ready
   (when-ready
    (lambda (object result)
      (define in ((clip-source-read-finish from) object result #f #f))
      (cond [in (pour! form in take) (g_object_unref in)]     ; the reading holds it
            [else (take #f)]))))
  (for-each free strings)      ; GDK has read the names by now
  (free names))
(define (raw-string s)
  (define bs (bytes-append (string->bytes/utf-8 s) #"\0"))
  (define p (malloc 'raw (bytes-length bs)))
  (memcpy p bs (bytes-length bs))
  p)
(define chunk 262144)
;; A piece at a time, for no longer than the bytes are as many as one of form may have. The last piece is empty.
(define (pour! form in take)
  (g_object_ref in)
  (define (end! bs) (g_object_unref in) (take bs))
  (let more ([pieces '()] [have 0])
    (g_input_stream_read_bytes_async
     in chunk normal-priority #f ready
     (when-ready
      (lambda (object result)
        (define held (g_input_stream_read_bytes_finish in result #f))
        (define piece
          (and held
               (let*-values ([(p size) (g_bytes_get_data held)] [(bs) (values (make-bytes size))])
                 (when p (memcpy bs p size))
                 bs)))
        (when held (g_bytes_unref held))
        (cond [(not piece) (end! #f)]
              [(zero? (bytes-length piece)) (end! (apply bytes-append (reverse pieces)))]
              [(fits? form (+ have (bytes-length piece)) 'bytes) (more (cons piece pieces) (+ have (bytes-length piece)))]
              [else (end! #f)]))))))

;; The local paths in a GValue that holds a GdkFileList, or #f; a file with none (on a share that is not mounted) is left out.
(define (paths-of value)
  (define all (gdk_file_list_get_files (g_value_get_boxed value)))   ; a GSList, ours; the files are not
  (define paths
    (let loop ([node all])
      (cond
        [(not node) '()]
        [else
         (define p (g_file_get_path (ptr-ref node _pointer 0)))
         (define rest (loop (ptr-ref node _pointer 'abs NEXT-AT)))
         (if p (cons (begin0 (path->string (cast p _pointer _path)) (g_free p)) rest) rest)])))
  (g_slist_free all)
  (and (pair? paths) paths))

(define (decoded form raw)
  (case form
    [(picture) (picture-from raw)]
    [(html) (bytes->string/utf-8 raw #\?)]
    [(rtf) (bytes->string/latin-1 raw)]
    [else raw]))
