#lang racket/base
;; Bundled fonts (layer 0; design §10, "Type"): Inter, shipped unmodified in fonts/ with its SIL Open
;; Font License, registered for this process only, so a theme can name it; the system font stands
;; in where registration fails or Inter lacks a script. Never installs anything for the user.
;;
;;   (register-font-file! path)   -> #t when this process can now use the fonts in path
;;   (ensure-inter!)              -> "Inter" when Inter is usable (bundled and registered now, or
;;                                   installed), else #f. Registers once; later calls answer the same.
;;
;; How each system registers a file for one process:
;;   Linux    fontconfig's FcConfigAppFontAddFile on the current configuration (what Pango reads)
;;   macOS    CoreText's CTFontManagerRegisterFontsForURL with the process scope
;;   Windows  GDI's AddFontResourceExW with FR_PRIVATE (untested: Pango may read fonts through
;;            DirectWrite, which does not see these; then the system font is used)
;; Registering must come before the first text is laid out in that face; a theme module calls
;; ensure-inter! when it is loaded.
(require (rename-in racket/contract/base [-> -->]) racket/runtime-path ffi/unsafe (only-in racket/draw get-face-list))
(provide
 (contract-out
  [register-font-file! (--> path-string? boolean?)]
  [ensure-inter! (--> (or/c #f string?))]
  [inter-files (listof path?)]))

(define-runtime-path fonts-dir "fonts")
(define inter-files (list (build-path fonts-dir "Inter-Regular.ttf") (build-path fonts-dir "Inter-SemiBold.ttf")))

(define (lib name . versions)
  (with-handlers ([exn:fail? (lambda (e) #f)]) (ffi-lib name versions)))

(define (register-font-file! path)
  (define p (path->complete-path path))
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (case (system-type 'os)
      [(unix)
       (define fc (lib "libfontconfig" "1" ""))
       (and fc
            (let ([current (get-ffi-obj "FcConfigGetCurrent" fc (_fun -> _pointer))]
                  [add (get-ffi-obj "FcConfigAppFontAddFile" fc (_fun _pointer _path -> _int))])
              (not (zero? (add (current) p)))))]
      [(macosx)
       (define cf (lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation"))
       (define ct (lib "/System/Library/Frameworks/CoreText.framework/CoreText"))
       (and cf ct
            (let* ([bytes (path->bytes p)]
                   [url ((get-ffi-obj "CFURLCreateFromFileSystemRepresentation" cf
                                      (_fun _pointer _bytes _long _bool -> _pointer))
                         #f bytes (bytes-length bytes) #f)]
                   [ok ((get-ffi-obj "CTFontManagerRegisterFontsForURL" ct
                                     (_fun _pointer _int _pointer -> _bool))
                        url 1 #f)])                ; kCTFontManagerScopeProcess
              ((get-ffi-obj "CFRelease" cf (_fun _pointer -> _void)) url)
              ok))]
      [(windows)
       (define gdi (lib "gdi32"))
       (and gdi
            (positive? ((get-ffi-obj "AddFontResourceExW" gdi (_fun _string/utf-16 _uint _pointer -> _int))
                        (path->string p) #x10 #f)))]     ; FR_PRIVATE
      [else #f])))

(define inter #f)
(define (ensure-inter!)
  (unless inter
    (define registered? (for/and ([f (in-list inter-files)]) (register-font-file! f)))
    (set! inter (if (or registered? (member "Inter" (get-face-list))) "Inter" 'none)))
  (and (string? inter) inter))
