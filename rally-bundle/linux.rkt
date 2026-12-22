#lang racket/base
;; The Linux application, a folder laid out as /usr is, and a Flatpak of it: one file that a person opens in GNOME
;; Software or installs with `flatpak install`. Flatpak, since the GTK 4 that Rally needs comes with GNOME's runtime, whatever
;; the distribution has, and since the desktop then knows the application's file types and icon with nothing more to do.
;;
;; The executable is called by the application's identifier. GTK gives the program's name to the desktop as the window's
;; application id, and GNOME finds the icon and the name by the .desktop file of that id.
(require racket/contract/base file/gzip racket/file racket/list racket/string racket/system xml "build.rkt" "description.rkt")
(provide
 (contract-out
  [make-linux-application (-> app? path-string? path?)]
  [make-flatpak (-> app? path-string? path-string? path?)]
  [desktop-entry (-> app? string?)]
  [mime-package (-> app? (or/c #f xexpr?))]
  [appstream-data (-> app? xexpr?)]
  [png-size (-> path-string? (or/c #f exact-positive-integer?))]))

(define gnome-version "51")   ; the runtime's; each is kept up for about a year (docs.flathub.org, Runtimes)
(define flathub "https://dl.flathub.org/repo/flathub.flatpakrepo")   ; where the runtime comes from

;; The folder `name` in `folder`, which replaces one of the same name.
(define (make-linux-application a folder)
  (define result (build-path (path->complete-path folder) (app-name a)))
  (define id (app-identifier a))
  (define (share . parts)
    (define file (apply build-path result "share" parts))
    (make-parent-directory* file)
    file)
  (replace-folder! result)
  ;; no --gui: that is GRacket, which on Linux brings GTK 3
  (call-with-temporary-folder (lambda (work) (assemble-program! a id work result #:gui? #f)))
  (display-to-file (desktop-entry a) (share "applications" (string-append id ".desktop")))
  (define types (mime-package a))
  (when types (call-with-output-file (share "mime" "packages" (string-append id ".xml")) (lambda (out) (write-document types out))))
  (define svg (app-icon a "svg"))
  (define png (app-icon a "png"))
  (when svg (copy-file svg (share "icons" "hicolor" "scalable" "apps" (string-append id ".svg"))))
  (when png
    (define side (png-size png))
    (unless (and side (<= side 512))
      (error 'rally-bundle "the png icon must be a square PNG file of at most 512 pixels: ~a" png))
    (copy-file png (share "icons" "hicolor" (format "~ax~a" side side) "apps" (string-append id ".png"))))
  result)

(define (write-document x out)
  (write-string "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n" out)
  (write-xexpr x out)
  (newline out))

;; The .flatpak in `folder`, for the kind of processor this runs on. It may show windows, draw on the graphics
;; card and send notifications; the description's flatpak clauses add what else the program needs.
(define (make-flatpak a application folder)
  (define flatpak (or (find-executable-path "flatpak") (raise-user-error 'rally-bundle "flatpak is not installed; the application is ~a" application)))
  (define id (app-identifier a))
  (define result (build-path (path->complete-path folder) (format "~a-~a.flatpak" (app-name a) (app-version a))))
  (call-with-temporary-folder
   (lambda (work)
     (define build (build-path work "build"))
     (define repository (build-path work "repository"))
     ;; build-init wants the runtime installed, and an SDK, which can be the runtime itself: nothing is compiled in it
     (unless (system* flatpak "info" "--show-ref" (format "org.gnome.Platform//~a" gnome-version))
       (raise-user-error 'rally-bundle "GNOME's runtime is not installed; the application is ~a. Install it with\n  flatpak remote-add --user --if-not-exists flathub ~a\n  flatpak install --user flathub org.gnome.Platform//~a"
                         application flathub gnome-version))
     (run flatpak "build-init" build id "org.gnome.Platform" "org.gnome.Platform" gnome-version)
     ;; cp keeps the links and the files' permissions
     (run (find-executable-path "cp") "-a" (build-path application 'same) (build-path build "files"))
     (add-store-entry! a (build-path build "files" "share" "app-info"))
     (apply run flatpak "build-finish" (format "--command=~a" id)
            "--socket=wayland" "--socket=fallback-x11" "--share=ipc" "--device=dri" "--talk-name=org.freedesktop.Notifications"
            (append (app-flatpak-options a) (list build)))
     (run flatpak "build-export" repository build)
     (run flatpak "build-bundle" (format "--runtime-repo=~a" flathub) repository result id)))
  result)

;; What GNOME Software shows of the file before it is installed: the name, the line under it and the icon. `flatpak
;; build-bundle` takes them from here, where flatpak-builder would have put them; without them the identifier is all there is.
(define (add-store-entry! a folder)
  (define id (app-identifier a))
  (define data (open-output-bytes))
  (write-document (appstream-data a) data)
  (define xmls (build-path folder "xmls"))
  (make-directory* xmls)
  (call-with-output-file (build-path xmls (string-append id ".xml.gz"))
    (lambda (out) (gzip-through-ports (open-input-bytes (get-output-bytes data)) out #f (current-seconds))))
  (define png (app-icon a "png"))
  (define side (and png (png-size png)))
  (when (memv side '(64 128))      ; the sizes that a bundle holds
    (define icons (build-path folder "icons" "flatpak" (format "~ax~a" side side)))
    (make-directory* icons)
    (copy-file png (build-path icons (string-append id ".png")))))

;; ---- what the desktop reads -------------------------------------------------------------------------

(define (desktop-entry a)
  (define id (app-identifier a))
  (define types (app-file-types a))
  (string-append
   ;; StartupNotify: the desktop gives a program the token that lets its window come to the front only when this says so
   "[Desktop Entry]\nType=Application\nTerminal=false\nStartupNotify=true\n"
   (format "Name=~a\n" (app-name a))
   (if (app-summary a) (format "Comment=~a\n" (app-summary a)) "")
   (format "Exec=~a~a\n" id (if (null? types) "" " %F"))
   (format "Icon=~a\n" id)
   (if (null? types)
       ""
       (format "MimeType=~a;\n" (string-join (remove-duplicates (for/list ([t (in-list types)]) (mime-of a t))) ";")))))

;; A type's own MIME type, or one made from the identifier for a type that only this application has
(define (mime-of a type)
  (or (file-type-mime type) (format "application/x-~a-~a" (app-identifier a) (car (file-type-extensions type)))))

;; What the system does not know yet: the made types. #f when there are none.
(define (mime-package a)
  (define made (filter-not file-type-mime (app-file-types a)))
  (and (pair? made)
       `(mime-info ([xmlns "http://www.freedesktop.org/standards/shared-mime-info"])
                   ,@(for/list ([type (in-list made)])
                       `(mime-type ([type ,(mime-of a type)])
                                   (comment ,(file-type-title type))
                                   ,@(for/list ([extension (in-list (file-type-extensions type))])
                                       `(glob ([pattern ,(string-append "*." extension)]))))))))

;; AppStream's collection of one application
(define (appstream-data a)
  (define id (app-identifier a))
  `(components ([version "0.14"] [origin "flatpak"])
               (component ([type "desktop-application"])
                          (id ,id)
                          (name ,(app-name a))
                          (summary ,(or (app-summary a) (app-name a)))
                          (launchable ([type "desktop-id"]) ,(string-append id ".desktop"))
                          (releases (release ([version ,(app-version a)] [timestamp ,(number->string (current-seconds))]))))))

;; How many pixels a square PNG file has along a side, from its first chunk; #f for any other file.
(define (png-size file)
  (define head (call-with-input-file file (lambda (in) (read-bytes 24 in))))
  (and (bytes? head) (= (bytes-length head) 24)
       (equal? (subbytes head 0 8) #"\211PNG\r\n\32\n")
       (let ([wide (integer-bytes->integer head #f #t 16 20)] [high (integer-bytes->integer head #f #t 20 24)])
         (and (= wide high) (positive? wide) wide))))
