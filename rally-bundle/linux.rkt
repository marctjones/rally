#lang racket/base
;; The Linux application, a folder laid out as /usr is, and two packages of it, each one file that a person installs. A .deb for
;; Debian, Ubuntu and what is made from them: it uses the distribution's GTK 4. A Flatpak for
;; the others and for older versions: GNOME's runtime brings the GTK 4 that Rally needs, whatever the distribution has.
;;
;; The executable is called by the application's identifier. GTK gives the program's name to the desktop as the window's
;; application id, and GNOME finds the icon and the name by the .desktop file of that id.
(require racket/contract/base file/gzip racket/file racket/list racket/path racket/port racket/string racket/system xml "build.rkt" "description.rkt" "notices.rkt" "web-page-rule.rkt")
(provide
 (contract-out
  [make-linux-application (-> app? path-string? path?)]
  [make-linux-packages (-> app? path-string? path-string? (listof path?))]
  [make-deb (-> app? path-string? path-string? path?)]
  [make-flatpak (-> app? path-string? path-string? path?)]
  [desktop-entry (->* (app?) (string?) string?)]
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
  (write-program-notices! result (build-path result "share" "doc" id "licenses"))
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

;; The packages whose tool this system has. Few systems have both, so one that cannot be made is told and the other still is.
(define (make-linux-packages a application folder)
  (define made
    (filter values
            (for/list ([make (in-list (list make-deb make-flatpak))])
              (with-handlers ([exn:fail:user? (lambda (e) (eprintf "~a\n" (exn-message e)) #f)])
                (make a application folder)))))
  (when (null? made) (raise-user-error 'rally-bundle "no package was made; the application is ~a" application))
  made)

;; ---- the .deb ---------------------------------------------------------------------------------------

;; The .deb in `folder`, for the kind of processor this runs on. The program has a folder of its own in /opt, where packages
;; from outside the distribution belong; the desktop finds the rest in /usr/share, and dpkg's triggers tell it.
(define (make-deb a application folder)
  (define dpkg-deb (or (find-executable-path "dpkg-deb") (raise-user-error 'rally-bundle "no .deb: dpkg-deb is not installed")))
  (define id (app-identifier a))
  (define package (string-downcase id))
  (define architecture (string-trim (with-output-to-string (lambda () (run (find-executable-path "dpkg") "--print-architecture")))))
  (define result (build-path (path->complete-path folder) (format "~a_~a_~a.deb" package (app-version a) architecture)))
  (call-with-temporary-folder
   (lambda (work)
     (define root (build-path work "root"))
     (define home (build-path root "opt" id))
     (define cp (find-executable-path "cp"))
     (make-directory* home)
     (make-directory* (build-path root "usr" "bin"))
     (for ([part (in-list '("bin" "lib"))])
       (run cp "-a" (build-path application part) home))
     (run cp "-a" (build-path application "share") (build-path root "usr"))
     (define command (format "/opt/~a/bin/~a" id id))
     (make-file-or-directory-link command (build-path root "usr" "bin" id))
     (display-to-file (desktop-entry a command) #:exists 'truncate
                      (build-path root "usr" "share" "applications" (string-append id ".desktop")))
     (make-directory* (build-path root "DEBIAN"))
     (define shows-pages (web-page-program root))
     (when shows-pages (add-web-page-rule! root id shows-pages))
     (display-to-file (deb-control a package architecture root) (build-path root "DEBIAN" "control"))
     (run (find-executable-path "chmod") "-R" "u+rwX,go+rX,go-w" root)     ; whatever the umask was
     (run dpkg-deb "--root-owner-group" "--build" root result)))
  result)

;; The program in `root` that shows web pages, a package's or one that cargo built, or #f: only an application that uses rally/web-page has it
(define (web-page-program root)
  (for/first ([f (in-directory root)] #:when (regexp-match? #rx"^(librally_webpage-.*|rally_webpage)$" (path->string (file-name-from-path f)))) f))
;; Its rule for AppArmor goes among the system's as the package is installed, where the system knows such rules, and away with it.
(define (add-web-page-rule! root id program)
  (define name (string-append id "-web-page"))
  (define kept (format "/opt/~a/~a.apparmor" id name))
  (define place (string-append "/etc/apparmor.d/" name))
  (display-to-file (web-page-rule (string-append "/" (path->string (find-relative-path (simple-form-path root) (simple-form-path program)))) name)
                   (build-path root (substring kept 1)))
  (define (script! file . lines)
    (define path (build-path root "DEBIAN" file))
    (display-to-file (string-append (string-join (list* "#!/bin/sh" "set -e" lines) "\n") "\n") path)
    (file-or-directory-permissions path #o755))
  (define parser? "command -v apparmor_parser > /dev/null")
  (script! "postinst"
           (format "if [ \"$1\" = configure ] && [ -e /etc/apparmor.d/abi/4.0 ] && ~a; then" parser?)
           (format "  cp ~a ~a" kept place)
           (format "  apparmor_parser -r -T -W ~a || true" place)      ; a container may have no AppArmor to load it into
           "fi")
  (script! "prerm"
           (format "if [ \"$1\" = remove -o \"$1\" = upgrade ] && [ -e ~a ]; then" place)
           (format "  if ~a; then apparmor_parser -R ~a || true; fi" parser? place)
           (format "  rm -f ~a /etc/apparmor.d/cache*/*/~a" place name)
           "fi"))

;; What dpkg reads. A field that the description's deb clauses give replaces the one here, but more dependencies are added.
(define (deb-control a package architecture root)
  (define needs (format "libgtk-4-1 (>= 4.10), libfontconfig1, libfreetype6, libstdc++6, zlib1g, libc6 (>= ~a)~a" (glibc-needed root)
                        (if (web-page-program root) ", libwebkit2gtk-4.1-0" "")))
  (define-values (depends given) (partition (lambda (f) (string-ci=? (car f) "Depends")) (app-deb-fields a)))
  (define own
    `(("Package" . ,package)
      ("Version" . ,(app-version a))
      ("Architecture" . ,architecture)
      ("Maintainer" . ,(app-name a))
      ("Installed-Size" . ,(number->string (quotient (+ (for/sum ([f (in-directory root)] #:unless (link-exists? f) #:when (file-exists? f)) (file-size f)) 1023) 1024)))
      ("Section" . "misc")
      ("Priority" . "optional")
      ("Depends" . ,(string-join (cons needs (map cdr depends)) ", "))
      ("Description" . ,(or (app-summary a) (app-name a)))))
  (define kept (filter-not (lambda (f) (assoc (car f) given string-ci=?)) own))
  (string-append* (for/list ([f (in-list (append kept given))]) (format "~a: ~a\n" (car f) (cdr f)))))

;; The newest version of the C library that a program or library in `root` asks for. The files name it, and it depends on the
;; computer they were built on.
(define (glibc-needed root)
  (define versions
    (for*/list ([f (in-directory root)]
                #:when (and (file-exists? f) (not (link-exists? f)) (equal? (call-with-input-file f (lambda (in) (read-bytes 4 in))) #"\177ELF"))
                [found (in-list (call-with-input-file f (lambda (in) (regexp-match* #rx#"GLIBC_2[.]([0-9]+)" in #:match-select cadr))))])
      (string->number (bytes->string/latin-1 found))))
  (format "2.~a" (apply max versions)))

;; ---- the Flatpak ------------------------------------------------------------------------------------

;; The .flatpak in `folder`, for the kind of processor this runs on. It may show windows and draw on the graphics
;; card, and notifications go through the desktop's portal, which asks for no leave (#570); the description's flatpak clauses add what else the program needs.
(define (make-flatpak a application folder)
  (define flatpak (or (find-executable-path "flatpak") (raise-user-error 'rally-bundle "no Flatpak: flatpak is not installed")))
  (define id (app-identifier a))
  (define result (build-path (path->complete-path folder) (format "~a-~a.flatpak" (app-name a) (app-version a))))
  (call-with-temporary-folder
   (lambda (work)
     (define build (build-path work "build"))
     (define repository (build-path work "repository"))
     ;; build-init wants the runtime installed, and an SDK, which can be the runtime itself: nothing is compiled in it
     (unless (system* flatpak "info" "--show-ref" (format "org.gnome.Platform//~a" gnome-version))
       (raise-user-error 'rally-bundle "no Flatpak: GNOME's runtime is not installed. Install it with\n  flatpak remote-add --user --if-not-exists flathub ~a\n  flatpak install --user flathub org.gnome.Platform//~a"
                         flathub gnome-version))
     (run flatpak "build-init" build id "org.gnome.Platform" "org.gnome.Platform" gnome-version)
     ;; cp keeps the links and the files' permissions
     (run (find-executable-path "cp") "-a" (build-path application 'same) (build-path build "files"))
     (add-store-entry! a (build-path build "files" "share" "app-info"))
     (apply run flatpak "build-finish" (format "--command=~a" id)
            "--socket=wayland" "--socket=fallback-x11" "--share=ipc" "--device=dri"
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

;; command: what starts the program, which a Flatpak finds by its name
(define (desktop-entry a [command (app-identifier a)])
  (define id (app-identifier a))
  (define types (append (remove-duplicates (for/list ([t (in-list (app-file-types a))]) (mime-of a t)))
                        (for/list ([scheme (in-list (app-link-schemes a))]) (string-append "x-scheme-handler/" scheme))))
  (string-append
   ;; StartupNotify: the desktop gives a program the token that lets its window come to the front only when this says so
   "[Desktop Entry]\nType=Application\nTerminal=false\nStartupNotify=true\n"
   (format "Name=~a\n" (app-name a))
   (if (app-summary a) (format "Comment=~a\n" (app-summary a)) "")
   (format "Exec=~a~a\n" command (cond [(null? types) ""] [(null? (app-link-schemes a)) " %F"] [else " %U"]))
   (if (or (app-icon a "svg") (app-icon a "png")) (format "Icon=~a\n" id) "")
   (if (null? types)
       ""
       (format "MimeType=~a;\n" (string-join types ";")))))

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
