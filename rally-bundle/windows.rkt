#lang racket/base
;; The Windows application, a folder with its .exe, and an installer of it, made by Inno Setup from a script that is left
;; beside the folder, so that who signs the .exe can make the installer again. It installs for the person who runs it, with no
;; administrator's password, and gives Windows an uninstaller.
(require racket/contract/base racket/file racket/list racket/string "../rally/private/base/links.rkt" "build.rkt" "description.rkt" "notices.rkt" "exe-manifest.rkt")
(provide
 (contract-out
  [make-windows-application (-> app? path-string? path?)]
  [make-installer (-> app? path-string? path?)]
  [setup-script (-> app? (or/c 'x86_64 'aarch64 'i386) string?)]))
(module+ checks (provide find-inno-setup))     ; rally-tests/windows/bundle-checks.rkt

(define (exe-name a) (format "~a.exe" (app-name a)))
(define (script-path a folder) (build-path (path->complete-path folder) (format "~a.iss" (app-name a))))

;; The folder `name` in `folder`, which replaces one of the same name, and the installer's script beside it.
(define (make-windows-application a folder)
  (define result (build-path (path->complete-path folder) (app-name a)))
  (replace-folder! result)
  (define icon (app-icon a "ico"))
  (call-with-temporary-folder
   (lambda (work) (assemble-program! a (exe-name a) work result #:icon-flag "--ico" #:icon icon)))
  (set-exe-manifest! (build-path result (exe-name a)) (application-manifest))
  (write-program-notices! result (build-path result "licenses"))
  (when icon (copy-file icon (build-path result "setup.ico")))
  ;; a byte order mark tells Inno Setup that the script is UTF-8
  (call-with-output-file (script-path a folder) #:exists 'truncate
    (lambda (out) (write-string "\uFEFF" out) (write-string (setup-script a (system-type 'arch)) out)))
  result)

;; The installer in `folder`, from the script and the application there.
(define (make-installer a folder)
  (define compiler
    (or (find-inno-setup)
        (raise-user-error 'rally-bundle "Inno Setup 6.3 or later is not installed (jrsoftware.org); its script is ~a" (script-path a folder))))
  (run compiler "/Qp" (script-path a folder))
  (build-path (path->complete-path folder) (format "~a.exe" (installer-name a))))

(define (find-inno-setup)
  (or (find-executable-path "ISCC.exe")
      (for*/first ([root (in-list (list (getenv "ProgramFiles") (getenv "ProgramFiles(x86)")
                                        (let ([local (getenv "LOCALAPPDATA")]) (and local (build-path local "Programs")))))]
                   #:when root
                   [version (in-list '("Inno Setup 7" "Inno Setup 6"))]
                   [file (in-value (build-path root version "ISCC.exe"))]
                   #:when (file-exists? file))
        file)))

(define (installer-name a) (format "~a-~a-setup" (app-name a) (app-version a)))

;; ---- the script -------------------------------------------------------------------------------------

;; Paths in it are relative to its own folder. HKA is the person's part of the registry, or everybody's when an
;; administrator installs with /ALLUSERS.
(define (setup-script a arch)
  (define exe (string-append "{app}\\" (constant (exe-name a))))
  (define allowed (case arch [(x86_64) "x64compatible"] [(aarch64) "arm64"] [else #f]))
  (define (section name . lines) (string-append "[" name "]\r\n" (string-join (filter values lines) "\r\n") "\r\n\r\n"))
  (string-append
   (section "Setup"
            (format "AppId=~a" (app-identifier a))
            (format "AppName=~a" (constant (app-name a)))
            (format "AppVersion=~a" (app-version a))
            (format "DefaultDirName={autopf}\\~a" (constant (app-name a)))
            "DisableProgramGroupPage=yes"
            "PrivilegesRequired=lowest"
            "PrivilegesRequiredOverridesAllowed=commandline"
            (and allowed (format "ArchitecturesAllowed=~a" allowed))
            (and allowed (format "ArchitecturesInstallIn64BitMode=~a" allowed))
            (and (app-icon a "ico") (format "SetupIconFile=~a\\setup.ico" (app-name a)))
            (format "UninstallDisplayIcon=~a" exe)
            "OutputDir=."
            (format "OutputBaseFilename=~a" (installer-name a))
            (and (or (pair? (app-file-types a)) (pair? (app-link-schemes a))) "ChangesAssociations=yes"))
   ;; an older version's files, which this one may not have
   (section "InstallDelete" (entry "Type" 'filesandordirs "Name" "{app}\\lib"))
   (section "Files"
            (entry "Source" (string-append (app-name a) "\\*") "DestDir" "{app}" "Flags" '|ignoreversion recursesubdirs createallsubdirs|))
   (section "Icons" (entry "Name" (string-append "{autoprograms}\\" (constant (app-name a))) "Filename" exe))
   (let ([entries (append (append-map (lambda (t) (type-entries a t exe)) (app-file-types a))
                          (append-map (lambda (s) (link-entries a s exe)) (app-link-schemes a)))])
     (if (null? entries) "" (apply section "Registry" entries)))))
;; Under the person's own classes, or everybody's
(define (class-value key name data flag)
  (entry "Root" 'HKA "Subkey" (string-append "Software\\Classes\\" key) "ValueType" 'string "ValueName" name "ValueData" data "Flags" flag))

;; Links of the program's own (#641). A link can hold a quotation mark, after which Windows starts new arguments: start.rkt takes the one after
;; link-argument, and no more.
(define (link-entries a scheme exe)
  (list (class-value scheme "" (constant (string-append "URL:" (app-name a))) 'uninsdeletekey)
        (class-value scheme "URL Protocol" "" 'uninsdeletekey)
        (class-value (string-append scheme "\\DefaultIcon") "" (string-append exe ",0") 'uninsdeletekey)
        (class-value (string-append scheme "\\shell\\open\\command") "" (format "\"~a\" ~a \"%1\"" exe link-argument) 'uninsdeletekey)))

;; Windows offers the application for the type's files, and does not take them from another one.
(define (type-entries a type exe)
  (define class (format "~a.~a" (app-identifier a) (car (file-type-extensions type))))
  (define value class-value)
  (append
   (list (value class "" (constant (file-type-title type)) 'uninsdeletekey)
         (value (string-append class "\\DefaultIcon") "" (string-append exe ",0") 'uninsdeletekey)
         (value (string-append class "\\shell\\open\\command") "" (format "\"~a\" \"%1\"" exe) 'uninsdeletekey))
   (append*
    (for/list ([extension (in-list (file-type-extensions type))])
      (list (value (format ".~a\\OpenWithProgids" extension) class "" 'uninsdeletevalue)
            (value (format "Applications\\~a\\SupportedTypes" (constant (exe-name a))) (string-append "." extension) "" 'uninsdeletekey))))))

;; One line of parameters. A string is quoted, with its own quotes doubled; a symbol is a word of Inno Setup's.
(define (entry . names+values)
  (string-join
   (let loop ([l names+values])
     (if (null? l)
         '()
         (cons (format "~a: ~a" (car l)
                       (if (symbol? (cadr l)) (cadr l) (string-append "\"" (string-replace (cadr l) "\"" "\"\"") "\"")))
               (loop (cddr l)))))
   "; "))

;; Text where Inno Setup looks for constants such as {app}
(define (constant text) (string-replace text "{" "{{"))
