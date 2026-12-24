#lang racket/base
;; Which files the system would run, were they opened (rally #48). `open` on macOS, xdg-open and ShellExecute start a
;; program and run a script as gladly as they show a document, and the system asks first only for some that came from
;; the internet. open-file (files.rkt) refuses what this says yes to.
;;
;; It is by the name and, for a file with leave to run, by its first bytes; a link counts as what it leads to. When in doubt
;; it is a program: refusing a document costs a person little.
(require racket/contract/base "os.rkt")
;; pathext: the endings Windows itself runs, as its variable PATHEXT has them.
(provide (contract-out [runs-when-opened? (->* (complete-path?) ((or/c 'macos 'windows 'unix) #:pathext (or/c #f string?)) boolean?)]))

;; Endings, in lower case, of what each system starts, or hands to something that runs it.
(define endings
  (hash 'macos '(".app" ".command" ".tool" ".terminal" ".inetloc" ".fileloc" ".jar" ".jnlp" ".py" ".pyc" ".pyw" ".pyz")
        'unix '(".desktop" ".appimage" ".run" ".jar" ".jnlp" ".exe" ".msi" ".bat")
        'windows '(".exe" ".com" ".scr" ".pif" ".cpl" ".bat" ".cmd" ".ps1" ".vbs" ".vbe" ".js" ".jse" ".wsf" ".wsh" ".hta" ".msc"
                   ".msi" ".msp" ".mst" ".reg" ".lnk" ".url" ".scf" ".jar" ".jnlp" ".py" ".pyc" ".pyw" ".pyz" ".application" ".appref-ms"
                   ".gadget" ".chm" ".settingcontent-ms" ".library-ms")))
(define script-endings '(#f ".sh" ".bash" ".zsh" ".csh" ".tcsh" ".ksh" ".fish"))

;; How a file starts that the system runs when it has leave to: a script's #!, an ELF, the kinds of Mach-O.
(define program-starts
  (list #"#!" #"\177ELF" #"\xCF\xFA\xED\xFE" #"\xCE\xFA\xED\xFE" #"\xFE\xED\xFA\xCF" #"\xFE\xED\xFA\xCE" #"\xCA\xFE\xBA\xBE" #"\xCA\xFE\xBA\xBF"))
(define finder-alias #"book\0\0\0\0mark")      ; it may lead to a program, and only the Finder can say

(define (runs-when-opened? path [os (platform-os)] #:pathext [more (getenv "PATHEXT")])
  (define target (end-of-links path))
  (or (not target)
      (for/or ([p (in-list (list path target))]) (and (member (ending p os) (endings-of os more)) #t))
      (and (eq? os 'macos) (directory-exists? (build-path target "Contents" "MacOS")))      ; an application by another name
      (and (not (eq? os 'windows)) (file-exists? target)
           (or (not (plain-file? target)) (and (eq? os 'macos) (starts-with? target (list finder-alias)))
               (and (may-run? target)
                    (or (and (member (ending target os) script-endings) #t)
                        (starts-with? target program-starts)))))))

(define (endings-of os more)
  (append (hash-ref endings os)
          (if (and more (eq? os 'windows)) (map string-downcase (regexp-split #rx";" more)) '())))

;; Windows leaves out spaces and dots at the end of a name, and what follows a colon names a stream of the file.
(define (ending p os)
  (define-values (_base name _dir?) (split-path p))
  (define text (if (path? name) (string-downcase (bytes->string/utf-8 (path->bytes name) #\?)) ""))
  (define last-part (regexp-match #rx"[.][^.]*$" (if (eq? os 'windows) (regexp-replace #rx"[. ]+$" (regexp-replace #rx":.*$" text "") "") text)))
  (and last-part (car last-part)))

;; Where path leads, or #f after more links than anyone makes.
(define (end-of-links path [left 40])
  (cond [(zero? left) #f]
        [(link-exists? path)
         (define-values (base _name _dir?) (split-path path))
         (end-of-links (simplify-path (path->complete-path (resolve-path path) (if (path? base) base (current-directory)))) (sub1 left))]
        [else path]))

;; Not a pipe or a device: reading one could wait for ever.
(define (plain-file? p)
  (with-handlers ([exn:fail:filesystem? (lambda (_) #f)])
    (= (bitwise-and (hash-ref (file-or-directory-stat p) 'mode) #o170000) #o100000)))
(define (may-run? p) (with-handlers ([exn:fail:filesystem? (lambda (_) #t)]) (and (memq 'execute (file-or-directory-permissions p)) #t)))
(define (starts-with? p starts)
  (define n (apply max (map bytes-length starts)))
  (define head (with-handlers ([exn:fail:filesystem? (lambda (_) #f)])
                 (call-with-input-file p (lambda (in) (let ([b (read-bytes n in)]) (if (eof-object? b) #"" b))))))
  (or (not head)            ; it cannot be read, so it cannot be told
      (for/or ([s (in-list starts)]) (and (>= (bytes-length head) (bytes-length s)) (equal? (subbytes head 0 (bytes-length s)) s)))))

(module+ test
  (require rackunit racket/file)
  (define dir (make-temporary-directory "rally-programs-~a"))
  (define (made name #:run? [run? #f] [content #"text"])
    (define p (build-path dir name))
    (call-with-output-file p #:exists 'truncate (lambda (o) (void (write-bytes content o))))
    (when (and run? (not (eq? (platform-os) 'windows))) (file-or-directory-permissions p #o755))
    p)
  (define (runs? p . oses) (for/and ([os (in-list oses)]) (runs-when-opened? p os #:pathext ".COM;.EXE;.ODD")))
  (define (opens? p . oses) (for/and ([os (in-list oses)]) (not (runs-when-opened? p os #:pathext ".COM;.EXE;.ODD"))))
  (define (named name) (build-path dir name))

  (test-case "by its ending, whatever is in it, and whether it is there or not"
    (check-true (runs? (named "Setup.EXE") 'windows 'unix))
    (check-true (runs? (named "x.odd") 'windows) "what PATHEXT adds")
    (check-true (opens? (named "x.odd") 'macos 'unix))
    (check-true (runs? (named "Backup.command") 'macos))
    (check-true (runs? (named "Game.app") 'macos))
    (check-true (runs? (named "game.desktop") 'unix))
    (check-true (opens? (named "notes.txt") 'macos 'windows 'unix))
    (check-true (opens? (named "report.exe.pdf") 'macos 'windows 'unix))
    (check-true (runs? (named "photo.jpg.exe. ") 'windows) "Windows drops the space and the dot")
    (check-true (runs? (named "photo.exe::$DATA") 'windows)))
  (unless (eq? (platform-os) 'windows)
    (test-case "by its first bytes, when it has leave to run"
      (check-true (runs? (made "tidy" #:run? #t #"#!/bin/sh\n") 'macos 'unix))
      (check-true (runs? (made "tool.txt" #:run? #t #"#!/bin/sh\n") 'macos 'unix))
      (check-true (runs? (made "plain" #:run? #t) 'macos 'unix) "a shell runs one without a #! too")
      (check-true (runs? (made "do.sh" #:run? #t) 'macos 'unix))
      (check-true (runs? (made "elf.bin" #:run? #t #"\177ELF\2\1") 'macos 'unix))
      (check-true (opens? (made "usb.pdf" #:run? #t #"%PDF-1.7") 'macos 'unix) "all files have leave on some disks")
      (check-true (opens? (made "read.sh" #"#!/bin/sh\n") 'macos 'unix) "no leave to run: it is shown")
      (check-true (opens? (made "none" #"") 'macos 'unix)))
    (test-case "a link is what it leads to; one that goes round, a program"
      (define (link! to name) (define p (named name)) (make-file-or-directory-link to p) p)
      (check-true (runs? (link! "tidy" "letter.txt") 'macos 'unix))
      (check-true (runs? (link! (link! "tidy" "one.txt") "two.txt") 'macos 'unix))
      (check-true (opens? (link! (made "a.txt") "to-a.txt") 'macos 'unix))
      (check-true (runs? (link! "round.txt" "round.txt") 'macos 'unix)))
    (test-case "a Finder alias, and an application that hides its ending"
      (check-true (runs? (made "alias" #"book\0\0\0\0mark\0") 'macos))
      (make-directory* (build-path dir "Holiday" "Contents" "MacOS"))
      (check-true (runs? (named "Holiday") 'macos))
      (check-true (opens? dir 'macos 'unix) "a folder is shown")))
  (delete-directory/files dir))
