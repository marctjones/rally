#lang racket/base
;; The first shelf: an open source project, made from the files of Rally's own repository as they are when this starts. The texts are
;; real. The key isn't: it is made for the demo, so this is not Rally speaking, and the site says so.
(require racket/contract/base racket/file racket/list racket/match racket/runtime-path racket/string "item.rkt" "library.rkt" "sign.rkt" "publish.rkt")
(provide (contract-out [project-site (-> secret? library?)] [project-name string?]))
(define project-name "rally.example")
(define-runtime-path root "../../..")

;; The parts of what gets installed: name, where, license as SPDX writes it, the file with its text, and a file of notices where there is one. The license was read from the
;; beginning of each file by the maker of this demo, and some files hold more notices than that, so each part's text comes along whole.
(define notices "THIRD-PARTY-NOTICES.md")
(define (skia f) (string-append "native/rally-skia/licenses/" f))
(define (web f) (string-append "native/rally-webpage/licenses/" f))
(define (access f) (string-append "native/rally-accesskit/licenses/" f))
(define parts
  `(("rally" "Rally" "Rally itself" "MIT" "LICENSE")
    ("notices" "Colours and icons (Avalonia, WinUI, Fluent)" "Rally's own code" "MIT" ,notices)
    ("inter" "Inter" "Two font files" "OFL-1.1" "rally/private/drawing/fonts/Inter-OFL.txt")
    ("skia" "Skia" "The drawing library" "BSD-3-Clause" ,(skia "LICENSE.skia"))
    ("rust-skia" "rust-skia" "The drawing library" "MIT" ,(skia "LICENSE.rust-skia"))
    ("icu" "ICU" "The drawing library" "Unicode-3.0" ,(skia "LICENSE.icu"))
    ("harfbuzz" "HarfBuzz" "The drawing library" "MIT-Modern-Variant" ,(skia "LICENSE.harfbuzz"))
    ("libpng" "libpng" "The drawing library" "libpng-2.0" ,(skia "LICENSE.libpng"))
    ("libjpeg-turbo" "libjpeg-turbo" "The drawing library" "IJG AND BSD-3-Clause" ,(skia "LICENSE.libjpeg-turbo"))
    ("libjpeg-ijg" "libjpeg (in libjpeg-turbo)" "The drawing library" "IJG" ,(skia "NOTICE.libjpeg-turbo-ijg"))
    ("expat" "Expat" "The drawing library" "MIT" ,(skia "LICENSE.expat"))
    ("wuffs" "Wuffs" "The drawing library" "Apache-2.0" ,(skia "LICENSE.wuffs"))
    ("zlib" "zlib" "The drawing library" "Zlib" ,(skia "LICENSE.zlib"))
    ("spider-symbol" "Spider Symbol" "The drawing library" "OFL-1.1" ,(skia "LICENSE.spider-symbol"))
    ("accesskit" "AccessKit" "The library for screen readers" "MIT OR Apache-2.0" ,(access "LICENSE-MIT"))
    ("chromium" "Chromium (in AccessKit)" "The library for screen readers" "BSD-3-Clause" ,(access "LICENSE.chromium"))
    ("dlopen2" "dlopen2" "The library for web pages" "MIT" ,(web "LICENSE.dlopen2"))
    ("objc2" "objc2" "The library for web pages" "MIT" ,(web "LICENSE.objc2"))
    ("webview2" "WebView2 loader" "The library for web pages" "BSD-3-Clause" ,(web "LICENSE.webview2") ,(web "NOTICE.webview2"))
    ("webview2-rs" "webview2-rs" "The library for web pages" "MIT" ,(web "LICENSE.webview2-rs"))))

;; A text as an item may have it: no tab, no carriage return, no other control character
(define (plain s) (regexp-replace* #px"(?!\n)\\p{Cc}" (string-replace (string-replace s "\r\n" "\n") "\t" "        ") ""))
(define (one-line s) (string-normalize-spaces (regexp-replace* #px"\\p{Cf}" (regexp-replace* #px"\\*\\*|`" (regexp-replace* #px"\\[([^]]*)\\]\\([^)]*\\)" s "\\1") "") "")))
(define (shorter s n) (if (<= (string-length s) n) s (string-append (string-trim (substring s 0 n)) "...")))
(define (first-words s) (shorter (one-line (or (for/first ([p (in-list (string-split s "\n\n"))] #:unless (regexp-match? #rx"^(#|```|- )" (string-trim p))) p) "What it says is below.")) 200))
(define months '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
(define (two n) (if (< n 10) (format "0~a" n) (format "~a" n)))

(define (project-site secret)
  (define (bytes-of f) (file->bytes (build-path root f)))
  (define (text-of f) (plain (bytes->string/utf-8 (bytes-of f) #\?)))
  (define (source f) (format "~a, ~a" f (digest-of (bytes-of f))))         ; so that it can be compared with the repository
  (define lib (new-library project-name secret))
  (define today "2026-12-30T09:00:00Z")
  (define (add! path type title abstract body #:date [date today] #:source [from #f] #:origin [origin "operator"] #:author [author "The Rally project"] #:license [license "MIT"])
    (set! lib (put lib secret path type title abstract body #:date date #:author author #:origin origin #:license license #:usage "train-ai=y, search=y" #:source from)))
  ;; "## 0.64, beta (30 December 2026)"
  (define releases
    (for/list ([s (in-list (regexp-split #rx"\n(?=## )" (text-of "CHANGELOG.md")))]
               #:do [(define m (regexp-match #px"^## (\\d+(?:\\.\\d+)+)[^\n(]*\\((\\d+) (\\w+) (\\d{4})\\)[^\n]*\n(.*)$" s))] #:when m)
      (match-define (list _ n day month year body) m)
      (add! (string-append "/releases/" n) "text" (format "Rally ~a" n) (first-words (string-trim body)) (string-trim body #:left? #t) #:source (source "CHANGELOG.md")
            #:date (format "~a-~a-~aT00:00:00Z" year (two (add1 (index-of months month))) (two (string->number day))))
      (string-append "/releases/" n)))
  (add! "/releases" "menu" "Releases of Rally" (format "~a versions, the newest first: what changed, and what was tried." (length releases)) (menu-of releases))
  (define guides
    (for/list ([g '(("start" "README.md" "What Rally is") ("language" "docs/LANGUAGE.md" "The language for interfaces") ("releasing" "docs/RELEASING.md" "How a release is made and tried"))])
      (match-define (list name file title) g)
      (add! (string-append "/guides/" name) "text" title (first-words (text-of file)) (text-of file) #:source (source file))
      (string-append "/guides/" name)))
  (add! "/guides" "menu" "Guides" "What to read first. The manual itself is on the web." (menu-of guides '(out . "https://marctjones.github.io/rally/ The manual")))
  (define records
    (for/list ([p (in-list parts)])
      (match-define (list* name title where license file more) p)
      (define notice (string-append "/parts/" name "/notice"))
      (when (pair? more) (add! notice "text" (format "Notices: ~a" title) (format "As they are in ~a." (car more)) (text-of (car more)) #:source (source (car more)) #:origin "third-party" #:author title #:license "LicenseRef-the-text-itself"))
      (define words (string-append "/parts/" name "/license"))
      (define own? (equal? name "rally"))
      (add! words "text" (format "License text: ~a" title) (format "As it is in ~a." file) (text-of file) #:source (source file)
            #:origin (if own? "operator" "third-party") #:author (if own? "The Rally project" title) #:license (if own? "MIT" "LicenseRef-the-text-itself"))
      (add! (string-append "/parts/" name) "record" title (format "~a. ~a." license where)
            (apply record-of (append (list (list "Part" "text" title) (list "Where" "text" where) (list "License" "text" license) (list "License text" "item" words))
                                     (if (pair? more) (list (list "Notices" "item" notice)) '()))))
      (string-append "/parts/" name)))
  (add! "/parts" "menu" "What Rally is made of" (format "~a parts with their licenses, as an installed Rally has them." (length records))
        (menu-of records '(note . "A program that is packed with Rally takes parts of Racket along too. They are not in this list: see rally-bundle/licenses in the repository.")))
  (add! "/" "menu" "Rally" "A toolkit for windows and controls, in Racket. This is a demonstration made from its repository, and not the project's own site."
        (menu-of "/releases" "/guides" "/parts" "/parts/rally/license" '(head . "Elsewhere") '(out . "https://github.com/marctjones/rally The repository")))
  lib)
