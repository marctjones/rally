#lang racket/base
;; The second shelf: open data of a nonprofit, one record for each license with what it asks of whoever ships a program. The society is
;; invented, and so is its mistake. What the licenses ask for was taken from their texts, and none of it is legal advice.
(require racket/contract/base racket/list racket/match racket/string "item.rkt" "library.rkt" "sign.rkt" "publish.rkt")
(provide (contract-out [open-data-site (-> secret? library?)] [open-data-name string?]))
(define open-data-name "lanternstreet.example")

;; SPDX, name, kind, copy of the license or notice goes with a binary?, NOTICE file goes with it?, source to be offered?, what goes with a binary, where it says so
(define table
  '(("MIT" "MIT License" "permissive" "yes" "no" "no" "The copyright line and the text of the license." "the second paragraph")
    ("MIT-Modern-Variant" "MIT License, modern variant" "permissive" "yes" "no" "no" "The copyright line and the two paragraphs of the license." "the first paragraph")
    ("BSD-3-Clause" "BSD 3-Clause License" "permissive" "yes" "no" "no" "The copyright line, the conditions and the disclaimer, in the documentation or beside the program." "clause 2")
    ("Apache-2.0" "Apache License 2.0" "permissive" "yes" "yes" "no" "A copy of the license, and what is in its NOTICE file, where it has one." "section 4, a and d")
    ("OFL-1.1" "SIL Open Font License 1.1" "permissive" "yes" "no" "no" "The copyright line and the license. The font may not be sold by itself." "conditions 1 and 2")
    ("Unicode-3.0" "Unicode License v3" "permissive" "yes" "no" "no" "The copyright line and the permission, with the program or in its documentation." "the paragraph after the permission")
    ("IJG" "Independent JPEG Group License" "permissive" "no" "no" "no" "The sentence: this software is based in part on the work of the Independent JPEG Group." "legal issues, condition 2")
    ("Zlib" "zlib License" "permissive" "no" "no" "no" "Nothing has to. A line of thanks is welcome." "conditions 1 and 3")
    ("libpng-2.0" "PNG Reference Library License 2" "permissive" "no" "no" "no" "Nothing has to. A line of thanks is welcome." "condition 3 and the last paragraph")
    ("MPL-2.0" "Mozilla Public License 2.0" "weak copyleft" "no" "no" "yes" "Where to get the source of the files under it, changed ones too." "section 3.2")
    ("GPL-3.0-only" "GNU GPL, version 3 only" "strong copyleft" "yes" "no" "yes" "The license, and the source of the whole program or an offer of it." "sections 4 and 6")
    ("AGPL-3.0-only" "GNU Affero GPL, version 3 only" "strong copyleft" "yes" "no" "yes" "As the GPL, and the source for whoever uses a changed version over a network." "sections 4, 6 and 13")))

(define (open-data-site secret)
  (define lib (new-library open-data-name secret))
  (define (add! path type title abstract body #:date [date "2026-11-16T10:00:00Z"] #:correction [correction #f] #:source [source #f])
    (set! lib (put lib secret path type title abstract body #:date date #:author "Lantern Street Library Society" #:license "CC0-1.0" #:usage "train-ai=y, search=y" #:correction correction #:source source)))
  (define (place row) (string-append "/licenses/" (string-downcase (first row))))
  (define (add-row! row #:date [date "2026-11-16T10:00:00Z"] #:correction [correction #f])
    (match-define (list id name kind text notice source goes where) row)
    (add! (place row) "record" name goes #:date date #:correction correction #:source (format "the license's own text, ~a" where)
          (record-of (list "SPDX" "text" id) (list "Kind" "one of: permissive, weak copyleft, strong copyleft" kind) (list "A copy goes with a binary" "yes/no" text)
                     (list "Its NOTICE file goes with a binary" "yes/no" notice) (list "Source to be offered" "yes/no" source) (list "What goes with a binary" "text" goes) (list "Where it says so" "text" where))))
  (define (csv rows)
    (define (cell s) (if (regexp-match? #rx"[,\"]" s) (format "\"~a\"" (string-replace s "\"" "\"\"")) s))
    (string-append* "spdx,name,kind,copy_with_binary,notice_file_with_binary,source_to_be_offered,what_goes_with_a_binary,where\n"
                    (for/list ([r (in-list rows)]) (string-append (string-join (map cell r) ",") "\n"))))
  (define wrong (for/list ([r (in-list table)]) (if (equal? "Apache-2.0" (first r)) (append (take r 4) '("no") (list (sixth r) "A copy of the license." "section 4, a")) r)))
  (define (add-table! rows date correction)
    (add! "/table" "text" "The whole table" (format "All ~a records in one file, as CSV." (length rows)) (csv rows) #:date date #:correction correction))
  (for ([r (in-list wrong)]) (add-row! r))
  (add-table! wrong "2026-11-16T10:00:00Z" #f)
  (define said "It said that nothing of a NOTICE file has to go along. Section 4(d) of the license says that it must, where there is one.")
  (add-row! (findf (lambda (r) (equal? "Apache-2.0" (first r))) table) #:date "2026-12-04T15:30:00Z" #:correction said)
  (add-table! table "2026-12-04T15:30:00Z" (string-append "Apache-2.0: " (string-downcase (substring said 0 1)) (substring said 1)))
  (add! "/about" "text" "About this table" "Who keeps it, how, and what it is not."
        "Volunteers of the society read each license and write down what it asks of somebody who gives a program to others. Two people read each one.\nA mistake is corrected with a new version that says what was wrong. The old one stays readable, so that what was built on it can be found.\nThe table is in the public domain (CC0). It is no legal advice.\n")
  (add! "/licenses" "menu" "Licenses" "What each asks of whoever ships a program." (menu-of (map place table)))
  (add! "/" "menu" "Lantern Street Library Society" "Open data: what open source licenses ask of whoever ships a program."
        (menu-of "/licenses" "/table" "/about" '(note . "What was corrected lately is at /.changes.") '(head . "Elsewhere") '(out . "https://spdx.org/licenses/ The license list of SPDX")))
  lib)
