#lang racket/base
;; The third shelf: what a company has for its own people. Everything about it is invented. Who somebody is decides what there is to see,
;; and what is not for them is at no address, in no search and in no menu.
(require racket/contract/base racket/date racket/list racket/match racket/string "item.rkt" "library.rkt" "sign.rkt" "publish.rkt" "action.rkt" "passes.rkt")
(provide
 (contract-out
  [company-name string?]
  [struct company ([now (-> library?)] [desk desk?] [passes passes?] [seen-by (-> string? library?)])]
  [open-company (-> secret? company?)]))
(define company-name "intranet.aldermoor.example")
(struct company (now desk passes seen-by))

;; what they sign in with (only to be tried: a company has its own sign-in), who that is, and their departments
(define people '(("priya-sample" "Priya Nair" ("staff" "engineering")) ("tomas-sample" "Tomas Lind" ("staff" "legal"))))
(define (departments who) (or (for/or ([p (in-list people)]) (and (equal? who (second p)) (third p))) '()))

(define (first-library secret)
  (define lib (new-library company-name secret))
  (define (add! path type title abstract body #:date [date "2026-10-05T08:00:00Z"] #:author [author "Aldermoor, open source desk"] #:readers [readers "staff"] #:more [more '()])
    (set! lib (put lib secret path type title abstract body #:date date #:author author #:license "LicenseRef-Aldermoor-internal" #:usage "train-ai=n" #:readers readers #:more more)))
  (define (either name v) (list name "one of: yes, ask the desk, no" v))
  (add! "/open-source/policy" "text" "Open source in what we ship" "Every library is approved by version, before it is shipped."
        "1. A library goes into a product only with an approval, for that version and that use.\n2. Every license in it must be allowed. Where one says to ask, the desk decides.\n3. The notices that the licenses ask for go into the product's file of notices.\n4. An approval for internal tools is none for a product.\n")
  (add! "/open-source/policy" "text" "Open source in what we ship" "Every library is approved by version, before it is shipped."
        "1. A library goes into a product only with an approval, for that version and that use. A later version that changes no license needs a request, and no new review.\n2. Every license in it must be allowed. Where one says to ask, the desk decides.\n3. The notices that the licenses ask for go into the product's file of notices.\n4. An approval for internal tools is none for a product.\n"
        #:date "2026-12-01T08:00:00Z" #:more '(("Correction" . "It did not say what a later version needs.")))
  (add! "/open-source/allowed" "record" "Licenses that we allow in products" "Yes, no, or ask the desk first."
        (apply record-of (append (for/list ([l '("MIT" "MIT-Modern-Variant" "BSD-3-Clause" "Apache-2.0" "Unicode-3.0" "IJG" "Zlib" "libpng-2.0")]) (either l "yes")) (list (either "OFL-1.1" "ask the desk") (either "MPL-2.0" "ask the desk") (either "GPL-3.0-only" "no") (either "AGPL-3.0-only" "no")))))
  (add! "/open-source/approvals/rally-0.60" "record" "Rally 0.60: approved for internal tools" "For internal tools, and not for a product." #:date "2026-12-29T14:00:00Z"
        (record-of '("Library" "text" "Rally") '("Library version" "text" "0.60") '("For" "one of: internal tools, a product" "internal tools") '("Decision" "one of: approved, refused, waiting" "approved") '("Decided" "date" "2026-12-29") '("Decided by" "text" "Tomas Lind")))
  (add! "/open-source/approvals" "menu" "Approvals" "What was asked for, and what was decided." (menu-of "/open-source/approvals/rally-0.60") #:date "2026-12-29T14:00:00Z")
  (add! "/open-source/approve" "action" "Ask for a library to be approved" "Sends a request to the open source desk."
        "The desk answers within three working days. Your request can be seen by all staff, below Approvals.\n? library (text): Which library?\n? version (text): Which version?\n? for (one of: internal tools, a product): What for?\n? why (text): What do you need it for, and which licenses are in it?\n"
        #:more '(("Effect" . "create") ("Goes-to" . "Aldermoor's open source desk") ("Undo" . "write to the desk")))
  (add! "/open-source" "menu" "Open source" "What we may use, and how to ask." (menu-of "/open-source/policy" "/open-source/allowed" "/open-source/approvals" "/open-source/approve"))
  (add! "/policies/assistants" "text" "AI assistants at work" "What an assistant may be given."
        "Give an assistant a pass for the place that its work needs, and for no longer than that work takes.\nWhat it wants done waits for you, and what you agree to is yours.\nNothing from here may be used to train a model outside the company.\n" #:author "Aldermoor, information security")
  (add! "/policies/travel" "text" "Travel" "Book by train where it takes less than five hours." "Book by train where it takes less than five hours. Keep the receipts for a year.\n" #:author "Aldermoor, finance")
  (add! "/policies" "menu" "Policies" "The rules that hold for everybody." (menu-of "/open-source/policy" "/policies/assistants" "/policies/travel"))
  (add! "/" "menu" "Aldermoor Devices" "What we have for our own people." (menu-of "/open-source" "/policies" '(note . "Your department's own shelf is not named here. You find it at /.index.")))
  (add! "/engineering/panel-2" "text" "Panel 2: what it needs" "The next control panel, with a screen." "Panel 2 has a screen of 7 inches. We want Rally for its windows, and ship in March 2027.\n" #:author "Aldermoor, engineering" #:readers "engineering")
  (add! "/engineering" "menu" "Engineering" "Only for engineering." (menu-of "/engineering/panel-2") #:readers "engineering")
  (add! "/legal/ofl-note" "text" "Note on fonts under the OFL" "Only for the legal department." "We have agreed to fonts under the OFL in products three times, each time because the font was not sold by itself.\n" #:author "Aldermoor, legal" #:readers "legal")
  (add! "/legal" "menu" "Legal" "Only for the legal department." (menu-of "/legal/ofl-note") #:readers "legal")
  lib)

;; What a person agreed to becomes a record that waits for the desk, and stands in the menu of approvals.
(define (open-company secret)
  (define lib (first-library secret))
  (define lock (make-semaphore 1))
  (define (carry-out plan)
    (define (said name) (cond [(regexp-match (pregexp (format "(?m:^~a: (.*)$)" name)) plan) => second] [else "not said"]))
    (define d (seconds->date (current-seconds) #f))
    (define (two n) (if (< n 10) (format "0~a" n) (format "~a" n)))
    (define day (format "~a-~a-~a" (date-year d) (two (date-month d)) (two (date-day d))))
    (define now (format "~aT~a:~a:~aZ" day (two (date-hour d)) (two (date-minute d)) (two (date-second d))))
    (call-with-semaphore lock
      (lambda ()
        (define menu (edition-item (library-newest lib "/open-source/approvals")))
        (define path (format "/open-source/approvals/request-~a" (length (regexp-match* #rx"=> " (item-body menu)))))
        (define (add l p type title abstract body)
          (put l secret p type title abstract body #:date now #:author "Aldermoor, open source desk" #:license "LicenseRef-Aldermoor-internal" #:usage "train-ai=n" #:readers "staff"))
        (set! lib (add (add lib path "record" (format "~a ~a: waits for the desk" (said "library") (said "version")) (format "Asked for on ~a, for ~a." day (said "for"))
                            (record-of (list "Library" "text" (said "library")) (list "Library version" "text" (said "version")) (list "For" "one of: internal tools, a product" (said "for"))
                                       '("Decision" "one of: approved, refused, waiting" "waiting") (list "Asked" "date" day) (list "Asked by" "text" (said "Asked by")) (list "Why" "text" (said "why"))))
                       "/open-source/approvals" "menu" (item-field menu "Title") (item-field menu "Abstract") (string-append (item-body menu) (format "=> ~a\n" path))))
        (format "The request is made. It is at ~a." path))))
  (company (lambda () lib) (new-desk carry-out #:seconds 86400)
           (new-passes (lambda (word) (for/or ([p (in-list people)]) (and (equal? word (first p)) (second p)))))
           (lambda (who) (library-for lib (departments who)))))
