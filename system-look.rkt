#lang racket/base
;; What the desktop says about how things look (layer 0; docs/DESIGN.md §9, rally #39 and #41): one immutable value,
;; which a host's backend answers whole, and sends whole when anything in it changes. theme/default.rkt's
;; system-theme makes a theme of it; nothing else in Rally reads one.
;;
;;   (make-system-look #:scheme 'light #:high-contrast? #f #:accent #f #:font-face #f #:text-scale 1 #:reduced-motion? #f
;;                     #:reduced-transparency? #f)
;;       scheme: 'light or 'dark; accent: "#RRGGBB", or #f when the desktop names none; font-face: the interface
;;       font's name, or #f when it has none that racket/draw can draw with (macOS's San Francisco is one: rally #41); text-scale: how much larger than usual the person wants
;;       text; reduced-motion?: whether they asked for less movement; reduced-transparency?: for plain grounds in place of glass
;; Two that say the same are equal?.
(require racket/contract/base racket/math)
(provide (contract-out
          [struct system-look ([scheme (or/c 'light 'dark)] [high-contrast? boolean?] [accent (or/c #f #px"^#[0-9A-F]{6}$")]
                               [font-face (or/c #f string?)] [text-scale (real-in 1/2 4)] [reduced-motion? boolean?]
                               [reduced-transparency? boolean?])
                              #:omit-constructor]
          [make-system-look
                  (->* () (#:scheme (or/c 'light 'dark) #:high-contrast? boolean? #:accent (or/c #f #px"^#[0-9A-F]{6}$")
                           #:font-face (or/c #f string?) #:text-scale (real-in 1/2 4) #:reduced-motion? boolean?
                           #:reduced-transparency? boolean?)
                       system-look?)]
          [usual-text-size real?]
          [unit-rgb->hex (-> real? real? real? string?)]))

(struct system-look (scheme high-contrast? accent font-face text-scale reduced-motion? reduced-transparency?) #:transparent)
(define (make-system-look #:scheme [scheme 'light] #:high-contrast? [contrast? #f] #:accent [accent #f] #:font-face [face #f]
                          #:text-scale [scale 1] #:reduced-motion? [calm? #f] #:reduced-transparency? [opaque? #f])
  (system-look scheme contrast? accent face scale calm? opaque?))

;; For backends. The size in pixels of a theme's ordinary text at a text-scale of 1, and the accent as system-look has
;; it, from red, green and blue between 0 and 1.
(define usual-text-size 14)
(define (unit-rgb->hex . channels)
  (apply string-append "#"
         (for/list ([c (in-list channels)])
           (define n (max 0 (min 255 (exact-round (* 255 c)))))
           (string-append (if (< n 16) "0" "") (string-upcase (number->string n 16))))))
