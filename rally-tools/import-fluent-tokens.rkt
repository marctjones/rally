#lang racket/base
;; Builds theme/fluent-tokens.rkt from a checkout of Avalonia's Fluent 2 theme (design §10, "Import"):
;; the WinUI 3 colour tokens for light and dark, the brushes that are an accent shade at an
;; opacity, and the default accent's shades. Nothing is parsed at run time; the generated module is
;; checked in, and this script is run again only to move to another pinned Avalonia release.
;;
;;   racket rally-tools/import-fluent-tokens.rkt AVALONIA-CHECKOUT TAG
;;
;; e.g. git clone --depth 1 --branch 12.2.2 https://github.com/AvaloniaUI/Avalonia.git /tmp/avalonia
;;      racket rally-tools/import-fluent-tokens.rkt /tmp/avalonia 12.2.2
;;
;; Reads src/Avalonia.Themes.Fluent2/Accents/{Fluent2ColorPalette,Fluent2TokenResources}.axaml and
;; SystemAccentColors.cs. Avalonia is MIT licensed, Copyright (c) AvaloniaUI OÜ; WinUI, from which
;; these values derive, is MIT licensed, Copyright (c) Microsoft Corporation (THIRD-PARTY-NOTICES).
(require racket/cmdline racket/file racket/list racket/match racket/runtime-path racket/string xml)

(define-runtime-path out "../rally/private/theme/fluent-tokens.rkt")

;; TextFillColorPrimary -> text-fill-color-primary
(define (kebab s)
  (string->symbol
   (string-downcase (regexp-replace* #px"(?<=[a-z0-9])(?=[A-Z])|(?<=[A-Z])(?=[A-Z][a-z])" s "-"))))

;; The theme dictionaries of an axaml file: ("Default" . children) ("Dark" . children)
(define (theme-dictionaries file)
  (define doc (xml->xexpr (document-element (call-with-input-file file read-xml))))
  (define (key-of attrs) (cond [(assq 'x:Key attrs) => cadr] [else #f]))
  (define (walk x acc)
    (match x
      [(list* 'ResourceDictionary (? list? attrs) kids)
       #:when (member (key-of attrs) '("Default" "Dark" "Light" "HighContrast"))
       (cons (cons (key-of attrs) (filter pair? kids)) acc)]
      [(list* _ (? list? attrs) kids) (for/fold ([acc acc]) ([k (in-list kids)]) (walk k acc))]
      [_ acc]))
  (reverse (walk doc '())))

(define (attr x name) (cond [(assq name (cadr x)) => cadr] [else #f]))
(define (text-of x) (string-trim (apply string-append (filter string? (cddr x)))))

;; #RRGGBB or #AARRGGBB, upper case, as written.
(define (norm-hex s)
  (unless (regexp-match? #px"^#([0-9A-Fa-f]{6}|[0-9A-Fa-f]{8})$" s) (error 'import "not a colour: ~s" s))
  (string-upcase s))

(define (palette dict)
  (for/list ([x (in-list dict)] #:when (eq? (car x) 'Color))
    (cons (kebab (attr x 'x:Key)) (norm-hex (text-of x)))))

;; SolidColorBrushes whose colour is an accent shade: name -> (shade opacity)
(define (accent-brushes dict)
  (for*/list ([x (in-list dict)]
              #:when (eq? (car x) 'SolidColorBrush)
              [c (in-value (attr x 'Color))]
              #:when c
              [m (in-value (regexp-match #px"^\\{DynamicResource SystemAccentColor(Dark[123]|Light[123])?\\}$" c))]
              #:when m)
    (define name (kebab (regexp-replace #px"Brush$" (attr x 'x:Key) "")))
    (define shade (if (cadr m) (kebab (cadr m)) 'base))
    (define op (cond [(attr x 'Opacity) => string->number] [else 1]))
    (list name shade op)))

;; The default accent and its fixed shades, and the steps for any other accent.
(define (accent-constants cs-file)
  (define s (file->string cs-file))
  (define (rgb-of name)
    (cond
      [(regexp-match (pregexp (string-append name " = Color.FromRgb\\((\\d+), (\\d+), (\\d+)\\)")) s)
       => (lambda (m) (apply format "#~a~a~a" (map (lambda (v) (h2 (string->number v))) (cdr m))))]
      [(regexp-match (pregexp (string-append name " = Color.FromUInt32\\(0xFF([0-9A-Fa-f]{6})\\)")) s)
       => (lambda (m) (string-append "#" (string-upcase (cadr m))))]
      [else (error 'import "~a not found in SystemAccentColors.cs" name)]))
  (define (step name)
    (cond [(regexp-match (pregexp (string-append name " = ([0-9.]+) / 255d")) s)
           => (lambda (m) (list (string->number (string-append "#e" (cadr m))) 255))]
          [else (error 'import "~a not found in SystemAccentColors.cs" name)]))
  (values
   (rgb-of "s_defaultSystemAccentColor")
   (for/list ([n (in-list '("Dark1" "Dark2" "Dark3" "Light1" "Light2" "Light3"))])
     (cons (kebab n) (rgb-of (string-append "s_defaultSystemAccentColor" n))))
   (for/list ([n (in-list '("dark1step" "dark2step" "dark3step" "light1step" "light2step" "light3step"))])
     (cons (string->symbol n) (step n)))))
(define (h2 n) (string-upcase (if (< n 16) (format "0~x" n) (format "~x" n))))

(define (by-scheme dicts)
  (for/list ([d (in-list dicts)])
    (cons (if (equal? (car d) "Default") 'light (string->symbol (string-downcase (car d)))) (cdr d))))

(module+ main
  (define-values (root tag)
    (command-line #:args (avalonia-checkout tag) (values avalonia-checkout tag)))
  (define acc (build-path root "src" "Avalonia.Themes.Fluent2" "Accents"))
  (define pal (by-scheme (theme-dictionaries (build-path acc "Fluent2ColorPalette.axaml"))))
  (define tok (by-scheme (theme-dictionaries (build-path acc "Fluent2TokenResources.axaml"))))
  (define-values (accent accent-shades steps) (accent-constants (build-path acc "SystemAccentColors.cs")))
  ;; one key and value a line, keys in order, so a re-import diffs cleanly
  (define (hash-src h [indent "   "])
    (string-append "(hasheq"
                   (apply string-append
                          (for/list ([k (in-list (sort (hash-keys h) symbol<?))])
                            (format "\n~a'~a ~a" indent k (hash-ref h k))))
                   ")"))
  (define (scheme-src per-scheme)
    (string-append "(hasheq"
                   (apply string-append
                          (for/list ([k (in-list (sort (hash-keys per-scheme) symbol<?))])
                            (format "\n   '~a\n   ~a" k (hash-src (hash-ref per-scheme k) "    "))))
                   ")"))
  (define (q v) (format "~s" v))
  (define palette-src
    (scheme-src (for/hasheq ([d (in-list pal)])
                  (values (car d) (for/hasheq ([p (in-list (palette (cdr d)))]) (values (car p) (q (cdr p))))))))
  (define accent-src
    (scheme-src (for/hasheq ([d (in-list tok)])
                  (values (car d) (for/hasheq ([b (in-list (accent-brushes (cdr d)))])
                                    (values (car b) (format "'(~a ~a)" (cadr b) (caddr b))))))))
  (call-with-output-file out #:exists 'truncate
    (lambda (o)
      (fprintf o "#lang racket/base\n")
      (fprintf o ";; GENERATED by rally-tools/import-fluent-tokens.rkt from Avalonia ~a. Do not edit; run the script again.\n" tag)
      (fprintf o ";; The Fluent 2 (WinUI 3) colour tokens, light and dark, and the default accent's shades.\n")
      (fprintf o ";; MIT licence: Copyright (c) AvaloniaUI OÜ; Copyright (c) Microsoft Corporation (see THIRD-PARTY-NOTICES).\n")
      (fprintf o "(provide fluent-source fluent-palette fluent-accent-tokens fluent-default-accent\n         fluent-default-accent-shades fluent-accent-steps)\n\n")
      (fprintf o "(define fluent-source\n  ~s)\n\n"
               (format "AvaloniaUI/Avalonia ~a, src/Avalonia.Themes.Fluent2/Accents (MIT, Copyright (c) AvaloniaUI OÜ)" tag))
      (fprintf o ";; scheme -> token -> \"#RRGGBB\" or \"#AARRGGBB\" (alpha first, as XAML writes it)\n")
      (fprintf o "(define fluent-palette\n  ~a)\n\n" palette-src)
      (fprintf o ";; scheme -> token -> (shade opacity): an accent shade (base, dark1..3, light1..3) at an opacity\n")
      (fprintf o "(define fluent-accent-tokens\n  ~a)\n\n" accent-src)
      (fprintf o ";; the accent a system without one reports, and its fixed shades\n")
      (fprintf o "(define fluent-default-accent ~s)\n" accent)
      (fprintf o "(define fluent-default-accent-shades\n  ~a)\n\n"
               (hash-src (for/hasheq ([p (in-list accent-shades)]) (values (car p) (q (cdr p))))))
      (fprintf o ";; any other accent's shades: its HSL lightness moved by these\n")
      (fprintf o "(define fluent-accent-steps\n  ~a)\n"
               (hash-src (for/hasheq ([p (in-list steps)]) (values (car p) (q (/ (cadr p) (caddr p)))))))))
  (printf "wrote ~a: ~a light, ~a dark tokens\n" out
          (length (palette (cdr (assq 'light pal)))) (length (palette (cdr (assq 'dark pal))))))

