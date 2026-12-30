#lang racket/base
;; The gallery: one application on Rally alone, with a page for each of Rally's main features. Each page can be used,
;; checked and timed, and lists what Rally still lacks there. The first page sums all of it up.
;;
;;   racket rally-demo/gallery.rkt              the application
;;   racket -l- rally/live rally-demo/gallery.rkt   the application, with each change to its files shown when it is saved
;;   racket rally-demo/gallery.rkt --report     every check and speed as text, off screen; exits with 1 if a check fails
;;
;; The pages are data (rally-demo/gallery/page.rkt), in rally-demo/gallery/*.rkt; rally-tests/rally-gallery-test.rkt runs the same checks.
;; The state is a few signals and the views read them. Checks run on new copies of a page, off screen. A speed is
;; measured on the page shown, by the input its exercise gives, so it is what the window takes.
(module configure-runtime racket/base (require "../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/list racket/string
         (only-in "../rally/main.rkt" action action-id action? button checkbox choice column dark-theme find-theme-family fluent-theme high-contrast-theme light-theme list-source list-view root-focused root? rally-family row signal signal-map signal-peek signal-set! signal-update! signal-view signal-view-child system-theme tab tabs text theme-families theme-family-id theme-family-name theme? with-transaction) "../rally/system.rkt" (only-in "../rally/dev.rkt" reloadable) (only-in "../rally/test.rkt" dark-theme headless-frame! headless-root high-contrast-theme light-theme root-close! root-focus! root-focused root-set-theme! root? system-theme) "../rally/element.rkt" (except-in "../rally/private/mechanisms/menu-bar.rkt" menu-label-text shortcut-matches?)
         "gallery/page.rkt" "gallery/data.rkt" "gallery/tiles.rkt" "gallery/documents.rkt" "gallery/forms.rkt" "gallery/live.rkt" "gallery/values.rkt" "gallery/parts.rkt" "gallery/kit.rkt" "gallery/kit-bars.rkt" "gallery/kit-pages.rkt" "gallery/kit-lists.rkt" "gallery/kit-pickers.rkt" "gallery/kit-numbers.rkt" "gallery/kit-waiting.rkt" "gallery/kit-console.rkt" "gallery/kit-programs.rkt" "gallery/kit-looking.rkt" "gallery/kit-history.rkt" "gallery/looks.rkt" "gallery/strokes.rkt" "gallery/menus.rkt" "gallery/why-off.rkt" "gallery/motion.rkt" "gallery/show.rkt" "gallery/panels.rkt" "gallery/text.rkt" "gallery/text-overlay.rkt" "gallery/paragraphs.rkt" "gallery/lists.rkt" "gallery/notes.rkt" "gallery/rich-text.rkt" "gallery/text-tables.rkt" "gallery/long-text.rkt" "gallery/pages.rkt" "gallery/cells.rkt" "gallery/undo.rkt" "gallery/dragging.rkt" "gallery/linked.rkt" "gallery/diagrams.rkt" "gallery/described.rkt" "gallery/language.rkt" "gallery/add-ons.rkt" "gallery/sandbox.rkt" "gallery/extensions.rkt" "gallery/signing-in.rkt" "gallery/web-page.rkt" "gallery/window-text.rkt")
(provide
 (contract-out
  [gallery-pages (listof page?)]
  [all-gaps (-> (listof page?) (listof gap?))]
  [make-gallery (->* () (#:pages (listof page?)) gallery?)]
  [gallery? (-> any/c boolean?)]
  [gallery-view (-> gallery? element?)]
  [gallery-menu-bar (-> gallery? menu-bar*?)]
  [gallery-action (-> gallery? symbol? action?)]
  [gallery-attach! (->* (gallery? root? #:frame! (-> any) #:soon (-> (-> any) any)) (#:appearance (-> system-look?)) void?)]
  [gallery-theme (-> gallery? system-look? theme?)]
  [gallery-show! (-> gallery? symbol? void?)]
  [gallery-current (-> gallery? symbol?)]
  [gallery-page-element (-> gallery? element?)]
  [gallery-results (-> gallery? (hash/c symbol? (listof result?)))]
  [gallery-speeds (-> gallery? (hash/c symbol? speed?))]
  [gallery-status (-> gallery? string?)]
  [report (->* ((listof page?)) (output-port?) boolean?)]))

(define gallery-pages (append data-pages form-pages value-pages part-pages kit-pages kit-bar-pages kit-pages-pages kit-list-pages kit-picker-pages kit-number-pages kit-waiting-pages kit-console-pages kit-program-pages kit-looking-pages kit-history-pages menu-pages why-off-pages panel-pages document-pages text-pages text-overlay-pages paragraph-pages list-pages note-pages rich-text-pages text-table-pages long-text-pages paper-pages cell-pages tile-pages undo-pages drag-pages linked-pages diagram-pages look-pages stroke-pages motion-pages show-pages described-pages add-on-pages sandbox-pages extension-pages signing-in-pages web-page-pages window-text-pages language-pages live-pages))

;; What the pages list as missing, each issue once. rally-tools/gallery-gaps.rkt compares it with the issues.
(define (all-gaps pages) (remove-duplicates (append-map page-gaps pages) #:key gap-issue))

;; what the gallery needs of the window it is in
(struct place (root frame! soon appearance))
;; own-pages: #f for gallery-pages. current: a page's id, or 'overview. results, speeds, openings: page id -> what was found. look: a key of looks. family: a theme family's id.
(struct gallery (own-pages current* results* speeds* openings* status* busy? look family direction shown place*
                 [view #:auto #:mutable] [actions #:auto #:mutable]))

(define looks '((system . "As the system") (light . "Light") (dark . "Dark") (high-contrast . "High contrast")))

(define (gallery-pages-of g) (or (gallery-own-pages g) gallery-pages))   ; those of now, when they are loaded again
(define (make-gallery #:pages [pages #f])
  (define g (gallery pages (signal 'overview) (signal (hasheq)) (signal (hasheq)) (signal (hasheq)) (signal "") (signal #f)
                     (signal 'system) (signal 'rally) (signal 'ltr) (box #f) (box #f)))
  (set-gallery-actions! g (make-actions g))
  (set-gallery-view! g (whole-view g))
  g)

(define (gallery-attach! g root #:frame! frame! #:soon soon #:appearance [appearance make-system-look])
  (set-box! (gallery-place* g) (place root frame! soon appearance)))
(define (here g)
  (or (unbox (gallery-place* g)) (raise-arguments-error 'gallery "it is in no window yet: call gallery-attach!")))

(define (gallery-current g) (signal-peek (gallery-current* g)))
(define (gallery-results g) (signal-peek (gallery-results* g)))
(define (gallery-speeds g) (signal-peek (gallery-speeds* g)))
(define (gallery-status g) (signal-peek (gallery-status* g)))
(define (gallery-show! g id) (void (signal-set! (gallery-current* g) id)))
(define (page-of g id) (findf (lambda (p) (eq? (page-id p) id)) (gallery-pages-of g)))
(define (gallery-page-element g) (signal-view-child (unbox (gallery-shown g))))

(define (gallery-theme g look)
  (define family (find-theme-family (signal-peek (gallery-family g))))
  (define scheme (signal-peek (gallery-look g)))
  (cond [(eq? scheme 'system) (system-theme look #:family family)]
        [(eq? scheme 'high-contrast) high-contrast-theme]
        [(not (eq? family rally-family)) (fluent-theme #:scheme scheme #:family family)]
        [(eq? scheme 'light) light-theme]
        [else dark-theme]))
(define (look! g look) (signal-set! (gallery-look g) look) (retheme! g))
(define (family! g id) (signal-set! (gallery-family g) id) (retheme! g))
(define (retheme! g)
  (define h (here g))
  (root-set-theme! (place-root h) (gallery-theme g ((place-appearance h)))))

;; ---- checking and measuring -------------------------------------------------------------------------

;; Does (work page) for each page, one a turn of the host's loop, so the window answers in between; then (done).
(define (each-page! g doing pages work done)
  (define h (here g))
  (define (next! left)
    ((place-soon h)
     (lambda ()
       (cond
         [(null? left) (signal-set! (gallery-busy? g) #f) (done)]
         [else
          (signal-set! (gallery-status* g) (format "~a ~a\u2026" doing (page-title (car left))))
          ((place-frame! h))
          (with-handlers ([exn:fail? (lambda (e)
                                       (signal-set! (gallery-busy? g) #f)
                                       (signal-set! (gallery-status* g) (format "~a stopped: ~a" (page-title (car left)) (exn-message e))))])
            (work (car left))
            (next! (cdr left)))]))))
  (signal-set! (gallery-busy? g) #t)
  (next! pages))

(define (note! s id v) (signal-update! s (lambda (h) (hash-set h id v))))

(define (check-pages! g pages)
  (each-page! g "Checking" pages
              (lambda (p) (note! (gallery-results* g) (page-id p) (run-checks p)))
              (lambda ()
                (define rs (append-map (lambda (p) (hash-ref (gallery-results g) (page-id p) '())) pages))
                (define bad (length (failures rs)))
                (signal-set! (gallery-status* g)
                             (if (zero? bad) (format "All ~a checks pass" (length rs)) (format "~a of ~a checks fail" bad (length rs)))))))

(define (measure-pages! g pages)
  (define h (here g))
  (define r (place-root h))
  (define before (gallery-current g))
  (define focused (root-focused r))
  (each-page! g "Measuring" pages
              (lambda (p)
                (gallery-show! g (page-id p))
                ((place-frame! h))
                (define s (page-speed p (gallery-page-element g) r (place-frame! h)))
                (with-transaction
                  (note! (gallery-openings* g) (page-id p) (opening-time p))
                  (when s (note! (gallery-speeds* g) (page-id p) s))))
              (lambda ()
                (gallery-show! g before)
                ((place-frame! h))
                (when focused (root-focus! r focused))
                (signal-set! (gallery-status* g)
                             (if (= 1 (length pages)) (speed-text (car pages) (hash-ref (gallery-speeds g) (page-id (car pages)) #f))
                                 (format "Measured ~a pages" (length pages)))))))

;; ms to make a page and draw it for the first time, off screen
(define (opening-time p)
  (define t0 (current-inexact-milliseconds))
  (define-values (hl el) (open-offscreen p))
  (define t (- (current-inexact-milliseconds) t0))
  (root-close! (headless-root hl))
  t)

(define (ms v) (string-append (real->decimal-string v 1) " ms"))
(define (speed-text p s)
  (if s
      (format "~a: typically ~a, 95 of 100 within ~a, slowest ~a" (exercise-what (page-exercise p)) (ms (speed-median s)) (ms (speed-slow s)) (ms (speed-worst s)))
      "Nothing to measure here"))
(define (passed-text rs) (if rs (format "~a of ~a pass" (- (length rs) (length (failures rs))) (length rs)) "Not run"))

;; ---- the views --------------------------------------------------------------------------------------

(define (page-element g id)
  (define p (page-of g id))
  (if p ((page-view p)) (overview g)))

(define (whole-view g)
  (define current (gallery-current* g))
  (define shown
    (signal-view current #:keep? #t #:grow 1
                 (lambda (id) (reloadable id (page-element g id)))))
  (set-box! (gallery-shown g) shown)
  (define (about f other) (signal-map (lambda (id) (define p (page-of g id)) (if p (f p) other)) current))
  (define on-page? (signal-map (lambda (id) (and (page-of g id) #t)) current))
  (row #:grow 1 #:direction (gallery-direction g)
       (column #:min-width 190 #:max-width 190 #:padding 6
               (list-view #:key 'pages #:grow 1 #:name "Pages" #:selected current #:on-select (lambda (id) (gallery-show! g id))
                          #:source (list-source (cons 'overview (map page-id (gallery-pages-of g)))
                                                #:label (lambda (id) (define p (page-of g id)) (if p (page-title p) "Overview"))
                                                #:icon (lambda (id) (define p (page-of g id)) (if p (page-icon p) 'info)))))
       (column #:grow 1 #:padding 12 #:gap 8
               (row #:gap 6 #:align 'center
                    (text (about page-title "Overview") #:key 'title #:style-class 'title #:grow 1)
                    (choice (map theme-family-name theme-families) #:key 'family #:name "Theme"
                            #:selection (signal-map (lambda (id) (index-of (map theme-family-id theme-families) id)) (gallery-family g))
                            #:on-change (lambda (i) (family! g (theme-family-id (list-ref theme-families i)))))
                    (choice (map cdr looks) #:key 'look #:name "Light or dark"
                            #:selection (signal-map (lambda (k) (index-where looks (lambda (l) (eq? (car l) k)))) (gallery-look g))
                            #:on-change (lambda (i) (look! g (car (list-ref looks i)))))
                    (checkbox "Right to left" #:key 'rtl #:checked? (signal-map (lambda (d) (eq? d 'rtl)) (gallery-direction g))
                              #:on-change (lambda (v) (signal-set! (gallery-direction g) (if v 'rtl 'ltr)))))
               (text (about page-about "What works, how fast it is and what is missing. Return or a double click opens a page.") #:style-class 'secondary)
               (row #:gap 6 #:align 'center
                    (button #:key 'check #:action (gallery-action g 'check) #:visible? on-page?)
                    (button #:key 'measure #:action (gallery-action g 'measure) #:visible? on-page?)
                    (button #:key 'check-all #:action (gallery-action g 'check-all) #:visible? (signal-map not on-page?))
                    (button #:key 'measure-all #:action (gallery-action g 'measure-all) #:visible? (signal-map not on-page?))
                    (text (gallery-status* g) #:key 'status #:live 'polite #:grow 1))
               shown
               (details g))))

;; Under a page: its checks and what is missing.
(define (details g)
  (define (rows f on-overview) (signal-map (lambda (id rs) (define p (page-of g id)) (if p (f p (hash-ref rs id #f)) (on-overview rs))) (gallery-current* g) (gallery-results* g)))
  (define (table name s label icon empty)
    (list-view #:grow 1 #:name name #:empty empty
               #:source (signal-map (lambda (items) (list-source (range (length items)) #:label (lambda (i) (label (list-ref items i))) #:icon (lambda (i) (icon (list-ref items i)))))
                                    s #:equal? eq?)))
  (define checks
    (rows (lambda (p rs) (or rs (map (lambda (c) (result (check-what c) 'not-run)) (page-checks p))))
          (lambda (rs) (failures (append* (for/list ([p (in-list (gallery-pages-of g))]) (hash-ref rs (page-id p) '())))))))
  (tabs #:key 'details #:name "About this page" #:min-height 160 #:max-height 160
        ;; on the overview: the checks that failed, and all that is missing
        (list (tab "Checks" (lambda ()
                              (table "Checks" checks
                                     (lambda (r) (if (string? (result-failure r)) (string-append (result-what r) ": " (string-replace (result-failure r) "\n" " ")) (result-what r)))
                                     (lambda (r) (case (result-failure r) [(#f) 'checkmark-circle] [(not-run) 'question-circle] [else 'error-circle]))
                                     "No check has failed")))
              (tab "What is missing" (lambda ()
                                       (table "What is missing" (rows (lambda (p rs) (page-gaps p)) (lambda (rs) (all-gaps (gallery-pages-of g))))
                                              (lambda (x) (format "~a (Rally issue ~a)" (gap-what x) (gap-issue x))) (lambda (x) 'warning) "Nothing known"))))))

(define (overview g)
  (define source
    (signal-map (lambda (results speeds openings)
                  (list-source (map page-id (gallery-pages-of g))
                               #:label (lambda (id) (page-title (page-of g id)))
                               #:icon (lambda (id) (page-icon (page-of g id)))
                               #:cells (lambda (id)
                                         (define s (hash-ref speeds id #f)) (define o (hash-ref openings id #f))
                                         (list (passed-text (hash-ref results id #f))
                                               (if s (ms (speed-median s)) "\u2013") (if s (ms (speed-slow s)) "\u2013") (if o (ms o) "\u2013")
                                               (number->string (length (page-gaps (page-of g id))))))))
                (gallery-results* g) (gallery-speeds* g) (gallery-openings* g) #:equal? eq?))
  (list-view #:key 'overview #:grow 1 #:name "Overview" #:source source
             #:columns '(("Page" #f) ("Checks" 110) ("Typical step" 100) ("95 of 100" 90) ("To open" 90) ("Missing" 70))
             #:on-activate (lambda (id) (gallery-show! g id))))

;; ---- actions ----------------------------------------------------------------------------------------

(define (make-actions g)
  (define free? (signal-map not (gallery-busy? g)))
  (define ready? (signal-map (lambda (busy? id) (and (not busy?) (page-of g id) #t)) (gallery-busy? g) (gallery-current* g)))
  (define (this) (list (page-of g (gallery-current g))))
  (define pages (gallery-pages-of g))
  (define (page-action id title)
    (action id title #:checked? (signal-map (lambda (c) (eq? c id)) (gallery-current* g)) #:run (lambda () (gallery-show! g id))))
  (for/hasheq ([a (in-list
                   (append
                    (list
                     (action 'check "&Check this page" #:keys '((meta #\k)) #:enabled? ready? #:run (lambda () (check-pages! g (this))))
                     (action 'measure "&Measure this page" #:keys '((meta #\t)) #:enabled? ready? #:run (lambda () (measure-pages! g (this))))
                     (action 'check-all "Check &all pages" #:keys '((meta shift #\k)) #:enabled? free? #:run (lambda () (check-pages! g pages)))
                     (action 'measure-all "Measure a&ll pages" #:keys '((meta shift #\t)) #:enabled? free? #:run (lambda () (measure-pages! g pages)))
                     (action 'rtl "&Right to left" #:checked? (signal-map (lambda (d) (eq? d 'rtl)) (gallery-direction g))
                             #:run (lambda () (signal-update! (gallery-direction g) (lambda (d) (if (eq? d 'rtl) 'ltr 'rtl)))))
                     (page-action 'overview "Overview"))
                    (for/list ([p (in-list pages)]) (page-action (page-id p) (page-title p)))
                    (for/list ([l (in-list looks)])
                      (action (look-id (car l)) (cdr l) #:checked? (signal-map (lambda (k) (eq? k (car l))) (gallery-look g))
                              #:run (lambda () (look! g (car l)))))
                    (for/list ([f (in-list theme-families)])
                      (define id (theme-family-id f))
                      (action (family-id id) (theme-family-name f) #:checked? (signal-map (lambda (now) (eq? now id)) (gallery-family g))
                              #:run (lambda () (family! g id))))))])
    (values (action-id a) a)))
(define (look-id k) (string->symbol (format "look-~a" k)))
(define (family-id id) (string->symbol (format "theme-~a" id)))
(define (gallery-action g id) (hash-ref (gallery-actions g) id))
(define (gallery-menu-bar g)
  (define (a id) (gallery-action g id))
  (menu-bar (bar-menu "&Pages" (a 'overview) menu-separator (map (lambda (p) (a (page-id p))) (gallery-pages-of g)))
            (bar-menu "&Test" (a 'check) (a 'measure) menu-separator (a 'check-all) (a 'measure-all))
            (bar-menu "&View" (submenu "&Theme" (map (lambda (f) (a (family-id (theme-family-id f)))) theme-families) menu-separator
                                      (map (lambda (l) (a (look-id (car l)))) looks)) (a 'rtl))))

;; ---- the report -------------------------------------------------------------------------------------

;; Checks and times every page off screen and writes what it finds. Returns whether every check passed.
(define (report pages [out (current-output-port)])
  (define ok?
  (for/fold ([ok? #t]) ([p (in-list pages)])
    (define rs (run-checks p))
    (define-values (hl el) (open-offscreen p))
    (define s (page-speed p el (headless-root hl) (lambda () (headless-frame! hl))))
    (root-close! (headless-root hl))
    (fprintf out "~a: ~a\n" (page-title p) (passed-text rs))
    (for ([r (in-list (failures rs))]) (fprintf out "  FAILS ~a\n    ~a\n" (result-what r) (result-failure r)))
    (fprintf out "  ~a\n" (speed-text p s))
    (and ok? (null? (failures rs)))))
  (fprintf out "Missing:\n")
  (for ([x (in-list (all-gaps pages))]) (fprintf out "  ~a (#~a)\n" (gap-what x) (gap-issue x)))
  ok?)

(module+ main
  (require racket/cmdline "../rally/private/windows/window.rkt" (only-in "../rally/main.rkt" run-application) (only-in "../rally/element.rkt" current-invoker))
  (define report? #f)
  (define links (command-line #:program "gallery" #:once-each ["--report" "Write every check and speed as text, off screen" (set! report? #t)]
                              #:args links links))      ; rally-gallery:menus goes to that page
  (cond
    [report? (void (putenv "RALLY_HOST" "headless"))      ; a page may use a service of the host
             (exit (if (report gallery-pages) 0 1))]
    [else
     (define g (make-gallery))
     (define (open _files)
       (when (null? (unbox gallery-windows))
         (define w (open-window (gallery-view g) #:title "Rally Gallery" #:width 1040 #:height 760
                                #:follow-appearance (lambda (look) (gallery-theme g look))))
         (set-box! gallery-windows (list w))
         (gallery-attach! g (window-root w) #:frame! (lambda () (window-run-frame! w)) #:soon call-soon #:appearance system-appearance)
         (set-menu-bar! (gallery-menu-bar g))))
     (define (go-to! link)
       (define id (string->symbol (cadr (string-split link ":" #:trim? #f))))
       (when (memq id (cons 'overview (map page-id gallery-pages))) (gallery-show! g id)))
     ;; the window's callbacks run with the settings it is opened with, so this invoker hears of the add-ons on that page
     (void (parameterize ([current-invoker add-on-invoker])
             (run-application open #:id "org.rally.gallery" #:name "Rally Gallery" #:files links #:link-schemes '("rally-gallery") #:on-link go-to!)))]))
