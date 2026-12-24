#lang racket/base
;; rally's layers (rally/, the widget toolkit; its design §5): the modules at its top (gfx, theme,
;; look, field-model, text-lib, main excepted) require no host, and nothing
;; in the repository requires racket/gui. That nothing in rally/ requires rackmac/ is Rackmac's layer lint's rule
;; (tools/layers.rkt there). Reads the sources, so it runs on every platform. rally-tests/ is not a layer.
(require rackunit racket/file racket/path racket/runtime-path racket/string)
(define-runtime-path rally-dir "..")   ; the repository's root is the rally collection
;; simplified: the unsimplified path runs through rally-tests/, which the listing below leaves out
(define rally (simple-form-path rally-dir))

;; Whether a listing goes into the folder d: not into what is compiled, nor into one whose name starts with a dot, such as git's
;; own and .claude, which can hold other checkouts of Rally (rally #408).
(define (own-folder? d) (not (regexp-match? #rx"^(compiled$|[.])" (path->string (file-name-from-path d)))))

(define (code-of p) (regexp-replace* #px"(?m:;[^\n]*$)" (file->string p) ""))

(test-case "rally's top-level modules never require a host"
  (define top (for/list ([p (in-list (directory-list rally #:build? #t))]
                         #:when (regexp-match? #rx"[.]rkt$" (path->string p))
                         #:unless (member (path->string (file-name-from-path p)) '("main.rkt" "info.rkt" "test.rkt" "live.rkt" "inspector.rkt" "door.rkt")))
                p))
  (check-true (>= (length top) 4))
  (for ([p (in-list top)])
    ;; tree/service.rkt is how a module asks for a host's service and names none: layer 1
    (check-false (regexp-match? #rx"\"host/(?!service[.]rkt)" (code-of p))
                 (format "~a requires a module of host/" (file-name-from-path p)))))

;; The design's layers (§5): 0 drawing, 1 tree, 2 mechanisms, 3 runtime and the headless host,
;; 4 controls, 5 the default theme, and the windows (windows/window.rkt) above them all. rally-tests/ and rally-tools/ (the
;; importers, run by hand) are not layers. A module requires only
;; its own layer or lower ones. A rally module not listed here fails the test, so a new one is placed.
(define layers
  (hash
   "private/drawing-backend.rkt" 0
   "private/current-backend.rkt" 0
   "private/metal.rkt" 0
   "geom.rkt" 0
   "private/door-wire.rkt" 0
   "door-link.rkt" 0
   "private/renamed.rkt" 0
   "private/interface-thread.rkt" 0
   "private/memory.rkt" 0
   "cursor.rkt" 0
   "private/event-struct.rkt" 0
   "words.rkt" 0
   "gfx.rkt" 0
   "color.rkt" 0
   "font.rkt" 0
   "path.rkt" 0
   "print-page.rkt" 0
   "picture.rkt" 0
   "private/shaped-text.rkt" 0
   "private/gone.rkt" 0
   "private/parallel-work.rkt" 0
   "private/png.rkt" 0
   "paint.rkt" 0
   "private/row-scroll.rkt" 0
   "fonts.rkt" 0
   "icon.rkt" 0
   "icons/fluent.rkt" 0
   "effect.rkt" 0
   "material.rkt" 0
   "motion.rkt" 0
   "system-look.rkt" 0
   "private/on-the-way.rkt" 0
   "theme.rkt" 0
   "look.rkt" 0
   "text-lib.rkt" 0
   "private/rich-text.rkt" 0
   "platform-lib.rkt" 0
   "private/one-copy.rkt" 0
   "field-model.rkt" 0
   "text-layout.rkt" 0
   "text-style.rkt" 0
   "property.rkt" 1
   "text-decoration.rkt" 1
   "invoker.rkt" 1
   "signal.rkt" 1
   "settings.rkt" 1
   "action.rkt" 1
   "keys.rkt" 1
   "drag.rkt" 1
   "host/service.rkt" 1
   "host/backdrop.rkt" 1
   "host/print-service.rkt" 1
   "host/global-keys.rkt" 1
   "host/app-progress.rkt" 1
   "clipboard.rkt" 1
   "semantics.rkt" 1
   "private/constructor.rkt" 1
   "private/live-loader.rkt" 1
   "private/element.rkt" 1
   "private/view-values.rkt" 1
   "private/text-sides.rkt" 1
   "private/element-author.rkt" 1
   "subscribe.rkt" 1
   "private/style-declaration.rkt" 0
   "private/style-rule.rkt" 0
   "private/look-properties.rkt" 1
   "private/option-names.rkt" 0
   "private/range.rkt" 0
   "private/display-difference.rkt" 0
   "layout.rkt" 2
   "text-flow.rkt" 2
   "text-view-state.rkt" 2
   "style.rkt" 2
   "input.rkt" 2
   "private/touch.rkt" 2
   "accessibility.rkt" 2
   "tooltip.rkt" 2
   "items.rkt" 2
   "arriving.rkt" 2
   "item-source.rkt" 2
   "grid-source.rkt" 2
   "private/cell-look.rkt" 2
   "menu-bar.rkt" 2
   "host/notifications.rkt" 2
   "host/tray.rkt" 2
   "edit-menu.rkt" 2
   "dock-layout.rkt" 2
   "private/dock-geometry.rkt" 2
   "root.rkt" 3
   "moving.rkt" 3
   "behavior.rkt" 3
   "reload.rkt" 3
   "private/display-list.rkt" 3
   "private/kept-look.rkt" 3
   "private/inspection.rkt" 3
   "host/headless.rkt" 3
   "view.rkt" 3
   "accessibility-bridge.rkt" 3
   "host/native/callback.rkt" 3
   "host/native/placement.rkt" 3
   "host/native/backend.rkt" 3
   "host/native/clip-parts.rkt" 3
   "host/native/turns.rkt" 3
   "host/native/watchdog.rkt" 3
   "host/native/frame-clock.rkt" 3
   "host/native/driver.rkt" 3
   "host/native/test-backend.rkt" 3
   "host/native/accesskit.rkt" 3
   "host/native/accesskit-text.rkt" 3
   "controls/base.rkt" 4
   "controls/simple.rkt" 4
   "controls/record-form.rkt" 4
   "controls/combo-box.rkt" 4
   "controls/text-area.rkt" 4
   "controls/number-field.rkt" 4
   "elements/stepper.rkt" 4
   "elements/toolbar-panel.rkt" 4
   "private/text-drag.rkt" 4
   "elements/text-field.rkt" 4
   "elements/text-view.rkt" 4
   "controls/choice.rkt" 4
   "elements/scroll-area.rkt" 4
   "controls/menu.rkt" 4
   "elements/list-view.rkt" 4
   "controls/icon-button.rkt" 4
   "controls/toolbar.rkt" 4
   "controls/tabs.rkt" 4
   "elements/split-pane.rkt" 4
   "elements/slider.rkt" 4
   "elements/progress.rkt" 4
   "elements/reveal.rkt" 4
   "elements/signal-view.rkt" 4
   "controls/tree.rkt" 4
   "elements/text.rkt" 4
   "elements/image.rkt" 4
   "elements/button.rkt" 4
   "elements/popup.rkt" 4 "elements/dialog.rkt" 4 "text-span.rkt" 1
   "elements/grid-view.rkt" 4
   "controls/data-grid.rkt" 4
   "private/scroll-bar.rkt" 4
   "private/overscroll.rkt" 4
   "private/view-kinds.rkt" 4
   "private/view-queue.rkt" 4
   "private/view-editor.rkt" 4
   "private/view-grid.rkt" 4
   "describe.rkt" 4
   "controls/description-view.rkt" 4
   "controls/place-view.rkt" 4
   "controls/task-view.rkt" 4
   "elements/menu-strip.rkt" 4
   "elements/dock.rkt" 4
   "private/paste.rkt" 4
   "theme/default.rkt" 5
   "pages.rkt" 5
   "theme/fluent-tokens.rkt" 5
   "host/window.rkt" 8
   "host/door.rkt" 8
   "host/document-set.rkt" 8
   "host/documents.rkt" 8
   "host/print.rkt" 8
   "host/application.rkt" 8
   "demo/editor.rkt" 9
   "demo/gallery.rkt" 9
   "test.rkt" 9
   "live.rkt" 9
   "inspector.rkt" 9
   "main.rkt" 9
   ;; the public modules (rally #29: rally-tools/surface.rkt writes them) and the files that gave them their paths
   "element.rkt" 9
   "editor.rkt" 9
   "text.rkt" 9
   "draw.rkt" 9
   "description.rkt" 9
   "door.rkt" 9
   "door-client.rkt" 9
   "private/test-kit.rkt" 9
   "private/drawing-and-look.rkt" 9
   "info.rkt" 9))
(define (layer-of rel)
  ;; a native backend (host/gtk/, host/cocoa/, host/win32/) is OS calls under the driver's interface: layer 3
  ;; and the gallery's pages (rally-demo/gallery/), the example applications (rally-demo/apps/), the tutorial's programs (rally-demo/tutorial/) and the moved ones (rally-demo/moved/): layer 9
  (cond [(hash-ref layers rel #f)]
        [(string-prefix? rel "skia/") 0]
        [(string-prefix? rel "demo/gallery/") 9]
        [(string-prefix? rel "demo/apps/") 9]
        [(string-prefix? rel "demo/tutorial/") 9]
        [(string-prefix? rel "demo/moved/") 9]
        [(string-prefix? rel "scribblings/") 9]
        [(or (string-prefix? rel "host/gtk/") (string-prefix? rel "host/cocoa/") (string-prefix? rel "host/win32/")) 3]
        [else #f]))

;; Rally's hosts own their windows, and on Linux GTK 4 cannot even share a process with racket/gui's GTK 3. The
;; tests and tools are held to it too. The files are read as code, so a comment or a string may name racket/gui, and
;; so may the question whether a program loaded it: (module-declared? 'racket/gui/base #f), as windows/window.rkt asks. So may
;; the documentation: @racketmodname[racket/gui].
(define (names-racket/gui? form)
  (cond [(symbol? form) (and (memq form '(racket/gui racket/gui/base racket/gui/dynamic mred)) #t)]
        [(pair? form) (and (not (memq (car form) '(module-declared? racketmodname)))
                           (or (names-racket/gui? (car form)) (names-racket/gui? (cdr form))))]
        [else #f]))
(define (read-forms p)
  (parameterize ([read-accept-reader #t] [read-accept-lang #t])
    (call-with-input-file p (lambda (in) (syntax->datum (read-syntax p in))))))

(test-case "nothing in the repository requires racket/gui"
  (check-true (names-racket/gui? '(module m racket/base (#%module-begin (require racket/list racket/gui/base)))))
  (check-false (names-racket/gui? '(module m racket/base (module-declared? 'racket/gui/base #f) "racket/gui")))
  (define files (for/list ([p (in-directory rally own-folder?)]
                           #:when (regexp-match? #rx"[.](rkt|scrbl)$" (path->string p))
                           ;; this file: its examples above name it
                           #:unless (equal? (path->string (file-name-from-path p)) "rally-layering-test.rkt"))
                  p))
  (check-true (> (length files) 60) "the listing finds the modules")
  (for ([p (in-list files)])
    (check-false (names-racket/gui? (read-forms p)) (format "~a requires racket/gui" (find-relative-path rally p))))
  (check-false (regexp-match? #rx"gui-lib" (code-of (build-path rally "info.rkt"))) "info.rkt depends on gui-lib"))

;; rally-text/ is the text model: a package of its own once the repository splits (#1), so nothing outside it, Rally
;; included, may be required from inside it, and no drawing.
(test-case "rally-text requires racket/base's libraries and itself only"
  (define text-dir (build-path rally "rally-text"))
  (for ([p (in-directory text-dir own-folder?)]
        #:when (regexp-match? #rx"[.]rkt$" (path->string p)))
    (define code (code-of p))
    (check-false (regexp-match? #px"\\brally/|racket/(?:draw|gui|class)|rackmac" code) (format "~a reaches outside the package" p))
    (for ([m (in-list (regexp-match* #px"\"((?:\\.\\./)+[a-z/-]*[a-z-]+[.]rkt)\"" code #:match-select cadr))])
      (define target (simplify-path (build-path (path-only p) m)))
      (check-true (string-prefix? (path->string target) (path->string text-dir)) (format "~a requires ~a" p m)))))

;; rally-kit/ and rally-racket-draw/ are made of what any program can use of Rally (#362, #353).
(test-case "the packages on top of Rally require its public modules and themselves only"
  (define public (for/list ([f '("main.rkt" "draw.rkt" "element.rkt" "editor.rkt" "text.rkt" "description.rkt" "test.rkt")]) (build-path rally f)))
  (for* ([name '("rally-kit" "rally-racket-draw")]
         [dir (in-value (build-path rally name))]
         [p (in-directory dir own-folder?)]
         #:when (regexp-match? #rx"[.]rkt$" (path->string p)))
    (define in-tests? (regexp-match? #rx"[/\\]tests[/\\]" (path->string p)))
    (for ([m (in-list (regexp-match* #px"\"((?:\\.\\./)+[a-z/-]*[a-z-]+[.]rkt)\"" (code-of p) #:match-select cadr))])
      (define target (simplify-path (build-path (path-only p) m)))
      (check-true (or (string-prefix? (path->string target) (path->string dir))
                      (and (member target public) (or in-tests? (not (equal? target (build-path rally "test.rkt"))))))
                  (format "~a requires ~a" p m)))))

;; rally-platform/ is its own package with its own layering test (rally/platform/tests/).
(test-case "rally modules require only their own layer or lower ones"
  (define files (for*/list ([p (in-directory rally own-folder?)]
                            #:when (regexp-match? #rx"[.]rkt$" (path->string p))
                            ;; "/"-separated on every platform, as the table names them
                            [rel (in-value (string-join (map path->string (explode-path (find-relative-path rally (simple-form-path p)))) "/"))]
                            #:unless (regexp-match? #rx"(^|/)(tests|tools|native/rally-skia)/|^rally-(platform|text|kit|racket-draw|bundle)/" rel))
                  rel))
  (check-true (> (length files) 20) "the listing finds the modules")
  (for ([rel (in-list files)])
    (define l (layer-of rel))
    (check-not-false l (format "~a has no layer in this test's table" rel))
    (when l
      (define dir (let ([d (path-only rel)]) (if d (path->string d) ".")))
      (for ([m (in-list (regexp-match* #px"\"((?:\\.\\./|[a-z/-])*[a-z-]+[.]rkt)\"" (code-of (build-path rally rel)) #:match-select cadr))])
        ;; resolved under a made-up root /r, then named from it with "/" (Windows' separators too)
        (define parts (map path->string (explode-path (simplify-path (build-path "/r/" dir m) #f))))
        (define t (and (>= (length parts) 3) (equal? (cadr parts) "r") (layer-of (string-join (cddr parts) "/"))))
        (when t
          (check-true (<= t l) (format "~a (layer ~a) requires ~a (layer ~a)" rel l m t)))))))

;; Controls are functions over the primitives (rally/elements/): none defines an element class.
(test-case "controls/ defines no element class"
  (for ([f (in-list (directory-list (build-path rally-dir "controls") #:build? #t))]
        #:when (regexp-match? #rx"[.]rkt$" (path->string f)))
    (check-false (regexp-match? #rx"[(]define-element " (file->string f))
                 (format "~a uses define-element; make it a function over a primitive" f))))

;; One shown in another way would show under RALLY_HIDDEN too.
(test-case "the Cocoa host's windows come on the screen only through app.rkt (#309)"
  (define ways #rx"orderFront|orderWindow|makeKeyAndOrderFront|addChildWindow|beginSheet|beginWithCompletionHandler|runModal|popUp[A-Z]")
  (check-true (regexp-match? ways (code-of (build-path rally "host" "cocoa" "app.rkt"))) "it looks for the right names")
  (for ([f (in-list (directory-list (build-path rally "host" "cocoa") #:build? #t))]
        #:when (regexp-match? #rx"[.]rkt$" (path->string f))
        #:unless (equal? (path->string (file-name-from-path f)) "app.rkt"))
    (check-false (regexp-match ways (code-of f)) (path->string (file-name-from-path f)))))
