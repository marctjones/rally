#lang racket/base
;; The tray icon on Linux (layer 3; rally #361): a StatusNotifierItem, which KDE and others show, and GNOME with an extension
;; (Ubuntu has it). The desktop asks our object for the icon, and another for the menu (com.canonical.dbusmenu).
;;
;;   (gtk-tray post! dark? on-look-change!) -> the service the backend lists (mechanisms/tray.rkt); post! queues a host event; (dark?) says whether the
;;       desktop is dark, which an icon by name is drawn for; (on-look-change! proc) has proc called when that may have changed
;;
;; The desktop's calls come in atomic mode and are answered from what show! prepared. An item goes away with the name it is
;; registered under, so each time it shows it has a new one.
(require racket/list racket/string ffi/unsafe "ffi.rkt" "dbus.rkt" "../../mechanisms/tray.rkt" "../../mechanisms/menu-bar.rkt" (only-in "../../drawing/picture.rkt" picture-pixels)
         (only-in "../../tree/service.rkt" program-id) (only-in "../native/backend.rkt" host-call))
(provide gtk-tray)

(define-glib g_variant_get_int32 (_fun _pointer -> _int32))
(define process (get-ffi-obj "getpid" #f (_fun -> _int) (lambda () (lambda () 0))))

(define bus "org.freedesktop.DBus")
(define bus-path "/org/freedesktop/DBus")
(define watcher "org.kde.StatusNotifierWatcher")
(define watcher-path "/StatusNotifierWatcher")
(define item-interface "org.kde.StatusNotifierItem")
(define item-path "/StatusNotifierItem")
(define menu-interface "com.canonical.dbusmenu")
(define menu-path "/MenuBar")

(define item-xml #<<XML
<node><interface name="org.kde.StatusNotifierItem">
<property name="Category" type="s" access="read"/><property name="Id" type="s" access="read"/>
<property name="Title" type="s" access="read"/><property name="Status" type="s" access="read"/>
<property name="WindowId" type="i" access="read"/><property name="IconName" type="s" access="read"/>
<property name="IconPixmap" type="a(iiay)" access="read"/><property name="OverlayIconName" type="s" access="read"/>
<property name="AttentionIconName" type="s" access="read"/><property name="ToolTip" type="(sa(iiay)ss)" access="read"/>
<property name="ItemIsMenu" type="b" access="read"/><property name="Menu" type="o" access="read"/>
<method name="ContextMenu"><arg type="i" direction="in"/><arg type="i" direction="in"/></method>
<method name="Activate"><arg type="i" direction="in"/><arg type="i" direction="in"/></method>
<method name="SecondaryActivate"><arg type="i" direction="in"/><arg type="i" direction="in"/></method>
<method name="Scroll"><arg type="i" direction="in"/><arg type="s" direction="in"/></method>
<signal name="NewTitle"/><signal name="NewIcon"/><signal name="NewToolTip"/>
<signal name="NewStatus"><arg type="s"/></signal>
</interface></node>
XML
  )
(define menu-xml #<<XML
<node><interface name="com.canonical.dbusmenu">
<property name="Version" type="u" access="read"/><property name="TextDirection" type="s" access="read"/>
<property name="Status" type="s" access="read"/><property name="IconThemePath" type="as" access="read"/>
<method name="GetLayout"><arg type="i" direction="in"/><arg type="i" direction="in"/><arg type="as" direction="in"/>
<arg type="u" direction="out"/><arg type="(ia{sv}av)" direction="out"/></method>
<method name="GetGroupProperties"><arg type="ai" direction="in"/><arg type="as" direction="in"/><arg type="a(ia{sv})" direction="out"/></method>
<method name="GetProperty"><arg type="i" direction="in"/><arg type="s" direction="in"/><arg type="v" direction="out"/></method>
<method name="Event"><arg type="i" direction="in"/><arg type="s" direction="in"/><arg type="v" direction="in"/><arg type="u" direction="in"/></method>
<method name="EventGroup"><arg type="a(isvu)" direction="in"/><arg type="ai" direction="out"/></method>
<method name="AboutToShow"><arg type="i" direction="in"/><arg type="b" direction="out"/></method>
<method name="AboutToShowGroup"><arg type="ai" direction="in"/><arg type="ai" direction="out"/><arg type="ai" direction="out"/></method>
<signal name="ItemsPropertiesUpdated"><arg type="a(ia{sv})"/><arg type="a(ias)"/></signal>
<signal name="LayoutUpdated"><arg type="u"/><arg type="i"/></signal>
</interface></node>
XML
  )

;; ---- the menu ------------------------------------------------------------------------------------------

;; properties: a list of (cons name its text); command: the command, or #f
(struct node (id properties children command))
;; -> the root, whose id is 0, and every node by its id
(define (menu-nodes items)
  (define by-id (make-hasheqv))
  (define (make! properties children command [id (add1 (hash-count by-id))])
    (define n (node id properties children command))
    (hash-set! by-id id n)
    n)
  (define (label s) (cons "label" (gv-string (string-replace (menu-label-text s) "_" "__"))))   ; "_" marks a mnemonic
  (define (enabled on?) (if on? '() (list (cons "enabled" "false"))))
  (define (node-of c)
    (cond
      [(menu-separator? c) (make! (list (cons "type" "'separator'")) '() #f)]
      [(submenu*? c)
       (make! (list* (label (submenu*-label c)) (cons "children-display" "'submenu'") (enabled (submenu*-enabled? c)))
              (map node-of (submenu*-items c)) #f)]
      [else
       (make! (cons (label (menu-command*-label c))
                    (append (enabled (menu-command*-enabled? c))
                            (if (menu-command-check c)
                                (list (cons "toggle-type" "'checkmark'") (cons "toggle-state" (if (menu-command*-checked? c) "int32 1" "int32 0")))
                                '())))
              '() c)]))
  (define children (map node-of items))
  (define root (make! (list (cons "children-display" "'submenu'")) children #f 0))
  (values root by-id))

(define (properties-text n)
  (format "@a{sv} {~a}" (string-join (for/list ([p (in-list (node-properties n))]) (format "'~a': <~a>" (car p) (cdr p))) ", ")))
;; depth: how many levels below n, or -1 for all
(define (layout-text n depth)
  (format "(int32 ~a, ~a, @av [~a])" (node-id n) (properties-text n)
          (if (zero? depth) "" (string-join (for/list ([c (in-list (node-children n))]) (format "<~a>" (layout-text c (sub1 depth)))) ", "))))

;; ---- the icon --------------------------------------------------------------------------------------------

;; Rows of alpha, red, green and blue, in two sizes for an icon by name
(define (pixmaps-text icon color)
  (define (one p)
    (define-values (w h pixels) (picture-pixels p))
    (define out (open-output-string))
    (for ([i (in-range 0 (bytes-length pixels) 4)])
      (for ([at (in-list '(3 0 1 2))])
        (write (bytes-ref pixels (+ i at)) out)
        (write-char #\, out)))
    (define numbers (get-output-string out))
    (format "(~a, ~a, @ay [~a])" w h (substring numbers 0 (sub1 (string-length numbers)))))
  (define pictures (if (symbol? icon) (for/list ([size (in-list '(22 44))]) (tray-icon-picture icon size color)) (list icon)))
  (format "@a(iiay) [~a]" (string-join (map one pictures) ", ")))

;; ---- the service -------------------------------------------------------------------------------------------

(define (gtk-tray post! dark? on-look-change!)
  (define (later! thunk) (post! (host-call thunk)))
  ;; what the desktop is answered with
  (define title "") (define pixmaps "@a(iiay) []") (define click? #f) (define press! void)
  (define-values (root nodes) (menu-nodes '()))
  (define revision 1)
  (define drawn #f)              ; (cons icon color) of pixmaps
  (define name #f)               ; the bus name it shows under, or #f
  (define names 0)
  (define objects '())           ; the ids of our two objects
  (define (press-soon! what) (define press press!) (later! (lambda () (press what))))

  (define (item-property property)
    (case property
      [("Category") "'ApplicationStatus'"]
      [("Id") (gv-string (or (program-id) title))]
      [("Title") (gv-string title)]
      [("Status") "'Active'"]
      [("WindowId") "int32 0"]
      [("IconPixmap") pixmaps]
      [("ToolTip") (format "('', @a(iiay) [], ~a, '')" (gv-string title))]
      [("ItemIsMenu") (if click? "false" "true")]
      [("Menu") (format "objectpath '~a'" menu-path)]
      [else "''"]))
  (define (item-call method arguments)
    (when (and (equal? method "Activate") click?) (press-soon! 'click))
    #f)

  (define (menu-property property)
    (case property
      [("Version") "uint32 3"]
      [("TextDirection") "'ltr'"]
      [("Status") "'normal'"]
      [else "@as []"]))
  (define (number-at v i) (let ([c (gv-child v i)]) (begin0 (g_variant_get_int32 c) (g_variant_unref c))))
  (define (text-at v i) (let ([c (gv-child v i)]) (begin0 (gv-text c) (g_variant_unref c))))
  ;; event: (id what data time), a tuple
  (define (hear-event! event)
    (define n (hash-ref nodes (number-at event 0) #f))
    (when (and n (node-command n) (equal? (text-at event 1) "clicked"))
      (press-soon! (menu-command*-action (node-command n)))))
  (define (menu-call method arguments)
    (case method
      [("GetLayout")
       (format "(uint32 ~a, ~a)" revision (layout-text (hash-ref nodes (number-at arguments 0) root) (number-at arguments 1)))]
      [("GetGroupProperties")
       (define ids (gv-child arguments 0))
       (define wanted (for/list ([i (in-range (gv-count ids))]) (number-at ids i)))
       (g_variant_unref ids)
       (format "(@a(ia{sv}) [~a],)"
               (string-join (for*/list ([id (in-list (if (null? wanted) (sort (hash-keys nodes) <) wanted))]
                                        [n (in-value (hash-ref nodes id #f))] #:when n)
                              (format "(int32 ~a, ~a)" id (properties-text n)))
                            ", "))]
      [("GetProperty")
       (define n (hash-ref nodes (number-at arguments 0) root))
       (format "(<~a>,)" (cond [(assoc (text-at arguments 1) (node-properties n)) => cdr] [else "''"]))]
      [("Event") (hear-event! arguments) #f]
      [("EventGroup")
       (define events (gv-child arguments 0))
       (for ([i (in-range (gv-count events))])
         (define e (gv-child events i))
         (hear-event! e)
         (g_variant_unref e))
       (g_variant_unref events)
       "(@ai [],)"]
      [("AboutToShow") "(false,)"]
      [("AboutToShowGroup") "(@ai [], @ai [])"]
      [else #f]))

  (define (register!)
    (bus-call! watcher watcher-path watcher "RegisterStatusNotifierItem" (format "(~a,)" (gv-string name)) void))
  (define listening? #f)
  (define (listen!)
    (unless listening?
      (set! listening? #t)
      ;; the desktop's panel has started anew, and knows no items
      (void (bus-listen! bus bus-path bus "NameOwnerChanged"
                         (lambda (arguments)
                           (when (and (equal? (text-at arguments 0) watcher) (not (equal? (text-at arguments 2) "")))
                             (later! (lambda () (when name (register!))))))))))
  (define (appear!)
    (listen!)
    (set! names (add1 names))
    (define mine (format "~a-~a-~a" item-interface (process) names))
    (set! name mine)
    (set! objects (list (bus-serve! item-path item-xml item-interface item-call item-property)
                        (bus-serve! menu-path menu-xml menu-interface menu-call menu-property)))
    (bus-call! bus bus-path bus "RequestName" (format "(~a, uint32 0)" (gv-string mine))
               (lambda (reply) (later! (lambda () (when (equal? name mine) (register!)))))))

  ;; -> whether it is another than the one drawn
  (define (draw-icon! icon)
    (define look (cons icon (if (dark?) "white" "black")))
    (define new? (not (equal? look drawn)))
    (when new?
      (set! drawn look)
      (set! pixmaps (pixmaps-text icon (cdr look))))
    new?)
  (define (new-icon!) (bus-signal! item-path item-interface "NewIcon" #f))
  (on-look-change! (lambda () (later! (lambda () (when (and name (draw-icon! (car drawn))) (new-icon!))))))
  (define (show! icon new-title items new-click? pressed!)
    (cond
      [(or name (offered?))
       (define new-icon? (draw-icon! icon))
       (define new-title? (not (equal? title new-title)))
       (define-values (new-root new-nodes) (menu-nodes items))
       (set!-values (title click? press! root nodes revision) (values new-title new-click? pressed! new-root new-nodes (add1 revision)))
       (cond
         [name
          (when new-icon? (new-icon!))
          (when new-title? (for ([signal (in-list '("NewTitle" "NewToolTip"))]) (bus-signal! item-path item-interface signal #f)))
          (bus-signal! menu-path menu-interface "LayoutUpdated" (format "(uint32 ~a, 0)" revision))]
         [else (appear!)])
       #t]
      [else #f]))
  (define (hide!)
    (when name
      (bus-call! bus bus-path bus "ReleaseName" (format "(~a,)" (gv-string name)) void)
      (for-each bus-unserve! objects)
      (set! objects '())
      (set! name #f)))

  ;; Asked each time, as the panel may come later than the program.
  (define (offered?)
    (define reply
      (bus-ask watcher watcher-path "org.freedesktop.DBus.Properties" "Get" (format "('~a', 'IsStatusNotifierHostRegistered')" watcher)))
    (and reply
         (let* ([boxed (gv-child reply 0)] [v (g_variant_get_variant boxed)])
           (begin0 (and (equal? (g_variant_get_type_string v) "b") (g_variant_get_boolean v))
                   (for-each g_variant_unref (list v boxed reply))))))
  (make-tray-service show! hide! offered?))
