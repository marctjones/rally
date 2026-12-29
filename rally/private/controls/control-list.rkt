#lang racket/base
;; Every control that a designer of windows can place, as data (rally #657): its module, its properties and events, how much may stand in it,
;; and the shortest code that makes one that can be used. The properties are those that the constructor takes, so they cannot
;; drift from the code; the rest is the table below. rally-tests/rally-design-test.rkt says when a public constructor is in neither the table
;; nor its list of those left out, and runs every sample.
;;
;;   (controls)        in the order of a palette
;;   (control-of v)    the one that an element is, or that a symbol names, or #f
(require "../base/contract.rkt" racket/list racket/string
         (except-in "../tree/element.rkt" control?) (only-in "../tree/element.rkt" [control? made-as?]) "../tree/property.rkt" "../tree/constructor.rkt" "../tree/look-properties.rkt" "../base/record.rkt"
         "../mechanisms/layout.rkt" "../elements/scroll-area.rkt" "../elements/split-pane.rkt" "../elements/reveal.rkt" "tabs.rkt"
         "../elements/text.rkt" "../elements/text-field.rkt" "text-area.rkt" "number-field.rkt" "combo-box.rkt" "../elements/text-view.rkt"
         "../elements/button.rkt" "icon-button.rkt" "toolbar.rkt" "simple.rkt" "choice.rkt" "../elements/slider.rkt" "../elements/stepper.rkt"
         "../elements/list-view.rkt" "tree.rkt" "data-grid.rkt" "../elements/grid-view.rkt" "../elements/diagram.rkt" "../elements/progress.rkt" "../elements/image.rkt")
(provide
 (contract-out
  [controls (-> (listof control?))]
  [control-of (-> (or/c element? symbol?) (or/c #f control?))]
  [rename control*? control? (-> any/c boolean?)]
  [control-name (-> control? symbol?)]
  [control-module (-> control? symbol?)]
  [control-group (-> control? (or/c 'layout 'text 'press 'choose 'data 'show))]
  [control-children (-> control? (or/c 0 1 2 +inf.0))]
  [control-sample (-> control? string?)]
  [control-constructor (-> control? procedure?)]
  [control-properties (-> control? (listof control-property?))]
  [control-property? (-> any/c boolean?)]
  [control-property-name (-> control-property? symbol?)]
  [control-property-group (-> control-property? (or/c 'event 'own 'look 'common))]
  [control-property-takes (-> control-property? any/c)]
  [control-property-kind (-> control-property? (or/c #f value-kind?))]
  [control-property-default (-> control-property? any/c)]
  [control-property-required? (-> control-property? boolean?)]
  [control-property-accepts? (-> control-property? any/c boolean?)]))

;; children: how many controls may stand in it. sample: code for module and rally, a datum here and text for who asks
(struct control (name constructor module group children code) #:name control-struct #:constructor-name make)
;; as a person writes it: '(1 2) and not (quote (1 2))
(define (control-sample c) (substring (format "~v" (control-code c)) 1))
(define control*? control?)

(define-syntax entry
  (syntax-rules () [(_ name group children sample) (make 'name name 'rally group children sample)]
                   [(_ name group children sample module) (make 'name name 'module group children sample)]))
(define-syntax-rule (group-of g (name rest ...) ...) (list (entry name g rest ...) ...))

(define all
  (append
   (group-of 'layout
     (column +inf.0 '(column #:gap 8)) (row +inf.0 '(row #:gap 8 #:align 'center)) (wrap-row +inf.0 '(wrap-row #:gap 8 #:line-gap 8))
     (grid +inf.0 '(grid #:columns (list auto (fr 1)) #:column-gap 8 #:row-gap 8))
     (scroll-area 1 '(scroll-area #:grow 1 (column #:gap 8)))
     (split-pane 2 '(split-pane #:name "Panes" #:grow 1 #:position 200 (column #:gap 8) (column #:gap 8)))
     (reveal +inf.0 '(reveal #:open? #t #:gap 8))
     (tabs 0 '(tabs (list (tab "First" (column #:gap 8)) (tab "Second" (column #:gap 8))) #:name "Pages")))
   (group-of 'text
     (text 0 '(text "Text")) (text-field 0 '(text-field #:name "Field" #:width 200)) (text-area 0 '(text-area #:name "Note" #:lines 3))
     (number-field 0 '(number-field 0 #:name "Number" #:width 100)) (combo-box 0 '(combo-box "" '("One" "Two") #:name "Value" #:width 200))
     (text-view 0 '(text-view (text-document "") #:name "Text" #:height 120) rally/editor))
   (group-of 'press
     (button 0 '(button "Button")) (icon-button 0 '(icon-button 'save #:name "Save")) (toolbar +inf.0 '(toolbar #:name "Tools")))
   (group-of 'choose
     (checkbox 0 '(checkbox "Yes or no")) (switch 0 '(switch "On or off")) (radio-group 0 '(radio-group '("One" "Two") #:name "Choice" #:selection 0))
     (choice 0 '(choice '("One" "Two") #:name "Choice" #:selection 0)) (slider 0 '(slider #:name "Amount" #:width 160)) (stepper 0 '(stepper)))
   (group-of 'data
     (list-view 0 '(list-view #:name "List" #:height 120 #:source (list-source '("One" "Two"))))
     (tree 0 '(tree '("One" "Two") (lambda (item) '()) #:name "Tree" #:height 120))
     (grid-view 0 '(grid-view #:name "Grid" #:height 120 #:source (grid-source #:rows (lambda () 3) #:columns (lambda () 3) #:cell (lambda (row column) ""))) rally/grid)
     (data-grid 0 '(data-grid #:name "Table" #:height 120 #:source (grid-source #:rows (lambda () 3) #:columns (lambda () 3) #:cell (lambda (row column) ""))) rally/grid)
     (diagram 0 '(diagram #:name "Diagram" #:height 160 #:source (diagram-source '("One" "Two") (lambda (thing) (if (equal? thing "One") '("Two") '())))) rally/diagram))
   (group-of 'show
     (icon 0 '(icon 'info)) (progress 0 '(progress #:name "Progress" #:value 1/2)) (canvas 0 '(canvas (lambda (g w h look) (void)) #:width 120 #:height 80)))))
(define by-name (for/hasheq ([c (in-list all)]) (values (control-name c) c)))
(define (controls) all)
;; a column and a row are both a stack, and an icon is an image of an icon's name
(define (control-of v)
  (define name (if (symbol? v) v (or (element-control v) (element-type-name (element-type v)))))
    (define its
    (cond [(symbol? v) name]
          [(eq? name 'stack) (if (eq? (property v 'orientation) 'horizontal) 'row 'column)]
          [(and (eq? name 'image) (symbol? (property v 'picture))) 'icon]
          [else name]))
  (hash-ref by-name its #f))

;; ---- properties -------------------------------------------------------------------------------------

(struct control-property (spec group kind) #:constructor-name make-property)
(define (control-property-name p) (property-spec-name (control-property-spec p)))
(define (control-property-takes p) (contract-name (property-spec-contract (control-property-spec p))))
(define (control-property-default p) (property-spec-default (control-property-spec p)))
(define (control-property-required? p) (property-spec-required? (control-property-spec p)))
(define (control-property-accepts? p v) (property-accepts? (control-property-spec p) v))

(define looks (map property-spec-name look-properties))
(define commons (map property-spec-name (type-properties base-type)))
(define groups '(event own look common))
(define (control-properties c)
  (define all
    (for/list ([s (in-list (constructor-properties (control-constructor c)))])
      (define name (property-spec-name s))
      (make-property s (cond [(event? s) 'event] [(memq name looks) 'look] [(memq name commons) 'common] [else 'own]) (kind-of (contract-name (property-spec-contract s))))))
  (append* (for/list ([g (in-list groups)]) (filter (lambda (p) (eq? (control-property-group p) g)) all))))

;; An event is a procedure that the control calls when the person does something: Rally names each on-something, but for a
;; button's action. One that answers a question of the control's, as #:validate and #:draw do, is none.
(define (event? s)
  (define name (symbol->string (property-spec-name s)))
  (or (string=? name "action") (string-prefix? name "on-")))

;; The value kind that a contract's name stands for, or #f where only code says the value. #f beside others means that the
;; property is not given, which a designer says by leaving it out.
(define (kind-of takes)
  (define (whole #:min [low -inf.0]) (number-value #:min low))
  (define (real #:min [low -inf.0] #:max [high +inf.0]) (number-value #:min low #:max high #:decimals 2 #:step (if (<= (- high low) 1) 0.1 1)))
  (define (constant v) (cond [(and (pair? v) (eq? (car v) 'quote)) (list (cadr v))] [(or (number? v) (boolean? v)) (list v)] [else #f]))
  (cond
    [(eq? takes 'boolean?) (boolean-value)]
    [(eq? takes 'string?) (text-value)]
    [(memq takes '(natural? exact-nonnegative-integer?)) (whole #:min 0)]
    [(eq? takes 'exact-positive-integer?) (whole #:min 1)]
    [(eq? takes 'exact-integer?) (whole)]
    [(memq takes '(real? rational?)) (real)]
    [(and (pair? takes) (memq (car takes) '(>=/c >/c)) (real? (cadr takes))) (real #:min (cadr takes))]
    [(and (pair? takes) (memq (car takes) '(real-in between/c)) (andmap real? (cdr takes))) (real #:min (cadr takes) #:max (caddr takes))]
    [(and (pair? takes) (eq? (car takes) 'or/c))
     (define given (remq #f (cdr takes)))
     (define constants (map constant given))
     (cond [(null? given) #f]
           [(andmap values constants) (choice-value (append* constants) #:label (lambda (v) (format "~s" v)))]
           [(null? (cdr given)) (kind-of (car given))]
           [else #f])]
    [else #f]))
