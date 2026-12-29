#lang racket/base
;; An application's Info.plist, as xml/plist reads and writes it: raco exe's own, with what the description says in
;; place of what it guessed.
(require racket/contract/base racket/list xml/plist "description.rkt")
(provide (contract-out [app-plist (-> plist-dictionary? app? plist-dictionary?)]))

(define (plist-dictionary? v) (and (pair? v) (eq? (car v) 'dict)))

(define (app-plist plist a)
  (define entries
    (append
     (list (cons "CFBundleIdentifier" (app-identifier a))
           (cons "CFBundleName" (app-name a))
           (cons "CFBundleDisplayName" (app-name a))
           (cons "CFBundleShortVersionString" (app-version a))
           (cons "CFBundleVersion" (app-version a))
           (cons "NSHighResolutionCapable" '(true)))
     (if (null? (app-file-types a))
         '()
         (list (cons "CFBundleDocumentTypes" (cons 'array (map document-type (app-file-types a))))))
     (if (null? (app-link-schemes a))
         '()
         (list (cons "CFBundleURLTypes"
                     `(array (dict (assoc-pair "CFBundleURLName" ,(app-identifier a))
                                   (assoc-pair "CFBundleTypeRole" "Editor")
                                   (assoc-pair "CFBundleURLSchemes" (array ,@(app-link-schemes a))))))))))
  ;; raco exe's Info.plist claims Racket's own document types, which the application does not open
  (define replaced (cons "CFBundleDocumentTypes" (map car entries)))
  `(dict ,@(filter-not (lambda (pair) (member (cadr pair) replaced)) (cdr plist))
         ,@(for/list ([entry (in-list entries)]) (list 'assoc-pair (car entry) (cdr entry)))))

(define (document-type type)
  `(dict (assoc-pair "CFBundleTypeName" ,(file-type-title type))
         (assoc-pair "CFBundleTypeRole" "Editor")
         ;; a type that others have too stays with the application the person opens it with
         (assoc-pair "LSHandlerRank" ,(if (file-type-mime type) "Alternate" "Owner"))
         (assoc-pair "CFBundleTypeExtensions" (array ,@(file-type-extensions type)))))
