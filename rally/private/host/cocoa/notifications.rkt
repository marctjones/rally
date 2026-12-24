#lang racket/base
;; Notifications on macOS (layer 3; rally #361): UNUserNotificationCenter, which asks the person the first time.
;;
;;   cocoa-notifications    the service the backend lists (mechanisms/notifications.rkt)
;;
;; It is only for a program in a bundle with an identifier: it raises in another, as one started by racket, so there are none then.
;; With RALLY_NO_ACTIVATE (app.rkt) there are none either: a test shows the person at the machine nothing.
;; Buttons belong to a category, and the center is given all the categories at once: one is kept for each row of titles.
(require ffi/unsafe "ffi.rkt" "app.rkt" "../../mechanisms/notifications.rkt" "../native/callback.rkt" (only-in "../native/backend.rkt" host-call))
(provide cocoa-notifications)
(define-logger rally)

(void (ffi-lib "/System/Library/Frameworks/UserNotifications.framework/UserNotifications"))
(import-class NSObject NSBundle NSMutableSet NSMutableArray UNUserNotificationCenter UNMutableNotificationContent
              UNNotificationRequest UNNotificationCategory UNNotificationAction)

(define UNAuthorizationOptionAlert 4)
(define UNNotificationCategoryOptionCustomDismissAction 1)     ; closing it is told too
(define presentation (bitwise-ior 8 16))                       ; List and Banner, also while the program is in front

(define answers (make-hash))      ; key -> answer!; changed on the interface thread
(define later (make-hash))        ; key -> what shows it, until the person's consent is known
(define (post! thunk) (queue-event! (host-call thunk)))

(define (choice-of name)
  (cond [(equal? name "com.apple.UNNotificationDefaultActionIdentifier") 'open]
        [(string->number name) => values]
        [else 'gone]))
(define-callback-class RallyNotificationDelegate NSObject
  []
  [-a #:while-waiting _void (userNotificationCenter: [_id center] didReceiveNotificationResponse: [_id response] withCompletionHandler: [_pointer done])
      (guarded (void)
        (define key (tell #:type _NSString (tell (tell response notification) request) identifier))
        (define choice (choice-of (tell #:type _NSString response actionIdentifier)))
        (post! (lambda ()
                 (define answer! (hash-ref answers key #f))
                 (when answer!
                   (hash-remove! answers key)
                   (answer! choice))))
        (call-block done (_fun _pointer -> _void)))]
  [-a #:while-waiting _void (userNotificationCenter: [_id center] willPresentNotification: [_id shown] withCompletionHandler: [_pointer done])
      (guarded (void) (call-block done (_fun _pointer _NSUInteger -> _void) presentation))])

(define the-center #f)
(define (center)
  (unless the-center
    (set! the-center (tell UNUserNotificationCenter currentNotificationCenter))
    (tellv the-center setDelegate: (tell (tell RallyNotificationDelegate alloc) init)))
  the-center)

(define categories '())           ; the rows of titles there is a category for
(define (category-name titles) (format "~s" titles))
(define (know-category! titles)
  (unless (member titles categories)
    (set! categories (cons titles categories))
    (define all (tell NSMutableSet set))
    (for ([titles (in-list categories)])
      (define buttons (tell NSMutableArray array))
      (for ([title (in-list titles)] [i (in-naturals)])
        (tellv buttons addObject: (tell UNNotificationAction actionWithIdentifier: #:type _NSString (number->string i)
                                        title: #:type _NSString title options: #:type _NSUInteger 0)))
      (tellv all addObject: (tell UNNotificationCategory categoryWithIdentifier: #:type _NSString (category-name titles)
                                  actions: buttons intentIdentifiers: (tell NSMutableArray array)
                                  options: #:type _NSUInteger UNNotificationCategoryOptionCustomDismissAction)))
    (tellv (center) setNotificationCategories: all)))

;; The center answers at once when the person has decided before, so each asks, and one who changes their mind in the settings is heard.
(define (show! key title body buttons answer!)
  (define (add!)
    (with-autorelease
      (know-category! buttons)
      (define content (tell (tell (tell UNMutableNotificationContent alloc) init) autorelease))
      (tellv content setTitle: #:type _NSString title)
      (tellv content setBody: #:type _NSString body)
      (tellv content setCategoryIdentifier: #:type _NSString (category-name buttons))
      (tellv (center) addNotificationRequest: (tell UNNotificationRequest requestWithIdentifier: #:type _NSString key content: content trigger: #f)
             withCompletionHandler: #:type _pointer #f)))
  (cond
    [(offered?)
     (hash-set! answers key answer!)
     (hash-set! later key add!)
     (define (decided! yes? problem)
       (post! (lambda ()
                (define mine? (eq? add! (hash-ref later key #f)))   ; not withdrawn, nor replaced
                (when mine? (hash-remove! later key))
                (cond [(and mine? yes?) (add!)]
                      [mine?
                       (log-rally-info "macOS shows no notification: ~a" (or problem "the person allows none"))
                       (hash-remove! answers key)
                       (answer! 'gone)]))))
     (with-autorelease
       (tellv (center) requestAuthorizationWithOptions: #:type _NSUInteger UNAuthorizationOptionAlert
              completionHandler: #:type _pointer (consent-block decided!)))
     #t]
    [else #f]))

(define (withdraw! key)
  (hash-remove! answers key)
  (hash-remove! later key)
  (with-autorelease
    (define keys (tell NSMutableArray array))
    (tellv keys addObject: #:type _NSString key)
    (tellv (center) removeDeliveredNotificationsWithIdentifiers: keys)))

(define (offered?)
  (and (not no-activate?)
       (with-autorelease (and (tell #:type _NSString (tell NSBundle mainBundle) bundleIdentifier) #t))))

(define cocoa-notifications (make-notifications show! withdraw! offered?))
