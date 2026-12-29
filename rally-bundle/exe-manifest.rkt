#lang racket/base
;; A Windows program's manifest, which says what it is made for (rally #103). A program that raco exe makes has racket.exe's, for
;; which Windows stretches windows on a monitor of another scale and gives the dialogs of Windows XP.
;;
;;   (application-manifest)            for a program on Rally: pixels of its own on every monitor, today's dialogs and
;;                                     controls, UTF-8, long paths, and Windows 10 and 11
;;   (set-exe-manifest! exe bytes)     in place of the one it has. On Windows only
(require "../rally/platform/private/system-library.rkt" (rename-in racket/contract/base [-> c:->]) ffi/unsafe)
(provide
 (contract-out
  [application-manifest (c:-> bytes?)]
  [set-exe-manifest! (c:-> path? bytes? void?)]))

(define (application-manifest)
  (string->bytes/utf-8 #<<XML
<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0">
  <dependency>
    <dependentAssembly>
      <assemblyIdentity type="win32" name="Microsoft.Windows.Common-Controls" version="6.0.0.0"
                        processorArchitecture="*" publicKeyToken="6595b64144ccf1df" language="*"/>
    </dependentAssembly>
  </dependency>
  <trustInfo xmlns="urn:schemas-microsoft-com:asm.v3">
    <security>
      <requestedPrivileges><requestedExecutionLevel level="asInvoker" uiAccess="false"/></requestedPrivileges>
    </security>
  </trustInfo>
  <compatibility xmlns="urn:schemas-microsoft-com:compatibility.v1">
    <application><supportedOS Id="{8e0f7a12-bfb3-4fe8-b9a5-48fd50a15a9a}"/></application>
  </compatibility>
  <application xmlns="urn:schemas-microsoft-com:asm.v3">
    <windowsSettings>
      <dpiAware xmlns="http://schemas.microsoft.com/SMI/2005/WindowsSettings">true/pm</dpiAware>
      <dpiAwareness xmlns="http://schemas.microsoft.com/SMI/2016/WindowsSettings">PerMonitorV2</dpiAwareness>
      <longPathAware xmlns="http://schemas.microsoft.com/SMI/2016/WindowsSettings">true</longPathAware>
      <activeCodePage xmlns="http://schemas.microsoft.com/SMI/2019/WindowsSettings">UTF-8</activeCodePage>
    </windowsSettings>
  </application>
</assembly>
XML
                       ))

;; ---- the resource ---------------------------------------------------------------------------------------

(define kernel32 (and (eq? (system-type) 'windows) (system-library "kernel32")))
(define-syntax-rule (define-win name type) (define name (and kernel32 (get-ffi-obj 'name kernel32 type))))
(define-win LoadLibraryExW (_fun #:save-errno 'windows _string/utf-16 _pointer _uint32 -> _pointer))
(define-win FreeLibrary (_fun _pointer -> _int))
(define-win EnumResourceLanguagesW
  (_fun _pointer _intptr _intptr (_fun _pointer _intptr _intptr _uint16 _intptr -> _int) _intptr -> _int))
(define-win BeginUpdateResourceW (_fun #:save-errno 'windows _string/utf-16 _int -> _pointer))
(define-win UpdateResourceW (_fun #:save-errno 'windows _pointer _intptr _intptr _uint16 _bytes _uint32 -> _int))
(define-win EndUpdateResourceW (_fun #:save-errno 'windows _pointer _int -> _int))
(define RT_MANIFEST 24) (define program-manifest 1) (define us-english #x0409)
(define LOAD_LIBRARY_AS_DATAFILE 2)

(define (set-exe-manifest! exe bs)
  (define name (path->string exe))
  (define (check what ok?)
    (unless ok? (error 'rally-bundle "the manifest of ~a could not be set: ~a failed (Windows error ~a)" name what (saved-errno))))
  ;; the languages it has one in, each of which would go on beside the new one
  (define module (LoadLibraryExW name #f LOAD_LIBRARY_AS_DATAFILE))
  (check "LoadLibraryExW" module)
  (define languages '())
  (EnumResourceLanguagesW module RT_MANIFEST program-manifest
                          (lambda (_module _type _name language _) (set! languages (cons language languages)) 1) 0)
  (FreeLibrary module)
  (define update (BeginUpdateResourceW name 0))
  (check "BeginUpdateResourceW" update)
  (for ([language (in-list languages)])
    (check "UpdateResourceW" (positive? (UpdateResourceW update RT_MANIFEST program-manifest language #f 0))))
  (check "UpdateResourceW" (positive? (UpdateResourceW update RT_MANIFEST program-manifest us-english bs (bytes-length bs))))
  (check "EndUpdateResourceW" (positive? (EndUpdateResourceW update 0))))
