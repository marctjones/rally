;; The native libraries that Rally loads, as they are published: the one place that has their numbers (#460).
;;
;; set              the number in the names of the packages and of the library files in them, as librally_skia-10.so. Libraries that
;;                  differ from published ones need a new one (rally-tools/native-packages.rkt says why)
;; release          the GitHub release that has them
;; version          the version their packages have
;; skia-interface   the interface of native/rally-skia, which rs_interface in its src/lib.rs answers
;; accesskit-interface   that of native/rally-accesskit, which rally_ak_interface answers
;;
;; The loaders read this as they are compiled (native-set.rkt), and rally-tools/native-packages.rkt and the workflows as they run. An
;; info.rkt cannot read a file, so the addresses in Rally's repeat it, and rally-tests/rally-native-packages-test.rkt compares them.
((set "10") (release "rally-native-0.12") (version "0.12") (skia-interface 4) (accesskit-interface 1))
