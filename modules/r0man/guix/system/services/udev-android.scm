(define-module (r0man guix system services udev-android)
  #:use-module (gnu packages android)
  #:use-module (gnu services base)
  #:export (%udev-android-service))

;; Let members of the adbusers group, and the user of the active seat,
;; use Android devices with adb and fastboot.  The service creates the
;; adbusers group the rules name.
(define %udev-android-service
  (udev-rules-service 'android android-udev-rules #:groups '("adbusers")))
