(define-module (r0man guix home services gliver)
  #:use-module (gnu home services)
  #:use-module (gnu packages fonts)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (guix records)
  #:use-module (r0man guix packages wm)
  #:export (home-gliver-configuration
            home-gliver-service-type))

;;; Commentary:
;;;
;;; Home service for Gliver, a Guile Scheme window manager running on
;;; top of the River Wayland compositor.  Deploys the Gliver init file
;;; to ~/.config/gliver/init.scm and installs Gliver plus the fonts its
;;; default theme and statusbar expect.
;;;
;;; The Wayland session file itself comes from the system profile, see
;;; (r0man guix system m1).
;;;
;;; Code:

(define-record-type* <home-gliver-configuration>
  home-gliver-configuration make-home-gliver-configuration
  home-gliver-configuration?
  (init-file home-gliver-init-file
             (default (local-file "../files/gliver/init" "gliver-init.scm"))
             (description "Gliver init file, deployed to
~/.config/gliver/init.scm."))
  (packages home-gliver-packages
            (default (list font-iosevka
                           font-nerd-iosevka
                           gliver))
            (description "List of Gliver-related packages to install.")))

(define (home-gliver-files config)
  "Return alist of Gliver configuration files to deploy."
  `((".config/gliver/init.scm" ,(home-gliver-init-file config))))

(define home-gliver-service-type
  (service-type
   (name 'home-gliver)
   (extensions
    (list (service-extension home-files-service-type
                             home-gliver-files)
          (service-extension home-profile-service-type
                             home-gliver-packages)))
   (default-value (home-gliver-configuration))
   (description
    "Install and configure the Gliver window manager for River.")))
