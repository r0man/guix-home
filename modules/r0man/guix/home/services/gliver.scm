(define-module (r0man guix home services gliver)
  #:use-module (gnu home services)
  #:use-module (gnu packages fonts)
  #:use-module (gnu packages imagemagick)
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
;;; to ~/.config/gliver/init.scm and the wallpaper it shows, and
;;; installs Gliver plus the fonts its default theme and statusbar
;;; expect.  Also deploys GTK 3 and 4 CSS that hides GTK's default
;;; client side title bar: GTK ignores the Wayland server side
;;; decoration protocol, and Gliver's status bar already shows the
;;; title.  The CSS is GTK-wide, so it applies under every session.
;;;
;;; The Wayland session file itself comes from the system profile, see
;;; (r0man guix system m1).
;;;
;;; Code:

;; Gliver's wallpaper-basic only reads PNG, so convert the JPEG the
;; other window managers use.
(define %wallpaper
  (computed-file
   "stop-customizing-start-working.png"
   (with-imported-modules '((guix build utils))
     #~(begin
         (use-modules (guix build utils))
         (invoke #$(file-append imagemagick "/bin/convert")
                 #$(local-file "../files/wallpapers/stop-customizing-start-working.jpg")
                 #$output)))
   #:options '(#:local-build? #t)))

(define-record-type* <home-gliver-configuration>
  home-gliver-configuration make-home-gliver-configuration
  home-gliver-configuration?
  (init-file home-gliver-init-file
             (default (local-file "../files/gliver/init" "gliver-init.scm"))
             (description "Gliver init file, deployed to
~/.config/gliver/init.scm."))
  (wallpaper home-gliver-wallpaper
             (default %wallpaper)
             (description "PNG wallpaper, deployed to
~/.local/share/wallpapers/stop-customizing-start-working.png."))
  (gtk3-css home-gliver-gtk3-css
            (default (local-file "../files/gtk/gtk-3.css"))
            (description "GTK 3 CSS, deployed to ~/.config/gtk-3.0/gtk.css."))
  (gtk4-css home-gliver-gtk4-css
            (default (local-file "../files/gtk/gtk-4.css"))
            (description "GTK 4 CSS, deployed to ~/.config/gtk-4.0/gtk.css."))
  (packages home-gliver-packages
            (default (list font-iosevka
                           font-nerd-iosevka
                           gliver))
            (description "List of Gliver-related packages to install.")))

(define (home-gliver-files config)
  "Return alist of Gliver configuration files to deploy."
  `((".config/gliver/init.scm" ,(home-gliver-init-file config))
    (".local/share/wallpapers/stop-customizing-start-working.png"
     ,(home-gliver-wallpaper config))
    (".config/gtk-3.0/gtk.css" ,(home-gliver-gtk3-css config))
    (".config/gtk-4.0/gtk.css" ,(home-gliver-gtk4-css config))))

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
