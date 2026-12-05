(define-module (r0man guix system m1)
  #:use-module ((gnu services sound) #:prefix sound:)
  #:use-module (asahi guix initrd)
  #:use-module (asahi guix packages audio)
  #:use-module (asahi guix packages linux)
  #:use-module (asahi guix packages misc)
  #:use-module (gnu packages linux)
  #:use-module (asahi guix services firmware)
  #:use-module (asahi guix services sound)
  #:use-module (asahi guix services substitutes)
  #:use-module (asahi guix services udev)
  #:use-module (gnu  bootloader m1n1)
  #:use-module (gnu bootloader)
  #:use-module (gnu packages display-managers)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages package-management)
  #:use-module (gnu packages window-management)
  #:use-module (gnu packages xorg)
  #:use-module (gnu services base)
  #:use-module (gnu services containers)
  #:use-module (gnu services dbus)
  #:use-module (gnu services desktop)
  #:use-module (gnu services guix)
  #:use-module (gnu services linux)
  #:use-module (gnu services networking)
  #:use-module (gnu services sddm)
  #:use-module (gnu services xorg)
  #:use-module (gnu services)
  #:use-module (gnu system accounts)
  #:use-module (gnu system shadow)
  #:use-module (gnu system file-systems)
  #:use-module (gnu system mapped-devices)
  #:use-module (gnu system nss)
  #:use-module (gnu system uuid)
  #:use-module (gnu system)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix packages)
  #:use-module (r0man guix channels)
  #:use-module (r0man guix home environments gascity)
  #:use-module (r0man guix home environments m1)
  #:use-module (r0man guix services github-actions)
  #:use-module (r0man guix packages display-managers)
  #:use-module (r0man guix secrets)
  #:use-module (r0man guix system desktop)
  #:use-module (r0man guix system services gascity)
  #:use-module (r0man guix system services keyboard)
  #:use-module (r0man guix system services qemu)
  #:use-module (r0man guix system services xorg)
  #:use-module (sops secrets)
  #:use-module (sops services sops)
  #:use-module (srfi srfi-1))

(define %bootloader
  (bootloader-configuration
   (bootloader m1n1-u-boot-grub-bootloader)
   (targets (list "/boot/efi"))
   (keyboard-layout %keyboard-layout)))

(define %channels
  (list asahi-channel
        guix-channel
        nonguix-channel
        r0man-guix-channel
        sops-guix-channel))

(define %home-service
  (service guix-home-service-type
           `(("gascity" ,gascity-home-environment)
             ("roman" ,m1-home-environment))))

(define %packages
  (cons* alsa-utils
         niri
         sway
         asahi-scripts
         power-profiles-daemon ;; for powerprofilesctl, talks to tuned-ppd
         network-manager
         (remove (lambda (package)
                   (equal? "network-manager" (package-name package)))
                 (cons* hyprland
                        stumpwm
                        (operating-system-packages desktop-operating-system)))))

(define %mapped-devices
  (list (mapped-device
         (source (uuid "56b68fba-21cb-49b5-ac44-84dc382f3426"))
         (target "cryptroot")
         (type luks-device-mapping))
        (mapped-device
         (source "bombaclaat")
         (targets (list "bombaclaat-root"
                        "bombaclaat-swap"))
         (type lvm-device-mapping))))

(define %file-systems
  (cons* (file-system
           (mount-point "/")
           (device "/dev/mapper/bombaclaat-root")
           (type "ext4")
           (needed-for-boot? #t)
           (dependencies %mapped-devices))
         (file-system
           (mount-point "/boot/efi")
           (device (uuid "9FBE-130E" 'fat32))
           (type "vfat"))
         %base-file-systems))

(define %xorg-configuration
  (xorg-configuration
   (keyboard-layout %keyboard-layout)
   (modules (list xf86-video-fbdev
                  xf86-input-libinput
                  xf86-input-evdev
                  xf86-input-mouse))
   (extra-config (list %xorg-libinput-config
                       %xorg-modeset-config))))

(define %sddm-service
  (service sddm-service-type
           (sddm-configuration
            (auto-login-user "roman")
            (sddm sddm-qt5)
            (theme "guix-sugar-light")
            (themes-directory (file-append guix-sugar-light-sddm-theme "/share/sddm/themes"))
            (xorg-configuration %xorg-configuration))))

(define %rootless-podman-service
  (service rootless-podman-service-type
           (rootless-podman-configuration
            (subgids
             (list (subid-range (name "roman"))))
            (subuids
             (list (subid-range (name "roman")))))))

(define %asahi-kernel-module-config
  (simple-service 'asahi-config etc-service-type
                  (list `("modprobe.d/asahi.conf"
                          ,(plain-file "asahi.conf" "options asahi debug_flags=1")))))

;; Two CI runners for the burningswell org (labels burningswell + ci, no
;; deploy label).  The mint one-shot reads the fine-grained PAT, which
;; needs the org permission "Self-hosted runners: read and write".  The
;; PAT is decrypted by SOPS with the host age key in
;; /root/.config/sops/age/keys.txt.
(define %github-runner-pat
  (sops-secret
   (key '("github" "runner-pat"))
   (file m1-secrets-file)
   (user "root")
   (group "root")
   (permissions #o400)))

(define %sops-secrets
  (service sops-secrets-service-type
           (sops-service-configuration
            (secrets (list %github-runner-pat)))))

(define %github-actions-runner
  (service github-actions-runner-service-type
           (list
            (github-actions-runner-configuration
             (id "ci")
             (instances 2)
             (url "https://github.com/burningswell")
             (token "/var/lib/github-actions-runner/registration-token")
             (name "m1-ci")
             (labels '("burningswell" "ci"))
             (replace? #t)
             (environment-variables
              '("PATH=/run/current-system/profile/bin:/run/current-system/profile/sbin"))
             (requirements '(github-actions-runner-token))))))

(define %github-actions-runner-token-mint
  (service github-actions-runner-token-mint-service-type
           (github-actions-runner-token-configuration
            (url "https://github.com/burningswell")
            (pat-file (sops-secret->secret-file %github-runner-pat))
            (requirements '(sops-secrets))
            (runner-config-files
             (github-actions-runner-config-files
              (service-value %github-actions-runner))))))

(define %tuned-service
  (service tuned-service-type
           (tuned-configuration
            (power-profiles-daemon-support? #t))))

;; Fedora Asahi Remix ships this via asahi-scripts: keep the SD card
;; reader out of runtime autosuspend, which TuneD's powersave profile
;; would otherwise enable.
(define %udev-sdhci-autosuspend-service
  (udev-hardware-service
   'asahi-sdhci-autosuspend
   (file->udev-hardware
    "65-autosuspend-override-asahi-sdhci.hwdb"
    (plain-file "65-autosuspend-override-asahi-sdhci.hwdb"
                "pci:v000017A0d00009755*\n ID_AUTOSUSPEND=0\n"))))

(define %services
  (modify-services (cons* (service iwd-service-type)
                          %sops-secrets
                          %github-actions-runner-token-mint
                          %github-actions-runner
                          (service alsa-service-type)
                          (service asahi-firmware-service-type)
                          (service kernel-module-loader-service-type '("asahi" "appledrm" "xt_comment"))
                          (service asahi-substitutes-service-type)
                          (service sound:speakersafetyd-service-type)
                          (service iptables-service-type)
                          (service rtkit-service-type)
                          (service tor-service-type)
                          %asahi-kernel-module-config
                          %home-service
                          %qemu-service-aarch64
                          %rootless-podman-service
                          %sddm-service
                          %udev-backlight-service
                          %udev-kbd-backlight-service
                          %udev-mtd-by-name-service
                          %udev-sdhci-autosuspend-service
                          %tuned-service
                          (append %gascity-account-services
                                  (operating-system-user-services
                                   desktop-operating-system)))
    (delete sound:alsa-service-type)
    (delete sound:pulseaudio-service-type)
    (delete slim-service-type)
    (delete wpa-supplicant-service-type)
    (elogind-service-type
     config =>
     (elogind-configuration
      (inherit config)
      (handle-lid-switch 'suspend)
      (handle-lid-switch-docked 'ignore)
      (handle-lid-switch-external-power 'suspend)
      (suspend-state '("freeze"))))
    (network-manager-service-type
     config =>
     (network-manager-configuration
      (inherit config)
      (extra-configuration-files
       (list `("iwd.conf"
               ,(plain-file "nm-iwd.conf"
                            "[device]\nwifi.backend=iwd\n"))
             `("dns.conf"
               ,(plain-file "nm-dns.conf"
                            "[main]\nrc-manager=file\n"))))))
    (guix-service-type
     config =>
     (guix-configuration
      (inherit config)
      (channels %channels)
      ;; TODO: Is this causing a pull on guix system commands?
      ;; (guix (guix-for-channels %channels))
      (substitute-urls %default-substitute-urls)))))

(define %swap-devices
  (list (swap-space
         (target "/dev/mapper/bombaclaat-swap")
         (dependencies %mapped-devices))))

(define %users
  (cons* (user-account
          (inherit %roman)
          (supplementary-groups
           (append '("adbusers" "cgroup" "gascity" "plugdev")
                   (user-account-supplementary-groups %roman))))
         %gascity-user
         %base-user-accounts))

(define %groups
  (cons %gascity-group
        (operating-system-groups desktop-operating-system)))

(define-public m1-operating-system
  (operating-system
    (inherit desktop-operating-system)
    (host-name "m1")
    (bootloader %bootloader)
    (kernel asahi-linux)
    (firmware (cons* wireless-regdb %base-firmware))
    (initrd-modules asahi-initrd-modules)
    (users %users)
    (groups %groups)
    (mapped-devices %mapped-devices)
    (file-systems %file-systems)
    (packages %packages)
    (services %services)
    (swap-devices %swap-devices)))

m1-operating-system
