;;; (r0man guix system m1-vm)
;;;
;;; A VM-bootable variant of the m1 operating-system: the same
;;; packages, services, home environment and desktop (SDDM, auto-login
;;; into Gliver), to try changes in a graphical QEMU VM before
;;; reconfiguring the real system.  Only what cannot work in a VM is
;;; replaced: the bootloader, mapped devices, swap and file systems
;;; become what 'guix system vm' boots, SDDM gets an explicit
;;; auto-login session (a fresh VM has no remembered last session),
;;; the GitHub Actions runners register under the VM's own host
;;; name, and wlroots draws the cursor in software: QEMU's GL display
;;; shows the virtio-gpu hardware cursor plane upside down.
;;;
;;; 'guix system vm' on aarch64 passes neither a machine type nor a
;;; display device to QEMU, so supply them when running the script.
;;; KVM is enabled by the script; virtio-gpu-gl with gl=on renders the
;;; guest's OpenGL on the host GPU through virgl (without it the guest
;;; falls back to slow software rendering):
;;;
;;;   $(guix system vm -L modules modules/r0man/guix/system/m1-vm.scm) \
;;;     -machine virt -cpu host -smp 4 -m 8G \
;;;     -device virtio-gpu-gl-pci \
;;;     -device virtio-keyboard-pci -device virtio-tablet-pci \
;;;     -display gtk,gl=on,grab-on-hover=on
;;;
;;; The tablet follows the host pointer without grabbing it, and
;;; grab-on-hover sends keys like s-1 to the guest instead of the host
;;; window manager while the pointer is over the window.  Avoid
;;; grabbing with Ctrl+Alt+G: the guest has no relative mouse, so the
;;; cursor stops moving.  Adding one (virtio-mouse-pci) made it worse:
;;; the cursor then did not move at all, grabbed or not.
;;;
;;; To try the runners, as root in the VM: put an age key that is a
;;; recipient of modules/r0man/guix/secrets/m1.yaml (see .sops.yaml)
;;; into /root/.config/sops/age/keys.txt (0600), then
;;;
;;;   herd restart sops-secrets
;;;   herd start github-actions-runner-token
;;;   herd start github-actions-runner-ci-1
;;;   herd start github-actions-runner-ci-2

(define-module (r0man guix system m1-vm)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader u-boot)
  #:use-module (gnu services)
  #:use-module (gnu services sddm)
  #:use-module (gnu system)
  #:use-module (gnu system file-systems)
  #:use-module (gnu system pam)
  #:use-module (r0man guix services github-actions)
  #:use-module (r0man guix system m1))

(define-public m1-vm-operating-system
  (operating-system
    (inherit m1-operating-system)
    (host-name "m1-vm")
    (bootloader (bootloader-configuration
                 (bootloader u-boot-bootloader)
                 (targets '("/dev/sdX"))))
    (initrd-modules (append '("virtio_net" "virtio_blk")
                            (operating-system-initrd-modules
                             m1-operating-system)))
    (mapped-devices '())
    (swap-devices '())
    (file-systems
     (cons* (file-system
              (device (file-system-label "Guix_image"))
              (mount-point "/")
              (needed-for-boot? #t)
              (type "ext4"))
            %base-file-systems))
    (services
     (modify-services
         (cons (simple-service 'software-cursor session-environment-service-type
                               '(("WLR_NO_HARDWARE_CURSORS" . "1")))
               (operating-system-user-services m1-operating-system))
       (sddm-service-type
        config =>
        (sddm-configuration
         (inherit config)
         (auto-login-session "gliver.desktop")))
       (github-actions-runner-service-type
        configs =>
        (map (lambda (config)
               (github-actions-runner-configuration
                (inherit config)
                (name #f)))
             configs))))))

m1-vm-operating-system
