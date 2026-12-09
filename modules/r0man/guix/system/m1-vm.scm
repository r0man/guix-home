;;; (r0man guix system m1-vm)
;;;
;;; A VM-bootable variant of the m1 operating-system: the same
;;; packages, services, home environment and desktop (SDDM, auto-login
;;; into Gliver), to try changes in a graphical QEMU VM before
;;; reconfiguring the real system.  Only what cannot work in a VM is
;;; replaced: the bootloader, mapped devices, swap and file systems
;;; become what 'guix system vm' boots, SDDM gets an explicit
;;; auto-login session (a fresh VM has no remembered last session),
;;; and the GitHub Actions runners register under the VM's own host
;;; name.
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
;;;     -display gtk,gl=on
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
     (modify-services (operating-system-user-services m1-operating-system)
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
