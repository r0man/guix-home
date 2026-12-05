;;; (r0man guix system m1-gascity-vm)
;;;
;;; A VM-bootable variant of the m1 operating-system with the Gas City
;;; supervisor of the "gascity" account (phase B), to try the account,
;;; the signing setup and the cities in a QEMU VM before reconfiguring
;;; the real system.  It boots like m1-runner-vm, without SDDM, and
;;; drops the GitHub Actions runners so the VM registers none.
;;;
;;; The gascity service comes from the gascity-service branch of the
;;; r0man channel, so put its checkout on the load path:
;;;
;;; Expose an age key that is a recipient of
;;; modules/r0man/guix/secrets/m1.yaml (see .sops.yaml) as root's, so
;;; the secrets decrypt at boot and the supervisor starts by itself:
;;;
;;;   $(guix system vm -L ~/workspace/guix-channel/modules -L modules \
;;;       --expose=$HOME/.config/sops/age=/root/.config/sops/age \
;;;       modules/r0man/guix/system/m1-gascity-vm.scm) \
;;;     -M virt -cpu host -m 8G -smp 4 \
;;;     -nic user,model=virtio-net-pci,hostfwd=tcp::10022-:22
;;;
;;; The cities are created fresh, without the agents/mayor prompts that
;;; `gc init' scaffolded in the real ones.
;;;
;;; From the host, log in as the account or as root with
;;;
;;;   ssh -p 10022 gascity@localhost
;;;   ssh -p 10022 root@localhost

(define-module (r0man guix system m1-gascity-vm)
  #:use-module (gnu services)
  #:use-module (gnu services ssh)
  #:use-module (guix gexp)
  #:use-module (gnu system)
  #:use-module (r0man guix services github-actions)
  #:use-module (r0man guix system m1-runner-vm)
  #:use-module (r0man guix system services gascity)
  #:use-module (srfi srfi-1))

(define-public m1-gascity-vm-operating-system
  (operating-system
    (inherit m1-runner-vm-operating-system)
    (host-name "m1-gascity-vm")
    (services
     (append (list (simple-service
                    'root-ssh-key openssh-service-type
                    `(("root" ,(local-file
                                "../home/files/ssh/roman@burningswell.com.pub"
                                "roman-ssh.pub")))))
             %gascity-services
             (remove (lambda (service)
                       (memq (service-kind service)
                             (list github-actions-runner-service-type
                                   github-actions-runner-token-mint-service-type)))
                     (operating-system-user-services
                      m1-runner-vm-operating-system))))))

m1-gascity-vm-operating-system
