(define-module (r0man guix home services sops)
  #:use-module (r0man guix secrets)
  #:use-module (sops home services sops)
  #:use-module (sops secrets)
  #:export (home-sops-default-configuration
            home-sops-test-secret))

;;; Commentary:
;;;
;;; Home secrets provisioned by SOPS.  They are decrypted with the age
;;; key in ~/.config/sops/age/keys.txt by the home-sops-secrets Shepherd
;;; service and placed under /run/user/$UID/secrets.
;;;
;;; Code:

(define home-sops-test-secret
  (sops-secret
   (key '("test" "hello"))
   (file roman-secrets-file)
   (permissions #o400)))

(define home-sops-default-configuration
  (home-sops-service-configuration
   (secrets (list home-sops-test-secret))))
