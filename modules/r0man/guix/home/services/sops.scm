(define-module (r0man guix home services sops)
  #:use-module (guix gexp)
  #:use-module (r0man guix secrets)
  #:use-module (sops home services sops)
  #:use-module (sops secrets)
  #:export (home-sops-default-configuration
            home-sops-gmail-password
            home-sops-gmail-password-command
            home-sops-secret-command))

;;; Commentary:
;;;
;;; Home secrets provisioned by SOPS.  They are decrypted with the age
;;; key in ~/.config/sops/age/keys.txt by the home-sops-secrets Shepherd
;;; service and placed under /run/user/$UID/secrets.
;;;
;;; Code:

(define (home-sops-secret-command secret)
  "Return a program, as a file-like object, that prints the decrypted
value of the home SECRET followed by a newline.  It is meant for
settings that take a password command, like PassCmd of mbsync or
passwordeval of msmtp.  The program depends on no ambient environment,
so it also works in mcron jobs."
  (let ((file-name (sops-secret->file-name secret)))
    (program-file
     (string-append "sops-secret-"
                    (string-map (lambda (char)
                                  (if (char=? char #\/) #\- char))
                                file-name))
     #~(begin
         (use-modules (ice-9 textual-ports))
         (let ((file (string-append "/run/user/"
                                    (number->string (getuid))
                                    "/secrets/" #$file-name)))
           (display (call-with-input-file file get-string-all))
           (newline))))))

(define home-sops-gmail-password
  (sops-secret
   (key '("gmail" "burningswell"))
   (file roman-secrets-file)
   (permissions #o400)))

(define home-sops-gmail-password-command
  (home-sops-secret-command home-sops-gmail-password))

(define home-sops-default-configuration
  (home-sops-service-configuration
   (secrets (list home-sops-gmail-password))))
