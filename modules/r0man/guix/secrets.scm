(define-module (r0man guix secrets)
  #:use-module (guix gexp)
  #:export (roman-secrets-file))

;;; Commentary:
;;;
;;; SOPS encrypted secret files.  Each file is exported once, so all
;;; consumers reference the same file-like object.  The recipients of
;;; each file are listed in .sops.yaml at the top of the repository.
;;;
;;; Code:

(define roman-secrets-file
  (local-file "secrets/roman.yaml"))
