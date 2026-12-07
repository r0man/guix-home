(define-module (r0man guix gascity)
  #:use-module (gnu packages gnupg)
  #:use-module (guix gexp)
  #:use-module (r0man guix secrets)
  #:use-module (r0man guix services github-token)
  #:use-module (sops secrets)
  #:use-module (sops services sops)
  #:export (%gascity-user-name
            %gascity-home-directory
            %gascity-git-name
            %gascity-git-email
            %gascity-signing-key
            %gascity-signing-subkey-secret
            %gascity-github-token-secret
            %gascity-github-token-file
            %gascity-git-config))

;;; Commentary:
;;;
;;; The identity of the "gascity" account on m1, shared by its system
;;; service (r0man guix system services gascity) and its Home
;;; environment (r0man guix home environments gascity).
;;;
;;; Commits made by the account are authored as Roman and signed with a
;;; signing subkey of Roman's key.  Only that subkey's secret part (no
;;; passphrase) is in the account's keyring, imported from SOPS; git
;;; names the primary key and gpg picks the subkey that has a secret.
;;; Pushes authenticate with a fine-grained PAT, also from SOPS.
;;;
;;; Code:

(define %gascity-user-name "gascity")

(define %gascity-home-directory "/home/gascity")

(define %gascity-git-name "Roman Scherer")

(define %gascity-git-email "roman@burningswell.com")

(define %gascity-signing-key
  ;; The primary key.  The account only holds the secret of its signing
  ;; subkey, which gpg selects.
  "D226A339D8DF44815DDE0CA03DDA52527D2AC199")

(define %gascity-signing-subkey-secret
  ;; The armored secret signing subkey, without a passphrase.
  (sops-secret
   (key '("gascity" "signing-subkey"))
   (file m1-secrets-file)
   (user %gascity-user-name)
   (group %gascity-user-name)
   (permissions #o400)))

(define %gascity-github-token-secret
  ;; A fine-grained PAT of r0man, limited to the rig repositories, with
  ;; Contents and Pull requests read/write.
  (sops-secret
   (key '("gascity" "github-token"))
   (file m1-secrets-file)
   (user %gascity-user-name)
   (group %gascity-user-name)
   (permissions #o400)))

(define %gascity-github-token-file
  (sops-secret->secret-file %gascity-github-token-secret))

(define %gascity-git-config
  ;; The global git configuration of the account, GIT_CONFIG_GLOBAL of
  ;; the supervisor and of login shells.
  (mixed-text-file
   "gascity-git-config"
   "[include]\n"
   "\tpath = " (github-git-config #:name %gascity-git-name
                                  #:email %gascity-git-email
                                  #:token-file %gascity-github-token-file)
   "\n"
   "[user]\n"
   "\tsigningkey = " %gascity-signing-key "\n"
   "[commit]\n"
   "\tgpgsign = true\n"
   "[tag]\n"
   "\tgpgsign = true\n"
   "[gpg]\n"
   "\tprogram = " (file-append gnupg "/bin/gpg") "\n"
   ;; gc's bd lifecycle script sets this with `git config --global' when
   ;; it is unset, which fails on this read-only file.  The supervisor's
   ;; wrapper declares it too; this covers login shells.
   "[beads]\n"
   "\trole = maintainer\n"))
