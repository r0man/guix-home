(define-module (r0man guix system services gascity)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu packages version-control)
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (gnu services ssh)
  #:use-module (gnu system accounts)
  #:use-module (guix gexp)
  #:use-module (r0man guix gascity)
  #:use-module (r0man guix packages pi)
  #:use-module (r0man guix services gascity)
  #:use-module (r0man guix services github-token)
  #:use-module (sops services sops)
  #:export (%gascity-group
            %gascity-user
            %gascity-account-services
            %gascity-services))

;;; Commentary:
;;;
;;; The Gas City cities of m1, run by the system supervisor of the
;;; r0man channel as the "gascity" account, with /home/gascity as its
;;; home and state directory.
;;;
;;; %gascity-account-services sets up the account: Roman's SSH key, the
;;; SOPS secrets and the import of the signing subkey into the account's
;;; keyring.  %gascity-services is the supervisor with the cities.  They
;;; are separate so the account can be set up, and the existing cities
;;; moved into it, before the supervisor first runs `gc init' there.
;;;
;;; Code:

(define %gascity-group
  (user-group
   (name %gascity-user-name)
   (system? #t)))

(define %gascity-user
  (user-account
   (name %gascity-user-name)
   (group %gascity-user-name)
   (system? #t)
   (comment "Gas City")
   (home-directory %gascity-home-directory)
   ;; Not nologin: agents run in tmux, which uses the login shell, and
   ;; Roman logs in over SSH.
   (shell (file-append bash "/bin/bash"))))

;;;
;;; Account services.
;;;

(define %gascity-ssh-keys
  (simple-service 'gascity-ssh-keys openssh-service-type
                  `((,%gascity-user-name
                     ,(local-file "../../home/files/ssh/roman@burningswell.com.pub"
                                 "roman-ssh.pub")))))

(define %gascity-sops-secrets
  (simple-service 'gascity-sops-secrets sops-secrets-service-type
                  (list %gascity-signing-subkey-secret
                        %gascity-github-token-secret)))

(define %gascity-ownertrust
  (plain-file "gascity-ownertrust"
              (string-append %gascity-signing-key ":6:\n")))

(define %gascity-gpg-import-program
  ;; Import the signing subkey into the account's keyring.  gpg --import
  ;; is idempotent, so this runs on every boot.
  (program-file
   "gascity-gpg-import"
   (with-imported-modules '((guix build utils))
     #~(begin
         (use-modules (guix build utils))
         (let ((gpg #$(file-append gnupg "/bin/gpg"))
               (gpgconf #$(file-append gnupg "/bin/gpgconf"))
               (home (string-append #$%gascity-home-directory "/.gnupg"))
               (secret #$(sops-secret->secret-file
                          %gascity-signing-subkey-secret)))
           (mkdir-p home)
           (chmod home #o700)
           (setenv "GNUPGHOME" home)
           (invoke gpg "--batch" "--quiet" "--import" secret)
           (invoke gpg "--batch" "--quiet"
                   "--import-ownertrust" #$%gascity-ownertrust)
           ;; Don't leave an agent behind with this one-shot's environment;
           ;; git starts its own on the first signature.
           (invoke gpgconf "--kill" "gpg-agent"))))))

(define %gascity-gpg-import
  (simple-service
   'gascity-gpg-import shepherd-root-service-type
   (list (shepherd-service
          (documentation
           "Import the commit signing subkey of the gascity account.")
          (provision '(gascity-gpg-import))
          (requirement '(user-processes sops-secrets))
          (one-shot? #t)
          (start #~(lambda _
                     (zero? (spawn-command
                             (list #$%gascity-gpg-import-program)
                             #:user #$%gascity-user-name
                             #:group #$%gascity-user-name
                             #:environment-variables
                             (list (string-append
                                    "HOME=" #$%gascity-home-directory))))))
          (stop #~(const #f))))))

(define %gascity-account-services
  (list %gascity-ssh-keys
        %gascity-sops-secrets
        %gascity-gpg-import))

;;;
;;; Cities.
;;;

(define (gascity-rig-path name)
  (string-append %gascity-home-directory "/rigs/" name))

(define (gascity-city-path name)
  (string-append %gascity-home-directory "/" name))

(define (gascity-import source version)
  (gascity-import-configuration
   (source source)
   (version version)))

(define %bd-import
  (gascity-import
   "https://github.com/gastownhall/gascity/tree/main/examples/bd"
   "sha:2e643dc2eb5ff84d9853ecaa6961a87a8e4043ae"))

(define %core-import
  (gascity-import
   "https://github.com/gastownhall/gascity/tree/main/internal/bootstrap/packs/core"
   "sha:2e643dc2eb5ff84d9853ecaa6961a87a8e4043ae"))

(define %gascity-pack-import
  (gascity-import
   "https://github.com/gastownhall/gascity-packs/tree/main/gascity"
   "sha:2e7ec4c5598173ff00c20a2048ef28d4202bd38a"))

(define %gstack-import
  (gascity-import
   "https://github.com/gastownhall/gascity-packs/tree/main/gstack"
   "^0.1"))

(define (roles-import version)
  ;; The shared Gas City role agents (gc.run-operator, gc.publisher,
  ;; gc.implementation-worker, ...) that the gstack formulas route to.
  (gascity-import
   "https://github.com/gastownhall/gascity-packs/tree/main/gascity/roles"
   version))

(define %roles-import
  (roles-import "sha:2e7ec4c5598173ff00c20a2048ef28d4202bd38a"))

(define %mayor-session
  (gascity-named-session-configuration
   (template "mayor")
   (mode "always")))

(define* (city-pack name #:key (imports '()))
  (gascity-pack-configuration
   (name name)
   (version "")
   (schema 2)
   (imports imports)
   (named-sessions (list %mayor-session))))

(define* (pi-providers #:key ready-delay-ms)
  (list (cons "pi"
              (if ready-delay-ms
                  (gascity-provider-configuration
                   (base "builtin:pi")
                   (ready-delay-ms ready-delay-ms))
                  (gascity-provider-configuration
                   (base "builtin:pi"))))))

(define (rig-defaults roles)
  ;; Rigs added later inherit the role agents, bound as "gc".
  (gascity-pack-defaults-configuration
   (rig (gascity-pack-rig-defaults-configuration
         (imports `(("gc" . ,roles)))))))

(define %bright-lights
  (gascity-city-configuration
   (name "bright-lights")
   (directory (gascity-city-path "bright-lights"))
   ;; Keep the imported packs installed in step with the declaration.
   (install-packs? #t)
   (pack (city-pack "bright-lights"
                    #:imports `(("bd" . ,%bd-import)
                                ("core" . ,%core-import)
                                ("gc" . ,%gascity-pack-import))))
   (workspace (gascity-workspace-configuration
               (name "bright-lights")
               (provider "pi")
               (install-agent-hooks '("pi"))))
   (providers (pi-providers))
   (defaults (rig-defaults %roles-import))
   (rigs (list (gascity-rig-configuration
                (name "hello-world")
                (path (gascity-rig-path "hello-world"))
                (default-branch "master")
                (imports `(("gc" . ,%roles-import))))))))

(define %guix-city-roles-import
  (roles-import "sha:3b3b89f2011e06d84459aa7bea1552382f13930a"))

(define %guix-city
  (gascity-city-configuration
   (name "guix-city")
   (directory (gascity-city-path "guix-city"))
   ;; Keep the imported packs installed in step with the declaration.
   (install-packs? #t)
   (pack (city-pack "guix-city"
                    #:imports `(("bd" . ,%bd-import)
                                ("core" . ,%core-import)
                                ("gstack" . ,%gstack-import))))
   (workspace (gascity-workspace-configuration
               (name "guix-city")
               (provider "pi")))
   (providers (pi-providers #:ready-delay-ms 0))
   (defaults (rig-defaults %guix-city-roles-import))
   (rigs (list (gascity-rig-configuration
                ;; Bound as "gc" so imported agents are named
                ;; guix-actions/gc.<agent> and the gstack formulas'
                ;; gc.run-operator / gc.publisher routes resolve.
                (name "guix-actions")
                (path (gascity-rig-path "guix-actions"))
                (default-branch "main")
                (imports `(("gc" . ,%guix-city-roles-import))))))))

(define* (emacs-city-rig name #:key (formula-vars '()))
  ;; gc has no [defaults.rig.formula_vars], so the publish default (push
  ;; and open PRs) is repeated per rig.
  (gascity-rig-configuration
   (name name)
   (path (gascity-rig-path name))
   (default-branch "main")
   (max-active-sessions 8)
   (imports `(("gc" . ,%roles-import)))
   (formula-vars (append '(("push" . "true")
                           ("open_pr" . "true"))
                         formula-vars))))

(define %emacs-city
  (gascity-city-configuration
   (name "emacs-city")
   (directory (gascity-city-path "emacs-city"))
   ;; Keep the imported packs installed in step with the declaration.
   (install-packs? #t)
   (pack (city-pack "emacs-city"
                    #:imports `(("bd" . ,%bd-import)
                                ("core" . ,%core-import)
                                ("gc" . ,%gascity-pack-import))))
   (workspace (gascity-workspace-configuration
               (name "emacs-city")
               (provider "pi")
               (install-agent-hooks '("pi"))))
   ;; Mitigates silent session drops: gc's cold-start rollback stops live
   ;; pi sessions when the 60s default expires before creation_complete
   ;; is observed under load (ec-w5u8h, ec-k4d10).
   (session (gascity-session-configuration
             (startup-timeout "180s")))
   (daemon (gascity-daemon-configuration
            (nudge-dispatcher "supervisor")))
   (providers (pi-providers))
   (defaults (rig-defaults %roles-import))
   (rigs (list (emacs-city-rig "beads.el")
               (emacs-city-rig "gascity.el"
                               #:formula-vars
                               '(("interaction_mode" . "autonomous")))))))

;;;
;;; Supervisor.
;;;

(define %gascity-services
  (list
   (service gascity-service-type
            (gascity-service-config
             (user %gascity-user-name)
             (group %gascity-user-name)
             (create-account? #f)
             (state-directory %gascity-home-directory)
             (dolt (gascity-supervisor-dolt-configuration
                    (user-name %gascity-git-name)
                    (user-email %gascity-git-email)))
             (git-config %gascity-git-config)
             (packages (list (github-token-gh %gascity-github-token-file
                                              github-cli)
                             gnupg
                             pi-coding-agent))
             (shepherd-requirement '(sops-secrets gascity-gpg-import))
             (cities (list %bright-lights
                           %guix-city
                           %emacs-city))))))
