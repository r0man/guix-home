(define-module (r0man guix home environments gascity)
  #:use-module (gnu home services shells)
  #:use-module (gnu home services)
  #:use-module (gnu home)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu packages version-control)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (r0man guix gascity)
  #:use-module (r0man guix home bash)
  #:use-module (r0man guix home services pi)
  #:use-module (r0man guix home tmux)
  #:use-module (r0man guix packages task-management)
  #:export (gascity-home-environment))

;;; Commentary:
;;;
;;; Home environment of the "gascity" account on m1, which runs the Gas
;;; City supervisor (see r0man guix system services gascity).  It gives
;;; SSH logins a shell with gc and the agent CLIs, the pi skills and
;;; settings the agents use, and the same git identity, credentials and
;;; signing setup as the supervisor.
;;;
;;; Code:

(define services
  (append home-tmux-services
          (list (service home-bash-service-type
                         home-bash-default-configuration)
                (service home-pi-service-type)
                (simple-service 'gascity-environment-variables
                                home-environment-variables-service-type
                                `(("GIT_CONFIG_GLOBAL" . ,%gascity-git-config)
                                  ;; The supervisor's runtime directory, so
                                  ;; gc in a login shell reaches its socket.
                                  ("XDG_RUNTIME_DIR" . "$HOME/.gc")))
                (simple-service 'gascity-packages
                                home-profile-service-type
                                (append (list gascity git gnupg)
                                        home-bash-packages)))))

(define gascity-home-environment
  (home-environment
   (services services)))

gascity-home-environment
