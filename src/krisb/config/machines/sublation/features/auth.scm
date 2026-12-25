;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines sublation features auth)
  #:use-module (guix gexp)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu services)
  #:use-module (gnu services containers)
  #:use-module (gnu home services)
  #:use-module (gnu home services gnupg)
  #:use-module (gnu home services containers)
  #:use-module (sops secrets)
  #:use-module (sops services sops)
  #:use-module (sops home services sops)

  #:use-module (krisb config common)
  #:use-module (krisb features)
  #:export (feature-gnupg
            feature-vaultwarden))


;;
;;; GnuPG
;;

;; FIXME 2026-12-25: Convert to `krisb-feature' abstraction
(define (feature-gnupg)
  (list (simple-service 'gnupg-package
            home-profile-service-type
          (list gnupg))
        (service home-gpg-agent-service-type)))


;;
;;; Vaultwarden
;;

(define sops-secret-vaultwarden-dotenv
  (sops-secret
    (key '("vaultwarden"))
    (file (local-file sops-sublation-secrets-path))
    (permissions #o400)
    (output-type "dotenv")))

(define vaultwarden-sops-secret
  (simple-service 'home-sops-secrets-vaultwarden
      home-sops-secrets-service-type
    (list sops-secret-vaultwarden-dotenv)))

(define vaultwarden-container
  (simple-service 'home-oci-vaultwarden
      home-oci-service-type
    (let ((env-file (sops-secret->secret-file
                     sops-secret-vaultwarden-dotenv
                     #:directory (string-append "/run/user/" (number->string (getuid)) "/secrets"))))
      (oci-extension
       (networks
        (list
         (oci-network-configuration
          (name "vaultwarden-network"))))
       (containers
        (list
         (oci-container-configuration
           (provision "vaultwarden")
           (image "vaultwarden/server:latest")
           (requirement '(home-sops-secret-vaultwarden))
           (network "vaultwarden-network")
           (environment
            `("DOMAIN=https://vault.home.kristofferbalintona.me"
              ,(cons "ADMIN_TOKEN"
                     "$argon2id$v=19$m=19456,t=2,p=1$gbzi7DRoZ+SnGVSkAuZ482w7fkXTHrdRcHUJMG24CfI$vs2Xu3ikIopqOJYf319nGEtyz08NBuXE4I9gWVRjUew")
              ;; TODO 2025-12-25: Add logrotate configuration?
              ;; Logging
              "LOG_FILE=/var/log/vaultwarden/vaultwarden.log"
              "LOG_LEVEL=debug"
              "EXTENDED_LOGGING=true"
              ;; Push notification support.  Also requires (i) the
              ;; "firebaseinstallations.googleapis.com" domain not to
              ;; be blocked and (ii) be able to make outbound HTTPS
              ;; connections (e.g., requires an "external" container
              ;; network).  See
              ;; https://github.com/dani-garcia/vaultwarden/wiki/Enabling-Mobile-Client-push-notification
              ;;
              ;; The PUSH_INSTALLATION_ID and PUSH_INSTALLATION_KEY
              ;; are set in the --env-file.
              "PUSH_ENABLED=true"
              ;; Other settings relevant for security.  See also
              ;; https://github.com/dani-garcia/vaultwarden/wiki/Hardening-Guide
              "SHOW_PASSWORD_HINT=false"
              "SIGNUPS_ALLOWED=false"

              ;; SSO/OIDC
              "SSO_ENABLED=true"
              "SSO_SIGNUPS_MATCH_EMAIL=true"
              "SSO_ALLOW_UNKNOWN_EMAIL_VERIFICATION=true" ; Only keep this on true if I am willing to accept the risks: https://github.com/dani-garcia/vaultwarden/wiki/Enabling-SSO-support-using-OpenId-Connect#on-sso_allow_unknown_email_verification
              "SSO_PKCE=true" ; Only set this to true if PKCE is enabled in Pocket ID (recommended)
              "SSO_SCOPES=email profile groups offline_access"
              "SSO_AUTHORITY=https://pocket-id.kristofferbalintona.me"))
           (extra-arguments
            (list "--env-file" env-file ; Contains secrets
                  ;; For reaching the Pocket ID container's endpoint
                  ;; published on the host
                  "--add-host" "pocket-id.kristofferbalintona.me:host-gateway"))
           (ports '("127.0.0.1:7000:80"))
           (volumes
            '(("/home/krisbalintona/services/vaultwarden/data" . "/data")
              ("/home/krisbalintona/services/vaultwarden/log" . "/var/log/vaultwarden")))
           (auto-start? #t)
           (respawn? #f))))))))

(define (feature-vaultwarden)
  (krisb-feature
   (name 'vaultwarden)
   (home-services-getter
    (lambda _
      (list vaultwarden-sops-secret
            vaultwarden-container)))))
