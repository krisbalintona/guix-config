;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines sublation features dawarich)
  #:use-module (guix gexp)
  #:use-module (gnu services)
  #:use-module (gnu services containers)
  #:use-module (gnu home services containers)
  #:use-module (sops secrets)
  #:use-module (sops services sops)
  #:use-module (sops home services sops)

  #:use-module (krisb config common)
  #:use-module (krisb features)
  #:export (feature-dawarich))

(define sops-secret-dawarich-dotenv
  (sops-secret
    (key '("dawarich"))
    (file (local-file sops-sublation-secrets-path))
    (permissions #o400)
    (output-type "dotenv")))

(define dawarich-sops-secret
  (simple-service 'home-sops-secrets-dawarich
      home-sops-secrets-service-type
    (list sops-secret-dawarich-dotenv)))

;; 2026-12-24: Conversion of the official docker-compose.yml example:
;; https://github.com/Freika/dawarich/blob/master/docker/docker-compose.yml
(define dawarich-containers
  (simple-service 'home-oci-dawarich
      home-oci-service-type
    ;; See
    ;; https://dawarich.app/docs/self-hosting/environment-variables/
    ;; for all env vars
    (let* ((dawarich-version "1.26.1")

           (dawarich-dir "/home/krisbalintona/services/dawarich")
           (db-data-volume (string-append dawarich-dir "/db-data"))
           (shared-dir (string-append dawarich-dir "/shared"))

           (db-username "postgres")
           (db-name "dawarich")
           (app-port "3500")
           (env-file (sops-secret->secret-file
                      sops-secret-dawarich-dotenv
                      #:directory (string-append "/run/user/" (number->string (getuid)) "/secrets"))))
      (oci-extension
       (networks
        (list (oci-network-configuration
               (name "dawarich-network"))))
       (containers
        (list

         ;; Redis
         (oci-container-configuration
           (provision "dawarich-redis")
           (image "docker.io/library/redis:8-alpine")
           (command '("redis-server"
                      "--save" "3600" "1"
                      "--appendonly" "no"))
           (network "dawarich-network")
           (volumes (list (cons shared-dir "/data")))
           (auto-start? #t)
           (respawn? #f))

         ;; PostgreSQL database
         (oci-container-configuration
           (provision "dawarich-postgres")
           (requirement '(home-sops-secret-dawarich))
           (image "docker.io/postgis/postgis:17-3.5-alpine")
           (network "dawarich-network")
           (environment
            (list "TZ=America/Chicago"
                  (cons "POSTGRES_USER" db-username)
                  (cons "POSTGRES_DB" db-name)))
           (extra-arguments
            (list "--env-file" env-file ; POSTGRES_PASSWORD
                  "--shm-size=1g"))
           (volumes (list (cons db-data-volume "/var/lib/postgresql/data")
                          (cons shared-dir "/var/shared")))
           (auto-start? #t)
           (respawn? #f))

         ;; Dawarich app
         (oci-container-configuration
           (provision "dawarich-app")
           (image (string-append "docker.io/freikin/dawarich:" dawarich-version))
           (requirement '(home-sops-secret-dawarich
                          dawarich-redis
                          dawarich-postgres))
           (entrypoint "web-entrypoint.sh")
           (command (list "bin/rails" "server" "-p" app-port "-b" "::"))
           (network "dawarich-network")
           (environment
            (list "TIME_ZONE=America/Chicago"
                  "PROMETHEUS_EXPORTER_ENABLED=false" ; TODO 2026-12-24: Set this up in the future
                  "RAILS_ENV=production"
                  "RAILS_LOG_TO_STDOUT=true"
                  "SELF_HOSTED=true"

                  "REDIS_URL=redis://dawarich-redis:6379"
                  "DATABASE_HOST=dawarich-postgres"
                  "DATABASE_PORT=5432"
                  (cons "DATABASE_USERNAME" db-username)
                  (cons "DATABASE_NAME" db-name)

                  (cons "APPLICATION_HOSTS"
                        (string-join '("localhost"
                                       "dawarich.home.kristofferbalintona.me")
                                     ","))
                  "APPLICATION_PROTOCOL=http"

                  "STORE_GEODATA=true"
                  "SIDEKIQ_EMBEDDED=true"
                  "WEB_CONCURRENCY=0"
                  "BACKGROUND_PROCESSING_CONCURRENCY=2"

                  ;; OIDC integration.  Sensitive env vars for OIDC
                  ;; are stored in the --env-file
                  (cons "OIDC_PROVIDER_NAME" "Pocket ID")
                  (cons "OIDC_ISSUER" "https://pocket-id.kristofferbalintona.me")
                  (cons "OIDC_REDIRECT_URI" "https://dawarich.home.kristofferbalintona.me/users/auth/openid_connect/callback")
                  (cons "ALLOW_EMAIL_PASSWORD_REGISTRATION" "false")
                  (cons "ALLOW_EMAIL_PASSWORD_LOGIN" "false")))
           (extra-arguments
            (list
             ;; For reaching the Pocket ID container's endpoint
             ;; published on the host
             "--add-host" "pocket-id.kristofferbalintona.me:host-gateway"

             "--env-file" env-file ; Contains DATABASE_PASSWORD and OIDC secrets
             "--stop-timeout=60"
             "--cpus=1.0"
             "--memory=4g"))
           (ports
            (list (string-append "127.0.0.1:" app-port ":" app-port)))
           (volumes
            (list (cons (string-append dawarich-dir "/public")
                        "/var/app/public")
                  (cons (string-append dawarich-dir "/watched")
                        "/var/app/tmp/imports/watched")
                  (cons (string-append dawarich-dir "/storage")
                        "/var/app/storage")
                  (cons db-data-volume "/dawarich_db_data")))
           (auto-start? #t)
           (respawn? #f))))))))

(define (feature-dawarich)
  (krisb-feature
   (name 'dawarich)
   (home-services-getter
    (lambda _
      (list dawarich-sops-secret
            dawarich-containers)))))
