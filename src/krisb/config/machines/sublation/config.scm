;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines sublation config)
  #:use-module (krisb features)
  #:use-module (krisb config machines sublation home)
  #:use-module (krisb config machines sublation system)

  #:use-module (krisb config machines features substitute-servers)
  #:use-module (krisb config machines features cli)
  #:use-module (krisb config machines features vcs)
  #:use-module (krisb config machines features shell)
  #:use-module (krisb config machines sublation features auth)
  #:use-module (krisb config machines sublation features dawarich)
  #:export (sublation-config))

(define sublation-config
  (krisb-config
   (starting-home-environment base-home-environment)
   (starting-operating-system base-operating-system)
   (features
    (list (feature-jujutsu)
          (feature-git)
          (feature-bat)
          (feature-atuin)
          (feature-zellij)
          (feature-direnv)
          (feature-system-monitoring)
          (feature-file-archivers)
          (feature-software-development)
          (feature-zoxide)
          (feature-fish-shell)
          (feature-bash-shell)
          (feature-cli-essentials)
          (feature-base-environment)

          (feature-vaultwarden)
          (feature-dawarich)
          (feature-substitute-servers)))))
