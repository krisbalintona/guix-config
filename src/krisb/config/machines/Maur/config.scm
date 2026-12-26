;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines Maur config)
  #:use-module (krisb features)
  #:use-module (krisb config machines Maur home)
  #:use-module (krisb config machines Maur system)

  #:use-module (krisb config machines features substitute-servers)
  #:use-module (krisb config machines features cli)
  #:use-module (krisb config machines features vcs)
  #:use-module (krisb config machines features shell)
  #:use-module (krisb config machines features audio)
  #:use-module (krisb config machines features desktop)
  #:use-module (krisb config machines Maur features auth)
  #:use-module (krisb config machines Maur features memory)
  #:use-module (krisb config machines Maur features syncthing)
  #:export (Maur-config))

(define Maur-config
  (krisb-config
   (starting-home-environment base-home-environment)
   (starting-operating-system base-operating-system)
   (features
    (list (feature-pipewire)
          (feature-noctalia)
          (feature-niri)
          (feature-netbird)

          (feature-jujutsu)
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

          (feature-foot-server)
          (feature-syncthing)
          (feature-openssh)
          (feature-easyeffects)
          (feature-protocol-micro)
          (feature-earlyoom)
          (feature-substitute-servers)))))
