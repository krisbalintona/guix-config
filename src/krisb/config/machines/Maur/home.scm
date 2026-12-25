;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines Maur home)
  #:use-module (guix gexp)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu home services sound)
  #:use-module (gnu home services shells)
  #:use-module (gnu home services syncthing) ; syncthing
  #:use-module (gnu packages linux)
  #:use-module (gnu packages window-management)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages ssh)         ; x11-ssh-askpass
  #:use-module (gnu packages vim)         ; neovim
  #:use-module (gnu packages freedesktop) ; xdg-utils
  #:use-module (gnu packages music)       ; playerctl
  #:use-module (gnu services)
  #:use-module (gnu system shadow)
  #:use-module (nongnu packages mozilla) ; Firefox
  #:use-module (krisb config machines features vcs)
  #:use-module (krisb config machines Maur features syncthing)
  #:export (base-home-environment))

(define base-home-environment
  (home-environment
    (packages (list x11-ssh-askpass
                    neovim
                    noctalia-shell
                    playerctl
                    wlr-randr
                    xdg-utils
                    firefox))
    (services
     (append (feature-syncthing)
             (list (service home-pipewire-service-type))
             %base-home-services))))
