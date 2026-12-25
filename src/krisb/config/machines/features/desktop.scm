;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines features desktop)
  #:use-module (guix gexp)
  #:use-module (gnu services)
  #:use-module (gnu home services)
  #:use-module (gnu home services desktop) ; 'home-wayland-service-type'
  #:use-module (gnu home services niri)    ; 'home-niri-service-type'

  #:use-module (krisb config common)
  #:use-module (krisb home services netbird)

  #:use-module (krisb features)
  #:use-module (krisb config machines features audio)
  #:export (feature-niri
            feature-netbird
            feature-syncthing))


;;
;;; Niri
;;

(define (feature-niri)
  (krisb-feature
   (name 'niri)
   (home-services-getter
    (lambda _
      (list (service home-niri-service-type)
            (simple-service 'niri-config-files
                home-xdg-configuration-files-service-type
              `(("niri/config.kdl"
                 ,(local-file (config-files-path "niri/config.kdl")))))
            ;; The 'home-wayland-service-type' provides the
            ;; 'wayland-display' Shepherd service, whose value is used
            ;; by other services to determine the value of the
            ;; WAYLAND_DISPLAY env var.  Nothing I have currently
            ;; instantiates it, so I instantiate it myself.  If in the
            ;; future I use a service-type that does instantiate it, I
            ;; can delete this one.
            (service home-wayland-service-type))))))


;;
;;; Netbird
;;

(define (feature-netbird)
  (krisb-feature
   (name 'netbird)
   (home-services-getter
    (lambda _
      (list (service home-netbird-ui-service-type
              (home-netbird-ui-configuration
               (respawn? #f))))))))
