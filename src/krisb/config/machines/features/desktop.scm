;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines features desktop)
  #:use-module (guix gexp)
  #:use-module (gnu packages window-management) ; 'noctalia-shell'
  #:use-module (gnu services)
  #:use-module (gnu home services)
  #:use-module (gnu home services desktop) ; 'home-wayland-service-type'
  #:use-module (gnu home services niri)    ; 'home-niri-service-type'

  #:use-module (krisb config common)
  #:use-module (krisb home services netbird)
  #:use-module (krisb home services foot)

  #:use-module (krisb features)
  #:use-module (krisb config machines features audio)
  #:export (feature-niri
            feature-noctalia
            feature-netbird
            feature-syncthing
            feature-foot-server))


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
;;; Noctalia shell
;;

(define (feature-noctalia)
  (krisb-feature
   (name 'noctalia)
   (home-services-getter
    (lambda _
      (list (simple-service 'noctalia-package
                home-profile-service-type
              (list noctalia-shell))
            ;; To understand the two-layered approach to configuration
            ;; Noctalia uses, read
            ;; https://docs.noctalia.dev/noctalia/configuration/.
            ;;
            ;; For how to export settings, see
            ;; https://docs.noctalia.dev/noctalia/configuration/?section=exporting-config#exporting-config.
            ;; For example, one can set settings in the GUI and export
            ;; them into a .toml file.
            (simple-service 'noctalia-config-files
                home-xdg-configuration-files-service-type
              `(("noctalia/config.toml"
                 ,(local-file (config-files-path "noctalia/config.toml"))))))))))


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


;;
;;; Foot server
;;

(define (feature-foot-server)
  (krisb-feature
   (name 'foot-server)
   (home-services-getter
    (lambda _
      (list (service home-foot-server-service-type
              (home-foot-server-configuration
               (respawn? #f)))
            (simple-service 'foot-config-files
                home-xdg-configuration-files-service-type
              `(("foot/foot.ini"
                 ,(local-file (config-files-path "foot/foot.ini"))))))))))
