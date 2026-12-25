;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines features audio)
  #:use-module (guix gexp)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu home services sound) ; 'home-pipewire-service-type'

  #:use-module (krisb features)
  #:use-module (krisb home services audio)
  #:export (feature-pipewire
            feature-easyeffects
            feature-protocol-micro))


;;
;;; Pipewire
;;

(define (feature-pipewire)
  (krisb-feature
   (name 'pipewire)
   (home-services-getter
    (lambda _
      (list (service home-pipewire-service-type))))))


;;
;;; EasyEffects
;;

(define (feature-easyeffects)
  (krisb-feature
   (name 'easyeffects)
   (home-services-getter
    (lambda _
      (list (service home-easyeffects-service-type
              (home-easyeffects-configuration
               (respawn? #f))))))))


;;
;;; CrinEar Protocol Micro
;;
;; Udev rule that gives the current logged-in user access to Walkplay
;; USB DAC dongles with vendor 0x3302 (such as the Protocol Micro)
;; through hidraw, so apps can talk to them without root, which is
;; necessary to modify its e.g. EQ.

;; Udev rule modified from
;; https://github.com/devilAPI/walkplay-eqloader/blob/flutter-rewrite/linux/99-walkplay-hid.rules.
;; The number prefix was changed from "99-" to "70-" because
;; "73-seat-late.rules" grants the logged-in user access to devices
;; tagged "uaccess," so the tag must be added in a file with a
;; numbered prefix before it.  Anything after 73 would fail to grant
;; access.
(define %walkplay-3302-udev-rule
  (udev-rule
   "70-walkplay-vendor-3302-hid.rules"
   (string-append
    "KERNEL==\"hidraw*\", "
    "ATTRS{idVendor}==\"3302\", "
    "MODE=\"0660\", "
    "TAG+=\"uaccess\"")))

(define (feature-protocol-micro)
  (krisb-feature
   (name 'protocol-micro)
   (system-services-getter
    (lambda _
      (list (udev-rules-service 'protocol-micro %walkplay-3302-udev-rule))))))
