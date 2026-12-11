;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines Maur features audio)
  #:use-module (guix gexp)
  #:use-module (gnu services)

  #:use-module (krisb features)
  #:use-module (krisb home services audio)
  #:export (feature-easyeffects))

(define (feature-easyeffects)
  (krisb-feature
   (name 'easyeffects)
   (home-services-getter
    (lambda _
      (list (service home-easyeffects-service-type
              (home-easyeffects-configuration
               (respawn? #f))))))))
