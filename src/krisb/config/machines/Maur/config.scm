;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines Maur config)
  #:use-module (krisb features)
  #:use-module (krisb config machines Maur home)
  #:use-module (krisb config machines Maur system)

  #:use-module (krisb config machines Maur features auth)
  #:use-module (krisb config machines Maur features memory)
  #:use-module (krisb config machines Maur features audio)
  #:use-module (krisb config machines features substitute-servers)
  #:export (Maur-config))

(define Maur-config
  (krisb-config
   (starting-home-environment base-home-environment)
   (starting-operating-system base-operating-system)
   (features
    (list (feature-openssh)
          (feature-easyeffects)
          (feature-protocol-micro)
          (feature-earlyoom)
          (feature-substitute-servers)))))
