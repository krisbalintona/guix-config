;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines mute config)
  #:use-module (krisb features)
  #:use-module (krisb config machines mute home)
  #:export (mute-config))

(define mute-config
  (krisb-config
   (starting-home-environment base-home-environment)))
