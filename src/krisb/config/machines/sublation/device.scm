;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines sublation device)
  #:use-module (gnu services syncthing)
  #:use-module (krisb config common)
  #:export (%sops-age-key-file
            %syncthing-device))


;;
;;; SOPS
;;

(define %sops-age-key-file "/home/krisbalintona/.config/sops/age/keys.txt")


;;
;;; Syncthing device
;;

(define-public %syncthing-device
  (syncthing-device
    (id "IEIGZYX-QJGTCMC-LTWQ6S4-2RB77GM-WOXUBMM-J26I7LO-KIROD5R-XP7LXAT")
    (name "Sublation (laptop server, Guix)")))
