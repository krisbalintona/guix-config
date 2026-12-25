;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines Maur features auth)
  #:use-module (guix gexp)
  #:use-module (gnu services)
  #:use-module (gnu home services)
  #:use-module (gnu home services ssh)
  #:use-module (krisb features)
  #:export (feature-openssh))


;;
;;; OpenSSH
;;

(define (feature-openssh)
  (krisb-feature
   (name 'openssh)
   (home-services-getter
    (lambda _
      (list (service home-openssh-service-type
              (home-openssh-configuration
                (add-keys-to-agent "yes")
                (hosts
                 (list
                  (openssh-host (name "sublation")
                                (host-name "sublation.netbird.selfhosted")
                                (user "krisbalintona")
                                (identity-file "~/.ssh/private-machines")
                                (forward-agent? #t))
                  (openssh-host
                    (name "codeberg.org")
                    (user "git")
                    (identity-file "~/.ssh/git-forges")))))))))))
