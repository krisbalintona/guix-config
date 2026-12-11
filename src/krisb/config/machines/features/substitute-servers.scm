;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines features substitute-servers)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (guix gexp)

  #:use-module (krisb features)
  #:export (feature-substitute-servers))

(define %signing-keys-dir
  ;; The cwd should be the repository root
  (string-append (getcwd) "/signing-keys"))

(define (signing-keys-path path)
  (string-append %signing-keys-dir "/" path))

(define (feature-substitute-servers)
  (krisb-feature
   (name 'substitute-servers)
   (system-services-getter
    (lambda _
      (list (simple-service 'substitutes-nonguix ; Nonguix
                guix-service-type
              (guix-extension
                (authorized-keys
                 (list (local-file (signing-keys-path "nonguix.pub"))))
                (substitute-urls
                 (list "https://substitutes.nonguix.org")))))))))
