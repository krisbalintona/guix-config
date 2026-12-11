;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

;; This module is based on the "features" abstraction of RDE:
;; https://git.sr.ht/~abcdw/rde.

(define-module (krisb features)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-35)
  #:use-module (guix records)
  #:use-module (guix ui)
  #:use-module (gnu system)
  #:use-module (gnu services)
  #:use-module (gnu services configuration)
  #:use-module (gnu home)
  #:export (krisb-feature
            krisb-feature-name
            krisb-feature-values
            krisb-feature-home-services-getter
            krisb-feature-system-services-getter

            krisb-config
            krisb-config?
            krisb-config-features
            krisb-config-values
            krisb-config-starting-home-environment
            krisb-config-home-services
            krisb-config-home-environment
            krisb-config-starting-operating-system
            krisb-config-system-services
            krisb-config-operating-system))


;;
;;; Feature ('krisb-feature')
;;

(define (alist? lst)
  (every pair? lst))

(define (services-getter? fn)
  (procedure? fn))

(define-configuration/no-serialization krisb-feature
  (name
   (symbol)
   "Name of feature.  Used to identify it in debug messages.")
  (values
   (alist '())
   "List of pairs available to share across services.")
  (home-services-getter
   (services-getter (const '()))
   "Function taking one argument (@code{values}) and returning a list
of services.  A service can either be @code{service?} or @code{#f}.
The resulting list will be appended to home environment.")
  (system-services-getter
   (services-getter (const '()))
   "Function taking one argument (@code{values}) and returning a list
of services.  A service can either be @code{service?} or @code{#f}.
The resulting list will be appended to operating system."))


;;
;;; Config ('krisb-config')
;;

(define (fold-values features)
  "Merge the values (alists) of each feature in FEATURES into a single
hash table, mapping symbols to their values.  Raises an error if any
symbol is declared by more than one feature."
  (fold (lambda (feature acc)
          (fold
           (lambda (x acc)
             (when (hash-get-handle acc (car x))
               (raise (condition
                       (&message
                        (message
                         (format #f "Duplicate entry came from ~a feature:\n~a\n
The previous value was:\n~a\n"
                                 (krisb-feature-name feature)
                                 x
                                 (hash-get-handle acc (car x))))))))
             (hash-set! acc (car x) (cdr x))
             acc)
           acc
           (krisb-feature-values feature))
          acc)
        (make-hash-table)
        features))

;; See more about 'define-record-type*' in the (guix records) module.
;; Fields may be marked as "thunked" and "delayed", as well as specify
;; a "sanitizer" and "default".  "Thunked" and "delayed" also bind
;; 'this-krisb-config', the record itself with the fields declared
;; before that one.
(define-record-type* <krisb-config> krisb-config make-krisb-config
  krisb-config?
  this-krisb-config

  (features krisb-config-features
            (default '()))
  (values krisb-config-values
          (thunked)
          (default
            (fold-values
             (krisb-config-features this-krisb-config))))

  ;; Home
  (starting-home-environment krisb-config-starting-home-environment
                             (default #f)) ; 'home-environment' record we're adding to
  (home-services krisb-config-home-services
                 (thunked)
                 (default
                   (fold-home-services this-krisb-config)))
  (home-environment krisb-config-home-environment
                    (thunked)
                    (default
                      (let ((start (krisb-config-starting-home-environment this-krisb-config)))
                        (unless start
                          (error "krisb-config: 'starting-home-environment' must be supplied"))
                        (home-environment
                          (inherit start)
                          (services
                           (append (home-environment-user-services start)
                                   (krisb-config-home-services this-krisb-config)))))))

  ;; System
  (starting-operating-system krisb-config-starting-operating-system
                             (default #f)) ; 'operating-system' record we're adding to
  (system-services krisb-config-system-services
                   (thunked)
                   (default
                     (fold-system-services this-krisb-config)))
  (operating-system krisb-config-operating-system
                    (thunked)
                    (default
                      (let ((start (krisb-config-starting-operating-system this-krisb-config)))
                        (unless start
                          (error "krisb-config: 'starting-operating-system' must be supplied"))
                        (operating-system
                          (inherit start)
                          (services
                           (append (operating-system-user-services start)
                                   (krisb-config-system-services this-krisb-config))))))))

(define (fold-some-services config service-getter)
  "Return a list of services in 'krisb-config' CONFIG.

SERVICE-GETTER is either the value of the 'system-services-getter'
field in a 'feature' record or 'system-services-getter' field"
  (filter service?
          (apply append
                 (map (lambda (feature) ((service-getter feature) config))
                      (krisb-config-features config)))))

(define (fold-home-services config)
  "Generates a list of home services from the features in CONFIG.
Each feature is given to 'home-services-getter' function to get that
list."
  (fold-some-services config krisb-feature-home-services-getter))

(define (fold-system-services config)
  "Generates a list of system services from the features in CONFIG.
Each feature is given to 'system-services-getter' function to get that
list."
  (fold-some-services config krisb-feature-system-services-getter))
