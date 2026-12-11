(define-module (krisb config machines sublation config)
  #:use-module (krisb features)
  #:use-module (krisb config machines sublation home)
  #:use-module (krisb config machines sublation system)

  #:use-module (krisb config machines features substitute-servers)
  #:export (sublation-config))

(define sublation-config
  (krisb-config
   (starting-home-environment base-home-environment)
   (starting-operating-system base-operating-system)
   (features
    (list (feature-substitute-servers)))))
