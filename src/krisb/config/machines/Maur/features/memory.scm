;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines Maur features memory)
  #:use-module (guix gexp)
  #:use-module (gnu packages freedesktop) ; elogind
  #:use-module (gnu packages gnome)       ; libnotify
  #:use-module (gnu services)
  #:use-module (gnu services linux)     ; earlyoom-service-type

  #:use-module (krisb features)
  #:use-module ((krisb config machines Maur system) #:prefix Maur:)
  #:export (feature-earlyoom))


;;
;;; EarlyOOM
;;

;; Script for notification via 'notify-send'.  Refer to Earlyoom
;; documentation: https://github.com/rfjakob/earlyoom#notifications
(define earlyoom-notify
  (program-file "earlyoom-notify"
    #~(begin
        (use-modules (ice-9 popen)
                     (ice-9 rdelim))
        ;; Dynamically get the value of the XDG_RUNTIME_DIR env var
        (let* ((port (open-pipe* OPEN_READ #$(file-append elogind "/bin/loginctl")
                                 "show-user" (ungexp Maur:username) "-p" "RuntimePath" "--value"))
               (runtime-dir (read-line port)))
          (close-pipe port)
          (unless (eof-object? runtime-dir)
            (execl "/run/privileged/bin/sudo" "sudo" "-u" (ungexp Maur:username)
                   ;; This program will run from a different user,
                   ;; outside our user's desktop session, so in order
                   ;; to find the dbus (which 'notify-send' requires),
                   ;; we explicitly set the value of the
                   ;; DBUS_SESSION_BUS_ADDRESS env var to the default
                   ;; one that 'home-dbus-service-type' sets
                   (string-append "DBUS_SESSION_BUS_ADDRESS=unix:path=" runtime-dir "/bus")
                   #$(file-append libnotify "/bin/notify-send")
                   "-u" "critical" "earlyoom"
                   (string-append "Killed " (or (getenv "EARLYOOM_NAME") "a process")
                                  " (PID " (or (getenv "EARLYOOM_PID") "?") ")")))))))

(define (feature-earlyoom)
  (krisb-feature
   (name 'earlyoom)
   (system-services-getter
    (lambda _
      (list (service earlyoom-service-type
              (earlyoom-configuration
                ;; Both conditions below must be met before Earlyoom acts
                (minimum-available-memory 5)
                (minimum-free-swap 15) ; Kill before swap is nearly full, so the system doesn't thrash first

                (memory-report-interval 300)
                (send-notification-command earlyoom-notify)

                ;; Browser tabs and other big, restartable processes
                ;; go first
                (prefer-regexp
                 "(Web Content|Isolated Web|WebExtensions|chromium|chrome|electron|java|node)")
                ;; Never kill the session or system plumbing
                (avoid-regexp
                 "(shepherd|guix-daemon|Xorg|Xwayland|sway|gnome-shell|kwin|plasmashell|pipewire|wireplumber|dbus-daemon|elogind|sshd)"))))))))
