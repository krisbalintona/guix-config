;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;
;;; NOTE: Inspiration was taken from the Foot server service defined
;;; here:
;;; https://codeberg.org/gofranz/panther/src/branch/master/px/home/services/foot.scm.

(define-module (krisb home services foot)
  #:use-module (guix gexp)
  #:use-module (guix records)
  #:use-module (guix packages)
  #:use-module (gnu packages terminals)
  #:use-module (gnu services configuration)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu home services desktop)
  #:export (home-foot-server-configuration
            home-foot-server-configuration?
            home-foot-server-service-type))

(define-maybe/no-serialization string)

(define (gexp-or-string-or-false? x)
  (or (not x) (string? x) (gexp? x)))

(define (string-or-gexp-or-false? x)
  (or (not x) (string? x) (gexp? x)))

(define-configuration/no-serialization home-foot-server-configuration
  (foot
   (package foot)
   "The foot package to use.")
  (config-file
   (maybe-string)
   "Path to foot configuration file.  When unspecified, foot will use
its default configuration from @file{$HOME/.config/foot/foot.ini} if it
exists.")
  (log-file
   (string-or-gexp-or-false
    #~(string-append (or (getenv "XDG_STATE_HOME")
                         (string-append (getenv "HOME") "/.local/state"))
                     "/foot/foot-server.log"))
   "File name of the log file, as a string or a gexp.  When #f, don't
write to a log file.")
  (hold?
   (boolean #f)
   "Whether to remain open after the child process exits.")
  (respawn?
   (boolean #t)
   "Whether to respawn the server after its termination."))

(define (home-foot-server-shepherd-service config)
  (match-record config <home-foot-server-configuration>
                (foot config-file log-file hold? respawn?)
    (list (shepherd-service
            (provision '(foot-server))
            ;; The 'wayland-display' Shepherd service only succeeds
            ;; when there is an existing Wayland session.  And its
            ;; running value is the value of WAYLAND_DISPLAY env var
            (requirement '(wayland-display))
            ;; 2026-11-13 NOTE: We use 'fork+exec-command' inside a
            ;; 'lambda' instead of 'make-forkexec-constructor' by
            ;; itself because the value of '#:environment-variables'
            ;; needs to be evaluated at Shepherd service start time,
            ;; not when the Shepherd service is registered (which
            ;; would happen if we used procedures as the values in
            ;; 'make-forkexec-constructor').  Instead, delay
            ;; evaluation of the value of that keyword by putting it
            ;; all inside a procedure.
            ;;
            ;; This method matches when Rutherther describes here:
            ;; https://lists.gnu.org/archive/html/help-guix/2025-02/msg00063.html.
            ;;
            ;; This workaround will not be necessary in future
            ;; Shepherd releases (current Shepherd version is 1.0.9).
            ;; With https://codeberg.org/shepherd/shepherd/pulls/124,
            ;; which was merged in Aug 11, 2026, users may use
            ;; 'latent' values in '#:environment-variables' to achieve
            ;; evaluation at service start time rather than
            ;; call/registration time.
            (start #~(lambda _
                       (fork+exec-command
                        (list #$(file-append foot "/bin/foot")
                              "--server"
                              #$@(if hold? '("--hold") '())
                              #$@(if (maybe-value-set? config-file)
                                     (list "--config" config-file)
                                     '()))
                        #:log-file #$(and (maybe-value-set? log-file) log-file)
                        #:environment-variables
                        ;; The UI needs an env var display value in
                        ;; order to start.
                        (cons (string-append "WAYLAND_DISPLAY="
                                             (service-running-value (lookup-service 'wayland-display)))
                              (default-environment-variables)))))
            (stop #~(make-kill-destructor))
            (respawn? respawn?)))))

(define (home-foot-server-profile config)
  (list (home-foot-server-configuration-foot config)))

(define home-foot-server-service-type
  (service-type
    (name 'home-foot-server)
    (extensions
     (list (service-extension home-profile-service-type
                              home-foot-server-profile)
           ;; Provides the 'wayland-display' Shepherd service
           (service-extension home-wayland-service-type (const #t))
           (service-extension home-shepherd-service-type
                              home-foot-server-shepherd-service)))
    (default-value (home-foot-server-configuration))
    (description
     "Run foot terminal emulator in server mode.  The foot server runs
as a background daemon that can be connected to using
@command{footclient} to spawn new terminal windows.  This reduces
startup time and memory usage when opening multiple terminal
instances, but relies on the singular foot server process.

The server listens on a Unix socket at
@env{$XDG_RUNTIME_DIR/foot-$WAYLAND_DISPLAY.sock}.")))
