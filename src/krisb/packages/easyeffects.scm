;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;; SPDX-FileContributor: Claude Sonnet 5.5 (claude-sonnet-5-5) via Claude Code
;;;
;;; SPDX-License-Identifier: CC0-1.0

(define-module (krisb packages easyeffects)
  #:use-module (gnu packages)
  #:use-module (gnu packages algebra)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages backup)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages bison)
  #:use-module (gnu packages boost)
  #:use-module (gnu packages build-tools)
  #:use-module (gnu packages check)
  #:use-module (gnu packages cdrom)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages cpp)
  #:use-module (gnu packages crypto)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages dbm)
  #:use-module (gnu packages dns)
  #:use-module (gnu packages documentation)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages emacs)
  #:use-module (gnu packages file)
  #:use-module (gnu packages compiler-tools)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages gettext)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gnunet)    ; libmicrohttpd
  #:use-module (gnu packages gperf)
  #:use-module (gnu packages graphviz)
  #:use-module (gnu packages groff)
  #:use-module (gnu packages gstreamer)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages icu4c)
  #:use-module (gnu packages image)
  #:use-module (gnu packages libbsd)
  #:use-module (gnu packages libffi)
  #:use-module (gnu packages libusb)
  #:use-module (gnu packages linphone)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages llvm)
  #:use-module (gnu packages logging)
  #:use-module (gnu packages machine-learning)
  #:use-module (gnu packages man)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages mp3)       ; taglib
  #:use-module (gnu packages multiprecision)
  #:use-module (gnu packages music)
  #:use-module (gnu packages ncurses)
  #:use-module (gnu packages networking)
  #:use-module (gnu packages onc-rpc)
  #:use-module (gnu packages oneapi)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages pulseaudio) ; libsndfile, libsamplerate
  #:use-module (gnu packages pretty-print)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-check)
  #:use-module (gnu packages python-crypto)
  #:use-module (gnu packages python-science)
  #:use-module (gnu packages python-web)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages rdf)
  #:use-module (gnu packages readline)
  #:use-module (gnu packages ruby)
  #:use-module (gnu packages samba)
  #:use-module (gnu packages sdl)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages sphinx)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages telephony)
  #:use-module (gnu packages tex)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages toolkits)
  #:use-module (gnu packages valgrind)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages video)
  #:use-module (gnu packages vim)       ; xxd
  #:use-module (gnu packages web)
  #:use-module (gnu packages webkit)
  #:use-module (gnu packages wine)
  #:use-module (gnu packages wxwidgets)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages xiph)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xorg)
  #:use-module (guix build-system cargo)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system copy)
  #:use-module (guix build-system glib-or-gtk)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system meson)
  #:use-module (guix build-system pyproject)
  #:use-module (guix build-system qt)
  #:use-module (guix build-system trivial)
  #:use-module (guix build-system waf)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-26)
  #:use-module (ice-9 match)
  #:use-module (gnu packages audio)
  #:use-module (gnu packages linux)

  ;; New for the Qt6/KDE-based EasyEffects 8.x.
  #:use-module (gnu packages kde-frameworks)
  #:export (easyeffects))

;;; 8.x is a Qt6/QML/KDE Frameworks rewrite (the 7.x GTK4 build inputs
;;; are gone), so this needs three libraries that are not presently in
;;; Guix, defined below: libmysofa, and webrtc-audio-processing-2 (the
;;; 2.x API)

(define libmysofa
  (package
    (name "libmysofa")
    (version "1.3.5")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/hoene/libmysofa")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32 "08m1dgashqq3iv8rcw6ib5f7vgi0xyf328bf8w7wlv3j8mn0i5ds"))))
    (build-system cmake-build-system)
    (arguments
     (list #:tests? #f ;BUILD_TESTS=OFF leaves ctest with nothing to run
           #:configure-flags
           #~(list "-DBUILD_TESTS=OFF"
                   "-DBUILD_STATIC_LIBS=OFF")))
    (inputs (list zlib))
    (home-page "https://github.com/hoene/libmysofa")
    (synopsis "Reader for AES SOFA (HRTF) files")
    (description "libmysofa reads and normalizes @acronym{SOFA, Spatially
Oriented Format for Acoustics} files, which store head-related transfer
functions for binaural audio.")
    (license license:bsd-3)))

;; EasyEffects 8.x needs the 2.x API (pkg-config module
;; webrtc-audio-processing-2).  The older webrtc-audio-processing in
;; Guix does not provide it.
(define webrtc-audio-processing-2
  (package
    (name "webrtc-audio-processing-2")
    (version "2.1")
    (source (origin
              (method url-fetch)
              (uri (string-append "https://freedesktop.org/software/pulseaudio/"
                                  "webrtc-audio-processing/"
                                  "webrtc-audio-processing-" version ".tar.xz"))
              (sha256
               (base32 "1zprz48zas5z3pqnjhj372h69i8jafqcl4q2y6ad6f109f1054xf"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:phases
      #~(let ((compat (string-append
                       "#ifndef WEBRTC_ABSL_NULLABILITY_COMPAT\n"
                       "#define WEBRTC_ABSL_NULLABILITY_COMPAT\n"
                       "#include <cstddef>\n"
                       "#include <cstdint>\n"
                       "#include <cstdio>\n"
                       "#include <cstdlib>\n"
                       "#include <cstring>\n"
                       "namespace absl {\n"
                       "template <typename T> using Nonnull = T;\n"
                       "template <typename T> using Nullable = T;\n"
                       "}\n"
                       "#endif\n")))
          ;; Two incompatibilities between webrtc-audio-processing 2.1 and a
          ;; current toolchain:
          ;; - Recent Abseil releases removed the absl::Nonnull and
          ;;   absl::Nullable aliases.  They were plain aliases (the
          ;;   nullability annotation is only a hint), so they are provided
          ;;   again.  This has to be fixed in the sources themselves, not just
          ;;   for this build, because the *installed* headers use them too and
          ;;   every consumer (EasyEffects) includes those.
          ;; - Missing standard includes (<cstdint>), which newer libstdc++ no
          ;;   longer provides transitively.
          (modify-phases %standard-phases
            ;; Prepend a guarded copy of the compat block to the first #include
            ;; of every file that uses the aliases.  The guard makes repeated
            ;; inclusion harmless.
            (add-after 'unpack 'inject-absl-nullability-compat
              (lambda _
                (let* ((port ((@ (ice-9 popen) open-pipe*) OPEN_READ
                              "grep" "-rlE" "absl::(Nonnull|Nullable)"
                              "--include=*.h" "--include=*.cc" "."))
                       (out ((@ (ice-9 textual-ports) get-string-all) port))
                       (files (string-tokenize out)))
                  ((@ (ice-9 popen) close-pipe) port)
                  (for-each
                   (lambda (file)
                     (let ((done? #f))
                       (substitute* file
                         (("^#include .*$" line)
                          (if done?
                              line
                              (begin
                                (set! done? #t)
                                (string-append compat line)))))))
                   files)
                  (format #t "absl nullability compat injected into ~a files~%"
                          (length files)))))
            ;; The library's own sources need the standard includes in files
            ;; that do not use the aliases (e.g. trace_event.h), so also force
            ;; include the same block for this build.
            (add-before 'configure 'force-include-compat-header
              (lambda _
                (call-with-output-file "absl-nullability-compat.h"
                  (lambda (port)
                    (display "#pragma once\n" port)
                    (display compat port)))
                (setenv "CXXFLAGS"
                        (string-append "-include " (getcwd)
                                       "/absl-nullability-compat.h "
                                       (or (getenv "CXXFLAGS") "")))))))))
    (native-inputs (list pkg-config))
    (propagated-inputs (list abseil-cpp)) ;listed in the .pc file
    (home-page "https://www.freedesktop.org/software/pulseaudio/webrtc-audio-processing/")
    (synopsis "WebRTC audio processing library")
    (description "This is a packaging of the audio processing part of the
WebRTC project (echo cancellation, noise suppression, automatic gain control)
as a standalone library, maintained by the PulseAudio developers.")
    (license license:bsd-3)))

(define easyeffects
  (package
    (name "easyeffects")
    (version "8.3.3")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/wwmm/easyeffects")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32 "12plgh21fywmpi8vpn0scal336l7kmxam4l7m6rpz4gx85caqmxv"))))
    (build-system qt-build-system)
    (arguments
     (list #:qtbase qtbase
           #:tests? #f
           #:configure-flags
           #~(list "-DBUILD_TESTING=OFF"
                   "-DENABLE_RNNOISE=ON")
           #:phases
           #~(modify-phases %standard-phases
               ;; The configure-time lookup of the Kirigami QML module is only a
               ;; sanity check (ECM's qmldir search); don't let it abort the
               ;; build.
               (add-after 'unpack 'relax-kirigami-qml-check
                 (lambda _
                   (substitute* "CMakeLists.txt"
                     (("ecm_find_qmlmodule\\(org.kde.kirigami REQUIRED\\)")
                      "ecm_find_qmlmodule(org.kde.kirigami)"))))
               ;; ECM's ecm_find_qmlmodule(org.kde.kirigami) looks for the
               ;; module's qmldir via QML_IMPORT_PATH / QML2_IMPORT_PATH, which
               ;; Guix does not set from the inputs at build time.  The QML
               ;; compiler needs the same paths to resolve the org.kde.* imports.
               (add-before 'configure 'set-qml-import-path
                 (lambda* (#:key inputs #:allow-other-keys)
                   ;; Locate every qmldir in the inputs and use the enclosing
                   ;; ".../qml" directory of each as an import root, rather than
                   ;; assuming a particular install layout.
                   (let* ((qmldirs
                           (apply append
                                  (map (lambda (input)
                                         (find-files (cdr input) "^qmldir$"))
                                       inputs)))
                          (roots
                           (let loop ((files qmldirs) (acc '()))
                             (if (null? files)
                                 (reverse acc)
                                 (let* ((file (car files))
                                        (idx (string-contains file "/qml/"))
                                        (root (and idx
                                                   (string-take file (+ idx 4)))))
                                   (loop (cdr files)
                                         (if (and root (not (member root acc)))
                                             (cons root acc)
                                             acc))))))
                          (path (string-join roots ":")))
                     (format #t "kirigami qmldirs: ~s~%"
                             (filter (lambda (f) (string-contains f "kirigami"))
                                     qmldirs))
                     (format #t "QML import path: ~a~%" path)
                     (setenv "QML_IMPORT_PATH" path)
                     (setenv "QML2_IMPORT_PATH" path)))))))
    (native-inputs
     (list extra-cmake-modules
           gettext-minimal
           pkg-config))
    (inputs
     (list breeze-icons
           fftw
           fftwf
           glib
           gsl
           kcolorscheme
           kconfig
           kconfigwidgets
           kcoreaddons
           ki18n
           kiconthemes
           kirigami
           kirigami-addons
           libbs2b
           libebur128
           libmysofa
           libsndfile
           lilv
           nlohmann-json
           onetbb
           pipewire
           qqc2-desktop-style
           qtbase
           qtdeclarative
           qtgraphs
           qtquick3d
           qtshadertools
           qtsvg
           qtwayland
           rnnoise
           soundtouch
           speexdsp
           webrtc-audio-processing-2
           zita-convolver))
    ;; Propagating these allows EasyEffects to find the plugins via their
    ;; search-path specification.
    (propagated-inputs
     (list lv2
           calf
           `(,lsp-plugins "lv2")
           mda-lv2
           zam-plugins
           ladspa))
    (home-page "https://github.com/wwmm/easyeffects")
    (synopsis "Realtime audio effects for PipeWire")
    (description "EasyEffects applies effects and filters to PipeWire audio
streams in real time, on playback and on microphone input.  Effects include an
equalizer, compressor, limiter, convolver, noise reduction, reverb, bass
enhancement, a de-esser, autogain, and more.  It also includes spectrum and
level meters.")
    (license license:gpl3+)))
