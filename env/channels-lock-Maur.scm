;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(list (channel
       (name 'jointhefreeworld)
       (url "https://github.com/jjba23/guix-jointhefreeworld")
       (branch "trunk")
       (commit "4461bfc3f3a829dc3a5cb6e0abec77b5582d598a")
       (introduction
        (make-channel-introduction
         "b0ac3f05075d7959860fc9e1db5871acddea3986"
         (openpgp-fingerprint
          "83BC 6E1C 8726 B8C2 97F8  D16E 24F4 6738 CE11 4AF6"))))
      (channel
       (name 'sops-guix)
       (url "https://github.com/fishinthecalculator/sops-guix")
       (branch "main")
       (commit "c3045852cec9e1d4ffa125661789ed22a673cffb")
       (introduction
        (make-channel-introduction
         "0bbaf1fdd25266c7df790f65640aaa01e6d2dbc9"
         (openpgp-fingerprint
          "8D10 60B9 6BB8 292E 829B  7249 AED4 1CC1 93B7 01E2"))))
      (channel
       (name 'abbe)
       (url "https://codeberg.org/group/guix-modules.git")
       (branch "mainline")
       (commit "a819dd55672f454bcb09c977004f4055d916ed25")
       (introduction
        (make-channel-introduction
         "8c754e3a4b49af7459a8c99de130fa880e5ca86a"
         (openpgp-fingerprint
          "F682 CDCC 39DC 0FEA E116  20B6 C746 CFA9 E74F A4B0"))))
      (channel
       (name 'rosenthal)
       (url "https://codeberg.org/hako/rosenthal.git")
       (branch "trunk")
       (commit "0c7b110f445ef15b2f0b10186236cc305ec448d7")
       (introduction
        (make-channel-introduction
         "7677db76330121a901604dfbad19077893865f35"
         (openpgp-fingerprint
          "13E7 6CD6 E649 C28C 3385  4DF5 5E5A A665 6149 17F7"))))
      (channel
       (name 'emacs-master)
       (url "https://github.com/gs-101/emacs-master.git")
       (branch "main")
       (commit "30f0c19f77b0d64b0d75cd7489a8feeeb3f13bd3")
       (introduction
        (make-channel-introduction
         "568579841d0ca41a9d222a2cfcad9a7367f9073b"
         (openpgp-fingerprint
          "3049 BF6C 0829 94E4 38ED  4A15 3033 E0E9 F7E2 5FE4"))))
      (channel
       (name 'nonguix)
       (url "https://gitlab.com/nonguix/nonguix")
       (branch "master")
       (commit "7dfd201545cf44b9ded61d04a2b3f27b768a39c4")
       (introduction
        (make-channel-introduction
         "897c1a470da759236cc11798f4e0a5f7d4d59fbc"
         (openpgp-fingerprint
          "2A39 3FFF 68F4 EF7A 3D29  12AF 6F51 20A0 22FB B2D5"))))
      (channel
       (name 'guix)
       (url "https://codeberg.org/guix/guix.git")
       (branch "master")
       (commit "a411f60d5fd1024cc632e147db6f8bbe769267a3")
       (introduction
        (make-channel-introduction
         "9edb3f66fd807b096b48283debdcddccfea34bad"
         (openpgp-fingerprint
          "BBB0 2DDF 2CEA F6A8 0D1D  E643 A2A0 6DF2 A33A 54FA")))))
