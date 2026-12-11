;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(list (channel
       (name 'sops-guix)
       (url "https://github.com/fishinthecalculator/sops-guix")
       (branch "main")
       (commit "c53e27e533836ea8595626ba6796dee5362f8c4a")
       (introduction
        (make-channel-introduction
         "0bbaf1fdd25266c7df790f65640aaa01e6d2dbc9"
         (openpgp-fingerprint
          "8D10 60B9 6BB8 292E 829B  7249 AED4 1CC1 93B7 01E2"))))
      (channel
       (name 'abbe)
       (url "https://codeberg.org/group/guix-modules.git")
       (branch "mainline")
       (commit "bd15faf806319e53f690eb1dd85b5e1162eaf075")
       (introduction
        (make-channel-introduction
         "8c754e3a4b49af7459a8c99de130fa880e5ca86a"
         (openpgp-fingerprint
          "F682 CDCC 39DC 0FEA E116  20B6 C746 CFA9 E74F A4B0"))))
      (channel
       (name 'rosenthal)
       (url "https://codeberg.org/hako/rosenthal.git")
       (branch "trunk")
       (commit "21391bab6e38561488bd807493da1035a85c24cb")
       (introduction
        (make-channel-introduction
         "7677db76330121a901604dfbad19077893865f35"
         (openpgp-fingerprint
          "13E7 6CD6 E649 C28C 3385  4DF5 5E5A A665 6149 17F7"))))
      (channel
       (name 'emacs-master)
       (url "https://github.com/gs-101/emacs-master.git")
       (branch "main")
       (commit "87391be798551db6b0bf0f60b19c018478012c51")
       (introduction
        (make-channel-introduction
         "568579841d0ca41a9d222a2cfcad9a7367f9073b"
         (openpgp-fingerprint
          "3049 BF6C 0829 94E4 38ED  4A15 3033 E0E9 F7E2 5FE4"))))
      (channel
       (name 'nonguix)
       (url "https://gitlab.com/nonguix/nonguix")
       (branch "master")
       (commit "caa8c0b4646b993537be13c9bc819b3df68ab9b2")
       (introduction
        (make-channel-introduction
         "897c1a470da759236cc11798f4e0a5f7d4d59fbc"
         (openpgp-fingerprint
          "2A39 3FFF 68F4 EF7A 3D29  12AF 6F51 20A0 22FB B2D5"))))
      (channel
       (name 'guix)
       (url "https://codeberg.org/guix/guix.git")
       (branch "master")
       (commit "30ec9ec2d23324822c3879ec49588337f69fa3bd")
       (introduction
        (make-channel-introduction
         "9edb3f66fd807b096b48283debdcddccfea34bad"
         (openpgp-fingerprint
          "BBB0 2DDF 2CEA F6A8 0D1D  E643 A2A0 6DF2 A33A 54FA")))))
