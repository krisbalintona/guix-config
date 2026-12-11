;;; SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
;;;
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (krisb config machines sublation hardware)
  #:use-module (krisb config common)
  #:use-module (gnu system file-systems)
  #:use-module (gnu services shepherd)
  #:use-module (gnu packages file-systems)
  #:use-module (guix gexp)
  #:use-module (srfi srfi-13)
  #:export (system-partition-efi
            system-partition-root
            backup-partition

            file-system-hdd-1-media
            file-system-hdd-1-torrents-incomplete
            file-system-hdd-1-immich
            file-system-hdd-1-copyparty
            file-system-hdd-2-media
            file-system-hdd-2-torrents-incomplete
            file-system-hdd-2-immich
            file-system-hdd-2-copyparty

            mergerfs-pool-media
            mergerfs-pool-torrents-incomplete
            mergerfs-pool-immich

            shepherd-service-mergerfs-media
            shepherd-service-mergerfs-torrents-incomplete
            shepherd-service-mergerfs-immich
            shepherd-service-mergerfs-copyparty

            swap-space-swapfile))


;;
;;; System drive
;;

(define efi-partition-uuid "8D5D-5605")

(define root-partition-uuid "849da8e9-c001-4a8b-9948-d996c774fc09")

(define system-partition-efi
  (file-system
    (mount-point "/boot/efi")
    (device (uuid efi-partition-uuid 'fat32))
    (type "vfat")))

(define system-partition-root
  (file-system
    (mount-point "/")
    (device (uuid root-partition-uuid 'ext4))
    (type "ext4")))


;;
;;; Backup HDD
;;

(define backup-partition-uuid "7526f253-87d5-47d9-80f9-66c99c70bb8f")

(define backup-partition
  (file-system
    (mount-point "/mnt/backup-hdd")
    (flags '(no-atime no-diratime))
    (device (uuid backup-partition-uuid 'ext4))
    (type "ext4")
    (create-mount-point? #t)))


;;
;;; MergerFS pools
;;
;; NOTE 2026-07-02: Currently, the 'file-system' records below for the
;; file systems I use for my MergerFS pools are not directly used.
;; They would normally be used in the 'file-systems' field of the
;; 'operating-system' record, but mounting MergerFS pools via
;; 'file-system' records does not currently work.  I suspect it is
;; related to some lack of support mounting FUSE file systems this
;; way?  The relevant Codeberg issue:
;; https://codeberg.org/guix/guix/issues/7693.

(define media-mount-point "/home/krisbalintona/services/media")

(define mergerfs-mount-options-base
  (string-join
   '(;; FIXME 2026-07-01: We set "allow_other" (here and in other
     ;; pools) only because I'm currently on MergerFS version 2.33.5.
     ;; According to the MergerFS documentation
     ;; (https://trapexit.github.io/mergerfs/latest/config/deprecated_options/),
     ;; MergerFS version 2.35.0 and above sets this automatically
     ;; (when running as root).  Remove this mount option when
     ;; MergerFS is upgraded to this version or above.
     "allow_other"                ; A FUSE option, not MergerFS option
     ;; Some media-related services (e.g., Jellyfin) depend on mtimes
     ;; for e.g., determining when to do scans.
     "func.getattr=newest"
     ;; Ensure inode numbers are consistent.
     ;;
     ;; FIXME 2026-07-02: Currently use MergerFS version 2.33.5 (from
     ;; 2022).  However, according to
     ;; https://trapexit.github.io/mergerfs/latest/config/inodecalc/,
     ;; v2.35.0+ no longer needs this option.  When I upgrade to such
     ;; a version, remove this mount point here and elsewhere.
     "use_ino"
     ;; Recommended as per "man mergerfs".  (For instance, Bittorrent
     ;; clients may use mmap.)
     ;;
     ;; FIXME 2026-07-02: When I upgrade MergerFS versions check if
     ;; these are still the recommendations.
     "cache.files=partial"
     "dropcacheonclose=true"
     ;;   Just use another drive when one gets full (actually or by
     ;;   disk quota) mid-write.
     "moveonenospc=mfs")
   ","))

;; HDD 1
(define hdd-1-uuid "9ebe0061-06bd-477d-b32b-5deeda8b757c")

(define hdd-1-mount-point "/mnt/media-hdd1")

(define hdd-1-mount-point-media (string-append hdd-1-mount-point "/media"))

(define hdd-1-mount-point-torrents-incomplete
  (string-append hdd-1-mount-point "/torrents-incomplete"))

(define hdd-1-mount-point-immich (string-append hdd-1-mount-point "/immich"))

(define hdd-1-mount-point-copyparty (string-append hdd-1-mount-point "/copyparty"))

;; HDD 2
(define hdd-2-uuid "949d6370-7963-44cf-8668-53a3fe81e06c")

(define hdd-2-mount-point "/mnt/media-hdd2")

(define hdd-2-mount-point-media (string-append hdd-2-mount-point "/media"))

(define hdd-2-mount-point-torrents-incomplete
  (string-append hdd-2-mount-point "/torrents-incomplete"))

(define hdd-2-mount-point-immich (string-append hdd-2-mount-point "/immich"))

(define hdd-2-mount-point-copyparty (string-append hdd-2-mount-point "/copyparty"))

;; HDD 1
(define file-system-hdd-1-media
  (file-system
    (device (uuid hdd-1-uuid))
    (mount-point hdd-1-mount-point-media)
    (type "btrfs")
    (flags '(no-atime))
    (options "subvol=@media,compress=zstd")
    (create-mount-point? #t)))

(define file-system-hdd-1-torrents-incomplete
  (file-system
    (device (uuid hdd-1-uuid))
    (mount-point hdd-1-mount-point-torrents-incomplete)
    (type "btrfs")
    (flags '(no-atime))
    ;; This subvolume is not mounted with "nodatacow," but it consists
    ;; of one directory that is NOCOW.  I avoid setting NOCOW via
    ;; mount option because btrfs subvolumes currently inherit the
    ;; mount options of the first mounted subvolume.  To avoid
    ;; mistakes due to failing to maintain mounting order, I avoid
    ;; relying on the "nodatacow" mount option.
    (options "subvol=@torrents-incomplete,compress=zstd")
    (create-mount-point? #t)))

(define file-system-hdd-1-immich
  (file-system
    (device (uuid hdd-1-uuid))
    (mount-point hdd-1-mount-point-immich)
    (type "btrfs")
    (flags '(no-atime))
    (options "subvol=@immich,compress=zstd")
    (create-mount-point? #t)))

(define file-system-hdd-1-copyparty
  (file-system
    (device (uuid hdd-1-uuid))
    (mount-point hdd-1-mount-point-copyparty)
    (type "btrfs")
    (options "subvol=@copyparty,compress=zstd")
    (create-mount-point? #t)))

;; HDD 2
(define file-system-hdd-2-media
  (file-system
    (device (uuid hdd-2-uuid))
    (mount-point hdd-2-mount-point-media)
    (type "btrfs")
    (flags '(no-atime))
    (options "subvol=@media,compress=zstd")
    (create-mount-point? #t)))

(define file-system-hdd-2-torrents-incomplete
  (file-system
    (device (uuid hdd-2-uuid))
    (mount-point hdd-2-mount-point-torrents-incomplete)
    (type "btrfs")
    (flags '(no-atime))
    ;; This subvolume is not mounted with "nodatacow."  For why, see
    ;; the comment somewhere above.
    (options "subvol=@torrents-incomplete,compress=zstd")
    (create-mount-point? #t)))

(define file-system-hdd-2-immich
  (file-system
    (device (uuid hdd-2-uuid))
    (mount-point hdd-2-mount-point-immich)
    (type "btrfs")
    (flags '(no-atime))
    (options "subvol=@immich,compress=zstd")
    (create-mount-point? #t)))

(define file-system-hdd-2-copyparty
  (file-system
    (device (uuid hdd-2-uuid))
    (mount-point hdd-2-mount-point-copyparty)
    (type "btrfs")
    (options "subvol=@copyparty,compress=zstd")
    (create-mount-point? #t)))

;; MergerFS pools ('file-system' records)
(define mergerfs-pool-media
  (file-system
    (device
     (string-append hdd-1-mount-point-media ":" hdd-2-mount-point-media))
    (mount-point media-mount-point)
    (type "fuse.mergerfs")
    (options
     (string-append mergerfs-mount-options-base
                    ;; TODO 2026-07-02: Consider switching to the
                    ;; "pfrd" policy once I upgrade to a version that
                    ;; offers it.
                    ",category.create=mfs,minfreespace=10G"))
    (dependencies (list file-system-hdd-1-media file-system-hdd-2-media))))

(define mergerfs-pool-torrents-incomplete
  (file-system
    (device
     (string-append hdd-1-mount-point-torrents-incomplete ":" hdd-2-mount-point-torrents-incomplete))
    (mount-point (string-append media-mount-point "/downloads/bittorrent/incomplete"))
    (type "fuse.mergerfs")
    (options
     (string-append mergerfs-mount-options-base
                    ;; The "epmfs" (existing path, most free space)
                    ;; policy is used for torrents because torrent
                    ;; clients expect a stable directory structure and
                    ;; should not have files scattered across
                    ;; different MergerFS branches for the same path.
                    ;; This ensures downloads for a given torrent stay
                    ;; on a single disk while still allowing new
                    ;; torrents to be distributed across the pool
                    ;; based on available space, reducing
                    ;; fragmentation and avoiding cross-disk writes.
                    ",category.create=mfs,minfreespace=10G"))
    (dependencies
     (list file-system-hdd-1-torrents-incomplete
           file-system-hdd-2-torrents-incomplete
           mergerfs-pool-media))))

(define mergerfs-pool-immich
  (file-system
    (device
     (string-append hdd-1-mount-point-immich ":" hdd-2-mount-point-immich))
    (mount-point "/home/krisbalintona/services/immich/data")
    (type "fuse.mergerfs")
    (options
     (string-append mergerfs-mount-options-base
                    ",category.create=mfs,minfreespace=10G"))
    (dependencies (list file-system-hdd-1-immich file-system-hdd-2-immich))))

(define mergerfs-pool-copyparty
  (file-system
    (device
     (string-append hdd-1-mount-point-immich ":" hdd-2-mount-point-immich))
    (mount-point "/home/krisbalintona/services/copyparty/data")
    (type "fuse.mergerfs")
    (options
     (string-append mergerfs-mount-options-base
                    ",category.create=mfs,minfreespace=10G"))
    (dependencies (list file-system-hdd-1-copyparty file-system-hdd-2-copyparty))))

;;; 2026-07-02: A temporary solution for Mergerfs pools.  See the
;;; 'mergerfs-pools' system 'simple-service' where the services
;;; defined below extend the 'shepherd-root-service-type'.
;;
;; Guix's 'file-system' record accepts mergerfs's colon-separated
;; branch syntax, and the entry mounts without error when all branches
;; are present.  However, 'canonicalize-device-spec' only waits for
;; labels, UUIDs, and /dev nodes to appear, so a pool whose branches
;; live on a slow device (e.g. USB) can fail at boot.  Mergerfs is
;; also a FUSE filesystem that needs its daemon running, which the
;; generic 'mount' path does not start.  So each pool is run as a
;; Shepherd service that execs the 'mergerfs' binary in the foreground
;; after waiting for its branches.
;;
;; Once upstream Guix supports this use case, then the below may be
;; removed and replaced with proper 'file-system' records (above) in
;; the 'file-systems' field of the 'operating-system' record.  The
;; relevant Codeberg issue:
;; https://codeberg.org/guix/guix/issues/7693.

(define* (mergerfs-shepherd-service name branches mount-point mergerfs-options
                                    #:optional (extra-requirement '()))
  "Return a shepherd-service that mounts BRANCHES as a MergerFS pool.
BRANCHES is a list of directory name strings at MOUNT-POINT via
MergerFS.  It is mounted with MERGERFS-OPTIONS (a comma-separated
string denoting mount options).

EXTRA-REQUIREMENT is an extra list of Shepherd provision symbols to
depend on, e.g., another MergerFS pool that MOUNT-POINT happens to
live underneath."
  (with-imported-modules '((guix build utils))
    (shepherd-service
      (provision (list (symbol-append 'mergerfs- name)))
      (requirement
       (append
        ;; Wait for each underlying btrfs branch mount.  Guix names
        ;; the Shepherd service for a 'file-system' entry
        ;; 'file-system-<mount-point>'.
        (map (lambda (branch)
               (symbol-append 'file-system- (string->symbol branch)))
             branches)
        extra-requirement))
      (documentation
       (string-append "Create a MergerFS pool and mount it at " mount-point "."))
      (start
       #~(lambda _
           ;; A directory is a mount point iff its device id differs
           ;; from its parent's.  Used to block until MergerFS has
           ;; actually attached its FUSE mount, since
           ;; 'make-forkexec-constructor' only waits for fork+exec,
           ;; not for the mount itself.  Without this, a nested
           ;; MergerFS pool's Shepherd service can start (and
           ;; mkdir-p/mount) before its parent pool is really mounted,
           ;; silently shadowing the nested mount once the parent
           ;; attaches.
           (define (mounted? point)
             (and (file-exists? point)
                  (not (= (stat:dev (stat point))
                          (stat:dev (stat (dirname point)))))))

           (define (wait-until-mounted point timeout)
             (let loop ((elapsed 0))
               (cond
                ((mounted? point) #t)
                ((>= elapsed timeout)
                 (error "Timed out waiting for MergerFS mount to attach:" point))
                (else
                 (usleep 200000)        ; 0.2s
                 (loop (+ elapsed 0.2))))))

           (mkdir-p #$mount-point)
           (let ((command
                  (list #$(file-append mergerfs "/bin/mergerfs")
                        "-f"              ; Stay in foreground for Shepherd
                        "-o" #$mergerfs-options
                        #$(string-join branches ":")
                        #$mount-point)))
             (format #t "mergerfs command to run: ~a~%" command)
             (let ((pid ((make-forkexec-constructor command))))
               (format #t "Spawned mergerfs (pid ~a) for pool at ~a, waiting for mount...~%"
                       pid #$mount-point)
               ;; 30s is generous for spinning-up HDDs; tune as needed.
               (wait-until-mounted #$mount-point 30)
               (format #t "Mount at ~a is ready.~%" #$mount-point)
               pid))))
      (stop #~(make-kill-destructor)))))

(define shepherd-service-mergerfs-media
  (mergerfs-shepherd-service
   'media
   (list hdd-1-mount-point-media hdd-2-mount-point-media)
   media-mount-point
   ;; 2026-07-02: Manually copied from 'mergerfs-pool-media'
   (string-append mergerfs-mount-options-base
                  ",category.create=mfs,minfreespace=10G")))

(define shepherd-service-mergerfs-torrents-incomplete
  (mergerfs-shepherd-service
   'torrents-incomplete
   (list hdd-1-mount-point-torrents-incomplete
         hdd-2-mount-point-torrents-incomplete)
   (string-append media-mount-point "/downloads/bittorrent/incomplete")
   ;; 2026-07-02: Manually copied from 'mergerfs-pool-torrents-incomplete'
   (string-append mergerfs-mount-options-base
                  ",category.create=mfs,minfreespace=10G")
   ;; This mount point lives inside the shepherd service created in
   ;; 'shepherd-service-mergerfs-media' so it must come up only after
   ;; the media pool is already mounted.
   '(mergerfs-media)))

(define shepherd-service-mergerfs-immich
  (mergerfs-shepherd-service
   'immich
   (list hdd-1-mount-point-immich hdd-2-mount-point-immich)
   "/home/krisbalintona/services/immich/data"
   ;; 2026-07-02: Manually copied from 'mergerfs-pool-immich'
   (string-append mergerfs-mount-options-base
                  ",category.create=mfs,minfreespace=10G")))

(define shepherd-service-mergerfs-copyparty
  (mergerfs-shepherd-service
   'copyparty
   (list hdd-1-mount-point-copyparty hdd-2-mount-point-copyparty)
   "/home/krisbalintona/services/copyparty/data"
   ;; 2026-07-02: Manually copied from 'mergerfs-pool-copyparty'
   (string-append mergerfs-mount-options-base
                  ",category.create=mfs,minfreespace=10G")))


;;
;;; Swap spaces
;;
;; For a discussion on swap, its benefits of swap, as well as
;; recommendations, see docs/memory_management.org.

(define swap-space-swapfile
  (swap-space
    (target "/swapfile")
    (dependencies (list system-partition-root))))
