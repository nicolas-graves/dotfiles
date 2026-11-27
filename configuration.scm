;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright © 2021-2025 Nicolas Graves <ngraves@ngraves.fr>

;; I embraced system crafting for long-term resilience and efficiency reasons.
;; This repository is a resource for cherry-picking code snippets and holds all
;; my configs, made clean and compact by RDE and GNU Guix.

;; To develop Guix/RDE rapidly, I use local repositories and tooling.
;; This file uses a dispatch to work with several commands: guix rde/home/system
;; See used channels at ./channels.scm
;; Tip: to sign commits when broken: `git --no-gpg-sign'

(use-modules (ice-9 ftw)
             (ice-9 popen)
             (ice-9 rdelim)
             (srfi srfi-1)
             (srfi srfi-2)
             (srfi srfi-26)

             (guix build utils)
             (guix derivations)
             (guix download)
             (guix gexp)
             (guix git-download)
             (guix monads)
             (guix packages)
             (guix store)

             ((gnu services) #:select (simple-service))

             ((guix packages) #:select (origin base32 package))
             (guix records)
             ((guix ui) #:select (with-error-handling))
             ((guix utils) #:select (readlink*))
             ((gnu services) #:select (simple-service etc-service-type service))
             (guix build-system channel)
             (guix build-system font)
             (gnu packages fonts))

;; Modules depending on more than guix.
(use-modules (rde features)
             (rde packages)
             (rde containers)
             (rde home services emacs)
             (growl-at features)
             (guix-rde emacs shepherd))

(eval-when (eval load compile)
  (begin
    (define (name->feature-module name)
      `(rde features ,(string->symbol name)))
    (define %feature-modules
      (map (compose name->feature-module (cut string-drop-right <> 4))
           (scandir (find directory-exists?
                          (map (cut string-append <> "/rde/features")
                               %load-path))
                    (cut string-suffix? ".scm" <>))))

    ((@@ (gnu) %try-use-modules) %feature-modules #f (const #t))))

(define-syntax-rule (or@ module name)
  "Like (@ MODULE NAME), but returns #f instead of error if it fails."
  (false-if-exception (module-ref (resolve-module 'module) 'name)))

(define cwd (dirname (current-filename)))

(define (find-home str)
  (let ((sane-str (if (string-prefix? "~" str)
                      (string-append (getenv "HOME") (string-drop str 1))
                      str)))
    (if (file-exists? sane-str)
        sane-str
        (error (format #f "Could not find '~a' on this machine." sane-str)))))

(use-modules
 ;; Modules for make.
 (srfi srfi-1) (srfi srfi-9 gnu) (srfi srfi-71) (srfi srfi-26) (git)
 (ice-9 match) (ice-9 textual-ports) (ice-9 popen)
 (guix gexp) (guix build utils) (guix channels) (guix records)
 (gnu home) (gnu system)
 (gnu system image) ((gnu image) #:hide (partition))
 ;; ((rde features) #:select (rde-config-home-environment
                           ;; rde-config-operating-system))
 ((guix profiles) #:select (manifest-entries
                            manifest-entry-properties
                            %profile-directory
                            profile-manifest
                            generation-number
                            generation-file-name))
 ((guix store) #:select (with-store run-with-store
                          %store-monad mapm/accumulate-builds))

 ;; Modules for machine helpers.
 (guix records)
 (srfi srfi-1) (ice-9 popen) (ice-9 rdelim) (ice-9 match)
 (gnu system) (gnu system file-systems) (gnu system mapped-devices)
 (gnu system uuid)
 (gnu packages linux)

 ;; Modules for config.
 (ice-9 popen) (ice-9 rdelim)
 (srfi srfi-1) (ice-9 match)
 (gnu system)
 ((guix build utils) #:select (find-files))
 ((gnu packages) #:select (specification->package specifications->packages))
 ((gnu services) #:select (simple-service etc-service-type service))
 ((guix download) #:select (url-fetch url-fetch/zipbomb))
 ((guix packages) #:select (origin base32 package))
 ((guix ui) #:select (with-error-handling))
 ((guix utils) #:select (readlink*))
 (guix build-system channel)
 (guix build-system font) (gnu packages fonts)
 (guix gexp) (guix packages) (guix git-download) (guix git) (guix monads)
 (guix scripts system) (guix scripts system reconfigure) (gnu bootloader)

 ;; Modules for live config

 ;; Other modules.
 (gnu services)
 (gnu system file-systems)
 (gnu packages emacs-xyz)
 (gnu home services)
 ;; (gnu home services guix)
 ;; (gnu home services ssh)
 (guix derivations))

(use-modules
 (rde features)
 (rde features system)
 ((rde packages) #:select (strings->packages))
 (rde home services emacs)
 (contrib features emacs-xyz)
 (contrib features age))

(use-modules (gnu home-services ssh)
             (gnu services security)
             (gnu services ssh)
             (guix scripts offload))

(define config-file
  (string-append (dirname (current-filename)) "/configuration.scm"))

(define btrbk-conf
  (string-append (dirname (current-filename)) "/files/btrbk.conf"))

(define %user "graves")


(use-modules (gnu services base))

(define (feature-more-substitutes)
  (feature-custom-services
   #:feature-name-prefix 'more-substitutes
   #:system-services
   (list
    (simple-service 'more-substitutes guix-service-type
      (guix-extension
        (substitute-urls (list "https://substitutes.nonguix.org"
                               "https://guix.bordeaux.inria.fr"))
        (authorized-keys
         (list
          (origin
            (method url-fetch)
            (uri "https://substitutes.nonguix.org/signing-key.pub")
            (sha256
             (base32
              "0j66nq1bxvbxf5n8q2py14sjbkn57my0mjwq7k1qm9ddghca7177")))
          (origin
            (method url-fetch)
            (uri "https://guix.bordeaux.inria.fr/signing-key.pub")
            (sha256
             (base32
              "056cv0vlqyacyhbmwr5651fzg1icyxbw61nkap7sd4j2x8qj7ila"))))))))))

(define (feature-sudoers-for-guix-deploy)
  (feature-custom-services
   #:feature-name-prefix 'sudoers-extra-for-guix-deploy
   #:system-services
   (list (simple-service 'sudoers-extra-for-guix-deploy
             (@ (rde system services admin) sudoers-service-type)
           (list (string-append %user " ALL= NOPASSWD: ALL"))))))


(define (script-from-template name template . args)
  "Return an executable script NAME made by formatting the TEMPLATE file with
ARGS, one per ~a; ARGS may be strings, file-like objects or gexps."
  (computed-file
   name
   #~(begin
       (use-modules (ice-9 textual-ports))
       (call-with-output-file #$output
         (lambda (port)
           (apply format port
                  (call-with-input-file #$template get-string-all)
                  (list #$@args))))
       (chmod #$output #o555))))

;; mount-k / umount-k: the ministry share cgdd.sevs (Windows K:) at ~/K.
;; Only reachable through the Windows hotspot NetworkManager profile
;; "NUM017627 2621", whose static routes and ipv4.dns-priority -10 live
;; in NM's keyfile.  sudo still asks for the password on this machine.
(define (feature-mount-k)
  (define bash (file-append (@ (gnu packages bash) bash) "/bin/bash"))
  (define coreutils (@ (gnu packages base) coreutils))

  (define (bin-path . packages)
    #~(string-join (map (lambda (dir) (string-append dir "/bin:" dir "/sbin"))
                        (list #$@packages))
                   ":"))

  (define mount-k-root
    (script-from-template
     "mount-k-root" (local-file "files/mount-k-root.in")
     bash (bin-path coreutils (@ (gnu packages samba) cifs-utils))))

  (define mount-k
    (script-from-template
     "mount-k" (local-file "files/mount-k.in")
     bash
     (bin-path coreutils
               (@ (gnu packages base) grep)
               (@ (gnu packages base) glibc)              ; getent
               (@ (gnu packages linux) iproute)
               (@ (gnu packages linux) util-linux)        ; mountpoint
               (@ (gnu packages password-utils) pass-age))
     mount-k-root))

  (define umount-k
    (script-from-template
     "umount-k" (local-file "files/umount-k.in")
     bash (bin-path (@ (gnu packages linux) util-linux))))

  (feature-custom-services
   #:feature-name-prefix 'mount-k
   #:home-services
   (list (simple-service 'mount-k-commands home-files-service-type
           `((".local/bin/mount-k" ,mount-k)
             (".local/bin/umount-k" ,umount-k))))))

;; Machine record and %current-machine
(define-record-type* <machine> machine make-machine
  machine?
  this-machine
  (name machine-name)                                    ; string
  (efi machine-efi)                                      ; file-system
  (encrypted-uuid-mapped machine-encrypted-uuid-mapped   ; maybe-uuid
                         (default #f))
  (btrfs-layout machine-btrfs-layout                     ; alist
                (default (root-impermanence-btrfs-layout)) (delayed))
  (architecture machine-architecture                     ; string
                (default "x86_64-linux"))
  (firmware machine-firmware                             ; list of packages
            (delayed)
            (default '()))
  (nvidia? machine-nvidia?                               ; boolean
           (default #f))
  (desktop? machine-desktop?                             ; boolean
            (default #f))
  (offload? machine-offload?                             ; boolean
            (default #f))
  (kernel-build-options machine-kernel-build-options     ; list of options
                        (default '()))
  ;; SSH key identifying the ssh daemon, found in /etc/ssh/ssh_host_ed25519_key.pub
  (ssh-host-key machine-ssh-host-key                     ; string
                (default #f))
  ;; SSH key used to connect between machines (as in ssh -i).
  (ssh-privkey-location machine-ssh-privkey-location     ; string
                        (default #f))
  (ssh-pubkey machine-ssh-pubkey                         ; string
              (default #f))
  ;; key to authentify archives, found in /etc/guix/signing-key.pub
  (guix-pubkey machine-guix-pubkey                         ; string
               (default #f)))

(define %machines
  (list
   (machine (name "20xwcto1ww")
            (efi "/dev/nvme0n1p1")
            (encrypted-uuid-mapped "9dbcac0f-e5bd-45fc-a7f2-5841c5ea71b9")
            (btrfs-layout (append '(;;(data . "/data")
                                    (nix . "/nix")
                                    (btrbk_snapshots . "/btrbk_snapshots")
                                    ;; Necessary for SSH authentication.
                                    (etc@childhurd . "/etc/childhurd"))
                                  root-impermanence-btrfs-layout
                                  home-impermanence-para-btrfs-layout))
            (desktop? #t)
            (offload? #f)
            (ssh-host-key "\
ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAID3dDHB5z2hr6ngtjj7TvXzbovUdhGzAODifATQdSJN5")
            (ssh-privkey-location
             (string-append "/home/" %user "/.local/share/ssh/id_ed25519"))
            (ssh-pubkey "\
ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJENtxo6OSdamVVqPlvwBrI5QLe4Wj4244cf51ubp/Uh")
            (guix-pubkey "\
E5DD64BC1FC283D096D6AD9E2049892130043C7DD38B79A49E169FC43D4CD937")
            (firmware
             (filter-map identity
                         (list
                          (or@ (nongnu packages linux) iwlwifi-firmware)
                          (or@ (nongnu packages linux) ibt-hw-firmware)))))
   (machine (name "2325k55")
            (efi "/dev/sda1")
            (encrypted-uuid-mapped "824f71bd-8709-4b8e-8fd6-deee7ad1e4f0")
            (btrfs-layout (cons* '(home . "/home") root-impermanence-btrfs-layout))
            (firmware (or (and=> (or@ (nongnu packages linux) iwlwifi-firmware)
                                 list)
                          '()))
            (desktop? #t)
            (offload? #f)
            (ssh-host-key "\
ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIM+hUmwvYmS8BC2HupASOnn88gLkeeZli7b+ji6Wz/M4")
            (ssh-privkey-location
             (string-append "/home/" %user "/.ssh/id_ed25519"))
            (ssh-pubkey "\
ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIPpGldYnfml+ffHz8EuYMUoHXivuhTKzkdUYcIP/f1Bk")
            (guix-pubkey "\
F69F31102C65DCE9CC25029F21D1D5DCC2CA312600F5A68A86F9CD6F0AAE90D0"))
   (machine (name "optiplex")
   ;; Might use r8169 module but it works fine without, use linux-libre then.
            (efi "/dev/sda1")
            (encrypted-uuid-mapped "07bfebe6-20b0-4bf4-ae82-f5ab790a1bf0")
            (btrfs-layout (cons* '(home . "/home") root-impermanence-btrfs-layout))
            (desktop? #f)
            (offload? #f)
            (ssh-host-key "\
ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIIQPKzYGxm2U7EpTRHDO2sKV8P+VPIkVayz/TRp2F4Pn")
            (ssh-privkey-location
             (string-append "/home/" %user "/.ssh/id_ed25519"))
            (ssh-pubkey "\
ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIL4eWCzw1QyKx2J5xvL5okysfIeFN6I+lCpUCTx5kUg0")
            (guix-pubkey "\
D4948F399C2E07238E6701F65F472D42AD86324C51D38A0FB48FA253D5A2F9AB"))))

(define %current-machine
  (make-parameter
   (let ((product-name-file "/sys/devices/virtual/dmi/id/product_name"))
     (if (file-exists? product-name-file)
         (let* ((raw-name (call-with-input-file product-name-file read-line))
                (name (string-downcase (car (string-split raw-name #\ )))))
           (or (find (lambda (in) (equal? name (machine-name in)))
                     %machines)
               (error
                (format #f "No machine matches '~a' product-name." name))))
         (error (string-append product-name-file " doesn't exist!"))))))


;;; Live systems.
(define my-installation-os
  (delay
    (begin
      (use-modules (rde features)
                   (rde features base)
                   (rde features keyboard)
                   (rde features system)
                   (rde features linux)
                   (gnu services networking)
                   (gnu system install)
                   (nongnu packages linux)
                   (rde packages)
                   (gnu services)
                   (guix-submodule channels))
      (rde-config-operating-system
       (rde-config
        (initial-os installation-os)
        (features
         (list
          (feature-keyboard
           #:keyboard-layout
           (keyboard-layout "fr" "," #:options '("caps:escape")))
          (feature-hidpi)
          (feature-kernel
           #:kernel linux
           #:firmware (or (and=> (or@ (nongnu packages linux) linux-firmware)
                                 list)
                          '()))
          (feature-base-packages
           #:system-packages
           (strings->packages "git" "zip" "unzip" "curl"
                              "exfat-utils" "fuse-exfat" "ntfs-3g"))
          (feature-custom-services
           #:feature-name-prefix 'live
           #:system-services
           (list
            (simple-service
             'channels-and-sources
             etc-service-type
             `(("guix/channels.scm"
                ,(scheme-file
                  "channels.scm"
                  `(list
                    ,@(map channel-instance->sexp*
                           (submodules-dir->channel-instances
                            "channels"
                            #:type '(branch . (or "origin/master" "origin/main")))))))))
            (service wpa-supplicant-service-type)
            (service network-manager-service-type)
            (service (@@ (gnu system install) cow-store-service-type) 'mooh!)))
          (feature-shepherd)
          (feature-base-services)
          (feature-more-substitutes))))))))

(when (string= (machine-name (%current-machine)) "20xwcto1ww")
  (use-modules (gnu packages emacs-xyz)
               (rde packages emacs-xyz)
               (contrib features age)
               (contrib features emacs-xyz)
               (contrib features task-runners)))


;; Privacy without GNUPG: currently using age with ssh and git commit signing. ;; TODO more details later.
;; Tip: sign outside git with ssh: `ssh-keygen -Y sign -n "file" -f /.ssh/id_ed25519_sk < "${file_to_sign}" > "${file_to_sign}.asc"'

(define %user-features
  (list
   (feature-user-info
    #:user-name %user
    #:full-name "Nicolas Graves"
    #:email "ngraves@ngraves.fr"
    #:user-initial-password-hash
    "$6$zds6yx8zRvS3Oo7L$yM0SRwidUNhq3bsaqpvbizCQKhpJWqr5eWtzOQJYzH5jshGygfGn/apoZL6zVXYc5Yr9/TguaCRu9Sk5lEyKE0"
    #:emacs-advanced-user? #t)
   (feature-keyboard
    #:keyboard-layout
    (keyboard-layout "fr" "," #:options '("caps:escape")))))


;;; Desktop management
(define (get-desktop-features)
  (define background
    (origin
      (method url-fetch)
      (uri "https://pour-un-reveil-ecologique.org/media/images/fond_pre.original.jpg")
      (file-name "fond_pre.jpg")
      (sha256 (base32 "03rn4fw9j31s7hl635q872hzxj4bj5m9hkjd4iqzl8z4lk0n9iiy"))))
  (list
   (feature-hidpi)
   (feature-guile-completion)
   (feature-gtk3
    #:cursor-theme (make-theme "Adwaita"
                               (@ (gnu packages gnome) adwaita-icon-theme)))
   (feature-wayland-cursor #:size 36)
   (feature-sway
    #:primary-wayland-compositor? #t
    #:xwayland? #f
    #:extra-config
    `((bindsym
       --to-code
       (;; ($mod+w exec chromium --remote-debugging-port=9222)
        ;; ($mod+Shift+w exec chromium --incognito --remote-debugging-port=9222)
        ($mod+Shift+m exec killall mpv)))

      ,@(append-map
         (lambda (previous-key key number)
           `((unbindsym ,(format #f "$mod+~a" previous-key))
             (unbindsym ,(format #f "$mod+Shift+~a" previous-key))
             (bindsym ,(format #f "$mod+~a" key)
                      workspace number ,number)
             (bindsym ,(format #f "$mod+Shift+~a" key)
                      move container to workspace number ,number)))
         (append (iota 9 1) '(0))
         '(ampersand
           eacute
           quotedbl
           apostrophe
           parenleft
           minus
           egrave
           underscore
           ccedilla
           agrave)
         (iota 10 1))

      (exec wlsunset -l 48.86 -L 2.35 -T 6500 -t 3000)

      (workspace_auto_back_and_forth yes)
      (focus_follows_mouse no)
      (smart_borders on)
      ;; $mod+minus is workspace 6 on AZERTY; use ² for the scratchpad.
      (bindsym --to-code $mod+Shift+twosuperior move scratchpad)
      (bindsym --to-code $mod+twosuperior scratchpad show)

      (title_align center)

      (output * bg ,background fill)

      (for_window "[app_id=\"^.*\"]" inhibit_idle fullscreen)
      (for_window "[app_id=\"wl-dmenu\"]" floating enable)

      (for_window
       "[title=\"^(?:Open|Save) (?:File|Folder|As).*\"]"
       floating enable, resize set width 70 ppt height 70 ppt)

      ;; (bindswitch --reload --locked lid:on exec /run/setuid-programs/swaylock)
      ;; (bindsym $mod+Shift+o ,#~"[floating]" kill)
      (input type:touchpad
             ;; TODO: Move it to feature-sway or feature-mouse?
             ( ;; (natural_scroll enabled)
              (tap enabled)))))
   (feature-kanshi
    #:extra-config
    `((output "\"Acer Technologies B226HQL LXYEE0118508\""
              alias $dock-external)
      (output "\"Philips Consumer Electronics Company PHL 243V7 UHB2233019298\""
              alias $right-external)
      (output "\"Philips Consumer Electronics Company PHL 243V7 0x000048D4\""
              alias $left-external)
      (output "\"Philips Consumer Electronics Company PHL 243V7 UHB2233017111\""
              alias $top-external)
      (output "\"Fujitsu Siemens Computers GmbH B22W-7 LED YV6W056492\""
              alias $fujitsu-external)
      ;; Must come before `docked', which matches any HDMI-A-1 display.
      (profile docked-hdmi-fujitsu
       ;; The B22W-7 is 1680x1050, not 1080p.  Keep it above the laptop panel.
       ((output $fujitsu-external enable mode "1680x1050@60Hz"
                position "0,0" scale 1)
        (output eDP-1 enable mode "3840x2400@60Hz"
                position "0,1050" scale 2)))
      (profile docked
       ;; HDMI-A-1 is above eDP-1.
      (output "\"Philips Consumer Electronics Company PHL 241V8 0x0000386B\""
              alias $philips-external)
       ((output HDMI-A-1 enable mode "1920x1080@60Hz"
                position "0,0" scale 1)
        (output eDP-1 enable mode "3840x2400@60Hz"
                position "0,1080" scale 2)))
      (profile docked-displayport
       ;; Keep the dock display above the laptop panel.
       ((output $dock-external enable mode "1920x1080@60Hz"
                position "0,0" scale 1)
        (output eDP-1 enable mode "3840x2400@60Hz"
                position "0,1080" scale 2)))
      (profile docked-top-displayport
       ;; Keep the external display above the laptop panel.
       ((output $top-external enable mode "1920x1080@60Hz"
                position "0,0" scale 1)
        (output eDP-1 enable mode "3840x2400@60Hz"
                position "0,1080" scale 2)))
      (profile docked-displayport-philips
       ;; Keep the dock display above the laptop panel, with the Philips
       ;; display to the right of the dock display.
       ((output $dock-external enable mode "1920x1080@60Hz"
                position "0,0" scale 1)
        (output $philips-external enable mode "1920x1080@60Hz"
                position "1920,0" scale 1)
        (output eDP-1 enable mode "3840x2400@60Hz"
                position "0,1080" scale 2)))
      (profile docked-dual-displayport
       ;; Match the displays by EDID identity because the dock's DP connector
       ;; names change depending on kernel probe and device creation order.
       ;; Keep the laptop panel below the left external display.
       ((output $left-external enable mode "1920x1080@60Hz"
                position "0,0" scale 1)
        (output $right-external enable mode "1920x1080@60Hz"
                position "1920,0" scale 1)
        (output eDP-1 enable mode "3840x2400@60Hz"
                position "0,1080" scale 2)))
      (profile mobile
       ((output eDP-1 enable mode "3840x2400@60Hz"
                position "0,0" scale 2)))))
   (feature-sway-screenshot
    #:screenshot-key 'F10)
   (feature-waybar
      (profile docked-triple-displayport
       ;; Same as docked-dual-displayport, with the extra Philips display to
       ;; the left of the two others.  The laptop panel is below the center
       ;; display.
       ((output $philips-external enable mode "1920x1080@60Hz"
                position "0,0" scale 1)
        (output $left-external enable mode "1920x1080@60Hz"
                position "1920,0" scale 1)
        (output $right-external enable mode "1920x1080@60Hz"
                position "3840,0" scale 1)
        (output eDP-1 enable mode "3840x2400@60Hz"
                position "1920,1080" scale 2)))
    #:waybar-modules
    (list
     ;; (waybar-sway-workspaces)
     ;; (waybar-sway-window)
     (waybar-tray)
     (waybar-idle-inhibitor)
     (waybar-microphone)
     (waybar-volume)
     (waybar-temperature)
     (waybar-sway-language)
     (waybar-battery #:intense? #f)
     (waybar-clock))
    #:base16-css
    (let* ((commit "d2f943b1abb9c9f295e4c6760b7bdfc2125171d2")
           (name "base16-default-dark.css"))
      (origin
        (method url-fetch)
        (uri
         (string-append
          "https://raw.githubusercontent.com/mnussbaum/base16-waybar/"
          commit "/colors/" name))
        (sha256
         (base32 "1dncxqgf7zsk39bbvrlnh89lsgr2fnvq5l50xvmpnibk764bz0jb")))))
   (feature-swayidle)
   (feature-swaylock
    #:swaylock (@ (gnu packages wm) swaylock-effects)
    #:extra-config
    `((clock)
      ,#~(string-append
          "image="
          #$(origin
              (method url-fetch)
              (uri "https://pour-un-reveil-ecologique.org/media/images/fond_lock_pre.original.jpg")
              (file-name "fond_lock_pre.jpg")
              (sha256
               (base32 "1cyvaj0yvy6zvzy9yf1z6i629rwjcq3dni01phb599sp4n2cpa8g"))))))
   (feature-swaynotificationcenter)
   ;; Non WM-related features.
   (feature-backlight #:step 5)
   (feature-pipewire)
   (feature-mpv)
   (feature-imv)
   (feature-libreoffice)))


;;; Mail
(define %mail-list
  (let ((passdir (string-append cwd "/files/pass")))
    (cons*
     "ngraves@ngraves.fr"  ; ensuring primary_email
     (delete "ngraves@ngraves.fr"
             (map (lambda file
                    (string-drop
                     (string-drop-right (car file) (string-length ".age"))
                     (+ 1 (string-length passdir))))
                  (find-files passdir "@[-a-z\\.]+\\.[a-z]{2,3}\\.age$"))))))

(define (id->type id)
  (cond
   ((string=? id "ngmx") 'gmx-fr)
   ((string=? id "ngmail") 'gmail)
   ((string=? id "nngraves") 'ovh)
   (else #f)))

(define (user->id user)
  (string-append
   (string-take user 1)
   (car (string-split (car (cdr (string-split user #\@))) #\.))))

(define* (single-mail-acc user)
  "Make a simple mail-account with ovh type by default."
  (and-let* ((id_ (user->id user))
             (type (id->type id_)))
    (mail-account
     (id (string->symbol id_))
     (fqda user)
     (type type)
     (pass-cmd (string-append "passage show " user " | head -1")))))

(define* (mail-lst id fqda urls)
  "Make a simple mailing-list."
  (mailing-list
   (id   id)
   (fqda fqda)
   (config (l2md-repo
            (name (symbol->string id))
            (urls urls)))))

(define %mail-features
  (delay
    (list
     (feature-mail-settings
      #:mail-accounts
      (filter-map single-mail-acc %mail-list)
      #:mail-directory-fn (const (string-append (getenv "XDG_STATE_HOME") "/mail"))
      #:mailing-lists (list (mail-lst 'guix-devel "guix-devel@gnu.org"
                                      '("https://yhetil.org/guix-devel/0"))
                            (mail-lst 'guix-bugs "guix-bugs@gnu.org"
                                      '("https://yhetil.org/guix-bugs/0"))
                            (mail-lst 'guix-patches "guix-patches@gnu.org"
                                      '("https://yhetil.org/guix-patches/1"))))
     (feature-msmtp)
     (feature-isync
      #:mail-account-ids
      (append-map
       (lambda (x) (list (string->symbol (user->id x)))) %mail-list)
      #:isync-verbose #t)
     (feature-notmuch)
     (feature-l2md)
     (feature-emacs-piem
      #:piem-inboxes `(("rde-devel"
                        :url "https://lists.sr.ht/~abcdw/rde-devel"
                        :address "~abcdw/rde-devel@lists.sr.ht"
                        :coderepo (,(string-append (getcwd) "/channels/rde/")
                                   "~/projects/src/emacs-arei/"
                                   "~/projects/src/guile-ares-rs/"))
                       ("guix-patches"
                        :url "https://yhetil.org/guix-patches/"
                        :address "guix-patches@gnu.org"
                        :coderepo ,(string-append (getcwd) "/channels/rde/")))))))


;;; SSH
(define private-key
  (find-home "~/.local/share/ssh/id_encrypt"))

;; Maybe there a better way to send the pipe into a guix shell with all three
;; packages given with (specifications->manifest)
(define* (package-get-file store package
                           #:optional file
                           #:key (output "out") (system (%current-system)))
  "Return the absolute file name of FILE within the OUTPUT directory of
PACKAGE for SYSTEM.  When FILE is omitted, return the name of the OUTPUT
directory of PACKAGE for SYSTEM.

This procedure builds upon package-file and package-output, but _does_ build
PACKAGE when it's not available in the store.  Note that this procedure calls
`package-derivation', which is costly."
  (let* ((drv (package-derivation store package system))
         (out (derivation->output-path drv output))
         (result (and file (string-append out file))))
    (unless (directory-exists? out)
      (build-derivations store (list drv)))
    (or (and (file-exists? result) result) out)))

(define (ssh-config id)
  (let* ((age
          (with-store store
            (package-get-file
             store (@ (gnu packages golang-crypto) age) "/bin/age")))
         (passage
          (with-store store
            (package-get-file
             store (@ (gnu packages password-utils) pass-age) "/bin/passage")))
         (env
          (with-store store
            (package-get-file
             store (@ (gnu packages base) coreutils-minimal) "/bin/env")))
         (port
          (open-input-pipe
           (string-append
            env " -S"
            " PASSAGE_AGE=" age
            " PASSAGE_DIR=" (string-append cwd "/files/pass")
            " PASSAGE_IDENTITIES_FILE=" private-key
            " PASSAGE_RECIPIENTS_FILE=" private-key ".pub "
            passage " show ssh/ssh_" id " 2>/dev/null")))
         (key (read-line port))
         (alist (recutils->alist port)))
    (close-pipe port)
    (ssh-host
     (host id)
     (options
      `((hostname . ,(assoc-ref alist "URI"))
        (identity-file . ,(string-append "~/.local/share/ssh/" key))
        (port . ,(and=> (assoc-ref alist "Port") string->number))
        (user . ,(assoc-ref alist "Username")))))))

(define (get-ssh-feature)
  (feature-ssh
   #:ssh-agent? #t
   #:ssh-configuration
   (home-ssh-configuration
    (package (@ (gnu packages ssh) openssh-sans-x))
    (user-known-hosts-file
     (list (find-home "~/.local/share/ssh/known_hosts")))
    (toplevel-options
     '((include . "~/.cache/snakemake-guix-openstack/ssh_config")))
    (default-host "*")
    (default-options
      '((address-family . "inet"))))
   #:ssh-add-keys
   (list (find-home "~/.local/share/ssh/id_sign"))))


;;; Emacs
;; TODO Find a way to clarify current organization with much less text, more code.
;; PARA method (https://fortelabs.com/blog/para/) with directories spheres/resources/projects/archives.
;;             with resources managed with: see ./hooks/git-biblio-prepare-commit-msg
(use-modules (rde build))

(define %org-agenda-custom-commands
  ''(("ca" "Custom: Agenda TODO [#A] items"
      ((org-ql-block '(and (todo "TODO")
                           (priority "A"))
                     ((org-ql-block-header "TODO : High-priority")))))
     ("ct" "Custom: Agenda TODO items"
      ((org-ql-block '(todo "TODO")
                     ((org-ql-block-header "TODO : All items")))))))

(define (slurp-sexps file)
  "Read FILE and return its contents as a list of S-expressions."
  (call-with-input-file file
    (lambda (port)
      (let loop ((acc '()))
        (let ((form (read port)))
          (if (eof-object? form)
              (reverse acc)
              (loop (cons form acc))))))))

(define %extra-init-el
  `(;; Use RDE style.
    (let ((rde-class (dir-locals-read-from-dir
                      ,(string-append cwd "/channels/rde"))))
      (dir-locals-set-directory-class ,cwd rde-class)
      (dir-locals-set-class-variables
       (intern ,cwd)
       '((nil
          . ((eval
              . (progn
                 (unless (boundp 'geiser-guile-load-path)
                   (defvar geiser-guile-load-path '()))
                 (make-local-variable 'geiser-guile-load-path)
                 (mapc
                  (lambda (channel)
                    (add-to-list
                     'geiser-guile-load-path
                     (concat ,(string-append cwd "/channels/") channel)))
                  (list "guix" "nonguix" "odf-dsfr" "rde"))))))))
      (dir-locals-set-directory-class ,cwd (intern ,cwd)))

    (defun format-xml ()
      "Format XML files using libxml2."
      (interactive)
      (shell-command-on-region
       1 (point-max)
       ,(file-append (@(gnu packages xml) libxml2) "/bin/xmllint --format -")
       (current-buffer) t))
    ;; clocking
    (setq org-clock-persist 'history)
    (org-clock-persistence-insinuate)
    (setq
     org-clock-persist-file
     (concat (or (getenv "XDG_CACHE_HOME") "~/.cache")
             "/emacs/org-clock-save.el"))
    ;; clocking in the task when setting a timer on a task
    (add-hook 'org-timer-set-hook 'org-clock-in)

    ;; html email and elfeed
    (setq shr-current-font "Iosevka")

    ;; help in learning keybindings
    (global-set-key (kbd "s-?") (lambda () (interactive) (embark-bindings t)))

    ;; fast smartparens toggle
    (global-set-key (kbd "s-)") 'smartparens-strict-mode)

    ;; don't save command-history, can be very big and not that useful
    (with-eval-after-load 'savehist
      (add-to-list 'savehist-ignored-variables 'command-history))

    ;; bibliography
    (setopt citar-library-file-extensions '("pdf.lz" "pdf" "docx.lz"))
    (setopt citadel-resources-directory "~/resources")
    (setopt citadel-dois-file "dois.txt")
    (setopt citadel-gen-bib-file "gen.bib")

    ;; Functions we'd rather define in their own file.
    ,@(slurp-sexps (string-append cwd "/configuration.el"))))

(define %additional-elisp-packages
  (cons*
   (let ((commit "12c5845efc95950b73498fcec3b1443c66742759")
         (revision "1"))
     (package
       (name "emacs-citadel")
       (version (git-version "0.0.0" revision commit))
       (home-page "https://codeberg.org/nicolas-graves/citadel")
       (source
        (origin
          (method git-fetch)
          (uri (git-reference
                (url home-page)
                (commit commit)))
          (file-name (git-file-name name version))
          (sha256
           (base32
            "0byvy34j3zjcdivnl2qbg3mp9ig5zw1hp7fbmp5rl51vampxk98k"))))
       (build-system (@ (guix build-system emacs) emacs-build-system))
       (propagated-inputs (list emacs-parsebib))
       (synopsis "Zotero in Emacs without Zotero")
       (description synopsis)
       (license (@ (guix licenses) gpl3+))))
   ;; (let ((commit "24164db7c323488fabd72d5f725254721f309573")
   ;;       (revision "0"))
   ;;   (package
   ;;     (inherit (@(nongnu packages emacs) emacs-org-roam-ui))
   ;;     (name "emacs-org-roam-ui")
   ;;     (version (git-version "0" revision commit))
   ;;     (source
   ;;      (origin
   ;;        (method git-fetch)
   ;;        (uri (git-reference
   ;;              (url "https://github.com/org-roam/org-roam-ui")
   ;;              (commit commit)))
   ;;        (file-name (git-file-name name version))
   ;;        (sha256
   ;;         (base32
   ;;          "1jfplgmx6gxgyzlc358q94l252970kvxnig12zrim2fa27lzmpyj"))))))
   ;; (@ (nrepl-python-channel) nrepl-python)
   (strings->packages
    ;; "emacs-borg"
    "emacs-forge"
    "emacs-jsonrpc"
    ;; "emacs-magit-stgit"
    "emacs-mcp-server"
    "emacs-persid"
    ;; "emacs-parseedn"
    ;;"emacs-hl-todo"
    "emacs-claude-code-ide"
    "emacs-consult-dir"
    "emacs-consult-org-roam"
    "emacs-restart-emacs"
    "emacs-csv-mode"
    "emacs-org-glossary"
    "emacs-org-present"
    ;; "emacs-macrostep"
    "emacs-ibrowse"
    "emacs-link-hint"
    ;; "emacs-forge"
    "emacs-emojify"
    "emacs-wgrep"
    ;; "emacs-flycheck-package"
    "emacs-consult-recoll"
    "emacs-vulpea-para"
    "emacs-vulpea-retrieve"
    "emacs-shackle"
    "emacs-agent-shell"
    "emacs-combobulate"
    "emacs-org-pomodoro")))

(define (get-emacs-features)
  (append
   (list
    (feature-emacs
     ;; The validated development snapshot now owns the conventional `server'
     ;; endpoint through home-emacs-adoption-service-type below.  Keeping this
     ;; false prevents the retired Emacs 30 daemon from competing for it.
     #:emacs-server-mode? #f
     #:default-application-launcher? #t)
    (feature
     (name 'emacs-custom)
     (home-services-getter
      (const
       (list
        (simple-service
         'emacs-extensions
         home-emacs-service-type
         (home-emacs-extension
          (init-el %extra-init-el)
          (elisp-packages %additional-elisp-packages)))))))
    (feature-emacs-message)
    (feature-emacs-appearance)
    (feature-emacs-modus-themes
     #:deuteranopia? #f)
    (feature-emacs-completion)
    (feature-emacs-corfu)
    (feature-emacs-vertico)
    (feature-emacs-pdf-tools)
    (feature-emacs-devdocs)
    (feature-emacs-dape)
    (feature-emacs-nov-el)
    (feature-emacs-comint)
    (feature-emacs-webpaste)
    (feature-emacs-help)
    (feature-emacs-all-the-icons)
    (feature-emacs-debbugs)
    (feature-emacs-flymake)
    (feature-emacs-xref)
    (feature-emacs-info)
    (feature-emacs-spelling
     #:spelling-program (@ (gnu packages hunspell) hunspell)
     #:spelling-dictionaries (strings->packages
                              "hunspell-dict-en"
                              "hunspell-dict-fr"))

    (feature-emacs-tramp)
    ;; I lost the work on emacs-dirvish...
    ;;(feature-emacs-dirvish
    ;; #:attributes '(file-size))
    (feature-emacs-eshell)
    (feature-emacs-eat)
    (feature-emacs-monocle
     #:olivetti-body-width 120)

    ;; (feature-emacs-telega)
    (feature-emacs-git)
    (feature-emacs-org
     #:org-directory (find-home "~")
     #:org-todo-keywords
     '((sequence "TODO(t)" "NEXT(n)" "|" "DONE(d!)")
       (sequence "DROP(D)" "|" "HOLD(h)")) ; waiting for someone to be ationable again
     #:org-tag-alist
     '((:startgroup)
       ;; Put mutually exclusive tags here
       (:endgroup)
       ("@home" . ?H)
       ("@freesoftware" . ?F)
       ("@work" . ?W)
       ("batch" . ?b) ; batchable task
       ("manage" . ?m) ; I'm responsible for the rythm of others
       ("organize" . ?o) ; better organization
       ("followup" . ?f))) ; someone is waiting on me to follow up

    (feature-emacs-org-agenda
     #:org-agenda-appt? #t
     #:org-agenda-custom-commands %org-agenda-custom-commands
     #:org-agenda-files
     ;; TODO This file is not guaranteed to exist, we probably should add an
     ;; activation service in RDE.
     (string-append "/home/" %user "/.cache/emacs/org-agenda-files"))
    (feature-emacs-smartparens #:show-smartparens? #t)
    (feature-emacs-eglot
     #:emacs-consult-eglot
     (@ (growl-at packages) emacs-consult-eglot-with-code-actions))
    ;; (feature-emacs-geiser)
    (feature-emacs-graphviz)
    (feature-emacs-guix)
    (feature-emacs-tempel #:default-templates? #t)

    (feature-emacs-meow)
    (feature-emacs-undo-fu-session)
    (feature-emacs-elfeed #:elfeed-org-files '("~/resources/feeds.org"))
    (feature-emacs-org-ql)
    (feature-emacs-org-agenda-files-track)
    (feature-emacs-org-dailies
     #:org-dailies-directory "~/spheres/life/journal/"
     #:org-roam-dailies? #f)
    (feature-emacs-org-roam
     #:org-roam-directory "~/resources/roam/"
     #:org-roam-capture-templates  ;resource template is provided by citar
     '(("m" "main" plain "%?"
        :if-new (file+head "main/${slug}.org" "#+title: ${title}\n")
        :immediate-finish t
        :unnarrowed t)))
    (feature-emacs-vulpea
     #:vulpea-directories (list "~/resources/roam/"))

    (feature-emacs-citation
     #:citar-library-paths (list "~/resources/files/library")
     #:citar-notes-paths (list "~/resources/roam/references")
     #:citar-default-template
     ''(:file-name "~/resources/roam/references/${citekey}.org")
     #:global-bibliography (list "~/resources/biblio.bib" "~/resources/gen.bib"))

    (feature-go)

    (feature-emacs-elisp)
    (feature-emacs-power-menu)
    (feature-emacs-shell)
    (feature-vterm)
    (feature-ghostty))
   (let* ((commit "1270f2581e47b97aa3c3b7eecfe3dc65bd24c412")
          (revision "4")
          (emacs-arei
           (package
             (inherit (@ (rde packages emacs-xyz) emacs-arei-latest))
             (name "emacs-arei")
             (version (git-version "0.9.6" revision commit))
             (source
              (origin
                (inherit (package-source emacs-arei))
                (uri (git-reference
                       (url "https://git.sr.ht/~abcdw/emacs-arei")
                       (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "1xqhqibvf6d8ql3hl5l486wgy76m8z0a2ix28phbkn2jj4c79kkl")))))))
     (list (feature-guile #:emacs-arei emacs-arei
                          #:guile-ares-rs (@ (gnu packages guile-xyz) guile-ares-rs))
           (feature-python
            #:emacs-arei-python
            ((package-input-rewriting/spec
              `(("emacs-arei" . ,(const emacs-arei))))
             emacs-arei-python))))
   (list (feature-emacs-project))))


;;; Main features
(use-modules (gnu services ssh)
             (gnu packages emacs)
             )

(define (emacs-append-text-action emacs)
  "Return a watcher callback that appends ` a' to PATH's Emacs buffer.
The buffer is deliberately left modified: its next manual save triggers the
watcher again, making the example recursive but user-paced."
  #~(lambda (path)
      (let* ((expression
              (format #f
                      "(let ((buffer (find-file-noselect ~s)))
                         (with-current-buffer buffer
                           (goto-char (point-max))
                           (insert \" a\")
                           (set-buffer-modified-p t)
                           (buffer-string)))"
                      path))
             (status
              (system* #$(file-append emacs "/bin/emacsclient")
                       "--alternate-editor=false"
                       "--eval" expression)))
        (unless (zero? status)
          (error "emacsclient append callback failed" status path)))))

(define %base-features
  (append
   (list
    (feature
     (name 'eduroam)
     (home-services-getter
      (const
       (list
        (simple-service 'eduroam-provisioning
                        home-files-service-type
                        `((".local/bin/provision-eduroam"
                           ,(local-file "files/provision-eduroam")))))))
     (system-services-getter
      (const
       (list
        (simple-service
         'upjv-eduroam-installer
         etc-service-type
         `(("eduroam/install-upjv-eduroam"
            ,(local-file "files/install-upjv-eduroam"))))
        (simple-service
         'upjv-eduroam-provisioning
         (@ (gnu services) activation-service-type)
         #~(let ((status (system* "/bin/sh"
                                 #$(local-file "files/install-upjv-eduroam"))))
             (unless (zero? status)
               (error "failed to provision UPJV eduroam" status))))))))
    (feature-codegraph)
    (feature-rtk)
    ;; GitLab token (scope api) in passage, read at each glab call.
    (feature-glab
     #:token-command (list (file-append (specification->package "pass-age")
                                        "/bin/passage")
                           "show" "gitlab/glab-token"))
    (feature-shepherd)
    (feature-shepherd-mcp)
    (feature-shepherd-nrepl
     #:guile-ares-shepherd (@ (growl-at packages) guile-ares-shepherd))
    ;; Must match whatever package feature-emacs resolves to
    ;; (rde's %default-emacs-package, emacs-pgtk, since feature-emacs is
    ;; called below with no #:emacs override): emacs-mcp-server's daemon
    ;; execs bin/emacs's wrapper, which re-execs itself with a bare
    ;; basename argv[0], so Emacs falls back to a PATH search for its own
    ;; install directory and must find the same package there.
    (feature-emacs-mcp-server #:emacs emacs-pgtk)
    (feature-live-reload
     #:name 'recursive-emacs-text
     #:root (string-append cwd "/examples/emacs-hot-reload")
     #:extensions '(".txt")
     #:on-change (emacs-append-text-action emacs-pgtk)
     #:requirements '(emacs)
     #:auto-start? #f)
    (feature-emacs-guile-ares-lsp
     #:lint-checkers '("cve" "input-labels" "refresh"))
    ;; XXX: This should probably not be here but in get-desktop-services.
    ;; Since it contains basic things like elogind, I'm not sure we
    ;; can actually avoid to pass that there.
    (feature-desktop-services)
    (feature-networking #:mdns? #t)
    (feature-fonts
     #:default-font-size 14
     #:extra-font-packages
     (cons* font-gnu-unifont font-liberation
            (or (and=> (or@ (odf-dsfr packages fonts) font-marianne)
                       list)
                '())))

    (feature-foot
     #:primary-paste-override? #t
     #:default-terminal? #f
     #:backup-terminal? #t)
    (feature-zsh
     #:enable-zsh-autosuggestions? #t
     #:zshenv
     '("if [ -f ~/.guix-home/profile/etc/profile ]; then . ~/.guix-home/profile/etc/profile; fi"))
    (feature-bash)
    ;; (feature-transmission)

    (feature-compile)
    (feature-direnv)
    (feature-custom-services
     #:feature-name-prefix 'home-bin
     #:home-services
     (list
      (simple-service
          'add-local-bin-to-path
          home-environment-variables-service-type
        `(("PATH" . "$HOME/.local/bin:$PATH")))
      ;; Keep the general Recoll index used by vulpea-retrieve (mail
      ;; accounts, journal, documents) up to date; runs are incremental.
      (simple-service
          'recoll-general-index
          (@ (gnu home services mcron) home-mcron-service-type)
        (list #~(job '(next-minute-from (next-hour) '(20))
                     (lambda ()
                       (system* "recollindex" "-c"
                                (string-append
                                 (getenv "HOME")
                                 "/.local/var/lib/retrieve/recoll-general"))))))
      ;; The previous Home generation remains the one-command rollback path.
      (service home-emacs-development-service-type)
      (service home-emacs-adoption-service-type)
      (service home-emacs-live-controller-service-type)))
    (feature-base-packages
     #:home-packages
     (strings->packages
      "rsync" "zip"  ; documents
      "recutils" "curl" "jq" "htop" ; utils
      "btrbk" ; snapshot btrfs subvolumes
      "atool" "unzip" ; provides generic extract tool aunpack
      "python-snakemake-contracts"
      "python-snakemake-contracts-wrapper"
      "node" "codex" "bubblewrap" ; codex-related
      "tree-sitter-guix"
      ))
    ;; This helps me when both XDG_BASE_DIRS and xdg-container are
    ;; not enough.
    ((make-pam-hooks-feature 'xdg-activate-on-login)
     #:on-login
     (program-file
      "xdg-activate-on-login"
      #~(let* ((user (getenv "USER"))
               (pw (getpw user))
               (home (passwd:dir pw))
               (cache (string-append home "/.cache")))

          (define (symlink-cache->home name)
            (symlink (string-append cache "/" name)
                     (string-append home "/." name)))

          (symlink-cache->home "claude")
          (symlink-cache->home "codex")
          (symlink-cache->home "headroom")))))))

(define (get-main-features)
  (append
   (match (machine-name (%current-machine))
     ("20xwcto1ww"
      (list
       (feature-custom-services
        #:feature-name-prefix 'cups
        #:system-services
        (list (service (@ (gnu services cups) cups-service-type))))
       (feature-docker)
       ;; (feature-podman)

       (feature-bluetooth)
       ;; (feature-transmission)
       ;; (feature-ledger)
       (and=> (or@ (snakemake-guix features) feature-snakemake)
              (cut apply <>
                   (list
                    #:snakemake-plugins
                    (list (@ (snakemake-guix packages)
                             python-snakemake-software-deployment-plugin-guix)
                          ))))
       (feature-markdown)
       (feature-task-spooler)
       (feature-ast-grep
        #:ast-grep (@ (gnu packages rust-apps) ast-grep)
        #:tree-sitter-grammars
        (list (ast-grep-ts-grammar
               #:grammar (@ (growl-at packages) tree-sitter-guix)
               #:extensions '("scm"))))

       (feature-tex)
       ;; (feature-yt-dlp)

       (feature-qemu #:emulate-other-archs '("aarch64" "riscv64"))
       (let ((base-os (@ (gnu services virtualization) %hurd-vm-operating-system))
             (identity-file (machine-ssh-privkey-location (%current-machine))))
         (feature-custom-services
          #:feature-name-prefix 'childhurd
          #:system-services
          (list (service
                 (@ (gnu services virtualization) hurd-vm-service-type)
                 ((@ (gnu services virtualization) hurd-vm-configuration)
                  (os (operating-system
                        (inherit base-os)
                        (kernel-arguments (list "noide"))
                        (services
                         (append
                          (operating-system-user-services base-os)
                          (list
                           (simple-service 'openssh-authorize-key
                               openssh-service-type
                             `(("root"
                                ,(local-file
                                  (string-append identity-file ".pub"))))))))))
                  (type 'hurd64-qcow2)
                  (disk-size (* 20000 (expt 2 20)))
                  (memory-size (* 16 1024)))))
          #:home-services
          (list (simple-service 'childhurd-ssh home-ssh-service-type
                  (home-ssh-extension
                   (extra-config
                    (list
                     (ssh-host
                      (host "childhurd")
                      (options
                       `((hostname . "localhost")
                         (port . 10022)
                         (stricthostkeychecking . "no")
                         (identity-file . ,identity-file)))))))))))


       (feature-tmux)
       ;; (feature-ungoogled-chromium #:default-browser? #t)
       (let ((firefox-container
              (xdg-container
               (name "firefox")
               (wrap-package (@ (nongnu packages mozilla) firefox))
               (run "firefox")
               (shared #~((bash-var-substitute
                           "$XDG_DATA_HOME/mozilla=$XDG_CONFIG_HOME/mozilla")
                          (bash-var-substitute
                           "$XDG_DATA_HOME/downloads=$HOME/Downloads")))
               (exposed #~((bash-var-substitute "$HOME/.local")
                           "/dev/bus/usb" ; YubiKey
                           "/dev/video0" ; webcam
                           "/dev/snd"))   ; microphone
               (preserved-env '(;; "^GTK_DATA_PREFIX$"
                                "^MOZ_ENABLE_WAYLAND$")))))
         (feature-librewolf
          #:browser (hidden-package
                     ;; (@ (nongnu packages mozilla) firefox)
                     (xdg-container->package firefox-container))))

       (feature-custom-services
        #:feature-name-prefix 'nix
        #:home-services
        (list
         (simple-service 'nix.conf home-xdg-configuration-files-service-type
           `(("nix/nix.conf"
              ,(plain-file "nix.conf"
                           "experimental-features = nix-command flakes"))))
         (simple-service 'nix-claude-wrapper home-profile-service-type
           (list
            (package
              (name "nix-claude")
              (version "1.0.0")
              (source #f)
              (build-system (@ (guix build-system trivial) trivial-build-system))
              (inputs (list (@ (gnu packages bash) bash)))
              (arguments
               (list
                #:modules '((guix build utils))
                #:builder
                #~(begin
                    (use-modules (guix build utils))
                    (let* ((claude (string-append (assoc-ref %outputs "out") "/bin/claude")))
                      (mkdir-p (dirname claude))
                      (call-with-output-file claude
                        (lambda (port)
                          (format port "#!~a~%nix run github:ryoppippi/nix-claude-code -- \"$@\"~%"
                                  (string-append (assoc-ref %build-inputs "bash") "/bin/bash"))))
                      (chmod claude #o755)))))
              (home-page "https://github.com/ryoppippi/nix-claude-code")
              (synopsis "Wrapper for nix claude")
              (description "A wrapper script that nix runs claude and forwards all arguments.")
              (license #f)))))
        #:system-services
        (list (service (@ (gnu services nix) nix-service-type))
              ))

       (feature-base-packages
        #:home-packages
        (cons*
         (@ (gnu packages version-control) git-lfs)
         (@ (gnu packages version-control) lfs-s3)
         ;; (@ (rde packages rust-xyz) rbw-with-ssh)
         (@ (gnu packages gnupg) pinentry-qt)
         (gexp-input (@ (gnu packages search) recoll-cli) "python")
         ;; (@ (claude-desktop-package) claude-desktop-container)
         (strings->packages
          "recoll-cli"
          "hicolor-icon-theme" "adwaita-icon-theme" ; themes
          "alsa-utils"  ; sound
          "wev" "wlsunset" "cage"  ; wayland
          "ccls"
          ;; "gnu-standards"  ; manual
          ;; "nerd-dictation-sox-wtype"
          ;; "task-spooler"
          ;; "texlive-beamer"
          ;; "texlive-scheme-full"
          ;; "go-github-com-mark3labs-mcp-filesystem-server"
          ;; "mumble"
          )))))
     ("2325k55"
      (append
       (list (feature-librewolf
              #:browser (@ (nongnu packages mozilla) firefox))
             (feature-custom-services
              #:feature-name-prefix 'nix
              #:system-services
              (list (service (@ (gnu services nix) nix-service-type)))))))
     (_
      (list)))
   (list

    (feature-git
     #:sign-commits? #t
     #:git-sign-key
     "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAINd9BmbuU3HS6pbCzCe1IZGxaHHDJERXpQRZZiRkfL3a"
     #:git-send-email? #t)

    (feature-xdg
     #:xdg-user-directories-configuration
     (home-xdg-user-directories-configuration
      (download "~/.local/share/downloads")
      (videos "~/archives/videos")
      (music "~/archives/music")
      (pictures "~/archives/img")
      (documents "~/resources")
      (desktop "~")
      (publicshare "~")
      (templates "~"))))))


;;; Machine helpers
(define root-impermanence-btrfs-layout
  '((gnu@store  . "/gnu/store")
    (var@guix  . "/var/guix")
    (var@log  . "/var/log")
    (var@lib  . "/var/lib")
    (boot . "/boot")
    (etc@guix . "/etc/guix")     ; Necessary to sign and share store artifacts.
    (etc@NetworkManager . "/etc/NetworkManager")
    (etc@ssh . "/etc/ssh")))            ; Necessary for SSH daemon.

(define home-impermanence-para-btrfs-layout
  (append-map
   (lambda (subvol)
     (list
      (cons (string->symbol
             (if (string-prefix? "." subvol)
                 (string-drop subvol 1)
                 subvol))
            (string-append "/home/" %user "/" subvol))))
   '("projects" "spheres" "resources" "archives" ".local" ".cache")))

(define (machine-root-impermanence? machine)
  (not (assoc 'root (machine-btrfs-layout machine))))

(define (machine-home-impermanence? machine)
  (not (assoc 'home (machine-btrfs-layout machine))))

(define (get-mapped-device)
  (let ((uuid (bytevector->uuid
               (string->uuid (machine-encrypted-uuid-mapped (%current-machine))))))
    (and (uuid? uuid)
         (mapped-device
           (source uuid)
           (targets (list "enc"))
           (type luks-device-mapping)))))

(define (get-root-fs)
  (file-system
    (mount-point "/")
    (type (if (machine-root-impermanence? (%current-machine))
              "tmpfs"
              "btrfs"))
    (device (if (machine-root-impermanence? (%current-machine))
                "none"
                "/dev/mapper/enc"))
    (needed-for-boot? #t)
    (check? #f)))

(define (get-home-fs)
  (if (machine-home-impermanence? (%current-machine))
      (file-system
        (mount-point (string-append "/home/" %user))
        (type "tmpfs")
        (device "none")
        ;; User should have dir ownership.
        (options "uid=1000,gid=998,mode=0755")
        (dependencies (or (and=> (get-mapped-device) list) '())))
      (file-system
        (mount-point "/home")
        (type "btrfs")
        (device "/dev/mapper/enc")
        (options "autodefrag,compress=zstd,subvol=home")
        (dependencies (or (and=> (get-mapped-device) list) '())))))

(define get-btrfs-file-system
  (match-lambda
    ((subvol . mount-point)
     (file-system
       (type "btrfs")
       (device "/dev/mapper/enc")
       (mount-point mount-point)
       (options
        (format #f "~asubvol=~a"
                (if (string=? "/swap" mount-point)
                    "nodatacow,nodatasum,compress=no,"
                    "autodefrag,compress=zstd,")
                subvol))
       (needed-for-boot? (member mount-point
                                 '("/gnu/store" "/boot" "/var/guix")))
       (dependencies (append (or (and=> (get-mapped-device) list) '())
                             (if (not (machine-root-impermanence? (%current-machine)))
                                 (list (get-root-fs))
                                 '())
                             (if (and (not (machine-home-impermanence? (%current-machine)))
                                      (string-prefix? "/home/" mount-point))
                                 (list (get-home-fs))
                                 '())))))))

(define (get-swap-fs)
  (get-btrfs-file-system '(swap . "/swap")))

(define (get-btrfs-file-systems)
  (append
   (list (get-root-fs))
   (if (machine-home-impermanence? (%current-machine))
       (list (get-home-fs))
       '())
   (map get-btrfs-file-system
        (machine-btrfs-layout (%current-machine)))
   (list (file-system
           (mount-point "/boot/efi")
           (type "vfat")
           (device (machine-efi (%current-machine)))
           (needed-for-boot? #t))
         (get-swap-fs))))

(define (machine->build-machine-gexp target-machine)
  (unless (machine-guix-pubkey target-machine)
    (error (format #f "A guix public key is necessary to offload on '~a'."
                   (machine-name target-machine))))
  #~(build-machine
     (name #$(string-append (machine-name target-machine) ".local"))
     (systems (list #$(machine-architecture target-machine)))
     (user #$%user)
     (host-key #$(machine-ssh-host-key target-machine))
     (private-key #$(machine-ssh-privkey-location (%current-machine)))))

(define (machine->guix-pubkey target-machine)
  (plain-file
   (string-append (machine-name target-machine) "signing-key.pub")
   (format #f "\
(public-key
 (ecc
  (curve Ed25519)
  (q #~a#)))"
           (machine-guix-pubkey target-machine))))

(define machine->ssh-host
  (lambda (target-machine)
    (ssh-host
     (host (string-append (machine-name target-machine) ".local"))
     (options
      `((identity-file . ,(machine-ssh-privkey-location (%current-machine))))))))

(define* (get-deployable-machine target-machine-name
                                 #:key (integrate-he-in-os? #t))
  (let* ((this-machine (%current-machine))
         (target-machine
          (find (lambda (in)
                  (equal? (machine-name in) target-machine-name))
                %machines)))
    (parameterize ((%current-machine target-machine))
      ((@ (gnu machine ssh) machine)
       (operating-system (rde-config-operating-system
                          (get-config
                           #:integrate-he-in-os? integrate-he-in-os?)))
       (environment (@ (gnu machine ssh) managed-host-environment-type))
       (configuration
        (machine-ssh-configuration
          (host-name (string-append target-machine-name ".local"))
          (host-key (machine-ssh-host-key target-machine))
          (system "x86_64-linux")
          (user %user)
          (identity (machine-ssh-privkey-location this-machine))
          (allow-downgrades? #t)))))))

(define* (get-machine-features #:optional (machine (%current-machine)))
  (let* ((btrfs-file-systems (get-btrfs-file-systems))
         (user-file-systems btrfs-file-systems
                            (partition
                             (lambda (fs)
                               ;; Or: has a file-system-dependency on HOME
                               (string-prefix?
                                "/home/"
                                ;; (get-value 'home-directory config)
                                (file-system-mount-point fs)))
                             btrfs-file-systems)))
    (append
     (list
      (feature-bootloader)
      (feature-file-systems
       #:mapped-devices (list (get-mapped-device))
       #:swap-devices
       (list (swap-space (target "/swap/swapfile")
                         (dependencies (list (get-swap-fs)))))
       #:file-systems btrfs-file-systems
       #:user-pam-file-systems user-file-systems
       #:base-file-systems (list %pseudo-terminal-file-system
                                 %debug-file-system
                                 (file-system
                                   (device "tmpfs")
                                   (mount-point "/dev/shm")
                                   (type "tmpfs")
                                   (check? #f)
                                   (flags '(no-suid no-dev))
                                   (options "size=80%")  ; This line has been changed.
                                   (create-mount-point? #t))
                                 %efivars-file-system
                                 %immutable-store))
      (feature-kernel
       #:kernel (if (null? (machine-firmware machine))
                    linux-libre
                    (@ (nongnu packages linux) linux))
       #:initrd (or (or@ (nongnu system linux-initrd) microcode-initrd)
                    (@ (gnu system linux-initrd) base-initrd))
       #:initrd-modules
       (append (list "vmd") (@(gnu system linux-initrd) %base-initrd-modules))
       #:kernel-arguments  ; not clear, but these are additional to defaults
       (list "modprobe.blacklist=pcspkr" "rootfstype=tmpfs")
       #:firmware (machine-firmware machine))
      (feature-base-services)
      (feature-more-substitutes))
     ;; Layout-specific features
     (if (machine-home-impermanence? machine)
         (list
          (feature-user-pam-hooks
           #:on-login
           (program-file
            "guix-home-activate-on-login"
            #~(let* ((user (getenv "USER"))
                     (pw (getpw user))
                     (home (passwd:dir pw))
                     (profile
                       (string-append "/var/guix/profiles/per-user/" user)))
                (chdir home)
                (unless (file-exists? ".guix-home")
                  (symlink (string-append profile "/guix-home")
                           ".guix-home"))
                (unless (file-exists? ".config/guix/current")
                  (mkdir ".config")
                  (mkdir ".config/guix")
                  (symlink (string-append profile "/current-guix")
                           ".config/guix/current"))
                (system ".guix-home/activate")))))
         (list))
     ;; Device specific features
     (if (machine-nvidia? machine)
         (list (feature-custom-services
                #:feature-name-prefix 'machine
                #:system-services
                (list (simple-service 'nvidia-mesa-utils-package
                          profile-service-type
                        (@ (gnu packages gl) mesa-utils)))))
         (list))
     (if (machine-desktop? machine)
         (append (get-desktop-features)
                 (get-emacs-features))
         (list))
     ;; Machine-specific features
     (match (machine-name machine)
       ("2325k55"
        (list (feature-host-info
               #:host-name "2325k55"
               #:timezone  "Europe/Paris"
               #:locale "fr_FR.utf8")
              (feature-ssh)
              (feature-sudoers-for-guix-deploy)))
       ("optiplex"
        (list (feature-host-info
               #:host-name "optiplex"
               #:timezone  "Europe/Paris"
               #:locale "fr_FR.utf8")
              (feature-ssh)
              (feature-sudoers-for-guix-deploy)))
       ("20xwcto1ww"
        (append
         (list (feature-host-info
                #:host-name "20xwcto1ww"
                #:timezone  "Europe/Paris"
                #:locale "en_US.utf8")
               (feature-age
                #:age (hidden-package (@ (gnu packages golang-crypto) age))
                #:age-ssh-key (find-home "~/.local/share/ssh/id_encrypt"))
               (feature-security-token)
               (feature-password-store
                #:default-pass-prompt? #t
                #:default-otp-prompt? #t
                #:password-store (@ (gnu packages password-utils) pass-age)
                #:password-store-directory (string-append cwd "/files/pass")
                #:remote-password-store-url "git@git.sr.ht:~ngraves/pass")
               (get-ssh-feature)
               (feature-custom-services
                #:feature-name-prefix 'build-machines
                #:system-services
                (list
                 (simple-service 'build-machines guix-service-type
                   (guix-extension
                     (build-machines
                      (map machine->build-machine-gexp
                           (filter machine-offload?
                                   (delete machine %machines)))))))))
         (force %mail-features)))
       (_ '()))
     ;; Cross-machine features (ssh daemon + guix daemon offload)
     (list
      (feature-custom-services
       #:feature-name-prefix 'ssh-daemon-authorize-keys
       #:home-services
       (list (simple-service 'authorize-keys home-files-service-type
               `((".ssh/authorized_keys"
                  ,(plain-file "authorized-keys"
                               (string-join
                                (filter-map machine-ssh-pubkey %machines)
                                "\n"))))))
       #:system-services
       (list (service openssh-service-type
                      (openssh-configuration
                        (openssh
                         (@ (gnu packages ssh) openssh-sans-x))
                        (allow-empty-passwords? #t)
                        (password-authentication? #f)))))
      (feature-custom-services
       #:feature-name-prefix 'ssh-build-machines
       #:home-services
       (list
        (simple-service 'local-ssh-machines home-ssh-service-type
          (home-ssh-extension
           (extra-config (map machine->ssh-host %machines))))))
      (feature-custom-services
       #:feature-name-prefix 'build-machines-keys
       #:system-services
       (list
        (simple-service 'build-machines guix-service-type
          (guix-extension
            (authorized-keys
             (map machine->guix-pubkey
                  (filter machine-guix-pubkey %machines)))))))))))


;;; rde-config and helpers for generating home-environment and
;;; operating-system records.

(define* (get-config #:key (integrate-he-in-os? #f))
  (let* ((config (rde-config
                  (features (append %user-features
                                    %base-features
                                    (get-main-features)
                                    (get-machine-features)))
                  (integrate-he-in-os? integrate-he-in-os?)))
         (maybe->packages (or@ (guix-submodule submodules)
                               submodules-dir->packages))
         (dev-packages (and=> maybe->packages
                              (lambda (get-package)
                                (false-if-exception
                                 (get-package "packages" #:git-fetch? #t))))))
    (if dev-packages
        (override-rde-config-with-values config dev-packages)
        config)))

;; Dispatcher, self explanatory.
(match-let* ((((? (lambda (cmd)
                    (any (cut string-suffix? <> cmd)
                         (list "guile" "guix")))) . rest)
              (command-line))
             ((subcommand . rest) (if (null? rest) (cons '() '()) rest)))
  (match subcommand
    ('() (get-config))  ; (command-line) is guile, probably in ares.
    ("rde" (get-config))  ; See guix-rde channel.
    ("home" (rde-config-home-environment (get-config)))
    ("system"
     (match-let (((action opts ...) rest))
       (match action
         ("vm" (force my-installation-os))
         ("image" (force my-installation-os))
         ;; sudo -E guix system CMD configuration.scm
         (_
          (or (and-let* ((nvidia (machine-nvidia? (%current-machine)))
                         (nonguix-transformation-nvidia
                          (or@ (nonguix transformations)
                               nonguix-transformation-nvidia))
                         (nvdb (or@ (nongnu packages nvidia) nvdb)))
                ((nonguix-transformation-nvidia #:driver nvdb)
                 (rde-config-operating-system (get-config))))
              (rde-config-operating-system (get-config)))))))
    ("pull" ((@ (guix-submodule channels) submodules-dir->channels)
             "channels"
             #:type '(branch . (or "origin/master" "origin/main"))))
    ("deploy"
     (list (get-deployable-machine "optiplex")
           ;; (get-deployable-machine "2325k55")
           ))
    (_        (error "This configuration is configured for \
rde, home, pull, and system subcommands only!"))))



;;; Installation

;; More info : https://guix.gnu.org/manual/en/html_node/System-Installation.html
;;             https://wiki.systemcrafters.cc/guix/nonguix-installation-guide

;; Building the installation image: `guix system image configuration.scm'

;; Sending to USB stick: `sudo dd if=/gnu/store/{sha256}-disk-image of=/dev/sdX bs=1M status=progress'

;; Boot --> shell process --> Wifi: `rfkill unblock all && nmtui'
;; If SSL cert issues, check `date`, fix with `date -s 'YYYY-MM-DD HH:mm"

;; Setup partitions : `fdisk /dev/sda' (see https://guix.gnu.org/manual/en/guix.html#Disk-Partitioning)

;; Setup encryption :
;; mkfs.vfat -F32 /dev/<EFI partition>
;; cryptsetup luksFormat --type luks2 --pbkdf pbkdf2 /dev/<root partition>
;; cryptsetup open --type luks2 /dev/<root partition> enc
;; mkfs.btrfs /dev/mapper/enc
;; mount -t btrfs /dev/mapper/enc /mnt
;; for subvol in {boot,gnu@store,var@log,var@lib,var@guix,etc@guix,etc@NetworkManager,etc@ssh,btrbk_snapshots,swap}; do\
;;   btrfs subvolume create /mnt/${subvol};\
;; done
;; EITHER
;; btrfs subvolume create /mnt/root
;; btrfs subvolume create /mnt/home
;; OR (impermanence)
;; for subvol in {spheres,projects,resources,archives,local,cache}; do\
;;   btrfs subvolume create /mnt/${subvol};\
;; done
;; umount /mnt
;; mount -o subvol=root /dev/mapper/enc /mnt OR mount -t tmpfs none /mnt
;; for subvol in {boot,gnu/store,var/guix}; do\
;;   mkdir -p /mnt/${subvol} && mount -o compress=zstd,subvol=${subvol/\//\@} /dev/mapper/enc /mnt/${subvol};\
;; done
;; mkdir -p /mnt/boot/efi
;; mount /dev/<EFI partition> /mnt/boot/efi
;; mkdir -p /mnt/swap
;; mount -o nodatacow,nodatasum,subvol=swap /dev/mapper/enc /mnt/swap
;; btrfs filesystem mkswapfile --size 4g --uuid clear /mnt/swap/swapfile
;; If it fails, see underlying commands: https://btrfs.readthedocs.io/en/latest/Swapfile.html
;; swapon /mnt/swap/swapfile

;; Setup installation environment : `herd start cow-store /mnt'

;; Pull: `guix pull && hash guix' ; default channels in /etc/guix/channels.scm

;; Find encrypted partition UUIDs for configuration: `cryptsetup luksUUID /dev/<root partition>'

;; Init installation: `guix system init configuration.scm /mnt'

;; Reboot --> `passwd' --> `passwd <username>'

;; Adapt configuration until you reach what you want.


;;; Future ideas
;; - learning panel with org-roam/org-drill
;; - proper clocking / pomodoro
;; - email workflow integration
;; - larbs: replicate dmenumount / dmenuumount functionality
;; - larbs: replicate linkhandler / menuhandler functionality
;;          embark does a lot. tweak ffap-menu, link-hint and embark-open-externally.
;; - larbs: mail notification / inbox
;; - larbs: sb-nettraf / or vnstat?
;; - age integration or sequoia.
;; - OVH email aliases.
;; - maybe switch to programmer-beop: `https://github.com/luxcem/programmer-beop'
               (feature-mount-k)

;;; Currently abandonned:
;; - system-connection services. see commit log.

;;; Local Variables:
;;; eval: (put 'simple-service 'scheme-indent-function 2)
;;; End:
