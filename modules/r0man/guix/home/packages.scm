(define-module (r0man guix home packages)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages android)
  #:use-module (gnu packages aspell)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages base)
  #:use-module (gnu packages certs)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages commencement)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages containers)
  #:use-module (gnu packages databases)
  #:use-module (gnu packages dns)
  #:use-module (gnu packages docker)
  #:use-module (gnu packages file)
  #:use-module (gnu packages fonts)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages geo)
  #:use-module (gnu packages ghostscript)
  #:use-module (gnu packages gimp)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu packages golang-crypto)
  #:use-module (gnu packages graphviz)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages guile-xyz)
  #:use-module (gnu packages haskell-xyz)
  #:use-module (gnu packages image)
  #:use-module (gnu packages imagemagick)
  #:use-module (gnu packages inkscape)
  #:use-module (gnu packages libreoffice)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages machine-learning)
  #:use-module (gnu packages mail)
  #:use-module (gnu packages man)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages ncurses)
  #:use-module (gnu packages node)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages package-management)
  #:use-module (gnu packages password-utils)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages pv)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages readline)
  #:use-module (gnu packages rust-apps)
  #:use-module (gnu packages search)
  #:use-module (gnu packages security-token)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages terminals)
  #:use-module (gnu packages texinfo)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages tor)
  #:use-module (gnu packages tree-sitter)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages video)
  #:use-module (gnu packages web)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages)
  #:use-module (guix utils)
  #:use-module (r0man guix packages container)
  #:use-module (r0man guix packages lisp)
  #:use-module (r0man guix packages node)
  #:use-module (r0man guix packages task-management)
  #:use-module (r0man guix packages terminals)
  #:export (packages-aarch64
            packages-base
            packages-desktop))

(define packages-aarch64
  (list))

(define packages-base
  (list `(,isc-bind "utils")
        age
        autoconf
        automake
        beads
        bluez
        cmake
        coreutils
        file
        gascity
        gcc-toolchain
        glibc-locales
        `(,glib "bin")
        github-cli
        gnu-make
        gnupg
        gnutls
        graphviz
        help2man
        htop
        imagemagick
        ispell
        isync
        jq
        libatasmart
        libvterm
        ncurses
        node-lts
        node-zed-industries-claude-agent-acp
        nss-certs
        openssl
        parenmedic
        password-store
        pgcli
        pkg-config
        plocate
        podman
        podman-compose
        postgresql
        pv
        python-virtualenv
        ripgrep
        rlwrap
        sed
        sendgmail
        shared-mime-info
        sops
        sqlite
        strace
        texi2html
        texinfo
        tor
        tree
        tree-sitter
        tree-sitter-bash
        tree-sitter-cli
        tree-sitter-clojure
        tree-sitter-dockerfile
        tree-sitter-go
        tree-sitter-html
        tree-sitter-javascript
        tree-sitter-css
        tree-sitter-jsdoc
        tree-sitter-json
        tree-sitter-make
        tree-sitter-markdown
        tree-sitter-org
        tree-sitter-python
        tree-sitter-scheme
        tree-sitter-scss
        tree-sitter-sql
        tree-sitter-toml
        tree-sitter-xml
        tree-sitter-yaml
        unzip
        util-linux
        vivid
        waypipe
        whisper-cpp
        wireless-tools
        xmlstarlet
        zip))

(define packages-desktop
  (list adb
        flatpak
        font-adobe-source-code-pro
        font-awesome
        font-dejavu
        font-fira-code
        font-ghostscript
        font-gnu-freefont
        font-google-noto
        font-google-noto-emoji
        font-google-roboto
        font-google-roboto-mono
        font-hack
        font-inconsolata
        font-jetbrains-mono
        font-montserrat
        font-terminus
        fontconfig
        ghostty-latest
        gtk+ ;; Provide org.gtk.Settings.FileChooser
        inkscape
        mplayer
        redshift
        xdg-desktop-portal
        xdg-desktop-portal-gtk))
