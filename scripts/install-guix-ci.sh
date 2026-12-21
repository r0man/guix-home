#!/usr/bin/env bash
# Install GNU Guix on a Linux CI runner (x86_64 or aarch64).
#
# Uses the official Guix release tarball for the runner's architecture
# and starts the privileged guix-daemon, mirroring the installation
# steps of PromyLOPh/guix-install-action@v1.  Requires passwordless
# sudo and systemd; appends the Guix bin directory to $GITHUB_PATH when
# running under GitHub Actions.

set -euo pipefail

version="${GUIX_VERSION:-1.5.0}"

case "$(uname -m)" in
    x86_64)
        arch=x86_64
        ;;
    aarch64|arm64)
        arch=aarch64
        ;;
    *)
        echo "install-guix-ci: unsupported architecture: $(uname -m)" >&2
        exit 1
        ;;
esac

tarball="guix-binary-${version}.${arch}-linux.tar.xz"

export LANG=en_US.utf8
if [ -n "${GITHUB_ENV:-}" ]; then
    echo "LANG=$LANG" >> "$GITHUB_ENV"
fi

wget -nv "https://ftp.gnu.org/gnu/guix/${tarball}" -O "$tarball"

sudo -- tar --extract --file "$tarball" -C / --no-overwrite-dir
sudo -- groupadd --system guixbuild

# Give the build users access to /dev/kvm so the VM system tests can run
# with acceleration when the runner provides it.
kvm_group=
if getent group kvm >/dev/null; then
    kvm_group=,kvm
fi

for i in $(seq -w 1 10); do
    sudo useradd -g guixbuild -G "guixbuild${kvm_group}" -d /var/empty \
        -s "$(command -v nologin || echo /usr/sbin/nologin)" \
        -c "Guix build user $i" --system "guixbuilder${i}"
done

guix_path=/var/guix/profiles/per-user/root/current-guix

sudo cp "$guix_path/lib/systemd/system/gnu-store.mount" \
    /etc/systemd/system/
sudo tee /etc/systemd/system/guix-daemon.service > /dev/null <<'EOF'
# This is a "service unit file" for the systemd init system to launch
# 'guix-daemon'.  Drop it in /etc/systemd/system or similar to have
# 'guix-daemon' automatically started.

[Unit]
Description=Build daemon for GNU Guix

[Service]
ExecStart=/var/guix/profiles/per-user/root/current-guix/bin/guix-daemon \
    --build-users-group=guixbuild --discover=yes
Environment='GUIX_LOCPATH=/var/guix/profiles/per-user/root/guix-profile/lib/locale' LC_ALL=en_US.utf8

StandardOutput=syslog
StandardError=syslog

# Work around a nasty systemd ‘feature’ that kills the entire process tree
# (including the daemon!) if any child, such as cc1plus, runs out of memory.
OOMPolicy=continue

# Despite the name, this is rate-limited: a broken daemon will eventually fail.
Restart=always

# See <https://lists.gnu.org/archive/html/guix-devel/2016-04/msg00608.html>.
# Some package builds (for example, go@1.8.1) may require even more than
# 1024 tasks.
TasksMax=8192

[Install]
WantedBy=multi-user.target
EOF
sudo chmod 664 \
    /etc/systemd/system/gnu-store.mount \
    /etc/systemd/system/guix-daemon.service
sudo systemctl daemon-reload
sudo systemctl enable gnu-store.mount guix-daemon.service
# Mount the store read-only first: the privileged daemon then captures
# a writable view of it in its own mount namespace.
sudo systemctl start gnu-store.mount
sudo systemctl start guix-daemon.service

if [ -n "${GITHUB_PATH:-}" ]; then
    echo "$guix_path/bin" >> "$GITHUB_PATH"
fi

for key in "$guix_path"/share/guix/*.pub; do
    sudo "$guix_path/bin/guix" archive --authorize < "$key"
done

sudo "$guix_path/bin/guix" archive --generate-key
