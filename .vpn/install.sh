#!/usr/bin/env bash
# Deploys automatic WireGuard for selected Wi-Fi networks. Safe to re-run.
#   ./install.sh FILE.conf     first run, or to replace the Proton file
#   ./install.sh               deploy what is in this folder (another machine, or after edits)
#   ./install.sh add [SSID]    protect a network (default: the connected one)
#   ./install.sh remove SSID   stop protecting a network
#   ./install.sh uninstall     remove everything outside this folder
set -euo pipefail
here=$(cd "$(dirname "$(readlink -f "$0")")" && pwd)
conf=$here/secrets/proton.conf
nets=$here/secrets/networks
bin=/usr/local/bin/vpn-wifi
hook=/etc/NetworkManager/dispatcher.d/90-vpn-wifi
iwdconf=/etc/NetworkManager/conf.d/90-iwd-autoconnect.conf
prehook=/etc/NetworkManager/dispatcher.d/pre-up.d/90-vpn-wifi

say() { printf '\033[1;34m::\033[0m %s\n' "$*"; }
warn() { printf '\033[1;33m!!\033[0m %s\n' "$*" >&2; }
die() { printf '\033[1;31mxx\033[0m %s\n' "$*" >&2; exit 1; }
[ "$(id -u)" -ne 0 ] || die "Run this as your user. It asks for sudo when needed."
if command -v sudo >/dev/null; then root=sudo; else root=doas; fi

current_ssid() {
    local uuid
    uuid=$(LC_ALL=C.UTF-8 nmcli -g UUID,TYPE con show --active | sed -n 's/:802-11-wireless$//p' | head -n1)
    [ -n "$uuid" ] && LC_ALL=C.UTF-8 nmcli -e no -g 802-11-wireless.ssid con show uuid "$uuid"
}

encrypted() { [ "$(head -c 9 "$1" 2>/dev/null | tr '\0' '.')" = ".GITCRYPT" ]; }

packages() {
    local miss=() p
    command -v pacman >/dev/null || return 0
    for p in networkmanager nftables wireguard-tools gtk3 python-gobject python-cairo libnotify xdg-utils; do
        pacman -Qq "$p" >/dev/null 2>&1 || miss+=("$p")
    done
    if [ ${#miss[@]} -gt 0 ]; then
        say "Installing: ${miss[*]}"
        $root pacman -S --needed "${miss[@]}"
    fi
}

add_net() {
    local s=${1:-$(current_ssid)}
    [ -n "$s" ] || die "No Wi-Fi connected. Give the SSID: ./install.sh add 'NAME'"
    if grep -qxF -- "$s" "$nets" 2>/dev/null; then say "Already protected: $s"
    else printf '%s\n' "$s" >> "$nets"; say "Protecting: $s"; fi
}

# With iwd as Wi-Fi backend, NetworkManager leaves reconnecting to iwd by default, and iwd
# did not do it reliably. Let NetworkManager reconnect instead. Skipped with wpa_supplicant.
iwd_autoconnect() {
    $root NetworkManager --print-config 2>/dev/null | grep -Eq '^wifi\.backend=iwd' || return 0
    if ! cmp -s "$here/90-iwd-autoconnect.conf" "$iwdconf"; then
        $root install -Dm644 -o root -g root "$here/90-iwd-autoconnect.conf" "$iwdconf"
        $root nmcli general reload conf
        say "iwd backend: NetworkManager now handles Wi-Fi reconnection."
    fi
}

# Stage the secrets only if git-crypt really encrypts them.
stage() {
    git -C "$here" rev-parse --git-dir >/dev/null 2>&1 || { warn "Not inside a git repo, nothing staged."; return 0; }
    git -C "$here" add -- vpn-wifi 90-vpn-wifi 90-iwd-autoconnect.conf install.sh README.md .gitattributes .gitignore
    if [ -z "$(git -C "$here" config --get filter.git-crypt.clean || true)" ]; then
        warn "git-crypt is not active in this repo, so secrets/ stays out of git."
        warn "Run 'git-crypt init' (or unlock), then ./install.sh again."
        return 0
    fi
    local f
    for f in secrets/proton.conf secrets/networks; do
        if ! git -C "$here" add -f -- "$f" ||
           [ "$(git -C "$here" cat-file blob ":./$f" | head -c 9 | tr '\0' '.')" != ".GITCRYPT" ]; then
            git -C "$here" rm -q --cached -f -- "$f" 2>/dev/null || true
            die "$f was NOT encrypted by git-crypt, so I unstaged it. Do not commit it."
        fi
    done
    say "Staged in git, secrets encrypted. Commit when ready."
}

deploy() {
    [ -s "$conf" ] || die "No Proton file yet. Run: ./install.sh ~/downloads/YOURFILE.conf"
    if encrypted "$conf" || encrypted "$nets"; then die "secrets/ is still encrypted. Run 'git-crypt unlock' first."; fi
    [ -s "$nets" ] || add_net
    chmod 700 "$here/secrets"; chmod 600 "$conf" "$nets"
    packages
    # Copies, not hard links: root runs these, so your user must not be able to edit them,
    # and NetworkManager ignores hooks that root does not own.
    $root install -Dm755 -o root -g root "$here/vpn-wifi" "$bin"
    $root install -Dm755 -o root -g root "$here/90-vpn-wifi" "$hook"
    $root install -d -m755 "${prehook%/*}"
    $root ln -sf ../90-vpn-wifi "$prehook"
    $root install -Dm644 -o root -g root "$nets" /etc/vpn-wifi/networks
    $root "$bin" profile "$conf"
    if [ -d /run/systemd/system ]; then
        # On dinit (Artix), D-Bus starts the dispatcher by itself.
        $root systemctl enable -q NetworkManager-dispatcher.service ||
            warn "Could not enable NetworkManager-dispatcher.service: joining the Wi-Fi will NOT start the VPN."
    fi
    iwd_autoconnect
    $root "$bin" sync
    stage
    if [ -n "${DISPLAY:-}" ]; then
        pkill -u "$(id -u)" -f "$bin tray" || true
        sleep 0.5
        setsid "$bin" tray >/dev/null 2>&1 &
        say "Tray icon started."
    fi
    say "Done. Check with: vpn-wifi status"
}

case ${1:-} in
    add)     add_net "${2:-}"; deploy ;;
    remove)  [ -n "${2:-}" ] || die "Which SSID?"
             grep -qxF -- "$2" "$nets" || die "Not in the list: $2"
             { grep -vxF -- "$2" "$nets" || true; } > "$nets.new"; cat "$nets.new" > "$nets"; rm "$nets.new"
             $root install -m644 "$nets" /etc/vpn-wifi/networks
             $root nmcli con down id vpn-wifi >/dev/null 2>&1 || true
             $root "$bin" sync; stage ;;
    uninstall)
             pkill -u "$(id -u)" -f "$bin tray" || true
             $root nmcli con delete id vpn-wifi >/dev/null 2>&1 || true
             $root "$bin" clear || true
             $root rm -rf "$hook" "$prehook" "$iwdconf" /etc/vpn-wifi /run/vpn-wifi "$bin"
             $root nmcli general reload conf || true
             say "Removed. This folder is untouched." ;;
    "")      deploy ;;
    -h|--help) sed -n '2,8s/^# \{0,1\}//p' "$0" ;;
    *)       [ -f "$1" ] || die "No such file: $1"
             grep -q '^\[Interface\]' "$1" || die "$1 is not a WireGuard file."
             mkdir -p "$here/secrets"
             if [ "$(readlink -f "$1")" != "$conf" ]; then install -m600 "$1" "$conf"; fi
             deploy ;;
esac
