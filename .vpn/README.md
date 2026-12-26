# Automatic VPN on untrusted Wi-Fi

Joining a listed network turns on a kill switch, then a Proton WireGuard tunnel.
Other networks are left alone. Works with NetworkManager on systemd or dinit.

## New machine

    git-crypt unlock
    ~/projects/dotfiles/.vpn/install.sh

Then add the tray icon to `startupHook` in xmonad.hs, next to trayer:

    spawnOnce "/usr/local/bin/vpn-wifi tray"

## With USB tethering

    Protected Wi-Fi only    VPN on, everything else on the Wi-Fi blocked
    Tether only             VPN off
    Both                    every app uses the VPN, and the VPN uses the Wi-Fi, not the SIM

Deactivating the Wi-Fi in nmtui stops the VPN. Activating it again starts it.

## Daily use

    vpn-wifi status                 checks, and what to do if one fails
    vpn-wifi info                   everything about the connected Wi-Fi
    vpn-wifi portal                 5 minutes without protection, for a login page
    ./install.sh add                protect the Wi-Fi you are on
    ./install.sh remove 'SSID'
    ./install.sh ~/downloads/X.conf   replace the Proton file (expired, other server)
    ./install.sh uninstall

Emergency, if Wi-Fi is blocked and nothing else helps:

    sudo nft delete table inet vpn_wifi

## Files

    vpn-wifi              the tool           -> /usr/local/bin/vpn-wifi
    90-vpn-wifi           NetworkManager hook -> /etc/NetworkManager/dispatcher.d/ (+ pre-up.d)
    90-iwd-autoconnect.conf   iwd backend only -> /etc/NetworkManager/conf.d/
    secrets/proton.conf   private key, git-crypt
    secrets/networks      protected SSIDs, one per line, git-crypt

The installed copies are root-owned, not hard links: root executes them.
Edit the files here, then run ./install.sh again.
