#!/bin/bash -e

[ "$UID" -eq 0 ] || exec sudo bash -e "$0" "$@"

install -d /etc/systemd/logind.conf.d /etc/systemd/sleep.conf.d
cat > /etc/systemd/logind.conf.d/90-sleep.conf <<'EOF'
[Login]
HandleLidSwitch=suspend
HandleLidSwitchExternalPower=suspend
HandleLidSwitchDocked=suspend
SleepOperation=suspend
IdleAction=ignore
EOF

cat > /etc/systemd/sleep.conf.d/90-sleep.conf <<'EOF'
[Sleep]
AllowHibernation=yes
AllowSuspendThenHibernate=no
AllowHybridSleep=no
EOF

# Critical battery is the only automatic hibernation path.
sed -i 's/^CriticalPowerAction=.*/CriticalPowerAction=Hibernate/' /etc/UPower/UPower.conf

systemctl reload systemd-logind
systemctl restart upower.service

for property in HandleLidSwitch HandleLidSwitchExternalPower HandleLidSwitchDocked SleepOperation; do
    busctl get-property org.freedesktop.login1 /org/freedesktop/login1 org.freedesktop.login1.Manager "$property"
done
busctl call org.freedesktop.UPower /org/freedesktop/UPower org.freedesktop.UPower GetCriticalAction
