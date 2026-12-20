#!/bin/bash -ex

[ "$UID" -eq 0 ] || exec sudo USER_HOME="$HOME" USER_NAME="$LOGNAME" bash -e "$0" "$@"

parent_path=$( cd "$(dirname "${BASH_SOURCE[0]}")" ; pwd -P )

cd "$parent_path"

# Remove the legacy notifications now handled by the graphical user session.
rm -f /etc/udev/rules.d/99-batify.rules /usr/local/bin/batify-notify
for rule in *.rules; do
    [[ "$rule" == 99-batify.rules ]] || install -m 0644 "$rule" /etc/udev/rules.d/
done
udevadm control --reload-rules
