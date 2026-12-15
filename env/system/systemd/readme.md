# Machine services

Install only the unit needed by this machine, then run
`sudo systemctl daemon-reload`.

- `powertop.service` shadows the unit the powertop package ships in
  `/lib/systemd/system/`, for as long as the copy exists and across upgrades.
  This one names `/usr/bin/powertop`, where Debian installs `/usr/sbin/powertop`.
- `nvidia-persistenced.service` is for a machine with the NVIDIA driver on it.
- `cpu-governor.service` re-applies the stored CPU mode at boot and after
  suspend/hibernate. The AC-change udev rule queues this same service without
  waiting. `auto` means performance on AC and power-saver on battery; explicit
  modes survive charger changes and sleep. Power-profiles-daemon owns the actual
  governor/EPP settings. The service does no work before sleep and exits after
  applying the profile, so each resume can start it again.
  Run `../../setup/041-cpu-governor.sh` to install or update it. This also
  removes the old `multi-user.target` enablement: that target cannot wait for
  this service because power-profiles-daemon is ordered after it. Boot uses
  `graphical.target`; resume is ordered after the systemd sleep services.
- `hibernate-diagnostics` records memory, swap, reclaim, and pressure counters
  immediately before image creation and after resume. Install with
  `sudo install -m 0755 system/systemd/hibernate-diagnostics /usr/lib/systemd/system-sleep/hibernate-diagnostics`
  from `~/env`. Read the next attempt with
  `journalctl -b -t hibernate-diagnostics -o cat` alongside the kernel and
  `systemd-sleep` messages. The hook logs only during the hibernate phase,
  including when suspend-then-hibernate triggers it.

Two things to know about the copy itself. Overwriting a unit that is already
enabled keeps it enabled: `systemctl enable` symlinks from `<target>.wants/` to
the path, so only a change to `[Install]` needs a re-enable. And `cp --force`
writes *through* a symlink at the destination, so copying onto a masked unit —
which is a symlink to `/dev/null` — silently writes nothing.

Desktop session units live in [../../desktop/systemd/](../../desktop/systemd/).

## Power button

`power-button.conf` ignores short power-key presses and requests an orderly
shutdown after a five-second hold. This also covers keyboard power keys, such
as Scroll Lock on an Advantage2 in Mac mode.

Install from `~/env` and reload logind:

```sh
sudo install -D -m 0644 system/systemd/power-button.conf /etc/systemd/logind.conf.d/power-button.conf
sudo systemctl reload systemd-logind
```

Check the active settings:

```sh
busctl get-property org.freedesktop.login1 /org/freedesktop/login1 org.freedesktop.login1.Manager HandlePowerKey
busctl get-property org.freedesktop.login1 /org/freedesktop/login1 org.freedesktop.login1.Manager HandlePowerKeyLongPress
```

These should return `ignore` and `poweroff`, respectively. Lid settings remain
separate from the power-button settings.

## Sleep

Run `../../setup/041-sleep.sh` to suspend on lid closing, including on AC power
and while docked. Generic sleep requests also suspend. Suspend-then-hibernate
and hybrid sleep are disabled; explicit `systemctl hibernate` remains available.
UPower hibernates at critical battery, the only automatic hibernation path.

Lid closing requests suspend immediately. Applications have up to five seconds
to lock the screen and prepare; device suspension adds some time. The desktop's
20-minute idle suspend is separate from lid closing.
