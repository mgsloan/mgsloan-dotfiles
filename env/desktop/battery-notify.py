"""Send desktop notifications from UPower's system battery and AC state."""

import subprocess

from gi.repository import Gio, GLib


def battery_threshold(percentage):
    for threshold in (5, 9, 15):
        if percentage <= threshold:
            return threshold
    return None


def notify(urgency, summary):
    try:
        subprocess.run(
            ["/usr/bin/notify-send", "-a", "batify", "-u", urgency, summary],
            check=True,
            timeout=5,
        )
    except (OSError, subprocess.SubprocessError) as error:
        print(f"Could not send {summary!r}: {error}", flush=True)
        return False
    return True


class BatteryNotifications:
    def __init__(self, power, battery):
        self.power = power
        self.battery = battery
        self.on_battery = None
        self.threshold = None

    def update(self, *_):
        on_battery = self.power.get_cached_property("OnBattery")
        if on_battery is None:
            return
        on_battery = on_battery.unpack()
        if self.on_battery is not None and self.on_battery != on_battery:
            if not notify("low", "Power unplugged." if on_battery else "Power plugged in."):
                return
        self.on_battery = on_battery

        present = self.battery.get_cached_property("IsPresent")
        percentage = self.battery.get_cached_property("Percentage")
        if not on_battery or present is None or not present.unpack() or percentage is None:
            self.threshold = None
            return

        percentage = percentage.unpack()
        threshold = battery_threshold(percentage)
        if threshold is not None and (self.threshold is None or threshold < self.threshold):
            urgency, summary = {
                5: ("critical", "Battery critical"),
                9: ("critical", "Battery quite low"),
                15: ("normal", "Battery low"),
            }[threshold]
            # Round down so the displayed value agrees with the threshold.
            if not notify(urgency, f"{summary}: {int(percentage)}%"):
                return
        self.threshold = threshold


def main():
    service = "org.freedesktop.UPower"
    path = "/org/freedesktop/UPower"
    power = Gio.DBusProxy.new_for_bus_sync(
        Gio.BusType.SYSTEM, Gio.DBusProxyFlags.NONE, None, service, path, service, None,
    )
    battery = Gio.DBusProxy.new_for_bus_sync(
        Gio.BusType.SYSTEM, Gio.DBusProxyFlags.NONE, None, service,
        f"{path}/devices/DisplayDevice", f"{service}.Device", None,
    )
    notifications = BatteryNotifications(power, battery)
    for proxy in (power, battery):
        proxy.connect("g-properties-changed", notifications.update)
    notifications.update()
    GLib.MainLoop().run()


if __name__ == "__main__":
    main()
