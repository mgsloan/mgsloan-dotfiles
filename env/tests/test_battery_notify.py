import importlib.util
from pathlib import Path
import unittest
from unittest.mock import Mock, call, patch


spec = importlib.util.spec_from_file_location(
    "battery_notify", Path(__file__).resolve().parents[1] / "desktop/battery-notify.py",
)
battery_notify = importlib.util.module_from_spec(spec)
spec.loader.exec_module(battery_notify)


class BatteryNotificationTests(unittest.TestCase):
    @patch.object(battery_notify, "notify", return_value=True)
    def test_warns_on_combined_thresholds_and_resets_on_ac(self, notify):
        power = Mock()
        battery = Mock()
        properties = {"OnBattery": True, "IsPresent": True, "Percentage": 16}
        for proxy in (power, battery):
            proxy.get_cached_property.side_effect = lambda name: Mock(
                unpack=lambda: properties[name],
            )
        notifications = battery_notify.BatteryNotifications(power, battery)

        for percentage in (16, 15, 14.8, 9.1, 9, 8, 5, 4.6):
            properties["Percentage"] = percentage
            notifications.update()
        properties["OnBattery"] = False
        notifications.update()
        properties["OnBattery"] = True
        notifications.update()

        self.assertEqual(notify.call_args_list, [
            call("normal", "Battery low: 15%"),
            call("critical", "Battery quite low: 9%"),
            call("critical", "Battery critical: 5%"),
            call("low", "Power plugged in."),
            call("low", "Power unplugged."),
            call("critical", "Battery critical: 4%"),
        ])
