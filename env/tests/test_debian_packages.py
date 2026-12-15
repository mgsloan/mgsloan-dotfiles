import importlib.machinery
import importlib.util
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch


ROOT = Path(__file__).resolve().parents[1]
loader = importlib.machinery.SourceFileLoader("env_debian", str(ROOT / "bin/env-debian"))
specification = importlib.util.spec_from_loader(loader.name, loader)
env_debian = importlib.util.module_from_spec(specification)
loader.exec_module(env_debian)


class DebianPackageTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.directory = Path(self.temporary.name)

    def test_checkout_snapshot_keeps_working_changes_and_index(self):
        source = self.directory / "source"
        source.mkdir()
        subprocess.run(["git", "init", "--quiet", str(source)], check=True)
        tracked = source / "source.c"
        tracked.write_text("before\n")
        subprocess.run(["git", "-C", str(source), "add", "source.c"], check=True)
        index = (source / ".git/index").read_bytes()
        tracked.write_text("after\n")
        (source / "untracked.c").write_text("new source\n")
        (source / ".env").write_text("excluded\n")
        (source / "target").mkdir()
        (source / "target/artifact").write_text("excluded\n")
        destination = self.directory / "snapshot"
        destination.mkdir()
        env_debian.copy_checkout(source, destination)
        self.assertEqual((destination / "source.c").read_text(), "after\n")
        self.assertEqual((destination / "untracked.c").read_text(), "new source\n")
        self.assertFalse((destination / ".env").exists())
        self.assertFalse((destination / "target").exists())
        self.assertEqual((source / ".git/index").read_bytes(), index)
        self.assertEqual(tracked.read_text(), "after\n")

    def test_snapshot_rejects_links_outside_the_checkout(self):
        source = self.directory / "source"
        source.mkdir()
        subprocess.run(["git", "init", "--quiet", str(source)], check=True)
        outside = self.directory / "outside"
        outside.write_text("outside\n")
        (source / "link").symlink_to(outside)
        destination = self.directory / "snapshot"
        destination.mkdir()
        with self.assertRaisesRegex(ValueError, "escapes checkout"):
            env_debian.copy_checkout(source, destination)

    def test_activation_rejects_missing_builds_before_touching_services(self):
        with patch.object(env_debian, "STATE", self.directory), patch.object(env_debian, "run") as command:
            with self.assertRaisesRegex(ValueError, "build and install example"):
                env_debian.activate({"example": {}})
            command.assert_not_called()

    def test_activation_checks_installed_versions_before_touching_services(self):
        record = self.directory / "managed/example/current.json"
        record.parent.mkdir(parents=True)
        record.write_text('{"version": "2.0"}')
        with patch.object(env_debian, "STATE", self.directory), \
             patch.object(env_debian, "run", return_value=b"1.0") as command:
            with self.assertRaisesRegex(ValueError, "found 1.0"):
                env_debian.activate({"example": {}})
            self.assertEqual(command.call_count, 1)
            self.assertEqual(command.call_args.args[0], "dpkg-query")

    def test_session_uses_system_packages_without_backend_state(self):
        environment = os.environ.copy()
        environment.update(HOME=str(self.directory), PATH="/usr/bin:/bin",
                           XDG_DATA_DIRS="/custom/share:/usr/share",
                           ENV_PACKAGE_BACKEND="nix",
                           LD_LIBRARY_PATH="/legacy/lib", LIBGL_DRIVERS_PATH="/legacy/dri",
                           GST_PLUGIN_SYSTEM_PATH_1_0="/legacy/gstreamer/lib",
                           GHOSTTY_BIN_DIR="/legacy/ghostty/bin", TERMINFO="/legacy/terminfo")
        result = subprocess.run(["sh", "-eu", "-c", '''
. "$1"
printf '%s\\n' "$PATH" "$XDG_DATA_DIRS" "${LD_LIBRARY_PATH-unset}" "${LIBGL_DRIVERS_PATH-unset}" "${GST_PLUGIN_SYSTEM_PATH_1_0-unset}" "${GHOSTTY_BIN_DIR-unset}" "${TERMINFO-unset}"
''', "session-test", str(ROOT / "debian/session.sh")],
            env=environment, capture_output=True, text=True, check=True)
        self.assertEqual(result.stdout.splitlines(), [
            f"{self.directory}/env/bin:{self.directory}/.local/bin:/usr/bin:/bin",
            "/custom/share:/usr/share", *["unset"] * 5,
        ])


if __name__ == "__main__":
    unittest.main()
