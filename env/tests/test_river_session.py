from pathlib import Path
import os
import subprocess
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[1]


class RiverSessionTests(unittest.TestCase):
    def run_session(self):
        with tempfile.TemporaryDirectory() as temporary:
            home = Path(temporary)
            binaries = home / "bin"
            binaries.mkdir()
            (home / "env").symlink_to(ROOT, target_is_directory=True)
            init = home / ".config/river/init-test"
            init.parent.mkdir(parents=True)
            init.write_text('#!/bin/sh\nprintf "INIT_LD=%s\\n" "${LD_LIBRARY_PATH-unset}"\n'
                            'printf "INIT_GL=%s\\n" "${LIBGL_DRIVERS_PATH-unset}"\n')
            init.chmod(0o755)
            commands = {
                "systemctl": "exit 0",
                "river": '''
printf 'RIVER_LD=%s\\n' "${LD_LIBRARY_PATH-unset}"
while [ "$#" -gt 0 ]; do
    case "$1" in
        -keystroke-histograms)
            printf 'HISTOGRAMS=%s\n' "$2"
            shift 2
            ;;
        -c)
            exec /bin/sh -c "$2"
            ;;
        *) shift ;;
    esac
done
exit 1
''',
            }
            for name, contents in commands.items():
                executable = binaries / name
                executable.write_text("#!/bin/sh\n" + contents + "\n")
                executable.chmod(0o755)
            environment = os.environ.copy()
            environment.update({
                "HOME": str(home), "PATH": f"{binaries}:/usr/bin:/bin",
                "XDG_CONFIG_HOME": str(home / ".config"),
                "LD_LIBRARY_PATH": "/legacy/lib", "LIBGL_DRIVERS_PATH": "/legacy/dri",
            })
            subprocess.run(["bash", str(ROOT / "desktop/scripts/river-session.sh"), "init-test"],
                           env=environment, check=True)
            return (home / ".local/state/river-session-init-test.log").read_text(), home

    def test_river_and_session_clients_use_system_libraries(self):
        output, home = self.run_session()
        self.assertIn("RIVER_LD=unset", output)
        self.assertIn("INIT_LD=unset", output)
        self.assertIn("INIT_GL=unset", output)
        self.assertIn(f"HISTOGRAMS={home}/.local/state/river/keystrokes", output)


if __name__ == "__main__":
    unittest.main()
