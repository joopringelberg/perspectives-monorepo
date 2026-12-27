import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


LAUNCHER = Path(__file__).with_name("isolated-tart-guest.py")


class IsolatedTartGuestTest(unittest.TestCase):
    def test_guest_socket_discards_packets_and_propagates_exit_status(self):
        with tempfile.TemporaryDirectory() as directory:
            fake_tart = Path(directory) / "tart"
            fake_tart.write_text(
                f"#!{sys.executable}\n"
                "import os, socket, sys\n"
                "assert sys.argv[1] == 'run'\n"
                "fd = int(sys.argv[sys.argv.index('--net-fd') + 1])\n"
                "assert os.environ['TART_HOME'] == sys.argv[-1]\n"
                "shares = [arg for arg in sys.argv if arg.startswith('--dir=')]\n"
                "expected = ['--dir=diagnostics:' + os.path.realpath(sys.argv[-1]) + ':ro']\n"
                "assert shares == (expected if os.environ['EXPECT_SHARE'] == 'yes' else [])\n"
                "sock = socket.socket(fileno=fd)\n"
                "sock.send(b'outbound packet')\n"
                "sock.settimeout(0.2)\n"
                "try:\n"
                "    sock.recv(1024)\n"
                "    sys.exit(1)\n"
                "except socket.timeout:\n"
                "    sys.exit(7)\n",
                encoding="utf-8",
            )
            fake_tart.chmod(0o700)
            for share in (False, True):
                with self.subTest(share=share):
                    options = ["--share", directory] if share else []
                    result = subprocess.run(
                        [
                            sys.executable,
                            str(LAUNCHER),
                            "--tart",
                            str(fake_tart),
                            "--tart-home",
                            directory,
                            *options,
                            directory,
                        ],
                        env={**os.environ, "EXPECT_SHARE": "yes" if share else "no"},
                        check=False,
                        capture_output=True,
                        text=True,
                        timeout=5,
                    )
                    self.assertEqual(result.returncode, 7, result.stderr)


if __name__ == "__main__":
    unittest.main()
