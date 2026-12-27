#!/usr/bin/env python3
"""Run a disposable Tart guest with its Ethernet frames discarded."""

import argparse
import os
import select
import signal
import socket
import subprocess
import sys


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--tart", required=True, help="Absolute path to the Tart executable")
    parser.add_argument("--tart-home", required=True, help="Dedicated Tart workspace")
    parser.add_argument("--share", help="Absolute path to a read-only diagnostic directory")
    parser.add_argument("guest", help="Name of the disposable guest")
    args = parser.parse_args()
    if not os.path.isabs(args.tart) or not os.path.isabs(args.tart_home):
        parser.error("--tart and --tart-home must be absolute paths")
    if args.share:
        if not os.path.isabs(args.share) or not os.path.isdir(args.share):
            parser.error("--share must be an existing absolute directory")
        args.share = os.path.realpath(args.share)
        if ":" in args.share:
            parser.error("--share cannot contain a colon")

    host_socket, guest_socket = socket.socketpair(socket.AF_UNIX, socket.SOCK_DGRAM)
    with host_socket, guest_socket:
        environment = os.environ.copy()
        environment["TART_HOME"] = args.tart_home
        share = [f"--dir=diagnostics:{args.share}:ro"] if args.share else []
        process = subprocess.Popen(
            [
                args.tart,
                "run",
                "--net-fd",
                str(guest_socket.fileno()),
                "--no-audio",
                "--no-usb-accessories",
                "--no-clipboard",
                *share,
                args.guest,
            ],
            env=environment,
            pass_fds=(guest_socket.fileno(),),
        )
        guest_socket.close()
        try:
            while process.poll() is None:
                ready, _, _ = select.select([host_socket], [], [], 0.5)
                if ready:
                    host_socket.recv(65536)
        except KeyboardInterrupt:
            if process.poll() is None:
                process.send_signal(signal.SIGINT)
            process.wait()
            return 130
        finally:
            if process.poll() is None:
                process.terminate()
                process.wait()
        return process.returncode


if __name__ == "__main__":
    sys.exit(main())
