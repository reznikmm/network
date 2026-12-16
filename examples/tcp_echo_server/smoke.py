# SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
# SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

"""Check binary echo and EOF on loopback with a bounded startup wait."""

import socket
import subprocess
import time
from pathlib import Path

program = Path(__file__).parent / "bin" / "tcp_echo_server"
with socket.socket() as occupied:
    occupied.bind(("127.0.0.1", 8080))
    occupied.listen()
    result = subprocess.run([program], capture_output=True, timeout=5)
    assert result.returncode > 0, result
    assert result.stderr.strip() == b"Listen failed with code 98", result

server = subprocess.Popen([program])
try:
    for attempt in range(100):
        if server.poll() is not None:
            raise RuntimeError("tcp_echo_server exited during startup")
        try:
            peer = socket.create_connection(("127.0.0.1", 8080), timeout=3)
            break
        except ConnectionRefusedError:
            time.sleep(0.02)
    else:
        raise TimeoutError("server did not listen on 127.0.0.1:8080")

    with peer:
        payload = bytes(range(256)) * 513
        peer.sendall(payload)
        peer.shutdown(socket.SHUT_WR)
        with peer.makefile("rb") as reply:
            assert reply.read() == payload
        assert server.poll() is None
finally:
    server.terminate()
    server.wait(timeout=5)
