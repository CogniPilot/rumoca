"""Drive the same prepared Modelica session as the native player, without a renderer."""

from contextlib import contextmanager
import json
import subprocess


class SessionError(RuntimeError):
    """A rejected transaction. Reset before starting another passage."""


@contextmanager
def serve(compiler, session):
    with subprocess.Popen(
        [compiler, "sim", "serve", session],
        stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True,
    ) as child:
        def receive(expected):
            line = child.stdout.readline()
            if not line:
                raise RuntimeError("Session ended before " + expected)
            reply = json.loads(line)
            if reply["event"] == "error":
                raise SessionError(reply)
            if reply["event"] != expected:
                raise RuntimeError(reply)
            return reply

        def request(command, **args):
            child.stdin.write(json.dumps(dict(command=command, **args), allow_nan=False) + "\n")
            child.stdin.flush()
            expected = {"values": "values", "close": "closed", "input_names": "input_names"}
            return receive(expected.get(command, "ok"))

        try:
            if receive("hello")["protocol_version"] != 1:
                raise ValueError("Unsupported session protocol")
            yield request
            request("close")
            if child.wait(timeout=15):
                raise RuntimeError("Session failed")
        finally:
            if child.poll() is None:
                child.terminate()
