#!/usr/bin/env python3
"""Deterministic PTY probe for the M1 Core/Ghostel integration smoke."""

import json
import os
import signal
import sys
import threading
import time


LOG = os.environ["HERDR_E2E_LOG"]


def record(event, **fields):
    fields.update(
        event=event,
        pid=os.getpid(),
        monotonic_ms=round(time.monotonic() * 1000),
    )
    with open(LOG, "a", encoding="utf-8") as stream:
        stream.write(json.dumps(fields, sort_keys=True) + "\n")
        stream.flush()


def size():
    value = os.get_terminal_size(sys.stdout.fileno())
    return value.columns, value.lines


def write(text):
    os.write(sys.stdout.fileno(), text.encode("utf-8"))


def on_resize(_signum, _frame):
    cols, rows = size()
    record("resize", cols=cols, rows=rows)
    write(f"\r\n\x1b[33mRESIZE {cols}x{rows}\x1b[0m\r\n")


def emit_live():
    cols, rows = size()
    record("live", cols=cols, rows=rows)
    write("\x1b[38;2;0;255;0mLIVE_GREEN\x1b[0m delayed-live\r\n")


def main():
    cols, rows = size()
    record("start", cols=cols, rows=rows, term=os.environ.get("TERM"))
    signal.signal(signal.SIGWINCH, on_resize)
    write("\x1b[38;2;255;0;0mFIRST_RED\x1b[0m first-paint\r\n")
    timer = threading.Timer(2.0, emit_live)
    timer.daemon = True
    timer.start()

    while True:
        line = sys.stdin.readline()
        if not line:
            record("eof")
            return 0
        text = line.rstrip("\r\n")
        record("input", text=text)
        if text == "exit":
            return 0
        cols, rows = size()
        write(f"\r\n\x1b[36mINPUT {text} {cols}x{rows}\x1b[0m\r\n")


if __name__ == "__main__":
    raise SystemExit(main())
