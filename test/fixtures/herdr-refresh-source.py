"""Emit deterministic OSC status, title and text from one isolated PTY."""

import select
import sys
import time
from pathlib import Path

index = sys.argv[1]
if index == "echo":
    # NUL is present in live PTY bytes but leaves no cell in a repaint.
    prefix = "\0" if "mark-live" in sys.argv[2:] else ""
    count = 0
    due = time.monotonic()
    while True:
        if time.monotonic() >= due:
            count += 1
            print(f"{prefix}pulse{count}", flush=True)
            due += 0.05
        if select.select([sys.stdin], [], [], max(0, due - time.monotonic()))[0]:
            command = sys.stdin.readline()
            if not command or command.strip() == "stop":
                print(f"total{count}!", flush=True)
                break
            print("ack" + command.strip(), flush=True)
    sys.exit()

print("\033]7501;state=working\007", end="", flush=True)
for command in sys.stdin:
    if command.strip() == "exit":
        break
    if command.startswith("status "):
        print(f"\033]7501;state={command.split()[1]}\007", end="", flush=True)
        continue
    mode, count = command.split()
    while not Path("go").exists():
        time.sleep(0.005)
    for tick in range(1, int(count) + 1):
        title = f"\033]2;T{index}-{tick}\007" if mode != "text" else ""
        line = f"line{index}-{tick}\n" if mode != "title" else ""
        print(title + line, end="", flush=True)
        time.sleep(0.03)
    Path("end" + index).touch()
