#!/usr/bin/env python3
"""Measure private emulator mirror and tty acknowledgement latency."""

import pathlib
import statistics
import subprocess
import time

ROOT = pathlib.Path("/home/joe/storage/tt-mirror-emu")
HERE = pathlib.Path(__file__).resolve().parent
ADB = [str(ROOT / "sdk/platform-tools/adb"), "-P", "5049", "-s", "127.0.0.1:5581"]
SERVER = "tt-mirror-emu-host"
OUT = ROOT / "parity/latency.tsv"


def run(argv, **kwargs):
    return subprocess.run(argv, check=True, text=True, capture_output=True, **kwargs).stdout.strip()


def elisp(form):
    return run(["emacsclient", "-s", SERVER, "-e", form])


def relay(delay):
    subprocess.run(["systemctl", "--user", "stop", "tt-mirror-emu-input-relay.service"],
                   check=False, stdout=subprocess.DEVNULL)
    for _ in range(40):
        state = run(["systemctl", "--user", "show", "tt-mirror-emu-input-relay.service",
                     "-p", "LoadState", "--value"])
        if state == "not-found":
            break
        time.sleep(.1)
    run(["systemd-run", "--user", "--unit=tt-mirror-emu-input-relay", "--collect",
         "--property=TasksMax=64", str(HERE / "emu-input-relay.py"), "47197",
         str(ROOT / "host/cache/37197.input.sock"), str(delay)])


def mirror_rows(delay):
    relay(delay / 2)
    time.sleep(3)
    elisp("(progn (advice-remove 'tt-mirror--send #'tt-parity-delay-send) "
          "(defun tt-parity-delay-send (&rest _) (when (> tt-parity-delay 0) "
          "(sleep-for (/ tt-parity-delay 2000.0)))) "
          f"(setq tt-parity-delay {delay}) "
          "(advice-add 'tt-mirror--send :before #'tt-parity-delay-send) "
          "(with-selected-frame tt-mirror--frame (delete-other-windows) "
          "(switch-to-buffer (get-buffer-create \"*parity-latency*\")) "
          "(erase-buffer) (emacs-lisp-mode)))")
    run(ADB + ["shell", "input", "tap", "300", "500"])
    rows = []
    for i in range(50):
        before = int(elisp("(or (process-get (car tt-mirror--clients) 'tt-mirror-acked-snapshot-seq) 0)"))
        started = time.monotonic_ns()
        run(ADB + ["shell", "input", "text", chr(97 + i % 26)])
        deadline = time.monotonic() + 3
        while time.monotonic() < deadline:
            ack, size = elisp("(let ((p (car tt-mirror--clients))) (list (or (process-get p 'tt-mirror-acked-snapshot-seq) 0) (or (process-get p 'tt-mirror-last-wire-size) 0)))").strip("()").split()
            if int(ack) > before:
                elapsed = (time.monotonic_ns() - started) / 1e6
                rows.append((f"mirror-{delay}ms", i + 1, elapsed, int(size)))
                break
            time.sleep(.005)
        remaining = .125 - (time.monotonic_ns() - started) / 1e9
        if remaining > 0:
            time.sleep(remaining)
    return rows


def tty_rows():
    session = "tt-parity-latency"
    subprocess.run(["tmux", "kill-session", "-t", session], stdout=subprocess.DEVNULL,
                   stderr=subprocess.DEVNULL)
    run(["tmux", "new-session", "-d", "-s", session, "-x", "135", "-y", "24"])
    run(["tmux", "send-keys", "-t", session, f"emacsclient -t -s {SERVER}", "Enter"])
    time.sleep(1)
    run(["tmux", "send-keys", "-t", session, "C-x", "b", "*parity-tty-latency*", "Enter"])
    time.sleep(.3)
    rows, expected = [], ""
    for i in range(50):
        char = chr(97 + i % 26)
        expected += char
        started = time.monotonic_ns()
        run(["tmux", "send-keys", "-t", session, "-l", char])
        while time.monotonic() - started / 1e9 < 3:
            pane = run(["tmux", "capture-pane", "-t", session, "-p"])
            if expected in pane:
                rows.append(("tty", i + 1, (time.monotonic_ns() - started) / 1e6, 0))
                break
            time.sleep(.002)
        remaining = .125 - (time.monotonic_ns() - started) / 1e9
        if remaining > 0:
            time.sleep(remaining)
    subprocess.run(["tmux", "kill-session", "-t", session], check=False)
    return rows


def main():
    rows = mirror_rows(0) + mirror_rows(150) + tty_rows()
    OUT.write_text("surface\tkey\tlatency_ms\tsnapshot_bytes\n" + "".join(
        f"{surface}\t{key}\t{latency:.3f}\t{size}\n"
        for surface, key, latency, size in rows))
    for surface in ("mirror-0ms", "mirror-150ms", "tty"):
        values = [row[2] for row in rows if row[0] == surface]
        p90 = sorted(values)[int(.9 * len(values)) - 1]
        print(surface, f"n={len(values)} median={statistics.median(values):.1f} "
              f"p90={p90:.1f} max={max(values):.1f}")
    elisp("(progn (advice-remove 'tt-mirror--send #'tt-parity-delay-send) t)")
    relay(0)


if __name__ == "__main__":
    main()
