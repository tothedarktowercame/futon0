#!/usr/bin/env python3
"""Deterministic delayed-ack and local-latency checks for RGA line mode."""

import os
import pathlib
import statistics
import subprocess
import time

HERE = pathlib.Path(__file__).resolve().parent
ROOT = pathlib.Path("/home/joe/storage/tt-mirror-emu")
ADB = [str(ROOT / "sdk/platform-tools/adb"), "-P", "5049", "-s",
       "127.0.0.1:5581"]
SERVER = "tt-mirror-emu-host"
REMOTE_TRACE = "/data/data/org.gnu.emacs/files/tt-line-latency.tsv"
OUTPUT = ROOT / "parity/tt11-line-latency.tsv"


def run(argv, **kwargs):
    return subprocess.run(argv, check=True, text=True, capture_output=True,
                          **kwargs).stdout.strip()


def elisp(form):
    return run(["emacsclient", "-s", SERVER, "-e", form])


def host_text(buffer):
    return elisp(f'(with-current-buffer "{buffer}" (buffer-string))').strip('"')


def wait_for(predicate, seconds=8):
    deadline = time.monotonic() + seconds
    while time.monotonic() < deadline:
        value = predicate()
        if value:
            return value
        time.sleep(.05)
    raise RuntimeError("timed out waiting for emulator line-mode state")


def select_input_buffer(name):
    elisp(f'''(with-selected-frame tt-mirror--frame
      (let ((buffer (get-buffer-create "{name}")))
        (switch-to-buffer buffer) (erase-buffer) (insert "prompt> ")
        (setq-local agent-chat--input-start (copy-marker 9))
        (goto-char (point-max))))''')
    form = (f'(and tt-mirror--line-grant '
            f'(eq (plist-get tt-mirror--line-grant :buffer) '
            f'(get-buffer "{name}")) '
            f'(plist-get tt-mirror--line-grant :id))')
    grant = wait_for(lambda: (value := elisp(form)) != "nil"
                     and value.strip('"'))
    # The host grants in its control filter before the delayed snapshot reaches
    # Android.  Do not type until the terminal has had one full shaped RTT.
    time.sleep(.6)
    return grant


def emu_key(key):
    run([str(HERE / "emu-key"), "--no-tap", key])


def trace_values():
    result = subprocess.run(ADB + ["shell", "cat", REMOTE_TRACE], text=True,
                            capture_output=True)
    if result.returncode:
        return []
    return [float(line) for line in result.stdout.splitlines() if line.strip()]


def device_clock_offset(count=12):
    """Return device wall clock minus Zone wall clock at the tightest probe."""
    probes = []
    for _ in range(count):
        before = time.time()
        device = float(run(ADB + ["shell", "date", "+%s.%N"]))
        after = time.time()
        probes.append((after - before, device - ((before + after) / 2)))
    return min(probes)[1]


def restore_relay():
    subprocess.run(["systemctl", "--user", "stop",
                    "tt-mirror-emu-input-relay.service"],
                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    for _ in range(40):
        state = run(["systemctl", "--user", "show",
                     "tt-mirror-emu-input-relay.service", "-p", "LoadState",
                     "--value"])
        if state == "not-found":
            break
        time.sleep(.1)
    run(["systemd-run", "--user", "--unit=tt-mirror-emu-input-relay",
         "--collect", "--property=TasksMax=64",
         str(HERE / "emu-input-relay.py"), "47197",
         str(ROOT / "host/cache/37197.input.sock"), "0"])


def main():
    env = os.environ.copy()
    env.update(TT_MIRROR_LINE_MODE="t", TT_MIRROR_INPUT_DELAY_MS="75",
               TT_MIRROR_LINE_TRACE_FILE=REMOTE_TRACE)
    run([str(HERE / "emu-detach")])
    run([str(HERE / "emu-attach"), "--parity"], env=env)
    subprocess.run(ADB + ["shell", "rm", "-f", REMOTE_TRACE], check=True)
    elisp("""(progn
      (advice-remove 'tt-mirror--send #'tt-line-rearm-delay-send)
      (defun tt-line-rearm-delay-send (&rest _) (sleep-for 0.075))
      (advice-add 'tt-mirror--send :before #'tt-line-rearm-delay-send))""")
    try:
        select_input_buffer("*tt11-rearm*")
        for key in "abcd":
            emu_key(key)
        emu_key("DEL")
        emu_key("DEL")
        time.sleep(.8)                 # idle with an acknowledged live grant
        for key in "efgh":            # continued typing while acks trail keys
            emu_key(key)
            time.sleep(.125)
        expected = "prompt> abefgh"
        wait_for(lambda: host_text("*tt11-rearm*") == expected)
        deterministic = host_text("*tt11-rearm*")

        # Keep the same grant for the latency phase.  Switching host buffers
        # while it is live is intentionally a competing edit and would leave
        # the phone's retained text conflicted; restarting Android instead
        # would manufacture an owner-drop message in the capture.
        subprocess.run(ADB + ["shell", "rm", "-f", REMOTE_TRACE], check=True)
        run(ADB + ["shell", "input", "tap", "300", "500"])

        rows = []
        offsets = []
        for index in range(50):
            char = chr(97 + index % 26)
            clock_offset = device_clock_offset(3)
            offsets.append(clock_offset)
            started = time.time()
            run(ADB + ["shell", "input", "text", char])
            values = wait_for(lambda: (v := trace_values())
                              and len(v) > index and v)
            latency = (values[index] - clock_offset - started) * 1000
            rows.append((index + 1, char, latency))
            remaining = .125 - (time.time() - started)
            if remaining > 0:
                time.sleep(remaining)

        expected_latency = deterministic + "".join(chr(97 + i % 26)
                                                      for i in range(50))
        wait_for(lambda: host_text("*tt11-rearm*") == expected_latency)
        run([str(HERE / "emu-shot"),
             str(ROOT / "parity/tt11-line-rearm.png")])
        OUTPUT.write_text("key\tchar\tlocal_display_ms\n" + "".join(
            f"{number}\t{char}\t{latency:.3f}\n"
            for number, char, latency in rows))
        values = [row[2] for row in rows]
        p90 = sorted(values)[44]
        print(f"delayed-ack-final={deterministic!r}")
        print(f"latency n=50 median={statistics.median(values):.1f} "
              f"p90={p90:.1f} max={max(values):.1f}")
        print(f"device-clock-offset-ms={statistics.median(offsets) * 1000:.1f}")
        print(f"latency-file={OUTPUT}")
    finally:
        subprocess.run(["emacsclient", "-s", SERVER, "-e",
                        "(advice-remove 'tt-mirror--send "
                        "#'tt-line-rearm-delay-send)"],
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        restore_relay()


if __name__ == "__main__":
    main()
