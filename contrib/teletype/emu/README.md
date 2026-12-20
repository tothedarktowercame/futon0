# Android Emacs emulator

This directory drives the private headless emulator rooted at
`~/storage/tt-mirror-emu`.  It uses console port 5580, adb port 5581, and a
private adb server on port 5049.  All three listen only on localhost.  The
emulator runs in a user-systemd service because agent scopes on Zone have a
256-task limit; the service has `TasksMax=1024` and accesses KVM through
`sg kvm`.

Installed versions:

- Android SDK command-line tools 24.0, downloaded from
  `https://dl.google.com/android/repository/commandlinetools-linux-17093898_latest.zip`;
  sha256 `c71a5ad028f8cd0ed744b0876beb0007f93d082a7ba3e215685bb2b6420da9d3`.
- Android platform-tools 37.0.3, downloaded from
  `https://dl.google.com/android/repository/platform-tools_r37.0.3-linux.zip`;
  sha256 `214548146cadb2ca3508143d8a1d4be4c59de5bb837253e3ede89ed74cf450d1`.
- Android Emulator 37.3.10.0 (build 16970787), downloaded from
  `https://dl.google.com/android/repository/emulator-linux_x64-16970787.zip`;
  sha256 `a4405349d8a9c52136ab7861e5331dc40e85574bd91cb8889a298a2ff4c52e26`.
- Android 15/API-35 AOSP default x86_64 system image revision 2, downloaded
  from
  `https://dl.google.com/android/repository/sys-img/android/x86_64-35_r02.zip`;
  sha256 `6dd7de33e63ef105cf2fabea6badda1dbe7665c96d8908e5f6e1407e63ff4556`.
- GNU Emacs 31.0.50 (build 1, 2026-05-07, Android x86_64/API 35), downloaded
  from
  `https://downloads.sourceforge.net/project/android-ports-for-gnu-emacs/emacs-31.0.50-35-x86_64.apk`;
  sha256 `401cefdbd100c3c89cd729c588840947827e5c079ca48388676b4357e9a3972b`.

To recreate it, make `downloads`, `sdk`, `avd-home`, and `user-home` below
`~/storage/tt-mirror-emu`; download and verify the five named files; unzip the
command-line tools so their contents are in `sdk/cmdline-tools/latest`; then
run (with metrics disabled when using the replacement `android` CLI):

```sh
export ANDROID_SDK_ROOT=$HOME/storage/tt-mirror-emu/sdk
export ANDROID_AVD_HOME=$HOME/storage/tt-mirror-emu/avd-home
export ANDROID_USER_HOME=$HOME/storage/tt-mirror-emu/user-home
yes | "$ANDROID_SDK_ROOT/cmdline-tools/latest/bin/sdkmanager" --licenses
"$ANDROID_SDK_ROOT/cmdline-tools/latest/bin/sdkmanager" \
  platform-tools emulator 'system-images;android-35;default;x86_64'
printf 'no\n' | "$ANDROID_SDK_ROOT/cmdline-tools/latest/bin/avdmanager" \
  create avd --force --name tt-mirror-emacs \
  --package 'system-images;android-35;default;x86_64' --device pixel_2
contrib/teletype/emu/emu-start --cold
"$ANDROID_SDK_ROOT/platform-tools/adb" -P 5049 -s 127.0.0.1:5581 \
  install ~/storage/tt-mirror-emu/downloads/emacs-31.0.50-35-x86_64.apk
```

The AVD uses the Pixel 8 Pro definition's density 480 at 2992x1344 landscape.
Android Emacs starts full-screen with its tool bar disabled and a 100% default
face height.  This gives the private mirror host a 165x37 frame; full-screen
also removes the 72 px status bar and 144 px taskbar that formerly left an
unused strip below the projected frame.  `emu-start` pre-confirms Android's
one-time immersive-mode notice so cold starts remain unattended.

Android's system CJK font is a TrueType collection and its symbol font does
not contain box drawing.  Android Emacs 31's `sfnt-android` backend cannot use
OpenType or color fonts, so `emu-attach` stages the TrueType fonts already
installed on Zone: `DroidSansFallbackFull.ttf` from Ubuntu package
`fonts-droid-fallback` 1:6.0.1r16-1.1build1 (sha256
`acb6440a713d880a13a21b468ba7cd43f5a2b2934972e51be791c880730777b8`) and
`DejaVuSansMono.ttf` (sha256
`c805f9436dbc268644c1d9584f01a601a653e028e08fd74b9b949f6cf8304d88`).
It also stages Nerd Fonts' symbols-only v3.4.0 font in Emacs's user fonts
directory.  The init selects the three families for Han, box drawing, and
private-use characters respectively.  The Nerd font comes from
`https://raw.githubusercontent.com/ryanoasis/nerd-fonts/v3.4.0/patched-fonts/NerdFontsSymbolsOnly/SymbolsNerdFontMono-Regular.ttf`;
its sha256 is
`f0f624d9b474bea1662cf7e862d44aebe1ae1f6c7f9cb7a0ca5d0e5ac9561c60`.
Its hardware-keyboard flag is enabled and `emu-start` hides the software
keyboard by default.  Pass `--keyboard` to show it.  Start a cold boot with
`emu-start --cold`; ordinary `emu-start` restores the named `emacs-clean`
snapshot.  That snapshot means Emacs installed with the lexical-binding clean
init, but not attached.  `emu-stop` stops the exact user service and its
private adb server.  `emu-shot FILE` writes a PNG.

`emu-key` taps the Emacs buffer to establish focus and accepts one or more
text or key arguments.  It understands single-letter `C-` and `M-` chords,
`M-:`, and
`RET`, `TAB`, `ESC`, `DEL`, `LEFT`, `RIGHT`, `UP`, and `DOWN`, for example:

```sh
contrib/teletype/emu/emu-key M-x emacs-version RET
contrib/teletype/emu/emu-key C-x b scratch RET
```

Pass `--no-tap` when an existing minibuffer or point must not be disturbed.
`emu-keys-check KEY ...` injects a sequence and exits nonzero unless the
host's `recent-keys` tail has the same key description.  Emacs removes a
handled `C-g` from that history, so use a behavioral assertion (such as the
minibuffer closing) for sequences containing `C-g`.

Run `emu-attach` to start the private `tt-mirror-emu-host` daemon on port
37197, stage the current terminal Lisp and token, restart Android Emacs, and
wait for one authenticated client.  The snapshot connection uses
`adb reverse` directly.  Input uses a private localhost TCP listener on 47197
which `emu-input-relay.py` forwards to phoneclient's Unix socket.  The staged
init leaves the normal SSH default untouched: it locally sets the existing
token cache and input-open seams for this already-forwarded transport.
`emu-detach` stops that exact daemon and relay and removes their private cache.
Line mode is enabled on both ends by default.  To compare the direct-key path,
run `TT_MIRROR_LINE_MODE=nil emu-attach --parity`; the harness always stages
the exact `futon4a-together.el` engine beside the terminal files.
`emu-line-rearm.py` performs the full delayed-ack insertion/deletion/idle/
continued-typing check with 75 ms in each direction and records 50 phone-local
display samples in `~/storage/tt-mirror-emu/parity/tt11-line-latency.tsv`.

Line grants and live REPLs (2026-12-20).  An agent REPL changes about once
a second (status line, output above the prompt, prompt redraws).  The host now
ends a grant only when the granted input text itself changes, after the
change, not on every edit to the buffer.  On the terminal:

- a grant the host ends releases the keyboard at once; the local text goes to
  the kill ring and `*tt-mirror lost lines*` and is never submitted;
- keys typed while a grant request is unanswered are held and applied under
  the grant, or sent as keys if the host refuses it;
- ESC DEL, ESC b and ESC f are line edits under a grant, and C-x b ends the
  grant before both keys are sent;
- acknowledged input is retired on every snapshot, including the native
  frame (it used to be retired only by the text renderer).

A 110 WPM run with word and character corrections, across two stand-in REPLs
and two C-x b switches, is kept with its harness in
`~/storage/phone1-linemode-test-20261220/` (`run-emu.sh`).  Keys there are
injected as `(t . EVENT)` so that `this-command-keys-vector` sees a whole
prefix sequence, as it does for typed keys.

To test a modified terminal tree without changing the working copy, put
`tt-mirror-model.el`, `tt-mirror-native-frame.el`, and
`tt-mirror-terminal.el` together and set `TT_MIRROR_TERMINAL_SOURCE`:

```sh
TT_MIRROR_TERMINAL_SOURCE=$HOME/storage/tt-mirror-emu/reload-scratch \
  contrib/teletype/emu/emu-attach
```

The earlier `*Warnings*` split came from the generated init lacking a
lexical-binding file variable while assigning a lambda to the input opener.
Both the clean and attached init files now declare lexical binding, and the
clean snapshot has no warnings window.

The AOSP image permits `adb root`.  Root can stage startup files below
`/data/data/org.gnu.emacs/files/`; set their owner to the package directory's
numeric uid.  After installing and preparing Emacs, save the quick-boot image
with:

```sh
adb -P 5049 -s 127.0.0.1:5581 emu avd snapshot save emacs-clean
```
