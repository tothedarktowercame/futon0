# Phone1 clean-install handoff

This is the migration gate for making Phone1 the physical tt-mirror test
device.  Phone2 remains Joe's working Termux client and is not part of this
procedure.

## Current state and decisions

- Zone reaches the existing Phone1 Termux through reverse tunnel port 2222 as
  `u0_a61`; see `README-termux.md` and `~/.ssh/config`.
- `/home/joe/phone-setup.sh` and `/home/joe/phone-tunnel.sh` are reusable, but
  they are bootstrap scripts, not a backup or full restore.  The setup script
  installs OpenSSH/Termux:API, authorizes Zone, starts sshd and requests a wake
  lock.  The tunnel script maintains `2222 -> localhost:8022`.
- Joe confirms that Phone1 was backed up specifically in preparation for this
  migration.  The backup is
  `~/storage/phone1-termux-backup/2026-12-14/`; do not repeat it merely because
  an earlier version of this handoff lost the locator.  `SHA256SUMS` and
  `RESTORE-VERIFY.md` beside the archives record the 2026-12-20 verification.
- **Install the same pair as Phone2** (decided 2026-12-20; the earlier
  official-Termux/SourceForge recommendation is withdrawn).  Native Emacs must
  share Termux's Android user id so it can run Termux's git, ssh and rg; that
  needs both apps signed with the same key and declaring `sharedUserId`
  `com.termux`.  Play, F-Droid and GitHub Termux are each signed with other
  keys and cannot share.  The pair, staged in `~/storage/phone1-termux-cutover/`
  with `SHA256SUMS`:
  - `termux-app_v0.118.3+emacs-termux-builder_arm64-v8a.apk` (sha256
    `4001e77d…`), the Termux build from
    github.com/gsilvers/emacs-termux-builder, signed with the GNU Emacs key.
    Byte-identical to the APK recorded for Phone2 on 2026-12-13.
  - `emacs-32.0.50-29-arm64-v8a.apk` (sha256 `f5c74f72…`), our own build
    (`~/.cache/emacs-android-output/`, 2026-12-15), same key, `sharedUserId`
    `com.termux`.
  - `early-init.el`, which puts `/data/data/com.termux/files/usr/bin` on
    Emacs's `PATH` and `exec-path`; it goes in
    `/data/data/org.gnu.emacs/files/.emacs.d/`.
- Phone1 inventory (read-only, 2026-12-20): Galaxy S21 `SM-G991B`, Android
  15 / API 35, arm64-v8a; Termux is the Google Play build
  (`googleplay.2026.10.09`), so it must be uninstalled; no Android Emacs and
  no Termux plug-ins are installed, so there is no Emacs home to export.

## Phase 1: existing backup — verified 2026-12-20

The existing Zone backup contains:

- `termux-files.tar` (10,997,760 bytes): Termux home, including the `dexphone`
  SSH identity, SSH configuration and authorized keys, two GPG private keys,
  a 120-entry password store with a clean `git fsck`, Termux properties and the
  bootstrap/tunnel scripts;
- `termux-downloads.tar` (5,975,019,520 bytes): 29 archived downloads entries,
  including the recorded music/media and documents;
- `packages-manual.txt`, 87-row `dpkg-selections.txt`, and
  `remote-files.txt`; and
- locally computed hashes
  `a5dd52668f6567959676a3186e44e9335932432661dbd794e91c28cda54f161f`
  and `7cef0c1e78519337ad1cc832af6677cf7aa1da8e4c0fc21aa5f8142920999010`
  for the two archives respectively.

Both tar streams passed a complete read.  `termux-files.tar` was extracted into
`restore-rehearsal-20261220/` (deleted afterwards: it was a plaintext second
copy of the keys and password store); selected security/configuration files were
nonempty, and its SSH public key fingerprint is
`SHA256:0xd8/6s8013+yjQu+I4LJYMgK1XQopmfLLpifyzwBeI dexphone`.

`phone1-preflight` is a fallback and delta-capture tool, not the presumed first
step.  Run it only if the existing backup cannot be located/verified, or if
material changes since its capture need a small current supplement:

```sh
# On Phone1 Termux:
ssh zone cat code/futon0/contrib/teletype/phone1-preflight > phone1-preflight
chmod 700 phone1-preflight
./phone1-preflight
```

When used, the script writes a timestamped directory below
`~/storage/phone1-migration/` on Zone containing:

- Android release, SDK, ABI and Termux identity;
- installed Termux packages;
- visible Android Termux/Emacs package names;
- a SHA-256 manifest for every regular file in Termux home;
- `home.tar`, excluding only `.cache`; and
- checksums verified on Zone after transfer.

Phone1 has no Android Emacs installed, so there is no Emacs home to export.

## Phase 2: restore check — done

The check of the existing backup above (both tars read completely, keys and
password store present, `git fsck` clean) is the uninstall gate, and it passed
on 2026-12-20; see `RESTORE-VERIFY.md` beside the backup.  Do not keep an
extracted copy of the backup; extract into `/tmp` when a check needs one.

## Phase 3: cutover (destructive; Joe at the phone)

While the old Termux and its tunnel still work, stage the files on the phone's
shared storage, which survives uninstalling Termux:

```sh
# From Zone, before the cutover:
scp ~/storage/phone1-termux-cutover/*.apk \
    ~/storage/phone1-termux-cutover/early-init.el \
    ~/phone-setup.sh ~/phone-tunnel.sh \
    phone1:storage/downloads/
ssh phone1 'cd storage/downloads && sha256sum *.apk early-init.el'
# compare with ~/storage/phone1-termux-cutover/SHA256SUMS
```

Then, on the phone:

1. Uninstall the Play-store Termux.  Its home (and the tunnel) goes with it;
   the backup is `~/storage/phone1-termux-backup/2026-12-14/`.
2. Install `termux-app_v0.118.3+emacs-termux-builder_arm64-v8a.apk` from
   Downloads, then `emacs-32.0.50-29-arm64-v8a.apk`.  Termux first, so the
   shared user id is created by Termux.
3. Start Termux once and run `termux-setup-storage`.  The new home has no SSH
   key, so `ssh zone cat …` cannot work yet.  Run the staged
   `sh ~/storage/downloads/phone-setup.sh` (installs openssh, authorises Zone,
   starts sshd), then `ssh-keygen -t ed25519` and add the new public key to
   Zone's `~/.ssh/authorized_keys` from another terminal (Phone2 or the desk).
   Then `PORT=2222 sh ~/storage/downloads/phone-tunnel.sh`.  Once Zone reaches
   the phone, the old `dexphone` identity can be restored from the backup in
   step 4 and the temporary key removed from Zone.
4. From Zone, reinstall packages from `packages-manual.txt` and restore
   reviewed home files from `termux-files.tar`.  Do not copy the old `usr/`
   prefix over the new one.  Restore the per-device GPG/pass material only
   after checking its fingerprint; do not substitute Phone2's key.
5. From Zone over the tunnel (Termux shares Emacs's uid, so it can write
   `/data/data/org.gnu.emacs/files/.emacs.d/`): install `early-init.el`, then
   `init.el` adapted from `phone2-init.el` with its `site-lisp/`
   (tt-mirror-terminal, dramaturge-capture, emacs-extra-keys) copied from
   Phone2.  Phone2 was checked on 2026-12-20 to run exactly the staged APKs.
6. Copy `DejaVuSansMono.ttf`, `DroidSansFallbackFull.ttf` and
   `SymbolsNerdFontMono-Regular.ttf` from `~/storage/tt-mirror-emu/fonts/` to
   `/data/data/org.gnu.emacs/files/fonts/`, then restart Emacs (fonts are read
   only at startup).  Android's system fonts have no box-drawing glyphs, so
   without this the REPL separator `─` (U+2500) shows as hex boxes.  The font
   files alone were not enough on phone2: its default fontset sends
   U+2500..U+259F to "fixed", which Android lacks, so also append to
   `init.el`:

       (when (find-font (font-spec :family "DejaVu Sans Mono"))
         (set-fontset-font t '(#x2500 . #x259F) "DejaVu Sans Mono"))

   Check with `(char-displayable-p ?\x2500)`, which should name DejaVu Sans
   Mono.  Found on phone2 2026-12-21/24; the emulator fell back to DejaVu
   without the init line, so tests there missed both halves.

## Phase 4: acceptance before tt-mirror

Prove the base workstation first:

```text
Phone1 -> ssh zone                    succeeds
Phone1 -> mosh zone                   survives reconnect
Phone1 -> zone / eg                   opens its own tmux/Emacs frame
Zone   -> ssh phone1 'whoami'         returns the new Android uid
Zone   -> ssh phone1 'command -v ssh mosh tmux'  names all three
```

The Android UID will probably change after reinstall, so update the `Host
phone1` user in `~/.ssh/config` only after reading `whoami` on the new install.
Verify the new host key against `$PREFIX/etc/ssh/ssh_host_ed25519_key.pub`
before replacing the old `[localhost]:2222` known-host entry.

Finally start Android Emacs without tt-mirror and verify its version, writable
home, shared-storage permission, hardware keyboard, external display and font
coverage.  Only then stage commit `0a5fabcc` and attach it to a private mirror
host.  Port 7097 and Joe's desk Emacs are not part of Phone1 bring-up.

## Open questions

Answered by the 2026-12-20 inventory: Termux source (Play), plug-ins (none),
Android Emacs (none installed), Android version (15 / API 35).  Still open:
which music files or player state changed on Phone1 after the 2026-12-14
backup (copy anything new from `storage/` to Zone before step 1).
