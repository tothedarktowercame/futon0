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
- Android Emacs and Termux do not inherently conflict.  Remove Termux only when
  changing from its present signing authority to the selected official build.
  Remove Android Emacs only if its installed signature cannot update to the
  selected Android-port APK.  Android deletes an app's private data on
  uninstall.
- Prefer Termux stable `0.118.3`, not the `0.119.0-beta.3` prerelease.  Every
  Termux plug-in (API, Boot, and any others inventory finds) must come from the
  same signing source as the Termux app.
- For an ARM64 phone on Android 15 or newer, the current Android-port candidate
  is `emacs-32.0.50-35-arm64-v8a.apk`.  Use the ordinary build unless shared
  Termux/Emacs Unix identity is an explicit requirement; tt-mirror itself does
  not require that identity.

Official release indexes checked 2026-12-20:

- Termux: <https://github.com/termux/termux-app/releases>
- Android Emacs: <https://sourceforge.net/projects/android-ports-for-gnu-emacs/files/>

Record exact download URLs and SHA-256 values after downloading; “latest” is
not a reproducible installation identity.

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
`restore-rehearsal-20261220/`; selected security/configuration files were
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

Android Emacs's private home is not readable from Termux.  Before uninstalling
Emacs, use that Emacs to copy any wanted init, fonts, auth data and local files
to a named shared-storage export directory.  Hash and copy that directory to
the same Zone migration directory.  Do not assume the tt-mirror staging files
in Downloads are a backup of Emacs home.

## Phase 2: restore rehearsal — the uninstall gate

On Zone, extract both archives into a new scratch directory under
`~/storage/phone1-migration/`, never over a live home:

```sh
run=~/storage/phone1-migration/phone1-YYYYMMDDTHHMMSSZ
rehearsal="$run/rehearsal"
mkdir "$rehearsal"
tar -C "$rehearsal" -xf "$run/inventory.tar"
mkdir "$rehearsal/home"
tar -C "$rehearsal/home" -xf "$run/home.tar"
(cd "$run" && sha256sum -c SHA256SUMS)
```

Then verify at least:

1. `.ssh/id_ed25519`, `.ssh/config` and `authorized_keys` are present and their
   fingerprints agree with the current Phone1/Zone records.
2. `.password-store`, `.gnupg`, shell configuration, Termux properties, tunnel
   scripts and any music/listening state expected on Phone1 are present.
3. `termux-packages.txt` is readable and names `openssh`, `mosh`, `tmux`,
   `termux-api`, `gnupg`, `pass`, and other packages actually relied on.
4. The Android Emacs shared export is present and hashed.
5. One selected file is restored from `home.tar` into a second empty directory
   and is byte-identical to its manifest entry.

Only a recorded pass of those five checks authorizes uninstall.  A tar command
returning zero by itself is not a restore rehearsal.  This verifies the backup
already made; it does not require making the same backup again.

## Phase 3: cutover (destructive; schedule a window)

Before this phase, download and hash the chosen APKs on Zone and make adb reach
Phone1 through a path independent of the Termux instance being removed.  The
reverse SSH tunnel dies with Termux, so it cannot be the installation channel.
Use USB or Android wireless debugging and prove `adb shell getprop
ro.product.cpu.abi` works first.

During the window:

1. Stop the Phone1 reverse tunnel and record that port 2222 is no longer the
   active access path.
2. Uninstall Termux and all signature-coupled Termux plug-ins together.
3. Install stable Termux plus matching-source API and Boot plug-ins.
4. If required by signature mismatch, uninstall old Android Emacs and install
   the pinned ARM64 Android-port APK.
5. Start Termux once, run `termux-setup-storage`, then use a temporary adb push
   or shared-storage copy to place the bootstrap scripts in the new home.
6. Reinstall packages from the recorded list.  Do not copy the old `usr/`
   prefix over the new one; restore reviewed home files instead.
7. Run `/home/joe/phone-setup.sh` with `PORT=2222`, then
   `/home/joe/phone-tunnel.sh` with `PORT=2222`.
8. Restore the per-device GPG/pass material only after checking its fingerprint;
   do not substitute Phone2's key.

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

## Open questions at handoff

1. What Termux signing source is installed on Phone1 now, and which plug-ins
   share it?
2. What Android Emacs package/signature/version is installed now?
3. Does Phone1 run Android 15+, making the API-35 Emacs APK appropriate?
4. Which music files or player state changed after the backup capture?
5. Which non-Termux adb route will remain available across uninstall?

Answer those from Phase 1 evidence, not memory.  Until then the task is ready
for inventory but blocked from uninstall.
