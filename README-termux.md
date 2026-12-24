# Termux, DeX, and the phone-as-workstation

Everything worked out on 2026-08-12 while setting Zone up as the main machine.
Items marked **[verified]** were actually tested from Dionysus against Zone;
anything about the *phone* is untested, because there was no phone in the loop.

Context: Dionysus goes back to its employer, Zone becomes the main machine, and
the phone (Samsung + DeX + Termux) becomes a client. Related:
`~/code/DEX-SETUP.md`.

---

## 1. How the connection works (current as of 2026-09-23)

Four layers, each there for one reason:

```
Termux on the phone
  └─ mosh          survives network changes (wifi ↔ cellular, sleep ↔ wake)
      └─ tmux      survives mosh itself crashing, so you can reconnect
          └─ emacsclient -t  one screen onto…
              └─ emacs-graph.service  the one Emacs, which holds all the buffers
```

### The commands

| On | Command | What you get |
|---|---|---|
| phone | `zone` | mosh to Zone, then `tm`: a shell under tmux |
| phone | `zone-bare` | mosh to Zone, no tmux (escape hatch) |
| Zone | `eg` | Emacs in this terminal (starts the daemon if needed) |
| Zone | `tm` | a shell under tmux in this terminal |

`~/bin/eg` and `~/bin/tm` are scripts, not shell functions, so they also work as
the remote command of a mosh call (`mosh zone -- /home/joe/bin/eg`). Any
argument, like the phone's `tm dex`, is ignored and kept only so old aliases
still work.

### Every terminal is independent

**Nothing is shared or mirrored between terminals.** Each Termux window gets
its own tmux session and, under `eg`, its own Emacs frame. Emacs is where the
sharing happens: all the frames show buffers from the same daemon, so a file
open in one terminal is open in all of them, but each screen shows what you
choose.

(Until 2026-09-23, `tm dex` / `tm phone` attached grouped sessions onto a shared
`main`. Every terminal that ran `tm dex` joined the same session, so they
mirrored each other. That design is gone. Do not bring back session groups.)

### What survives what

- **Network change:** mosh reconnects on its own.
- **mosh-client crash** (it aborts when the screen briefly reports zero height,
  e.g. on rotation or a DeX display switch, README-emacs.md §3): run `zone`,
  `eg` or `tm` again. They **reattach the oldest session with nobody attached**,
  so you land back where you were (`eN` sessions for `eg`, any session for
  `tm`). If there is none, you get a new one.
- **Emacs daemon crash:** systemd restarts it in about 5 s (README-emacs.md
  §7.5, and §8 for the crashes themselves). Buffers you had not saved are lost.
  The `emacsclient` in each terminal exits, and `eg` then **restores the
  terminal** (sane tty modes, alternate screen off, cursor on) and leaves you
  at a shell. Run `eg` again.
- **Zone reboot:** tmux sessions are gone; the daemon starts again at boot
  (unit enabled, user linger on).

### tmux stays out of the way

tmux is here only as crash insurance for mosh. Its visible features are turned
off in `~/.tmux.conf`:

- **no status bar** (`status off`);
- **mouse off**. With it on, tmux swallowed Termux's long-press, so text
  could not be selected or copied. The cost is that swiping no longer scrolls
  tmux's history;
- **prefix is `C-]`, not `C-b`**, so `C-b` (backward-char) reaches Emacs.
  Detach is `C-]` `d`; press `C-]` twice to send one to Emacs
  (abort-recursive-edit).

### If a terminal looks frozen

It is almost always a screen left behind by a dead Emacs: the shell underneath
is fine, but the pane is still on Emacs's alternate screen. Terminals opened
with the current `eg` restore themselves. For an older one, on Zone:

```bash
tmux list-panes -a -F '#{session_name} #{pane_current_command} alt=#{alternate_on}'
tmux respawn-pane -k -t <session>    # only if that pane is an idle shell
```

`respawn-pane -k` kills whatever runs in the pane, so check it is a plain shell
first. Typing `reset` into the pane is not enough: it does not bring the screen
back.

To see who is attached to what:
`tmux list-clients -F '#{client_tty} #{client_session} #{client_activity}'`. A
stale mosh client can stay attached for days.

---

## 2. Getting mosh working

```bash
pkg update && pkg install openssh mosh
```

Two things bite, in this order.

**The locale.** mosh refuses to start without a UTF-8 locale, and says so
obscurely:

```
mosh-server needs a UTF-8 native character set.
The locale specified by the environment is invalid.
```

Termux often starts with `LANG` unset:

```bash
echo 'export LANG=en_US.UTF-8'  >> ~/.bashrc
echo 'export LC_ALL=en_US.UTF-8' >> ~/.bashrc
source ~/.bashrc
```

mosh sends your *local* locale to the server, so it is the **phone's** `LANG`
that matters — Zone being `en_GB.UTF-8` will not save you.

**`mosh-server` must be findable over a non-interactive ssh.** mosh SSHes in and
runs `mosh-server`; if it is not on the *non-login* PATH you get a confusing
"Nothing received from server" hang rather than a clear error. **[verified]**
Zone is fine: `/usr/bin/mosh-server`, on the default PATH. Escape hatch if it
ever is not:

```bash
mosh --server=/usr/bin/mosh-server zone
```

**Test in stages**, so a failure says which layer broke:

```bash
ssh zone                       # 1. auth + network
ssh zone 'mosh-server --help'  # 2. server binary reachable non-interactively
mosh zone                      # 3. the UDP path
mosh zone -- /home/joe/bin/tm              # 4. the real thing (§1)
```

Step 3 is the one that fails on a hostile network — mosh needs **UDP
60000–61000** outbound. **[verified]** open from Dionysus; a mobile carrier can
still block it independently. Symptom: ssh authenticates fine, then mosh hangs
at "Connecting...". If that happens on cellular but not wifi, that is the cause,
and plain `ssh` + `tmux` still works as a fallback — you only lose roaming.

**[verified]** the `dexphone` ed25519 key is already in Zone's
`authorized_keys`. Auth is done; nothing to generate. **Re-verified 2026-08-17**
— the `dexphone` comment is present, 2 keys authorised in total.

**Verify Zone's host key on the phone rather than blind-accepting it.** The phone
has no prior `known_hosts` to cross-check against, which per
`README-secrets.md` §5 is exactly the case where a fingerprint has to be carried
in out-of-band. Zone's, read from Zone's own `/etc/ssh/ssh_host_*_key.pub` over an
authenticated session and cross-checked against Dionysus's `known_hosts`
(**both sources agree**, 2026-08-17):

```
ED25519  SHA256:rD4PiQkdU1UwjPsIeXiUKApqxK0azy+hiMyjl03+CFA
RSA      SHA256:+LGf1iffhmx9AlqbSRwD9AzWJZL1JCUqpFBa4FmolLU
```

Compare what the phone shows on first connect against the ED25519 line. Dionysus
is the second source, so **do this before the handback** — afterwards there is no
independent path left to confirm it.

### Zone-side prerequisites — all re-verified 2026-08-17

Nothing on Zone is blocking; the remaining work is entirely phone-side.

| | |
|---|---|
| sshd port | **22** — so `-R 2222:…` cannot collide, and 2222 is confirmed free |
| `allowtcpforwarding` | `yes` |
| `gatewayports` | `no` (tunnel binds Zone's loopback only — keep it) |
| `mosh-server` | `/usr/bin/mosh-server`, on the default non-login PATH |
| `tmux` | `/usr/bin/tmux` |
| locale | `LANG=en_GB.UTF-8` |
| `.tmux.conf` | all three claimed settings present; `mouse on`, `history-limit 50000` confirmed live |
| `dexphone` key | present in `authorized_keys` |

Termux `~/.ssh/config`:

```
Host zone
    HostName <zone-address>
    User joe
    IdentityFile ~/.ssh/id_ed25519
    ServerAliveInterval 30
```

---

## 3. SSHing *into* the phone

Yes, this works — Termux ships a real OpenSSH server.

```bash
pkg install openssh
passwd                  # or put a key in ~/.ssh/authorized_keys (better)
sshd                    # start it
whoami                  # your username, e.g. u0_a123
```

**Termux's sshd listens on 8022, not 22** — Android forbids unprivileged binding
below 1024. So: `ssh -p 8022 u0_a123@<phone-ip>`.

Two Android-specific gotchas: run `termux-wake-lock` and exempt Termux from
battery optimisation, or Android kills sshd when the screen sleeps. And `sshd`
does not survive a reboot unless you install the **Termux:Boot** addon.

**On a LAN that is the whole story. Over the internet it is not** — mobile
carriers put you behind CGNAT, so the phone has no reachable address. That is
the real obstacle, not Termux.

**Reach it through Zone instead.** **[verified]** Zone's sshd has
`allowtcpforwarding yes`, so:

```bash
# on the phone, keep this running
ssh -N -R 2222:localhost:8022 zone

# then from anywhere
ssh zone -t 'ssh -p 2222 u0_a123@localhost'
```

**[verified]** Zone has `gatewayports no`, so the tunnel binds to Zone's
loopback only. That is the safe default and is fine here, since you reach it by
SSHing into Zone first. Do not change it.

### **[verified] 2026-08-17 — the whole path works.** No longer theoretical.

```
Zone → ssh -p 2222 u0_a61@localhost                 → phone
anywhere → ssh zone -t "ssh -p 2222 u0_a61@localhost" → phone
```

Confirmed from Zone's side, not just by the prompt looking right: `ss -tlnp`
showed `127.0.0.1:2222` **and** `[::1]:2222` bound (loopback only — `gatewayports
no` doing its job), and the hop returned `REACHED:u0_a61 on Android`. The phone's
username is **`u0_a61`**.

Phone host key, verified two ways per `README-secrets.md` §5 — its own
`$PREFIX/etc/ssh/ssh_host_ed25519_key.pub`, and what Zone recorded on first
connect. Both agree:

```
ED25519  SHA256:semcbnLwtEmwp3Mx5ef3eHmuR//JWka8xrpFYF0mlEs
```

**Zone will not notice a dead tunnel.** `sshd -T` on Zone reports
**`clientaliveinterval 0`**, so it never probes idle clients. A sleeping phone
therefore leaves port 2222 **bound**, the next rebind fails, and you get a tunnel
that looks up but routes to a dead socket — silent-wrong, the worst shape. Fix it
from the phone end, which needs no server change:

```sh
ssh -N -R 2222:localhost:8022 zone \
    -o ServerAliveInterval=30 -o ServerAliveCountMax=3 \
    -o ExitOnForwardFailure=yes
```

`ServerAlive*` makes the phone notice and exit; `ExitOnForwardFailure` makes a
failed rebind **loud instead of pretending to work**. Wrap in a retry loop —
`autossh` is not installed on Zone and would have to be on the phone anyway.

**Don't retype any of this on a touch keyboard.** Two scripts live on Zone;
pull them rather than transcribing, so the content arrives byte-exact:

```sh
ssh zone cat phone-setup.sh  > s.sh && less s.sh && sh s.sh   # idempotent
ssh zone cat phone-tunnel.sh > t.sh && sh t.sh                # leave running
```

`phone-setup.sh` installs openssh, appends Zone's public key to the phone's
`authorized_keys` (with a trailing-newline guard so it cannot corrupt an existing
entry), starts `sshd` only if not already running, takes the wake-lock, and prints
the `u0_aNNN` username. They are also displayed in tmux `main:scratch` on Zone.

Clipboard *does* work in Termux (long-press, plus `termux-clipboard-get/set` once
`termux-api` and the Termux:API app are installed) — but a tmux copy lands in
tmux's own buffer **on Zone** and does not reach the phone's clipboard, and long
keys are where silent truncation costs an hour. Pulling the file avoids both.

Still manual, once each: battery-optimisation exemption, and the **Termux:Boot**
addon so `sshd` survives a reboot.

**Tailscale is the better answer if this becomes routine.** Not installed on
Zone as of today. It handles CGNAT properly, gives every device a stable
address, survives network changes, and needs no tunnel babysitting. One tailnet
across Zone + phone (+ Dionysus while it lasts) would make all of the above
simpler than the hand-rolled version.

Worth deciding *what for* first: moving files is often nicer via Syncthing, or
`termux-setup-storage` plus rsync **to** Zone. sshd into the phone earns its
keep when you want to *run* something there, or pull photos and recordings.

---

## 4. Keyboard: Dvorak on the Kinesis Advantage 2

**The situation.** Dvorak is done in *software* on the Linux side — sway sets
`xkb_layout us` / `xkb_variant dvorak` globally, and the Kinesis
(`10730:258:Kinesis_Advantage2_Keyboard`) gets a per-device override to
`~/.config/xkb/kinesis.xkb`: 1,960 lines, 219 key definitions. The keyboard
itself sends QWERTY.

That file is not plain Dvorak. `<AC02>` is a four-level semialphabetic key
giving `o` / `O` / **`Left`**, with a second group also mapping to `Left` —
**arrow keys on the home row via modifier levels**, plus dead keys on level 4.

**Android has no XKB, so none of that transfers.** No Termux package can help;
layout lives below the terminal, not in it.

Three options, in the order worth trying:

1. **Android's physical-keyboard layout → Dvorak** (Settings → General
   management → Physical keyboard). Instant, free, changes nothing on the Linux
   side. You get standard Dvorak and **lose the home-row arrows and levels 3–4**.
2. **Kinesis onboard remapping via the v-Drive.** Puts the layout in firmware so
   it transfers to any host with no config. Two problems: it would
   **double-translate under sway** (which already applies Dvorak) unless the
   Kinesis input block is changed to plain `us` and kept in sync forever; and the
   onboard system is a *scancode remapper* with no notion of modifier levels or
   dead keys, so the home-row arrows almost certainly cannot be reproduced.
3. **External Keyboard Helper Pro** (Android app). The only thing supporting
   genuinely custom physical-keyboard layouts with multiple levels — closest
   analogue to XKB. Paid, fiddly, untried.

Start with (1) and treat it as a test of how much the custom levels are actually
missed away from the desk. **Never do (1) and (2) at once** — that is the
double-translation case, and it produces convincing-looking garbage rather than
an obvious error.

---

## 5. Termux ergonomics

**Turn on the extra-keys row** — without it terminal Emacs is unusable on a
touch keyboard, because there is no ESC and no Ctrl. In
`~/.termux/termux.properties`:

```
extra-keys = [['ESC','/','-','HOME','UP','END','PGUP'], \
              ['TAB','CTRL','ALT','LEFT','DOWN','RIGHT','PGDN']]
```

Then `termux-reload-settings`. Matters less with a DeX hardware keyboard, but it
is what makes the phone-only fallback survivable.

**No fullscreen on Android 17 (2026-12-24).** After phone2 (Pixel 8 Pro) took
Android 17, the extra-keys row sat about one keyboard height above the
keyboard: Termux 0.118.3 (targetSdk 28) subtracted the keyboard twice. Turning
off `use-fullscreen-workaround` alone did not fix it. What fixed it, in
`~/.termux/termux.properties`:

```
fullscreen = false
# use-fullscreen-workaround = true
```

then `termux-reload-settings` **and** swiping Termux away and reopening it
(the reload alone left the old layout; swiping away keeps the sessions). The
previous file is `~/.termux/termux.properties.bak-20261224` on phone2.

**Zone's `~/.tmux.conf`** is tuned to stay out of the way: mouse off, prefix
`C-]`, no status bar (§1). It also keeps `escape-time 0` (no ESC lag over mosh), 50k
scrollback and vi copy-mode. `aggressive-resize on` is still set but matters
little now that no two terminals share a session.

**Untested:** whether mathematical unicode (`⊣`, `⧄`, `≐`) renders in Termux or
comes out as boxes. Affects reading pattern files, not running anything.

---

## 6. The physical bit

The Advantage 2 is **wired USB-A**, and DeX uses the phone's single USB-C port,
which the monitor also wants. You need a USB-C hub with HDMI + USB-A **and power
passthrough** — driving a display plus a keyboard will flatten the phone
otherwise. Worth testing before committing to the setup.

---

## 7. Passwords on the phone

The store now lives on **Zone**, not on Dionysus. **[verified]** 2026-08-17:

```
sec  ed25519/05B0D5246477D771  2026-08-17 [SC] [expires 2029-08-16]
ssb  cv25519/0B84F53B943B2184  [E]
~/.password-store   61 entries, git-initialised
```

61 logins exported from Firefox and imported as `firefox/<host>/<username>`;
**[verified]** all 61 are encrypted to the cv25519 subkey, so all are recoverable
with the passphrase. The old GPG key is dead — its passphrase was not remembered
and not cached — and its four `pass` entries were Linode credentials, which get
**rotated, not recovered**. That is the whole reason this store was rebuilt.

### **[verified] 2026-08-17 — done, and the phone can read the store.**

```
.gpg-id  E423CC2085636DA3C675702805B0D5246477D771   Zone
         60AF16A0FA0E9C6E80F060D2D1A1F83AD5D1C737   phone ("Joe (phone)")
entries encrypted to 2+ recipients:  61 / 61
```

### How this works, for someone new to GPG

A `pass` entry is just a file encrypted to one or more **recipients**. A recipient
is a *public* key; anyone holding the matching *secret* key can decrypt. So:

- `.gpg-id` in the store lists the recipients. `pass init <fpr> <fpr>` rewrites
  that list and **re-encrypts every entry** to all of them.
- With two recipients, Zone and the phone can each read all 61 entries **using
  their own separate keys**. Neither holds the other's secret key.
- That is what removes the single point of failure. Copying one key to both
  devices would look equivalent and would not be: losing either device would then
  mean rotating everything, instead of deleting one fingerprint.

Passphrases are per-key, so the phone's passphrase is its own and Zone's is
unchanged. Losing a *passphrase* is unrecoverable — see `README-secrets.md` §4,
which exists because that is exactly how the previous key was lost.

### The procedure — three steps, in this order

Scripts live on Zone; pull them rather than typing on a touch keyboard, and they
are also shown in tmux `main:scratch`.

```sh
# 1. on the PHONE — generates its own key, sends only the PUBLIC half to Zone
ssh zone cat phone-pass-1.sh > p1.sh && less p1.sh && sh p1.sh

# 2. on ZONE — re-encrypts all entries to both keys (asks for your ZONE passphrase)
sh ~/zone-pass-add.sh

# 3. on the PHONE — clones, then PROVES it can decrypt
ssh zone cat phone-pass-2.sh > p2.sh && sh p2.sh
```

**Order matters.** Cloning before step 2 gives a store encrypted only to Zone's
key: it clones cleanly and cannot be read. Step 3 checks by actually running
`pass show`, not by looking for files, and says which step is missing if it fails.
Step 2 **refuses** if the phone's fingerprint equals Zone's, since that would mean
a copied key.

### Syncing afterwards — it is just git

The store *is* a git repo, and `pass git …` passes straight through to git.

```sh
pass git pull        # on the phone, before reading — get Zone's additions
pass insert some/new-thing
pass git push        # send it back to Zone
```

**Zone is the origin.** The phone's clone has Zone as `origin`; Zone itself has
**no remote**, so `pass git push` on *Zone* has nowhere to go — on Zone you just
`pass insert` and let the phone pull.

**[verified] one setting was needed for this to work.** Zone's store is a normal
non-bare checkout, so an incoming push to its checked-out `master` is refused by
default (`receive.denyCurrentBranch` unset → `refuse`). Set once on Zone:

```sh
git -C ~/.password-store config receive.denyCurrentBranch updateInstead
```

`updateInstead` accepts a push **only when Zone's worktree is clean** and updates
it to match — right for this shape, where Zone is a working copy rather than a
bare hub. If you ever get a rejected push, check for uncommitted changes on Zone
first.

### If a device is lost

Revocation is one command on Zone — re-run `pass init` listing only the
fingerprints you still trust:

```sh
pass init E423CC2085636DA3C675702805B0D5246477D771     # phone's fpr omitted
```

Every entry is re-encrypted without the lost device. The passwords themselves
only need rotating if you think the device was compromised rather than merely
lost — which is the whole benefit of per-device keys.

---

**The mechanism, if you want it in one place.** `pass` encrypts each entry to any
number of recipients, so the phone gets its *own* key and is added as a second
recipient:

```bash
# on the phone (Termux)
pkg install gnupg pass git
gpg --quick-generate-key "Joe (phone) <holtzermann17@gmail.com>" default default 3y
gpg --export --armor > phone.pub          # move this to Zone; email or paste is fine

# on Zone
gpg --import phone.pub
pass init <zone-fingerprint> <phone-fingerprint>   # re-encrypts the whole store to both

# on the phone
git clone ssh://zone/~/.password-store ~/.password-store
```

`pass init` with several ids re-encrypts every entry, so this is additive and
costs nothing to defer — do it whenever the phone is actually set up.

**Untested**, because there was no phone in the loop: whether Termux's `pass`
finds a working pinentry (it may need `pinentry-tty` and
`export GPG_TTY=$(tty)` in `~/.bashrc`), and whether `gpg-agent` caching behaves
under Android's process lifecycle. Both are phone-side unknowns, not Zone-side.

**Do not** move the secret key between devices to save a step. Separate
per-device keys mean a lost phone is revoked by re-running `pass init` without
its fingerprint, rather than by rotating all 61 passwords.

## 8. Working with both machines at once

Superseded 2026-09-23. **Zone holds the work, and every client gets its own
view of it** (§1): independent tmux sessions, with all Emacs frames on the one daemon.
The original model had both clients attach to one shared session. That is what
mirrored the terminals, and it is no longer used.

---

## 9. A second phone (2026-08-27)

Same four layers as the first phone — ssh, mosh/tmux, reverse tunnel, `pass` —
but each phone needs its **own** ssh key, its **own** tunnel port and its
**own** GPG key. The scripts on Zone take these as parameters now; the first
phone's values are the defaults, so re-running them there changes nothing.

| | first phone | second phone |
|---|---|---|
| ssh key comment | `dexphone` | `phone2` |
| tunnel port on Zone | 2222 | **2223** (`PORT=2223`) |
| GPG uid | `Joe (phone)` | `Joe (phone2)` (`LABEL=phone2`) |
| public key lands at | `~/phone.pub` | `~/phone2.pub` |

**Bootstrap — the new phone has no key on Zone, so it cannot pull the scripts
yet.** Zone's sshd accepts passwords, so this is one round-trip:

```sh
pkg update && pkg install openssh mosh
ssh-keygen -t ed25519 -C phone2           # accept the default path
printf 'Host zone\n    HostName <zone-address>\n    User joe\n    IdentityFile ~/.ssh/id_ed25519\n    ServerAliveInterval 30\n' >> ~/.ssh/config
ssh-copy-id zone                          # Zone password prompt, once
```

Two things that cost an hour on 2026-08-27, second phone:

- **You need `joe`'s password on Zone for that one prompt, and it is probably
  not known** (keys have done all the work since Aug 03). Set it on Zone with
  `sudo passwd joe` — *with the username*. Plain `passwd` demands the old
  password first, and `sudo passwd` with no name changes **root's** password,
  which is what happened three times that evening while Zone kept refusing
  `joe`. `sudo chpasswd` then `joe:<pw>` + Ctrl-D shows the text unmasked.
- **Never transcribe a public key from the phone screen.** Termux's font
  renders `0`/`O` alike; the typed line was not within four look-alike
  substitutions of the real key (checked by brute force against the phone's
  fingerprint). Move it with `ssh-copy-id`, or at worst copy-paste into an
  email — never by eye. To see what key a phone is *actually* offering, set
  `LogLevel VERBOSE` in an `sshd_config.d` drop-in on Zone and read
  `Failed publickey for joe … SHA256:…` from `journalctl -u ssh`.

On that first connect, check the fingerprint shown against the ED25519 line in
§2 — the phone has nothing to cross-check it against on its own.

Then §2's staged test (`ssh zone` → `mosh zone` → the tmux one-liner), the
locale lines if mosh complains, and the extra-keys row from §5. After that:

```sh
PORT=2223  sh -c 'ssh zone cat phone-setup.sh  > s.sh && less s.sh && sh s.sh'
PORT=2223  sh -c 'ssh zone cat phone-tunnel.sh > t.sh && sh t.sh'      # leave running
LABEL=phone2 sh -c 'ssh zone cat phone-pass-1.sh > p1.sh && sh p1.sh'
#   on Zone:   sh ~/zone-pass-add.sh ~/phone2.pub
ssh zone cat phone-pass-2.sh > p2.sh && sh p2.sh
```

`zone-pass-add.sh` now keeps every recipient already in `.gpg-id` (it used to
read that file as a single fingerprint, which broke once there were two), exits
early if the offered key is already a recipient, and checks every entry carries
*all* recipients. `phone-pass-2.sh` imports every recipient's public key, which
`pass insert` on the phone needs before it can encrypt a new entry to the others.

From Zone the second phone is `ssh -p 2223 u0_aNNN@localhost`; its host-key
fingerprint is recorded in Zone's `known_hosts` under `[localhost]:2223` on first
connect — verify it against the phone's own
`$PREFIX/etc/ssh/ssh_host_ed25519_key.pub` as §3 did for the first.

Losing this phone: `pass init` on Zone with the two remaining fingerprints.
