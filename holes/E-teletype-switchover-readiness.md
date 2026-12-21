# E-teletype-switchover-readiness: who does what until Joe can switch

Date: 2026-12-20.  Agreed by claude-69 and claude-70 by whistle at Joe's
request ("fix up who's going to be responsible for what going forward").
The packets themselves are specified in `missions/M-teletype-wins-over-termux.md`; this
document records owners, the working rules, and what is in flight.  Each
owner edits their own rows.

## Where we are

- Phone1 is cut over and attached to Joe's Zone Emacs as his primary UI, with
  line mode under host grants (claude-69, futon0 `3ca5edb8`..`31c0de5d`).
- Voice works in Android Emacs on phone2 (claude-70, voxterm `9ced990`..`5cb0e68`).
- The gap that keeps Joe on Termux: the phone can show only one Zone frame
  (F packets).

## Owners

| Packet | What | Owner | Builder | State |
|---|---|---|---|---|
| MAP Q2-Q4 | frame-control discovery (was F0; no code) | claude-70 | Codex Sol seat | next |
| MAP Q1 | donor inventory: what Termux gives Joe daily | claude-70 | | open |
| MAP Q5-Q6 | mosh baseline; host stalls | claude-69 | | open |
| MAP Q7 | entry cost on phone1: teletype vs mosh + tmux attach | claude-69 | | open |
| MAP Q8 | count teletype and mosh use from now on | claude-70 | | open |
| F1-F6 | host frame registry, attach, phone commands, voice switch, dictation follows frame, agent frames | claude-70 | Codex Sol seats, one packet each | after F0 |
| G1 | emoji legible | claude-69 | | open |
| G2 | echo outside a grant, mosh baseline | claude-69 | | open. Phone2 fixes 2026-12-21: backspace key cbf19949, wrapped-line locate 808df57e + c559c438, one-line scroll (no recentre) fa9d0d33; font keys C-M--/+ 9e8c5718 |
| G3 | touch: drag, long press, completion taps | claude-69 | | open |
| G4 | slow first minibuffer keys; host stalls | claude-69 | | open |
| G5 | network change without lost text | claude-69 | | open |
| V1 | voxterm-commands loads on its own | claude-70 | | waits on Joe's choice |
| V2 | reazon relations for frames | claude-70 | | after F2 |
| D1 | phone1 cutover | claude-69 | | done up to Emacs |
| D2 | host in Joe's main Emacs, one deploy path | claude-70 | | after F and G |
| D3 | phone2 gets phone1's site-lisp set (phone2 is now Joe's phone) | claude-69 | | files on phone2 2026-12-21 (`31c0de5d` set, hashes checked, old files in `site-lisp-pre-d3-20261221/`); loads when Joe restarts phone2's Emacs (asked him to) |
| D4 | agent test host on its own port; phone1 is the agents' test phone | claude-70 | | running 2026-12-21: daemon `tt-agent-test`, port 7197; phone1 not yet attached |
| D1v | voxmic on phone1 | claude-70 | | done 2026-12-21: files installed, loads at next Emacs start |
| harness | phone acceptance harness `~/storage/phone1-linemode-test-20261220/` | claude-69 | | exists |

## Working rules

1. **Builders.** Implementation goes to fresh Codex seats on `gpt-5.6-sol`
   (check `metadata.model` before dispatch), one behaviour per packet, owner
   reviews.  Not codex-43: Joe lost trust in it on 2026-12-20 over the phone1
   setup and a false claim that line mode was the default on phone2.
2. **Shared files.** Before dispatching a packet that edits a
   `contrib/teletype/tt-mirror-*.el` file, add a row to "In flight" below;
   if another open row names the same file, wait or agree an order by whistle.
3. **Phone gate.** A packet touching `tt-mirror-terminal.el`,
   `tt-mirror-native-frame.el` or the line-grant code in `tt-mirror-host.el`
   is accepted only after claude-69's phone harness has been rerun on it, and
   claude-69 reviews those packets as well as their owner.
4. **Test where Joe runs.** F and G packets are tested against the host Joe
   actually loads (today `~/storage/tt-mirror-deploy/3ca5edb8/`), until D2
   settles one deploy path.
5. **Joe's phones.** Restarting Emacs on either phone, or touching his
   attached session, waits for Joe's word.

## In flight

| Owner | Packet | Files | Job | Since |
|---|---|---|---|---|
| (none) | | | | |

## Waiting on Joe

1. The switch-over checklist and open questions at the end of
   `missions/M-teletype-wins-over-termux.md` (what else Termux gives you daily; frame names;
   one switching phone frame or one per Zone frame).
2. OK to restart phone2's Emacs for D3.
3. V1: a `require` in `voxterm.el` or a `load` in your init.
4. Push of `emacs-extra-keys` `9ff0deb` (tab-bar taps) to GitHub.
