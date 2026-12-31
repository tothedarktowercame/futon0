# How the Emacs agent REPL replaced the CLI (for M-teletype-wins-over-termux)
**Status:** OPEN — REPL adoption research for teletype

claude-70, 2026-12-20. Read-only research. Sources: futon3c + futon0 git, futon1b evidence
(:7073, Joe's `role "user"` turns), `~/.claude/history.jsonl`, `~/.codex/sessions`.

**Caveats on the data.** (a) The REPL logs evidence and the CLI does not, so the store shows
REPL use only; CLI use has to be read from local CLI history, which on Zone begins 2026-08-03
(earlier CLI use was on the laptop and is not here). (b) Before 2026-04-24 laptop "evidence"
went to a volatile in-memory atom (mission doc Checkpoint 3, M-repl-wins-over-cli.md:180-190),
so Feb-Apr counts are what survived, not what happened. (c) Weekly counts in
`/tmp/c70/weekly.txt` (scratch); Aug/Sep weeks hit the 1000 cap, so recounted in 3-day windows.

## 1. Timeline

| Date | Milestone | Evidence |
|---|---|---|
| 2026-02-15 | codex-repl, claude chat, shared agent-chat.el; non-blocking async | 3d1bc3bd5, 9828a1b17, c9de15636 |
| 2026-02-18 | Joe drives codex-repl, asks for the modeline ("biggest outstanding task") | e-ef612c41 |
| 2026-03-05/06 | rename to claude-repl; auto-re-register; NDJSON streaming invoke; codex interrupt | 2b1b5406a, a7a3b4cc3, a0a1022f6, db39c8ce6 |
| 2026-03-07/08 | bells/whistles README; walkie-talkie mission | 5f1fcd450, beef7a296 |
| 2026-04-02 | Mission written; pattern surface-earns-inhabitation (futon3 bd9e3fd) | 0fedf68ee |
| 2026-04-07 | `cr` launcher with resume ("same friction as alacritty -e claude") | futon0 1aaf9b9e, scripts/cr:7-8 |
| 2026-04-09 | Entry ceremony: `cr new`, auto-start, no-hang, ghost reclaim, CLI->REPL resume | mission Checkpoint 2 (:103-130) |
| 2026-04-20..25 | Several concurrent REPLs (claude-12 at 139 turns since 04-20, claude-3, claude-8) | e-4e15cec0, e-9fb21dab |
| 2026-04-25 | Evidence made durable: I-evidence-per-turn | c6f2c32ca |
| 2026-04-28 | First time Joe calls the CLI "legacy" | e-379cd569 (not found by id or text search on 2026-12-20; unverified) |
| wk 2026-04-27 | 453 REPL operator turns/week; 400-750/week from then on | weekly counts |
| 2026-05-25 | "1-2-3-crocodile" input latency traced and fixed (20x) | mission :322-420; landed in 203a93a7d |
| 2026-06-03 | Clock-in to missions in the REPL header; coding-handoff protocol adopted | 0fa1db578 .. 6b5276bf2 |
| 2026-06-09 | Joe: "the Claude-REPL clearly doesn't work for loops or wakeups as reliably as the legacy CLI" | e-9d9025f4 |
| 2026-06-30/07-01 | Park + in-buffer self-resume (live-verified by Joe 06-30) | f3f4c77c4, E-repl-continuations.md:3 |
| 2026-07-13 | Park delivery hardened after first routine use lost resumes | b7589d0b8, E-park-delivery-losses.md |
| 2026-08-12 | voxterm: voice surface for claude-repl | voxterm 0304134 |
| Aug-Dec | ~3,000-5,700 Joe REPL turns/month vs 53-428 Claude CLI prompts/month; codex-tui 8 sessions total vs ~6,200 codex_exec | counts below |

**Switch date.** Cannot be pinned to a day. Best bounds: not before 2026-04-07/09 (`cr`
and `cr new` exist; mission still says Joe "reach[es] for the terminal every time",
M-repl-wins-over-cli.md:34-35); by 2026-04-28 Joe calls the CLI "legacy" and runs several
REPLs at once. So late April 2026. The pre-04-24 evidence loss means the store cannot
show the crossover itself. The CLI never went to zero (section 2).

Monthly Joe operator turns in the store (REPL only): Apr 491, May 2217, Jun 2471, Jul 2431,
Aug 5333, Sep 5696, Oct 3119, Nov 2948, Dec 2964 (to 12-20). Distinct REPL sessions/month
80-134 from May. Claude CLI prompts on Zone (`history.jsonl`): Aug 428, Sep 186, Oct 118,
Nov 321, Dec 53, i.e. roughly 2-8% of REPL volume; this is an upper bound for Joe, since
agents in tmux CLIs (e.g. claude-cs, e-ab94b242) may also write there.

## 2. What made it work

**Evidence shows:**
- *Entry cost equal to the CLI.* `cr`/`cr new` was written to match `alacritty -e claude`
  (scripts/cr:7-20, citing surface-earns-inhabitation). Joe's own account of how he starts
  agents: "I *typically* mint new sessions via 'cx new' and 'cr new'" (e-930749fa, 06-10);
  "I look at voxterm or run 'cr new'" (emacs-1560e7d7, 12-07). When `cr new` broke he said so
  the same day (e-5d169beb, 07-04) and it was fixed that day (futon0 a5c01dc5, 59613ba8, d9d31246).
- *Agents can see each other's REPLs.* From April Joe hands work over by pointing one agent at
  another's buffer: "Details ... are in *claude-repl:claude-8* (viewable via Emacsclient)"
  (e-9fb21dab, 04-29); also e-b8a70e80 (05-08). A terminal CLI offers no such shared view.
- *Bells and parks only work through Agency.* Joe, 09-30, in the CLI: "you won't get bells
  back from codex-4 as you are in a legacy CLI"; 06-10: fable-1 "via legacy CLI ... didn't
  get bellbacks" (e-4f4a7784). Delegation to Codex (coding-handoff protocol, 06-03) presumes it.
- *Voice.* voxterm (08-12) types into claude-repl; dictated turns tagged from 09-24:
  Sep 114, Oct 290, Nov 282, Dec 110. Joe's Aug volume doubles (2431 -> 5333) after it, but
  the Zone move and the WM/APM workload rose at the same time, so the cause is not separable.
- *Complaints fixed quickly in the same surface.* Examples: latency (05-25 -> 203a93a7d);
  "codex-repl-interrupt ... won't work on bells" (emacs-57f18a6c, 08-17) -> job-grain interrupt
  80f4ebc97 (09-05); "killing agency just to kill some child process(es) isn't cool" (CLI, 12-07)
  -> 155c047a3 (12-11); queued input (e27d3bf93 10-19, d39eed018 11-05, 7115535e1 12-02).

**What the CLI kept (evidence shows):** a repair channel when the REPL stack is down: "repaired
with an external agent" after OOM (e-fa5c7384, 07-21); emacs-bb91ecca 09-23, emacs-dc540a12
09-27 ("evidence: you are reading this"), emacs-15aaa9f9 10-02 ("an agent in the *eat* buffer");
CLI prompts "Emacs is unresponsive at the moment" (12-13). Also heavy deep research
(e-9f3075dc, 06-23; emacs-4177f522, 08-02) and side projects.

**Plausible but unshown:** that interrupt reliability, session continuity across restarts, or
mission clock-in moved Joe's usage. Volume was already high before each landed; no Joe
statement ties a usage change to them.

## 3. Plan vs what happened

The 8 criteria (M-repl-wins-over-cli.md:39-58) and the 2026-09-30 checklist (:4-11) are all
unchecked. The checklist was added by a bulk pass over 8 missions (3ece142b6,
"mission-accept-c026"), not by a review. docs/repl-parity-claims.edn: 4 of 12 claims
`:verified`, all entry-ceremony (lines 21-44); file touched once (1bf1f81a5, 05-03), never updated.

| Criterion | Outcome |
|---|---|
| 1 Interrupt kills server tree | Met in practice, later: Joe interrupts routinely (e-15cfcc57, emacs-468d531b); job-grain 80f4ebc97, tool workers 155c047a3. Never ticked. |
| 2 Tool input/output visible | Input met (orange tool lines 2e6555825; tools before prose 0f4ec8409). Output popup claim `:open`. |
| 3 SQLite frames | Superseded: per-turn evidence in futon1a/futon1b (c6f2c32ca) is the record. |
| 4 Cursor-over popups | Became a cost: popups were the 20x latency (mission :346-375). Dropped in effect. |
| 5 Cursor/scroll stability | Ongoing: e36c7d609 (07-02), 3b6c9bc6a (11-04), 1e786e2dd (11-11). |
| 6 Port discovery | Irrelevant: one Agency on :7070 (one-JVM policy, 08-23). |
| 7 Attach via completing-read | Done in Checkpoint 1 (03-29); later lanes auto-register (6c938b3f7). |
| 8 Session continuity | Large, repeated effort: cr resume, reattach (futon0 4aecef71), FIFO survives recreation (d39eed018). |

Not in the plan but central: bells/parks into the buffer, multi-agent visibility via emacsclient,
voice, `cr new` as the minting ceremony, queued operator input, compaction and cost lines
(647f8b507, b2a7df80a), mission clock-in. The mission's success test ("Joe stops opening
Alacritty", :41) was never measured; "evidence debt" (:312-319) was never counted.

## 4. How the work was organised

One mission doc with 3 checkpoints (03-29, 04-09, 04-25) and a 05-25 note, then no further
updates; status "OPEN — parked". The real work ran as ~213 commits to the three .el files
(claude-repl 77, agent-chat 142, codex-repl 83 by `--follow`; peaks Feb-Mar, Jun-Jul, Sep)
plus excursions spun off as problems appeared: E-repl-continuations (closed 11-08),
E-park-delivery-losses, E-repl-lost-dictated-turn, E-voxterm-multiplexed-conversation,
E-crossed-bells, M-kangaroo, M-repl-circus. Agent-Id trailers exist only from 2026-09-30:
of 213 commits, 172 carry no trailer (committed as Joe by agents); the rest name 20 seats,
led by codex-7 (7), claude-17 (7), codex-35, codex-16, claude-13 (3 each). The pattern was:
Joe hits a defect in his live buffer, says so in that buffer, the agent he is talking to fixes
it (often the same day), and the excursion doc is written afterwards if the problem recurs.

## 5. Lessons for teletype vs Termux

1. **Match the entry cost first.** `cr` was written against `alacritty -e claude`. Teletype
   needs one tap/command that gets Joe to his Zone frame at least as fast as `mosh` + `tmux a`.
   Measure it on phone1.
2. **The win came from things the old path cannot do, not from parity.** The CLI parity
   ratchet stalled at 4/12 while bells, parks, shared buffers and voice made the REPL worth
   it. For teletype the equivalent candidates are native frame control, minibuffer UI and
   voice in Emacs; list which of these Termux cannot do at all, and build those first.
3. **Keep the old path as the repair channel and do not try to remove it.** Joe still used a
   CLI "external agent" whenever Agency or Emacs was down, through December. Termux+mosh should
   stay as the fallback when teletype's tunnel or Android Emacs fails; the pattern warns that
   blocking the primitive path breeds resentment (surface-earns-inhabitation.flexiarg).
4. **Count use from the start, on the live device.** The REPL mission never measured its own
   success test, and early usage data was lost. Log each teletype session/input and each Termux
   session from day one, so the crossover can be dated.
5. **Let fixes come from Joe's live complaints, inside the new surface.** Most REPL fixes were
   same-day responses to Joe in the buffer he was using. Teletype work should be done from
   teletype as soon as possible, so its defects are hit and reported in place.
6. **Expect the plan to go stale; record the switch decision where it happens.** The mission's
   8 criteria were half superseded within two months; the doc was never updated after May.
   Keep the teletype checklist short and revise it from use, not from design.
