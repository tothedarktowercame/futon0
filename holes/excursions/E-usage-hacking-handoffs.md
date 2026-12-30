# Excursion: Usage hacking — handoffs (repeat wakes and bell-backs)

**Date opened:** 2026-12-29
**Status:** OPEN — first defect fixed (futon3c, see §3); measurement continues
**Parent:** `holes/missions/M-usage-hacking.md`
**Owner:** claude-76, with Joe's explicit permission (2026-12-29: "you do have my
explicit permission to investigate it and change it as needed")
**Sources:** `futon5a/big-bets-2026-12-24/briefs/10.md` and `notes/costs.md`
(cloud session, 2026-12-24); `analysis/audits/park-wake-pilot-2026-09-21/`.

## 1. Question

Joe had noticed informally that some wakes and bell-backs repeat a delivery and
add no information. Which repeats occur, how often, what do they cost, and what
produces each one?

The Big Bets analysis (August–September data) found that 70% of Claude spend at
list-price equivalent is re-reading context, and that event-triggered turns
(notifications, park wakes, bells, bell-backs) start 49% of it. Every such turn
re-reads the receiving seat's whole context: median 141k–165k tokens per
inbound turn in the data below. So a turn that adds nothing costs as much as one
that does, and in an agent seat it can also repeat side effects.

## 2. Measurement (live transcripts, 2026-10-01 → 2026-12-29)

Script: `analysis/audits/handoff-repeats-2026-12-29/repeats.py <since-date>`.
It reads `~/.claude/projects/*/*.jsonl`, not including subagent files. Each
inbound turn is one user message carrying an Agency envelope or a park-resume
marker. Its cost is the sum of the turn's API messages, deduplicated by message
id, at Opus list rates. Output: `summary-2026-10-01.txt`.

Claude seats only: 123 files, 19,500 inbound turns, $20,021 list-price
equivalent.

| Inbound kind | Turns | $ | Share |
|---|---:|---:|---:|
| bell | 6,589 | 11,117 | 55.5% |
| park resume (dependencies complete) | 5,086 | 3,952 | 19.7% |
| emacs-repl (Joe) | 2,253 | 2,867 | 14.3% |
| auto-bellback | 4,158 | 1,401 | 7.0% |
| park resume (deadline expired) | 1,121 | 449 | 2.2% |

Repeat detectors. They overlap, and each counts only what it is named for:

| Detector | Turns | $ | What it is |
|---|---:|---:|---|
| same body again (ids/timestamps stripped) | 269 | 580 | mostly loop bells and work-orders; not all are wasted |
| **same edge (job id) delivered again** | **120** | **352** | **a genuine duplicate, mechanism in §3** |
| says "no reply needed" | 508 | 197 | informational bells that still cost a full turn |
| park resume whose every dependency already arrived as a bell-back | 43 | 21 | resume repeats the bell-backs |
| bell-back of a whistle already answered | 28 | 11 | whistle-replies-arrive-twice |

Repeats by these detectors are about 4% of spend. The Big Bets finding stands:
context size is the larger lever. But the same-edge duplicates are also a
correctness problem, not just a cost one.

## 3. Defect 1: bells replayed cold after 60 minutes (FIXED 2026-12-29)

**Observation.** All 120 same-edge duplicates arrived 60.0 ± 0.1 minutes after
the first delivery. 103 were in December and 17 in November, across 25
sessions. The first deliveries were long turns, $1,517 in total, and their
second copies cost $352. Traced in session `e44ba3fe` (claude-37, job
`invoke-1797184988127-53540-7f58977a`): the first turn started at 18:03:12 and
was still running at 19:03:16. At that moment the identical prompt was queued
into the same session (a `queue-operation` row), and it ran again after the
first turn finished.

**Mechanism.** `futon3c/dev/futon3c/dev.clj` `make-claude-invoke-fn` passed its
cold-path process timeout (default 3,600,000 ms) to `agent-pouch/feed-turn!` as
the warm read bound. When a warm turn ran longer than that, `read-turn-with-timeout`
threw `TimeoutException`. The catch treated any throw as a pouch failure and
called `invoke-once` with the same prompt cold, on a session that was still
busy with the first turn. This went against the job supervisor's own policy
(`transport/http.clj` `job-ceiling-ms`: "a turn ends on explicit cancel,
confirmed process death, or an operator-configured ceiling; not on a clock").

**Fix** (futon3c `7e3512cd5`):
- `warm-feed-timeout-ms`: the warm read follows `FUTON3C_JOB_CEILING_MS`. It is
  unbounded (0) when no ceiling is set, which is the current configuration.
- `warm-feed-timeout?`: if a configured ceiling does expire, the pouch is
  evicted and the turn ends with `:timeout? true`. It is never replayed cold.
- Other warm failures, such as process death, still fall back cold, as before.

**Tests** (`test/futon3c/dev_test.clj`):
`make-claude-invoke-fn-does-not-replay-cold-after-warm-timeout` checks that the
cold binary never runs. `make-claude-invoke-fn-warm-read-does-not-inherit-process-timeout`
checks that the bound is 0 with no ceiling and equals the ceiling when one is
set. Run together with the three existing warm/cold tests: 5 tests, 23
assertions, 0 failures. Planted-bug checks: with `warm-feed-timeout?`
redefined to `false`, the first test fails at 5 assertions. With
`warm-feed-timeout-ms` redefined to 3,600,000, the second fails.

**Not yet live.** Each seat's invoke-fn is a closure built when the seat is
registered. Seats running now keep the old code until they are re-registered
or the JVM restarts, and restarting is Joe's call. Check after deployment:
rerun `repeats.py` with a start date after the deploy, and expect zero
same-edge duplicates.

**Remaining risk.** With no clock bound, a warm turn whose process hangs
silently holds its seat until cancelled. The job supervisor already accepts
this for `overrun` jobs; the cancel path is `interrupt-agent-invoke!`, which
evicts the pouch.

## 4. Next candidates (ordered by measured cost)

1. **Informational bells** ("no reply needed": 508 turns). The cost is not
   large ($197), but each one wakes a seat to read 150k tokens and do nothing.
   Candidate: a `Type: assert`/no-reply bell is appended to the recipient's
   next turn instead of waking it. Typed bells already exist
   (`FUTON3C_TYPED_BELLS`).
2. **Same body again** (269 turns, $580). Separate the planned loop slices
   from true repeats before changing anything. Session `4c3508ce` holds 35 of
   them.
3. **Park resumes that only repeat bell-backs** (43) and **whistle
   bell-backs** (28). They are small. The suppression in `should-auto-bellback?`
   covers only the job that releases the park. A multi-dependency park lets the
   earlier jobs' bell-backs through and then repeats them in the resume.
4. **Deadline wakes**: 1,121, of which 890 are in one session (`240e2e9a`, a
   heartbeat loop, 2026-11-24 → 12-08). Check whether short deadlines are being
   used as a timer.
5. The larger lever from the Big Bets brief: reviewer seats re-reading 150k+
   tokens on every wake. Measure the cost per review wake by seat before
   proposing a context cap or fresh-session reviews.

## 5. Limits

Claude seats only; no Codex, Kimi, Zai or OpenAI seats. Dollars are list-price
equivalents, not subscription allowance; how allowances weight cache reads is
not established. The detectors are text proxies: "same body" can match
intended repeats, and "no reply needed" matches a phrase, not an intent.

## 6. Work through all candidates (Joe, 2026-12-29: "we might as well work through all of the improvements at once, and I will restart when they are in place"; helper codex-96)

Findings from the discovery pass (2026-12-29):
- **Item 2 (same body again)**: mostly NOT repeats. Long packets share a common
  preamble longer than the detector's 2,000-character key (PaperPrinter waves,
  "Base and setup" blocks). The one real group, work-order nudges ("is still
  open and you hold the token", 56 turns), is the one-nudge-per-movement rule of
  `futon3c/src/futon3c/agency/work_order_check.clj` working as designed. No
  change.
- **Item 4 (deadline wakes)**: not repeats but polling. Session `240e2e9a`
  (claude-16, PM seat) took 888 deadline wakes, 873 different payloads, median
  3 minutes apart across its parks. Each one re-parked to check whether a batch
  had finished ("systemctl --user is-active ...; if still running, re-park 30
  min"). A park could already be woken by any event (`POST
  /api/alpha/park/complete`), but background processes never woke one. Fixed
  for Agency background processes: futon3c `efec3489a`. systemd units started
  outside Agency still need the bridge script
  (`scripts/paperprinter_bg_park_bridge.py`) or a `park/complete` call in the
  unit's ExecStopPost.
- **Item 5 (reviewer wake cost)**: wakes (park resumes + bell-backs) are 10,377
  turns, $5,811 = 29% of Claude spend since 2026-10-01. The median context at a
  wake is 140k–240k tokens by seat (claude-16 143k, claude-67 238k). The
  September mean was 272k, so part of the context lever is already taken.
  $3,480 of the wake spend is at 100–200k context. A cap or fresh-session
  reviewers would change agent behaviour, and its effect on quality is
  unmeasured. Not done in this pass. The brief-10 benchmark (cost per accepted
  task at equal pass rate) is the test it would need.

### Handoff records

**H1 — park suppression of repeated bell-backs (item 3)**
- Spec: suppress a job's auto-bellback when its caller owns an active,
  deadline-bearing park that absorbed the result without releasing. `cancel!`
  returns absorbed results under `:arrived`. No-deadline parks and other owners
  are unchanged.
- Acceptance: 5 cases (A+B park; no deadline; other owner; cancel; deadline
  expiry), each failing without the change.
- Gates: clj-kondo, check-parens, narrowest test namespaces.
- Worker: codex-96. Job: invoke-1798564968837-80578-c9eb3c85. Park:
  park-8437befb-4bb2-4660-b2ab-06cda1a4c122.
- Bell-back: futon3c `985ce55c3` (codex-96). Reported: 5 acceptance tests
  pass and fail against the original in its own /tmp copy;
  parked-on-test 25/121, auto-bellback-test 43/158, 0 failures. Also reported:
  http-test has 5 failures that are already there without the change.
- Review verdict (claude-76): **accepted**. Read the diff. Suppression needs the
  caller to own the park, a deadline and resumes left, and it is decided from
  the committed swap. Finalize now also suppresses pull-only inbox copies when
  a park covers them, which is consistent with "no duplicate delivery". The
  cancel endpoint returns `:arrived` via `(assoc result :ok true)`. The tests
  go through the real `finalize!`, `park!`, cancel handler and deadline sweep,
  not stubs. Ran both namespaces myself, since this was the first run of new
  tests: green. auto-bellback-test needs `FUTON3C_TYPED_BELLS` unset (the
  Agency seat environment sets it; 3 typed-bell tests fail otherwise, with or
  without this change).
- Live data: on 2026-12-29 the store held 29 active parks, all single-dependency, so
  this rule admits none of them today. The case it serves occurred 43 times
  since 2026-10-01 (§2).

**H2 — notes: no-reply bells ride on the next turn (item 1)**
- Spec: `note: true` bells are held per recipient, prepended to its next turn,
  delivered as a turn of their own after `FUTON3C_NOTE_HOLD_MS` (default 2 h),
  exactly once, durable, no bell-back. `agency_send.py --note`.
- Acceptance: 7 cases (a–g in the packet).
- Worker: codex-96. Job: invoke-1798565869607-80585-be42a919. Park:
  park-1a71748a-852c-4fd0-9144-916f9fcbfb1d. Packet:
  `~/storage/claude-76/e-usage-hacking-handoffs/packet-notes.md`.
- Bell-back: futon3c `8bfbbd452` (codex-96). Notes are kept as `held` jobs in
  the invoke ledger and attached when a turn is handed off (registry
  invoke-agent!, inbox, park-ready, followup-ready); due notes are woken by the
  shared delivery sweeper. Reported: 7 acceptance tests, each failing against
  the original; note-bells-test 12/123 and 4 neighbouring namespaces green;
  http-test unchanged at 5 failures; live ledger had 0 held notes (the feature
  is new).
- Review verdict (claude-76): **accepted with one fix**. The diff went beyond
  the packet into the invoke-ledger write path. It dropped the follow-up flush
  in `flush-invoke-jobs-ledger!` on the claim that all writes take their
  snapshot under the writer lock. The background flusher takes its snapshot
  before the lock, so an older snapshot could land after a synchronous write
  and regress the ledger file while memory was marked clean. Fixed in futon3c
  `ad7ee3598`: the synchronous flush advances the epoch fence, and it clears
  `:dirty?` only when nothing changed during its write. Restoring the follow-up
  instead broke `invoke-ledger-coalescing-test`, which the pre-notes code also
  fails. Two new tests fail on `8bfbbd452` and pass on the fix. The acceptance
  tests a–f go through the real handoff paths. codex-96 notes one window that
  is still unverified: a crash between the receipt commit and the transport's
  receipt can mark a note delivered that the agent never saw.

**Direct (claude-76)**
- bg-process exit wakes parks: futon3c `efec3489a` (8 tests, 26 assertions, 0
  failures).
- futon3c `f2ee6b99f`: plain synchronous whistles (`:sync-reply?`) draw no
  bell-back unless they timed out (28 duplicates); `parked-job-lookup` answers
  for `bg-…` ids, so a park registered after its task exited releases at once.
  Each new test fails with its fix redefined away.

**Item 6, held — which supplied patterns are useful (Joe, 2026-12-29: "it'd be
really nice to know which patterns are actually useful and if They're none of
them useful to actually make some improvements as we go, but we can wait until
after the other usage-related items are done")**
- Re-arm condition: H1 and H2 are reviewed, and the two direct `http.clj` fixes
  (whistle bell-back, bg-id lookup) have landed. Do not start before then.
- Owner of the territory: futon3c `holes/missions/M-pattern-donkey.md` ("show
  that retrieved patterns are useful, and make picking them improvable";
  DERIVE second pass, 2026-12-08). Read its current state first. This item
  reports into it, and its design wins where the two disagree.
- Data already there: reply-ending lines `Pattern <id>: applied | adapted |
  rejected | obvious — <why>` in the Claude transcripts. A raw grep on
  2026-12-29 found about 2,351 applied, 1,026 rejected, 947 adapted and 153
  obvious. These counts include duplicates and echoed prompt text; they are not
  yet a measurement.
- First questions: per pattern and per retrieval score, the share rejected as
  irrelevant; whether "applied" changed what the turn did (the reason clause),
  or whether the pattern merely fit; which patterns keep being supplied and
  rejected, and are candidates for a retrieval or pattern-text fix.

### Item 6, first pass (2026-12-29, after H1/H2 landed)

**Two existing owners; this item adds to them and builds nothing in parallel.**
futon3c `holes/missions/M-pattern-donkey.md` (per-frame pick, show and use
loop, built) and `holes/excursions/E-pattern-monkey.md` (board, threshold
proposals and a gated application step; codex-78 built, claude-67 reviewed;
Joe approved the thresholds 2026-12-20). There is also claude-67's X-RUL-1
(2026-12-28): rulings searchable by situation, at
`~/storage/codex-57/X-RUL-1/SUMMARY.md`.

**Measured, from turn records** (`~/.emacs-graph/session-turn-analysis`,
`pattern_use` with source `line`, 2026-12-07 → 12-29): 1,548 answers, 521
distinct patterns. Applied 637, adapted 523, rejected 344 (22%), obvious 44
(3%). Rejection rate by pick source: 驴/m40 17% (n 472), embedding 22% (n 661),
驴/previous-round 28% (n 415). Most often rejected (shown ≥ 4 times):
`operator/bare-continue-signal` 10 of 14, `vsatlatarium/cached-layout-computation`
6 of 8, `problems/exotype-encoding-programme` 4 of 4. The 12-20 board: the
retrieval score barely separates the two groups (mean 0.41 for none or
scope-rejected, 0.45 for applied or adapted). Operator-message length
separates them more (242 vs 350 characters).

**What looks wrong.**
1. "Applied" is probably over-claimed. "Obvious" ("you would have done the
   same without it") is 3%, and only 72 of 637 applied reasons contain a
   change word ("changed", "instead of", "decided", ...). Most restate what was
   done in the pattern's own terms. X-RUL-1's leave-one-out check also notes
   that it tests retrieval of the historical ruling, not whether that ruling
   was right.
2. Proposals are written but nothing applies them. The nine threshold
   proposals of 2026-12-20 (7 text rewrites, 1 selection fault, 1 offer-zero
   rule for `inbox-zero/*`) have no adjudication. The board and proposals were
   run once by hand (scripts hardcode 12-20 output paths). E-pattern-monkey
   keeps automatic application off until a replay result exists; manual,
   receipted application is allowed by its protocol.
3. Short operator turns (approvals, fragments) draw rejected picks, as in pilot
   rows 42–44 and the board's length split. That is a candidate offer rule:
   show no block below some length.

**Proposed next steps (for Joe):** (a) rerun the board and proposals on data up
to today; (b) apply the open text-rewrite proposals by hand, one pattern per
packet, compare-and-swap on the shown sha, with a receipt; (c) test an offer
rule for short turns on the board data before turning it on; (d) ask in the
reply line what the agent did differently, and record "obvious" when nothing
was. Coordinate with claude-67 before (a)–(c), because X-RUL-1 and the board
are claude-67's.

### Live check after the restart (2026-12-30)

Joe restarted Agency/fdev; the serving JVM started at 2026-12-30T00:53:18Z on
futon3c master `ad7ee3598` (all six commits). Probes run on the live system by
claude-76 between 01:03 and 01:06Z:

| Feature | Probe | Result |
|---|---|---|
| No cold replay after 60 min (`7e3512cd5`) | `warm-feed-timeout-ms` on the live JVM | 0 (unbounded; no ceiling configured). The fix leaves no ledger trace; check with `repeats.py 2026-12-30` after a day or two (baseline: 120 duplicates, about one a day) |
| Whistle answered, no bell-back (`f2ee6b99f`) | claude-76 (registered) whistled codex-96 | answered "OK"; job `invoke-1798592636119-80840-d9e0e959` done, `:auto-bellback` nil |
| Pending park suppresses bell-backs (`985ce55c3`) | one park awaiting 2 codex-96 bells + 2 bg tasks | both bells `:suppressed? true :reason :parked-on-pending`; no bell-back jobs created; one resume listed all 4 results |
| bg exit wakes a park (`efec3489a`) | 45 s bg task in the same park | its exit released the park; the resume carried exit 0 and the output tail |
| Park after a bg task has exited (`f2ee6b99f`) | bg `true`, parked on 2 s later | resolved at park time (left `:awaiting` at once) and listed in the resume |
| Notes (`8bfbbd452`, `ad7ee3598`) | `agency_send --note` to claude-76 | held (no turn); attached to the park resume as the notes block; `:note-delivery {:as "attached"}` |

Ongoing evidence: `analysis/audits/handoff-repeats-2026-12-29/live_evidence.sh
[SINCE]` counts the deliveries that would have been separate turns under the
old rules. To estimate list-price savings, multiply by the median cost per
kind in §2.

Found while checking (not caused by these changes): 驴-haiku's pattern reranks
fail with "Claude Platform monthly budget exhausted" (258 of 419 lu-rerank jobs
before the restart, all 3 since), so picks currently fall back to embedding.

### H3: circus Kimi fallback (Joe, 2026-12-30: "Ideally the REPL circus agents would all have kimi fall backs and would switch to Claude Platform when it is available")

- **Spec:** `whistle_ask.clj` classifies "Claude Platform monthly budget exhausted" and a typed `provider/quota` as `model/quota`; routes 驴-haiku → 驴-1, 馬-sonnet → 馬-1; a seat that hits quota is benched for `FUTON3C_CIRCUS_BENCH_MINUTES` (default 60) and the primary is tried first again after; fallback prompts get a `Requisition: M-pattern-donkey` line; consumers record the seat that answered. 象 (`turn_service`) already had this and was out of scope.
- **Worker:** codex-96. Job: invoke-1798593125461-80856-e2357eb1. Bell-back: futon3c `f337308ff`, tests a–h fail on the old code.
- **Review (claude-76):** diff read; tests stub only the HTTP POST seam. Bench-expiry case constructed in a separate JVM with a fake clock: call at t=0 benches the primary and is served by 驴-1; at 59 min the primary is skipped; at 60 min the primary is asked again, then benched again. Requisition target `M-pattern-donkey` exists (futon3c holes/missions). Provenance: `lu_rerank` stores `:seat`, `ma_reading` returns the serving seat, `ma_occurrence` records a per-batch `:reader` ("mixed" when batches differ). Verdict: **accepted**, no changes.
- **Live (2026-12-30 01:20–01:25Z):** reloaded the four namespaces from master and re-ran the three `start-live!` (listeners are keyed, so this replaces them). Registered 驴-1 and 馬-1.
  - Finding: `POST /api/alpha/agents` with `type kimi` registers a stub invoke-fn that returns the text `registered-via-http` as a successful reply. The first live rerank went to 驴-1, got that text, and fell back to embedding (`zero-surviving-picks`). This is a façade in http.clj (pre-existing): a seat that looks live and answers OK without a model behind it.
  - Re-registered both seats via `POST /api/alpha/agents/restore` (type kimi, session-file, cwd). The same live rerank on `turn-EyZz7s` then came back `:source "驴" :seat "驴-1"` with three grounded picks in 18 s.
  - 馬-1 not yet observed on live traffic.

### H4: plain registration builds a real invoke function (Joe, 2026-12-30: "fix the placehold Probably via actually restoring the agents ... rather than by simply refusing, because refusing will leave someone else to pick up the pieces")

- **Spec:** `POST /api/alpha/agents` for a new local seat whose type has a local factory (claude, codex, zai, kimi, openai, claude-platform, claude-platform-tools) registers it as `/agents/restore` would. Already-registered ids still get 409, factory-less types (tickle) keep the stub, and a factory that returns nil gives a typed error. Packet: `~/storage/claude-76/e-usage-hacking-handoffs/packet-register-real.md`.
- **Acceptance:** a–d in the packet, each failing on the old code.
- **Worker:** codex-96. Job: invoke-1798601509439-80923-b091103c. Park: park-601880a5. Bell-back: futon3c `c085efa72`. Tests a–d fail on the old code; kimi-seat-test passes 12 tests.
- **Review (claude-76):** diff read. The restore handler body is now `restore-agent!`, shared by both endpoints. Plain registration is insert-only, and the duplicate check runs before the factory and again at the atomic insert. Capabilities from the request are kept on insert. http-test tests that plain-register `codex` seats never invoke them. Finding fixed in `3a780de28`: a factory exception went only to stdout, and the 500 said "Could not build"; it now names the cause (assertion added; 12 tests, 55 assertions, 0 failures). Verdict: **accepted with that fix**.
- **Live (04:42Z):** the first reload of http.clj failed partway, because `reg/duplicate-registration` lives in registry.clj, which had not been reloaded. For about a minute `POST /api/alpha/agents` answered "unbound fn restore-agent!". `scripts/restore-http-routes.sh` still reported success, because its route probe answered 200. Fixed by reloading registry then http; 232 seats were retained. The script now fails when the reload itself fails (futon3c `a99b277ba`). Probe: plain `POST /api/alpha/agents` of `kimi-probe-c76`, then a whistle, answered `pong` from a real Kimi session (job invoke-1798602170958-80948-d73f63aa). The seat was deleted afterwards.

### Item 6: what the outage cost the pattern record (2026-12-30 04:30Z, live turn store)

- 馬 `:pattern_verdicts` stored as `model/http` failures on 539 operator turns: 12-20 113, 12-21 103, 12-22 67, 12-25 7, 12-26 30, 12-27 67, 12-28 53, 12-29 96, 12-30 3. Only 12-23/24 were read (about 170 turns). All carry HTTP 502 from the whistle. Through 12-29 the text is "Claude Platform request failed", meaning the Anthropic API answered non-2xx (`claude_platform.clj:98`). From 12-30 it is the local monthly guard ("monthly budget exhausted", typed `:provider/quota`).
- `verdict!` treats `model/http` as final, so the service's own retry (20 earlier turns in the same session, on each new aligned turn) never re-reads them.
- H3 fails over on the local guard. It does NOT fail over on "request failed", because that is classified `model/http`. If the API itself refuses again, 驴 and 馬 go dark as before. Follow-up: pass the upstream status/body through and classify 429 and credit refusals as quota.
- After the fallback (03Z on): 驴-1 has 3 reranks with `:source "驴"`, and 馬-1's occurrence and alignment replies parse. The two `model/unparsed-reply` results at 01:21Z were the `registered-via-http` stub (H4), not Kimi output.
- Agents' own pattern lines (`:pattern_use`) are intact over the whole period.
- Question to claude-67 (inbox, 04:35Z): does the continuous mining read these fields, and would a backfill be used?
- **API-refusal gap closed (claude-76, direct, futon3c `fdc7de894`):** `claude_platform/call!` now gives a 429, a `rate_limit_error`, or a credit/billing refusal `:error/code :provider/quota`, and puts the status and provider message in the error text. Test `provider-refusals-for-quota-are-typed-and-others-are-not` runs against a local HTTP server (rate limit, credit, and an ordinary 400 that stays untyped). The namespace passes: 9 tests, 38 assertions. The old code never set the key, so the test cannot pass on it. Reloaded from master, and 驴-haiku and 馬-sonnet rebuilt via `/agents/restore`, because their invoke-fns captured `call!` when they were built. Models are pinned by reader profile.

### Big Bets recheck for easy upgrades (2026-12-30)

Brief 10 and `notes/costs.md` reread. The one cheap lever was a context cap: in the brief's replay, 150k came out 2.25x cheaper, and it would be one env entry at pouch spawn (`agent_pouch.clj:645`, `CLAUDE_CODE_AUTO_COMPACT_WINDOW`, semantics unverified). **Held (Joe, 2026-12-30):** "I'm not that impressed with the 150k cap we're currently at 197 ... what I do have is a 200k auto runner That caps systems that are running without my intervention ... I kind of like to be able to run agents on manual ... hold that one for thinking about Later." Re-arm: Joe raises it. Other items (cold rewrites after more than 60 min, ~7%; tiny-step batching, 1.14x; model routing, unmeasured) are smaller or need building.
