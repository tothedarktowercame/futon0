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

**Fix** (futon3c commit, see git log for `warm-feed-timeout`):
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
