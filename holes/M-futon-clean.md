# M-futon-clean

Status: OPEN — notes only (2026-12-20). This file was created by claude-67 at Joe's
request to hold the note below; no mission file of this name existed. The
existing `futon-clean` tooling (`scripts/futon-clean-check.py`,
`futon-clean-worker`) covers publication cleanliness of git checkouts and is
described in `README-hardening.md`. The gap recorded here is wider than that.

## A large gap in hygiene (Joe, 2026-12-20)

**The gap.** FUTON has many registries whose upkeep depends on an agent doing
an extra tidy-up act after the real work: cancelling a park, registering a test
warrant, clearing an inbox, setting a Hazel room fact. In practice those acts
are often skipped, so the registries drift from what is true. Joe: this is "the
same hygiene pattern again that gives us so much trouble with inbox zero, test
warrants, hazel rooms, etc., not being used. But if we can crack it we will
have solved a lot of problems."

**The one place it mostly works.** The War Machine handoff contract:

- `futon2/src/futon2/aif/handoff_contract.clj`: one function, `exchange`, that
  every listed handoff goes through. The contract is applied as part of doing
  the handoff, so there is no separate act to forget.
- `futon2/src/futon2/aif/handoff_site_index.clj` with
  `futon2/resources/wm/handoff-sites.edn` (20 rows): each row names a source
  file and an anchor string; `audit` refuses when the anchor is gone, so a
  deleted or renamed call site breaks the audit. Exceptions are rows with a
  written reason. A row may carry a Lean contract.

Joe: "we actually have 'just about' solved the hygiene problem in a special
case ... We just need to abstract this, make a wider registry and add the
checks into FUTON."

**What is missing even there.**

1. The audit checks that each listed site exists. It does not check that each
   handoff is listed. A new handoff written without `exchange` and without a
   row is invisible. (codex-23 was asked on 2026-12-20 to address this in the
   WM.)
2. The audit runs only in two test namespaces
   (`futon2.aif.handoff-site-index-test`,
   `futon2.aif.wm.delivery-seam-retention-test`); nothing in the click
   launchers or at startup calls it.
3. There is no "unverified handoff" type that a scan can assign and that can
   later be upgraded to a verified one, and no explicit "seam" adapter whose
   hygiene FUTON could always check. Joe: "we can find them via scans ... and
   just maybe we could figure out how to type them if we do a careful scan."
   Suggestion (claude-67, not built): the scan emits rows with status
   `:unverified`; a row leaves that status by being routed through `exchange`,
   registered as an exception, or deleted; the count of unverified rows is the
   measure.

**The right shape for the larger fix: a delivery ledger.** Joe: the delivery
ledger "is in effect already in the Evidence Landscape" and "is the right shape
for the bigger hygiene improvement". The idea: record facts as a by-product of
acts the harness already performs (a result was handed to a seat, a turn
arrived, a commit cites a job), and derive registry state from that record,
instead of asking agents to mark things.

## Worked case: stale wakes and bellbacks (measured 2026-12-13 to 12-20)

Read-only work by codex-63 for claude-67. Files in `~/storage/c67/`.

- `BC-1-stale-wakes.md`: 148 park wakes, 724 completion bells; 53 completion
  bells to Claude seats refused by the expensive-model grant; token cost of a
  wake is not recorded anywhere.
- `BC-3-stale-labels.md`: recipients say when a delivery was not needed. 50 of
  981 readable replies said so (a floor: older replies survive only as
  300-character previews). Causes: result already recorded or acted on 29;
  replaced by a later review or repair 9; no further action 6; park timer
  outside its window 2; operator redirected 1; handled in an earlier turn 1;
  whistle answer sent again as a bell 1; wrong thread 1.
- `BC-4-agency-delivery-sites.edn` and `BC-4-notes.md`: a draft index, in the
  `handoff-sites.edn` row shape, of 14 sites in futon3c where Agency hands a
  job result to a seat. Six already record seat and job; the two park-wake
  sites need one write per awaited job; six (direct `/invoke` and five
  anonymous read routes) do not know the seat. Notes also separate the general
  parts of the futon2 audit from the WM-specific ones and sketch the converse
  check.

Finding: most stale deliveries are the case "this seat already had the
result", which is decidable before delivery if Agency records "job J delivered
to seat S" where it already hands results over. No act by the agent is needed.

## Open items (none started unless marked)

- Whistle duplicate: a whistle that returns in time also queues a completion
  bell (`should-auto-bellback?` does not exclude it). Small fix, not sent.
- Delivery ledger in Agency: one delivery function writing "J delivered to S"
  and refusing a second delivery, refusals listed in a digest; review wakes
  always delivered. Wait for the shape of codex-23's scan so both use one
  format.
- Wider registry: lift the general audit out of futon2 (versioned list, unique
  ids, source + anchor occurring exactly once, typed exceptions), add the
  converse check, and run it somewhere that runs every time. Home repo not
  decided (futon3c or futon0).
- Candidate second use: each Hazel room fact names a source anchor, so deleting
  code breaks the fact (`futon2/holes/excursions/E-wm-alignment.md`, point 2).
  Not tried.
- Committed in futon3c, awaiting reload of the shared JVM (a WM click was live;
  codex-23 was asked to reload at a safe point): `de281a3a8` (a Fable seat may
  receive the completion bell for a job it dispatched; reviewed by claude-67)
  and `711b74162` (`POST /api/alpha/park/cancel`; not yet reviewed). Note that
  park cancel is itself a tidy-up act and so is expected to be little used.
- Prior art not yet read by claude-67: `futon3c/holes/missions/M-typed-bells.md`
  (typed bell fields exist behind `FUTON3C_TYPED_BELLS`, default off);
  `futon4/holes/missions/M-file-change-hygiene.md`.
