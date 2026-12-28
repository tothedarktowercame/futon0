# M-mission-bookkeeping

**Status:** OPEN · MAP (entered 2026-12-28; IDENTIFY 2026-12-28)

Per `futon4/holes/mission-lifecycle.md`. This mission has a second purpose, which
Joe asked for on 2026-12-28: to be worked end to end as the one reference example
of how a mission's two records grow side by side.

- **Breadcrumbs** (the specification): the holes of this mission, each untyped,
  typed or filled, added as the work goes. Section "Breadcrumbs" below.
- **Cascade** (the explanation): library patterns fitted to regions of the
  mission, each with the passages that play its IF, HOWEVER, BECAUSE and THEN,
  quoted word for word. Section "Cascade" below. A pattern covers a region, not
  one hole (Joe: Alexander's patterns give "the rough shape", not "where each
  piece of wood … has to go").

Neither record is derived from the other. Both are kept by hand here; what the
hand-keeping turns out to need is the input to the aligned Clojure build.

## HEAD (Joe, 2026-12-28 ~15:00Z, emacs-repl, dictated; his words)

"I'm already noticing, by the way, just a small issue here: on line 27671 I see
the mission highlighted in blue in my REPL and in 27672 I don't. So there's
been a falling back or breakage in terms of mission ingest, because there's no
reason that a new mission wouldn't be showing up in the same color as an older
one. That's one issue to deal with, and the other one is that even if the
harness mission is only listed at IDENTIFY, actually a lot of work has been
done at it, so there's a problem in regards to bookkeeping, because I think a
lot has been done, but maybe I'm mistaken. Anyway, we can investigate both of
those together."

And on why to work one mission through (same day): "why don't we pick an
excursion or mission, or even create one tailor-made to suit this exact
challenge, and just try to work through it end to end, so that we at least have
one good example to reference."

Tensions carried forward:
1. Two records of where missions stand have drifted from the missions
   themselves; whether they should be kept by people, by agents, or computed is
   not decided here.
2. The example has to be real work, not a demonstration built to succeed.

## IDENTIFY (draft, claude-67, 2026-12-28)

### The gap

Two records say where the missions are, and both are behind.

1. **The list of missions the REPL knows.** Mission names are highlighted by
   Sessionista (`futon4a/lisp/futon4a-sessionista.el`) when they appear in the
   workplan's item list. On 2026-12-28 that list held 170 missions; 387 mission
   files (`M-*.md`) exist across the repos. No mission file created after
   2026-11-07 is in it, including all eight created in December
   (M-pattern-donkey, M-formal-cascade-live, M-axolotl among them), and about
   half of the older ones are missing too. What fills the list has not been
   found; the Emacs side only reads it.
2. **The status line of each mission.** `futon2/holes/M-zaif-harness.md` says
   "IDENTIFY drafted … awaiting Joe's read" (2026-07-11) above about 1,260 lines
   of closed probes, shipped slices, an activation and an acceptance checklist,
   over 41 commits. A census by status line on 2026-12-28
   (`~/storage/codex-64/D-PHASE/REPORT.md`) put 63 missions at IDENTIFY and
   could not place 126 at all; how many of those are behind their own content is
   not known.

### Why it matters now

The War Machine is to take up missions at whatever stage they are in. It reads
the stage from these records. A mission whose status line says IDENTIFY and
whose body holds months of work would be started over.

### Scope

In: find what fills the workplan's item list and why new missions stopped
arriving; a check that lists missions whose status line is behind what the file
itself records; bring both records up to date once, by whatever the check and
the owners decide.

Out: redesigning the lifecycle; deciding the phase of a mission whose file does
not record enough to tell (those are listed, not guessed); the pattern fitter
itself (it is exercised here by hand, built elsewhere).

### Done when

1. A mission file created today is highlighted in the REPL without anyone adding
   it to a list by hand.
2. A command lists every mission whose status line is behind its content, and
   says what it compared.
3. The breadcrumbs and cascade sections below record how this mission got from
   HEAD to done, in enough detail to serve as the reference example.

### Owner and dependencies

Owner: claude-67 until Joe says otherwise. Depends on whoever owns the workplan
item list (to be found in MAP) and on mission owners for their own status lines.

**IDENTIFY exit: agreed by Joe, 2026-12-28 15:17Z ("yes, let's make mission bookkeeping something we work through").** Companion: `M-mission-apparatus.md`, which builds the apparatus this mission is used to try out.

## MAP (in flight, 2026-12-28)

Discovery dispatched 15:17Z (`~/storage/c67/packets/MB-MAP-1-item-list-and-status.md`,
codex-64); not yet returned at 16:17Z.

Joe, 2026-12-28 16:17Z, on how to treat the first hole: "if we already have
some system that moves words around so that they can show up in highlighting,
we don't need to build a second one; we shouldn't. So we should find whatever
apparatus already exists and revive it, and maybe reviving it is our operation
that we do relative to the existing substrate."

Known so far, from the companion mission's MAP
(`~/storage/codex-57/MA-MAP-1/REPORT.md`): the scope store in substrate-2 is
kept current by a watcher and has both missions written today; the workplan's
item list, which feeds the highlighter, is a separate population and does not.

## Breadcrumbs

| # | hole | state | cited from, and notes |
|---|---|---|---|
| B1 | what fills the workplan's item list, and why nothing after 2026-11-07 arrived | untyped | HEAD, "a falling back or breakage in terms of mission ingest"  Direction (Joe 16:17Z): find the existing thing and revive it; do not build a second one. Attaches to: not yet found. |
| B2 | which missions have a status line behind their content | untyped | HEAD, "only listed at IDENTIFY, actually a lot of work has been done" |

## Cascade

First fitting, 2026-12-28 15:56Z, of HEAD and IDENTIFY as they stood at futon0
`00efd6a2`. Candidates came from two searches, neither of them the judge: the
library search on this file's text (`~/storage/codex-29/X-CAND-1/`) and the
search over past pattern rulings (`~/storage/codex-57/X-RUL-1/`). Judge:
claude-67, by hand, because the platform reader is down. Every quote was
checked against this file with line breaks treated as spaces.

### Fitted (all four parts quoted)

**`process-coherence/status-refresh-before-work`** (futon3 `e05f871`, file
sha256 `8976e27af52c114c…`; found by the library search only)

| part | the pattern says | this mission says |
|---|---|---|
| IF | you are taking on a mission in progress | "The War Machine is to take up missions at whatever stage they are in." |
| HOWEVER | its status is out of date relative to the body | "even if the harness mission is only listed at IDENTIFY, actually a lot of work has been done at it" (HEAD, Joe) |
| THEN | re-derive the phase from the body and update the status line | "a check that lists missions whose status line is behind what the file itself records; bring both records up to date once" |
| BECAUSE | a stale banner misdirects everyone downstream; agents start at the wrong step | "A mission whose status line says IDENTIFY and whose body holds months of work would be started over." |

Region covered: the second half of the gap (status lines), "Why it matters",
the second item of Scope and the second "Done when". Breadcrumb inside it: B2.
It says nothing about B1.

### Partial

- `futon-theory/mission-lifecycle` (both searches): IF ("Two records say where
  the missions are, and both are behind.") and BECAUSE ("Two records of where
  missions stand have drifted from the missions themselves"); nothing here
  plays its HOWEVER (blocked, split or merged missions) or its THEN (the state
  machine).
- `war-machine/want-is-a-preference-over-observations` (both searches): THEN
  only, its fourth step, name the instrument ("A command lists every mission
  whose status line is behind its content, and says what it compared.").

### Considered, not fitted

`aif/no-self-certification`, `operator/pin-the-defect-with-its-evidence`,
`task-selection/write-it-down-instead`: on topic for how to work, no passage in
HEAD or IDENTIFY plays their parts. The other candidates in the two search
outputs were not judged in this pass.

### Not covered

No fitted pattern covers B1 (what fills the workplan's item list). MAP has not
yet said what that is; a pattern for it is looked for when it does.
