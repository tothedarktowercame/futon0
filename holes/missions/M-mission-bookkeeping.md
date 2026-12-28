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

**IDENTIFY exit: agreed by Joe, 2026-12-28 ~15:20Z ("yes, let's make mission bookkeeping something we work through").** Companion: `M-mission-apparatus.md`, which builds the apparatus this mission is used to try out.

## Breadcrumbs

| # | hole | state | cited from |
|---|---|---|---|
| B1 | what fills the workplan's item list, and why nothing after 2026-11-07 arrived | untyped | HEAD, "a falling back or breakage in terms of mission ingest" |
| B2 | which missions have a status line behind their content | untyped | HEAD, "only listed at IDENTIFY, actually a lot of work has been done" |

## Cascade

No pattern has been fitted yet. First step in MAP: run the existing library
search on HEAD and IDENTIFY and judge each candidate by quoting its four parts
from this file.
