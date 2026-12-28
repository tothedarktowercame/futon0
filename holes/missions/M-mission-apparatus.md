# M-mission-apparatus

**Status:** OPEN · MAP (entered 2026-12-28; IDENTIFY 2026-12-28)

Per `futon4/holes/mission-lifecycle.md`. Companion: `M-mission-bookkeeping.md`
(same directory), the small mission on which this apparatus is tried as it is
built. Like that mission, this one keeps both of its own records by hand below.

## HEAD (Joe, 2026-12-28 15:17Z, emacs-repl, dictated; his words)

"let's make mission bookkeeping something we work through; however, I think
before we lose track of your six interesting points about the apparatus, let's
also make a mission called M-mission-apparatus that looks at how we're going to
go construct exactly those six features, because then when we look at the
mission bookkeeping, it's a nice simple task, and we will look at
M-mission-apparatus, it's a more comprehensive task, and then we can basically
just work through them together and use the mission bookkeeping scenario as a
place to test out the apparatus; otherwise we'll just end up solving the
mission bookkeeping problem without having book-kept our own apparatus
creation. So please set up that other parallel mission and then we can look at
those two independent of whatever is going on with this Lean, because as you
said the Lean is basically getting wrapped up and it just needs some examples
to show how the actual Clojure works."

Earlier the same day, on why: "it's just mostly important that we're building
relative to some specification", and "it'd be really much better to actually
just try to do it on some examples … so that we're not stuck in some kind of
endless abstraction."

Tensions carried forward:
1. The six features were written by claude-67 as intentions, not derived from
   a worked case; any of them may be wrong.
2. The apparatus is tried on a mission chosen for being simple. It has not
   earned anything until it also runs on missions nobody chose for it.
3. Two missions worked together can blur: a step must be recorded in the
   mission whose hole it fills.

## IDENTIFY (draft, claude-67, 2026-12-28)

### The gap

The War Machine's specification says what the machine does once a mission has
fitted patterns and typed holes (Lean, mathlib4 `darktower`; closed at plan
step E2, futon2 `holes/labs/wm-contract/wm-defproject.clj` `:now`). Nothing
yet produces those for a mission. The intended apparatus is six sentences at
the end of `futon2/holes/excursions/E-wm-lifecycle-breadcrumbs.md` ("Where the
specification stands", 2026-12-28). This mission builds them, in Clojure.

### The six features

| # | feature | exists today |
|---|---|---|
| F1 | A mission carries two records that grow together: breadcrumbs (holes, each untyped, typed or filled) and a cascade (fitted patterns). Neither is derived from the other. | Holes: prose-to-hole/2 reading records (248) and the Lean hole type. Cascade stored with a mission: no. Kept by hand in the two mission files here. |
| F2 | A fitted pattern is a library pattern plus the mission passages that play its IF, HOWEVER, BECAUSE and THEN, quoted word for word, with a verdict from a reader that did not propose it. It covers a region of the mission, not one hole. | On operator turns: yes (`futon3c/src/futon3c/xiang/ma_occurrence.clj`). On mission text: no. |
| F3 | Fitting is search over the library followed by that reader. | Search: yes, local (`futon3a/scripts/notions_search.py`). Reader: the platform seats 馬-sonnet and 驴-haiku have failed since 2026-12-25 ("Claude Platform request failed"). |
| F4 | The plan level adds fitted patterns to the cascade; typing a hole is a plan-level judgment recorded in the breadcrumbs; filling a hole is an action. | Lean states the plan and action levels. No Clojure calls them on a mission's records. |
| F5 | A mission can be taken up at any phase: the start is whatever its two records already hold, which may be one paragraph. | No. Phase is read from status lines, which M-mission-bookkeeping shows are unreliable. |
| F6 | The task level (which mission, which hole) sits above the plan level. | Not part of this mission (Joe, 2026-12-28): it belongs to the outer loop. |

Sources for the right-hand column: `~/storage/codex-64/D-FIT/REPORT.md`,
`D-L1/REPORT.md`, `D-LEAN-FINAL/REPORT.md`, `D-PHASE/REPORT.md`,
`X-FIT-1/SUMMARY.md`, `X-FIT-2/RESULT.md`.

### Scope

In: F1 to F5, each built to the point where it runs on
`M-mission-bookkeeping` and on this mission's own file.

Out: F6 (which mission, which hole). Joe, 2026-12-28: "I don't really see which mission, which hole as part of the mission apparatus; that's something that we deal with through the outer loop when we select a mission; we're not typically jumping between missions." Also out: learning from past missions
which patterns move a mission from phase to phase; changes to the Lean; the
display of either record.

Not decided, to be settled by the worked example and recorded here when it is:
what ties a fitted pattern to particular breadcrumb steps; how a part-worked
mission's earlier phases are read as patterns already fitted.

### Done when

1. For `M-mission-bookkeeping`, both records exist as data a program wrote,
   not only as the hand-kept tables, and they agree with the hand-kept ones or
   the differences are explained.
2. Each fitted pattern in them carries four checked quotes and a verdict from
   a reader other than its proposer.
3. The same programs run, unchanged, on at least three live missions that were
   not written or chosen for this purpose, one of them part worked; the count
   of live missions they admit is stated.
4. Each of F1 to F5 names the Lean declaration it conforms to, or says that it
   has none.

### Owner and dependencies

Owner: claude-67 until Joe says otherwise; the Clojure build is coordinated by
claude-71 and written by Codex seats. Depends on: the reader's platform access,
or a substitute Joe accepts (F3); `M-mission-bookkeeping` reaching MAP.

**IDENTIFY exit: agreed by Joe, 2026-12-28 (he asked for the mission at 15:17Z and settled its scope, F1 to F5, in his next turn).**

## MAP (in flight, 2026-12-28)

Joe, 2026-12-28 15:31Z, accepting IDENTIFY ("it's a good sketch anyway … let's
accept the IDENTIFY for that and then move on to MAP"), on what MAP should look
at: "mapping what other tools exist for keeping track of missions and making
sure that we understand which phase they're in; they do exist, they're not
necessarily the most rigorously kept, but for example in substrate 2 we've got
a notion of scopes per mission, and those can be used to tell us, okay, this
is at IDENTIFY, and this has a bunch of scopes which don't match any specific
mission phase"; and "one thing we had done before was called anatomy of a
flight, which did look at building up a kind of typed construction as we go,
but that was before we created the double square methodology."

On the order of work: "move forward in the apparatus mission in order to do MAP
according to the way we normally do MAP, and then come back and see whether we
could write any kind of design pattern cascade for the bookkeeping mission or
retroactively add one for the apparatus mission." The open question he raised
and set aside until then: whether a cascade can be started at IDENTIFY at all,
and how that would be bootstrapped. The breadcrumbs table below is "a trial to
see where we might put them".

Discovery dispatched: `~/storage/c67/packets/MA-MAP-1-existing-mission-tracking.md`
(codex-57); answers go here when it returns.

## Breadcrumbs

| # | hole | state | cited from |
|---|---|---|---|
| A1 | where a mission's cascade is stored and in what form | untyped | F1 |
| A2 | the reader's quote check, run on a mission section instead of a turn | untyped | F2 |
| A3 | who or what judges a fit while the platform reader is down | untyped | F3 |
| A4 | what a plan-level move is, in Clojure, on these two records | untyped | F4 |
| A5 | how a part-worked mission's existing phases become its starting records | untyped | F5 |

## Cascade

No pattern has been fitted yet.
