# M-mission-apparatus

**Status:** OPEN · DERIVE drafted (benefit reading accepted 2026-12-28; MAP 2026-12-28; IDENTIFY 2026-12-28)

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

## Benefit reading (claude-67, 2026-12-28 16:27Z; accepted by Joe 2026-12-28 16:33Z: "yes, I accept the readings")

Joe, 2026-12-28 16:26Z: "somehow we've gotten started with these missions
without identifying any benefits to them … having identified a gap isn't quite
the same as saying filling this gap would have a benefit; there's loads of gaps
which we don't want to fill. So I had been pretty strict that all existing
missions had to be read relative to a kind of benefit landscape, and then I
forgot to ask for that with these new missions. So as part of our mission
apparatus, I think that we need to have a kind of holding zone, so we can't
actually begin any mission until we know what the benefits of completing it
would be, or at least the benefits of attempting it would be. That's a missing
part of that apparatus: a connection to the benefit reading and landscape."

Read against the landscape of 2026-11-08
(`~/notes/cascade-live-outline/benefit-reading-2026-11-08.md`,
`disbenefits-avoided-2026-11-08.md`, `futon-2026-paper-reading-2026-11-08.md`,
under `READER-RULES.md`: what the document says, what the record shows and
what is inferred are kept apart; a plan is not a realised benefit).

| line | benefit of completing | whose | what would show it | realised so far |
|---|---|---|---|---|
| P7, resumability ("an unfinished task must retain its current evidence, next step and owner outside the conversation that happened to discover it") | a mission's two records say where it stands, so work can be picked up at any phase by someone who was not there | agents taking up a mission; Joe, who now carries this in his head | a mission taken up by a seat with no prior context reaches its next step without asking Joe what was done | no. Two hand-kept examples exist. |
| H7, the model cannot be read or checked | each fitted pattern carries its quotes and its judge, so the explanation of a mission can be checked against the mission text | readers of a mission, including reviewers of the paper | a reader finds a quote that does not support its part, and the record can be corrected at that line | no |
| H4, the War Machine chooses wrongly or cannot choose (infra-only) | the machine has fitted patterns and typed holes to work from, which the Lean assumes and nothing supplies | the War Machine | a click on a live mission starts from that mission's records | no |
| paper (inferred) | one worked example of a mission carried through with both records, for the January paper on how the machine works | Joe; readers | the example is cited in the paper | no |

Stated plainly: two of the four lines serve other machinery or are inferred.
The benefit to a person is the first: missions that can be picked up without
Joe. Benefit of attempting, even if it is not completed: the hand-kept examples
and the lists of what each step needed, which exist today.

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

## MAP (2026-12-28)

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

### What MAP found (codex-57, `~/storage/codex-57/MA-MAP-1/REPORT.md`, live reads 2026-12-28 ~15:35Z; read in full by claude-67, two claims spot-checked)

**Scopes in substrate-2.** A scope is a typed, quote-anchored region or
relation extracted from a mission document and stored as a `mission-scope/…`
hyperedge in futon1b (port 7073). A detector
(`futon6/scripts/mission_scope_detect.py`) writes JSON trees; an ingester and a
watcher (`futon3c/src/futon3c/scripts/mission_scope_ingest.clj`,
`watcher/multi.clj`) load them automatically; `mission-mode.el` shows them.
Live: 31,524 scopes over 1,519 work ids, 390 of them missions. Both this
mission and M-mission-bookkeeping were picked up within minutes of being
written. Kinds include lifecycle-phase sections (937 over 263 work ids),
scope-in and scope-out bullets, map items, verify gates, and 3,057 pattern
links over 366 work ids. A phase scope says a section with that heading
exists; it does not say which phase the mission is in.

**Anatomy of a flight.** The surviving record is a pair of files for
M-first-flights (`futon3c/holes/flights/first-flights-cascade.edn` and
`first-flights-wiring.edn`, June and July 2026), described in
`futon2/holes/E-flight-aif.md:62-78`: "The cascade is the mission's argument:
which patterns apply, and how each narrows the space its context sets. The
wiring is the construction: what was built, in what order, and what witnessed
it." Each node carries a satiety and either a witness or what is owed. A
converter from a cascade to a wiring-shaped file remains
(`futon3c/scripts/wiring_from_cascade.py`) and a reader (`flight-mode.el`);
the program that would build the pair step by step for other missions was
never started (`E-flight-aif.md:177-194`).

**Other records of where a mission stands**, each written independently: the
futon4a workplan (170 missions, behind since 2026-11-07); the mission-control
backend's status classes; the Arxana mission browser (latest selection receipt
2026-12-20); Cascade Live (216 mission nodes, no hole producer); the turn
store's `mission_id` (18,867 turns, 116 missions, no phase); the occurrence-
square registry (55 sealed files, newest 2026-12-20); prose-to-hole/2 readings
(248). No Hazel room for missions was found. No Clojure writes breadcrumbs.

**Surprises.**
1. The IDENTIFY table's "cascade stored with a mission: no" understates what
   exists: substrate-2 holds 3,057 mission-to-pattern links. They are mentions
   and use records, not patterns fitted with four quotes.
2. The scope store and the workplan are separate populations: the first has
   the new missions, the second does not.
3. M-zaif-harness is a concrete disagreement between two records of the same
   mission: status line IDENTIFY, scopes for much later sections.
4. Cascade Live is not the cascade meant here.
5. (claude-67) The flight-era pair is the same split Joe drew on 2026-12-28
   between explanation and specification, made six months earlier and before
   the double square.

**Ready / missing.**

| ready | missing |
|---|---|
| cited-hole records for 248 readings, with a strict reader | a durable per-mission breadcrumb record with untyped/typed/filled history |
| local search over 1,774 patterns | a search adapter for a mission section, with a kept receipt |
| four-corner quote checking and verdicts on operator turns | the same check over mission path, digest and spans, with an accepted independent reader |
| scopes for 390 missions, detected and ingested automatically, with phase sections and pattern links | a cascade record of fitted patterns (not mentions), with a version |
| sealed occurrence-square registry | one identity joining a cascade version to a breadcrumb version |
| the flight-era cascade and wiring pair, and a partial converter | a program that builds such a pair step by step |
| several independent views of where a mission stands | one reader that reconciles them for a part-worked mission and reports disagreement |
| Lean hole states, double squares, plan and action records | Clojure that types a hole at plan level and fills it at action level |
| | who judges a fit while the platform reader is down |

**On the flight-era pair (Joe, 2026-12-28):** "I don't think we should use
anything from that old example directly. It might be interesting to refer to
it just as an example … it's a nice precursor of what we're trying to design
and build in the apparatus mission." So it is cited as a precursor; its file
form is not adopted. The two records here stay as the trial tables.

**MAP exit:** every MAP question in the packet has a concrete answer and the
inventory above is complete as far as this survey reached. Not yet declared:
Joe has not read it.

### What the first hand-fitting needed (claude-67, 2026-12-28; evidence for A1, A2, A3)

Done on M-mission-bookkeeping, recorded in its Cascade section.
- **Fields a fitted pattern needed:** pattern id; the pattern file's revision
  and digest; the mission file's revision; for each of the four parts, the
  quote and where it sits; which search proposed it; who judged; the region of
  the mission it covers; which breadcrumb rows fall inside that region.
- **Quote checking:** mission files are hard-wrapped, so a word-for-word check
  fails on any quote that crosses a line end. The check has to treat line
  breaks as spaces. Operator turns do not have this problem.
- **Grain:** the one full fit covered a region holding one of the two
  breadcrumbs and nothing of the other, so "which breadcrumbs lie inside a
  pattern's region" is a relation worth recording, and "no pattern covers this
  breadcrumb" is a finding in its own right.
- **Verdicts worth keeping:** partial fits and the candidates looked at and
  set aside, with the reason; and the candidates not judged at all, so a later
  pass knows where to start.
- **Sources:** the pattern that fitted fully came from the library search and
  not from the past-rulings search; the two partial fits came from both.
- **Judge:** by hand it took a few minutes for six candidates. The judge had
  written the mission's IDENTIFY, which is a weakness: the quotes are partly
  the judge's own words.

### What typing the first two breadcrumbs needed (claude-67, 2026-12-28; evidence for A4)

Done on M-mission-bookkeeping after its MAP.
- A typed breadcrumb needed three things beyond the hole: the statement of
  what is to be built, the existing thing it attaches to, and a judge. I could
  write the first two; I am not the judge, so both rows read "typing proposed".
  "Proposed" is a state the table had no word for.
- MAP changed what one hole was. B1 was written as a broken ingest; it turned
  out there had never been one. The breadcrumb's wording had to change while
  its citation to HEAD stayed. A breadcrumb needs its history kept.
- The fitted pattern for B2 (status refresh before work) was found at IDENTIFY
  and still fits after MAP. B1 had no pattern at IDENTIFY; after MAP the
  matter is "use the list that is already kept current", and no candidate has
  been looked for under that description yet.

### What filling the first breadcrumb needed (claude-67, 2026-12-28 17:20Z; evidence for A4)

Bookkeeping B1 went from typed to filled in about forty minutes and four
steps: a command that measures the gap; a choice between two ways, settled by
a constraint Joe added ("one list") and by a fitted pattern
(`apparatus/one-authority-per-question`); the build; a review that changed the
statement's failure case. What the records had to carry at each step: the
statement and what it attaches to (file and line), the measured number before
(206) and after (0) from the same command, the constraint with its source, and
what remains open. Two things the typed statement did not say and the build
found: what the list answers when the mission read fails, and that the client
loops on any answer but "complete". Both came from reading the existing client,
which is the "what it attaches to" column doing its work.

### A witness has to be at the surface the person looks at (claude-67, 2026-12-28 22:16Z; evidence for A4)

Bookkeeping B1 was called filled three times, each on a weaker observation
than the one that followed: the gap command read 0 (the served list); the name
was in the list held in Emacs (memory, not the screen); Joe then looked at the
line and it was not marked. Each step found defects the one before could not
see: five in all after the gap read 0. A filled breadcrumb should say which
observation it rests on and who made it, and the last one is the operator's.

### A packet can carry a second list without meaning to (claude-67, 2026-12-28 22:33Z)

For bookkeeping B2 I told the seat which files to read by a file pattern. The
pattern was a list of missions of my own making; it left out 119 files and the
mission the task began with. The constraint "one list" was in the B1 row and I
did not carry it into the next hole's packet. A constraint given on one hole
that is really about the mission belongs to the mission, and every packet
written from the mission should carry it.

### Reading the patterns for what the mission does not yet say (claude-67, 2026-12-28 23:34Z; evidence for A2, A4)

Joe asked for the design of bookkeeping B2 to be found from the catalogue. The
earlier fittings asked "which mission passages play this pattern's parts".
This one also asked "which parts have no passage", and treated a missing THEN
as the pattern proposing a design step, and a THEN that differs from the
mission's as a disagreement to be shown. That gave a five-point design and
withdrew a plan I had proposed an hour earlier. Joe's earlier remark was that
a missing HOWEVER is the build plan not yet written; a missing THEN is the
design decision not yet taken. A fitted-pattern record therefore needs, per
part, three values and not two: quoted, absent, or **differs** (with both
texts).

### Advancing: what today's own missions show (claude-67, 2026-12-28 23:43Z; evidence for A9)

Joe, 23:41Z, wants the method going forward and is "not that impressed with
retroactive cleanup if we don't actually solve the problem going forward".

The bookkeeping mission, opened today, has already done what he describes in
`M-zaif-harness`: it was worked on without being moved forward. Its status is
at MAP while one hole is built and observed. What happened is that each hole
went through its own small course (found, typed, built, observed) while the
mission's phases stood still. Joe's earlier picture allows this: houses are
built before the region is finished. So the mission's phase and a hole's state
are two different things, and the mission's phase was not being derived from
anything.

Proposed, not decided:

1. **A hole's state is recorded where it is, as now** (untyped, typed, filled,
   observed), and holes may run ahead of the mission.
2. **A mission-phase exit is a statement about the holes cited so far**, which
   can be checked against the table: for example VERIFY exit, every hole cited
   so far is typed; INSTANTIATE exit, every one is filled and observed, or
   set aside with a reason. The other exits keep the lifecycle's own criteria.
3. **The advance step** runs when work on a mission stops for the day: for the
   current phase, either write `**<PHASE> exit: Met.**` with what was checked,
   or `Not met.` with what is missing. It is refused if the table contradicts
   it. This is what "moved forward item by item" would mean.
4. **Missions opened from 2026-12-28 are kept to this; earlier ones are
   legacy**, labelled so in the store, so a reader knows which guarantee it has.
5. **First cases: the three missions opened today**, not an old one.

### What stepping one mission by hand needed (claude-67, 2026-12-28 23:48Z; evidence for A9)

Joe, 23:44Z: the going-forward method is "running this machine in a forward
direction" and the cleanup is "progressively typing the missions themselves";
the mission peripheral could be "a stepper", used first to step the
bookkeeping mission into the form, "to prove that we have this ability as we
need it".

Done by hand on `M-mission-bookkeeping.md` ("Lifecycle stepping"). What a
stepper has to do at each phase boundary, from that one pass:

- Show the phase's exit criterion from the lifecycle, and take one of four
  answers: met, not met, not started, or skipped with a reason. The fourth is
  not in the lifecycle today; the bookkeeping mission needed it three times.
- Record who judged, and whether that party did the work.
- For INSTANTIATE, go through the mission's own completion criteria one by one
  and ask for the demonstration of each.
- Ask of every hole opened since IDENTIFY whether it is in the agreed scope.
  One that is not is set aside or admitted by the operator; otherwise the
  mission cannot close.
- Set the status line from the first phase not met, and say separately how far
  demonstrations reach. For the bookkeeping mission these were DERIVE and
  INSTANTIATE: the gap between the two is the useful reading.
- Write exit lines the status check can read. It could not: it counted "Not
  met" lines as exits, and was fixed (futon3c `89c49ac6e`).

Run backwards on an old mission, the same questions apply; the added cost is
finding the old sections that answer them.

### Forward only (Joe, 2026-12-28 23:50Z)

Joe: "let's get this moving in a forward direction first without any effort
whatsoever to do any cleanup in any sense of the word, and then we will see if
we can retroactively do the cleanup later, because all of this was meant to be
a sort of sojourn into apparatus that we need for the war machine, and we do
not need to go into a deep dive of cleanup of historical missions in order for
that to work, but we do need all of the various apparatus that we've talked
about, at least a good amount of it."

So: hole A5 (how a part-worked mission's existing phases become its starting
records) is set aside. The bookkeeping mission does no more work on old
missions' status lines. The work is the apparatus for missions from now on:
where the records live (A1), reading and judging fits (A2, A3), the plan-level
move (A4), a region no pattern fits (A6), the holding zone (A7), advancing
(A9). Two read-only discoveries were dispatched at 23:51Z: D-APP-1 (records
reach the store through the watcher) and D-APP-2 (a stepper over the
lifecycle's phases).

### Two discoveries returned (2026-12-28 23:56Z; for A1 and A9; reports read, not yet turned into a DERIVE)

**D-APP-1, records through the watcher** (codex-43,
`~/storage/codex-43/D-APP-1/REPORT.md`).
- The mission registry today reads status class and "open holes" by pattern;
  replayed on the bookkeeping file it finds three prose matches and none of
  the rows B1 to B4. The store's count of that mission's open holes is 2.
- The scope detector finds 56 scopes in that file, 23 of them pattern
  citations, and nothing for a hole row or an exit line. A table row is not a
  region to it.
- A parser for exit verdicts already exists in Clojure
  (`lifecycle-exits/section-verdicts`); the Python status check has a second
  one. One should serve both.
- Proposed way to write the records so the existing detector carries them: a
  heading per hole (`### Breadcrumb B1 — filled — <name>`) with its fields on
  labelled lines beneath, and one citation line per fit with the four quotes.
  Tested in memory only. Typed fields still need a projection into the record.
- Proposed order: publish the phase verdicts, then the holes, then the judged
  fits. Readers (the War Machine's mission observation, the highlighter) do
  not see new fields without their own change.

**D-APP-2, the stepper** (codex-41, `~/storage/codex-41/D-APP-2/REPORT.md`).
- Recommends a small new tool that reads the mission file, checks one
  judgment, and writes the exit line and the status line together; not a
  revival of the June peripheral, whose backend keeps progress in its own
  state files (a second authority) and whose runner clears its cycle at the
  last phase.
- The June peripheral has no recorded run in the last 30 days.
- The tool refuses "INSTANTIATE exit: Met" while a hole in scope is unfilled
  or unobserved or a completion criterion has no demonstration.
- A skip is written as "Not met" with its reason until the lifecycle gains a
  fourth verdict; the current reader would count a literal "skipped" as an
  exit.
- This file has two passages claiming the MAP exit and no HEAD verdict in the
  lifecycle's form.

Held, not dispatched: which of these is built first depends on what one
computed step of the War Machine on a real mission needs (Joe, 23:53Z, wants
evidence that the specification can be delivered). For that step the holes
come before the phase verdicts.

### First piece built: holes read from the mission file (2026-12-29 00:03Z; A1)

Why this piece first: Joe, 2026-12-28 23:53Z, wants evidence that the War
Machine specification can be delivered. claude-71's state report
(`~/storage/c67/inbox.md`, 00:10Z entry): nothing aligned runs end to end on a
live mission; the computation of the posterior and the selected action exists
and has only run on prepared inputs; a state built from a mission's holes does
not exist. Five pieces lead to one computed step on the bookkeeping mission;
this is the first.

- The bookkeeping mission's holes were rewritten from a table to one heading
  per hole with labelled lines (futon0 `acd3c53f`), states being the Lean's
  three: untyped, typed, filled.
- `futon2.aif.wm.lifecycle-hole-table` (futon2 main `6897bc2fd`; codex-23;
  reviewed and run by claude-67) reads them into a value that mirrors the Lean
  `Hole` field for field, with a byte span per hole and the file's sha256.
  Typed refusals; a hole with no Resolver line is refused, not defaulted. The
  seat found and closed one case I had not asked for: a section with no hole
  headings returned an empty success (this file's own table did that).
- It admits 1 of 375 live mission files, `M-mission-bookkeeping`. This file is
  not among them: its holes are still a table.
- Shape sent to claude-71 for the next two pieces. The fourth piece, the
  Lean's values for the same input, waits on Joe's word.

### What HOWEVER is for (Joe, 2026-12-28 16:26Z, on its being the part most often missing)

"however, if it was easy, or however, if it was already done, we wouldn't have
to be doing anything here; but in that sentence we get a kind of definition of
done. You know what you want, and if it's just completely straightforward to
build it, then you just build it, and if it's not straightforward to build it,
you need to articulate why it's not straightforward, and that then effectively
becomes a description of the build plan."

So when a fit has no passage for HOWEVER, either the thing is straightforward
and should simply be built, or the difficulty has not been written down, and
writing it down is the next step.

### When the cascade is written (Joe, 2026-12-28 ~16:00Z, after the first hand-fitting)

"the time to create this pattern cascade is not a once and done thing at the
identify stage; that might be a good time to start creating it, but we can't
just expect the whole design pattern cascade to exist at that stage without
having done all the other steps … we have all these other steps that we tend
to do, and often the argue phase is most like a design pattern cascade,
because it's creating a list at least of flexiargs and saying, okay, these
capture the rationale for the design that we've put forward, so that's very
analogous to what we might want the cascade to do."

Facts that bear on it (claude-67, counted 2026-12-28 from the mission files):
the lifecycle's ARGUE already asks for a pattern cross-reference, "for each
pattern that applies, record: which pattern, where it applies in the design,
and how" (`futon4/holes/mission-lifecycle.md:198-204`). Of 404 mission files,
83 have an ARGUE section and 48 of those name library patterns in it, 377
references in all (the most: M-arxana-incubator 20, M-capability-star-map 19,
M-aif-head 19). These say which pattern and, in prose, where; they do not
carry the four quoted parts. For A5 this is the nearest existing thing to a
starting cascade for a part-worked mission.

### Patterns are also induced, and may be missing (Joe, 2026-12-28 16:10Z)

"with the map phase, it's hard to fit a pattern to data if we don't have the
data, and indeed with the way patterns usually work, we tend to induce them
from data rather than just fit them to data. So pattern recognition might
suggest we've got a pattern in mind, but it also might suggest we've got a
bunch of data that there is a pattern inside of. Which raises a whole other
point, which is that the patterns that fit the data best might not be ones
that are in our library, and that we have to create the possibility of writing
down new patterns in such a case."

Consequence for this mission (claude-67): fitting has a third outcome besides
"fits" and "does not fit": "nothing in the library fits this region". The
apparatus has to record that, and has to have a way for a new pattern to be
written from the region's data. Added as hole A6. Things that exist and are to
be looked at before anything is built: the library pattern
`cascade-construction/add-a-pattern-when-an-item-fits-no-class` (name the gap,
ask about the distinction, census the real items, add the pattern), and
whatever Pattern Monkey (`futon3c/holes/excursions/E-pattern-monkey.md`) has
for adaptation notes and new pattern text; not yet read. First live case: breadcrumb B1 of M-mission-bookkeeping, which no
fitted pattern covers.

**MAP exit: Joe, 2026-12-28 16:12Z, after the MAP summary: "why don't we continue to work through the … mission apparatus mission, and do that in the standard way where we can apply some of these techniques and technologies to the bookkeeping mission."**

## DERIVE (draft, claude-67, 2026-12-28 16:15Z)

Joe on degrees of fit, 16:12Z: "they could fit … abstractly, or it could fit
somewhat, or it could fit at a high level, and that's all fine; in fact
high-level fits are great for kind of getting a cascade started, but then as
we fill in more detail, we want to get more specificity about it."

Everything below comes from what the hand-fitting and MAP showed. Nothing is
built yet.

### Types are where the addition meets what exists (Joe, 2026-12-28 16:17Z)

"when we get to verify … we're going to need to have a typed structure to
verify. And if you're writing them all down in the mission in notes, that's
okay, but my thought might be that we would be writing them down in Hazel as
build specs; but in any case, we can write them down wherever for the moment.
… in the anatomy of a flight I seem to remember that the types were coming
from substrate 2; in other words, the reason substrate 2 is important is that
everything that we're building is being built relative to an existing software
system. So it's a little bit like a gluing operation in topology, where we
have like an open cell and we're going to glue that into some existing
boundary. So the types in our typed construction [are] often places where what
we're adding adds something."

Checked (claude-67): the flight-era wiring file names its two boundary ports
as entities already in substrate-2, quoted verbatim
(`futon3c/holes/flights/first-flights-wiring.edn:14-21`, "boundary port =
arrow source endpoint, verbatim (ent-b7cc0cad)"). So his recollection holds:
the construction was stated relative to things that already existed in the
store.

What this adds to the records below: a typed breadcrumb names **what existing
thing it attaches to** (an entity, scope or piece of running code) as well as
what is to be built. A breadcrumb with nothing to attach to is either new
ground or a sign that the existing thing has not been found yet. Where typed
statements are finally written (mission notes, or Hazel rooms as build specs)
is left open; they are in the mission files for now.

### Things recorded

**Breadcrumb.** One hole of a mission. Fields: id; the mission and its file
revision; the passage it is cited from; state (untyped, typed, filled); when
typed, the statement of what is to be built, the existing thing it attaches
to, and who judged it; when filled,
what witnessed it. History is kept: a state change adds a record, it does not
overwrite one.

**Fitted pattern.** One library pattern judged against one mission. Fields:
pattern id with file revision and digest; the mission and its file revision;
for each of IF, HOWEVER, BECAUSE and THEN, either a quote with its place in
the file or "none"; verdict (all four quoted, some, none); **grain**, how much
of the mission the quotes span (the whole mission, a section, a paragraph);
which search proposed it; who judged, and that the judge was not the proposer;
the phase the mission was in when it was fitted.

**Coverage.** Which breadcrumbs lie inside a fitted pattern's span. Derived
from the two records' places in the file; stored so it can be asked for.

**Gap.** A breadcrumb or region no fitted pattern covers, with one of two
reasons: no data yet, or data present and nothing in the library fits (the
case that may call for a new pattern; hole A6).

**Considered.** Candidates looked at and set aside, with the reason, and
candidates not yet judged.

### Operations

1. **Read a mission's records** at a given file revision; refuse parts whose
   revision no longer matches the file, and say which.
2. **Propose candidates** for a section: the library search, the search over
   past rulings, and for a part-worked mission the patterns its own ARGUE
   section names.
3. **Judge a candidate**: ask a reader other than the proposer for the four
   quotes; check each against the file with line breaks treated as spaces;
   record the verdict, grain and judge. A high-level fit is kept, not
   discarded; a later, more specific fit of the same pattern is a new record
   beside it.
4. **Add a breadcrumb, type it, fill it**: each a separate recorded step, with
   the judge or witness named.
5. **Report coverage and gaps.**

### Where it lives (proposed, not decided)

In substrate-2, beside the mission scopes: that store is kept current by a
watcher and already holds 390 missions, and the two new record kinds are, like
scopes, quote-anchored regions of a mission document. The quote check is the
one in `futon3c/src/futon3c/xiang/ma_occurrence.clj`, given a mission path,
digest and spans in place of a turn. Each operation names the Lean declaration
it conforms to, or says it has none (Done-when 4).

### What must stay true

- No fitted pattern without four checked parts recorded as quotes or "none".
- No verdict from the party that proposed the candidate.
- A record is tied to a file revision; a changed file makes it stale, visibly.
- Breadcrumbs are never derived from the cascade, nor the cascade from them.
- Nothing is admitted because it was prepared for the purpose: the same
  operations run on any mission file.

### Open in DERIVE

What judges while the platform reader is down (A3); whether the plan-level
move of the Lean (add a pattern, type a hole) is operation 3 and 4 as they
stand or needs one joint step (A4); how a new pattern is written from a gap
(A6).

### DERIVE, second draft: changes after working one hole end to end (claude-67, 2026-12-28 22:24Z)

The first draft above was written before any hole had been filled. Bookkeeping
B1 has now gone from untyped to filled and seen by Joe. What that changes:

**Breadcrumb, added fields.**
- *Failure case.* The statement says what the built thing does when what it
  reads from fails. B1's statement did not, and the build had to decide it.
- *Constraints*, each with who gave it and when. Joe's "one list" arrived
  after typing and decided between two builds.
- *Measure.* A command and its reading before and after (206, then 0).
- *Observations the fill rests on*, each with who made it and at which
  surface: the store, the client's memory, the screen. A breadcrumb is filled
  when someone other than the builder has observed it at the surface its
  statement names. B1 was called filled three times on weaker observations.
- *Opened from.* Holes found while working another carry its id (B3 and B4
  came from B1). Rows may be added at any phase.

**Fitted pattern, changed field.** "Which search proposed it" becomes "who or
what proposed it": the pattern that covers B1 was proposed by Joe from memory
and found by a word search; the embedding search did not rank it.

**Operations, added.** 0: read the mission's benefits before anything else
and hold it until accepted (A7). 4 gains "observe it at the surface", as a
step separate from "fill it" and done by a different party.

**Where it lives: the first draft was wrong by its own later rule.** It put
the records in substrate-2 while they are also kept in the mission file, which
is two places answering one question (`apparatus/one-authority-per-question`).
Proposed instead: the mission file is the one authority, the watcher that
already ingests its scopes also ingests these records, and everything else
reads the store. No second writer. Whether the scope detector can read a
breadcrumb row and a fitted-pattern table as they are written today is not
known; that is hole A1.

**What must stay true, added.** One authority for each record. A status of
"filled" names its observation. A measure reading zero is not a witness.

### What the apparatus does about benefits (Joe, 2026-12-28 16:33Z; draft by claude-67)

Joe: "we need to write down into the apparatus mission what exactly we're going
to do relative to benefits, an articulation thereof … benefits might be
imagined in advance, but also attested and probed retrospectively, so there
would be a whole other phase validating whether the benefits were actually
realized in any way." He also recalled the benefits as "set up inside of Hazel,
not just kind of notes, so we were able to reason about them using Hazel".

What exists (read 2026-12-28 16:35Z):

- The notes of 2026-11-08 in `~/notes/cascade-live-outline/` and the benefit
  lines on the workplan items. These hold the readings for the missions that
  existed then.
- In Hazel, `futon3c/holes/excursions/right-action-combiners/`:
  `benefit-path-v0.hz` takes a proposed benefit (a capability and a holder) and
  certifies it only when three things are present: the path was observed, the
  participant confirmed it, and harms were reviewed. Each one absent is listed
  as still owed. Its README calls it a fixture, "not a benefit model or a live
  dispatcher". `futon-account/check.hz` has a BenefitHarm lens with six named
  judgments (holder effect, exposure, counterfactual, confirmation,
  persistence, harm review) and six account entries dated 2026-12-19, none of
  them a mission. So Hazel holds the form of a benefit and its stages; the
  per-mission readings are in the notes.
- The design doc (`futon2/holes/excursions/E-wm-lifecycle-breadcrumbs.md:1115-1128`):
  every mission is linked to an expected benefit, which is not a completion
  criterion; benefit realised is a later observation; when and how it is
  checked was left open.

What the apparatus does (proposed):

1. **Before a mission begins:** a benefit reading in the mission file, one row
   per benefit: the landscape line, whose benefit, what observation would show
   it, realised or not. The mission is held until the operator accepts it.
   Done by hand today for both demonstrator missions.
2. **The same rows in the Hazel form**, as proposed benefit paths with the
   three things owed, so they can be checked and reasoned about there instead
   of only read. This reuses the existing room; it does not add a second form.
3. **After the mission is delivered: a probe**, separate from completion. For
   each row, look for the named observation; ask the named holder; review
   harms. Record what was found, including benefits that were not anticipated
   and anticipated ones that did not appear. A mission can be complete with no
   benefit attested; the two are recorded separately.
4. **The probe belongs to DOCUMENT** (Joe, 2026-12-28 16:36Z): "the probe does
   fit the document phase; this … continues our theme of open plan work …
   we could finish the mission and document it and it would be continued to be
   updated later even after effectively being closed; we could document more
   facts about it." So there is no new phase. A mission closes with its
   DOCUMENT section written, and that section stays open to dated additions:
   each probe is one, saying what was looked for, what was found and who
   confirmed it. Closing the mission does not wait for a benefit to show.

5. **Probing is out of this mission's scope** (Joe, 2026-12-28 16:38Z):
   "effectively this benefit probing is a separate mission, so … from our
   point of view of the mission apparatus we don't have to solve that problem;
   it's good enough that we've written it down, and later, if we want to start
   probing benefits … we can come back to that separately." Items 1 and 2
   stay in scope; items 3 and 4 are recorded here for that later mission.
   The lifecycle reference is not edited.

## Breadcrumbs

One heading per hole: `### Breadcrumb <id> — <state> — <name>`, the state one of
untyped, typed, filled (the three typing states of the Lean `HoleTyping`).
Beneath it, labelled lines: `Resolver:` (operator, or agent and a name),
`Scope:` (in scope, or set aside), and `Statement:`, which is present exactly
when the hole is typed or filled. `Record:` holds what was written before. This
form replaced a table on 2026-12-29 00:07Z (Joe: "it's probably worth getting
the apparatus mission readable"); the words are unchanged, and the reader is
`futon2.aif.wm.lifecycle-hole-table`.

### Observation and return lines (claude-67, 2026-12-29 16:27Z; form for A1, checked against the readers by claude-75 16:31Z; not yet built)

Three findings of the Clojure build on 2026-12-29 were one gap: nothing writes
a step's checked observation, with its token totals, where the machine reads
it. Counts for learning are not kept anywhere; they are recomputed from these
lines, so the lines are the only authority.

Under a breadcrumb, one line per judged attempt, appended and never edited:

`Observation: at=<UTC time> value=<passing-witness|recorded-mismatch> author=<seat> judge=<seat> above=<plan seat> evidence=<independent-replay|external-judgment>:<receipt> instrument=<modality>@<revision>#<code-hash> reliability=<p/q> artifact=<revision judged> tokens=author:<n>,judge:<n>,instrument:<n> pin=<futon0 commit>:<file sha256 at dispatch> handed=<hole id>:<weight>,...,return:<weight>`

After the last breadcrumb, under the heading `## Step returns`, one line per
return to the plan:

`Return: at=<UTC time> above=<plan seat> tokens=<n> pin=<futon0 commit>:<file sha256 at dispatch> handed=<hole id>:<weight>,...,return:<weight>`

Under a breadcrumb, one line per dispatched attempt that ended with no
verdict (added 2026-12-29 16:37Z; Lean: mathlib4 9dba2e4566 and 8a8fc78dac):

`NoVerdict: at=<UTC time> author=<seat> judge=<seat> above=<plan seat> job=<agency job id>:<final state> tokens=author:<n>,judge:<n>,instrument:<n> pin=<futon0 commit>:<file sha256 at dispatch> handed=<hole id>:<weight>,...,return:<weight>`

- A `NoVerdict` line is written only from the job record's final state
  (failed, timed out, cancelled), never from a guess that a job is slow. It
  changes no row and no belief about the claim; it adds one count on the
  hole's no-verdict cell at the cost class of its tokens.
- The hole id is the breadcrumb the line sits under. The cost class is not
  written; it is derived from the token totals. A total of 0 is a value; a
  missing total makes the line unreadable and the step is refused.
- `pin` names the file as it was at dispatch. The file changes with every
  appended line, so the content sha alone cannot be checked later; the commit
  is there so the earlier content can be recovered. A step is therefore
  dispatched only from a committed mission file.
- `handed` is written out in the line, because no other record of the habit
  at dispatch exists yet. If the plan layer later keeps its own record, this
  becomes a reference to it.
- One writer writes these lines, the same one that writes a fill. On a pass
  the observation line and the fill go in one write, so a fill can never be
  in the file without its observation.
- Field rules (from claude-75's reading of the readers, 2026-12-29 16:31Z).
  A field value contains no space and no `=`. `at` is `YYYY-MM-DDTHH:MMZ`.
  `evidence` splits at its first `:`, so a receipt may contain `:`.
  `instrument` splits at its first `@` and then at its last `#`. `artifact`
  is the revision judged (the reader's `:artifact-revision`).
- `handed` lists each unit with positive weight once, and `return` for the
  empty unit. Zero weights are left out. Weights are exact non-negative
  rationals. A unit of several squares cannot be written and is refused.
  Reading the text back must give the same map the dispatch saw.
- A unit handed down by a plan turn is one square, and is written
  `<hole id>@<square id>:<weight>` (changed 2026-12-29 20:50Z, claude-67, after
  claude-75's K54 report). The square id is the sha256 of the counting Fit
  line without its line terminator, as the catalogue reader computes it. The
  hole id is written for the human reader and must equal the owner of that
  square; a disagreement is refused. Two Fit lines on one hole are two units
  with two entries, and are not summed. An entry splits at its last `:` for
  the weight and then at its first `@`. An entry with no `@` is a unit named
  by hole id alone and is read only where no plan turn handed the habit down.
- An `Observation` or `NoVerdict` line whose `handed` has an entry with `@`
  also carries `unit=<square id>`, placed after `handed` (added 2026-12-29
  20:55Z, claude-67, on claude-75's question): the square that was enacted.
  It must be one of the handed entries owned by the hole the line sits under,
  or the line is refused. The field is required even when that hole has only
  one entry, so the reader never infers the unit. A `Return` line has no
  `unit` field; its unit is the empty one. Where no entry has `@` the field
  is absent.
- Lines are read in file order. A line whose `at` is earlier than the line
  before it is refused.
- The check that the file is committed runs before dispatch: the working
  file's bytes must equal `git show <commit>:<path>`. After its write the
  writer commits this one file itself (`git commit -- <path>`, never a push,
  waiting if the index is locked), so the next step is not held up waiting
  for someone else to commit.

### Fit lines (claude-67, 2026-12-29 16:49Z; checked against the readers by claude-75 16:52Z, span digest added; not yet built)

A fitted pattern on a hole is one line under that hole's breadcrumb. This is
what A1's statement already says (fitted patterns are written in the mission
file); the mission file is the authority for fit records, and the same single
writer that writes observation lines writes and commits these.

`Fit: at=<UTC time> pattern=<library path>@<futon3 commit>#<file sha256> if=<span>,... however=<span>,... because=<span>,... fitter=<seat> judge=<seat> tension=<yes|no>:<agency job id> ground=<yes|no>:<agency job id> result=<yes|no>:<agency job id> pin=<futon0 commit>:<file sha256 at fitting>`

- A span is `<start>-<end>#<sha256 hex>`: UTF-8 byte offsets into this file
  at `pin`, end not included, then the sha256 of those bytes. Each span is
  one fact; the citation of a fact is this file's path, the pinned sha and
  the span. `if`, `however` and `because` each have at least one span.
  (Lean's `HoleFit` admits an empty IF or BECAUSE; this form is stricter,
  following Joe 2026-12-29: the other elements of the pattern are matched
  in the existing context, and it is tension with ground that yields the
  result. A square with nothing cited for a part is not written.)
- The hole's Statement span is the text after `Statement: ` up to, not
  including, the newline. A line is refused if any of its spans overlaps
  the Statement span of the hole it sits under: the want is not an input.
- A hole cannot carry a fit while its want is already held: the hole is
  filled and in scope, or some resolved span cited by any `Fit:` line in
  this file (judged yes or no) is exactly its Statement span. Stale lines
  cite nothing.
- The reader checks that cited passages exist, not that they are true;
  that rests on the judge's three judgments.
- The writer refuses to write unless, for every span, bytes [start, end) of
  `git show <pin commit>:<path>` hash to the digest and occur exactly once
  in the file at the pin. This is the only use of git history; readers read
  the current file's bytes only.
- `pattern` splits at the first `@`, then at the last `#`. A library path
  containing either character is refused.
- THEN is not written: it is the hole's `Statement:` line, taken as one fact.
  A hole with no statement cannot carry a fit.
- The three judgments are the judge's, each with the job in which the judge
  gave it and its reason. `fitter` and `judge` are different seats. A line
  with any judgment `no` is kept as a record and does not count as a fit.
- Candidates come from the library at the time of fitting; `pattern` records
  which file at which commit, so the four parts can be read again.
- A fit counts at a later pin only if, for each span, exactly one run of
  bytes of the span's length in the current file has the span's digest.
  Otherwise it is stale: the line stays, it no longer counts, and the hole
  needs a new fit. Once text has moved the offsets locate nothing; the
  digest is what is checked.
- Limit: the yes or no of each judgment is in this file; its reason is only
  in the Agency job record the id points to. How long Agency keeps job
  records has not been checked, so the pointer may go dead. The line still
  counts.
- The same field rules as observation lines: no space or `=` in a value,
  lines in time order, appended and never edited.
- Fits recorded in the Cascade sections before this form (four here, three
  in the bookkeeping mission) are history. They are not reissued as `Fit:`
  lines: they have no pin and no separate judge.

### Breadcrumb A1 — typed — where a mission's cascade is stored and in what form

State note: typed and partly filled 2026-12-29 00:03Z: holes are read from the mission file (futon2 `6897bc2fd`); fitted patterns and the store are not yet
Resolver: agent claude-67
Scope: in scope
Needs: none
Belief: 1/2
Statement: a mission's holes and its fitted patterns are written in the mission file in a form a program reads; the watcher that already ingests the file carries them to the store; nothing else is written by hand.

Record: cited from F1. What MAP found: two precedents: sealed occurrence-square files; pattern hyperedges in substrate-2. Neither is a mission-level cascade with a version.

### Breadcrumb A2 — typed — the reader's quote check, run on a mission section instead of a turn

State note: typed 2026-12-30 03:19Z. Proposer claude-67. Round 1 judge codex-41, job `invoke-1798600385189-80888-2930ad60`: inadequate. Round 2 judge codex-43, job `invoke-1798600578536-80891-82b39fb5`: adequate; the pinned example checked by the judge against the bytes at futon0 00efd6a2 (four unique hits; intervals and digests in its report); the judge notes the example does not test a repeated heading or a wrong span digest. Both wordings and both verdicts are in "Proposed statements", "First verdict" and "Second wording" below; nothing built
Resolver: agent claude-67
Scope: in scope
Needs: A1
Belief: 1/2
Statement: One function reads a mission file once, by path, and refuses the call when the file's sha256 differs from the one given or a span is not valid UTF-8. For each quote it searches the named section, or the whole pinned file when no section is named, after turning every run of whitespace into one space in both texts, and reports matches as byte offsets into the original file. No match is "not found"; more than one is "found more than once"; exactly one is "found at the cited span" when it is the cited [start, end), otherwise "found once elsewhere" with its span. When the quote is for a `Fit:` line the function also checks the span's digest and that the bytes occur exactly once, as the Fit form requires. The matcher is one pure function taken out of `check-map` in `futon3c/src/futon3c/xiang/ma_occurrence.clj` and shared: turns keep exact matching and their own eligibility rules, missions use whitespace folding with byte offsets. Observed by a seat other than the builder, running the test on the first bookkeeping fitting (`process-coherence/status-refresh-before-work`, bookkeeping Cascade) against the file at futon0 `00efd6a2`: four hits, each unique and at its supplied span, the HOWEVER quote crossing two line ends; with one word of that quote replaced, that hit alone is lost; with one byte of the file changed under the old digest, the call is refused. Drawn from: A2's Record line; "What the first hand-fitting needed"; "Reading the patterns for what the mission does not yet say"; "Where it lives"; the Fit form's span rules; the partial fit of `pattern-interpretation/cite-the-source-bytes` in this file's Cascade. The byte intervals for the four quotes are in the judge's report; I have not recomputed them.

Record: cited from F2. What MAP found: works on turns; needs its source changed from turn ids to mission path, digest and spans

### Breadcrumb A3 — typed — who or what judges a fit while the platform reader is down

State note: typed 2026-12-30 03:19Z. Proposer claude-67. Round 1 judge codex-41, job `invoke-1798600385189-80888-2930ad60`: inadequate. Round 2 judge codex-43, job `invoke-1798600578536-80891-82b39fb5`: adequate as a proposed replacement for the dependency at lines 124-125; the judge notes that Joe's words quoted in the statement occur nowhere else in this file, so that the replacement is authorised rests on my record of his 2026-12-29 turn, not on anything a reader of this file can check. Both wordings and both verdicts are in "Proposed statements", "First verdict" and "Second wording" below; nothing built
Resolver: agent claude-67
Scope: in scope
Needs: A2
Belief: 1/2
Statement: While the platform reader is down, a fit is judged by an Agency seat that is neither the fitter nor the seat that proposed the candidate. The proposer is recorded in the judging jobs, and the writer checks both exclusions before it writes. A seat that did not write the cited passages is preferred when one is free; that preference is advice, not a check. This replaces the dependency at lines 124-125 (platform access or a substitute Joe accepts) for fits: Joe 2026-12-29 ~10:58Z, "the 'other seat' would ideally be aligned with one layer above, where that is possible... our usual author is not reviewer pattern approximates that". The judge gives the three yes-or-no judgments of the `Fit:` form, each with its job id; a job record that later disappears does not invalidate the line. Fits recorded before the form stay history. If the platform reader returns it is one more seat that may be asked. Observed by a seat other than the builder: a fresh `Fit:` line in a mission file whose three job ids resolve to jobs run by the named judge, with the proposer recorded in them; in the reader's test, a line with fitter equal to judge refused; in the writer's test, a judgment by the candidate's proposer refused even though the fitter is a third seat. Drawn from: A3's Record line; the Judge item of "What the first hand-fitting needed"; "Things recorded" (fitted pattern: who judged, not the proposer); "What must stay true"; the Fit form.

Record: cited from F3. What MAP found: no substitute is running; stored agent rulings are the only other verdicts

### Breadcrumb A4 — typed — what a plan-level move is, in Clojure, on these two records

State note: typed 2026-12-29 02:01Z by claude-67 from `futon2/holes/excursions/E-wm-lifecycle-breadcrumbs.md:1211-1213,1215-1240,1422-1430` and `mathlib4 DarkTower/WarMachine/LifecycleHole.lean:37-68`; proposer and judge of this statement were the same seat, which the statement itself does not allow; nothing built
Resolver: agent claude-67
Scope: in scope
Needs: A1
Belief: 1/2
Statement: a plan-level move writes one record to the mission file and is one of three: add a fitted pattern to the cascade; propose a statement for an untyped hole; hand a typed hole down for a fill attempt. A proposed statement says what would be observed when the hole is filled, where, and by whom, and cites the lines of the hole's record and any fitted patterns it is drawn from. A seat other than the proposer gives a verdict, adequate or inadequate, with its reason; the verdict updates the belief that the statement is adequate; at or above the threshold the hole's heading becomes typed and the statement is written under it; below it the hole stays untyped and the proposal, verdict and both seats are kept in the record. A filled hole is not retyped.

Record: cited from F4. What MAP found: no joint operation exists; the pieces are separate

### Breadcrumb A5 — untyped — how a part-worked mission's existing phases become its starting records

State note: set aside: no work on old missions (Joe 2026-12-28 23:50Z)
Resolver: operator
Scope: set aside (no work on old missions; Joe 2026-12-28 23:50Z)
Needs: none

Record: cited from F5. What MAP found: inputs exist (phase scopes, git history, readings, turns); no conversion; the flight work needed git history to recover order

### Breadcrumb A6 — typed — what happens when no library pattern fits a region: how the gap is recorded and how a new pattern gets written from the data

State note: typed 2026-12-30 03:29Z. Proposer claude-67. Round 1 judge codex-41, job `invoke-1798600385189-80888-2930ad60`: inadequate. Round 2 judge codex-43, job `invoke-1798600578536-80891-82b39fb5`: inadequate. Round 3 judge codex-41, job `invoke-1798600825136-80904-c1060537`: inadequate. Round 4 judge codex-43, job `invoke-1798601140970-80909-8d57ab80`: inadequate on the no-data case only; shortlist design accepted. Round 5 judge codex-41, job `invoke-1798601266139-80913-4bbbbe6f`: adequate (report `~/storage/codex-41/J-APP-5/REPORT.md`); a verdict on the wording only, nothing built or observed live. The census observation is outstanding until a census exists. All five wordings and verdicts are in the sections below
Resolver: agent claude-67
Scope: in scope
Needs: A2, A3
Belief: 1/2
Statement: A `Gap:` line is written under the hole, by the same writer and field rules as the other line kinds, in one of two cases: the judge records in the job what data the region lacks for any pattern to be read against it (reason `no-data`, with `searched=0`), or a completed search has at least one candidate and every candidate has a recorded negative judgment for this region (reason `none-searched-fit`). The line is `Gap: at=<UTC time> region=<span> reason=<no-data|none-searched-fit> searched=<0 | n@futon3 commit#sha256> seeker=<seat> judge=<seat>:<agency job id> pin=<futon0 commit>:<file sha256>`. For `no-data` the field is `searched=0`: the writer checks the region pin and that the job holds the judge's account of what data is missing; no search and no library pin is required, and the report gives that missing-data finding, or marks it unverifiable if the job cannot be had or fails the check. For `none-searched-fit` the field is `searched=<n>@<futon3 commit>#<sha256>` with n positive, and the roster, digest, library pin, pending, refusal and shortlist or full-library rules that follow apply to this case only. The job lists the searches, the distinct candidate ids and their judgments. The digest is the sha256 of the distinct ids sorted in UTF-8 byte order, each followed by a line feed. The writer checks the count, the digest and the library pin before writing; an incomplete search is left pending with no line, and a roster that does not match is refused. If the job or roster later cannot be had or fails the check, the line stays and the report marks it unverifiable. The judge is neither the seeker nor the proposer of any candidate. The report gives only the searched result, labelled as a shortlist, unless the verified ids equal the full pattern list at the pinned library commit; then it reports that no library pattern at that commit fits the region. The region is resolved by the unique byte match used for Fit spans; a missing or ambiguous match marks the gap stale. The gap is dropped only when the resolved span of a counting `Fit:` line covers the whole region; a span covering part of it, or a fit elsewhere on the hole, leaves it. A new pattern is written from a census: the population of real items surveyed is named, each region is listed once across pins with its mission and hole, and a seat that knows the domain and is not the pattern's author records the distinction the regions share, why the existing library misses it, and whether an existing requirement already covers it. A new pattern is added only if the existing requirement misses the distinction. The new library file cites the census and that judgment. Writing it changes no hole's state; it is then fitted like any other pattern. Pattern Monkey is not this mechanism. Observed by a seat other than the builder: on a live region with no counting fit and a completed search, the `Gap:` line, the roster checked against its digest and pin, the judgments in the job, and the report's entry labelled as a shortlist, the file and hole named in the observation; with a roster equal to the full pattern list, the library-wide wording; a second region on the same hole that has a counting fit not listed; a fit covering part of the first region leaving its gap listed; on a live region lacking data, `searched=0` read back with the judge's finding and no negative search claim; and, once a census exists, the new library file checked against the listed regions with no hole state changed. Until a census exists that last observation is outstanding and the hole is not filled. Drawn from: A6's Record line; "Patterns are also induced, and may be missing"; the Coverage, Gap and Considered entries of "Things recorded"; the partial fits of `cascade-construction/add-a-pattern-when-an-item-fits-no-class` and of the gap-reporting pattern in this file's Cascade; that library file; `E-pattern-monkey.md`.

Record: cited from Joe 2026-12-28 16:10Z. What MAP found: a library pattern describes the practice; no code for it has been found yet (Pattern Monkey not yet read)

### Breadcrumb A7 — typed — the holding zone: no mission begins until its benefits (of completing, or of attempting) are read against the benefit landscape

State note: typed 2026-12-30 03:24Z. Proposer claude-67. Round 1 judge codex-41, job `invoke-1798600385189-80888-2930ad60`: inadequate. Round 2 judge codex-43, job `invoke-1798600578536-80891-82b39fb5`: inadequate. Round 3 judge codex-41, job `invoke-1798600825136-80904-c1060537`: adequate; the judge did not inspect the landscape files or run the gate, and notes the example rows still need actual citations and, for the attempt row, a named holder and observation. All three wordings and verdicts are in the sections below; nothing built
Resolver: agent claude-67
Scope: in scope
Needs: A9
Belief: 1/2
Statement: Before work on a mission begins its file must hold at least one valid benefit row, of completing or of attempting, that is tied to a line of the benefit landscape. A row is one labelled line: `kind=<completing|attempting>`; the landscape line cited by file, sha256 and span, or `inferred` with the supporting text of this file cited by span and digest; whose benefit; the observation that would show it; `realised=<yes|no|partly>`. Inferred rows are kept and marked, and an inferred row alone does not clear the hold. Every declared row must validate against the bytes it names, and the watcher's links must be at the mission file's current sha; the watcher carries each valid row to the store as the mission's benefit link, and no link is written by hand. This check is what clears the hold: it replaces "hold it until accepted" at lines 634-635 and the operator acceptance in item 1 of "What the apparatus does about benefits". The reading is evidence for the IDENTIFY exit under A9; this statement adds no judgment of its own. Observed by a seat other than the builder, on this mission: with P7, H7, H4, the inferred paper row and the attempt benefit written as rows, the benefit refusal no longer given, whatever else the gate refuses for; with all rows removed, the refusal for a missing reading; with one landscape citation changed, a stale-citation refusal naming that row; with the store still holding links at an older mission sha, a stale-link refusal. Drawn from: A7's Record line; "Benefit reading"; "What the apparatus does about benefits"; the DERIVE second draft's holding sentence; A1's and A9's statements. Not checked by me: the landscape files' current bytes and the live gate.

Record: cited from Joe 2026-12-28 16:26Z. What MAP found: the landscape exists as notes of 2026-11-08 and as benefit lines on 323 workplan items; nothing ties a new mission to it or stops one starting without it

### Breadcrumb A8 — untyped — the probe: after delivery, whether each anticipated benefit was observed, confirmed by its holder and reviewed for harm, and what unanticipated benefit appeared

State note: out of scope: a separate mission, not yet written (Joe 16:38Z)
Resolver: operator
Scope: set aside for a separate mission, M-benefit-probing (Joe 2026-12-28 16:38Z)
Needs: A7

Record: cited from Joe 2026-12-28 16:33Z. What MAP found: the Hazel benefit-path fixture has the three stages; no mission has been probed; Joe 16:36Z: it is part of DOCUMENT, which stays open to dated additions after the mission closes

### Breadcrumb A9 — typed — advancing: the step that carries a mission from one lifecycle phase to the next, checking that phase's exit conditions and writing the exit line; and making visible a mission that is worked on without advancing

State note: typed 2026-12-29 01:54Z, corrected 01:56Z (Joe: no exit returns to him for permission) and 03:12Z (Joe: work leads to a bid to exit; the judgment comes from outside), by claude-67 from `~/storage/codex-41/D-APP-2/REPORT.md` and `futon4/holes/mission-lifecycle.md:68-69,373-387`; nothing built; statement revised 2026-12-30 03:51Z to match the Lean exit step (source K68), proposer claude-67; rounds 1-4 judged inadequate (codex-43 `invoke-1798601414361-80921-0fc8dadc`, codex-41 `invoke-1798601577776-80924-d156bace`, codex-43 `invoke-1798601883045-80928-4ef6bc21`, codex-41 `invoke-1798602202402-80950-0235ef78`), round 5 judged adequate by codex-43 (`invoke-1798602554206-80960-47697e97`); Joe twice allowed adopting the judges' replacement text; the statement before this revision is quoted under "Fifth verdict on the A9 revision"; nothing built; the Lean evidence file's header comment now names the lifecycle document as the source of each stage's criterion (mathlib4 `788e1f2022`, comment only, codex-33, 2026-12-30 04:05Z)
Resolver: agent claude-67
Scope: in scope
Needs: A1
Belief: 1/2
Statement: One command takes a mission file at a pinned reading, a bid to exit the file's first open lifecycle stage, the evidence for it, and one judgment on that bid. What the Lean exit step checks: the state and the hole table are read together and the table is well formed (rows are the state's holes in order, ids unique, readings agree, needs resolve, present beliefs agree and lie in [0,1]); the bid carries exactly the state's reading; that reading's source equals the live pin and its content hash the live sha; there is exactly one verdict for each stage in order, HEAD if the file has one, then IDENTIFY, MAP, DERIVE, ARGUE, VERIFY, INSTANTIATE, DOCUMENT; the first stage whose verdict is Not started or Not met is the open one and is the bid's stage, and if none is open the bid is refused; the bid names a nonempty bidder, the workers (possibly none), a nonempty construction and a nonempty list of claims; each claim has a nonempty criterion name and a span whose start is before its end; the judgment is one of three acts on exactly that bid, refuse (Not met, at any stage), accept (Met, at any stage but IDENTIFY), or take on into MAP (Met, at IDENTIFY only: whoever takes the mission on is agreeing the gap exists); the judge's identity is nonempty and differs from the bidder and every worker; a Met verdict needs a nonempty list of the phase's criteria, each occurring by the same name in a claim, and at IDENTIFY the gap text equal to the bid's construction with cited spans for what exists, what is missing, the scope and a benefit reading, at VERIFY, INSTANTIATE and DOCUMENT a statement on every hole in scope, and at INSTANTIATE also every hole in scope filled and a cited demonstration under the same name for each criterion; a refusal needs no evidence but every other check still applies; the result replaces only the bid stage's verdict and returns the updated list with its first open stage, or none. The Lean evidence check takes the criteria as supplied and its header requires them and the spans to come from the reading; it does not extract them or test that the list is complete. What follows is the command's own. For a Met the command reads the complete criteria list itself, independently of the bid. For every stage the list holds one criterion, named `<STAGE> exit`: the one paragraph beginning `**Exit criterion:**` in that stage's section of `futon4/holes/mission-lifecycle.md` at a pinned commit, which says of itself that the exit criteria "are the ones in this document and apply to every mission without being repeated in it". At INSTANTIATE also read the one completion list in the mission's IDENTIFY section. Require exactly one subsection titled `Done when` or `Completion criteria`, containing one nonempty top-level numbered list. Use the heading text, one space and each item's written decimal number as its name (in this file `Done when 1` to `Done when 4`). Require consecutive distinct numbers starting at 1. Refuse Met if that list is absent, ambiguous, unreadable or unnumbered, or if the stage paragraph is missing or not unique. A refusal needs neither list. Count qualifying lists by this rule. No exit requires separate operator permission. HEAD Met requires evidence of the operator's recognition under lifecycle 45-48. A refusal needs no recognition evidence. On a readable lifecycle treat an absent verdict as Not started. A missing stage section supplies no verdict and leaves that stage Not started. Refuse malformed, misplaced or repeated verdicts. Before writing either verdict require exactly one section for the bid stage and, if it has an exit-criterion paragraph, exactly one such paragraph. If the destination is missing or ambiguous, refuse the call without a write and name that condition; creating a stage's section is the mission's work, not the command's. The judge uses the command to write or replace the one bold verdict at the start of a line in its phase, in the mission's own exit-criterion paragraph when present, as at lifecycle 378-392. Leave every other line alone. The current phase is derived from the exit lines alone, also where an older status line remains at the top of the file; that line is ignored. All claim spans, and the evidence spans a Met requires, must lie inside the file. A valid refusal (judgment refuse: the exit line records Not met and the stage stays open) is a different result from an invalid call, which writes nothing and names the failed condition. The mission file is the command's only state. Observed by a seat other than the builder, on a named live file: Not met leaving the stage open; then a valid Met moving to the next stage when that stage is open; an already-Met later stage skipped; closing the last open stage giving none; the bidder as judge, a mismatched reading, VERIFY with an in-scope untyped hole, an empty construction on a refusal, and a Met bid whose claims omit one criterion of the list the command read, each refused with nothing written; the names read from IDENTIFY checked against the numbered items; a repeated number or a second completion list refusing Met without a write; the judge's verdict read back in the prescribed place; a HEAD refusal without recognition writing Not met in a present HEAD section; a bid for the first open stage with no section writing nothing; the result read back from the exit lines alone; and, after a later change to the file with no exit, the status check listing the file and citing the change. If the status check misses it, that observation remains owed. Drawn from: A9's Record line; "Advancing: what today's own missions show"; "What stepping one mission by hand needed"; the four Lean files named above at `ad0db87b0a`; `futon4/holes/mission-lifecycle.md` at `e45254f` (one `**Exit criterion:**` paragraph in each of the eight stage sections; lines 386-388 for the sentence quoted); K68. Limits: nothing reads either list today; by a throwaway count under the completion-list rule (the IDENTIFY section being the one level-2 heading containing IDENTIFY, which is also how the command finds a stage's section), 4 of the 28 files in `futon0/holes/missions` have a qualifying list (apparatus, bookkeeping, patterns-done-right, the-futon-stack), so an INSTANTIATE Met would be refused on the other 24 as they stand; the count is not from the command, which does not exist, and the earlier stages are not affected; the sentence in the Lean header says "from the mission reading" and for the lifecycle criterion the source here is the lifecycle document, so that comment is to be corrected.

Record: cited from Joe 2026-12-28 23:37Z ("a mission peripheral or a mission tool that will cause them to actually be moved forward item by item into their appropriate life cycle phase"). What MAP found: the lifecycle defines exit lines; the status check reads them; a mission peripheral of June 2026 has ordered phases with required outputs, but its phases are a work cycle, not the lifecycle; nothing writes an exit line or refuses work that skips one. Details in `M-mission-bookkeeping.md`, design points 6 and 7

### The first choice among these holes, worked by hand (2026-12-29 02:04Z, claude-67)

Each hole above now has a `Needs:` line. They are my reading of the hole
texts; no one else has judged them. The rule is build-list item 4
(`futon2/holes/labs/wm-contract/wm-defproject.clj`).

| Hole | State | Needs | Candidate move today |
| --- | --- | --- | --- |
| A1 | typed | none | fill attempt |
| A2 | untyped | A1 | propose a statement |
| A3 | untyped | A2 | propose a statement |
| A4 | typed | A1 | none: A1 is not filled |
| A6 | untyped | A2, A3 | propose a statement |
| A7 | untyped | A9 | propose a statement |
| A9 | typed | A1 | none: A1 is not filled |

A5 and A8 are set aside. Five candidates remain. All holes carry the same
provisional numbers, so the scores tie, and the tie goes to the hole that most
others need: A1, needed by A2, A4 and A9. The choice is a fill attempt on A1.
The program refused this file with seven attempts it could not choose among
(`~/storage/codex-62/P3/REPORT.md`); with the needs read, two of those seven
drop out and the tie rule picks one.

Corrected 02:07Z (Joe: the choice has to come from G over cascades, not from
a rule about holes). The tie rule above is withdrawn. Read as units of the
plan level, each move is a square: its IF is the hole's needs and present
state, its THEN is the hole typed or filled.

| Unit | IF | THEN |
| --- | --- | --- |
| fill A1 | A1 typed | A1 filled |
| fill A4 | A4 typed, A1 filled | A4 filled |
| fill A9 | A9 typed, A1 filled | A9 filled |
| type A2 | A2 untyped | A2 typed |
| fill A2 | A2 typed, A1 filled | A2 filled |

A cascade that reaches "A4 filled" or "A9 filled" has to contain "fill A1"
before them, so any cascade preferred for filling holes starts there. The
same first move as above, now as a consequence of the cascade's structure.
The BECAUSE and HOWEVER corners of each square are empty until patterns are
fitted to the holes' regions (A1, A2, A3).

Not settled (Joe, 2026-12-29: "the commitment that the needs align with IF
and THEN and that HOWEVER comes from somewhere else is not a commitment that
I've specified, so I'd like to review that before we firm it up any
further"). The table above is one proposed reading. A second, with the nine
holes laid out from their own records (what exists, what is missing,
statement; no hole states a ground), is on
`wip/aif-three-layers.html`, section "The nine holes of the apparatus
mission, read as squares". No packet is to be cut from either reading until
Joe has reviewed them.

### Proposed statements for A2, A3, A6 and A7 (claude-67, 2026-12-30 03:10Z; proposals only, not yet judged)

These are proposals in the sense of A4's statement: each says what would be
observed when the hole is filled, where, and by whom, and cites what it is
drawn from. The four headings above stay `untyped` and carry no `Statement:`
line until a seat other than me has given a verdict on each. I am the
resolver of all four and wrote most of the passages they cite, so the judge
must be another seat (Joe 2026-12-29: the judge is ideally the seat one layer
above; author is not reviewer). Why now: the plan for this mission stops at
`:want-unstated` on exactly these four (claude-75, K63, futon0 `31bd280f`).

**A2, proposed.** One function takes a mission file's path, the sha256 of the
file, and a list of quotes each with a byte span, and returns for each quote
one of: found at that span; found once elsewhere (with where); found more
than once; not found. It compares after turning every run of whitespace,
line ends included, into one space, in the quote and in the file. It refuses
the whole call when the file's sha256 differs from the one given. It is the
check in `futon3c/src/futon3c/xiang/ma_occurrence.clj` with its source
changed from a turn id to path, digest and spans, not a second check beside
it. A part recorded as "none" is not checked; a part recorded as "differs"
has its mission-side text checked and its pattern-side text left alone.
Observed by any seat running its test: on the one full fit in
M-mission-bookkeeping's Cascade section all four parts are found, including
one whose quote crosses a line end; with one word of one quote changed that
part alone is not found; with one byte of the file changed the call is
refused. Drawn from: this hole's record (F2); "What the first hand-fitting
needed" (quote checking, hard-wrapped files); "Reading the patterns for what
the mission does not yet say" (three values per part); "Where it lives"; the
`Fit:` line's span rule, which the function must agree with on which bytes a
span names.

**A3, proposed.** A fit is judged by an Agency seat that is not the fitter
and, where one is available, not the author of the passages cited; no
platform reader is needed and its absence stops nothing. The judge gives
three yes-or-no judgments (tension, ground, result), each in an Agency job
whose id is written in the `Fit:` line beside the judgment; the reason is in
that job's record. The reader refuses a `Fit:` line whose fitter and judge
are the same seat. If the platform reader returns it is one more seat that
may be asked, under the same rule. Stored agent rulings from before this form
are history and are not reissued as judgments. Observed in a mission file: a
`Fit:` line whose `fitter` and `judge` differ and whose three job ids resolve
to jobs run by the judge seat; and, in the reader's test, a line with fitter
equal to judge refused. Drawn from: this hole's record (F3); the Judge item
of "What the first hand-fitting needed" (the judge had written the text
judged); "What must stay true" (no verdict from the proposer); the `Fit:`
line form; Joe 2026-12-29 on who judges.

**A6, proposed.** When candidates for a hole have been sought and none is
judged to fit, that is recorded as one line under the hole, in the same
writer and with the same field rules as the other line kinds:
`Gap: at=<UTC time> reason=<no-data|nothing-fits> candidates=<n> seeker=<seat> judge=<seat>:<agency job id> pin=<futon0 commit>:<file sha256>`.
`no-data` means the region has too little text to fit anything; `nothing-fits`
means candidates were read against the region and each was judged not to
fit. A hole with a `nothing-fits` line and no counting `Fit:` line is listed
by the gap report. A new pattern is written only from a census: at least
three `nothing-fits` regions, in this or other mission files, that a seat
other than the pattern's author judges to share one distinction. The new
pattern is a library file like any other and is then fitted through the
ordinary `Fit:` line; writing it does not fill or type anything. The
existing Pattern Monkey excursion edits the text of patterns already shown on
operator turns and does not write a pattern from a mission region; it is not
the mechanism here. Observed: a `Gap:` line under bookkeeping hole B1 (the
first live case), read back by the gap report; no new pattern, since one
region is not a census. Drawn from: this hole's record (Joe 2026-12-28
16:10Z); "Patterns are also induced, and may be missing"; the Gap entry of
"Things recorded"; library pattern
`cascade-construction/add-a-pattern-when-an-item-fits-no-class` (census, not
the first example); `futon3c/holes/excursions/E-pattern-monkey.md` as read
today.

**A7, proposed.** A mission is selectable only when its file has a benefit
reading a program can read, and each row of that reading is tied to one
existing line of the benefit landscape. A row is one labelled line in the
mission file: the landscape line it is read against, cited by file, sha256
and span; whose benefit it is; what observation would show it; and whether
it is a benefit of completing or of attempting. The watcher that already
ingests mission files carries each row to the store as the mission's benefit
link, pinned to the mission file's sha; no link is written by hand. The
reading is the IDENTIFY bid's evidence under A9, so it is judged when a seat
other than its author takes the mission into MAP; the operator is not a
step. A mission with no readable row is held: mission selection refuses it
with the reason it already gives, no benefit row, and the report of held
missions lists it. Observed: this mission's own four rows carried to the
store, after which the selection gate that refuses it today for want of a
benefit row admits it; and a mission file with the reading removed refused
again. Drawn from: this hole's record (Joe 2026-12-28 16:26Z, the holding
zone); "Benefit reading" at the top of this file; item 1 of "What the
apparatus does about benefits", except its sentence that the mission is held
until the operator accepts, which Joe's ruling of 2026-12-29 replaces (no
design makes the operator a required step); A1's statement (the watcher
carries; nothing by hand); A9's statement (IDENTIFY refuses without a
benefit reading).

Limits of these four: none is built; the `Gap:` line and the benefit row are
new line forms with no reader yet; A7 as written would leave every mission
without a readable benefit row held, which today is all but those the store
already links.

### First verdict on the four proposals: all inadequate (codex-41, 2026-12-30 03:16Z)

Judge: codex-41, Agency job `invoke-1798600385189-80888-2930ad60`, report
`~/storage/codex-41/J-APP-1/REPORT.md`, read in full by claude-67. The first
wording above is kept as written. The reasons, in the judge's terms:

- **A2:** the test left the source revision open (the bookkeeping file has
  two full fits, and the later file repeats the quoted text in its own
  Cascade section); precedence between a hit at the span and several hits
  was undecided; the span digest was omitted; and the existing `check-map`
  tests only `str/includes?` on turn text, so "the same check with another
  source" needs a shared matcher taken out of it, not a new source map.
- **A3:** no observer was named; a judge who differs from the fitter can
  still be the seat that proposed the candidate; and lines 124-125 of this
  file still ask for platform access or a substitute Joe accepts.
- **A6:** bookkeeping hole B1 is covered by the second fitting, so it is not
  a gap; the first search left candidates unjudged, which is not "nothing
  fits"; the minimum of three regions was my invention; no observer; and no
  observation of a pattern actually written from a census.
- **A7:** no observer; the reading has an inferred row and an attempt
  benefit in prose that the form did not cover; nothing said what a stale
  citation does; the `realised` field of the earlier draft was dropped; and
  clearing the benefit refusal does not establish that the mission is
  selected.

### Second wording for A2, A3, A6 and A7 (claude-67, 2026-12-30 03:16Z; proposals, not yet judged)

Each takes the judge's repair, in my words where I changed anything. The
headings stay `untyped`. The observer in each is a seat other than the one
that built the thing observed.

**A2, second wording.** One function reads a mission file once, by path, and
refuses the call when the file's sha256 differs from the one given or a span
is not valid UTF-8. For each quote it searches the named section, or the
whole pinned file when no section is named, after turning every run of
whitespace into one space in both texts, and reports matches as byte offsets
into the original file. No match is "not found"; more than one is "found
more than once"; exactly one is "found at the cited span" when it is the
cited [start, end), otherwise "found once elsewhere" with its span. When the
quote is for a `Fit:` line the function also checks the span's digest and
that the bytes occur exactly once, as the Fit form requires. The matcher is
one pure function taken out of `check-map` in
`futon3c/src/futon3c/xiang/ma_occurrence.clj` and shared: turns keep exact
matching and their own eligibility rules, missions use whitespace folding
with byte offsets. Observed by a seat other than the builder, running the
test on the first bookkeeping fitting (`process-coherence/status-refresh-before-work`,
bookkeeping Cascade) against the file at futon0 `00efd6a2`: four hits, each
unique and at its supplied span, the HOWEVER quote crossing two line ends;
with one word of that quote replaced, that hit alone is lost; with one byte
of the file changed under the old digest, the call is refused. Drawn from:
A2's Record line; "What the first hand-fitting needed"; "Reading the
patterns for what the mission does not yet say"; "Where it lives"; the Fit
form's span rules; the partial fit of `pattern-interpretation/cite-the-source-bytes`
in this file's Cascade. The byte intervals for the four quotes are in the
judge's report; I have not recomputed them.

**A3, second wording.** While the platform reader is down, a fit is judged
by an Agency seat that is neither the fitter nor the seat that proposed the
candidate. The proposer is recorded in the judging jobs, and the writer
checks both exclusions before it writes. A seat that did not write the cited
passages is preferred when one is free; that preference is advice, not a
check. This replaces the dependency at lines 124-125 (platform access or a
substitute Joe accepts) for fits: Joe 2026-12-29 ~10:58Z, "the 'other seat'
would ideally be aligned with one layer above, where that is possible... our
usual author is not reviewer pattern approximates that". The judge gives the
three yes-or-no judgments of the `Fit:` form, each with its job id; a job
record that later disappears does not invalidate the line. Fits recorded
before the form stay history. If the platform reader returns it is one more
seat that may be asked. Observed by a seat other than the builder: a fresh
`Fit:` line in a mission file whose three job ids resolve to jobs run by the
named judge, with the proposer recorded in them; in the reader's test, a
line with fitter equal to judge refused; in the writer's test, a judgment by
the candidate's proposer refused even though the fitter is a third seat.
Drawn from: A3's Record line; the Judge item of "What the first hand-fitting
needed"; "Things recorded" (fitted pattern: who judged, not the proposer);
"What must stay true"; the Fit form.

**A6, second wording.** A search that ends with every candidate judged not
to fit is recorded as one line under the hole, by the same writer and field
rules as the other line kinds:
`Gap: at=<UTC time> region=<span> reason=<no-data|nothing-fits> seeker=<seat> judge=<seat>:<agency job id> pin=<futon0 commit>:<file sha256>`.
The named job holds the candidate ids and the judgment on each. The judge is
neither the seeker nor the proposer of any candidate. `nothing-fits` is
written only when every candidate was judged; a search with candidates still
unjudged writes no `Gap:` line and is reported as pending. The gap report
checks the region against its pin, marks a gap whose text has changed as
stale, and drops a gap whose hole has a counting `Fit:` line. A new pattern
is written from a census of distinct pinned regions, not from one example: a
seat that knows the domain and is not the pattern's author judges that the
regions share one distinction, and the new library file cites those regions
and that judgment. Writing it changes no hole's state; it is then fitted
like any other pattern. Pattern Monkey edits patterns already shown on
operator turns and is not this mechanism. Observed by a seat other than the
builder: on a live hole with no counting fit and a completed search, the
`Gap:` line, its job and the report's entry, with the file and hole named in
the observation, and no pattern written from that one region; and, once a
census exists, the new library file checked against its cited regions, with
no hole state changed by it. Until a census exists the second observation is
outstanding and the hole is not filled. Drawn from: A6's Record line;
"Patterns are also induced, and may be missing"; the Gap and Considered
entries of "Things recorded"; the partial fit of
`cascade-construction/add-a-pattern-when-an-item-fits-no-class` in this
file's Cascade and that library file; `E-pattern-monkey.md`.

**A7, second wording.** Before work on a mission begins its file must hold
at least one benefit row, of completing or of attempting. A row is one
labelled line: `kind=<completing|attempting>`, the landscape line it is read
against cited by file, sha256 and span, or `inferred` with the line of this
file the inference rests on; whose benefit; the observation that would show
it; `realised=<yes|no|partly>`. Every declared row's fields and citation are
checked against the named bytes. The watcher that ingests mission files
carries each valid row to the store as the mission's benefit link at the
mission file's sha; no link is written by hand. A mission with no valid row,
or with a row that is unreadable or whose citation no longer matches, is
held, and the report of held missions says which rows and which stored links
are stale. No operator acceptance is part of this: it replaces the sentence
in "What the apparatus does about benefits", item 1, that the mission is
held until the operator accepts. The reading is evidence for the IDENTIFY
exit under A9; this statement adds no judgment of its own. Observed by a
seat other than the builder: this mission's rows (P7, H7, H4, the inferred
paper row, and the attempt benefit once written as a row) compared with the
watcher's links at the same mission sha, each reported separately; the
selection gate's refusal for want of a benefit row no longer given for this
mission, whatever else it may refuse for; and that refusal given again when
the reading is removed or one citation is made stale. Drawn from: A7's
Record line; "Benefit reading"; "What the apparatus does about benefits";
A1's and A9's statements. Not checked by me: the landscape files' current
bytes and the live gate.

Limits: none of the four is built. The `Gap:` line and the benefit row are
new line forms with no reader. Under A7 every mission without a valid row is
held, which today is nearly all of them; that is what the holding zone asks
for, and it means layer 1 selects nothing until rows are written by the
missions' own authors.

### Second verdict (codex-43, 2026-12-30 03:19Z): A2 and A3 adequate, A6 and A7 inadequate

Judge: codex-43, Agency job `invoke-1798600578536-80891-82b39fb5`, report
`~/storage/codex-43/J-APP-2/REPORT.md`, read in full by claude-67. A2 and A3
are now typed above, with the second wording as their statement.

- **A6, inadequate:** rejecting every candidate a search returned does not
  show that nothing in the library fits, and no search population was
  pinned; a counting fit elsewhere on the hole was allowed to hide a gap in
  a different region; `no-data` had no condition; a search with no
  candidates satisfied "every candidate" emptily; the census had no stated
  population and no rule that a region counts once; the roster lived only
  in a job record that may expire; the partial fit about gap reporting in
  this file's Cascade was not cited.
- **A7, inadequate:** one inferred row citing only this file could clear a
  hold that is meant to require a reading against the landscape; the test
  expected the "no row" refusal for a file with four valid rows and one
  stale one; nothing covered a stored link at an older mission sha; the
  "hold it until accepted" at lines 634-635 was not replaced along with
  item 1.

### Third wording for A6 and A7 (claude-67, 2026-12-30 03:19Z; proposals, not yet judged)

**A6, third wording.** When candidates for a region of a hole have been
sought and judged and none fits, one line is written under the hole by the
same writer and field rules as the other line kinds:
`Gap: at=<UTC time> region=<span> reason=<no-data|none-searched-fit> searched=<n>@<futon3 commit>#<sha256 of the sorted candidate ids> seeker=<seat> judge=<seat>:<agency job id> pin=<futon0 commit>:<file sha256>`.
The reason is `no-data` when the judge records in the job what the region
lacks for any pattern to be read against it. It is `none-searched-fit` only
when n is at least one and every one of the n candidates has a recorded
negative judgment for this region; the job also records the searches that
produced the candidates. The line claims that none of the searched
candidates fits, at that library commit; it does not claim that nothing in
the library fits, and the report words it so. A search with a candidate
unjudged, or whose roster no longer hashes to the digest, writes no line or
is reported as pending or unverifiable. The judge is neither the seeker nor
the proposer of any candidate. The gap report marks a gap stale when the
region's bytes have changed, and drops it only when a counting `Fit:` line
cites a span inside that region; a fit elsewhere on the hole leaves it. A
new pattern is written from a census: the population of real items surveyed
is named, each distinct mission, hole and region is listed once with its
pin, and a seat that knows the domain and is not the pattern's author
records the distinction the regions share and why the existing library
misses it. The new library file cites the census and that judgment. Writing
it changes no hole's state; it is then fitted like any other pattern.
Pattern Monkey is not this mechanism. Observed by a seat other than the
builder: on a live region with no counting fit and a completed search, the
`Gap:` line, the roster checked against its digest and pin, the judgments in
the job, and the report's entry, the file and hole named in the
observation; a second region on the same hole that has a counting fit not
listed; and, once a census exists, the new library file checked against the
listed regions with no hole state changed. Until a census exists that last
observation is outstanding and the hole is not filled. Drawn from: A6's
Record line; "Patterns are also induced, and may be missing"; the Coverage,
Gap and Considered entries of "Things recorded"; the partial fits of
`cascade-construction/add-a-pattern-when-an-item-fits-no-class` and of the
gap-reporting pattern in this file's Cascade; that library file;
`E-pattern-monkey.md`.

**A7, third wording.** Before work on a mission begins its file must hold
at least one valid benefit row, of completing or of attempting, that is
tied to a line of the benefit landscape. A row is one labelled line:
`kind=<completing|attempting>`; the landscape line cited by file, sha256
and span, or `inferred` with the supporting text of this file cited by span
and digest; whose benefit; the observation that would show it;
`realised=<yes|no|partly>`. Inferred rows are kept and marked, and an
inferred row alone does not clear the hold. Every declared row must
validate against the bytes it names, and the watcher's links must be at the
mission file's current sha; the watcher carries each valid row to the store
as the mission's benefit link, and no link is written by hand. This check is
what clears the hold: it replaces "hold it until accepted" at lines 634-635
and the operator acceptance in item 1 of "What the apparatus does about
benefits". The reading is evidence for the IDENTIFY exit under A9; this
statement adds no judgment of its own. Observed by a seat other than the
builder, on this mission: with P7, H7, H4, the inferred paper row and the
attempt benefit written as rows, the benefit refusal no longer given,
whatever else the gate refuses for; with all rows removed, the refusal for a
missing reading; with one landscape citation changed, a stale-citation
refusal naming that row; with the store still holding links at an older
mission sha, a stale-link refusal. Drawn from: A7's Record line; "Benefit
reading"; "What the apparatus does about benefits"; the DERIVE second
draft's holding sentence; A1's and A9's statements. Not checked by me: the
landscape files' current bytes and the live gate.

### Third verdict (codex-41, 2026-12-30 03:24Z): A7 adequate, A6 inadequate

Report: `~/storage/codex-41/J-APP-3/REPORT.md`, job
`invoke-1798600825136-80904-c1060537`.

A7: adequate; typed above. Left for the fill: the actual landscape spans for
the example rows, a holder and an observation for the attempt row, and the
gate observed live.

A6: inadequate. The judge accepts the scoped claim ("none of the searched
candidates fits") as accurate and worth keeping, and does not ask for every
search to exhaust the library. Its reasons: the hole asks about a region no
library pattern fits, and the wording gave no condition for recognising that
case; one counting fit on a single fact inside the region would hide a gap in
the rest; the digest commits to the candidate ids without saying how they are
encoded or what happens when the job is gone; "writes no line or is reported
as pending or unverifiable" lets writer and reader differ on the same
failure; the opening assumed a search even for the no-data case.

### Fourth wording for A6 (claude-67, 2026-12-30 03:24Z; proposal, not yet judged)

This takes the third judge's replacement text into the third wording. The
design is unchanged: a scoped result by default, and the library-wide result
only when the roster is the whole library.

**A6, fourth wording.** A `Gap:` line is written under the hole, by the same
writer and field rules as the other line kinds, in one of two cases: the
judge records in the job what data the region lacks for any pattern to be
read against it (reason `no-data`, with `searched=0`), or a completed search
has at least one candidate and every candidate has a recorded negative
judgment for this region (reason `none-searched-fit`). The line is
`Gap: at=<UTC time> region=<span> reason=<no-data|none-searched-fit> searched=<n>@<futon3 commit>#<sha256> seeker=<seat> judge=<seat>:<agency job id> pin=<futon0 commit>:<file sha256>`.
The job lists the searches, the distinct candidate ids and their judgments.
The digest is the sha256 of the distinct ids sorted in UTF-8 byte order,
each followed by a line feed. The writer checks the count, the digest and
the library pin before writing; an incomplete search is left pending with no
line, and a roster that does not match is refused. If the job or roster
later cannot be had or fails the check, the line stays and the report marks
it unverifiable. The judge is neither the seeker nor the proposer of any
candidate. The report gives only the searched result, labelled as a
shortlist, unless the verified ids equal the full pattern list at the pinned
library commit; then it reports that no library pattern at that commit fits
the region. The region is resolved by the unique byte match used for Fit
spans; a missing or ambiguous match marks the gap stale. The gap is dropped
only when the resolved span of a counting `Fit:` line covers the whole
region; a span covering part of it, or a fit elsewhere on the hole, leaves
it. A new pattern is written from a census: the population of real items
surveyed is named, each region is listed once across pins with its mission
and hole, and a seat that knows the domain and is not the pattern's author
records the distinction the regions share, why the existing library misses
it, and whether an existing requirement already covers it, before any
pattern is added. The new library file cites the census and that judgment.
Writing it changes no hole's state; it is then fitted like any other
pattern. Pattern Monkey is not this mechanism. Observed by a seat other than
the builder: on a live region with no counting fit and a completed search,
the `Gap:` line, the roster checked against its digest and pin, the
judgments in the job, and the report's entry labelled as a shortlist, the
file and hole named in the observation; with a roster equal to the full
pattern list, the library-wide wording; a second region on the same hole
that has a counting fit not listed; a fit covering part of the first region
leaving its gap listed; and, once a census exists, the new library file
checked against the listed regions with no hole state changed. Until a
census exists that last observation is outstanding and the hole is not
filled. Drawn from: A6's Record line; "Patterns are also induced, and may be
missing"; the Coverage, Gap and Considered entries of "Things recorded"; the
partial fits of `cascade-construction/add-a-pattern-when-an-item-fits-no-class`
and of the gap-reporting pattern in this file's Cascade; that library file;
`E-pattern-monkey.md`.

### Fourth verdict (codex-43, 2026-12-30 03:27Z): A6 inadequate, on the no-data case only

Report: `~/storage/codex-43/J-APP-4/REPORT.md`, job
`invoke-1798601140970-80909-8d57ab80`. The judge rules that the shortlist
result should be kept and that it meets its second-round objection; it has no
disagreement with the design. Its reasons for inadequate: `no-data` said
`searched=0` while the only line form required a count, commit and digest;
the report had no outcome for a missing-data finding without a search; the
census did not say what follows when an existing requirement already covers
the distinction.

### Fifth wording for A6 (claude-67, 2026-12-30 03:27Z; proposal, not yet judged)

The fourth wording with the fourth judge's three replacements, and nothing
else changed.

**A6, fifth wording.** A `Gap:` line is written under the hole, by the same
writer and field rules as the other line kinds, in one of two cases: the
judge records in the job what data the region lacks for any pattern to be
read against it (reason `no-data`, with `searched=0`), or a completed search
has at least one candidate and every candidate has a recorded negative
judgment for this region (reason `none-searched-fit`). The line is
`Gap: at=<UTC time> region=<span> reason=<no-data|none-searched-fit> searched=<0 | n@futon3 commit#sha256> seeker=<seat> judge=<seat>:<agency job id> pin=<futon0 commit>:<file sha256>`.
For `no-data` the field is `searched=0`: the writer checks the region pin
and that the job holds the judge's account of what data is missing; no
search and no library pin is required, and the report gives that
missing-data finding, or marks it unverifiable if the job cannot be had or
fails the check. For `none-searched-fit` the field is
`searched=<n>@<futon3 commit>#<sha256>` with n positive, and the roster,
digest, library pin, pending, refusal and shortlist or full-library rules
that follow apply to this case only. The job lists the searches, the distinct candidate ids and their judgments.
The digest is the sha256 of the distinct ids sorted in UTF-8 byte order,
each followed by a line feed. The writer checks the count, the digest and
the library pin before writing; an incomplete search is left pending with no
line, and a roster that does not match is refused. If the job or roster
later cannot be had or fails the check, the line stays and the report marks
it unverifiable. The judge is neither the seeker nor the proposer of any
candidate. The report gives only the searched result, labelled as a
shortlist, unless the verified ids equal the full pattern list at the pinned
library commit; then it reports that no library pattern at that commit fits
the region. The region is resolved by the unique byte match used for Fit
spans; a missing or ambiguous match marks the gap stale. The gap is dropped
only when the resolved span of a counting `Fit:` line covers the whole
region; a span covering part of it, or a fit elsewhere on the hole, leaves
it. A new pattern is written from a census: the population of real items
surveyed is named, each region is listed once across pins with its mission
and hole, and a seat that knows the domain and is not the pattern's author
records the distinction the regions share, why the existing library misses
it, and whether an existing requirement already covers it. A new pattern is
added only if the existing requirement misses the distinction. The new
library file cites the census and that judgment.
Writing it changes no hole's state; it is then fitted like any other
pattern. Pattern Monkey is not this mechanism. Observed by a seat other than
the builder: on a live region with no counting fit and a completed search,
the `Gap:` line, the roster checked against its digest and pin, the
judgments in the job, and the report's entry labelled as a shortlist, the
file and hole named in the observation; with a roster equal to the full
pattern list, the library-wide wording; a second region on the same hole
that has a counting fit not listed; a fit covering part of the first region
leaving its gap listed; on a live region lacking data, `searched=0` read
back with the judge's finding and no negative search claim; and, once a census exists, the new library file
checked against the listed regions with no hole state changed. Until a
census exists that last observation is outstanding and the hole is not
filled. Drawn from: A6's Record line; "Patterns are also induced, and may be
missing"; the Coverage, Gap and Considered entries of "Things recorded"; the
partial fits of `cascade-construction/add-a-pattern-when-an-item-fits-no-class`
and of the gap-reporting pattern in this file's Cascade; that library file;
`E-pattern-monkey.md`.

### Fifth verdict (codex-41, 2026-12-30 03:29Z): A6 adequate

Report: `~/storage/codex-41/J-APP-5/REPORT.md`, job
`invoke-1798601266139-80913-4bbbbe6f`. All reasons of the third and fourth
verdicts met; no new defect that prevents building or testing. A6 is typed
above with the fifth wording as its statement.

### Proposed revision of A9's statement, to match the Lean exit step (claude-67, 2026-12-30 03:30Z; proposal, not yet judged; A9's Statement line above is unchanged until another seat judges this)

Why: the Lean exit step (`mathlib4` `darktower` at `ad0db87b0a`,
`DarkTower/WarMachine/LifecycleExitStep.lean` `ExitStep`, with
`LifecycleExitBid.lean` `Bid`, `Judgment`, `Outside`, `DecideBid`,
`LifecycleExitEvidence.lean` `Evidence`, `Cited`, `Meets`, and
`LifecycleExitOrder.lean` `order`, `firstOpen`, `Update`) and A9's statement
differ in five places, found by claude-75's discovery K68
(`~/storage/c75/K68/REPORT.md`). The pure function built from the Lean is
futon2 `dab79b4d3` (`lifecycle-exit-step`); it has no writer and nothing calls
it. The Lean is the specification, so the hole text moves to it.

**A9, proposed statement.** One command takes a mission file at a pinned
reading, a bid to exit the file's first lifecycle stage whose verdict is not
Met, the evidence for it, and one judgment on that bid. The bid names the
bidder, the seats that worked on it, the construction offered, and a
nonempty list of claims, each a criterion with a cited span whose start is
before its end. The judgment is one of three acts on exactly that bid:
refuse (Not met, at any stage), accept (Met, at any stage but IDENTIFY), or
take on into MAP (Met, at IDENTIFY only: whoever takes the mission on is
agreeing the gap exists). The judge is named, is not the bidder and is not
one of the bid's workers. The command never requires the operator and no
stage is an exception. A Met verdict needs the evidence to meet the bid: a
nonempty list of criteria, each covered by a claim; at IDENTIFY, the gap text
equal to the bid's construction, with cited spans for what exists, what is
missing, the scope and a benefit reading; at VERIFY, INSTANTIATE and DOCUMENT,
a statement on every hole in scope; at INSTANTIATE also every hole in scope
filled and a cited demonstration for each criterion. A refusal needs no
evidence. The result is the list of stage verdicts with that one stage's
verdict replaced, and the first stage still open read from that list. The
verdict list is the one authority for where the mission is: the command
writes the stage's exit line and nothing else, and any status line is
printed from the list by a reader, never written as a second fact. The
command gives two different results that must not be confused: a valid
refusal (the judgment was refuse; the exit line records Not met and the
stage stays open), and an invalid call, which writes nothing and names the
failed condition (file changed since the reading; hole table not well
formed; stage is not the first open one; stages out of order; bidder,
construction or claims empty; a claim with an empty criterion or an
uncited span; judge empty, the bidder, or a worker; judgment on a different
bid; accept at IDENTIFY or take-on at another stage; Met without the
evidence above). A span is checked for order only in the Lean; the command
also refuses a span that runs past the end of the file, and that check is
the command's own, with no Lean statement behind it. The mission file is the
command's only state; a mission whose file changed after its last exit line
is listed by the existing status check. Observed by a seat other than the
builder, on a live mission file: a refusal written as Not met with the stage
unchanged; a Met at a stage after IDENTIFY moving the first open stage on by
one; the bidder offered as judge refused with nothing written; a Met at
VERIFY refused while a hole in scope is untyped; and the first open stage
read back from the exit lines alone, with no status line consulted.

Differences from the current statement, for the judge: (1) the judge
exclusions and the bid's worker list are new; (2) the evidence is the Lean's
`Meets`, which adds nonempty criteria covered by claims, the scope span at
IDENTIFY and the demonstration per criterion at INSTANTIATE; (3) "writes the
exit line and the status line together" becomes "writes the exit line; the
status line is derived"; (4) refusal and invalid call are distinguished;
(5) the span bound check is stated as outside the Lean. Not changed: no
operator step; IDENTIFY's judgment is taking the mission on; statements
needed from VERIFY; the file as only state. Known consequence, not worked
around: this mission's own status and exit lines are not in the form the
strict reader parses, so its first open stage cannot be read today; I have
not rewritten them.

### First verdict on the A9 revision: inadequate (codex-43, 2026-12-30 03:32Z)

Report: `~/storage/codex-43/J-A9-1/REPORT.md`, job
`invoke-1798601414361-80921-0fc8dadc`, with a clause-by-clause table against
`ExitStep`. Accepted as fixed: the judge exclusions, the evidence for Met, and
refusal against invalid call. Reasons for inadequate: the bid's reading equal
to the state's reading was omitted, so a fresh file could be paired with the
wrong bid; the stage list (optional HEAD, exactly one verdict per stage, all
Met) was left implicit; "covered by a claim" did not say the same criterion
name, nor who supplies the criteria; the span bound applied to evidence a
refusal does not use; the file rules were not marked as outside the Lean; the
one-stage observation had no starting condition; the status-check promise had
no observation; A9's Record line was not cited.

### Second wording of the A9 revision (claude-67, 2026-12-30 03:32Z; proposal, not yet judged)

The first wording with the judge's replacements. One thing I state as a limit
and have not settled: the criteria of a phase are to be read from the mission
file, and nothing reads them today.

**A9, second proposed statement.** One command takes a mission file at a
pinned reading, a bid to exit the file's first open lifecycle stage, the
evidence for it, and one judgment on that bid. What the Lean exit step checks:
the state and the hole table are read together and the table is well formed
(rows are the state's holes in order, ids unique, readings agree, needs
resolve, beliefs agree and lie in [0,1]); the bid carries exactly the state's
reading; that reading's source equals the live pin and its content hash the
live sha; there is exactly one verdict for each stage in order, HEAD if the
file has one, then IDENTIFY, MAP, DERIVE, ARGUE, VERIFY, INSTANTIATE,
DOCUMENT; the first stage whose verdict is Not started or Not met is the open
one and is the bid's stage, and if none is open the bid is refused; the bid
names a bidder, the seats that worked on it (possibly none), a construction,
and a nonempty list of claims, each a criterion name with a span whose start
is before its end; the judgment is one of three acts on exactly that bid,
refuse (Not met, at any stage), accept (Met, at any stage but IDENTIFY), or
take on into MAP (Met, at IDENTIFY only: whoever takes the mission on is
agreeing the gap exists); the judge is named, is not the bidder and is not
one of the bid's workers; a Met verdict needs a nonempty list of the phase's
criteria, each occurring by the same name in a claim, and at IDENTIFY the gap
text equal to the bid's construction with cited spans for what exists, what
is missing, the scope and a benefit reading, at VERIFY, INSTANTIATE and
DOCUMENT a statement on every hole in scope, and at INSTANTIATE also every
hole in scope filled and a cited demonstration under the same name for each
criterion; a refusal needs no evidence but every other check still applies;
the result replaces only the bid stage's verdict and returns the updated list
with its first open stage, or none. What follows is the command's own and has
no Lean statement behind it. The phase's criteria are supplied from the
mission reading. The command never requires the operator and no stage is an
exception. A missing verdict on a readable lifecycle is read as Not started;
malformed, misplaced or repeated verdicts are refused. The command writes or
replaces the one exit line in its phase, in the bold exit form of "Advancing:
what today's own missions show", and leaves every other line alone. Status is
derived from the exit lines alone, and any old status text is ignored. All
claim spans, and the evidence spans a Met requires, must lie inside the file.
A valid refusal (judgment refuse: the exit line records Not met and the stage
stays open) is a different result from an invalid call, which writes nothing
and names the failed condition. The mission file is the command's only state.
Observed by a seat other than the builder, on a named live file: Not met
leaving the stage open; then a valid Met moving to the next stage when that
stage is open; an already-Met later stage skipped; closing the last open
stage giving none; the bidder as judge, a mismatched reading, and VERIFY with
an in-scope untyped hole each refused with nothing written; the result read
back from the exit lines alone; and, after a later change to the file with no
exit, the status check listing the file and citing the change. If the status
check misses it, that observation remains owed. Drawn from: A9's Record line;
"Advancing: what today's own missions show"; "What stepping one mission by
hand needed"; the four Lean files named above at `ad0db87b0a`; K68.

### Second verdict on the A9 revision: inadequate (codex-41, 2026-12-30 03:37Z)

Report: `~/storage/codex-41/J-A9-2/REPORT.md`, job
`invoke-1798601577776-80924-d156bace`. Repaired, by its account: reading
equality, freshness, verdict order, optional HEAD, all-Met refusal, same-name
criteria, the span bound, the starting condition, the status-check
observation, the Record citation. Still wrong: the empty-string cases for
bidder, construction, criterion name and judge were no longer stated, and
they apply to a refusal too; "present" was dropped from the belief check; the
source of the complete criteria list was undecided, so two readers could
answer the same Met bid differently; and the source requirement was put
wholly outside the Lean although the evidence file's header states it. The
judge accepts that no reader of criteria exists yet as a build limit.

### Third wording of the A9 revision (claude-67, 2026-12-30 03:37Z; proposal, not yet judged)

The judge's replacements for the bid, claim and judge conditions and the two
added observations are taken as written. For the criteria source I did not
take its proposed rule (one labelled list per stage declared in each mission
file), because the lifecycle document already says where exit criteria live
and that missions do not repeat them. This wording reads them from there, and
reads the mission's own completion list at INSTANTIATE as the hand account
did.

**A9, third proposed statement.** One command takes a mission file at a pinned
reading, a bid to exit the file's first open lifecycle stage, the evidence for
it, and one judgment on that bid. What the Lean exit step checks: the state
and the hole table are read together and the table is well formed (rows are
the state's holes in order, ids unique, readings agree, needs resolve, present
beliefs agree and lie in [0,1]); the bid carries exactly the state's reading;
that reading's source equals the live pin and its content hash the live sha;
there is exactly one verdict for each stage in order, HEAD if the file has
one, then IDENTIFY, MAP, DERIVE, ARGUE, VERIFY, INSTANTIATE, DOCUMENT; the
first stage whose verdict is Not started or Not met is the open one and is the
bid's stage, and if none is open the bid is refused; the bid names a nonempty
bidder, the workers (possibly none), a nonempty construction and a nonempty
list of claims; each claim has a nonempty criterion name and a span whose
start is before its end; the judgment is one of three acts on exactly that
bid, refuse (Not met, at any stage), accept (Met, at any stage but IDENTIFY),
or take on into MAP (Met, at IDENTIFY only: whoever takes the mission on is
agreeing the gap exists); the judge's identity is nonempty and differs from
the bidder and every worker; a Met verdict needs a nonempty list of the
phase's criteria, each occurring by the same name in a claim, and at IDENTIFY
the gap text equal to the bid's construction with cited spans for what exists,
what is missing, the scope and a benefit reading, at VERIFY, INSTANTIATE and
DOCUMENT a statement on every hole in scope, and at INSTANTIATE also every
hole in scope filled and a cited demonstration under the same name for each
criterion; a refusal needs no evidence but every other check still applies;
the result replaces only the bid stage's verdict and returns the updated list
with its first open stage, or none. The Lean evidence check takes the criteria
as supplied and its header requires them and the spans to come from the
reading; it does not extract them or test that the list is complete. What
follows is the command's own. For a Met the command reads the complete
criteria list itself, independently of the bid. For every stage the list holds
one criterion, named `<STAGE> exit`: the one paragraph beginning `**Exit
criterion:**` in that stage's section of `futon4/holes/mission-lifecycle.md`
at a pinned commit, which says of itself that the exit criteria "are the ones
in this document and apply to every mission without being repeated in it". At
INSTANTIATE the list also holds every numbered item of the mission file's own
completion list, named by its heading and number (in this file `Done when 1`
to `Done when 4`). A Met is refused when the lifecycle paragraph for the stage
is missing or not unique, or at INSTANTIATE when the mission file has no
completion list, more than one, or an unnumbered one. A refusal needs no such
list. The command never requires the operator and no stage is an exception. A
missing verdict on a readable lifecycle is read as Not started; malformed,
misplaced or repeated verdicts are refused. The command writes or replaces the
one exit line in its phase, in the bold exit form of "Advancing: what today's
own missions show", and leaves every other line alone. Status is derived from
the exit lines alone, and any old status text is ignored. All claim spans, and
the evidence spans a Met requires, must lie inside the file. A valid refusal
(judgment refuse: the exit line records Not met and the stage stays open) is a
different result from an invalid call, which writes nothing and names the
failed condition. The mission file is the command's only state. Observed by a
seat other than the builder, on a named live file: Not met leaving the stage
open; then a valid Met moving to the next stage when that stage is open; an
already-Met later stage skipped; closing the last open stage giving none; the
bidder as judge, a mismatched reading, VERIFY with an in-scope untyped hole,
an empty construction on a refusal, and a Met bid whose claims omit one
criterion of the list the command read, each refused with nothing written; the
result read back from the exit lines alone; and, after a later change to the
file with no exit, the status check listing the file and citing the change. If
the status check misses it, that observation remains owed. Drawn from: A9's
Record line; "Advancing: what today's own missions show"; "What stepping one
mission by hand needed"; the four Lean files named above at `ad0db87b0a`;
`futon4/holes/mission-lifecycle.md` at `e45254f` (one `**Exit criterion:**`
paragraph in each of the eight stage sections; lines 386-388 for the sentence
quoted); K68. Limits: nothing reads either list today; of the 28 mission files
in `futon0/holes/missions` two have a `Done when` heading, so an INSTANTIATE
Met would be refused on the other 26 as they stand, and the earlier stages are
not affected; the sentence in the Lean header says "from the mission reading"
and for the lifecycle criterion the source here is the lifecycle document, so
that comment is to be corrected.

### Third verdict on the A9 revision: inadequate; no fourth round (codex-43, 2026-12-30 03:41Z)

Report: `~/storage/codex-43/J-A9-3/REPORT.md`, job
`invoke-1798601883045-80928-4ef6bc21`. By its clause table the third wording
agrees with the Lean exit step in every clause, and the lifecycle paragraph
is a definite source for the stage criterion. Still wrong, all in the
command's own rules: which heading and which section supply the mission's
completion list at INSTANTIATE is not fixed (`Done when` or `Completion
criteria`; in IDENTIFY or anywhere), and repeated item numbers are not
refused, so two readers could differ; "never requires the operator" is too
wide, because the lifecycle's HEAD criterion is the operator's recognition;
the lifecycle's rule that the judge writes the verdict, in the mission's own
exit-criterion paragraph when it has one, is not stated; and the count of
26 files refused at INSTANTIATE counted headings, not qualifying lists. The
judge gives replacement text for each.

Three rounds were the limit I set. A9's Statement line above is unchanged
and stays the statement in force. The third wording with this judge's
replacements is the next candidate; it is not adopted, because nobody other
than its writer has judged the combined text. The HEAD point is a question
for the operator and is put to him, not settled here.

### Fourth wording of the A9 revision (claude-67, 2026-12-30 03:43Z; proposal, not yet judged)

Joe, 2026-12-30: "Yes, you can adopt the replacement text from the judge".
The third wording with codex-43's three replacements taken as written, plus
one sentence on the older status line and a recount of the files that have a
qualifying completion list.

**A9, fourth proposed statement.** One command takes a mission file at a
pinned reading, a bid to exit the file's first open lifecycle stage, the
evidence for it, and one judgment on that bid. What the Lean exit step checks:
the state and the hole table are read together and the table is well formed
(rows are the state's holes in order, ids unique, readings agree, needs
resolve, present beliefs agree and lie in [0,1]); the bid carries exactly the
state's reading; that reading's source equals the live pin and its content
hash the live sha; there is exactly one verdict for each stage in order, HEAD
if the file has one, then IDENTIFY, MAP, DERIVE, ARGUE, VERIFY, INSTANTIATE,
DOCUMENT; the first stage whose verdict is Not started or Not met is the open
one and is the bid's stage, and if none is open the bid is refused; the bid
names a nonempty bidder, the workers (possibly none), a nonempty construction
and a nonempty list of claims; each claim has a nonempty criterion name and a
span whose start is before its end; the judgment is one of three acts on
exactly that bid, refuse (Not met, at any stage), accept (Met, at any stage
but IDENTIFY), or take on into MAP (Met, at IDENTIFY only: whoever takes the
mission on is agreeing the gap exists); the judge's identity is nonempty and
differs from the bidder and every worker; a Met verdict needs a nonempty list
of the phase's criteria, each occurring by the same name in a claim, and at
IDENTIFY the gap text equal to the bid's construction with cited spans for
what exists, what is missing, the scope and a benefit reading, at VERIFY,
INSTANTIATE and DOCUMENT a statement on every hole in scope, and at
INSTANTIATE also every hole in scope filled and a cited demonstration under
the same name for each criterion; a refusal needs no evidence but every other
check still applies; the result replaces only the bid stage's verdict and
returns the updated list with its first open stage, or none. The Lean evidence
check takes the criteria as supplied and its header requires them and the
spans to come from the reading; it does not extract them or test that the list
is complete. What follows is the command's own. For a Met the command reads
the complete criteria list itself, independently of the bid. For every stage
the list holds one criterion, named `<STAGE> exit`: the one paragraph
beginning `**Exit criterion:**` in that stage's section of
`futon4/holes/mission-lifecycle.md` at a pinned commit, which says of itself
that the exit criteria "are the ones in this document and apply to every
mission without being repeated in it". At INSTANTIATE also read the one
completion list in the mission's IDENTIFY section. Require exactly one
subsection titled `Done when` or `Completion criteria`, containing one
nonempty top-level numbered list. Use the heading text, one space and each
item's written decimal number as its name (in this file `Done when 1` to `Done
when 4`). Require consecutive distinct numbers starting at 1. Refuse Met if
that list is absent, ambiguous, unreadable or unnumbered, or if the stage
paragraph is missing or not unique. A refusal needs neither list. Count
qualifying lists by this rule. No exit requires separate operator permission.
HEAD still requires evidence of the operator's recognition under lifecycle
45-48. On a readable lifecycle treat an absent verdict as Not started. Refuse
malformed, misplaced or repeated verdicts. The judge uses the command to write
or replace the one bold verdict at the start of a line in its phase, in the
mission's own exit-criterion paragraph when present, as at lifecycle 378-392.
Leave every other line alone. The current phase is derived from the exit lines
alone, also where an older status line remains at the top of the file; that
line is ignored. All claim spans, and the evidence spans a Met requires, must
lie inside the file. A valid refusal (judgment refuse: the exit line records
Not met and the stage stays open) is a different result from an invalid call,
which writes nothing and names the failed condition. The mission file is the
command's only state. Observed by a seat other than the builder, on a named
live file: Not met leaving the stage open; then a valid Met moving to the next
stage when that stage is open; an already-Met later stage skipped; closing the
last open stage giving none; the bidder as judge, a mismatched reading, VERIFY
with an in-scope untyped hole, an empty construction on a refusal, and a Met
bid whose claims omit one criterion of the list the command read, each refused
with nothing written; the names read from IDENTIFY checked against the
numbered items; a repeated number or a second completion list refusing Met
without a write; the judge's verdict read back in the prescribed place; the
result read back from the exit lines alone; and, after a later change to the
file with no exit, the status check listing the file and citing the change. If
the status check misses it, that observation remains owed. Drawn from: A9's
Record line; "Advancing: what today's own missions show"; "What stepping one
mission by hand needed"; the four Lean files named above at `ad0db87b0a`;
`futon4/holes/mission-lifecycle.md` at `e45254f` (one `**Exit criterion:**`
paragraph in each of the eight stage sections; lines 386-388 for the sentence
quoted); K68. Limits: nothing reads either list today; by a throwaway count
under the completion-list rule (taking the IDENTIFY section to be the one
level-2 heading containing IDENTIFY), 4 of the 28 files in
`futon0/holes/missions` have a qualifying list (apparatus, bookkeeping,
patterns-done-right, the-futon-stack), so an INSTANTIATE Met would be refused
on the other 24 as they stand; the count is not from the command, which does
not exist, and the earlier stages are not affected; the sentence in the Lean
header says "from the mission reading" and for the lifecycle criterion the
source here is the lifecycle document, so that comment is to be corrected.

### Fourth verdict on the A9 revision: inadequate (codex-41, 2026-12-30 03:45Z)

Report: `~/storage/codex-41/J-A9-4/REPORT.md`, job
`invoke-1798602202402-80950-0235ef78`. The third judge's objections are met
and the Lean checks stand. Two defects remain. A first open stage can have no
section in the mission file (this file has none after DERIVE), and the
wording requires the verdict to be written in that section and every other
line left alone, so one reader would refuse the call and another would have
to add a heading nobody authorised. And "HEAD still requires evidence of the
operator's recognition" must be limited to a HEAD Met, since a refusal needs
no evidence. The judge's replacement: a missing section supplies no verdict
and leaves the stage Not started; before writing, require exactly one section
for the bid stage (and at most one exit-criterion paragraph in it), else
refuse the call without a write; creating a phase section is the mission's
work, not the command's. A9's Statement line above is unchanged. No further
round without the operator's word.

### Fifth wording of the A9 revision (claude-67, 2026-12-30 03:49Z; proposal, not yet judged; the last round)

Joe, 2026-12-30: "Yes, let's send one last round for A nine". The fourth
wording with codex-41's replacement and its two added observations taken as
written, and the heading rule for finding a stage's section stated once.

**A9, fifth proposed statement.** One command takes a mission file at a pinned
reading, a bid to exit the file's first open lifecycle stage, the evidence for
it, and one judgment on that bid. What the Lean exit step checks: the state
and the hole table are read together and the table is well formed (rows are
the state's holes in order, ids unique, readings agree, needs resolve, present
beliefs agree and lie in [0,1]); the bid carries exactly the state's reading;
that reading's source equals the live pin and its content hash the live sha;
there is exactly one verdict for each stage in order, HEAD if the file has
one, then IDENTIFY, MAP, DERIVE, ARGUE, VERIFY, INSTANTIATE, DOCUMENT; the
first stage whose verdict is Not started or Not met is the open one and is the
bid's stage, and if none is open the bid is refused; the bid names a nonempty
bidder, the workers (possibly none), a nonempty construction and a nonempty
list of claims; each claim has a nonempty criterion name and a span whose
start is before its end; the judgment is one of three acts on exactly that
bid, refuse (Not met, at any stage), accept (Met, at any stage but IDENTIFY),
or take on into MAP (Met, at IDENTIFY only: whoever takes the mission on is
agreeing the gap exists); the judge's identity is nonempty and differs from
the bidder and every worker; a Met verdict needs a nonempty list of the
phase's criteria, each occurring by the same name in a claim, and at IDENTIFY
the gap text equal to the bid's construction with cited spans for what exists,
what is missing, the scope and a benefit reading, at VERIFY, INSTANTIATE and
DOCUMENT a statement on every hole in scope, and at INSTANTIATE also every
hole in scope filled and a cited demonstration under the same name for each
criterion; a refusal needs no evidence but every other check still applies;
the result replaces only the bid stage's verdict and returns the updated list
with its first open stage, or none. The Lean evidence check takes the criteria
as supplied and its header requires them and the spans to come from the
reading; it does not extract them or test that the list is complete. What
follows is the command's own. For a Met the command reads the complete
criteria list itself, independently of the bid. For every stage the list holds
one criterion, named `<STAGE> exit`: the one paragraph beginning `**Exit
criterion:**` in that stage's section of `futon4/holes/mission-lifecycle.md`
at a pinned commit, which says of itself that the exit criteria "are the ones
in this document and apply to every mission without being repeated in it". At
INSTANTIATE also read the one completion list in the mission's IDENTIFY
section. Require exactly one subsection titled `Done when` or `Completion
criteria`, containing one nonempty top-level numbered list. Use the heading
text, one space and each item's written decimal number as its name (in this
file `Done when 1` to `Done when 4`). Require consecutive distinct numbers
starting at 1. Refuse Met if that list is absent, ambiguous, unreadable or
unnumbered, or if the stage paragraph is missing or not unique. A refusal
needs neither list. Count qualifying lists by this rule. No exit requires
separate operator permission. HEAD Met requires evidence of the operator's
recognition under lifecycle 45-48. A refusal needs no recognition evidence. On
a readable lifecycle treat an absent verdict as Not started. A missing stage
section supplies no verdict and leaves that stage Not started. Refuse
malformed, misplaced or repeated verdicts. Before writing either verdict
require exactly one section for the bid stage and, if it has an exit-criterion
paragraph, exactly one such paragraph. If the destination is missing or
ambiguous, refuse the call without a write and name that condition; creating a
stage's section is the mission's work, not the command's. The judge uses the
command to write or replace the one bold verdict at the start of a line in its
phase, in the mission's own exit-criterion paragraph when present, as at
lifecycle 378-392. Leave every other line alone. The current phase is derived
from the exit lines alone, also where an older status line remains at the top
of the file; that line is ignored. All claim spans, and the evidence spans a
Met requires, must lie inside the file. A valid refusal (judgment refuse: the
exit line records Not met and the stage stays open) is a different result from
an invalid call, which writes nothing and names the failed condition. The
mission file is the command's only state. Observed by a seat other than the
builder, on a named live file: Not met leaving the stage open; then a valid
Met moving to the next stage when that stage is open; an already-Met later
stage skipped; closing the last open stage giving none; the bidder as judge, a
mismatched reading, VERIFY with an in-scope untyped hole, an empty
construction on a refusal, and a Met bid whose claims omit one criterion of
the list the command read, each refused with nothing written; the names read
from IDENTIFY checked against the numbered items; a repeated number or a
second completion list refusing Met without a write; the judge's verdict read
back in the prescribed place; a HEAD refusal without recognition writing Not
met in a present HEAD section; a bid for the first open stage with no section
writing nothing; the result read back from the exit lines alone; and, after a
later change to the file with no exit, the status check listing the file and
citing the change. If the status check misses it, that observation remains
owed. Drawn from: A9's Record line; "Advancing: what today's own missions
show"; "What stepping one mission by hand needed"; the four Lean files named
above at `ad0db87b0a`; `futon4/holes/mission-lifecycle.md` at `e45254f` (one
`**Exit criterion:**` paragraph in each of the eight stage sections; lines
386-388 for the sentence quoted); K68. Limits: nothing reads either list
today; by a throwaway count under the completion-list rule (the IDENTIFY
section being the one level-2 heading containing IDENTIFY, which is also how
the command finds a stage's section), 4 of the 28 files in
`futon0/holes/missions` have a qualifying list (apparatus, bookkeeping,
patterns-done-right, the-futon-stack), so an INSTANTIATE Met would be refused
on the other 24 as they stand; the count is not from the command, which does
not exist, and the earlier stages are not affected; the sentence in the Lean
header says "from the mission reading" and for the lifecycle criterion the
source here is the lifecycle document, so that comment is to be corrected.

### Fifth verdict on the A9 revision: adequate (codex-43, 2026-12-30 03:51Z)

Report: `~/storage/codex-43/J-A9-5/REPORT.md`, job
`invoke-1798602554206-80960-47697e97`. Both fourth-round defects are met and
the Lean checks stand. A9's Statement line is now the fifth wording, as one
line. Left to the builder, to settle and report: how a stage name is matched
in a level-2 heading (whole word; `## ROADMAP` is not MAP; a heading naming
two stages is ambiguous); where in a section the verdict goes when the
mission has no exit paragraph of its own, keeping any explanation after the
closing bold marker; that other readers of an old status line can disagree
with this command; and that each observed case records its starting pin.
Owed by me: the Lean evidence file's header comment says criteria come from
the mission reading, and for the stage criterion the source is the lifecycle
document. The verdict is on the wording; nothing is built or observed.

The statement in force before this revision, kept for the record:

> one command takes a mission file, a bid to exit the file's first lifecycle phase without a Met exit line (who bids, the construction offered, the criteria it is claimed to satisfy, the lines cited), and one judgment on that bid (Met or Not met, who judged); it writes that phase's exit line and the status line together and nothing else; it never requires the operator; the judgment is a separate act from the bid and no phase is an exception; for IDENTIFY the written gap is the bid, and the judgment is the act of taking the mission on into MAP: whoever takes it on is agreeing that the gap exists (Joe 2026-12-29); it refuses an IDENTIFY Met when the gap has no cited location for what exists and what is missing, or when the file has no benefit reading; it refuses a VERIFY, INSTANTIATE or DOCUMENT Met while a hole in scope lacks its statement (Joe 2026-12-29 10:39Z: "types would be needed by the end of VERIFY"; before that ruling this read "any Met", under which this mission itself could not have left IDENTIFY or MAP with A2, A3, A6 and A7 untyped), refuses INSTANTIATE Met while a hole in scope is not filled, refuses when the file changed since it was read, and refuses a phase other than the first unmet one; the mission file is its only state; a mission whose file changed after its last exit line is listed by the existing status check.

## Cascade

First fitting, 2026-12-28 16:21Z, of the file as it stood at futon0 `e2d58bbc`
(HEAD through the DERIVE draft). Candidates: the library search on HEAD and
IDENTIFY (`~/storage/codex-29/X-CAND-1/M-mission-apparatus.md`, 24 candidates)
and the search over past rulings (`~/storage/codex-57/X-RUL-1/`). Judge:
claude-67, by hand, who also wrote most of the text judged; quotes checked
with line breaks treated as spaces. Four candidates were judged; the other
twenty-odd were not.

### Fitted (all four parts quoted)

None.

### Partial, all at the grain of the whole mission

**`war-machine/grow-the-cascade-until-it-is-the-solution`** (futon3 `bf9df71`,
sha256 `5662b4f864c666a8…`; library search, HEAD) — three of four.
- IF (a mission whose gap is identified and whose solution is not yet known):
  "we can't just expect the whole design pattern cascade to exist at that stage
  without having done all the other steps" (Joe)
- THEN (store the cascade with the mission, pinned to the mission text and the
  library, re-check when either changes): "A record is tied to a file
  revision; a changed file makes it stale, visibly."
- BECAUSE (a stored, growing cascade gives the next step somewhere to start):
  "A mission can be taken up at any phase: the start is whatever its two
  records already hold, which may be one paragraph."
- HOWEVER (a cascade built fresh each time is forgotten): nothing here says it.
Covers F1 and F5; breadcrumbs A1 and A5.

**`pattern-interpretation/cite-the-source-bytes`** (futon3 `21a9199`, sha256
`6e0ccc53582f2413…`; library search, IDENTIFY) — two of four.
- THEN (bind each clause to quoted, pinned source and make that the single
  reading): "A fitted pattern is a library pattern plus the mission passages
  that play its IF, HOWEVER, BECAUSE and THEN, quoted word for word"
- BECAUSE (the quote is the one part that can be checked by identity): "check
  each against the file with line breaks treated as spaces"
Covers F2; breadcrumb A2.

**`cascade-construction/add-a-pattern-when-an-item-fits-no-class`** (futon3
`21a9199`, sha256 `af576bfeadff31f0…`; library search, IDENTIFY) — three of
four.
- IF (some items are acted on by no pattern): "nothing in the library fits
  this region"
- THEN (name the gap, ask, census, add the pattern): "has to have a way for a
  new pattern to be written from the region's data"
- BECAUSE (the missed distinction is often one the operator already makes):
  "the patterns that fit the data best might not be ones that are in our
  library" (Joe)
- HOWEVER (the nearest class usually looks close enough): nothing here says it.
Covers breadcrumb A6.

**`workshop/honest-holes-gate-composed-claims`** (futon3 `4a7f07c`, sha256
`d002d8468ad18755…`; library search, IDENTIFY) — three of four.
- IF (a composition is about to be published or scored): "Report coverage and
  gaps."
- THEN (emit the hole list or a typed none): "A breadcrumb or region no fitted
  pattern covers, with one of two reasons"
- BECAUSE (a composition that hides its holes misleads its readers): "no
  pattern covers this breadcrumb" is a finding in its own right
- HOWEVER (enumerating holes has a cost): nothing here says it.
Covers the Gap record and operation 5.

### Not covered

Breadcrumbs A3 (who judges while the reader is down) and A4 (the plan-level
move in Clojure). No candidate judged so far speaks to either.

### What this fitting showed

The missing part was HOWEVER in three of four. The mission text states what is
wanted and why, and seldom states the difficulty a pattern's HOWEVER names.
The fits are at the grain of the whole mission, which is what Joe said to
expect early: "high-level fits are great for kind of getting a cascade
started".
