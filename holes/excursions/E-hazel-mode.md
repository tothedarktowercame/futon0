# Excursion: E-hazel-mode

**Status:** ACTIVE — first Emacs prototype authorised on 2026-12-18; scope is the Notice edit/refusal loop.  
**Date:** 2026-12-18  
**Why futon0:** Hazel is part of a cyborg adaptation of the whole stack. The question is how a person, editor, structural checker and evidence system work together, not how to add one feature to a constituent repo. Implementation, if wanted, can still live beside the component it extends.

## What we want to try

An Emacs front end to **Hazel's structural editor**, not just syntax highlighting for a text buffer. A user should be able to see an incomplete program, move between meaningful parts, and make an edit that Hazel interprets against its current structure. Readable text is a view; Hazel remains authoritative for edit validity, types, holes and evaluation. Keep incomplete states visible rather than flattening them into either errors or accepted proofs.

Tuareg mode and Reason mode are suggested prior art for indentation, key conventions, and the feel of an ML-family editor; neither is the authority for Hazel's editing semantics. The Reason/Reazon mash-up suggests a useful separation: let **Reazon query the projected structure or propose candidate fills**, but let Hazel accept or refuse the action. A suggestion is not an edit, and an accepted structural edit is not by itself a certified account.

## Pieces that already exist

- `~/hazel/demo/README-headless-session.md` documents the NDJSON editor protocol: discover supported tools with `tools`, observe open holes, use `update_definition` for a named binding, and supply an explicit `expected_revision` when checking for stale edits. Session revisions only live within a process; use one process for an interactive slice or replay an explicit operation log. The protocol's list of named holes is narrower than `open_holes` (nested/unnamed holes can still exist). `~/hazel/demo/substrate3-notice.{hz,ndjson}` is an existing worked fixture (`emacs-61a8c14a6eab478dce1858d374f81a88`).
- [right-action.el](../../../futon3c/emacs/right-action.el) is Emacs-to-Hazel prior art (`emacs-f749c8087f72e137fb86530a8a7c93f7`): a read-only typed projection, not a general editor. `M-x right-action-dispatch` and Reazon were present in Joe's Emacs when checked on 18 December.
- [mission-mode.el](../../../futon3c/emacs/mission-mode.el) and the Incubator argument pilot (`~/applications/mozilla/incubator-outline.el`) suggest a Scratch-like presentation for nesting and cross-navigation. Borrow the split view and explicit role/depth cues; do not make the pilot's heading-based anchors into editor identities, or assume its navigation works in the live session.

## Smallest useful trial, if resumed

1. Open the existing Notice fixture, observe its revision, and show one named hole in Emacs with enough surrounding context to orient the user.
2. Use one explicit action to fill the hole, using the revision the user is looking at. Show Hazel's returned program/evaluation and whether open holes remain.
3. Try the same operation with a deliberately stale revision. Show the refusal, leave the accepted state intact, and do not present the candidate as committed. Try the full loop in a real Emacs window as well as in tests.

No need for a complete major mode, arbitrary text-to-AST round-tripping, collaborative editing, or a Reazon suggestion engine to validate that first interaction.

## First prototype checkpoint — 2026-12-18

Load [`hazel-notice-pilot.el`](../../../futon3c/emacs/hazel-notice-pilot.el) with `M-x load-file`, then run `M-x hazel-notice-pilot`. Use `n` to visit `prediction_error`, `f` to fill, `s` to try the stale edit, and `g` to reset. At revision 0 the hole is nested (`open: []`, `open_holes: true`); `n` is fixture-specific presentation navigation, not a structural cursor. The view is read-only and the fixture is never saved over.

The built headless CLI reads stdin to EOF before replying. The client runs it asynchronously, replaying only accepted operations, checking that replay reproduces the displayed baseline, and verifying the snapshot after each candidate. This lets Hazel refuse an edit without making it part of the replay. The ERT test (`emacs -Q --batch -L emacs -l test/hazel-notice-pilot-test.el -f ert-run-tests-batch-and-exit` from futon3c) and a separate graphical Emacs smoke test passed. Joe confirmed the Notice loop worked in his Emacs.

## Cascade Live review checkpoint — 2026-12-18

Load the pilot and [`hazel-cascade-review.el`](../../../futon3c/emacs/hazel-cascade-review.el), then run `M-x hazel-cascade-review`. This read-only view checks the pinned manifest bytes and the registry's holder receipt, then asks Hazel to observe exactly those manifest bytes. It keeps the registered holder result (**conformant** for directional Hazel-to-Lean alignment and build accounting, revision `2026-12-16/d83fcaf6`) separate from Hazel's observation (**no holes**, but `runtime_ready = false`, `greenlight = false`, one runtime witness missing). The mission–benefit link is labelled as evidence for the predecessor, not this revision. Tests exercise real Hazel evaluation and refusal to run on source drift. The job-application room is deferred pending confirmation that it exists.

## Shared major mode and Reazon checkpoint — 2026-12-18

Both entry points now derive from [`hazel-mode.el`](../../../futon3c/emacs/hazel-mode.el). Reopen `M-x hazel-notice-pilot` or `M-x hazel-cascade-review` after loading the new files. The presentation borrows ML keyword/constant faces and a `C-c` command family from [Reason mode](https://github.com/reasonml-editor/reason-mode/blob/master/reason-mode.el), not its parser, indentation, or formatter. `M-n`/`M-p` jump between visible hole markers in Hazel's printed projection (not a semantic zipper cursor).

`C-c C-q` queries Reazon over the displayed accepted observation: **open-hole status**, **named holes**, or **fill suggestions**. On Notice at revision 0, the first reports open holes, the second is empty, and the third shows the fixture's declared `prediction_error` fill without applying it. Only `C-c C-f` (or `f`) submits that candidate to Hazel. After acceptance, querying again reports no open holes and no suggestion. Cascade Live remains read-only; no candidate fills are declared there. Reazon does not synthesize code or check an edit in this slice.

## Transient and aligned Incubator review checkpoint — 2026-12-18

`C-c C-m` now opens a shared [Hazel Transient](../../../futon3c/emacs/hazel-menu.el). Each room exposes only the actions it supports: the Notice room can submit its fixture edit or test stale refusal, while the Incubator review exposes case and passage navigation without edit commands.

`M-x hazel-incubator-review` opens a read-only view of openai-22's Arthur–Simondon room under `~/applications/mozilla/`. It runs the existing Hazel look/snapshot and verifier asynchronously, compares the result to the saved receipt, and shows the two submitted-plan cases separately from the four synthetic controls. From the Transient, `c` chooses a case and `a` follows an aligned scope to its highlighted exact quote in a read-only copy of the submitted text. Following an anchor checks the source digest again. The submission and overlay are not edited. ERT exercised all six anchors and source-drift refusal; a graphical key-sequence smoke test followed `governance` from the Transient to the quote.

The evidence-navigation slice is now wired: from a case use `C-c C-m e` or activate a residual button. The detail shows the originating case, its standing, and the explanation from the verified Hazel value. Explicit reviewer links are labelled as context, not witnesses: for example, `ControlWitnessMissing` links to `governance`, while `RecurrenceMissing` has no checked passage linked. `b` follows the return path from passage to residual to originating case. ERT exercises the return path, missing-link display, and rejection of a residual that does not belong to the selected case. An evidence residual is not a Hazel program hole. A synthetic or permissioned witness in a disposable copy remains a next step before any editable application workflow.

## Two-pane Incubator checkpoint — 2026-12-18

`M-x hazel-incubator-review` now opens `*Hazel Incubator Program*` as the main, read-only `hazel-mode` buffer and `*Hazel Incubator Review*` in a right-hand side window, borrowing the layout from `mission-mode` and `incubator-outline.el`. The code pane contains exactly the verified printed program, not the review narrative. Moving between case rows or their `assess(...)` calls follows the explicit case name to the other pane without taking its focus. From the main pane, `C-c C-m c` focuses the review and chooses a case. Residual details reuse the right pane; following a linked quote opens a lower pane, so the program remains visible. `b` follows the existing return links. The split and focus-preserving case alignment have ERT coverage, and the full keyboard round trip passed in a graphical Emacs frame.

## Incubator field styling and residual rules — 2026-12-18

The review keeps its case layout but replaces full-width colour bands with foreground markup on case standing, field labels, and `yes`/`no` values. The evidence residual codes open explanations from the verified Hazel value. **Show Hazel rule** jumps to the exact, unique emitting string in the verified program projection, not to `¿`; this room has no program holes. Submission links remain separately labelled as context, not witnesses. The Incubator ERT tests and a separate GUI keyboard check of `ControlWitnessMissing` → **Show Hazel rule** passed. Loaded in the running Emacs without changing its selected window.

## WM room with program holes — 2026-12-18

`M-x hazel-wm-room` opens the `scan-more-than-one-key` room linked from Cascade Live (`#wm-limit-scan-more-than-one-key`). The main Hazel pane starts with the actual revision-0 source baseline and seven named holes. The side panel uses native room metadata: named hole, manifest kind and evidence requirement when declared, stage, recorded standing, remaining work, and links to the page, manifest, decision, and operation log. `M-n`/`M-p` navigate markers; a hole button jumps to its exact binding. The room-local `C-;` Hydra opens the WM controls, then `v` switches to the recorded replay at revision 7 (no holes, `closed-in-lean`) and back. In terminals that cannot transmit `C-;`, use `C-c C-m v` (Transient). Bare `v` no longer runs a WM command; Cambridge Hall is a separate view with its own bindings. This is an ephemeral replay of existing operations, not a new closure or an edit to room files. The baseline's holes do not override the page's recorded closure. Focused tests compare the source and operations digests before and after the demo; a graphical test exercised the hole jump and both views.

## Arthur / Simondon type-slicing checkpoint — 2026-12-18

`M-x hazel-incubator-definition` jumps to named Hazel definitions in the verified Incubator room (`combine`, `concretize`, `associate`, etc.). `M-x hazel-type-slicing` opens the separate [mini-room](../../../futon3c/holes/excursions/right-action-combiners/type-slices/README.md), with `c` to choose mismatch, expression-side synthesis, consumer-side expected type, hole, or two synthetic witnesses. The first three views run Hazel's analyzer; the fourth shows valid incomplete syntax; the fifth evaluates a bypass and a refusal-preserving input with the same type. The explanatory slices are hand-selected probes, not generated minimal slices, and the example never writes the original room or application.

## Right-action commons extension checkpoint — 2026-12-18

`M-x right-action-dispatch`, `x` now opens a [browse, critique, and extend guide](../../../futon3c/holes/excursions/right-action-combiners/commons-release/README.md) read-only. `g` and `c` expose the existing Ostrom `governs` vocabulary, not a connected governance evaluator; IG 2.0 is a separate rule-description vocabulary. The guide's disposable room declares `may_release : (ReleaseCase -> Bool) = ¿` at r0, then fills by bare name through `update_definition`. Replayed against the built CLI: the permit-only fill and an always-true fill both close the hole at r1, but only the former holds both no-decision and refusal cases. That is a critique of a synthetic checker, not evidence that any commons has granted permission. No shared theory schema or live application room changed. The source, compiled dispatcher, and live Transient expose `x`; 16 right-action ERT tests passed.

## Commons Release review HUD — 2026-12-18

From the saved `commons-release.hz` in `hazel-mode`, `C-c C-m h` (or `M-x hazel-commons-review`) opens the generated program and right-hand review pane. `v` switches the left program between Hazel's r0 baseline and r1 snapshot. **Permit only** and **Always true** run the two named synthetic logs in ephemeral CLI sessions. The sidebar shows each replay's case outcomes; its log link opens raw input read-only below. The raw source's `C-c C-m l` still just lists nearby input files. Sibling discovery is not replay authorization. The HUD requires the accepted reply and final snapshot to agree, and never saves a fill or confers commons authority. Two focused tests passed (the real two-variant CLI comparison and inconsistent-snapshot rejection); loaded and opened in the live Emacs for verification.

## Capacity Herd / right-action implementation crosswalk — 2026-12-18

The [written audit](../../../futon3c/holes/excursions/RIGHT-ACTION-HAZEL-CROSSWALK-V0.md) is accessible read-only from `M-x right-action-dispatch`, `i`. It distinguishes the deployed `capacity-herd.html`'s checked `benefitPath` fixture, its unexecuted four-operator grammar diagram, and its Python synthetic outcome/search model. The audit gives all ten theory judgments a row and indexes adjacent Hazel room families without treating those as implementations of the theory. Retained and fresh Hazel replay rows agree; all four receipt-bound inputs/artifacts match their pinned digests, and the deployed page references that receipt. The live Emacs Transient exposes both `n` for the exploratory construction and `i` for the index. No page or runtime was changed.

## Emacs construction evolution — 2026-12-18

`M-x right-action-dispatch`, `e` starts the new Emacs-only search; `e` in the `n` construction buffer adds that term to the seed set. Three finite generations of insert/delete/swap over four ordered genes, each evaluated by a real Hazel batch before selection. Read-only review links every candidate to its exact expression; `a` switches the fixed synthetic authority input and reruns from the same seeds. Tested default (evidence only; care needs authority) and synthetic assumption (both ports reached), with lineage and strict case matching. See the crosswalk for the standing and proposed read-only backlog bridge. The published Herd page, Python evolution model, and backlog were not changed.

## haz.el package and upstream headless session — 2026-12-19

The general part of `hazel-mode.el` is now a standalone public package, [tothedarktowercame/haz.el](https://github.com/tothedarktowercame/haz.el) (`~/code/haz.el`, MIT like Hazel; `32f324e`, `7003ddc`). It is the read-only mode with the `haz-` prefix: lexical font-lock, hole jumps confined to the printed projection, the NDJSON reader and nearby-log viewer; six ERT tests. The Transient menu, Reazon query and rooms stay in futon3c, which still loads its own `hazel-mode.el` until it is rewired onto `haz`. The README lists the planned tuareg/reason-mode features (editable mode split, SMIE indentation, imenu, CLI evaluation with flymake, type at point).

Joe chose to offer the headless session to upstream Hazel before haz.el, since haz.el without it would fall back to the plain CLI. Of the fork's 127 commits only two are needed (session `9dafba81ce`, `--built` launcher `5625545918`); they cherry-pick cleanly onto upstream `dev` (`49c108a2d5`, 579 commits ahead of the fork's base) as branch `headless-upstream` in `~/worktrees/hazel/headless-upstream`, build, pass `dune fmt`, and pass a fill/stale-refusal smoke session. Black-box tests for the protocol are with kimi-11 (job `invoke-1797696747232-67513-d4bab8d6`); the protocol docs move to `src/CLI/README.md` after review. Nothing is pushed upstream yet.

## haz.el design: magit for specifications — 2026-12-19

Joe: haz.el is "like magit but for specifications", and general purpose. Reazon moved into haz.el (`f9cd86d`, `C-c C-q`, `haz-reazon.el`). Agreed design for the controls: one generic `haz-dispatch` Transient with fixed groups (Navigate, Query, Review, Submit) and **tunings** that register further groups and verbs (key, description, command, optional predicate). right-action becomes one tuning; the rooms register verbs the same way, replacing the seven `hazel-mode-*-command` variables in `hazel-menu.el`. Only the tunings stay in futon3c.

The magit correspondences: status buffer with sections (program, named and nested holes, Hazel `test` results, refusals, declared candidates, evidence residuals), `g`/`RET`/`TAB`; `$` shows the raw NDJSON session; `l` lists accepted revisions r0…rN with replay; a fill submitted with `expected_revision` is the commit, and `revision_conflict` is the non-fast-forward refusal. `magit-section` is a standalone MELPA package and can carry the status buffer. haz.el ships one contributed tuning with enough of that feel to show the idea works.

Each hole marker (displayed as 🍔, `haz-hole-glyph`, `1632621`) is also a hamburger menu for operations on that hole (Joe, 2026-12-19): `RET` or a click on the marker opens a hole-scoped Transient, the way magit's section keymaps scope verbs to the thing at point. What the headless session supports today decides what that menu can do: a **named let-hole** can be filled (`update_definition` with `expected_revision`, from declared candidates or typed code), asked about via Reazon, and traced across revisions; a **nested or unnamed hole** has no protocol address, so its menu is read-only. The expected type and typing context of a hole (what Hazel's web UI shows at the cursor) are not in the session's observations; the type-slicing room gets them from a separate analyzer run. Adding a per-hole type/context op to the headless session is a candidate to offer upstream alongside it.

Hole types and nested holes, investigated and repaired the same day: the limit was the session, not Hazel. Branch `hole-info` (`2202a6caf7`, on the two cherry-picks, local in `~/hazel`) adds `holes` to every observation (each expression, pattern and type hole in printed order, with line/column, expected type from Hazel's statics `ana`, and user-bound variables in scope) and a `fill_hole {hole, code}` tool that moves to the hole with Hazel's `TileId` goal and pastes. The ordinal at a revision is the address, since term ids are regenerated on reparse. Code that is not a whole term is refused (`incomplete_fill`); incomplete and ill-typed fills are kept. Checked by 13 assertions in `~/storage/hazel-headless/hole-check.py`; two planted bugs (guard off, shadowing kept) each failed one. To be folded into kimi-11's test harness. Type errors a fill introduces are not yet reported in the observation.

Order, one packet each: (A) tuning mechanism + `haz-dispatch` with tests; (B) right-action ported as the first tuning (futon3c); (C) the shipped status-buffer tuning over the headless session; (D) the per-hole menu, verbs scoped to the hole at point.

## Longer horizon, not a dependency

The goal is a full structural major mode, with review of Hazel backing **cascade-live** and **aligned Hazel for job applications** as two real use cases. After the fixed fixture, try one read-only room from each stream: show the source, its Hazel state and unresolved parts, and what they correspond to in the material under review. Don't wire edits into either live workflow until that review surface is useful.

The application experiment suggests a family of views over a common structure: a `defproject` s-expression as a simple ordered distillation, a richer Arxana scope graph for overlapping roles and cross-references, and projections for questions, draft prose, and reusable comments. An Arthur–Simondon account could add separate obligations for **composition** and **coherence in a sustaining milieu** ([right-action design, §9](../../../futon3c/holes/excursions/RIGHT-ACTION-SHORTCODE-DESIGN-V0.md)). The BHK-like question is what construction or inspectable run would witness feasibility under stated conditions; it is not a claim that the argument tree, the typing judgment, and the real-world feasibility judgment are the same thing. Leave the pivots between these views open until the basic edit/check loop earns them.
