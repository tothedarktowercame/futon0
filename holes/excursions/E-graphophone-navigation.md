# Excursion: E-graphophone-navigation

**Status:** PARKED — interaction idea; prepare the application content first.  
**Date:** 2026-12-18

## Idea

Extend the Federated Wiki strip into a cylinder of strips. Horizontal movement traverses the components of one application: e.g. requirement/question → draft/argument → evidence/checked room. Two windows can show adjacent members of a three-member strip; left/right slides the visible pair. Vertical movement rotates to another application's strip: Incubator, Fellowship, Cambridge, Manchester, Sakana, Astera. Group them as submitted precedents, UK academic drafts, and industry outlines without implying equal readiness.

Use the **physical up/left/down/right directions** first. WASD or a Dvorak-friendly home-row binding is an optional mapping onto the same actions, confined to a navigation pane or transient; do not intercept typing in a draft. The earlier Arxana Document → Note → Source strip with `<`/`>` is recorded in `emacs-bb98dd8d60f009b566f41694228482d0`.

## What should survive a rotation?

Keep two things distinct: the selected application's last position, and a shared semantic role to match when it exists. Rotating from a requirement should land at a real corresponding requirement if one is mapped; if not, show an explicit hole or absence rather than an unrelated panel in the same column. Preserve each application's local selection when returning. Crossing a strip is a navigation operation, never a promotion of evidence or a copy into the destination draft.

## Readiness gate before UI work

- Populate strips with source requirements, argument trees and real evidence or honest typed holes. A checkbox or an empty file is not a third view.
- Name at least two defensible cross-application comparisons and one comparison that should **not** align. For example, a FUTON episode can support a Cambridge question about reports and a Manchester question about checking implementations, but it does not automatically answer either. An Incubator release witness is not evidence of Fellowship benefits.
- Try the comparisons from `~/applications/` before implementing navigation. Build nothing until that exercise shows why rotating helps more than a plain index. A later `there.el` would be an entry point to these artifacts, not their canonical data store.
