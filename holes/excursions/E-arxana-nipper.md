# Excursion: E-arxana-nipper

**Status:** PARKED — the local writing pilot is usable; return when native provenance is needed.  
**Date:** 2026-12-18

## What to preserve

The application pilot in `~/applications/application-nipper.el` lets Joe select a passage from another application, preview it, explicitly insert it, and tailor it in the answer without changing the source. Its source pointers are Markdown comments (file, section anchor, offset, revision and span digest). That is a temporary convention, **not an Arxana link**. Leave the pilot and already-written answers alone for now.

The worked case is **Mozilla Fellowship → Cambridge Q4**, an editable reuse of submitted prose in a private working answer. Keep the source's submitted standing and the answer's draft standing distinct. A link records provenance, not endorsement that the old passage answers the new question.

## Native slice to try later

Start with the existing [Nipper design](../../../../notes/zai-13/nipper-design-2026-11-17.md) (query + accepted span; document as ordered edit list) and [Arxana type notes](../../../futon4/holes/labs/M-arxana-incubator/DERIVE-1-types.md), not another transclusion format:

- Give the accepted source span a native identity pinned to the source document revision. Insert an Arxana link to it, not a Markdown comment.
- When Joe edits the inset, preserve the accepted span and create or revise a **local variant** with a provenance link to that span. Render the variant in the destination; never propagate its edits back to the source. Verify whether the existing store already names this relation before inventing a type.
- Keep ordinary drafting and export focused on the destination text. Expose provenance on demand. Use a synthetic or public fixture first; no private-answer data enters a shared store, sync, or publication path without explicit permission.

## Exit condition

For one real-shaped field, insert → edit → save → reopen → follow the native link back to the exact accepted source. Verify that the source digest is unchanged, the answer reads as edited, and the Hall/export projection needs no hidden Markdown comments. If the source is revised, keep the old pin or show an unresolved source, not a guessed match. If importing a legacy nip is worth doing, verify the old revision and reconstruct the exact accepted span from the markers before migrating; if not recoverable, retain the local text and flag its provenance as unresolved.

Out of scope: general Evidence Landscape search, publishing, tower navigation, and bulk migration. Compare [E-graphophone-navigation](E-graphophone-navigation.md) for navigation; a nip is an explicit insertion, not a side effect of moving between applications.
