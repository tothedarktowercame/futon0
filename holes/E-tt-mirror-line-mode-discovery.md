# tt-mirror line-mode discovery (2026-12-20)

This is the discovery packet required by item 3 of
`E-tt-mirror-residual.md`.  It does not change tt-mirror product code.

## Existing engine examined

The experiment used the Emacs Lisp Together implementation in:

- `futon4a/lisp/futon4a-together.el` (the pure RGA document engine);
- `futon4a/lisp/futon4a-together-buffer.el` (an Emacs buffer-region binding);
- `futon4a/lisp/futon4a-together-live.el` (the hub-oriented live transport).

The corresponding requirements were read in
`futon4/holes/missions/M-arxana-together-apart.md`,
`futon4/holes/missions/M-arxana-together.md`, and
`futon3c/README-together.md`.

Together represents a character id as `(EDITOR COUNTER)` and emits operations
with this public shape:

```elisp
((op . "insert") (id "phone" 4) (after "seed" 2)
 (text . "X") (attrs (author . "phone")))
((op . "delete") (ids ("phone" 4)))
```

Text is Unicode code points.  Inserts name the predecessor character id, not a
buffer position.  The buffer binding uses positions only at the Emacs editing
boundary and converts them to ids before emitting an operation.

## Region experiment

A batch experiment bound one region in a buffer containing ordinary text,
loaded `abc` under seed ids, inserted `X` through the phone site, changed text
outside the region, and finally made another edit inside the bound region.
It printed:

```text
:buffer "outside-prefix|aHbXcsuffix"
:phone-op ((op . "insert") (id "phone" 4) (after "seed" 2)
           (text . "X") (attrs (author . "phone")))
:outside-sent nil
:region-after-outside "abXc"
:host-edit-op ((op . "insert") (id "phone" 5) (after "seed" 1)
               (text . "H") (attrs (author . "phone")))
:doc-text "aHbXc"
```

Thus marker movement preserves the region when other Lisp changes surrounding
text, and edits outside the region do not enter the Together document.  The
last result also exposes the missing ownership boundary: an edit made by host
Lisp inside the region is accepted and attributed to the phone site.  The
existing binding cannot implement grant/refuse/end-grant semantics.

The same region was projected through the private emulator host.  Host
readback was:

```text
ordinary prefix | abXcsuffix owned by other Lisp + outside edit
```

The four characters `abXc` retained their Together ids and the unrelated
suffix edit remained ordinary buffer text.  The matching device capture is
`~/storage/tt-mirror-emu/parity/tt11-together-region-discovery.png`.

## Decision

Use the pure `futon4a-together` document model and its operation schema.  Do
not use the existing buffer or live bindings as tt-mirror's authority layer.
In particular, `futon4a-together-live` can discard unsent local edits during a
resync, while tt-mirror requires lost-grant text to remain visible and never
send itself.  The Android deployment will load the pure engine explicitly;
tt-mirror will not copy its private implementation.

The tt-mirror wrapper will own these additional invariants:

1. A grant names one client, mirrored window, input-region revision, and RGA
   document generation.  Only the keyboard owner can receive it.
2. The seed contains the region's characters and their `(EDITOR COUNTER)` ids.
   Phone edits use Together insert/delete operations naming those ids.
3. Operations travel as numbered input items, so ordinary keys, window
   selections, replay, and acknowledgements retain one order.
4. Host application is dynamically marked as grant-owned.  Any unmarked
   buffer change intersecting the region ends the grant before it can be
   mistaken for a phone operation.
5. A non-local phone key first queues all preceding operations, then follows
   them as an ordinary numbered key item.
6. Grant loss freezes the phone's local document as a visible conflict.  It
   is neither replaced by a snapshot nor submitted automatically.

This is a fit for the RGA engine, but not a fit for its existing ownership and
transport bindings.  The next packet is therefore the host grant lifecycle,
using the engine rather than inventing a second positional or key-based edit
format.
