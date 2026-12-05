# Links between a phone and the Emacs on zone

When the working machine is a phone (Termux on Android) and Emacs runs on zone,
`xdg-open` does not apply. These three scripts do the same job over the
phone's reverse tunnel (`phone1` = port 2222, `phone2` = port 2223 in
`~/.ssh/config`; Termux `sshd` must be running on the phone).

| Script | Runs on | What it does |
|---|---|---|
| `termux-url-opener` | phone, installed as `~/bin/termux-url-opener` | Termux runs it when a link is shared to Termux. It sends the link to zone. |
| `open-in-zone-emacs` | zone | Opens the link in the running Emacs, in another window. |
| `open-on-phone` | zone | Opens an http(s) address in the phone's browser (`termux-open-url`). |

Links `open-in-zone-emacs` takes: `arxana://…`, `docbook://…`, `wm-r://R5`
(the War Machine checklist Org file at that row), `/abs/path` or
`file:///abs/path`, optionally followed by `#text-to-search-for`. Anything
else is refused (exit 2) with a message in the echo area.

Install on a phone: `scp termux-url-opener phone2:bin/termux-url-opener`.

Limits:
- A web page cannot start this by itself on Android; use the share menu
  (Share → Termux), or run `~/bin/termux-url-opener LINK` in Termux.
- The buffer opens in whichever frame the Emacs server has selected, which may
  not be the frame in front of you.
- `open-on-phone` only helps for addresses the phone can reach itself.

A shared web address may carry a link for Emacs after `#emacs=`, for example
`https://zone.hyperreal.enterprises/wip/cascade-live.html#emacs=wm-r://R5`.
Sharing that page to Termux opens `wm-r://R5` in Emacs. A browser shares the
page's own address, so this is how a page hands Emacs a link.
