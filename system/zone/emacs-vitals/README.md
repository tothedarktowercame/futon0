# emacs-vitals

Every 2 minutes a systemd user timer samples the desk Emacs (`emacs-graph.service`,
server `server`) and appends one row to `~/storage/emacs-vitals/YYYY-MM.tsv`.

Why: on 2027-01-01, after 18 days up, that Emacs spent 1.5-1.7 s in each garbage
collection, held 3 GB, and made the phone mirror crawl. Nothing had recorded the
decline: loop-lag keeps its stalls in memory only, and the crash handler fires only
when Emacs dies. This probe runs outside Emacs, so an Emacs that stops answering
is recorded too (`answer_s` = `none`).

Columns: answer time of a trivial eval, RSS, CPU share, collections and mean pause
since the last row, allocation rate (approximate), buffers and their size, processes,
timers, frames, loop-lag stalls since the last row and the worst of them.

Warnings go once per crossing to Emacs's `*Warnings*` and the journal:
answer time >= 2 s or no answer, mean GC pause >= 0.5 s over the last 6 rows
(about 12 minutes; one slow collection alone does not warn), RSS >= 2 GB.

    emacs-vitals --report 30      # last 30 rows
    journalctl --user -u emacs-vitals

Install (done 2027-01-01):

    cp ../user-units/emacs-vitals.{service,timer} ~/.config/systemd/user/
    systemctl --user daemon-reload && systemctl --user enable --now emacs-vitals.timer
