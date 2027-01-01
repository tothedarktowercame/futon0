;;; futon-config.el --- User config for Futon tooling -*- lexical-binding: t; -*-

;;; Commentary:
;; Centralize Futon-related customizations here to avoid scattered overrides.

;;; Code:

;;; Futon 0:

;; This daemon serves both graphical and terminal-client frames.  Keep their
;; keyboards usable while another frame has an active minibuffer/recursive edit.
(setq multiple-terminals-merge-keyboards t)

(add-to-list 'load-path "/home/joe/code/futon0/contrib/")
(add-to-list 'load-path "/home/joe/code/futon0/emacs/")

(add-to-list 'load-path "/home/joe/code/futon3/contrib/")
(add-to-list 'load-path "/home/joe/code/futon3c/emacs/")
(add-to-list 'load-path "/home/joe/code/futon7/holes/")

;; The Mozilla incubator form (futon4a, M-arxana-incubator).  Joe 2026-11-20,
;; after a restart: "the futon4a incubator isn't in my futon auto/hot loads".
;; M-x futon4a-incubator offers to restore the autosaved session.
(add-to-list 'load-path "/home/joe/code/futon4a/lisp/")
(autoload 'futon4a-incubator "futon4a-incubator" nil t)
(autoload 'futon4a-incubator-restore-autosave "futon4a-incubator" nil t)
(autoload 'futon4a-incubator-restore-version "futon4a-incubator" nil t)
(with-eval-after-load 'futon4a-incubator
  ;; the parts the main file does not require itself
  (dolist (f '(futon4a-incubator-frames futon4a-incubator-turns
               futon4a-clip-derivation futon4a-incubator-together))
    (require f nil t)))

;; Sessionista: entity marks and workplan item links in every agent REPL
;; (claude, codex, kimi, zai).  Joe 2026-11-21: "turn on sessionista-mode and
;; add it to my futon config".  Its rule fetch is asynchronous.
(when (require 'futon4a-sessionista nil t)
  (global-sessionista-mode 1))

;; M-x anders-np-mode: phone2's Anders EP player in the mode line; <next> takes
;; a timestamped listening note while it plays.  Joe 2026-12-04: "add it to the
;; futon config ... so I always have it".  Autoloaded, not switched on: the mode
;; opens an ssh connection to phone2 and retries while the phone is away.
(autoload 'anders-np-mode "/home/joe/notes/anders-eps/anders-np" nil t)
(autoload 'anders-np-note "/home/joe/notes/anders-eps/anders-np" nil t)

;; M-x report-futon-bug: one-line bug report with context gathered for you.
(autoload 'report-futon-bug "report-futon-bug" nil t)
(autoload 'futon-bug-feed-attach "report-futon-bug" nil t)
(autoload 'futon-bug-feed-detach "report-futon-bug" nil t)
(autoload 'futon-bug-feed-status "report-futon-bug" nil t)
(autoload 'futon-find-work "arxana-browser-missions" nil t)
;; The attached agent's REPL pocket calls `futon-bug-feed-segment', so load the
;; small subscription layer at startup rather than waiting for the first report.
(require 'report-futon-bug)

;; Stack HUD entry point.
(require 'stack-entry)
(require 'stack-hud)
(setq stack-hud-2-toggle-key "⁂")
(require 'stack-hud-2)

(setq stack-hud-services-detail 'names)

;; APM proof-recovery counts without the HUD render: M-x stack-hud-apm-report.
;; `stack-hud-1' collects the numbers AND renders them into a HUD window, so
;; when the render half misbehaves (window/frame handling differs between GUI,
;; TTY and daemon Emacs) the counts become unreachable even though collecting
;; them still works.  This is the collector half alone.  It lived only in a
;; running Emacs until 2026-09-07 and went away with the restart, which is what
;; this `require' is here to prevent.
(require 'stack-hud-apm-report)

;; Per-session Claude + Codex token burndown (Stack HUD `usage' block + Arxana
;; Browser Sessions headline). See ~/code/algorithms/current-usage-report.md.
(require 'usage-report)
(require 'war-machine)
(require 'pudding-prover)

;; As-needed Agency cleanup: M-x repl-reaper-list / repl-reaper-reap.
(require 'repl-reaper)

;; Human nicknames for agent REPL buffers: M-x agent-nick-set, jump with C-c b.
(require 'agent-nick)

;; LaTeXML WYSIWYG (M-latex-wysiwyg, futon5 paper demo, Caddy /wysiwyg/):
;; M-x latex-wysiwyg-start (reads scopes.json) starts the read/edit WS server
;; on 7079 that the browser page's wss proxy terminates into.  websocket.el is
;; loaded lazily by latex-wysiwyg-start itself.
(require 'latex-wysiwyg)

;; `stack-hud-blocks' is a defcustom whose default already includes `usage'.
;; If a previously-saved value pre-dates that addition, splice the block in
;; after `services' so the HUD picks it up without a customize roundtrip.
(unless (cl-find 'usage stack-hud-blocks
                 :key (lambda (b) (plist-get b :key)))
  (let* ((tail (cdr (cl-member 'services stack-hud-blocks
                               :key (lambda (b) (plist-get b :key)))))
         (head (cl-subseq stack-hud-blocks 0
                          (- (length stack-hud-blocks) (length tail)))))
    (setq stack-hud-blocks
          (append head '((:key usage :enabled t)) tail))))

;; Zoom R4 ingest metadata lives in storage (override here for local tools).
(setenv "ZOOM_SYNC_DEST" "/home/joe/code/storage/zoomr4")
(setenv "ZOOM_SYNC_META_DIR" "/home/joe/code/storage/zoomr4/meta")
(setq arxana-media-index-path "/home/joe/code/storage/zoomr4/meta/zoom_sync_index.json")

;; Stack mini-HUD documentation

(setq my-chatgpt-shell-stack-doc-popup-mode 'buffer)

(require 'futon-hot)
(require 'subr-x)
(require 'futon-buffer-cleaner)
(unless (boundp 'futon-buffer-cleaner-stream-buffer-regexp)
  (load "futon-buffer-cleaner" nil nil))

;; Hot reload defaults (override as needed).
(setq my-chatgpt-shell-hot-reload-files
      '("../futon0/contrib/futon-buffer-cleaner.el"
        "../futon3/contrib/flexiarg.el"
	"../futon3/contrib/aob-chatgpt.el"
        "../futon3c/emacs/agent-chat.el"
        "../futon3c/emacs/agent-follow-mode.el"
        "../futon3c/emacs/agent-mission-control.el"
        "../futon3c/emacs/claude-repl.el"
        "../futon3c/emacs/codex-repl.el"
        "../futon3c/emacs/zai-repl.el"
        "../futon3c/emacs/futon3c-code-blocks.el"
        "../futon3c/emacs/smart-cursor.el"
        "../futon3c/emacs/futon-agency-ws.el"
        "../futon3c/emacs/agent-turn-origin.el"
        "../futon3c/emacs/futon3c-blackboard.el"
        "../futon3c/emacs/session-turn-analysis.el"
        "../futon3c/emacs/kimi-repl.el"
        "../futon3c/emacs/agent-repl-park.el"
        "../futon3c/emacs/futon-url.el"
        "../futon3c/emacs/futon-expensive-grant.el"
        "../futon3c/emacs/claude-repl-bootstrap.el"
        "../futon3c/emacs/claude-repl-jobs.el"
        "../futon3c/emacs/agent-repl-registry.el"
        "../futon3c/emacs/futon-branches.el"
        "../futon3c/emacs/agent-chat-invariants.el"
        "../futon3c/emacs/latex-wysiwyg.el"
        "../futon4/dev/bootstrap.el"
        "../futon4/dev/arxana-article.el"
        "../futon4/dev/arxana-browser-docbook.el"
        "../futon4/dev/arxana-patterns.el"
        "../futon4/dev/arxana-browser-trace.el"
        "../futon4/dev/arxana-browser-core.el"
        "../futon4/dev/arxana-browser-code.el"
        "../futon4/dev/arxana-browser-patterns.el"
        "../futon4/dev/arxana-browser-patterns-hud.el"
        "../futon4/dev/arxana-browser-missions.el"
        "../futon4/dev/arxana-browser-forum.el"
        "../futon4/dev/arxana-browser.el"
        "../futon4/dev/arxana-docbook-core.el"
        "../futon4/dev/arxana-media.el"
        "../futon4/dev/arxana-store.el"
        "../futon4/dev/arxana-docbook.el"
        "../futon4/dev/arxana-docbook-ui.el"
        ;; The ※ prompt; its codes come from futon4/dev/mojira-codes.json (shared with
        ;; code-server Mojira), which mojira-dispatch re-reads at every prompt.
        "../futon4/dev/mojira-dispatch.el"
        "../futon4/dev/arxana-docbook-checkout.el"
        "../futon4/dev/arxana-docbook-remote.el"
        "../futon4/dev/arxana-docbook-toc.el"
        "../futon4/dev/arxana-links.el"
        "../futon4/dev/arxana-org-links.el"
        "../futon4/dev/arxana-relations.el"
        "../futon4/dev/arxana-scholium.el"
        "../futon4/dev/arxana-derivation.el"
        "../futon4/dev/arxana-saving.el"
        "../futon4/dev/arxana-inclusion.el"
        "../futon4/dev/arxana-import.el"
        "../futon4/dev/arxana-articles-export.el"
        "../futon4/dev/arxana-compat.el"
        "../futon4/dev/arxana-ui.el"
        "../futon4/dev/arxana-xtdb-browse.el"
        "../futon4/dev/arxana-lab.el"
        "../futon0/contrib/futon-config.el"
        "../futon0/contrib/loop-lag.el"
        "../futon0/contrib/futon-helper.el"
        "../futon0/contrib/futon-hot.el"
        "../futon0/contrib/hud-service.el"
        "../futon0/contrib/stack-entry.el"
        "../futon0/contrib/stack-hud.el"
        "../futon0/contrib/stack-hud-2.el"
        "../futon0/contrib/stack-hud-apm-report.el"
        "../futon0/contrib/stack-render.el"
        "../futon0/contrib/usage-report.el"
        "../futon0/emacs/joe-hud.el"
        "../futon0/emacs/war-machine.el"
        "../futon7/holes/pudding-prover.el"
	"../futon4/dev/arxana-browser-songs.el"
	"../futon4/dev/arxana-browser-chorus.el"
	"../futon4/dev/arxana-browser-essays.el"
	"../futon4/dev/arxana-browser-essays-compiled.el"
	"../futon4/dev/arxana-browser-essays-wikibooks.el"
	"../futon3c/emacs/mission-mode.el"
	"../futon3c/emacs/session-overview.el"
	"../futon3c/emacs/session-mode.el"
	"../futon3c/emacs/turn-stepper.el"
	"../futon3c/emacs/xiang-trace.el"
	"../futon3c/emacs/xiaoxiang-preview.el"
	"../futon4a/lisp/futon4a-incubator.el"
	"../futon4a/lisp/futon4a-incubator-layers.el"
	"../futon4a/lisp/futon4a-incubator-provenance.el"
	"../futon4a/lisp/futon4a-incubator-editorial.el"
	"../futon4a/lisp/futon4a-incubator-autosave.el"
	"../futon4a/lisp/futon4a-incubator-holes.el"
	"../futon4a/lisp/futon4a-sessionista.el"))

(setq my-chatgpt-shell-hot-reload-include-defaults t)

(my-chatgpt-shell-hot-reload-refresh t)

(add-hook 'my-chatgpt-shell-hot-reload-after-eval-hook
          #'arxana-reload-after-hot-reload)

(add-hook 'my-chatgpt-shell-hot-reload-after-batch-hook
          #'arxana-reload-after-hot-reload-batch)

(futon-buffer-cleaner-enable)

(require 'futon-helper)
(require 'drawbridge-eval)

;; Event-loop lag indicator: mode-line light + `loop-lag-report'.  Retrospective
;; heartbeat that measures how long the Emacs main thread was blocked (e.g. by
;; synchronous Drawbridge/emacsclient calls during turn finalisation).
(require 'loop-lag)
(loop-lag-mode 1)

;; Memory pressure: gcmh raises gc-cons-threshold to its *high* value during
;; activity, so on a shared 30GB box (Firefox ~15GB + JVM ~5GB) the Emacs heap
;; balloons toward ~2GB precisely during long agent turns and gets swapped —
;; then faulting those pages back in (GC, process filters) is the multi-second
;; stall loop-lag reports.  Cap the active-burst threshold so bursts stay
;; bounded while GC still mostly stays out of the typing path.
(with-eval-after-load 'gcmh
  (setq gcmh-high-cons-threshold (* 256 1024 1024)))
(when (boundp 'gcmh-high-cons-threshold)
  (setq gcmh-high-cons-threshold (* 256 1024 1024)))

;;; Futon 3:

(require 'flexiarg)

;;; Futon 3c:

(require 'agent-chat)
(require 'agent-follow-mode)
(require 'agent-mission-control)
(require 'claude-repl)
(require 'codex-repl)
(require 'zai-repl) ; M-x zai-repl-attach-agent for existing Agency agents.
(require 'futon3c-code-blocks)
(require 'smart-cursor)
(require 'futon-branches)
(require 'mission-mode)   ; live mission scope view (M-x mission-mode) — donor for session-mode
(require 'session-overview)   ; live session weak-scope view (M-x session-overview)
(require 'session-mode)       ; deterministic NNexus markup of the live buffer (M-x session-mode)
(require 'turn-stepper)       ; 象 stepper side window (M-x turn-stepper in a REPL buffer)
(require 'xiang-trace)        ; 象 lifecycle trace; violations show beside the 象 lighter
(require 'giraffe-reread-modeline) ; 颈 Giraffe reread queue in the modeline
(giraffe-reread-modeline-mode 1)
(require 'circus-modeline)    ; 驴象狗馬猴颈 in one block; replaces the 象 lighter and 颈 segment
(circus-modeline-mode 1)
(require 'xiaoxiang-preview)  ; 小象 draft preview (M-x xiaoxiang-preview)
(require 'futon-expensive-grant) ; M-x futon-grant-expensive / futon-revoke-expensive (E-expensive-model-grant)

;; Shared Agency WS observer (single socket, one ordered reader): HUD +
;; completion bubbles + park-ready fast-path.  Connects as the `emacs-hud'
;; observer (broadcast-only, not an invocable agent — see
;; futon3c/holes/excursions/E-agency-ws-cutover.md).  Guarded so a missing
;; server or websocket package at init never aborts the rest of this config;
;; the connector's own reconnect timer handles a not-yet-up :7070.
(require 'futon-agency-ws)
(with-demoted-errors "futon-agency-ws enable: %S"
  (futon-agency-hud-enable))

;; E-park-delivery-losses finding 0: install the park-resume poller
;; (claude-repl-park) + jobs visibility (claude-repl-jobs) at startup, so an
;; Emacs restart cannot silently disable them and parked resumes never rot in
;; the ready-inbox.  Placement chosen by Joe 2026-07-14.  (futon3c/emacs is
;; already on load-path above; claude-repl is required in the Futon 3c block.)
(require 'claude-repl-bootstrap)

;;; Futon 4:

;; Stack/Arxana frame naming (used by sway rules).
(setq my-chatgpt-shell-stack-frame-name "Stack HUD")
(setq my-chatgpt-shell-stack-frame-fullscreen nil)

(setq arxana-patterns-frame-name "Arxana")
(setq arxana-patterns-frame-fullscreen nil)

;; Lab browser root (keeps lab views working across frames).
(setq arxana-lab-root "/home/joe/code/storage/lab")

;; Piper TTS defaults for transcript_commentary.py.
(setenv "PIPER_MODEL" "/home/joe/code/tts/voices/en_GB-semaine-medium.onnx")
(setenv "PIPER_CONFIG" "/home/joe/code/tts/voices/en_GB-semaine-medium.onnx.json")

;;; Set up Futon4

(let* ((raw-base (or (getenv "FUTON4_BASE_URL")
                     "http://localhost:7071/api/alpha"))
       (base (replace-regexp-in-string "/+$" "" raw-base)))
  (setq futon4-base-url
        (cond
         ((string-match-p "/api/alpha\\'" base) base)
         ((string-match-p "/api\\'" base) (concat base "/alpha"))
         (t (concat base "/api/alpha")))))
(setq futon4-enable-sync t)
(setq arxana-store-default-penholder
      (or (getenv "FUTON4_PENHOLDER")
          (getenv "FUTON1A_COMPAT_PENHOLDER")
          "api"))

(load-file "~/code/futon4/dev/bootstrap.el")
(arxana-load)

;; Reazon-backed window/data invariants are OPT-IN (M-x arxana-window-constraints-mode),
;; like loop-lag-mode.  Left OFF by default (2026-07-02): forcing them on ran
;; arxana-ui-refresh's Reazon validation on every *global*
;; window-configuration-change — a logic query per window change — causing
;; multi-second redisplay freezes even when Arxana wasn't in use.  Keep the
;; strict failure-action preference for when the mode IS turned on.
(setq arxana-window-constraints-failure-action 'error
      arxana-data-constraints-failure-action 'error)

(setq arxana-lab-futon1-server "http://localhost:7071/api/alpha")
(setq arxana-evidence-server   "http://localhost:7071/api/alpha")

;; ※ is the Mojira prompt (futon4/dev/mojira-dispatch.el, codes in
;; mojira-codes.json); Arxana home is its code "a".  Until 2026-11-21 this line
;; bound ※ to arxana-browser-home and, loaded last, hid ※ m p (Joe 2026-11-21).
(when (require 'mojira-dispatch nil t)
  (global-set-key (kbd "※") #'mojira-dispatch))

(provide 'futon-config)

;;; futon-config.el ends here
