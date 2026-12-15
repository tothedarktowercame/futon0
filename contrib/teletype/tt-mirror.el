;;; tt-mirror.el --- Compatibility loader for tt-mirror  -*- lexical-binding: t -*-

;; New hosts should load `tt-mirror-host.el'; phone terminals should load
;; `tt-mirror-terminal.el', which contains no host server or snapshot code.

;;; Code:

(let ((directory (file-name-directory (or load-file-name buffer-file-name))))
  (load (expand-file-name "tt-mirror-model.el" directory) nil nil)
  (load (expand-file-name "tt-mirror-native-frame.el" directory) nil nil)
  (load (expand-file-name "tt-mirror-host.el" directory) nil nil)
  (load (expand-file-name "tt-mirror-terminal.el" directory) nil nil))

(provide 'tt-mirror)

;;; tt-mirror.el ends here
