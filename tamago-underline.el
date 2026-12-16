;;; tamago-underline.el --- Optional underlining for Tamago -*- lexical-binding: t; -*-

;; Maintainer: Hiroshi Sakakibara <17156693+realskk@users.noreply.github.com>
;; URL: https://github.com/realskk/tamago-underline
;; Version: 0.1.0
;; Package-Requires: ((emacs "26.1"))
;; Keywords: faces, i18n
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Underline Tamago/ITS compositions using overlays.  This package does
;; not load, modify, or advise Tamago.  Requiring it does not enable it.
;; Enable `tamago-underline-mode' in a buffer, or add
;; `tamago-underline-enable' to `egg-mode-hook'.
;; Uses its-start/its-end and egg-start/egg-end, not the pending-input
;; tracking or private state added by the local FreeBSD patches.

;;; Code:

(defgroup tamago-underline nil
  "Optional underlining for Tamago input and conversion."
  :group 'faces :prefix "tamago-underline-")

(defface tamago-underline '((t (:underline t)))
  "Face added to pending input without replacing major-mode colors."
  :group 'tamago-underline)

(defvar tamago-underline-mode)
(defvar-local tamago-underline--overlays nil)
(defvar-local tamago-underline--tick nil)

(defun tamago-underline--ranges (opening closing)
  "Find complete OPENING/CLOSING property pairs in the widened buffer."
  (let ((position (point-min)) (limit (point-max)) ranges)
    (while (< position limit)
      (let* ((start (text-property-any position limit opening t))
             (beg (and start (next-single-property-change start opening nil limit)))
             (end (and beg (text-property-any beg limit closing t)))
             (next (and beg (text-property-any beg limit opening t))))
        (if (and end (or (null next) (< end next)))
            (progn
              (when (< beg end) (push (cons beg end) ranges))
              (setq position (next-single-property-change end closing nil limit)))
          ;; An incomplete or damaged fence must not underline other text.
          (setq position (or next limit)))))
    (nreverse ranges)))

(defun tamago-underline--clear ()
  "Remove only overlays owned by this package."
  (mapc #'delete-overlay tamago-underline--overlays)
  (setq tamago-underline--overlays nil tamago-underline--tick nil))

(defun tamago-underline-refresh (&optional force)
  "Refresh underlining after text changes, or unconditionally with FORCE.
Scan shared fence properties without consulting Tamago input state.
This also handles multiple compositions and undo in unmodified Tamago."
  (interactive "p")
  (when (and tamago-underline-mode
             (or force (not (equal tamago-underline--tick (buffer-chars-modified-tick)))))
    (save-restriction
      (widen)
      (let ((ranges (append (tamago-underline--ranges 'its-start 'its-end)
                            (tamago-underline--ranges 'egg-start 'egg-end)))
            (unused tamago-underline--overlays) kept)
        (dolist (range ranges)
          (let ((overlay (or (pop unused)
                             (make-overlay (car range) (cdr range) nil t nil))))
            (move-overlay overlay (car range) (cdr range) (current-buffer))
            (overlay-put overlay 'tamago-underline t)
            (overlay-put overlay 'face 'tamago-underline)
            (overlay-put overlay 'evaporate t)
            (push overlay kept)))
        (mapc #'delete-overlay unused)
        (setq tamago-underline--overlays (nreverse kept)
              tamago-underline--tick (buffer-chars-modified-tick))))))

;;;###autoload
(define-minor-mode tamago-underline-mode
  "Underline pending Tamago input in this buffer.
Enabling or disabling this mode never confirms or cancels input.
The mode stays enabled when the input method is off.  Disable it
explicitly to remove its overlays and buffer-local hooks."
  :lighter " TG_" :group 'tamago-underline
  (if tamago-underline-mode
      (progn
        (add-hook 'post-command-hook #'tamago-underline-refresh t t)
        (add-hook 'change-major-mode-hook #'tamago-underline--clear nil t)
        (add-hook 'kill-buffer-hook #'tamago-underline--clear nil t)
        (tamago-underline-refresh t))
    (remove-hook 'post-command-hook #'tamago-underline-refresh t)
    (remove-hook 'change-major-mode-hook #'tamago-underline--clear t)
    (remove-hook 'kill-buffer-hook #'tamago-underline--clear t)
    (tamago-underline--clear)))

;;;###autoload
(defun tamago-underline-enable ()
  "Enable underlining without toggling it; suitable for `egg-mode-hook'."
  (tamago-underline-mode 1))

(provide 'tamago-underline)
;;; tamago-underline.el ends here
