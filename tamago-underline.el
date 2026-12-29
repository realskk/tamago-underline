;;; tamago-underline.el --- Optional underlining for Tamago -*- lexical-binding: t; -*-

;; Maintainer: Hiroshi Sakakibara <17156693+realskk@users.noreply.github.com>
;; URL: https://github.com/realskk/tamago-underline
;; Version: 0.1.1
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

;; Keep the start of each property run, including unmatched fences.  Markers
;; track edits before a composition without scanning the intervening text.
(defvar-local tamago-underline--index nil)
(defvar-local tamago-underline--changes nil)

(defun tamago-underline--changed (beg end _old)
  "Record BEG through END until the command has finished editing properties."
  (let ((last (car tamago-underline--changes)))
    (if (and last (<= beg (1+ (cdr last))) (>= end (1- (car last))))
        (progn
          (when (< beg (car last)) (set-marker (car last) beg))
          (when (> end (cdr last)) (set-marker (cdr last) end)))
      (push (cons (copy-marker beg) (copy-marker end t))
            tamago-underline--changes))))

(defun tamago-underline--update (property full)
  "Reindex PROPERTY in edited intervals, or everywhere when FULL."
  (let ((old (alist-get property tamago-underline--index)) positions)
    (unless full
      (dolist (m old)
        (let ((p (marker-position m)))
          (when (and (< p (point-max)) (eq t (get-text-property p property))
                     (or (= p (point-min)) (not (eq t (get-text-property (1- p) property)))))
            (push p positions)))))
    (dolist (span (if full (list (cons (point-min) (point-max)))
                    tamago-underline--changes))
      ;; A split or merge can create a run just beyond the edited text.
      (let ((p (max (point-min) (1- (car span))))
            (limit (min (point-max) (1+ (cdr span)))))
        (while (and (< p limit) (setq p (text-property-any p limit property t)))
          (push (previous-single-property-change (1+ p) property nil (point-min))
                positions)
          (setq p (next-single-property-change p property nil limit)))))
    (mapc (lambda (m) (set-marker m nil)) old)
    (setf (alist-get property tamago-underline--index)
          (mapcar #'copy-marker (sort (delete-dups positions) #'<)))))

(defun tamago-underline--ranges (opening closing)
  "Pair indexed OPENING and CLOSING runs, skipping broken fences."
  (let ((starts (alist-get opening tamago-underline--index))
        (ends (alist-get closing tamago-underline--index))
        (cursor (point-min)) ranges)
    (while starts
      (let ((beg (next-single-property-change (pop starts) opening nil (point-max))))
        (when (> beg cursor)
          (while (and ends (< (car ends) beg)) (pop ends))
          ;; A damaged closing run may already cover BEG.
          (when (and ends (not (eq t (get-text-property beg closing)))
                     (or (null starts) (< (car ends) (car starts))))
            (let ((end (marker-position (pop ends))))
              (push (cons beg end) ranges)
              (setq cursor (next-single-property-change end closing nil (point-max))))))))
    (nreverse ranges)))

(defun tamago-underline--forget-changes ()
  (dolist (pair tamago-underline--changes)
    (set-marker (car pair) nil)
    (set-marker (cdr pair) nil))
  (setq tamago-underline--changes nil))

(defun tamago-underline--clear ()
  "Remove only overlays owned by this package."
  (tamago-underline--forget-changes)
  (dolist (entry tamago-underline--index)
    (mapc (lambda (m) (set-marker m nil)) (cdr entry)))
  (setq tamago-underline--index nil)
  (mapc #'delete-overlay tamago-underline--overlays)
  (setq tamago-underline--overlays nil tamago-underline--tick nil))

(defun tamago-underline-refresh (&optional force)
  "Refresh underlining after text changes, or unconditionally with FORCE.
Scan shared fence properties without consulting Tamago input state.
This also handles multiple compositions and undo in unmodified Tamago."
  (interactive "p")
  (when (and tamago-underline-mode
             (or force tamago-underline--changes
                 (not (equal tamago-underline--tick (buffer-chars-modified-tick)))))
    (save-restriction
      (widen)
      (dolist (prop '(its-start its-end egg-start egg-end))
        (tamago-underline--update prop (or force (null tamago-underline--changes))))
      (tamago-underline--forget-changes)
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
        (add-hook 'after-change-functions #'tamago-underline--changed nil t)
        (add-hook 'post-command-hook #'tamago-underline-refresh t t)
        (add-hook 'change-major-mode-hook #'tamago-underline--clear nil t)
        (add-hook 'kill-buffer-hook #'tamago-underline--clear nil t)
        (tamago-underline-refresh t))
    (remove-hook 'after-change-functions #'tamago-underline--changed t)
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
