;;; -*- lexical-binding: t; -*-
;;; texlike.el --- TeX-like editing in other major modes

;; Copyright (C) 2026 Paul D. Nelson
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; `texlike-mode' combines AUCTeX's LaTeX abbrevs, dynexp, and tex-parens
;; without changing the buffer's major mode.  Bind the mode command or
;; enable it in selected buffers; it installs no global bindings.

;;; Code:

(require 'abbrev)

(defvar LaTeX-mode-abbrev-table)
(defvar tex-parens-mode)
(declare-function tex-parens-mode "tex-parens" (&optional arg))

(defvar-local texlike--saved-state nil)

;;;###autoload
(define-minor-mode texlike-mode
  "Use LaTeX abbrevs, dynexp, and TeX structural editing in this buffer."
  :lighter " TeXlike"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "SPC") #'dynexp-space)
            (define-key map (kbd "TAB") #'dynexp-next)
            map)
  (if texlike-mode
      (progn
        (require 'latex)
        (require 'dynexp)
        (require 'tex-parens)
        (unless texlike--saved-state
          (setq texlike--saved-state
                (list local-abbrev-table abbrev-mode tex-parens-mode))
          (let ((table (make-abbrev-table)))
            (abbrev-table-put table :parents
                              (delq nil (list local-abbrev-table
                                              LaTeX-mode-abbrev-table)))
            (setq-local local-abbrev-table table)))
        (abbrev-mode 1)
        (tex-parens-mode 1))
    (when texlike--saved-state
      (pcase-let ((`(,table ,abbrev ,parens) texlike--saved-state))
        (setq-local local-abbrev-table table)
        (abbrev-mode (if abbrev 1 -1))
        (tex-parens-mode (if parens 1 -1)))
      (setq texlike--saved-state nil))))

(provide 'texlike)
;;; texlike.el ends here
