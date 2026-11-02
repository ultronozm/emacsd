;;; -*- lexical-binding: t; -*-

(setopt use-package-compute-statistics t)
(setopt use-package-verbose t)
(setopt use-package-minimum-reported-time 0.1)

;;; profile

(defconst cfg-profile
  (cond
   ((and (eq system-type 'gnu/linux) (not (display-graphic-p))) 'cfg-lean)
   ;; or match hostnames explicitly:
   ;; ((member (system-name) '("vm-hostname")) 'vm-lean)
   (t 'cfg-full)))

(defconst cfg-lean (eq cfg-profile 'cfg-lean))
(defconst cfg-full (eq cfg-profile 'cfg-full))

(defmacro use-package-full (name &rest args)
  (declare (indent defun))
  `(when cfg-full
     (use-package ,name ,@args)))

;; disable customization interface
(setq custom-file (locate-user-emacs-file "init-custom.el"))

(let ((file (locate-user-emacs-file "init-patches.el")))
  (when (file-exists-p file)
    (load file)))

(load (locate-user-emacs-file "init-settings.el"))

;;; optional settings defaults

(defvar my-doit-dir nil
  "Directory containing the org GTD files, or nil when not configured.
When nil, the org agenda/capture/refile wiring quietly disables.")

(defvar my-face-heights nil
  "Face height alist used by `czm-set-face-heights'.")

(defvar my-copilot-bind-grave-key nil
  "Non-nil means bind grave to accept Copilot completions.

This is a machine-local setting from init-settings.el.")

(defun my-setting-string (sym)
  "Return SYM value when it is a non-empty string, else nil."
  (let ((val (and (boundp sym) (symbol-value sym))))
    (and (stringp val) (> (length val) 0) val)))

(defun my-doit-file (file)
  "Return the absolute path to FILE in `my-doit-dir', or nil if unset."
  (when-let* ((dir (my-setting-string 'my-doit-dir)))
    (expand-file-name file dir)))

(defun my-doit-files (files)
  "Return absolute paths to FILES in `my-doit-dir', omitting them if unset."
  (delq nil (mapcar #'my-doit-file files)))

(defun my-current-log-file ()
  "Return the configured log file for the current date."
  (when-let* ((file (my-doit-file "log-%Y.org")))
    (expand-file-name (format-time-string file))))

(defun my/getenv (name)
  "Return environment variable NAME from Emacs or the login shell.

Prefer the current Emacs environment.  Fall back to
`exec-path-from-shell-getenv' when available."
  (or (getenv name)
      (when (fboundp 'exec-path-from-shell-getenv)
        (exec-path-from-shell-getenv name))))

(defun my/maybe-set-preview-master-local ()
  "Set local `TeX-master' from `my-preview-master' when enabled."
  (interactive)
  (when (bound-and-true-p my-preview-master)
    (setq-local TeX-master my-preview-master)))

(when (string-equal system-type "darwin")
  (setq ns-command-modifier nil)
  (setq ns-right-control-modifier 'super)
  (setq ns-function-modifier 'hyper)
  (setq ns-right-option-modifier 'super))

(when (string-equal system-type "windows-nt")
  (setq w32-lwindow-modifier 'super)
  (setq w32-apps-modifier 'hyper)
  (w32-register-hot-key [s-])
  (w32-register-hot-key [s]))

;;; core commands

(defun my-other-window-backward ()
  "Select the previous window."
  (interactive)
  (other-window -1))

(defun mark-inner ()
  "Mark interior of the current list."
  (interactive)
  (condition-case nil
      (progn
        (backward-up-list)
        (down-list)
        (set-mark (point))
        (up-list)
        (backward-down-list))
    (error (message "No inner list found."))))

(defun beginning-of-list ()
  "Move to the beginning of the current list.
Pushes a mark at the starting position."
  (interactive)
  (let ((origin (point))
        (last (point))
        (continue t))
    (while continue
      (condition-case nil
          (progn
            (backward-sexp)
            (when (>= (point) last)
              (setq continue nil)))
        (scan-error
         (setq continue nil)))
      (setq last (point)))
    (unless (= origin (point))
      (push-mark origin t))))

(defun end-of-list ()
  "Move to the end of the current list.
Pushes a mark at the starting position."
  (interactive)
  (let ((origin (point))
        (last (point))
        (continue t))
    (while continue
      (condition-case nil
          (progn
            (forward-sexp)
            (when (<= (point) last)
              (setq continue nil)))
        (scan-error
         (setq continue nil)))
      (setq last (point)))
    (unless (= origin (point))
      (push-mark origin t))))

(defun kill-to-end-of-list ()
  "Kill text between point and end of current list."
  (interactive)
  (let ((end (save-excursion (end-of-list) (point))))
    (kill-region (point) end)))

(defun kill-to-beginning-of-list ()
  "Kill text between point and beginning of current list."
  (interactive)
  (let ((beginning (save-excursion (beginning-of-list) (point))))
    (kill-region beginning (point))))

(defun backward-down-list ()
  "Move backward down a list."
  (interactive)
  (down-list -1))

(defun foldout-exit-fold-without-hiding ()
  (interactive)
  (foldout-exit-fold -1))

(when cfg-full
  (defun czm-find-math-document ()
    "Find a file in the math documents folder."
    (interactive)
    (require 'project)
    (let* ((root (file-name-as-directory (expand-file-name my-math-folder)))
           (project (or (project-current nil root)
                        (cons 'transient root))))
      (project-find-file-in nil (list root) project))))

(defun my-slugify (string)
  "Convert STRING to a slug, omitting common short words.
Treat runs of whitespace and dashes as a single separator."
  (let* ((words
          (split-string
           (downcase
            (replace-regexp-in-string
             "[^[:alnum:][:space:]-]" "" string))
           "[[:space:]-]+" t))
         (filtered
          (seq-remove
           (lambda (word)
             (member word '("a" "an" "the" "and" "or" "of"
                            "in" "on" "at" "to" "for" "by")))
           words)))
    (string-join (or filtered words) "-")))

(defun my-slugify-region (beg end)
  "Replace the region from BEG to END with a slug."
  (interactive "*r")
  (let ((slug (my-slugify
               (buffer-substring-no-properties beg end))))
    (delete-region beg end)
    (goto-char beg)
    (insert slug)))

(defun czm-create-scratch-file (dir extension &optional setup-fn name)
  "Create a new temporary file in DIR with EXTENSION.
Optionally run SETUP-FN after creating the file.
Use NAME in the filename instead of \"scratch\" when non-nil."
  (let* ((dir (file-name-as-directory dir))
         (filename (concat (format-time-string "%Y%m%dT%H%M%S--")
                           (or name "scratch") "." extension))
         (filepath (expand-file-name filename dir)))
    (unless (file-directory-p dir)
      (make-directory dir t))
    (find-file filepath)
    (save-buffer)
    (when setup-fn (funcall setup-fn))))

(defun czm-create-scratch-org (&optional prefix)
  "Create new scratch org buffer.
With PREFIX, prompt for a title and use its slug in the filename."
  (interactive "P")
  (let ((title (and prefix (read-string "Title: "))))
    (czm-create-scratch-file
     my-scratch-org-dir "org"
     (when title
       (lambda ()
         (goto-char (point-min))
         (insert "#+title: " title "\n\n")
         (save-buffer)))
     (and title (my-slugify title)))))

(defun czm-create-scratch-markdown (&optional prefix)
  "Create new scratch markdown buffer.
With PREFIX, prompt for a title and use its slug in the filename."
  (interactive "P")
  (let ((title (and prefix (read-string "Title: "))))
    (czm-create-scratch-file
     my-scratch-markdown-dir "md"
     (when title
       (lambda ()
         (goto-char (point-min))
         (insert "# " title "\n\n")
         (save-buffer)))
     (and title (my-slugify title)))))

(defun czm-create-scratch-tex (&optional prefix)
  "Create new scratch LaTeX buffer.
With PREFIX, prompt for a title, add it and a \\maketitle command to
the document, and use `my-slugify' of the title in the filename."
  (interactive "P")
  (let ((title (and prefix (read-string "Title: "))))
    (czm-create-scratch-file
     my-scratch-tex-dir "tex"
     (when title
       (lambda ()
         (save-excursion
           (goto-char (point-min))
           (search-forward "\\begin{document}")
           (beginning-of-line)
           (insert "\\title{" title "}\n")
           (forward-line 1)
           (insert "\\maketitle\n"))
         (save-buffer)))
     (and title (my-slugify title)))))

(defun czm-create-scratch-sage ()
  "Create new scratch sage file."
  (interactive)
  (czm-create-scratch-file my-scratch-sage-dir "sage"))

(defun czm-tmp-buffer-tex ()
  "Create new temporary LaTeX buffer."
  (interactive)
  (let ((buf (generate-new-buffer "*tmp-tex*")))
    (switch-to-buffer buf)
    (when (fboundp 'TeX-mode)
      (LaTeX-mode)
      (my/maybe-set-preview-master-local))))

(defvar czm--modus-vivendi-tinted-active nil)

(defun czm-set-face-heights ()
  "Set the heights of various faces."
  (pcase-dolist
      (`(,face . ,height)
       my-face-heights)
    (set-face-attribute face nil :height height)))

(defun czm-toggle-dark-mode ()
  "Toggle between light and dark modes.
In dark mode:
- Uses modus-vivendi-tinted theme
- Enables dark mode for PDF viewing
In light mode:
- Uses default Emacs theme
- Disables dark mode for PDF viewing"
  (interactive)
  (if czm--modus-vivendi-tinted-active
      (progn
        (disable-theme 'modus-vivendi-tinted)
        (when (fboundp #'global-pdf-view-midnight-minor-mode)
          (global-pdf-view-midnight-minor-mode -1))
        (setq czm--modus-vivendi-tinted-active nil))
    (disable-theme 'modus-vivendi-tinted)
    (load-theme 'modus-vivendi-tinted t)
    (when (fboundp #'global-pdf-view-midnight-minor-mode)
      (global-pdf-view-midnight-minor-mode 1))
    (setq czm--modus-vivendi-tinted-active t))
  (czm-set-face-heights))

(when cfg-full
  (czm-set-face-heights))

(add-hook 'modus-themes-post-load-hook #'czm-set-face-heights)

(defun my/eval-expression-and-copy (exp &optional insert-value no-truncate char-print-limit copy-to-kill-ring)
  "Like `eval-expression', but with C-u C-u copies result to kill ring.
When called with a prefix argument of 16 (interactively, C-u C-u),
the result is copied to the kill ring in addition to being displayed.
All other prefix arguments work as in `eval-expression'."
  (interactive
   (let* ((prefix-arg current-prefix-arg)
          (copy-p (equal prefix-arg '(16)))
          ;; If copying, pass nil as prefix to eval-expression logic
          (current-prefix-arg (if copy-p nil prefix-arg))
          (args (cons (read--expression "Eval: ")
                      (eval-expression-get-print-arguments current-prefix-arg))))
     (append args (list copy-p))))
  
  (let ((result (eval-expression exp insert-value no-truncate char-print-limit)))
    (when copy-to-kill-ring
      (let ((result-str (with-temp-buffer
                          (prin1 result (current-buffer))
                          (buffer-string))))
        (kill-new result-str)
        (message "Result copied to kill ring: %s" result-str)))
    result))

(defun my/latex-region-to-zulip (beg end)
  "Copy the region from BEG to END as Zulip math to the kill ring.
Convert $...$ to $$...$$ and equation* environments to fenced math
blocks.  Convert paired LaTeX double quotes to ordinary double quotes.
Preserve escaped dollars and existing double dollars.
Leave the source buffer unchanged.  Select complete math expressions."
  (interactive "r")
  (require 'subr-x)
  (let ((text (buffer-substring-no-properties beg end)))
    (kill-new
     (with-temp-buffer
       (insert text)
       (goto-char (point-min))
       ;; Convert paired quotes before introducing Markdown backtick fences.
       ;; Leave unpaired apostrophes, such as mathematical primes, alone.
       (while (re-search-forward "``\\(\\(?:.\\|\n\\)*?\\)''" nil t)
         (replace-match "\"\\1\"" t))
       (goto-char (point-min))
       ;; Consume escaped characters together, so \\$ is not a delimiter.
       (while (re-search-forward
               "\\\\begin{equation\\*}\\|\\\\.\\|\\$+" nil t)
         (let ((token (match-string 0))
               (start (match-beginning 0)))
           (cond
            ((equal token "\\begin{equation*}")
             (let ((body-start (point)))
               (unless (search-forward "\\end{equation*}" nil t)
                 (user-error "Region contains an unclosed equation* environment"))
               (let ((body (string-trim
                            (buffer-substring-no-properties
                             body-start (match-beginning 0)))))
                 (delete-region start (point))
                 ;; Fences must be on their own lines, without indentation.
                 (when (string-blank-p
                        (buffer-substring (line-beginning-position) (point)))
                   (delete-region (line-beginning-position) (point)))
                 (unless (bolp) (insert "\n"))
                 (insert "```math\n" body "\n```")
                 (unless (eolp) (insert "\n")))))
            ((equal token "$")
             (replace-match "$$" t t)))))
       (buffer-string))))
  (message "Copied region as Zulip math"))

(defun fill-previous-paragraph ()
  "Fill the previous paragraph."
  (interactive)
  (save-excursion
    (forward-line -1)
    (fill-paragraph)))

(defun ediff-current-kill ()
  "Run Ediff between the current buffer (or its active region) and the clipboard.

If a region is active, the command first creates an indirect buffer that is
narrowed to that region; otherwise the whole buffer is used.  A new tab is then
opened, its frame is split vertically, and the clipboard contents are inserted
into a temporary buffer in the right window.  Both buffers share the same major
mode as the original.

Ediff is started on the two buffers and, when the Ediff session ends, all
temporary artifacts—the indirect buffer (if any), the clipboard buffer, and the
tab—are cleaned up automatically."
  (interactive)
  (let* ((original-buffer (current-buffer))
         (original-mode   major-mode)
         (clipboard-contents (current-kill 0))
         (region-active  (use-region-p))
         (region-beg     (when region-active (region-beginning)))
         (region-end     (when region-active (region-end)))
         (indirect-buffer (when region-active
                            (deactivate-mark)
                            (make-indirect-buffer
                             original-buffer
                             (generate-new-buffer-name
                              (concat (buffer-name) "-region"))
                             t)))
         (source-buffer  (or indirect-buffer original-buffer))
         (clip-buffer    (generate-new-buffer "*clipboard-compare*")))
    (tab-new)
    (when indirect-buffer
      (switch-to-buffer indirect-buffer)
      (narrow-to-region region-beg region-end))
    (delete-other-windows)
    (let ((right-window (split-window-right)))
      (with-selected-window right-window
        (switch-to-buffer clip-buffer)
        (insert clipboard-contents)
        (funcall original-mode))
      (let ((ediff-buf
             (ediff-buffers source-buffer clip-buffer))
            (cleanup
             (lambda ()
               (ediff-cleanup-mess)
               (when indirect-buffer (kill-buffer indirect-buffer))
               (tab-bar-close-tab))))
        (with-current-buffer ediff-buf
          (add-hook 'ediff-quit-hook cleanup nil t))))))

(defun diff-current-kill (&optional switches arg)
  "Unified diff between the current buffer/region and the clipboard.

• No prefix → run silently with \"-u\".  
• One C-u   → choose diff‑mode (still silent).  
• Two C-u   → additionally prompt for extra switches.

The patch shows the *current buffer’s file* as the OLD side (---) and
the clipboard as the NEW side (+++) so that
`diff-apply-hunk` (C‑c C‑a) can apply the change directly."
  (interactive
   (let ((arg current-prefix-arg))
     (list (and (>= (prefix-numeric-value (or arg 0)) 16)
                (read-from-minibuffer "Extra diff switches: "
                                      nil nil nil 'diff-switches-history))
           arg)))
  ;; ───────────────────────────────── gather input ─────────────────────────
  (let* ((orig-buf   (current-buffer))
         (file-name  (or (buffer-file-name orig-buf)
                         (user-error "Buffer isn’t visiting a file")))
         (regionp    (use-region-p))
         (src-buf    (if regionp
                         (let ((ib (make-indirect-buffer
                                    orig-buf
                                    (generate-new-buffer-name
                                     (concat (buffer-name) "-region"))
                                    t)))
                           (deactivate-mark)
                           (with-current-buffer ib
                             (narrow-to-region (region-beginning)
                                               (region-end)))
                           ib)
                       orig-buf))
         (clip-file  (make-temp-file "diff-current-kill-clip-"))
         (src-file   (make-temp-file "diff-current-kill-src-"))
         ;; first label = first file (old)   second label = second file (new)
         (labels     (list "--label" file-name "--label" "clipboard"))
         (switches   (append '("-u") labels (when switches (list switches)))))
    (unwind-protect
        (progn
          ;; write temp files ------------------------------------------------
          (with-temp-file clip-file (insert (current-kill 0)))
          (with-current-buffer src-buf
            (write-region (point-min) (point-max) src-file nil 'silent))
          ;; run diff --------------------------------------------------------
          (let* ((ret (diff src-file clip-file switches 'noasync))
                 (diff-buf (if (windowp ret) (window-buffer ret) ret)))
            ;; `diff` already enabled diff-mode; just add mapping so C‑c C‑a
            ;; knows where to patch without asking.
            (with-current-buffer diff-buf
              (setq-local diff-remembered-files-alist
                          (list (cons (list file-name "clipboard")
                                      file-name))))
            (pop-to-buffer diff-buf)))
      ;; cleanup ------------------------------------------------------------
      (delete-file clip-file) (delete-file src-file)
      (when (and regionp (buffer-live-p src-buf))
        (kill-buffer src-buf)))))

(defun clipboard-compare (&optional arg)
  "Compare the clipboard with the current buffer (or its active region).

No prefix ARG  →  call `ediff-current-kill` (side‑by‑side Ediff).

Any prefix ARG →  call `diff-current-kill`.
                  *One* C‑u shows the diff with default switches;
                  *two* C‑u’s lets `diff-current-kill` prompt for extra switches,
                  because the raw prefix it receives is (16)."
  (interactive "P")
  (if arg
      (let ((current-prefix-arg arg))      ; forward the exact prefix
        (call-interactively #'diff-current-kill))
    (ediff-current-kill)))

(defun my/save-clipboard-to-kill-ring ()
  "Save current system clipboard to kill ring without yanking."
  (interactive)
  (when-let* ((text (gui-get-selection 'CLIPBOARD)))
    (kill-new text)
    (message "Clipboard saved to kill ring")))

(defun my-reload-elisp-dir (dir &optional hard)
  "Reload all .el files in DIR.
With prefix arg HARD (\\[universal-argument]), unload features first."
  (interactive "DDirectory: \nP")
  (let* ((files (directory-files dir t "\\.el\\'"))
         ;; Skip dotfiles (.dir-locals.el, .#lock files), generated
         ;; autoload/loaddefs/package descriptor files, and flymake temps.
         (files (seq-remove
                 (lambda (f)
                   (string-match-p
                    (rx (or (seq bos (or "." "flymake_"))
                            (seq (or "-autoloads" "-loaddefs" "-pkg")
                                 ".el" eos)))
                    (file-name-nondirectory f)))
                 files))
         (features
          (delete-dups
           (apply #'append
                  (mapcar
                   (lambda (file)
                     (with-temp-buffer
                       (insert-file-contents file)
                       (let (out)
                         (goto-char (point-min))
                         (while (re-search-forward "^(provide '\\([^)\n]+\\))" nil t)
                           (push (intern (match-string 1)) out))
                         out)))
                   files)))))
    (when hard
      (dolist (feat features)
        (ignore-errors (unload-feature feat t))))
    (let ((load-prefer-newer t))
      (dolist (f files)
        (load (file-name-sans-extension f) nil 'nomessage)))
    (message "Reloaded %d files from %s%s"
             (length files) dir (if hard " (hard)" ""))))

(defun copy-file-name-line-number-at-point (&optional absolute)
  "Copy the file name and line number at point to the kill ring.
The format is FILE:LINE, e.g. \"foo.el:42\".

By default, use a project-relative path if the file belongs to a
project, otherwise a plain file name.  With a prefix argument ABSOLUTE,
use the absolute path instead."
  (interactive "P")
  (let* ((file (or (buffer-file-name)
                   (user-error "Buffer is not visiting a file")))
         (line (line-number-at-pos))
         (name (cond
                (absolute file)
                ((and (fboundp 'project-current)
                      (project-current))
                 (file-relative-name file (project-root (project-current))))
                (t (file-name-nondirectory file)))))
    (kill-new (format "%s:%d" name line))
    (message "%s:%d" name line)))

;;; keymaps

(defvar-keymap my-window-map
  :doc "Window and buffer keymap."
  "h" #'windmove-left
  "j" #'windmove-down
  "k" #'windmove-up
  "l" #'windmove-right
  "0" #'delete-window
  "1" #'delete-other-windows
  "2" #'split-window-below
  "3" #'split-window-right
  "-" #'shrink-window-if-larger-than-buffer
  "=" #'balance-windows
  "^" #'enlarge-window
  "}" #'enlarge-window-horizontally
  "{" #'shrink-window-horizontally
  "v" #'shrink-window
  "o" #'other-window
  "O" #'my-other-window-backward
  "b" #'tab-bar-history-back
  "f" #'tab-bar-history-forward
  "B" #'consult-buffer
  "i" #'consult-bookmark
  "n" #'next-buffer
  "p" #'previous-buffer
  "q" #'bury-buffer
  "x" #'kill-current-buffer
  "X" #'kill-buffer-and-window)

(defun my-window-map-dispatch ()
  (interactive)
  (set-transient-map
   my-window-map
   t
   nil
   'message
   ;; "Window: h/j/k/l move, 0/1/2/3 layout, o/O win, b/f tab-hist, n/p buf, x/X kill, B/i switch/bookmark"
   ))

(keymap-global-set "C-c w" #'my-window-map-dispatch)

(defvar structural-edit-map (make-sparse-keymap)
  "Structural editing keymap.")

(defvar tex-parens-structural-edit-map (make-sparse-keymap)
  "Structural editing keymap used by `tex-parens-mode'.")

(bind-keys
 :map structural-edit-map
 ("n" . forward-list)
 ("p" . backward-list)
 ("u" . backward-up-list)
 ("M-u" . up-list)
 ("g" . down-list)
 ("f" . forward-sexp)
 ("b" . backward-sexp)
 ("a" . beginning-of-list)
 ("e" . end-of-list)
 ("[" . beginning-of-defun)
 ("]" . end-of-defun)
 ("M-g" . backward-down-list)
 ("A" . kill-to-beginning-of-list)
 ("E" . kill-to-end-of-list)
 ("i" . mark-inner)
 ("k" . kill-sexp)
 ("x" . eval-last-sexp)
 ("/" . delete-pair)
 ("t" . transpose-sexps)
 ("w" . kill-region)
 ("M-w" . kill-ring-save)
 ("y" . yank)
 ("C-M-SPC" . mark-sexp)
 ("RET" . newline-and-indent))

(put 'recenter-top-bottom 'repeat-continue t)

(defun my-structural-edit-dispatch ()
  "Activate a structural editing keymap for the current context."
  (interactive)
  (let ((map (cond
              ((and (bound-and-true-p tex-parens-mode)
                    (boundp 'tex-parens-structural-edit-map))
               tex-parens-structural-edit-map)
              ((boundp 'structural-edit-map)
               structural-edit-map))))
    (unless map
      (user-error "No structural editing map is available here"))
    (set-transient-map
     map
     t
     nil
     'message
     ;; "Struct: n/p/u/g lists, a/e list bounds, A/E kill bounds, [/] defun, m/j/+ etc mode extras"
     )))

(defvar-keymap my-outline-map
  "n" #'outline-next-heading
  "p" #'outline-previous-heading
  "u" #'outline-up-heading
  "f" #'outline-forward-same-level
  "b" #'outline-backward-same-level
  "<left>" #'outline-promote
  "<right>" #'outline-demote
  "<up>" #'outline-move-subtree-up
  "<down>" #'outline-move-subtree-down
  "x" #'foldout-exit-fold-without-hiding
  "z" #'foldout-zoom-subtree
  "a" #'outline-show-all
  "c" #'outline-hide-entry
  "d" #'outline-hide-subtree
  "e" #'outline-show-entry
  "<tab>" #'outline-cycle
  "<backtab>" #'outline-cycle-buffer
  "k" #'outline-show-branches
  "l" #'outline-hide-leaves
  "o" #'outline-hide-other
  "q" #'outline-hide-sublevels
  "s" #'outline-show-subtree
  "t" #'outline-hide-body
  "@" #'outline-mark-subtree
  "C-M-SPC" #'outline-mark-subtree
  "w" #'kill-region
  "M-w" #'kill-ring-save
  "C-/" #'undo
  "y" #'yank)

(defun my-outline-map-dispatch ()
  "Activate `my-outline-map' transiently."
  (interactive)
  (set-transient-map
   my-outline-map
   t
   nil
   "Outline: n/p/u/f/b move, a/c/d/e/s show-hide, arrows move/promote, x/z foldout"))

(keymap-global-set "C-c o" #'my-outline-map-dispatch)
(keymap-global-set "C-c j" #'my-structural-edit-dispatch)
(keymap-global-set "H-t" #'czm-toggle-dark-mode)
(keymap-global-set "<remap> <eval-expression>" #'my/eval-expression-and-copy)

(when cfg-full
  (keymap-global-set "s-d" #'czm-find-math-document))

(bind-keys
 :repeat-map paragraph-repeat-map
 ("]" . forward-paragraph)
 ("}" . forward-paragraph)
 ("[" . backward-paragraph)
 ("{" . backward-paragraph)
 :exit
 ("C-/" . undo)
 :continue-only
 ("M-h" . mark-paragraph)
 ("h" . mark-paragraph)
 ("k" . kill-paragraph)
 ("w" . kill-region)
 ("M-w" . kill-ring-save)
 ("y" . yank)
 ("t" . transpose-paragraphs)
 ("q" . fill-previous-paragraph))

(bind-keys
 :repeat-map sentence-repeat-map
 ("e" . forward-sentence)
 ("a" . backward-sentence)
 :continue-only
 ("M-h" . mark-end-of-sentence)
 ("h" . mark-end-of-sentence)
 ("k" . kill-sentence)
 ("w" . kill-region)
 ("M-w" . kill-ring-save)
 ("y" . yank)
 ("t" . transpose-sentences))

(use-package emacs
  :ensure nil
  :bind
  (("<up>" . windmove-up)
   ("<down>" . windmove-down)
   ("<left>" . windmove-left)
   ("<right>" . windmove-right)
   ("C-M-g" . down-list)
   ("C-M-z" . zap-up-to-char)
   ("C-c L" . org-insert-link-global)
   ("C-c a" . org-agenda)
   ("C-c f" . toggle-frame-fullscreen)
   ("C-c g" . goto-line)
   ("C-c l" . org-store-link)
   ("C-c r" . org-capture)
   ("C-c s" . shell)
   ("C-h C-f" . find-function)
   ("C-h C-l" . find-library)
   ("C-h C-v" . find-variable)
   ("C-s-O" . (lambda () (interactive) (other-frame -1)))
   ("C-S-s-o" . (lambda () (interactive) (other-frame -1)))
   ("C-s-o" . other-frame)
   ("C-x C-M-t" . transpose-regions)
   ("C-x C-b" . ibuffer)
   ("C-x Q" . bury-buffer)
   ("C-x v /"  . vc-log-search)
   ("C-z" . nil)
   ("C-z c" . calendar)
   ("C-z d" . eldoc-doc-buffer)
   ("C-z C-c" . restart-emacs)
   ("C-z C-e" . pp-macroexpand-last-sexp)
   ("C-z C-s" . desktop-save-in-desktop-dir)
   ("C-z C-f" . desktop-read)
   ("C-z y" . my/save-clipboard-to-kill-ring)
   ("C-z s" . whitespace-cleanup)
   ("H-0" . tab-close)
   ("H-1" . tab-close-other)
   ("H-2" . tab-bar-new-tab)
   ("C-z A" . tab-recent)
   ("H-SPC H-SPC" . ediff-buffers)
   ("H-SPC SPC" . ediff-buffers)
   ("H-SPC d" . diff-buffer-with-file)
   ("H-SPC e" . ediff-current-file)
   ;; H-ACFNHMD -- macOS annoyance
   ("H-b" . abbrev-mode)
   ("H-e" . toggle-debug-on-error)
   ("H-f" . follow-mode)
   ("H-i" . overwrite-mode)
   ("H-k" . flycheck-mode)
   ("H-l" . flymake-mode)
   ("H-p" . prettify-symbols-mode)
   ("H-s" . whitespace-mode)
   ("H-v" . visual-line-mode)
   ("H-w" . which-function-mode)
   ("M-+" . raise-sexp)
   ("M-_" . delete-pair)
   ("M-i" . mark-inner)
   ("M-n" . next-error)
   ("M-p" . previous-error)
   ("M-u" . up-list)
   ([remap dabbrev-expand] . hippie-expand)
   ("s-'" . expand-abbrev)
   ("s-." . repeat)
   ("s-=" . text-scale-adjust)
   ("s--" . text-scale-adjust)
   ("s-0" . delete-window)
   ("s-1" . delete-other-windows)
   ("s-2" . split-window-below)
   ("s-3" . split-window-right)
   ("s-6" . (lambda () (interactive) (delete-indentation nil)))
   ("s-7" . (lambda () (interactive) (delete-indentation t)))
   ("s-<backspace>" . backward-kill-sentence)
   ("s-<up>" . (lambda () (interactive) (enlarge-window 5)))
   ("s-<down>" . (lambda () (interactive) (shrink-window 5)))
   ("s-<left>" . previous-buffer)
   ("s-<right>" . next-buffer)
   ("s-SPC" . cycle-spacing)
   ("s-a" . beginning-of-list)
   ("s-A" . kill-to-beginning-of-list)
   ("s-b" . switch-to-buffer)
   ("s-c" . nil)
   ("s-C" . nil)
   ;; "s-D" ; dired
   ("s-e" . end-of-list)
   ("s-E" . kill-to-end-of-list)
   ;; s-f
   ("s-g" . clipboard-compare)
   ("s-h" . nil)
   ("s-H" . nil)
   ("s-k" . kill-current-buffer)
   ("s-K" . kill-buffer-and-window)
   ;; "s-l" ; goto-line
   ("s-L" . nil)
   ("s-m" . nil)
   ;; "s-M" ; manual-entry
   ("s-n" . outline-next-heading)
   ("s-N" . make-frame)
   ("s-o" . other-window)
   ("s-O" . (lambda () (interactive) (other-window -1)))
   ("s-p" . outline-previous-heading)
   ("s-q" . bury-buffer)
   ("s-s" . save-buffer)
   ("s-u" . nil) ; content-quoter-dwim
   ("s-v" . nil)
   ("s-w" . nil) ; delete frame
   ("s-x" . nil)
   ("s-z" . nil)
   ("s-&" . nil))
  :custom
  (Man-notify-method 'pushy)
  (diff-entire-buffers nil)
  (ediff-split-window-function 'split-window-horizontally)
  (use-dialog-box nil)
  (show-paren-delay 0)
  (show-paren-style 'parenthesis)
  (ring-bell-function #'ignore)
  (initial-scratch-message nil)
  (inhibit-startup-message t)
  (echo-keystrokes 0.01)
  (mark-even-if-inactive nil)
  (tramp-default-method "ssh")
  (password-cache-expiry nil)
  (enable-recursive-minibuffers t)
  (max-lisp-eval-depth 12000)
  (bookmark-save-flag 1)
  (dired-create-destination-dirs 'ask)
  ;; (dired-isearch-filenames t)
  (dired-vc-rename-file t)
  (large-file-warning-threshold 20000000)
  (vc-follow-symlinks t)
  (view-read-only t)
  (delete-pair-blink-delay 0)
  (delete-pair-push-mark t)
  (delete-by-moving-to-trash t)
  (help-window-select t)
  (isearch-allow-scroll t)
  (search-upper-case t)
  (doc-view-resolution 300)
  (ediff-window-setup-function 'ediff-setup-windows-plain)
  (display-time-default-load-average nil)
  (recentf-max-saved-items 100)
  (calc-kill-line-numbering nil)
  (eglot-connect-timeout 120)
  (diary-comment-start ";;")
  (mml-content-disposition-alist
   '((text (rtf . "attachment")
           (x-patch . "attachment")
           (x-diff . "attachment")
           (t . "inline"))
     (t . "attachment")))
  ;; (outline-minor-mode-use-buttons 'in-margins)
  (outline-minor-mode-use-buttons nil)
  (outline-minor-mode-cycle nil)
  (revert-without-query '("\\.pdf$"))
  :config
  (setopt bookmark-version-control 'never)
  (setopt auto-save-file-name-transforms
          `((".*" ,(expand-file-name
                    (let ((dir-name (expand-file-name "auto-save" user-emacs-directory)))
                      (unless (file-exists-p dir-name)
                        (make-directory dir-name))
                      dir-name))
             t)))
  (setopt mail-dont-reply-to-names
          (concat
           (and (stringp user-mail-address)
                (> (length user-mail-address) 0)
                (concat "\\`" (regexp-quote user-mail-address) "\\'\\|"))
           "@noreply"))
  (setopt isearch-lazy-count t)
  (setopt vc-handled-backends '(Git))
  (setopt vc-deduce-backend-nonvc-modes t)
  (setopt ispell-save-corrections-as-abbrevs t)
  (setopt tab-bar-format
          '(
            ;; tab-bar-format-menu-bar
            ;; tab-bar-format-history
            tab-bar-format-tabs-groups
            tab-bar-format-align-right
            tab-bar-format-global))
  (setopt backup-directory-alist
          `(("." . ,(expand-file-name
                     (concat user-emacs-directory "backups")))))
  (setopt version-control t)
  (setopt kept-new-versions 100)
  (setopt kept-old-versions 100)
  (setopt newsticker-url-list
          '(("r/emacs" "https://www.reddit.com/r/emacs.rss" nil nil nil)))
  (setopt repeat-keep-prefix t)
  (setopt dired-deletion-confirmer #'yes-or-no-p)
  (setopt set-mark-command-repeat-pop t)
  (setopt mailcap-user-mime-data
          '((text-mode "text/plain" nil)
            (diff-mode "text/x-patch" nil)))
  (setopt diff-default-read-only t)
  (setopt find-library-include-other-files nil)
  (put 'upcase-region 'disabled nil)
  (put 'narrow-to-region 'disabled nil)
  (put 'erase-buffer 'disabled nil)
  ;; (fset 'yes-or-no-p 'y-or-n-p)
  (setq-default indent-tabs-mode nil)
  (setq desktop-dirname user-emacs-directory)
  (auto-insert-mode)
  (electric-pair-mode)
  (minibuffer-depth-indicate-mode)
  (global-auto-revert-mode)
  (save-place-mode)
  (column-number-mode)
  (tab-bar-history-mode)
  (display-time-mode)
  (add-to-list 'auto-mode-alist '("\\.info\\'" . Info-on-current-buffer))
  (setcdr other-window-repeat-map nil)
  (setcdr buffer-navigation-repeat-map nil)
  (repeat-mode)
  (recentf-mode)
  (savehist-mode)
  (add-to-list 'savehist-additional-variables 'register-alist)
  (vc-auto-revert-mode)
  ;; Requires the proposed patch on feature/man-completion-method (see
  ;; working-branches.txt); the config-based predecessor is archived in
  ;; init-graveyard.el.  No-op on unpatched Emacs, where M-x man
  ;; completion stays slow on macOS.
  (with-eval-after-load 'man
    (when (boundp 'Man-completion-method)
      (setopt Man-completion-method 'filenames)))
  :hook
  (prog-mode . outline-minor-mode)
  (dired-mode . dired-hide-details-mode)
  (dired-mode . hl-line-mode))


;;; display

(setq display-buffer-base-action
      '((display-buffer-reuse-window display-buffer-same-window)
        (inhibit-same-window . nil)))

(add-to-list 'display-buffer-alist
             '("\\`\\*\\(?:.*-\\)?compilation\\*\\(?:<[^>]+>\\)?\\'"
               (display-buffer-reuse-window display-buffer-below-selected)
               (window-height . 0.3)))

;; Keep TeX help visible when AUCTeX returns to the error location.
(add-to-list 'display-buffer-alist
             '("\\`\\*TeX Help\\*\\'"
               (display-buffer-reuse-window display-buffer-below-selected)
               (window-height . 0.3)))

;; Detect if a Help buffer is being displayed for
;; `what-cursor-position' and, if so, display it in a side window on
;; the right instead of the default behavior.

(defun my-help-from-what-cursor-position-p (buf-name _action)
  "Return non-nil if BUF-NAME is a Help buffer for `what-cursor-position'."
  (when (string= buf-name "*Help*")
    (with-current-buffer buf-name
      (save-excursion
        (goto-char (point-min))
        (looking-at "^position:")))))

(add-to-list 'display-buffer-alist
             '(my-help-from-what-cursor-position-p
               (display-buffer-in-side-window)
               (side . right)
               (window-width . 0.3)
               (select . nil)))

;;; built-in package tweaks

(use-package outline
  :ensure nil
  :demand t
  :config
  (require 'foldout)
  :bind
  (:map
   outline-minor-mode-map
   ("C-M-<down-mouse-1>" . nil)
   ("C-M-<down-mouse-2>" . nil)
   ("C-M-<down-mouse-3>" . nil)
   ("<right-margin> S-<mouse-1>" . nil)
   ("<right-margin> <mouse-1>" . nil)
   ("<left-margin> S-<mouse-1>" . nil)
   ("<left-margin> <mouse-1>" . nil)))

(use-package-full abbrev
  :ensure nil
  :defer
  :hook ((prog-mode text-mode erc-mode) . abbrev-mode)
  :custom
  (abbrev-file-name (concat user-emacs-directory "abbrev_defs.el"))
  (save-abbrevs 'silently)
  :config
  (let ((file (concat user-emacs-directory "abbrev_defs.el")))
    (when (file-exists-p file)
      (quietly-read-abbrev-file file)))
  (defun my/abbrev-reset-count (abbrev &rest _)
    (abbrev-put abbrev :count 0))
  (advice-add 'abbrev-insert :after #'my/abbrev-reset-count))

(with-eval-after-load 'dired
  (setcdr dired-jump-map nil))

(defvar my-project-compile-histories (make-hash-table :test #'equal))

(defun my-project-compile ()
  "Compile with command history specific to the current project."
  (interactive)
  (let* ((root (project-root (project-current t)))
         (compile-history (gethash root my-project-compile-histories))
         (compile-command (or (car compile-history) compile-command)))
    (unwind-protect
        (call-interactively #'project-compile)
      (puthash root compile-history my-project-compile-histories))))

(with-eval-after-load 'project
  (setopt project-vc-extra-root-markers '(".project"))
  (setopt project-compilation-buffer-name-function
          #'project-prefixed-buffer-name)
  (add-to-list 'project-switch-commands '(project-shell "Shell"))
  (define-key project-prefix-map "c" #'my-project-compile))

(bind-keys
 :package foldout
 ("C-x n w" . foldout-widen-to-current-fold))

(bind-keys
 :package calendar
 :map calendar-mode-map
 ("<left>" . nil) ("<right>" . nil) ("<up>" . nil) ("<down>" . nil))

(bind-keys
 :package em-hist
 :map eshell-hist-mode-map
 ("<up>" . nil) ("<down>" . nil))

(advice-add 'describe-char :around
            (lambda (orig-fun &rest args)
              (let ((help-window-select nil))
                (apply orig-fun args))))

(with-eval-after-load 'diff-mode
  (keymap-set diff-read-only-map "[" #'diff-file-prev)
  (keymap-set diff-read-only-map "]" #'diff-file-next))

(defvar ediff-saved-window-configuration nil
  "Window configuration saved before Ediff was started.")

(defun ediff-save-window-configuration ()
  "Save the current window configuration for later restoration."
  (setq ediff-saved-window-configuration (current-window-configuration)))

(defun ediff-make-configuration-local ()
  "Make saved window configuration local to this Ediff control buffer.
This allows multiple Ediff sessions to each restore their own window configuration."
  (when (and ediff-control-buffer
             (buffer-live-p ediff-control-buffer)
             ediff-saved-window-configuration)
    (with-current-buffer ediff-control-buffer
      (make-local-variable 'ediff-saved-window-configuration))))

(defun ediff-restore-window-configuration ()
  "Restore the window configuration saved before Ediff started.

This restores the *layout*, but tries not to clobber the final point
positions you navigated to during the Ediff session."
  (when (window-configuration-p ediff-saved-window-configuration)
    (let* ((saved ediff-saved-window-configuration)
           ;; Capture the user-visible state at the end of the Ediff session.
           ;; This prevents `set-window-configuration' from resetting point
           ;; back to where it was when the session started.
           (states
            (delq nil
                  (mapcar
                   (lambda (win)
                     (when (window-live-p win)
                       (list (window-buffer win)
                             (window-point win)
                             (window-start win))))
                   (list (and (boundp 'ediff-window-A) ediff-window-A)
                         (and (boundp 'ediff-window-B) ediff-window-B)
                         (and (boundp 'ediff-window-C) ediff-window-C)
                         (and (boundp 'ediff-window-Ancestor)
                              ediff-window-Ancestor))))))
      (run-with-timer
       0.01 nil
       (lambda ()
         (set-window-configuration saved)
         (dolist (st states)
           (pcase-let ((`(,buf ,pt ,start) st))
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (let ((p (and (integerp pt)
                               (min (point-max) (max (point-min) pt))))
                       (s (and (integerp start)
                               (min (point-max) (max (point-min) start)))))
                   (when p (goto-char p))
                   (dolist (w (get-buffer-window-list buf nil t))
                     (when (window-live-p w)
                       (when s (set-window-start w s t))
                       (when p (set-window-point w p)))))))))
         (setq ediff-saved-window-configuration nil))))))

(defun ediff-kill-temporary-file-buffer ()
  (when (and (buffer-live-p ediff-buffer-A)
             (or (string-prefix-p "FILE=" (buffer-name ediff-buffer-A))
                 (string-prefix-p "UNDO=" (buffer-name ediff-buffer-A))))
    (kill-buffer ediff-buffer-A)))

(add-hook 'ediff-before-setup-hook #'ediff-save-window-configuration)
(add-hook 'ediff-startup-hook #'ediff-make-configuration-local)
(add-hook 'ediff-quit-hook #'ediff-restore-window-configuration)
(add-hook 'ediff-cleanup-hook #'ediff-kill-temporary-file-buffer)

(with-eval-after-load 'tex-mode
  (mapc
   (lambda (sym) (add-to-list 'tex--prettify-symbols-alist sym))
   '(("\\eps" . ?ε)
     ("\\ " . 9141) ; Literal ?⎵ breaks indentation
     ("\\noindent" . ?⇤)
     ("\\begin{equation*}" . ?↴)
     ("\\begin{equation}" . ?↴)
     ("\\end{equation*}" . ?↲)
     ("\\end{equation}" . ?↲)
     ("\\begin{align*}" . ?⌈)
     ("\\begin{align}" . ?⌈)
     ("\\end{align*}" . ?⌋)
     ("\\end{align}" . ?⌋)
     ("\\begin{multline*}" . ?⎧)
     ("\\begin{multline}" . ?⎧)
     ("\\end{multline*}" . ?⎭)
     ("\\end{multline}" . ?⎭))))

(font-lock-add-keywords 'Info-mode '((" -- \\([^:]+\\): \\_<\\(.+\\)\\_>" . 2)))
(font-lock-add-keywords 'Info-mode '(("‘\\<\\([^’]+\\)\\>’" . 1)))

(with-eval-after-load 'info
  (let ((directory "/Library/TeX/Root/texmf-dist/doc/info"))
    (when (file-directory-p directory)
      (info-initialize)
      (add-to-list 'Info-directory-list directory))))

(use-package doc-view
  :ensure nil
  :bind
  (:map doc-view-mode-map
        ("C-c g" . doc-view-goto-page)
        ("<down>" . nil)
        ("<up>" . nil)))

;;; tramp

(use-package-full tramp
  :ensure nil
  :defer t
  :config
  ;; Use a login shell remotely so PATH/tool setup is available to Eglot/LSP.
  ;; Keep startup files quiet: any output from shell init can break TRAMP parsing.
  ;; If TRAMP login gets flaky, revisit `tramp-remote-shell-args` first.
  (setq tramp-default-remote-shell "/bin/bash"
        tramp-remote-shell-args '("-lc")
        tramp-verbose 1
        tramp-use-connection-share nil)
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path)

  ;; Make async remote processes (used by Eglot/LSP) reliable over SSH:
  ;; - enable direct async processes
  ;; - run ssh without allocating a TTY
  (require 'seq)
  (setq tramp-connection-properties
        (append
         (seq-remove (lambda (elt)
                       (and (stringp (nth 0 elt))
                            (string-prefix-p "/ssh:" (nth 0 elt))
                            (equal (nth 1 elt) "direct-async")))
                     tramp-connection-properties)
         (list '("/ssh:.*:" "direct-async" ("-T")))))

  (connection-local-set-profile-variables
   'tramp-ssh-direct-async-process
   '((tramp-direct-async-process . t)))
  (connection-local-set-profiles
   '(:application tramp :protocol "ssh")
   'tramp-ssh-direct-async-process))

;;; mail

(defun mml-attach-buffer-or-file (buffer &optional type description disposition filename)
  "Attach BUFFER's underlying file if it has one. Otherwise attach BUFFER's contents.
TYPE, DESCRIPTION, and DISPOSITION are optional MIME properties.
If BUFFER is visiting a file and is modified, the user is prompted to save it.
For non–file buffers, FILENAME is prompted for and used as the suggested name."
  (interactive
   (let* ((buf (read-buffer "Attach from buffer: " (buffer-name (current-buffer)) t))
          (bufobj (get-buffer buf))
          (has-file (buffer-file-name bufobj))
          (no-prompt current-prefix-arg)
          (type (if no-prompt
                    (or (and has-file (mm-default-file-type has-file))
                        "application/octet-stream")
                  (mml-minibuffer-read-type
                   (or (and has-file (file-name-nondirectory has-file))
                       buf))))
          (desc (unless no-prompt
                  (mml-minibuffer-read-description)))
          (disp (if no-prompt
                    (if has-file
                        (mml-content-disposition type (file-name-nondirectory has-file))
                      "attachment")
                  (mml-minibuffer-read-disposition
                   type
                   nil
                   (and has-file (file-name-nondirectory has-file)))))
          (fname (unless has-file
                   (read-string "Filename for attachment: "
                                (concat buf ".txt")))))
     (if has-file
         (list buf type desc disp)
       (list buf type desc disp fname))))
  (let ((has-file (buffer-file-name (get-buffer buffer))))
    (if has-file
        (progn
          (with-current-buffer buffer
            (when (and (buffer-modified-p)
                       (y-or-n-p (format "Buffer `%s' is modified. Save before attaching? "
                                         buffer)))
              (save-buffer)))
          (mml-attach-file has-file type description disposition))
      (mml-attach-buffer buffer type description disposition filename))))

(defun my-compose-mail-with-attachments (&optional arg)
  "Prepare a message with current buffer as an attachment.
With prefix ARG, attach all visible buffers instead."
  (interactive "P")
  (let* ((buffers (if arg
                      (seq-uniq (mapcar #'window-buffer (window-list)))
                    (list (current-buffer))))
         (count (length buffers)))
    (compose-mail)
    (save-excursion
      (rfc822-goto-eoh)
      (forward-line)
      (open-line 2)
      (dolist (buffer buffers)
        (mml-attach-buffer-or-file buffer)))))

(defun my-rmail-mode-hook ()
  (setq-local preview-tailor-local-multiplier 0.6)
  (my/maybe-set-preview-master-local))

(defun my-rmail-refile-and-store-link ()
  "Refile current message and store an org link to it."
  (interactive)
  (rmail-output rmail-default-file)
  (my-rmail-store-link-to-last-message rmail-default-file))

(defun my-rmail-store-link-to-last-message (file-name)
  "Store an org link to the last message in FILE-NAME."
  (let ((buffer (find-file-noselect file-name)))
    (with-current-buffer buffer
      (rmail-last-message)
      (require 'org)
      (org-store-link nil t))))

(defun my-rmail-summary-output-and-store-link (&optional file-name n)
  "Append message(s) to FILE-NAME and store an org link to the last one.
This mirrors `rmail-summary-output' but also stores a link."
  (interactive
   (progn (require 'rmailout)
          (list (rmail-output-read-file-name)
                (prefix-numeric-value current-prefix-arg))))
  (let ((target (or file-name rmail-default-file)))
    (rmail-summary-output target n)
    (my-rmail-store-link-to-last-message target)))

(defun my-rmail-summary-goto-msg-and-select (&optional n nowarn)
  "Go to message N and show it in the current window's Rmail buffer.
This keeps summary navigation commands in the summary window while making
`RET' replace the summary window with the main Rmail buffer."
  (interactive
   (list (and current-prefix-arg
              (prefix-numeric-value current-prefix-arg))
         nil))
  (when (rmail-summary-goto-msg n nowarn t)
    (let ((msg (rmail-summary-msg-number))
          (buf (and (boundp 'rmail-buffer) rmail-buffer)))
      (when (buffer-live-p buf)
        (switch-to-buffer buf)
        (rmail-show-message msg)))))

(use-package-full rmail
  :ensure nil
  :defer t
  :bind
  ("C-z r" . rmail)
  (:map rmail-mode-map
        ("S" . my-rmail-refile-and-store-link)
        ("M-m" . nil))
  :hook (rmail-mode . my-rmail-mode-hook)
  :custom
  (rmail-summary-address-width 35)
  (rmail-summary-sender-function #'rmail-summary-name-or-address)
  (rmail-summary-recipient-function #'rmail-summary-recipient-names)
  (rmail-mime-attachment-dirs-alist `((".*" ,my-downloads-folder)))
  (rmail-mime-save-action (lambda (file) (dired-jump nil file)))
  (rmail-file-name (expand-file-name "inbox.rmail" my-mail-folder))
  (rmail-movemail-program "movemail")
  (rmail-primary-inbox-list (list my-mail-inbox))
  (rmail-automatic-folder-directives
   `((,(expand-file-name "arxiv.rmail" my-mail-folder)
      "subject" "math daily Subj-class mailing"
      "from" "arXiv\\.org")
     (,(expand-file-name "receipts.rmail" my-mail-folder)
      "from" "noreply@github.com"
      "subject" "Payment Receipt")
     (,(expand-file-name "receipts.rmail" my-mail-folder)
      "from" "invoice+statements@mail.anthropic.com"
      "subject" "Your receipt from Anthropic")
     (,(expand-file-name "receipts.rmail" my-mail-folder)
      "from" "googleplay-noreply@google.com"
      "subject" "Your Google Play Order Receipt")))
  (rmail-secondary-file-directory (file-name-as-directory my-mail-folder))
  (rmail-secondary-file-regexp "^.*\\.rmail$")
  (rmail-default-file (expand-file-name "scheduled.rmail" my-mail-folder))
  (rmail-remote-password-required t)
  (rmail-remote-password
   (let ((auth-info (car (auth-source-search
                          :host my-mail-host-imap
                          :port my-mail-port
                          :user my-mail-user
                          :max 1))))
     (when auth-info
       (let ((secret (plist-get auth-info :secret)))
         (if (functionp secret)
             (funcall secret)
           secret)))))
  (rmail-displayed-headers "^\\(?:Cc\\|Date\\|From\\|Subject\\|To\\|Sender\\):")
  (rmail-delete-after-output t)
  :init
  (add-to-list 'auto-mode-alist '("\\.rmail\\'" . rmail-mode)) ;; unnecessary in Emacs 32+
  (add-to-list 'auto-mode-alist '("\\.mbox\\'" . rmail-mode))
  (modify-coding-system-alist 'file "\\.rmail\\'" 'no-conversion)
  (modify-coding-system-alist 'file "\\.mbox\\'" 'no-conversion)
  :config
  (with-eval-after-load 'rmailsum
    (define-key rmail-summary-mode-map "O"
                #'my-rmail-summary-output-and-store-link)
    (define-key rmail-summary-mode-map (kbd "RET")
                #'my-rmail-summary-goto-msg-and-select))
  (defun my-always-enable-rmail-font-lock (&rest _)
    "Ensure font-lock-mode is enabled after rmail runs."
    ;; Check we're actually in rmail-mode, in case rmail errored out.
    (when (derived-mode-p 'rmail-mode)
      (font-lock-mode 1)))
  (advice-add 'rmail :after #'my-always-enable-rmail-font-lock)
  (defun my-display-buffer-rmail-unsent-p (buffer-or-name _action)
    "Return non-nil for compose buffers opened from Rmail."
    (let ((name (if (bufferp buffer-or-name)
                    (buffer-name buffer-or-name)
                  buffer-or-name)))
      (and (stringp name)
           (or (string-prefix-p "*unsent" name)
               (string= name "*mail*"))
           (with-current-buffer (window-buffer (selected-window))
             (derived-mode-p 'rmail-mode 'rmail-summary-mode)))))
  (add-to-list 'display-buffer-alist
               '(my-display-buffer-rmail-unsent-p
                 display-buffer-same-window
                 (inhibit-same-window . nil)))
  (defun my-rmail-summary-rmail-buffer-p (buffer _action)
    (let ((buf (get-buffer buffer)))
      (and (buffer-live-p buf)
           (boundp 'rmail-buffer)
           (eq buf rmail-buffer))))
  (defvar my-rmail-summary-silent-display-rule
    '((and my-rmail-summary-rmail-buffer-p
           (this-command
            . (rmail-summary-next-msg
               rmail-summary-previous-msg
               rmail-summary-next-all
               rmail-summary-previous-all
               rmail-summary-delete-forward
               rmail-summary-delete-backward)))
      (display-buffer-no-window)
      (allow-no-window . t)))
  (add-to-list 'display-buffer-alist my-rmail-summary-silent-display-rule))

(use-package-full sendmail
  :ensure nil
  :defer t
  :config
  (setq
   mail-host-address my-mail-host
   sendmail-program "msmtp"
   message-send-mail-function 'message-send-mail-with-sendmail
   message-default-mail-headers
   (let ((file (abbreviate-file-name
                (expand-file-name "sent.rmail" my-mail-folder))))
     (format "Fcc: %s\n" file))))


(use-package-full message
  :ensure nil
  :mode ("\\*message\\*-[0-9]\\{8\\}-[0-9]\\{6\\}\\'" . message-mode)
  :config
  (defun my-mail-message-tab ()
    "Use `mail-abbrev-insert-alias' in headers, otherwise `message-tab'."
    (interactive)
    (if (message-point-in-header-p)
        (call-interactively #'mail-abbrev-insert-alias)
      (message-tab)))
  (defvar-keymap my-message-debbugs-cc-minibuffer-map
    :parent minibuffer-local-map
    "TAB" #'mail-abbrev-insert-alias)
  (defun my-message-insert-debbugs-cc (address)
    "Insert an X-Debbugs-Cc header with ADDRESS."
    (interactive
     (list (let ((minibuffer-local-map my-message-debbugs-cc-minibuffer-map))
             (read-string "X-Debbugs-Cc: " nil nil
                          "bug-gnu-emacs@gnu.org"))))
    (save-excursion
      (message-add-header (format "X-Debbugs-Cc: %s" address))))
  :bind (:map message-mode-map
              ("C-c RET a" . mml-attach-buffer-or-file)
              ("C-c C-f C-z" . my-message-insert-debbugs-cc)
              ("TAB" . my-mail-message-tab))
  :custom
  (message-make-forward-subject-function #'message-forward-subject-fwd))

(use-package-full mairix
  :ensure nil
  :defer t
  :bind
  ("C-z m" . mairix-transient-menu)
  :config
  (cl-pushnew '("Path" "p" "Path") mairix-widget-fields-list)

  (defconst mairix-syntax-help-text
    "Mairix Search Syntax:

word          : match word in message body and major headers
t:word        : match word in To: header
c:word        : match word in Cc: header
f:word        : match word in From: header
a:word        : match word in To:, Cc: or From: headers (address)
s:word        : match word in Subject: header
b:word        : match word in message body
m:word        : match word in Message-ID: header
n:word        : match word in name of attachment
F:flags       : match message flags (s=seen,r=replied,f=flagged,-=negate)
p:substring   : match substring of path
d:start-end   : match date range
z:low-high    : match messages in size range

Advanced syntax:
bs:word       : match word in Subject: header or body
s:word1,word2 : match both words in Subject:
s:word1/word2 : match either word or both words in Subject:
s:~word       : match messages not containing word in Subject:
s:substring=  : match substring in any word in Subject:
s:^substring= : match left-anchored substring in any word in Subject:
s:substring=2 : match substring with <=2 errors in any word in Subject:"
    "Help text for mairix search syntax.")

  (defun mairix-display-syntax-help ()
    "Display mairix search syntax help in a buffer."
    (interactive)
    (with-help-window "*Mairix Syntax Help*"
      (princ mairix-syntax-help-text)))

  (require 'transient)
  (transient-define-prefix
    mairix-transient-menu ()
    "Mairix search commands."
    :info-manual "(mairix-el)Top"
    [["Search"
      ("RET" "Prompted search" mairix-search)
      ("f"   "Search by sender" mairix-search-from-this-article)
      ("t"   "Search thread" mairix-search-thread-this-article)]
     ["Widget search"
      ("w" "Widget search" mairix-widget-search)
      ("b" "Widget based on article" mairix-widget-search-based-on-article)]
     ["Saved searches"
      ("s" "Use saved search" mairix-use-saved-search)
      ("S" "Save last search" mairix-save-search)
      ("e" "Edit saved searches" mairix-edit-saved-searches)]]
    [:class transient-row
            ("u" "Update database" mairix-update-database)
            ("?" "Show syntax help" mairix-display-syntax-help)
            ("i" "Info docs" (lambda ()
                               (interactive)
                               (info "(mairix-el)")))]))

;;; quit

(unless user-init-file
  (message "Running bare init (emacs -q/-Q detected), skipping rest of init.el")
  (throw 'quit-init nil))

;;; use-package keyword :repo-scan, for packages that I develop

(defalias 'use-package-normalize/:repo-scan 'use-package-normalize-predicate)

(defun use-package-handler/:repo-scan (name _keyword pred rest state)
  "Handle :repo-scan keyword in `use-package' forms.
If the predicate is true, add NAME to `repo-scan-repos'."
  (use-package-concat
   (when pred
     `((with-eval-after-load 'repo-scan
         (add-to-list 'repo-scan-repos ,(symbol-name name)))))
   (use-package-process-keywords name rest state)))

(setq use-package-keywords
      (use-package-list-insert
       :repo-scan (remove :repo-scan use-package-keywords) :after))

;;; elpaca

(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "repos/" elpaca-directory))
(defvaralias 'elpaca-repos-directory 'elpaca-sources-directory)
;; `:depth nil' (full clone), not the upstream installer's `:depth 1'.
;; elpaca-use-package ships inside this repo (extensions/) and may be
;; pinned to a non-tip commit; a shallow clone need not contain it, so a
;; later checkout of that pin (e.g. `my-elpaca-sync-to-lock-file') fails.
;; A full clone of this one small repo keeps every pinned ref reachable.
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth nil :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

(when (eq window-system 'w32)
  (elpaca-no-symlink-mode))

(defun my-elpaca-normalize-order-add-git-type (orig-fun order)
  "Preserve old Elpaca behavior for explicit git recipes in ORDER.
When a declaration specifies `:repo' but omits `:type', default to
`:type git' even if `:inherit' is nil."
  (let ((normalized (funcall orig-fun order)))
    (if (or (plist-member normalized :type)
            (not (plist-member normalized :repo)))
        normalized
      (plist-put normalized :type 'git))))

(advice-add #'elpaca--normalize-order :around
            #'my-elpaca-normalize-order-add-git-type)

(setq elpaca-lock-file 
      (expand-file-name "elpaca.lock"
                        (file-name-directory (file-truename user-init-file))))

(defun my-elpaca-lock-file-entries ()
  "Return the current Elpaca lock file entries."
  (unless (and elpaca-lock-file (file-exists-p elpaca-lock-file))
    (user-error "Elpaca lock file not found: %S" elpaca-lock-file))
  (elpaca--read-file elpaca-lock-file))

(defun my-elpaca--source-dir (e)
  "Return E's source/repo directory across Elpaca struct versions."
  (when e
    (let ((accessor (cond
                     ((fboundp 'elpaca<-source-dir) #'elpaca<-source-dir)
                     ((fboundp 'elpaca<-repo-dir) #'elpaca<-repo-dir))))
      (when accessor
        (ignore-errors (funcall accessor e))))))

(defun my-elpaca--git-output (dir &rest args)
  "Return trimmed git output for ARGS in DIR, or nil on failure."
  (with-temp-buffer
    (let ((default-directory dir))
      (when (zerop (apply #'process-file "git" nil t nil args))
        (string-trim (buffer-string))))))

(defun my-elpaca--tracked-dirty-p (dir)
  "Return non-nil when DIR has tracked git changes.
Untracked files are ignored so stray build artifacts do not block sync."
  (when-let* ((status (my-elpaca--git-output dir "status" "--porcelain" "--untracked-files=no")))
    (not (string-empty-p status))))

(defcustom my-elpaca-unlocked-owners '("ultronozm")
  "Repo owners whose packages are omitted from `elpaca-lock-file'.
These are repos the user maintains; locking them in `elpaca-lock-file'
would only freeze them at stale commits.  Matched against a recipe's
:repo, whether \"owner/name\" or a full URL on any forge."
  :type '(repeat string)
  :group 'elpaca)

(defcustom my-elpaca-review-remotes '("upstream" "bustercopley")
  "Remote names whose default branch counts as review backlog in the doctor.
Reference-only remotes (e.g. a distant fork's origin you will never merge
from, like lean4-mode's \"leanprover-community\") keep any other name and
are ignored for backlog purposes."
  :type '(repeat string)
  :group 'elpaca)

;; Forked packages should use the fork as `:repo'.  When declaring side
;; remotes, list "origin" first so Elpaca's `:branch' checkout tracks the
;; fork branch rather than an upstream/alternate remote.

(defun my-elpaca-own-recipe-p (recipe)
  "Return non-nil when RECIPE's :repo is owned per `my-elpaca-unlocked-owners'.
Matches \"owner/name\" or a full URL on any forge; the leading boundary
keeps \"notowner/...\" from matching."
  (when-let* ((repo (plist-get recipe :repo)) ((stringp repo)))
    (cl-some (lambda (owner)
               (string-match-p
                (concat "\\(?:\\`\\|[:/]\\)" (regexp-quote owner) "/") repo))
             my-elpaca-unlocked-owners)))

(defun my-elpaca-bootstrap-recipe-p (recipe)
  "Return non-nil when RECIPE is for elpaca or elpaca-use-package.
These share one source repo and are controlled by `elpaca-order', not by
the lock file."
  (member (plist-get recipe :package) '("elpaca" "elpaca-use-package")))

(defun my-elpaca-lock-file-skip-own (e)
  "Return nil to omit E from the lock file.
For `elpaca-lock-file-functions'.  Omits the user's own packages (which
track their branch tips, see `my-elpaca-unlocked-owners') and the
bootstrap packages (see `my-elpaca-bootstrap-recipe-p'), so that a lock
sync cannot move them to a stale pin."
  (let ((recipe (elpaca<-recipe e)))
    (not (or (my-elpaca-own-recipe-p recipe)
             (my-elpaca-bootstrap-recipe-p recipe)))))

(add-hook 'elpaca-lock-file-functions #'my-elpaca-lock-file-skip-own)

(defun my-elpaca-write-lock-file ()
  "Write the Elpaca lock file to `elpaca-lock-file'.
Convenience wrapper around `elpaca-write-lock-file' that targets the
configured lock path instead of prompting."
  (interactive)
  (elpaca-write-lock-file elpaca-lock-file)
  (message "Wrote %s" elpaca-lock-file))

(defun my-elpaca--lock-sync-items (&optional force)
  "Return lock-file sync items.
When FORCE is non-nil, do not block checkout for tracked modifications."
  (cl-loop
   for (id . plist) in (my-elpaca-lock-file-entries)
   for e = (elpaca-get id)
   for recipe = (plist-get plist :recipe)
   for ref = (plist-get recipe :ref)
   for repo = (my-elpaca--source-dir e)
   for head = (and repo (file-directory-p repo)
                   (my-elpaca--git-output repo "rev-parse" "HEAD"))
   for dirty = (and repo (file-directory-p repo) (my-elpaca--tracked-dirty-p repo))
   collect
   (list :id id
         :elpaca e
         :repo repo
         :ref ref
         :head head
         :dirty dirty
         :status
         (cond
          ((not e) 'missing-package)
          ((not ref) 'no-ref)
          ((not (and repo (file-directory-p repo))) 'missing-repo)
          ((null head) 'git-error)
          ((equal head ref) 'ok)
          ((and dirty (not force)) 'tracked-dirty)
          (t 'checkout)))))

(defun my-elpaca--lock-sync-buffer (items title)
  "Display lock sync ITEMS in a report buffer titled TITLE."
  (with-current-buffer (get-buffer-create "*elpaca-lock-sync*")
    (setq buffer-read-only nil)
    (erase-buffer)
    (insert (format "%s\n\n" title))
    (dolist (status '(checkout tracked-dirty missing-package missing-repo no-ref git-error ok))
      (let ((count (cl-count status items :key (lambda (item) (plist-get item :status)))))
        (when (> count 0)
          (insert (format "%-14s %d\n" status count)))))
    (insert "\n")
    (dolist (item items)
      (insert
       (format "%-18s %-14s %s\n"
               (plist-get item :id)
               (plist-get item :status)
               (or (plist-get item :repo) "")))
      (when-let* ((head (plist-get item :head))
                  (ref (plist-get item :ref))
                  ((not (equal head ref))))
        (insert (format "  head %s\n  lock %s\n" head ref))))
    (goto-char (point-min))
    (special-mode)
    (display-buffer (current-buffer))))

(defun my-elpaca-lock-sync-dry-run (&optional force)
  "Show what syncing installed packages to `elpaca-lock-file' would do.
With prefix argument FORCE, include repos with tracked modifications."
  (interactive "P")
  (my-elpaca--lock-sync-buffer
   (my-elpaca--lock-sync-items force)
   (if force
       "Elpaca lock sync dry run (forced)"
     "Elpaca lock sync dry run")))

(defun my-elpaca-sync-to-lock-file (&optional force)
  "Move clean installed Elpaca repos to the refs in `elpaca-lock-file'.
Tracked modifications block checkout unless FORCE is non-nil.
Untracked files are ignored. Changed packages are queued for rebuild."
  (interactive "P")
  (let ((items (my-elpaca--lock-sync-items force))
        changed)
    (dolist (item items)
      (when (eq (plist-get item :status) 'checkout)
        (let* ((id (plist-get item :id))
               (repo (plist-get item :repo))
               (ref (plist-get item :ref))
               (e (plist-get item :elpaca)))
          (with-temp-buffer
            (let ((default-directory repo))
              (if (zerop (process-file "git" nil t t "checkout" ref))
                  (progn
                    (plist-put item :status 'checked-out)
                    (push id changed)
                    (when e (elpaca-rebuild id)))
                (plist-put item :status 'checkout-failed)
                (plist-put item :error (string-trim (buffer-string)))))))))
    (when changed
      (elpaca-process-queues))
    (with-current-buffer (get-buffer-create "*elpaca-lock-sync*")
      (my-elpaca--lock-sync-buffer
       items
       (if changed
           (format "Elpaca lock sync applied (%d rebuilds queued)" (length changed))
         "Elpaca lock sync applied (no changes)")))
    changed))

(defun my-elpaca--git-success-p (dir &rest args)
  "Return non-nil when git ARGS exits successfully in DIR."
  (let ((default-directory dir))
    (zerop (apply #'process-file "git" nil nil nil args))))

(defun my-elpaca--git-lines (dir &rest args)
  "Return git ARGS output as non-empty lines in DIR, or nil on failure."
  (when-let* ((output (apply #'my-elpaca--git-output dir args)))
    (split-string output "\n" 'omit-nulls)))

(defun my-elpaca--git-ahead-count (dir revspec)
  "Return count of commits in REVSPEC in DIR, or nil on failure."
  (when-let* ((output (my-elpaca--git-output dir "rev-list" "--count" revspec)))
    (string-to-number output)))

(defun my-elpaca--repo-root ()
  "Return the config repository root."
  (or (my-elpaca--git-output (file-name-directory (file-truename user-init-file))
                             "rev-parse" "--show-toplevel")
      (file-name-directory (file-truename user-init-file))))

(defun my-elpaca--remote-name (spec)
  "Return the remote name described by SPEC."
  (cond
   ((stringp spec) spec)
   ((consp spec) (car spec))))

(defun my-elpaca--repo-slug (url-or-repo)
  "Return the downcased OWNER/NAME slug for URL-OR-REPO, or nil.
Accepts a full git URL (https or ssh) or an \"owner/name\" shorthand, and
ignores host and a trailing .git so recipe and on-disk remotes compare."
  (when (and (stringp url-or-repo) (not (string-empty-p url-or-repo)))
    (let* ((s (replace-regexp-in-string "\\.git/?\\'" "" url-or-repo))
           (s (replace-regexp-in-string "/\\'" "" s))
           (s (replace-regexp-in-string "\\`[a-z][a-z0-9+.-]*://[^/]+/" "" s)) ; proto://host/
           (s (replace-regexp-in-string "\\`[^/@]+@[^:/]+:" "" s))             ; git@host:
           (parts (split-string s "/" t)))
      (when (>= (length parts) 2)
        (downcase (string-join (last parts 2) "/"))))))

(defun my-elpaca--recipe-has-owned-side-remote-p (recipe)
  "Return non-nil when RECIPE declares an owned side remote."
  (cl-some
   (lambda (spec)
     (and (consp spec)
          (my-elpaca-own-recipe-p (cdr spec))))
   (plist-get recipe :remotes)))

(defun my-elpaca--lock-entry (id)
  "Return lock entry for ID."
  (alist-get id (my-elpaca-lock-file-entries)))

(defun my-elpaca--unpinned-recipe (e)
  "Return E's recipe without `elpaca-menu-lock-file' influence.
This is metadata for update review only; it does not mutate E or disable
`elpaca-lock-file' globally."
  (when e
    (let ((elpaca-menu-functions
           (remove #'elpaca-menu-lock-file elpaca-menu-functions)))
      (ignore-errors
        (elpaca-recipe (elpaca<-order e))))))

(defun my-elpaca--recipe-repo-slug (recipe)
  "Return RECIPE's OWNER/NAME slug when it is cheaply knowable."
  (my-elpaca--repo-slug (plist-get recipe :repo)))

(defun my-elpaca--locked-ids ()
  "Return package ids present in `elpaca-lock-file'."
  (mapcar #'car (my-elpaca-lock-file-entries)))

(defun my-elpaca--read-locked-package (&optional prompt)
  "Read a package id from `elpaca-lock-file'."
  (intern
   (completing-read
    (or prompt "Locked package: ")
    (mapcar #'symbol-name (my-elpaca--locked-ids))
    nil t)))

(defun my-elpaca--remote-default-ref (dir &optional remote)
  "Return REMOTE's default remote-tracking ref in DIR.
REMOTE defaults to \"origin\"."
  (let ((remote (or remote "origin")))
    (or (my-elpaca--git-output
         dir "symbolic-ref" "-q" "--short"
         (format "refs/remotes/%s/HEAD" remote))
        (cl-loop for branch in '("main" "master")
                 for ref = (format "%s/%s" remote branch)
                 when (my-elpaca--git-success-p
                       dir "rev-parse" "--verify" "--quiet" ref)
                 return ref))))

(defun my-elpaca--dep-bump-target-ref (dir recipe &optional remote)
  "Return the remote-tracking ref RECIPE should be bumped toward in DIR.
Prefer RECIPE's explicit :branch before falling back to REMOTE's default
branch, because some lock entries intentionally track non-default
branches."
  (let* ((remote (or remote "origin"))
         (branch (plist-get recipe :branch))
         (branch-ref (and branch (format "%s/%s" remote branch))))
    (or (and branch-ref
             (my-elpaca--git-success-p
              dir "rev-parse" "--verify" "--quiet" branch-ref)
             branch-ref)
        (my-elpaca--remote-default-ref dir remote))))

(defun my-elpaca--dep-bump-item (id)
  "Return dependency bump state for locked package ID."
  (let* ((entry (my-elpaca--lock-entry id))
         (lock-recipe (plist-get entry :recipe))
         (ref (plist-get lock-recipe :ref))
         (e (elpaca-get id))
         (repo (my-elpaca--source-dir e))
         (live-recipe (my-elpaca--unpinned-recipe e))
         (target-recipe (or live-recipe lock-recipe))
         target target-sha status count dirty expected-origin actual-origin)
    (when (and repo (file-directory-p repo))
      (setq dirty (my-elpaca--tracked-dirty-p repo)
            expected-origin (my-elpaca--recipe-repo-slug target-recipe)
            actual-origin (my-elpaca--repo-slug
                           (my-elpaca--git-output repo "remote" "get-url" "origin"))
            target (my-elpaca--dep-bump-target-ref repo target-recipe)
            target-sha (and target
                            (my-elpaca--git-output repo "rev-parse" target))))
    (setq
     status
     (cond
      ((not e) 'missing-package)
      ((not ref) 'no-ref)
      ((not (and repo (file-directory-p repo))) 'missing-repo)
      (dirty 'tracked-dirty)
      ((and expected-origin actual-origin
            (not (equal expected-origin actual-origin)))
       'remote-mismatch)
      ((not target) 'no-target)
      ((not target-sha) 'git-error)
      ((equal ref target-sha) 'ok)
      ((my-elpaca--git-success-p repo "merge-base" "--is-ancestor" ref target-sha)
       (setq count (my-elpaca--git-ahead-count repo (format "%s..%s" ref target-sha)))
       'update)
      ((my-elpaca--git-success-p repo "merge-base" "--is-ancestor" target-sha ref)
       'installed-ahead)
      (t 'diverged)))
    (list :id id
          :entry entry
          :elpaca e
          :repo repo
          :ref ref
          :target target
          :target-sha target-sha
          :target-recipe target-recipe
          :expected-origin expected-origin
          :actual-origin actual-origin
          :count count
          :status status
          :dirty dirty)))

(defun my-elpaca--dep-bump-items ()
  "Return dependency bump state for all locked packages."
  (mapcar #'my-elpaca--dep-bump-item (my-elpaca--locked-ids)))

(defun my-elpaca--fetch-repo (repo)
  "Fetch REPO's remotes and make ancestry/default-branch queries reliable.
Deepens a shallow clone (so `merge-base' can resolve) and records
origin's default branch (so `my-elpaca--remote-default-ref' resolves
without guessing main/master).  Returns non-nil on a successful fetch."
  (prog1 (my-elpaca--git-success-p repo "fetch" "--all" "--prune")
    (when (equal (my-elpaca--git-output repo "rev-parse" "--is-shallow-repository")
                 "true")
      (my-elpaca--git-success-p repo "fetch" "--unshallow"))
    (my-elpaca--git-success-p repo "remote" "set-head" "origin" "--auto")))

(defun my-elpaca-dep-bump-fetch-all ()
  "Fetch remotes for all installed locked packages."
  (interactive)
  (let ((count 0)
        failed)
    (dolist (item (my-elpaca--dep-bump-items))
      (when-let* ((repo (plist-get item :repo))
                  ((file-directory-p repo)))
        (if (my-elpaca--fetch-repo repo)
            (cl-incf count)
          (push (plist-get item :id) failed))))
    (if failed
        (message "Fetched %d repos; failed: %s"
                 count
                 (mapconcat #'symbol-name (nreverse failed) ", "))
      (message "Fetched %d locked package repos" count))))

(defun my-elpaca-dep-bump-fetch (id)
  "Fetch remotes for locked package ID."
  (interactive (list (my-elpaca--read-locked-package "Fetch locked package: ")))
  (let* ((item (my-elpaca--dep-bump-item id))
         (repo (plist-get item :repo)))
    (unless (and repo (file-directory-p repo))
      (user-error "No installed repo for %S" id))
    (unless (my-elpaca--fetch-repo repo)
      (user-error "Fetch failed for %S" id))
    (message "Fetched %S" id)))

(defun my-elpaca-dep-bump-list (&optional fetch)
  "Show locked dependency update candidates.
With prefix argument FETCH, fetch all locked package remotes first."
  (interactive "P")
  (when fetch
    (my-elpaca-dep-bump-fetch-all))
  (let* ((items (my-elpaca--dep-bump-items))
         (updates (cl-count 'update items :key (lambda (item) (plist-get item :status))))
         (omitted (cl-count-if
                   (lambda (item)
                     (memq (plist-get item :status) '(ok missing-package)))
                   items)))
    (with-current-buffer (get-buffer-create "*elpaca-dep-bumps*")
      (setq buffer-read-only nil)
      (erase-buffer)
      (insert (format "Elpaca locked dependency bumps (%d updates)\n\n" updates))
      (dolist (status '(update diverged installed-ahead remote-mismatch
                               tracked-dirty missing-package missing-repo no-ref
                               no-target git-error ok))
        (unless (memq status '(ok missing-package))
          (let ((matches (cl-remove-if-not
                          (lambda (item) (eq (plist-get item :status) status))
                          items)))
            (when matches
              (insert (format "%s\n" status))
              (dolist (item matches)
                (insert
                 (format "  %-24s %-14s %s -> %s%s\n"
                         (plist-get item :id)
                         (or (plist-get item :target) "")
                         (if-let* ((ref (plist-get item :ref)))
                             (substring ref 0 8)
                           "")
                         (if-let* ((target (plist-get item :target-sha)))
                             (substring target 0 8)
                           "")
                         (if-let* ((count (plist-get item :count)))
                             (format " (%d commits)" count)
                           "")))
                (when (eq (plist-get item :status) 'remote-mismatch)
                  (insert
                   (format "    origin: %s; recipe wants: %s\n"
                           (or (plist-get item :actual-origin) "?")
                           (or (plist-get item :expected-origin) "?")))))
              (insert "\n")))))
      (when (> omitted 0)
        (insert (format "Omitted %d ok/not-queued lock entries.\n" omitted)))
      (goto-char (point-min))
      (special-mode)
      (display-buffer (current-buffer)))))

(defun my-elpaca-dep-bump-log (id)
  "Show the locked-to-target commit log for package ID."
  (interactive (list (my-elpaca--read-locked-package "Log locked package: ")))
  (let* ((item (my-elpaca--dep-bump-item id))
         (repo (plist-get item :repo))
         (ref (plist-get item :ref))
         (target (plist-get item :target-sha)))
    (unless (and repo ref target)
      (user-error "No review range for %S" id))
    (with-current-buffer (get-buffer-create "*elpaca-dep-bump-log*")
      (setq buffer-read-only nil)
      (erase-buffer)
      (let ((default-directory repo))
        (unless (zerop (process-file "git" nil t nil "log" "--oneline" "--decorate"
                                     (format "%s..%s" ref target)))
          (user-error "git log failed for %S" id)))
      (goto-char (point-min))
      (special-mode)
      (display-buffer (current-buffer)))))

(defun my-elpaca-dep-bump-accept (id)
  "Accept the current default-remote target for locked package ID.
This checks out the target commit, queues a rebuild, and writes
`elpaca-lock-file'.  Note: when the installed commit is `installed-ahead'
of, or `diverged' from, the remote default, accepting moves the package
*onto the remote tip* — i.e. a downgrade/sideways move, not a fast-forward."
  (interactive (list (my-elpaca--read-locked-package "Accept bump for: ")))
  (let* ((item (my-elpaca--dep-bump-item id))
         (repo (plist-get item :repo))
         (target (plist-get item :target))
         (target-sha (plist-get item :target-sha))
         (status (plist-get item :status)))
    (unless (memq status '(update installed-ahead diverged))
      (user-error "No acceptable target for %S: %S" id status))
    (unless (yes-or-no-p
             (format "Checkout %S to %s (%s)%s? "
                     id
                     (substring target-sha 0 8)
                     target
                     (if (eq status 'update) "" " [NOT a fast-forward!]")))
      (user-error "Aborted"))
    (with-temp-buffer
      (let ((default-directory repo))
        (unless (zerop (process-file "git" nil t t "checkout" target-sha))
          (user-error "Checkout failed for %S: %s" id (string-trim (buffer-string))))))
    (elpaca-rebuild id)
    (elpaca-process-queues)
    (my-elpaca-write-lock-file)
    (message "Accepted %S at %s" id (substring target-sha 0 8))))

(defun my-elpaca--doctor-insert-section (title items)
  "Insert TITLE and ITEMS into current buffer."
  (when items
    (insert (format "%s\n" title))
    (dolist (item (nreverse items))
      (insert (format "  - %s\n" item)))
    (insert "\n")))

(defun my-elpaca-doctor ()
  "Report package-management issues for the current Elpaca workflow."
  (interactive)
  (let (lock-items sync-items config-items fork-items remote-items review-items)
    (dolist (entry (my-elpaca-lock-file-entries))
      (let ((id (car entry))
            (recipe (plist-get (cdr entry) :recipe)))
        (when (my-elpaca-own-recipe-p recipe)
          (push (format "%S is fork-managed but present in the lock" id) lock-items))))
    (dolist (item (my-elpaca--lock-sync-items))
      (pcase (plist-get item :status)
        ('ok nil)
        ('missing-package nil)
        (status
         (push (format "%S lock-sync status: %S" (plist-get item :id) status)
               sync-items))))
    (let* ((root (my-elpaca--repo-root))
           (dirty (my-elpaca--git-output root "status" "--porcelain" "--untracked-files=no"))
           (ahead (my-elpaca--git-ahead-count root "@{upstream}..HEAD")))
      (when (and dirty (not (string-empty-p dirty)))
        (push "config repo has tracked uncommitted changes" config-items))
      (when (and ahead (> ahead 0))
        (push (format "config repo has %d unpushed commit(s)" ahead) config-items)))
    (dolist (pair (elpaca--queued))
      (let* ((id (car pair))
             (e (cdr pair))
             (recipe (elpaca<-recipe e)))
        (cond
         ((and (not (my-elpaca-own-recipe-p recipe))
               (my-elpaca--recipe-has-owned-side-remote-p recipe))
          (push (format "%S has an ultronozm side remote but is not fork-managed" id)
                remote-items))
         ((my-elpaca-own-recipe-p recipe)
          (let* ((repo (my-elpaca--source-dir e))
                 (remotes (plist-get recipe :remotes))
                 (branch (and repo (file-directory-p repo)
                              (my-elpaca--git-output repo "branch" "--show-current"))))
            (cond
             ((not (and repo (file-directory-p repo)))
              (push (format "%S source repo is missing" id) fork-items))
             ((my-elpaca--tracked-dirty-p repo)
              (push (format "%S has tracked dirty changes" id) fork-items)))
            (when (and repo (file-directory-p repo))
              (when (and remotes
                         (not (equal (my-elpaca--remote-name (car remotes)) "origin")))
                (push (format "%S declares side remotes without \"origin\" first" id)
                      remote-items))
              ;; Verify each declared remote exists locally AND points where the
              ;; recipe says (catches origin pointing at upstream, or an upstream
              ;; remote left at a moved/old URL).
              (dolist (pair (cons
                             (cons "origin" (my-elpaca--repo-slug (plist-get recipe :repo)))
                             (cl-loop for spec in remotes
                                      when (consp spec)
                                      collect (cons (car spec)
                                                    (my-elpaca--repo-slug
                                                     (plist-get (cdr spec) :repo))))))
                (let* ((name (car pair))
                       (want (cdr pair))
                       (have (my-elpaca--git-output repo "remote" "get-url" name)))
                  (cond
                   ((not have)
                    (push (format "%S is missing local remote %s" id name) remote-items))
                   ((and want (not (equal want (my-elpaca--repo-slug have))))
                    (push (format "%S remote %s is %s, recipe wants %s"
                                  id name (my-elpaca--repo-slug have) want)
                          remote-items)))))
              (if (or (not branch) (string-empty-p branch))
                  (push (format "%S is detached" id) fork-items)
                (let* ((upstream (my-elpaca--git-output
                                  repo "rev-parse" "--abbrev-ref"
                                  "--symbolic-full-name" "@{upstream}"))
                       (expected (format "origin/%s" branch))
                       (ahead (my-elpaca--git-ahead-count repo "@{upstream}..HEAD"))
                       (behind (my-elpaca--git-ahead-count repo "HEAD..@{upstream}")))
                  (unless (equal upstream expected)
                    (push (format "%S tracks %s, expected %s" id upstream expected)
                          fork-items))
                  (when (and ahead (> ahead 0))
                    (push (format "%S has %d unpushed commit(s)" id ahead) fork-items))
                  (when (and behind (> behind 0))
                    (push (format "%S is %d commit(s) behind %s" id behind upstream)
                          fork-items))
                  (when-let* ((declared-branch (plist-get recipe :branch)))
                    (unless (my-elpaca--git-success-p
                             repo "rev-parse" "--verify" "--quiet"
                             (format "origin/%s" declared-branch))
                      (push (format "%S declares :branch %s but origin/%s is missing"
                                    id declared-branch declared-branch)
                            fork-items)))
                  (dolist (remote (delq nil (mapcar #'my-elpaca--remote-name remotes)))
                    (when (member remote my-elpaca-review-remotes)
                      ;; Compare against the side remote's *default* branch, not
                      ;; the fork's current branch name (they often differ).
                      (let* ((remote-ref (my-elpaca--remote-default-ref repo remote))
                             (backlog (and remote-ref
                                           (my-elpaca--git-ahead-count
                                            repo (format "HEAD..%s" remote-ref)))))
                        (when (and backlog (> backlog 0))
                          (push (format "%S has %d commit(s) available on %s"
                                        id backlog remote-ref)
                                review-items)))))))))))))
    (with-current-buffer (get-buffer-create "*elpaca-doctor*")
      (setq buffer-read-only nil)
      (erase-buffer)
      (insert "Elpaca doctor\n\n")
      (if (not (or lock-items sync-items config-items fork-items remote-items review-items))
          (insert "No issues found.\n")
        (my-elpaca--doctor-insert-section "Lock" lock-items)
        (my-elpaca--doctor-insert-section "Lock sync" sync-items)
        (my-elpaca--doctor-insert-section "Config repo" config-items)
        (my-elpaca--doctor-insert-section "Fork packages" fork-items)
        (my-elpaca--doctor-insert-section "Remote topology" remote-items)
        (my-elpaca--doctor-insert-section "Review backlog" review-items))
      (goto-char (point-min))
      (special-mode)
      (display-buffer (current-buffer)))))

(elpaca elpaca-use-package
  (elpaca-use-package-mode)
  (setq use-package-always-ensure t))

(keymap-global-set "s-r" #'elpaca-rebuild)

(elpaca-wait)

;; Fail loudly if elpaca-use-package didn't build.  When its build is
;; missing, `elpaca-use-package-mode' is undefined, `:ensure' silently
;; falls back to package.el, and every package declaration below errors
;; in a confusing cascade.  Surface the real cause instead.  Usual fix:
;; `M-x elpaca-rebuild RET elpaca-use-package', or delete its build dir
;; under `elpaca-builds-directory' and restart.
(unless (fboundp 'elpaca-use-package-mode)
  (display-warning
   'elpaca
   "elpaca-use-package failed to build: `elpaca-use-package-mode' is undefined.
All `:ensure' forms below will misbehave.  Fix with `M-x elpaca-rebuild
RET elpaca-use-package' (or delete its build dir and restart), then check
the *elpaca-log* buffer for the underlying build error."
   :emergency))

;; (error)

;;; exec-path-from-shell

;; This needs to come early so that environment variables are set up
;; properly (for copilot, latex, ...)

(use-package exec-path-from-shell
  :if (memq window-system '(mac ns x))
  :init
  ;; Use a non-interactive, non-login shell: it sources only ~/.zshenv,
  ;; which is where PATH/MANPATH *and* the secrets (API keys) are set.
  ;; This skips ~/.zshrc (conda/fzf/compinit, ~0.5s).  Keep the secrets
  ;; load in .zshenv, not .zshrc, or the keys below won't be picked up.
  (setq exec-path-from-shell-arguments nil)
  (setopt exec-path-from-shell-variables
          '("PATH" "MANPATH"
            "OPENAI_KEY" "OPENAI_API_KEY"
            "ANTHROPIC_KEY"
            "ASSIST_API_KEY"
            "GEMINI_KEY"
            "DEEPSEEK_KEY"
            "GITHUB_MCP_PAT"
            "TWITCH_OAUTH_TOKEN"))
  :config
  (exec-path-from-shell-initialize)
  (setopt elpaca-makeinfo-executable (executable-find "makeinfo"))
  (setopt elpaca-install-info-executable (executable-find "install-info"))
  (unless elpaca-makeinfo-executable
    (warn "makeinfo executable not found even after exec-path-from-shell"))
  (unless elpaca-install-info-executable
    (warn "install-info executable not found even after exec-path-from-shell")))

(defun my/shell-getenv (variable)
  "Return environment VARIABLE without invoking login shells from Tramp buffers.
Prefer the current Emacs process environment, which
`exec-path-from-shell-initialize' populates early in startup.  Only fall
back to `exec-path-from-shell-getenv' from local buffers."
  (or (getenv variable)
      (when (and (featurep 'exec-path-from-shell)
                 (not (file-remote-p default-directory)))
        (exec-path-from-shell-getenv variable))))

(elpaca-wait)

;;; lots of packages

(use-package compat
  :defer t)

(elpaca-wait)

(use-package diminish
  :demand t
  :config
  (diminish 'abbrev-mode "Ab")
  (diminish 'visual-line-mode)
  (dolist (mode '(reftex-mode
                  whitespace-mode))
    (with-eval-after-load 'mode
      (diminish mode)))
  (with-eval-after-load 'eldoc
    (diminish 'eldoc-mode))
  (with-eval-after-load 'buffer-face-mode
    (diminish 'buffer-face-mode))
  (with-eval-after-load 'outline
    (diminish 'outline-minor-mode))
  (with-eval-after-load 'follow
    (diminish 'follow-mode)))

(defun my/aggressive-indent-latex-tuning ()
  "Reduce aggressive-indent churn in LaTeX buffers."
  (setq-local aggressive-indent-sit-for-time 0.12)
  (setq-local aggressive-indent-protected-current-commands
              (cons 'dynexp-space aggressive-indent-protected-current-commands)))

(use-package aggressive-indent
  :defer t
  :diminish
  :hook
  ((emacs-lisp-mode LaTeX-mode rust-mode) . aggressive-indent-mode)
  (LaTeX-mode . my/aggressive-indent-latex-tuning)
  :config
  (setq aggressive-indent-dont-electric-modes t))

;; Remove "%n" from mode-line-modes -- I know when I'm narrowing.
(setq mode-line-modes (delete "%n" mode-line-modes))

;; Keep long buffer names from pushing PDF page numbers out of view.
;; A negative field width truncates the display, preserving faces and mouse maps.
(setq-default mode-line-format
              (mapcar (lambda (item)
                        (if (eq item 'mode-line-buffer-identification)
                            '(-40 ("" mode-line-buffer-identification))
                          item))
                      (default-value 'mode-line-format)))

(add-hook 'emacs-lisp-mode-hook (lambda () (setq mode-name "E")))
(add-hook 'lisp-interaction-mode-hook (lambda () (setq mode-name "LI")))

(with-eval-after-load 'tex-mode
  (add-hook 'LaTeX-mode-hook
            (lambda () (setq TeX-base-mode-name "L"))))
(use-package avy
  :custom
  (avy-single-candidate-jump nil)
  :config
  (setq
   avy-dispatch-alist
   '((?x . avy-action-kill-move)
     (?X . avy-action-kill-stay)
     (?t . avy-action-teleport)
     (?T . avy-action-teleport-whole-line)
     (?m . avy-action-mark)
     (?n . avy-action-copy)
     (?y . avy-action-yank)
     (?Y . avy-action-yank-whole-line)
     (?z . avy-action-zap-to-char)
     (?  . avy-action-embark)
     (?w . avy-action-easy-kill)
     (?K . avy-action-kill-whole-line)))
  (with-eval-after-load 'org
    (keymap-set org-mode-map "C-'" nil))


  (defun avy-action-embark (pt)
    (unwind-protect
        (save-excursion
          (goto-char pt)
          (embark-act))
      (select-window
       (cdr (ring-ref avy-ring 0))))
    t)

  (defun avy-action-easy-kill (pt)
    (unless (require 'easy-kill nil t)
      (user-error "Easy Kill not found, please install."))
    (cl-letf*
        ((bounds (if (use-region-p)
                     (prog1 (cons (region-beginning) (region-end))
                       (deactivate-mark))
                   (bounds-of-thing-at-point 'sexp)))
         (transpose-map
          (define-keymap
            "M-t" (lambda () (interactive "*")
                    (pcase-let ((`(,beg . ,end) (easy-kill--bounds)))
                      (transpose-regions (car bounds) (cdr bounds) beg end
                                         'leave-markers)))))
         ((symbol-function 'easy-kill-activate-keymap)
          (lambda ()
            (let ((map (easy-kill-map)))
              (set-transient-map
               (make-composed-keymap transpose-map map)
               (lambda ()
                 ;; Prevent any error from activating the keymap forever.
                 (condition-case err
                     (or (and (not (easy-kill-exit-p this-command))
                              (or (eq this-command
                                      (lookup-key map (this-single-command-keys)))
                                  (let ((cmd (key-binding
                                              (this-single-command-keys) nil t)))
                                    (command-remapping cmd nil (list map)))))
                         (ignore
                          (easy-kill-destroy-candidate)
                          (unless (or (easy-kill-get mark) (easy-kill-exit-p this-command))
                            (easy-kill-save-candidate))))
                   (error (message "%s:%s" this-command (error-message-string err))
                          nil)))
               (lambda ()
                 (let ((dat (ring-ref avy-ring 0)))
                   (select-frame-set-input-focus
                    (window-frame (cdr dat)))
                   (select-window (cdr dat))
                   (goto-char (car dat)))))))))
      (goto-char pt)
      (easy-kill)))

  (defun avy-action-teleport-whole-line (pt)
    (avy-action-kill-whole-line pt)
    (save-excursion (yank)) t)

  (defun avy-action-kill-whole-line (pt)
    (unwind-protect
        (save-excursion
          (goto-char pt)
          (kill-whole-line)
          (avy-resume))
      (select-window
       (cdr
        (ring-ref avy-ring 0))))
    t)

  (defun avy-action-yank-whole-line (pt)
    (avy-action-copy-whole-line pt)
    (save-excursion (yank))
    t)

  (defun avy-action-exchange (pt)
    "Exchange sexp at PT with the one at point."
    (set-mark pt)
    (transpose-sexps 0))

  :bind
  (("C-'" . avy-goto-char-timer)
   ("C-c /" . avy-goto-char-timer)
   ("C-;" . avy-goto-line)
   ("C-c g" . avy-goto-line)
   ("M-s M-p" . avy-goto-line-above)
   ("M-s M-n" . avy-goto-line-below)
   ("M-s C-w" . avy-kill-region)
   ("M-s M-w" . avy-kill-ring-save-region))
  (:map
   isearch-mode-map
   ("M-j" . avy-isearch)))

(use-package czm-misc
  :repo-scan
  :ensure (:host github :repo "ultronozm/czm-misc.el"
                 :depth nil
                 :inherit nil)
  :bind (("s-@" . czm-misc-split-window-below-variant)
	 ("s-#" . czm-misc-split-window-right-variant)
	 ("s-4" . czm-misc-double-split-window-below-and-delete)
	 ("s-5" . czm-misc-double-split-window-right-and-delete)
	 ("s-6" . czm-misc-delete-indentation-nil)
	 ("s-7" . czm-misc-delete-indentation-t)
	 ("C-w" . czm-misc-kill-or-delete-region)
	 ("C-x c" . czm-misc-clone-indirect-buffer-same-window)
	 ("M-o" . czm-misc-split-line-below)
	 ("C-S-SPC" . czm-misc-delete-horizontal-space-on-line)
	 ("s-j" . czm-misc-avy-jump)
	 ("s-c" . czm-misc-avy-copy)
	 ("C-x j" . czm-misc-dired-popup)
	 (:map minibuffer-local-map
               ("C-c d" . czm-misc-insert-date)))
  :init
  (keymap-set my-window-map "4" #'czm-misc-double-split-window-below-and-delete)
  (keymap-set my-window-map "5" #'czm-misc-double-split-window-right-and-delete))

(use-package pulsar
  :bind (("s-l" . pulsar-pulse-line))
  :config
  (dolist (fn '(avy-goto-line
                diff-hunk-prev
                diff-hunk-next
                diff-file-next
                diff-file-prev
                flycheck-previous-error
                flycheck-next-error))
    (add-to-list 'pulsar-pulse-functions fn))
  (pulsar-global-mode))

(use-package corfu
  :ensure t
  :hook
  (lean4-mode . corfu-mode)
  (emacs-lisp-mode . corfu-mode)
  (message-mode . corfu-mode)
  (eval-expression-minibuffer-setup . corfu-mode)
  :config
  (setq
   corfu-auto-delay 0.05
   corfu-auto t
   )
  :bind
  (:map
   corfu-map
   ("`" . corfu-next)
   ("~" . corfu-previous)
   ([remap next-line] . nil)
   ([remap move-beginning-of-line] . nil)
   ([remap move-end-of-line] . nil)
   ([remap beginning-of-buffer] . nil)
   ([remap end-of-buffer] . nil)
   ([remap scroll-up-command] . nil)
   ([remap scroll-down-command] . nil)
   ("<tab>" . nil)
   ("TAB" . nil)
   ("C-a" . nil)
   ("RET" . nil)
   ("C-M-i" . corfu-complete)
   ("C-M-RET" . corfu-insert)
   ("M-RET" . nil)
   ;; ("M-." . corfu-show-location)
   ;; ("M-h" . nil)
   ([remap next-line] . nil)
   ([remap previous-line] . nil)
   ;; ("M-." . corfu-info-location)
   ;; ("C-h" . corfu-info-documentation)
   ))

(use-package cape
  :defer 5
  :ensure t
  ;; Bind prefix keymap providing all Cape commands under a mnemonic key.
  ;; Press C-c p ? to for help.
  :bind ("C-c p" . cape-prefix-map) ;; Alternative keys: M-p, M-+, ...
  ;; Alternatively bind Cape commands individually.
  ;; :bind (("C-c p d" . cape-dabbrev)
  ;;        ("C-c p h" . cape-history)
  ;;        ("C-c p f" . cape-file)
  ;;        ...)
  :init
  ;; Add to the global default value of `completion-at-point-functions' which is
  ;; used by `completion-at-point'.  The order of the functions matters, the
  ;; first function returning a result wins.  Note that the list of buffer-local
  ;; completion functions takes precedence over the global list.
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-elisp-block)
  (add-hook 'completion-at-point-functions #'cape-elisp-symbol)
  (add-hook 'completion-at-point-functions #'cape-line)
  ;; (add-hook 'completion-at-point-functions #'cape-history)
  ;; ...
  )

(use-package vertico
  :ensure t
  :config (vertico-mode))

(use-package marginalia
  :ensure t
  :demand
  :config (marginalia-mode)
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle)))

(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic)))

(defun my-consult-line-from-isearch ()
  "Continue isearch with document search in LaTeX, or line search elsewhere."
  (interactive)
  (call-interactively
   (if (derived-mode-p 'LaTeX-mode 'latex-mode)
       #'my-consult-document
     #'consult-line)))

(use-package consult
  :ensure t
  :bind
  (("C-c M-x" . consult-mode-command)
   ("C-c i" . consult-info)
   ([remap repeat-complex-command] . consult-complex-command)
   ([remap switch-to-buffer] . consult-buffer)
   ([remap bookmark-jump] . consult-bookmark)
   ("s-i" . consult-bookmark)
   ([remap project-switch-to-buffer] . consult-project-buffer)
   ([remap jump-to-register] . consult-register-load)
   ([remap point-to-register] . consult-register-store)
   ("C-x r RET" . consult-register)
   ("s-t" . consult-register-load)
   ("s-T" . consult-register-store)
   ("C-s-t" . consult-register)
   ([remap yank-pop] . consult-yank-pop)
   ("M-g e" . consult-compile-error)
   ("M-g f" . consult-flymake)
   ([remap goto-line] . consult-goto-line)
   ("M-g o" . consult-outline)
   ("M-g m" . consult-mark)
   ("M-g k" . consult-global-mark)
   ("M-g i" . consult-imenu)
   ("M-g I" . consult-imenu-multi)
   ("M-s d" . consult-fd)
   ("M-s g" . consult-grep)
   ("M-s G" . consult-git-grep)
   ("M-s l" . consult-line)
   ("M-s L" . consult-line-multi)
   ("M-s k" . consult-keep-lines)
   ("M-s u" . consult-focus-lines)
   ("M-s e" . consult-isearch-history)
   :map isearch-mode-map
   ([remap isearch-edit-string] . consult-isearch-history)
   ("M-s l" . my-consult-line-from-isearch)
   ("M-s L" . consult-line-multi)
   :map minibuffer-local-map
   ("M-s" . consult-history)
   ("M-r" . consult-history))
  (:map project-prefix-map
        ("g" . consult-ripgrep)
        ("B" . my/consult-project-buffer-global))
  :init
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)
  (advice-add #'register-preview :override #'consult-register-window)
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)
  :config
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   consult-source-project-recent-file-hidden
   :preview-key '(:debounce 0.4 any))
  (setq consult-narrow-key "<")
  (setq completion-in-region-function
        (lambda (&rest args)
          (apply (if (bound-and-true-p vertico-mode)
                     #'consult-completion-in-region
                   #'completion--in-region)
                 args)))
  (with-eval-after-load 'project
    (add-to-list 'project-switch-commands '(consult-ripgrep "Ripgrep"))
    (setq project-switch-commands
          (cl-remove 'project-find-regexp project-switch-commands :key #'car))))

(defun my/consult-buffer-global ()
  "Run `consult-buffer' with all buffers."
  (interactive)
  (let ((consult-buffer-list-function #'buffer-list))
    (consult-buffer)))

(defun my/consult-buffer-local ()
  (interactive)
  (let ((consult-buffer-list-function #'bufferlo-local-buffers)
        (consult-buffer-sources '(consult-source-buffer)))
    (consult-buffer)))

(defun my/consult-project-buffer-global ()
  "Run `consult-project-buffer' without local `bufferlo' filtering."
  (interactive)
  (let ((consult-buffer-list-function #'buffer-list))
    (consult-project-buffer)))

(use-package bufferlo
  :ensure t
  :after consult
  :commands (bufferlo-local-buffers bufferlo-mode)
  :bind
  (("C-x B" . my/consult-buffer-global)
   ("C-x b" . my/consult-buffer-local)
   ("s-b" . my/consult-buffer-local))
  :config
  (setq consult-buffer-list-function #'bufferlo-local-buffers)
  (bufferlo-mode 1))

(with-eval-after-load 'consult-imenu
  (require 'cl-lib)
  (when-let* ((config (alist-get 'emacs-lisp-mode consult-imenu-config)))
    (let ((types (plist-get config :types)))
      (cl-pushnew '(?l "LLM Tools" font-lock-function-name-face) types
                  :test (lambda (a b) (eq (car a) (car b))))
      (setf (plist-get config :types) types))))

(defun consult-ripgrep-current-directory ()
  "Run consult-ripgrep in current directory.
Use \" -- ...\" in the minibuffer to append ripgrep flags."
  (interactive)
  (consult-ripgrep default-directory))

(defun consult-ripgrep--files (prompt files &optional default-extra-args)
  "Search FILES with PROMPT.
If DEFAULT-EXTRA-ARGS is non-nil, append them to `consult-ripgrep-args'."
  (let ((consult-ripgrep-args (if default-extra-args
                                  (concat consult-ripgrep-args " " default-extra-args)
                                consult-ripgrep-args)))
    (consult--grep prompt #'consult--ripgrep-make-builder files nil)))

(defun consult-ripgrep-org-logs ()
  "Search log-*.org files."
  (interactive)
  (consult-ripgrep--files
   "Ripgrep org notes"
   (directory-files "~/doit/" 'full "^log.*\\.org$")
   "-C3"))

(defun consult-ripgrep-todo-notes ()
  "Search todo note files."
  (interactive)
  (let ((files
         (append
          (my-doit-files
           '("todo.org" "projects.org" "reading.org" "trips.org"
             "proj-emacs-dev.org" "reference.org" "recruitment.org"))
          (list (expand-file-name "diary" user-emacs-directory)))))
    (consult-ripgrep--files
     "Ripgrep todo notes"
     files
     nil)))

(defun consult-ripgrep-config-files ()
  "Search config files."
  (interactive)
  (consult-ripgrep--files
   "Ripgrep config files"
   (mapcar (lambda (file)
             (expand-file-name file user-emacs-directory))
           '("~/.emacs.d/init.el" "~/.emacs.d/init-personal.el"))
   nil))

(defcustom my-python-venv-ripgrep-libs '("numpy" "matplotlib")
  "Top-level packages under site-packages to search."
  :type '(repeat string))

(defun my-python-venv--project-root ()
  (or (locate-dominating-file default-directory ".venv")
      (user-error "No .venv found above %S" default-directory)))

(defun my-python-venv--site-packages ()
  (let* ((root (my-python-venv--project-root))
         (libdir (expand-file-name ".venv/lib" root))
         (pyver (car (seq-filter (lambda (d) (string-prefix-p "python" d))
                                 (directory-files libdir nil "\\`python")))))
    (unless pyver (user-error "No python* dir under %s" libdir))
    (expand-file-name (concat ".venv/lib/" pyver "/site-packages") root)))

(defun my-consult-ripgrep-python-venv-libs ()
  (interactive)
  (let* ((dir (my-python-venv--site-packages))
         (globs (mapconcat (lambda (p) (format "--glob %s/**" (shell-quote-argument p)))
                           my-python-venv-ripgrep-libs
                           " "))
         (consult-ripgrep-args
          (concat consult-ripgrep-args " --no-ignore-parent " globs)))
    (consult-ripgrep dir)))

(defvar-keymap my-ripgrep-map
  :doc "Keymap for enhanced consult-ripgrep commands."
  "r" #'consult-ripgrep
  "d" #'consult-ripgrep-current-directory
  "l" #'consult-ripgrep-org-logs
  "t" #'consult-ripgrep-todo-notes
  "c" #'consult-ripgrep-config-files
  "v" #'my-consult-ripgrep-python-venv-libs)

(keymap-global-set "M-s r" my-ripgrep-map)

(use-package info-colors
  :ensure (:host github :repo "ubolonton/info-colors")
  :hook (Info-selection . info-colors-fontify-node))

(use-package ace-window
  :config
  ;; https://karthinks.com/software/emacs-window-management-almanac/#aw-select-the-completing-read-for-emacs-windows
  (defun ace-window-prefix ()
    "Use `ace-window' to display the buffer of the next command.
The next buffer is the buffer displayed by the next command invoked
immediately after this command (ignoring reading from the minibuffer).
Creates a new window before displaying the buffer.
When `switch-to-buffer-obey-display-actions' is non-nil,
`switch-to-buffer' commands are also supported."
    (interactive)
    (display-buffer-override-next-command
     (lambda (buffer _)
       (let (window type)
         (setq
          window (aw-select (propertize " ACE" 'face 'mode-line-highlight))
          type 'reuse)
         (cons window type)))
     nil "[ace-window]")
    (message "Use `ace-window' to display next command buffer..."))
  (when cfg-full
    (keymap-global-set "C-x o" #'ace-window))
  :bind
  ("C-x 4 o" . ace-window-prefix)
  ("C-x O" . ace-window-one-command))

;; https://karthinks.com/software/emacs-window-management-almanac/#aw-select-the-completing-read-for-emacs-windows
(defun ace-window-one-command ()
  (interactive)
  (require 'ace-window)
  (let ((win (aw-select " ACE")))
    (when (windowp win)
      (with-selected-window win
        (let* ((command (key-binding
                         (read-key-sequence
                          (format "Run in %s..." (buffer-name)))))
               (this-command command))
          (call-interactively command))))))


;; https://www.jamescherti.com/emacs-customize-ellipsis-outline-minor-mode/
(defun my-outline-set-global-ellipsis (ellipsis)
  "Apply the ellipsis ELLIPSIS to outline mode globally."
  (let* ((face-offset (* (face-id 'shadow) (ash 1 22)))
         (value (vconcat (mapcar (lambda (c) (+ face-offset c)) ellipsis))))
    (set-display-table-slot standard-display-table 'selective-display value)))

(my-outline-set-global-ellipsis " ▼ ")

(use-package-full outline-skip
  :repo-scan
  :after latex
  :ensure (:host github :repo "ultronozm/outline-skip.el"
                 :depth nil
                 :inherit nil)
  :hook (LaTeX-mode . outline-skip-mode))

(use-package-full perfect-margin
  :defer t
  :diminish
  :bind ("H-m" . perfect-margin-mode))

(use-package easy-kill
  :bind
  (([remap kill-ring-save] . easy-kill)
   ;; ([remap mark-sexp] . easy-mark)
   ))

(use-package wgrep ;; use C-c C-p in embark export following ripgrep
  :defer t)

(use-package which-key
  :diminish
  :config
  (which-key-mode))

(use-package ace-link ; activate using 'o' in info/help/(...)
  :defer 2
  :config
  (ace-link-setup-default))

(use-package eldoc-box
  :bind
  (:map global-map ("C-c e" . eldoc-box-help-at-point)))

(defun my-rust-hook ()
  "Custom configurations for Rust mode."
  (electric-indent-local-mode -1))

(use-package-full rust-mode
  :defer t
  :hook
  (rust-mode . eglot-ensure)
  (rust-mode . my-rust-hook))

(use-package xr
  :defer t
  :ensure (:host github :repo "mattiase/xr"))

(defun czm-lispy-comment-maybe ()
  "Comment the list at point, or self-insert."
  (interactive)
  (if (looking-at "(")
      (lispy-comment)
    (call-interactively #'self-insert-command)))

(use-package lispy
  :ensure t
  :commands (lispy-multiline
             lispy-split
             lispy-join
             lispy-slurp-or-barf-right
             lispy-slurp-or-barf-left
             lispy-splice
             lispy-comment
             lispy-clone
             lispy-tab
             lispy-move-up
             lispy-move-down)
  :bind
  (:map
   emacs-lisp-mode-map
   (";" . czm-lispy-comment-maybe)
   ("M-1" . lispy-describe-inline)
   ("M-2" . lispy-arglist-inline))
  :init
  (bind-keys
   :map structural-edit-map
   :repeat-map structural-edit-map
   :continue-only
   ("m" . lispy-multiline)
   ("j" . lispy-split)
   ("+" . lispy-join)
   (">" . lispy-slurp-or-barf-right)
   ("<" . lispy-slurp-or-barf-left)
   ("/" . lispy-splice)
   (";" . lispy-comment)
   ("c" . lispy-clone)
   ("<tab>" . lispy-tab)
   ("<up>" . lispy-move-up)
   ("<down>" . lispy-move-down)))

(defun czm-edebug-eval-hook ()
  (dolist (cmd '(lispy-mode copilot-mode aggressive-indent-mode))
    (when (fboundp cmd)
      (funcall cmd 0))))

(add-hook 'edebug-eval-mode-hook #'czm-edebug-eval-hook)

(use-package emacs-src-redirect
  :repo-scan
  :defer 1
  :ensure (:host github :repo "ultronozm/emacs-src-redirect.el" :depth nil
                 :inherit nil)
  :custom
  (emacs-src-redirect-lisp-dir "~/work/emacs/lisp")
  :config
  (emacs-src-redirect-mode))

(defun czm-xref-restrict-to-project-advice (orig-fun &rest args)
  "Advice to restrict xref searches to the current project root."
  (let ((project-vc-external-roots-function #'ignore))
    (apply orig-fun args)))

(define-minor-mode czm-xref-project-only-mode
  "Toggle xref searches between project-only and including external roots."
  :global t
  :lighter nil
  (if czm-xref-project-only-mode
      (advice-add 'xref-find-references :around #'czm-xref-restrict-to-project-advice)
    (advice-remove 'xref-find-references #'czm-xref-restrict-to-project-advice)))

(czm-xref-project-only-mode)

(use-package-full flycheck
  :ensure t
  :defer t
  :bind
  (:repeat-map
   flycheck-repeat-map
   ("C-c" . flycheck-compile)
   ("C-w" . flycheck-copy-errors-as-kill)
   ("?" . flycheck-describe-checker)
   ("C" . flycheck-clear)
   ("H" . display-local-help)
   ("V" . flycheck-version)
   ("c" . flycheck-buffer)
   ("e" . flycheck-explain-error-at-point)
   ("f" . attrap-flycheck)
   ("h" . flycheck-display-error-at-point)
   ("i" . flycheck-manual)
   ("l" . flycheck-list-errors)
   ("n" . flycheck-next-error)
   ("p" . flycheck-previous-error)
   ("s" . flycheck-select-checker)
   ("v" . flycheck-verify-setup)
   ("x" . flycheck-disable-checker))
  :config
  (setq flycheck-emacs-lisp-load-path 'inherit))

(defun my/flycheck-package-setup-maybe ()
  "Run `flycheck-package-setup' for file-visiting buffers only.
Keeps *scratch* (which runs `emacs-lisp-mode-hook' right after
startup) from dragging flycheck and package-lint into startup."
  (when buffer-file-name
    (flycheck-package-setup)))

(use-package-full flycheck-package
  :ensure t
  :defer t
  :hook
  (emacs-lisp-mode . my/flycheck-package-setup-maybe))

(use-package flymake
  :ensure nil
  :custom
  (flymake-mode-line-lighter "F")
  (flymake-show-diagnostics-at-end-of-line t)
  :bind
  (:map flymake-mode-map
        ("M-n" . flymake-goto-next-error)
        ("M-p" . flymake-goto-prev-error))
  (:repeat-map flymake-repeat-map
               ("n" . flymake-goto-next-error)
               ("p" . flymake-goto-prev-error)
               ("f" . attrap-flymake)
               ("M-n" . flymake-goto-next-error)
               ("M-p" . flymake-goto-prev-error)
               ("l" . flymake-show-buffer-diagnostics))
  :config
  (with-eval-after-load 'preview
    (dolist (cmd '(flymake-goto-next-error flymake-goto-prev-error))
      (add-to-list 'preview-auto-reveal-commands cmd)))
  (with-eval-after-load 'tex-fold
    (dolist (cmd '(flymake-goto-next-error flymake-goto-prev-error))
      (add-to-list 'TeX-fold-auto-reveal-commands cmd))))

(defun flymake-preserve-multiline--fix-entries (orig-fun diags project-root)
  "Show complete diagnostic messages in Flymake's diagnostic buffer.
Advice for `flymake--tabulated-entries-1' that prevents truncation
of multiline diagnostic messages."
  (cl-letf (((symbol-function 'flymake-diagnostic-oneliner)
             (lambda (diag &optional _) (flymake-diagnostic-text diag))))
    (funcall orig-fun diags project-root)))

(define-minor-mode flymake-preserve-multiline-mode
  "Show full multiline messages in Flymake diagnostics buffer.
When enabled, the Flymake diagnostics buffer will show complete
diagnostic messages, including line breaks, instead of truncating
them at the first newline."
  :global t
  :group 'flymake
  (if flymake-preserve-multiline-mode
      (advice-add 'flymake--tabulated-entries-1 :around
                  #'flymake-preserve-multiline--fix-entries)
    (advice-remove 'flymake--tabulated-entries-1
                   #'flymake-preserve-multiline--fix-entries)))

(use-package-full attrap
  :repo-scan
  :ensure (:host github
                 :repo "ultronozm/attrap"
                 :remotes ("origin" ("upstream" :repo "jyp/attrap"))
                 :depth nil
                 :inherit nil)
  :defer t
  :after flycheck
  :config
  (setq saved-match-data nil)
  (define-key flycheck-command-map "f" 'attrap-flycheck)
  (add-to-list 'attrap-flymake-backends-alist
               '(eglot-flymake-backend . attrap-python-fixer)))

(defun my/treesit-auto-enable-current-buffer ()
  "Install and activate the tree-sitter mode for the current buffer."
  (interactive)
  (require 'treesit-auto)
  (let* ((treesit-language-source-alist (treesit-auto--build-treesit-source-alist))
         (recipe (or (treesit-auto--get-mode-recipe)
                     (treesit-auto--get-buffer-recipe)))
         (lang (and recipe (treesit-auto-recipe-lang recipe)))
         (ts-mode (and recipe (treesit-auto-recipe-ts-mode recipe))))
    (unless recipe
      (user-error "No treesit-auto recipe for %s" major-mode))
    (dolist (req-lang (ensure-list (treesit-auto-recipe-requires recipe)))
      (unless (treesit-ready-p req-lang t)
        (treesit-auto--prompt-to-install-package req-lang)))
    (unless (treesit-ready-p lang t)
      (treesit-auto--prompt-to-install-package lang))
    (treesit-auto-add-to-auto-mode-alist (list lang))
    (unless (fboundp ts-mode)
      (user-error "Mode not available: %S" ts-mode))
    (funcall ts-mode)))

(use-package treesit-auto
  :defer t
  :custom
  (treesit-auto-install 'prompt)
  (treesit-auto-langs
   '(awk bash bibtex blueprint c-sharp clojure cmake commonlisp css dart
         dockerfile elixir glsl go gomod heex html janet java javascript
         json julia kotlin latex lua magik make markdown nix nu org perl
         proto python r ruby rust scala sql surface toml tsx typescript
         typst verilog vhdl vue wast wat wgsl yaml)))

(use-package eglot
  :ensure nil
  :bind
  (:map eglot-mode-map
        ("C-c C-q" . eglot-code-action-quickfix)
        ("C-c C-a" . eglot-code-actions)))

(use-package-full consult-abbrev
  :repo-scan
  :defer t
  :ensure (:host github :repo "ultronozm/consult-abbrev.el" :depth nil
                 :inherit nil))

(use-package czm-spell
  :repo-scan
  :defer 10
  :ensure (:host github :repo "ultronozm/czm-spell.el" :depth nil
                 :inherit nil)
  ;; :after latex
  :bind ("s-;" . czm-spell-then-abbrev)
  ;; :bind ("s-;" . czm-spell-correct-backward-lines)
  :config
  (with-eval-after-load 'tex-ispell
    (TeX-ispell-skip-setcar
     '(("\\\\eqref"  ispell-tex-arg-end 1)
       ("\\\\mathrm" ispell-tex-arg-end 1)))))

(use-package typescript-mode
  :ensure t
  :defer t)

(use-package-full julia-ts-mode
  :ensure (:host github :repo "JuliaEditorSupport/julia-ts-mode"
                 :depth nil)
  :mode "\\.jl$")

(use-package-full eglot-jl
  :defer t
  :config
  (eglot-jl-init))

(use-package-full nerd-icons
  :defer t
  :ensure t)

(use-package-full nerd-icons-completion
  :defer t
  :ensure t
  :after marginalia
  :config
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup))

(use-package-full nerd-icons-dired
  :defer t
  :ensure t
  :hook
  (dired-mode . nerd-icons-dired-mode))

(use-package-full dired-du
  :defer t
  ;; important to use `dired-omit-mode' to avoid performance issues
  ;; with `..'
  :custom
  (dired-du-bind-count-sizes nil)
  (dired-du-bind-human-toggle nil)
  (dired-du-bind-mode t))

(add-to-list 'major-mode-remap-defaults '(markdown-mode))

(use-package-full debbugs
  :defer t
  ;; debbugs is a GNU ELPA package; let elpaca's GNU ELPA menu supply the
  ;; recipe (the old github "emacs-mirror/debbugs" repo 404s).
  :ensure t
  :custom
  (debbugs-gnu-mail-backend 'rmail)
  (debbugs-cache-expiry nil))

(use-package-full bug-reference
  :ensure nil
  :config
  (defun czm/bug-reference-vc-log-local-only ()
    (unless (file-remote-p default-directory)
      (bug-reference-mode 1)))
  (add-hook 'vc-git-region-history-mode-hook #'czm/bug-reference-vc-log-local-only)
  (add-hook 'vc-git-log-view-mode-hook #'czm/bug-reference-vc-log-local-only)
  (keymap-set bug-reference-map "C-c C-o" #'bug-reference-push-button))

(defun czm/vc-dir-remote-tweaks ()
  (when (file-remote-p default-directory)
    (setq-local vc-dir-show-outgoing-count nil)
    (setq-local vc-git-show-stash nil)))

(add-hook 'vc-dir-mode-hook #'czm/vc-dir-remote-tweaks)

(defun my/disable-vertico-for-debbugs-search (orig-fun &rest args)
  "Temporarily disable Vertico while executing `debbugs-gnu-search'."
  (let ((old-completing-read-function completing-read-function)
        (old-completion-in-region-function completion-in-region-function))
    (unwind-protect
        (progn
          (setq completing-read-function #'completing-read-default
                completion-in-region-function #'completion--in-region)
          (apply orig-fun args))
      (setq completing-read-function old-completing-read-function
            completion-in-region-function old-completion-in-region-function))))

(advice-add 'debbugs-gnu-search :around #'my/disable-vertico-for-debbugs-search)
(advice-add 'debbugs-gnu-bugs :around #'my/disable-vertico-for-debbugs-search)

;;; embark

(use-package embark
  :repo-scan
  :ensure (:host github
                 :repo "ultronozm/embark"
                 :remotes ("origin" ("upstream" :repo "oantolin/embark"))
                 :depth nil
                 :inherit nil)
  :init
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  (defun my-embark-dwim-or-act (arg)
    "Run `embark-dwim'; with prefix ARG run `embark-act'."
    (interactive "P")
    (if arg
        (call-interactively #'embark-act)
      (call-interactively #'embark-dwim)))
  :bind
  (("C-." . embark-act)
   ("C-c ." . embark-act)
   ("M-." . my-embark-dwim-or-act)
   ("C-h B" . embark-bindings)))

(use-package embark-consult
  :ensure (:host github
                 :repo "ultronozm/embark"
                 :files ("embark-consult.el")
                 :remotes ("origin" ("upstream" :repo "oantolin/embark"))
                 :depth nil
                 :inherit nil)
  ;; only need to install it, embark loads it after consult if found
  :after (embark consult))

(defun my-embark-copy-library-path (library)
  "Copy the file path of Emacs Lisp LIBRARY to the kill ring."
  (interactive "sLocate library: ")
  (let ((path (find-library-name library)))
    (unless path
      (user-error "Cannot locate library `%s'" library))
    (kill-new path)
    (message "%s" path)))

(defconst my-embark-file-line-location-regexp
  "\\`\\(.+\\):\\([0-9]+\\)\\(?::\\([0-9]+\\)\\)?\\'"
  "Regexp matching FILE:LINE and FILE:LINE:COLUMN locations.")

(defun my-embark--sanitize-file-line-location (location)
  "Drop trailing punctuation from LOCATION."
  (replace-regexp-in-string "[.,;!?)}\\]>\"']+\\'" "" location))

(defun my-embark--parse-file-line-location (location)
  "Parse LOCATION and return a list (FILE LINE COLUMN)."
  (setq location (my-embark--sanitize-file-line-location location))
  (unless (and (stringp location)
               (string-match my-embark-file-line-location-regexp location))
    (user-error "Not a file location: %s" location))
  (let ((file (expand-file-name (match-string 1 location)))
        (line (max 1 (string-to-number (match-string 2 location))))
        (column (and (match-string 3 location)
                     (string-to-number (match-string 3 location)))))
    (list file line column)))

(defun my-embark--visit-file-line-location (location finder)
  "Open LOCATION with FINDER and move point to its line and column."
  (pcase-let ((`(,file ,line ,column)
               (my-embark--parse-file-line-location location)))
    (unless (file-exists-p file)
      (user-error "File does not exist: %s" file))
    (when (fboundp 'xref-push-marker-stack)
      (xref-push-marker-stack))
    (funcall finder file)
    (goto-char (point-min))
    (forward-line (1- line))
    (when column
      (move-to-column (max 0 (1- column))))))

(defun my-embark-find-file-line (location)
  "Visit LOCATION in the current window."
  (interactive "sFind location (FILE:LINE[:COLUMN]): ")
  (my-embark--visit-file-line-location location #'find-file))

(defun my-embark-find-file-line-other-window (location)
  "Visit LOCATION in another window."
  (interactive "sFind location in other window (FILE:LINE[:COLUMN]): ")
  (my-embark--visit-file-line-location location #'find-file-other-window))

(defun my-embark-target-file-line-at-point ()
  "Target FILE:LINE or FILE:LINE:COLUMN text at point."
  (when-let* ((raw (thing-at-point 'filename t))
              (location (my-embark--sanitize-file-line-location
                         (substring-no-properties raw)))
              (bounds (bounds-of-thing-at-point 'filename))
              ((string-match my-embark-file-line-location-regexp location))
              (file (expand-file-name (match-string 1 location)))
              ((file-exists-p file)))
    `(file-line ,location ,@bounds)))

(defun my-embark--insert-target-finder-before (finder before)
  "Insert FINDER in `embark-target-finders' before BEFORE."
  (setq embark-target-finders
        (let ((finders (remq finder embark-target-finders))
              (result nil)
              (inserted nil))
          (dolist (fn finders)
            (when (and (not inserted) (eq fn before))
              (push finder result)
              (setq inserted t))
            (push fn result))
          (unless inserted
            (push finder result))
          (nreverse result))))

(defvar my-embark-file-line-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "RET" #'my-embark-find-file-line)
    (keymap-set map "f" #'my-embark-find-file-line)
    (keymap-set map "o" #'my-embark-find-file-line-other-window)
    map)
  "Keymap for Embark actions on FILE:LINE targets.")

(with-eval-after-load 'embark
  (set-keymap-parent my-embark-file-line-map embark-general-map)
  (add-to-list 'embark-keymap-alist '(file-line my-embark-file-line-map))
  (my-embark--insert-target-finder-before
   #'my-embark-target-file-line-at-point
   #'embark-target-file-at-point)
  (keymap-set embark-library-map "W" #'my-embark-copy-library-path))

;;; pdf

(defun my/pdf-tools-copy-server-into-build (elpaca)
  "Copy pdf-tools server sources into ELPACA's build directory."
  (let* ((source-dir (my-elpaca--source-dir elpaca))
         (build-dir (elpaca<-build-dir elpaca))
         (src (expand-file-name "server" source-dir))
         (dst (expand-file-name "build/server" build-dir)))
    (unless (file-directory-p src)
      (error "pdf-tools: missing server sources: %s" src))
    (when (file-exists-p dst)
      (cond
       ((file-symlink-p dst) (delete-file dst))
       ((file-directory-p dst) (delete-directory dst t))
       (t (delete-file dst))))
    (make-directory (file-name-directory dst) t)
    (copy-directory src dst t t t)
    ;; Regenerate autotools outputs in the copied tree so builds do not depend
    ;; on stale files like `aclocal-1.16' from the source checkout.
    (when (executable-find "autoreconf")
      (let ((default-directory dst))
        (unless (zerop (call-process "autoreconf" nil "*elpaca pdf-tools autoreconf*" t "-i"))
          (error "pdf-tools: autoreconf failed in %s" default-directory)))))
  (elpaca-continue elpaca))

(use-package-full pdf-tools
  ;; :disabled
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :ensure (:host github :repo "ultronozm/pdf-tools"
                 ;; "origin" first so the branch tracks origin/fix/window-args
                 ;; (our fork), not upstream/fix/window-args (vedang).
                 :remotes ("origin" ("upstream" :repo "vedang/pdf-tools"))
                 :branch "fix/window-args"
                 :depth nil
                 :inherit nil
                 ;; :remotes (("orgtre" :repo "orgtre/pdf-tools"))
                 ;; pdf-tools builds `epdfinfo' from `build/server'.  Copy the
                 ;; server tree into `builds/' so autotools writes there instead
                 ;; of through Elpaca's symlinks into `repos/'.
                 :build (:after elpaca-build-link my/pdf-tools-copy-server-into-build))
  :custom
  (TeX-view-program-selection '((output-pdf "PDF Tools")))
  (pdf-view-midnight-colors '("#DCDCCC" . "#383838"))
  ;; (pdf-annot-tweak-tooltips nil)
  :bind
  (:map pdf-view-mode-map
        ("j" . pdf-view-jump-to-register)
        ("y" . image-previous-line)
        ("<down>" . nil)
        ("<up>" . nil)
        ("<remap> <scroll-up-command>" . pdf-view-scroll-up-or-next-page)
        ("<remap> <scroll-down-command>" . pdf-view-scroll-down-or-previous-page)
        ("C-c g" . pdf-view-goto-page)
        ([remap jump-to-register] . pdf-view-jump-to-register)
        ([remap point-to-register] . pdf-view-position-to-register)
        ("s-t" . pdf-view-jump-to-register)
        ("s-T" . pdf-view-position-to-register))
  :config
  (add-to-list 'global-auto-revert-ignore-modes 'pdf-view-mode)
  (pdf-tools-install :no-query)
  (require 'pdf-occur)
  ;; (add-hook 'pdf-view-mode-hook #'pdf-view-roll-minor-mode)
  )

(defun my/pdf-annot-setup (_a)
  (LaTeX-mode)
  (my/maybe-set-preview-master-local)
  (preview-auto-mode))

(setq pdf-annot-edit-contents-setup-function #'my/pdf-annot-setup)

(use-package-full doc-view-follow
  :repo-scan
  :defer t
  :ensure (:host github :repo "ultronozm/doc-view-follow.el" :depth nil
                 :inherit nil)
  :custom (doc-view-follow-hijack t))

(use-package-full pdf-extract
  :defer t
  :repo-scan
  :ensure (:host github :repo "ultronozm/pdf-extract.el"
                 :inherit nil))

(use-package-full pdf-tools-org-extract
  :repo-scan
  :after pdf-annot
  :demand
  :ensure (:host github :repo "ultronozm/pdf-tools-org-extract.el"
                 :depth nil)
  :bind (:map pdf-view-mode-map
              ("C-c C-a e" . pdf-tools-org-extract-annotations)))

(defvar czm--pdf-midnight-applied (make-hash-table :test #'equal)
  "Map server file name to the epdfinfo queue its midnight colors were set on.")

(defun czm--pdf-midnight-options ()
  (list :render/foreground (or (car pdf-view-midnight-colors) "black")
        :render/background (or (cdr pdf-view-midnight-colors) "white")
        :render/gamma pdf-view-midnight-gamma
        :render/gammabeforeinvert pdf-view-midnight-gamma-before-invert
        :render/usecolors (if pdf-view-midnight-invert 2 1)))

(defun czm--pdf-midnight-before-query (cmd &rest args)
  "Re-apply midnight colors before rendering if the server lost them.
epdfinfo keeps render options per open document, so they vanish when
the document is closed (e.g., another buffer on the same file is
killed) or the server restarts, while `pdf-view-midnight-minor-mode'
stays on.  Track the queue each file was configured on, and set the
options again before any render on a different queue or after a close."
  (when (and global-pdf-view-midnight-minor-mode
             (string-prefix-p "renderpage" (format "%s" cmd))
             (stringp (car args)))
    (let ((file (car args)))
      ;; Replace a dead server's queue now, so the comparison sees it.
      (pdf-info-process-assert-running)
      (unless (and (gethash file czm--pdf-midnight-applied)
                   (eq (gethash file czm--pdf-midnight-applied)
                       pdf-info--queue))
        (let ((pdf-info-asynchronous nil))
          (apply #'pdf-info-setoptions file (czm--pdf-midnight-options)))
        (puthash file pdf-info--queue czm--pdf-midnight-applied)))))

(defun czm--pdf-midnight-forget (&optional file-or-buffer)
  (ignore-errors
    (remhash (pdf-info--normalize-file-or-buffer file-or-buffer)
             czm--pdf-midnight-applied)))

(with-eval-after-load 'pdf-info
  (advice-add 'pdf-info-query :before #'czm--pdf-midnight-before-query)
  (advice-add 'pdf-info-close :before #'czm--pdf-midnight-forget))

(defun czm--pdf-view-set-midnight (enable)
  (condition-case err
      (pdf-view-midnight-minor-mode (if enable 1 -1))
    (error
     (message "PDF midnight toggle failed in %s: %s"
              (buffer-name) (error-message-string err)))))

(defun czm--pdf-view-midnight-setup ()
  (when global-pdf-view-midnight-minor-mode
    (czm--pdf-view-set-midnight t)))

(add-hook 'pdf-view-mode-hook #'czm--pdf-view-midnight-setup)

(define-minor-mode global-pdf-view-midnight-minor-mode
  "Toggle PDF-View-Midnight mode in all PDF buffers.
When enabled, automatically turns on `pdf-view-midnight-minor-mode'
in all current and future PDF buffers, and restores the colors
before rendering whenever epdfinfo has lost them."
  :global t
  :init-value nil
  (clrhash czm--pdf-midnight-applied)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'pdf-view-mode)
        (czm--pdf-view-set-midnight global-pdf-view-midnight-minor-mode)))))

;;; translation

(use-package-full gt
  :defer t
  :config
  (setq gt-langs '(da en fr de))
  (setq gt-default-translator 
        (gt-translator 
         :taker (gt-taker :langs '(da en fr de) :text 'paragraph)  ; Match your gt-langs
         :engines (gt-google-engine)
         :render (gt-buffer-render)))
  (setopt gt-buffer-render-window-config
          '((display-buffer-reuse-window display-buffer-below-selected)
            (window-height . 0.25)))
  (with-eval-after-load 'view-mode
    (keymap-set view-mode-map "t" #'gt-translate))
  :bind
  (("C-z t" . gt-translate)
   ("C-z T" . gt-eldoc-mode)))

;; (gt-start
;;  (gt-translator
;;   :taker (gt-taker :langs '(fr en) :text 'buffer)
;;   :engines (gt-google-engine)
;;   :render (gt-buffer-render)))

(defun gt-eldoc-documentation-function (callback)
  "Return translation at point via eldoc's callback mechanism."
  (condition-case nil
      (let* ((translator (clone gt-default-translator))
             (render-fn
              (lambda (fn)
                (let (result)
                  (funcall fn
                           (lambda (s) (setq result s)))
                  (when (and callback result)
                    (funcall callback result
                             :face 'font-lock-doc-face)))))
             (slot-set nil))
        (dolist (slot '(render renderer))
          (unless slot-set
            (condition-case nil
                (progn
                  (setf (slot-value translator slot) render-fn)
                  (setq slot-set t))
              (invalid-slot-name nil))))
        (when slot-set
          (gt-start translator)))
    (error nil))
  nil)

;;;###autoload
(define-minor-mode gt-eldoc-mode
  "Minor mode to show translations via eldoc."
  :lighter " GT-ElDoc"
  (if gt-eldoc-mode
      (add-hook 'eldoc-documentation-functions #'gt-eldoc-documentation-function nil t)
    (remove-hook 'eldoc-documentation-functions #'gt-eldoc-documentation-function t)))

;;; org

;; https://lists.gnu.org/archive/html/bug-gnu-emacs/2024-06/msg01858.html
(use-package org
  :ensure nil
  :defer t)

(defun my/set-TeX-master-preview ()
  (interactive)
  (my/maybe-set-preview-master-local))

(defun my/org-schedule-and-refile ()
  "Schedule the current heading and refile it to the Work node."
  (interactive)
  (call-interactively #'org-schedule)
  (let* ((org-refile-target-verify-function
          (lambda () (string= (nth 4 (org-heading-components)) "Work")))
         (rfloc (car (org-refile-get-targets))))
    (when rfloc
      (org-refile nil nil rfloc))))

(defvar my/last-src-language "elisp"
  "The most recently used language in source blocks.")

(defun my/org-escape-org-elements (text)
  "Escape org syntax elements in TEXT.
Prevents asterisks at the beginning of a line from becoming headings
and protects #+begin/#+end blocks from being interpreted as org syntax."
  (let ((processed-text text))
    ;; Escape headings (lines starting with asterisks)
    (setq processed-text (replace-regexp-in-string "^\\(\\*+\\)" ",\\1" processed-text))
    ;; Escape #+begin_ and #+end_ blocks
    (setq processed-text (replace-regexp-in-string "^\\(#\\+begin_\\)" ",\\1" processed-text))
    (setq processed-text (replace-regexp-in-string "^\\(#\\+end_\\)" ",\\1" processed-text))
    processed-text))

(defun my/org-insert-block-with-yank (block-type &optional language)
  "Insert an org block of BLOCK-TYPE with yanked content.
If LANGUAGE is provided, use it for source blocks.
Automatically clean up extra newlines at boundaries and escape org syntax."
  (push-mark)
  (let* ((raw-content (string-trim (current-kill 0)))
         (escaped-content (my/org-escape-org-elements raw-content)))
    (if (equal block-type "src")
        (progn
          (setq my/last-src-language language)
          (insert (format "#+begin_src %s\n%s\n#+end_src" language escaped-content)))
      (insert (format "#+begin_%s\n%s\n#+end_%s" block-type escaped-content block-type)))
    (org-edit-special)
    (org-edit-src-exit)
    (forward-line 2)
    (newline)))

(defun my/org-insert-example-with-yank ()
  "Insert an example block with yanked content.
The content is escaped to prevent org syntax interpretation."
  (interactive)
  (my/org-insert-block-with-yank "example"))

(defun my/org-insert-src-with-yank (language)
  "Insert a source block with yanked content and specified LANGUAGE.
The content is escaped to prevent org syntax interpretation."
  (interactive
   (list (read-string (format "Language (%s): " my/last-src-language)
                      nil nil my/last-src-language)))
  (my/org-insert-block-with-yank "src" language))


(defun czm-org-preview-setup ()
  "Set up org-mode buffer for use with preview-auto-mode."
  (my/maybe-set-preview-master-local)
  (setq-local preview-tailor-local-multiplier 0.7))

(defun my-markdown-hook ()
  (my/maybe-set-preview-master-local)
  (setq-local preview-tailor-local-multiplier 0.7))

(add-hook 'markdown-mode-hook #'my-markdown-hook)
(add-to-list 'major-mode-remap-alist '(markdown-ts-mode . markdown-mode))
(setq auto-mode-alist
      (delete '("\\.\\(?:md\\|markdown\\|mkd\\|mdown\\|mkdn\\|mdwn\\)\\'" . markdown-ts-mode)
              auto-mode-alist))

(defun czm-diff-preview-setup ()
  "Set up diff buffer for use with preview-auto-mode."
  (my/maybe-set-preview-master-local)
  (setq-local preview-tailor-local-multiplier 0.7))

(add-hook 'diff-mode-hook #'czm-diff-preview-setup)

(defvar-local my/texlike--saved-local-abbrev-table nil)

(define-minor-mode my/texlike-mode
  "TeX-like abbrevs + navigation anywhere."
  :lighter " TeXlike"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "SPC") #'dynexp-space)
            (define-key map (kbd "TAB") #'dynexp-next)
            map)
  (if my/texlike-mode
      (progn
        (setq my/texlike--saved-local-abbrev-table local-abbrev-table)
        (setq-local abbrev-mode t)
        (when (boundp 'LaTeX-mode-abbrev-table)
          (let ((table (make-abbrev-table)))
            (abbrev-table-put table :parents (delq nil (list local-abbrev-table LaTeX-mode-abbrev-table)))
            (setq-local local-abbrev-table table)))
        (when (fboundp 'tex-parens-mode)
          (tex-parens-mode 1)))
    (when (fboundp 'tex-parens-mode)
      (tex-parens-mode 0))
    (setq-local local-abbrev-table my/texlike--saved-local-abbrev-table)))

(keymap-global-set "H-o" #'my/texlike-mode)

(use-package org
  :ensure nil
  :hook
  (org-mode . visual-line-mode)
  (org-mode . (lambda () (setq fill-column 999999)))
  (org-mode . abbrev-mode)
  (org-mode . czm-org-preview-setup)
  :bind
  (:map org-mode-map
        ("C-c 1" .
         (lambda() (interactive)
           (progn
             (insert "#+begin_src latex")
             (newline))))
        ("C-c 2" .
         (lambda() (interactive)
           (progn
             (insert "#+end_src")
             (newline))))
        ("M-{" . org-backward-paragraph)
        ("M-}" . org-forward-paragraph)
        ("C-c C-' e" . my/org-insert-example-with-yank)
        ("C-c C-' s" . my/org-insert-src-with-yank))
  (:repeat-map
   org-paragraph-repeat-map
   ("]" . org-forward-paragraph)
   ("}" . org-forward-paragraph)
   ("[" . org-backward-paragraph)
   ("{" . org-backward-paragraph)
   :continue-only
   ("M-h" . mark-paragraph)
   ("h" . mark-paragraph)
   ("w" . kill-region)
   ("M-w" . kill-ring-save)
   ("y" . yank)
   ("C-/" . undo)
   ("t" . transpose-paragraphs)
   ("q" . fill-previous-paragraph))
  (:map org-mode-map
        ("C-c M-n" . org-forward-element)
        ("C-c M-p" . org-backward-element)
        :repeat-map org-element-repeat-map
        ("n" . org-forward-element)
        ("p" . org-backward-element)
        ("u" . org-up-element)
        ("g" . org-down-element)
        :continue-only
        ("h" . org-mark-element)
        ("t" . org-transpose-element)
        ("w" . kill-region)
        ("M-w" . kill-ring-save)
        ("y" . yank)
        ("C-/" . undo)
        ("f" . org-drag-element-forward)
        ("b" . org-drag-element-backward))
  :config
  (setopt org-hide-emphasis-markers t)
  (setopt org-agenda-custom-commands
          (append
           '(("f" "Today and active work"
              ((agenda "" ((org-agenda-span 1)
                           (org-agenda-start-with-log-mode nil)
                           (org-agenda-use-time-grid nil)
                           (org-agenda-skip-scheduled-if-deadline-is-shown t)
                           (org-agenda-start-day nil)
                           (org-agenda-start-on-weekday nil)
                           (org-agenda-overriding-header "Today and due reminders")))
               (tags "active"
                     ((org-agenda-files (list (my-doit-file "todo.org")))
                      (org-agenda-overriding-header "Current projects — choose at most three actions"))))
              ((org-agenda-start-with-log-mode nil)))
             ("n" "Agenda and all TODOs"
              ((agenda "")
               (todo "TODO")
               (tags "CLOSED>=\"<today>\""
                     ((org-agenda-overriding-header "\nCompleted today\n"))))))
           (when-let* ((trips-file (my-doit-file "trips.org")))
             `(("y" "Year view"
                ((agenda ""
                         ((org-agenda-files (list ,trips-file))
                          (org-agenda-span 365)
                          (org-agenda-start-on-weekday nil)
                          (org-agenda-start-day (format-time-string "%Y-%m-%d"))
                          (org-agenda-prefix-format
                           '((agenda . "  %-12:c%?-12t%6e  %s")))
                          (org-agenda-show-all-dates nil)
                          (diary-show-holidays-flag nil)
                          (org-agenda-include-diary t))))
                ((org-agenda-skip-function
                  '(org-agenda-skip-entry-if 'todo 'done))))))
           (when-let* ((emacs-dev-file (my-doit-file "proj-emacs-dev.org")))
             `(("e" "Emacs dev pipeline"
                ((todo "READY" ((org-agenda-overriding-header "Ready to send")))
                 (todo "REVIEW" ((org-agenda-overriding-header "Needs your review")))
                 (todo "STARTED" ((org-agenda-overriding-header "In progress")))
                 (todo "TODO" ((org-agenda-overriding-header "Picked up, not begun")))
                 (todo "SENT" ((org-agenda-overriding-header "Sent; waiting on upstream"))))
                ((org-agenda-files (list ,emacs-dev-file))))))))
  (setopt org-default-notes-file (or (my-doit-file "todo.org")
                                     (expand-file-name "notes.org" user-emacs-directory)))
  (setopt org-directory "~/")
  (setopt org-agenda-files (my-doit-files
                            '("todo.org" "projects.org" "reading.org"
                              "trips.org" "proj-emacs-dev.org")))
  (setopt org-goto-auto-isearch nil)
  (setopt org-agenda-include-diary t)
  (setopt org-babel-load-languages '((latex . t) (emacs-lisp . t)
                                     (python . t) (R . t)
                                     (shell . t) (sql . t)))
  (setopt org-babel-python-command "python3")
  (setopt org-confirm-babel-evaluate nil)
  (setopt org-link-elisp-confirm-function nil)
  (setopt org-enforce-todo-dependencies t)
  (setopt org-hide-leading-stars t)
  (setopt org-list-allow-alphabetical t)
  (setopt org-refile-targets
          (append
           '((nil :level . 1))
           (when (my-setting-string 'my-doit-dir)
             `((,(my-doit-files '("reading.org" "trips.org" "projects.org"))
                :level . 1)
               (,(my-doit-files '("proj-emacs-dev.org")) :maxlevel . 2)
               (,(my-doit-files '("reference.org")) :level . 1)
               (,(my-doit-files '("appointments.org")) :level . 1)))))
  (setopt org-refile-use-outline-path nil)
  ;; should add to list:  (org-speed-commands '(("B" . org-tree-to-indirect-buffer)))
  (setopt org-agenda-skip-deadline-if-done t)
  (setopt org-src-preserve-indentation t)
  (setopt org-agenda-skip-scheduled-if-done t)
  (setopt org-agenda-prefix-format
          '((agenda . " %i %-12:c%?-12t%6e %s")
            (todo . " %i %-12:c")
            (tags . " %i %-12:c")
            (search . " %i %-12:c")))
  (setopt org-tags-column -70)
  (setopt org-todo-keywords
          '((sequence "TODO(t)" "|" "DONE(d)" "CANCELED(c)")))
  (setopt org-use-speed-commands t)
  (setopt org-capture-templates
          (let ((todo-file (my-doit-file "todo.org")))
            (append
             (when todo-file
               `(("i" "Inbox" entry (file+headline ,todo-file "Inbox")
                  "* %?\n  %i")))
             ;; Function target so %Y resolves at capture time, not startup.
             (when (my-current-log-file)
               '(("j" "Journal" entry (file+olp+datetree my-current-log-file)
                  "* %?\nEntered on %U\n")))
             (when todo-file
               `(("a" "Inbox (annotated)" entry (file+headline ,todo-file "Inbox")
                  "* %?\n%a")
                 ("k" "Interruptions" entry (file+headline ,todo-file "Interruptions")
                  "* %?\n%U\n" :clock-in t :clock-resume t)))
             (when-let* ((reading-file (my-doit-file "reading.org")))
               `(("r" "Reading" entry (file+headline ,reading-file "Papers and books")
                  "* %?\n%i")))
             (when-let* ((emacs-dev-file (my-doit-file "proj-emacs-dev.org")))
               `(("e" "Emacs dev backlog" entry (file+headline ,emacs-dev-file "Backlog")
                  "* %?\n%i"))))))
  (setopt org-src-window-setup 'current-window)
  (setopt org-agenda-start-with-log-mode '(closed))
  (setopt org-fontify-quote-and-verse-blocks t)
  (require 'ob-shell)
  (setopt org-file-apps '((auto-mode . emacs) ("\\.x?html?\\'" . default)
                          (directory . emacs)
                          ("\\.xlsx\\'" . system)
                          ("\\.docx\\'" . system)))
  (add-hook 'org-src-mode-hook #'hack-dir-local-variables-non-file-buffer)
  (add-hook 'org-src-mode-hook #'my/maybe-set-preview-master-local)
  (dolist (item '(("m" . org-babel-mark-block)
                  ("\C-m" . org-babel-mark-block)))
    (add-to-list 'org-babel-key-bindings item))
  (pcase-dolist (`(,key . ,def) org-babel-key-bindings)
    (define-key org-babel-map key def))
  (add-to-list 'org-speed-commands '("S" . my/org-schedule-and-refile) t)
  (add-to-list 'org-src-lang-modes '("lean" . lean4))
  (add-to-list 'org-src-lang-modes '("tex" . latex))
  (add-to-list 'org-src-lang-modes '("cmake" . cmake-ts))
  (add-to-list 'org-src-lang-modes '("yaml" . yaml-ts))
  (add-to-list 'display-buffer-alist
               '("\\`CAPTURE-"
                 (display-buffer-same-window)
                 (inhibit-same-window . nil))))

(defun my/org-archive-done-tasks ()
  "Archive all done tasks in the current buffer."
  (interactive)
  (require 'org-archive)
  (org-archive-all-matches
   (lambda (_beg _end)
     (looking-at
      (concat
       "^\\*+ "
       (regexp-opt '("DONE" "CANCELED")))))))

(use-package-full org-modern
  :after org
  :demand
  :ensure t
  :config
  (global-org-modern-mode 1)
  (setopt org-modern-star 'fold
          org-modern-fold-stars
          '(("▶" . "▼")
            ("▷" . "▽")
            ("▸" . "▾")
            ("▹" . "▿")
            ("▸" . "▾"))))

(use-package-full org-appear
  :ensure t
  :hook
  (org-mode . org-appear-mode))

(use-package-full org-remark
  :after org
  :commands (org-remark-mark)
  :init
  (with-eval-after-load 'embark
    (keymap-set embark-region-map "C-m" #'org-remark-mark)))

(use-package annotate
  :defer t)

;;; more mail

(use-package-full czm-mail
  :repo-scan
  :hook ((rmail-mode message-mode) . czm-mail-setup)
  :ensure (:host github :repo "ultronozm/czm-mail.el" :depth nil)
  :bind
  ("C-z C-@" . czm-mail-mailrc-add-entry)
  (:map rmail-mode-map
        ("S" . czm-mail-refile-and-store-link))
  (:map message-mode-map
        ("TAB" . czm-mail-message-tab)
        ("C-c C-a" . czm-mail-insert-diff-as-attachment))
  :custom
  (czm-mail-refile-file (expand-file-name "scheduled.rmail" my-mail-folder))
  :config
  (czm-mail-setup))

;;; shells (external)

(use-package-full eat-tmux
  :repo-scan
  :after project
  :ensure (:host github :repo "ultronozm/eat-tmux.el" :depth nil
                 :inherit nil)
  :bind (:map project-prefix-map ("t" . eat-tmux-project))
  :init (add-to-list 'project-switch-commands '(eat-tmux-project "Tmux" nil)))

;; (load "~/repos/eat-tmux-orchestrator/eat-tmux-orchestrator.el")

;; (keymap-set project-prefix-map "T" #'eat-tmux-orchestrator)

(use-package-full eat
  :ensure (eat :inherit elpaca-menu-nongnu-elpa)
  ;; Deferred: eat.el has a top-level (require 'tramp), which would
  ;; otherwise pull TRAMP into startup.
  :defer t
  :init
  (add-hook 'eshell-load-hook #'eat-eshell-mode)
  (add-hook 'eshell-load-hook #'eat-eshell-visual-command-mode)
  :config
  (add-hook 'eat-mode-hook #'abbrev-mode)
  ;; Mutate the live keymaps rather than customizing
  ;; `eat-*-semi-char-non-bound-keys': the update functions those
  ;; require replace the keymap object, but `eat--semi-char-mode'
  ;; captures the original at load time, so changes only take effect
  ;; after an `eat-reload' -- which loops under :defer t.
  (dolist (map (list eat-semi-char-mode-map eat-eshell-semi-char-mode-map))
    (keymap-set map "C-\\" #'eat-self-input)
    (keymap-unset map "C-z" t)))

;;; ai stuff

(defun my/copilot-mode-maybe ()
  "Enable `copilot-mode' in file-visiting buffers only.
Loading copilot starts its agent, which blocks for ~2s; *scratch*
enters `lisp-interaction-mode' right after startup, so a bare
`prog-mode' hook would pay that cost before first input."
  (when buffer-file-name
    (copilot-mode)))

(use-package-full copilot
  :repo-scan
  :defer 3
  :ensure (:host github
                 :repo "ultronozm/copilot.el"
                 :files ("*.el" "dist")
                 :depth nil
                 :remotes ("origin" ("upstream" :repo "copilot-emacs/copilot.el")))
  :diminish " Co"
  :hook
  ((prog-mode LaTeX-mode git-commit-setup) . my/copilot-mode-maybe)
  (emacs-lisp-mode . (lambda () (setq tab-width 1)))
  (lean4-mode . (lambda () (setq tab-width 2)))
  (c++-mode . (lambda () (setq tab-width 4)))
  (rust-mode . (lambda () (setq tab-width 1)))
  ;; (sage-shell:sage-mode . (lambda () (setq tab-width 4)))
  (python-mode . (lambda () (setq tab-width 4)))
  (sage-mode . (lambda () (setq tab-width 4)))
  (LaTeX-mode . (lambda () (setq tab-width 2)))
  :config
  (add-to-list 'warning-suppress-types '(copilot copilot-exceeds-max-char))
  (add-to-list 'copilot-indentation-alist '(emacs-lisp-mode 2))
  (add-to-list 'copilot-indentation-alist '(lean4-mode 2))
  (with-eval-after-load 'copilot-nes
    (keymap-unset copilot-nes-mode-map "TAB")
    (keymap-unset copilot-nes-mode-map "C-TAB")
    (keymap-unset copilot-nes-mode-map "<tab>")
    (keymap-set copilot-nes-mode-map "C-c c" #'copilot-nes-accept)
    (keymap-set copilot-nes-mode-map "C-c k" #'copilot-nes-dismiss))
  :custom
  (copilot-indent-offset-warning-disable t)
  :bind
  (:map global-map
        ("H-x" . copilot-mode)
        ("§" . copilot-accept-completion))
  (:map copilot-completion-map
        ("TAB" . nil)
        ("<tab>" . nil)
        ("C-TAB" . nil)
        ("C-<tab>" . nil)
        ("M-p" . nil)
        ("M-n" . nil)
        ("§" . copilot-accept-completion)
        ("M-§" . copilot-accept-completion-by-word)
        ("C-§" . copilot-accept-completion-by-line)
        ("s-§" . copilot-accept-completion-by-sentence)
        ("C-M-§" . copilot-accept-completion-by-paragraph)
        ("M-`" . copilot-accept-completion-by-word)
        ("C-`" . copilot-accept-completion-by-line)
        ("s-`" . copilot-accept-completion-by-sentence)
        ([remap zap-to-char] . copilot-accept-completion-to-char)
        ([remap zap-up-to-char] . copilot-accept-completion-up-to-char)
        ("C-M-`" . copilot-accept-completion-by-paragraph)
        ("C-M-<down>" . copilot-next-completion)
        ("C-M-<up>" . copilot-previous-completion)))

(defun my/copilot-apply-local-keybindings ()
  "Apply machine-local Copilot completion key bindings."
  (when (boundp 'copilot-completion-map)
    (if my-copilot-bind-grave-key
        (keymap-set copilot-completion-map "`" #'copilot-accept-completion)
      (keymap-unset copilot-completion-map "`" t))))

(with-eval-after-load 'copilot
  (my/copilot-apply-local-keybindings))

;; (keymap-set copilot-completion-map "<remap> <zap-to-char>" #'copilot-accept-completion-to-char)
;; (keymap-set copilot-completion-map "<remap> <zap-up-to-char>" #'copilot-accept-completion-up-to-char)

(use-package-full plz
  :defer t
  :ensure (:host github :repo "alphapapa/plz.el"
                 :depth nil))

(use-package-full plz-event-source
  :defer t
  :ensure (:host github :repo "r0man/plz-event-source"
                 :depth nil))


(use-package-full llm
  :defer t
  :ensure (:host github
                 :repo "ultronozm/llm"
                 :depth nil
                 :remotes ("origin" ("upstream" :repo "ahyatt/llm")))
  ;; :init
  ;; (require 'llm-openai)
  ;; (require 'llm-gemini)
  ;; (require 'llm-ollama)
  :custom
  (llm-warn-on-nonfree nil)
  (llm-log t)
  :config
  (add-to-list 'warning-suppress-types '(llm)))

(use-package-full llm-tool-collection
  :defer t
  :after llm
  :ensure (:host github
                 :repo "ultronozm/llm-tool-collection"
                 :depth nil
                 :remotes ("origin" ("upstream" :repo "skissue/llm-tool-collection"))))

(use-package-full ai-org-chat
  :repo-scan
  :ensure (:host github :repo "ultronozm/ai-org-chat.el"
                 :inherit nil
                 :depth nil)
  :defer t
  :bind
  (:map global-map
        ("s-/" . ai-org-chat-new))
  (:map ai-org-chat-minor-mode-map
        ("s-<return>" . ai-org-chat-respond)
        ("C-c n" . ai-org-chat-branch)
        ("C-c e" . ai-org-chat-compare))
  :custom
  (ai-org-chat-user-name my-first-name)
  (ai-org-chat-dir my-scratch-gpt-dir)
  (ai-org-chat-content-wrapper #'ai-org-chat--wrap-xml)
  (ai-org-chat-default-model "sonnet 5")
  :config
  (add-hook 'llm-tool-collection-post-define-functions #'ai-org-chat-register-tool-spec)
  (mapcar #'ai-org-chat-register-tool-spec (llm-tool-collection-get-all))
  (ai-org-chat-select-model ai-org-chat-default-model)
  (add-hook 'ai-org-chat-response-finished-functions
            #'ai-org-chat-auto-format-response
            t))

(use-package-full gptel
  :ensure (:host github :repo "ultronozm/gptel"
                 :remotes ("origin" ("upstream" :repo "karthink/gptel")))
  :after exec-path-from-shell
  :defer t
  :bind
  (("C-c <return>" . gptel-send)
   ("C-z g" . gptel-rewrite))
  :custom
  (gptel-default-mode 'org-mode)
  (gptel-log-level nil)
  :config
  (setopt gptel-rewrite-default-action 'accept)
  (setq gptel-backend
        (gptel-make-anthropic
            "Claude"
          :stream t
          :key (lambda () (my/getenv "ANTHROPIC_KEY"))
          :models '(claude-sonnet-5-5)))
  (setq gptel-model 'claude-sonnet-5-5))

(use-package-full gptel-quick
  :defer 2
  :ensure (:host github :repo "karthink/gptel-quick")
  :demand
  :config
  (with-eval-after-load 'embark
    (define-key embark-general-map (kbd "?") #'gptel-quick)))

(use-package whisper
  :ensure (:host github :repo "natrys/whisper.el" :inherit nil)
  :bind ("H-q" . whisper-run)
  :config
  (setopt whisper-install-directory (locate-user-emacs-file ".cache/")
          whisper-model "base"
          whisper-language "en"
          whisper-translate nil
          whisper-use-threads (/ (num-processors) 2)))

(defun rk/get-ffmpeg-device ()
  "Gets the list of devices available to ffmpeg.
The output of the ffmpeg command is pretty messy, e.g.
  [AVFoundation indev @ 0x7f867f004580] AVFoundation video devices:
  [AVFoundation indev @ 0x7f867f004580] [0] FaceTime HD Camera (Built-in)
  [AVFoundation indev @ 0x7f867f004580] AVFoundation audio devices:
  [AVFoundation indev @ 0x7f867f004580] [0] Cam Link 4K
  [AVFoundation indev @ 0x7f867f004580] [1] MacBook Pro Microphone
so we need to parse it to get the list of devices.
The return value contains two lists, one for video devices and one for audio devices.
Each list contains a list of cons cells, where the car is the device number and the cdr is the device name."
  (unless (string-equal system-type "darwin")
    (error "This function is currently only supported on macOS"))

  (let ((lines (string-split (shell-command-to-string "ffmpeg -list_devices true -f avfoundation -i dummy || true") "\n")))
    (cl-loop with at-video-devices = nil
             with at-audio-devices = nil
             with video-devices = nil
             with audio-devices = nil
             for line in lines
             when (string-match "AVFoundation video devices:" line)
             do (setq at-video-devices t
                      at-audio-devices nil)
             when (string-match "AVFoundation audio devices:" line)
             do (setq at-audio-devices t
                      at-video-devices nil)
             when (and at-video-devices
                       (string-match "\\[\\([0-9]+\\)\\] \\(.+\\)" line))
             do (push (cons (string-to-number (match-string 1 line)) (match-string 2 line)) video-devices)
             when (and at-audio-devices
                       (string-match "\\[\\([0-9]+\\)\\] \\(.+\\)" line))
             do (push (cons (string-to-number (match-string 1 line)) (match-string 2 line)) audio-devices)
             finally return (list (nreverse video-devices) (nreverse audio-devices)))))

(defun rk/find-device-matching (string type)
  "Get the devices from `rk/get-ffmpeg-device' and look for a device
matching `STRING'. `TYPE' can be :video or :audio."
  (let* ((devices (rk/get-ffmpeg-device))
         (device-list (if (eq type :video)
                          (car devices)
                        (cadr devices))))
    (cl-loop for device in device-list
             when (string-match-p string (cdr device))
             return (car device))))

(defcustom rk/default-audio-device-name "MacBook Pro Microphone"
  "The default audio device name to use for whisper.el and other audio processes."
  :type '(choice (const :tag "No default" nil) string))

(defcustom rk/default-audio-device nil
  "The default audio device index to use for whisper.el and other audio processes."
  :type '(choice (const :tag "No default" nil) integer))

(defun rk/select-default-audio-device (&optional device-name)
  "Interactively select an audio device to use for whisper.el and other audio processes.
If `DEVICE-NAME' is provided, it will be used instead of prompting the user."
  (interactive)
  (let* ((audio-devices (cadr (rk/get-ffmpeg-device)))
         (names (mapcar #'cdr audio-devices))
         (name (or device-name (completing-read "Select audio device: " names nil t)))
         (device-index (rk/find-device-matching name :audio)))
    (unless device-index
      (error "No audio device matching %S" name))
    (setq rk/default-audio-device-name name
          rk/default-audio-device device-index)
    (when (boundp 'whisper--ffmpeg-input-device)
      (setq whisper--ffmpeg-input-device (format ":%s" rk/default-audio-device)))))

(defun rk/apply-default-audio-device ()
  "Apply `rk/default-audio-device-name' when FFmpeg can see that device."
  (interactive)
  (when (and rk/default-audio-device-name
             (executable-find "ffmpeg"))
    (rk/select-default-audio-device rk/default-audio-device-name)))

(with-eval-after-load 'whisper
  (ignore-errors
    (rk/apply-default-audio-device)))

;; I use the following functions to provide context to ai-org-chat

(defun my/agenda-for-today ()
  "Return string containing agenda for today."
  (interactive)
  (save-window-excursion
    (require 'org-agenda)
    (let ((org-agenda-span 'day)
          (org-agenda-prefix-format
           '((agenda . "  %-12:c%?-12t%6e  %s"))))
      (org-agenda nil "a")
      (buffer-substring-no-properties (point-min) (point-max)))))

(defun my/current-date-and-time ()
  "Return string describing current date and time."
  (format-time-string "%A, %B %d, %Y at %I:%M %p"))

(defun my/agenda-for-week ()
  "Return string containing full agenda for the next seven days."
  (interactive)
  (save-window-excursion
    (require 'org-agenda)
    (let ((org-agenda-span 'day)
          (org-agenda-start-on-weekday nil) ; start from today regardless of weekday
          (org-agenda-start-day (format-time-string "%Y-%m-%d"))
          (org-agenda-ndays 7)
          (org-agenda-prefix-format
           '((agenda . "  %-12:c%?-12t%6e  %s"))))
      (org-agenda nil "a")
      (buffer-substring-no-properties (point-min) (point-max)))))

(defun my/filter-diary-contents ()
  "Return diary contents without holiday entries."
  (with-temp-buffer
    (insert-file-contents diary-file)
    (goto-char (point-min))
    (keep-lines "^[^&]" (point-min) (point-max))
    (buffer-string)))

(defun my/with-filtered-diary (fn)
  "Execute FN with a filtered version of the diary.
Temporarily creates and uses a diary file without holiday entries."
  (let ((filtered-contents (my/filter-diary-contents)))
    (with-temp-file "/tmp/temp-diary"
      (insert filtered-contents))
    (let ((diary-file "/tmp/temp-diary"))
      (funcall fn))))

(defun my/projects-for-year ()
  "Return string containing the trips/events agenda for next year.
Skips empty days and diary holidays."
  (interactive)
  (save-window-excursion
    (require 'org-agenda)
    (let ((trips-file (my-doit-file "trips.org")))
      (unless trips-file
        (user-error "Set my-doit-dir in init-settings.el to use this command"))
      (let ((org-agenda-files (list trips-file))
            (org-agenda-span 365)
            (org-agenda-start-on-weekday nil)
            (org-agenda-start-day (format-time-string "%Y-%m-%d"))
            (org-agenda-prefix-format
             '((agenda . "  %-12:c%?-12t%6e  %s")))
            (org-agenda-include-diary t)
            (diary-show-holidays-flag nil)
            (org-agenda-show-all-dates nil))
        (my/with-filtered-diary
         (lambda ()
           (org-agenda nil "a")
           (buffer-substring-no-properties (point-min) (point-max))))))))

(use-package-full content-quoter
  :repo-scan
  :ensure (:host github :repo "ultronozm/content-quoter.el"
                 :depth nil
                 :inherit nil)
  :bind ("s-u" . content-quoter-dwim)
  :defer t)

;;;; agent-shell

;;;;; supporting packages

(use-package-full shell-maker
  :ensure (:host github :repo "xenodium/shell-maker"
                 :depth nil)
  :defer t
  :init
  (setopt shell-maker-transcript-default-path
          (my/agent-shell-transcripts-dir))
  (setopt shell-maker-transcript-default-filename
          (lambda ()
            (format "%s--transcript.txt"
                    (format-time-string "%Y%m%dT%H%M%S")))))

(use-package-full acp
  :ensure (:host github :repo "xenodium/acp.el"
                 :depth nil)
  :defer t)

;;;;; container support

(defconst my/agent-shell-workspace-root "/Users/Shared/workspace/"
  "Path prefix for projects that should run agent executables as `runner'.")

(defconst my/agent-shell-runner-prefix
  '("ssh" "-i" "~/.ssh/runner_localhost" "runner@localhost" "--")
  "Command prefix for running agent-shell backends as the `runner' user.")

(defconst my/agent-shell-sandbox-host "sandbox"
  "TRAMP host name for the sandbox remote.")

(defconst my/agent-shell-sandbox-runner-prefix
  '("ssh" "-T" "sandbox" "--")
  "Command prefix for running agent-shell backends on the sandbox remote.")

(defconst my/agent-shell-sandbox-codex-acp-command
  '("bash" "--login" "-lc" "codex-acp")
  "Run Codex ACP via a sandbox login shell so nvm-managed PATH is loaded.")

(defconst my/agent-shell-sandbox-claude-acp-command
  '("bash" "--login" "-lc" "claude-agent-acp")
  "Run Claude ACP via a sandbox login shell so nvm-managed PATH is loaded.")

(defun my/agent-shell--resolve-sandbox-path (path)
  "Translate between TRAMP paths and bare remote paths for sandbox.
Strips the TRAMP prefix when sending paths to the agent (e.g. CWD),
and prepends it when receiving paths from the agent (e.g. file reads)."
  (let ((tramp-prefix (concat "/ssh:" my/agent-shell-sandbox-host ":")))
    (cond
     ;; Emacs -> agent: strip TRAMP prefix
     ((string-prefix-p tramp-prefix path)
      (string-remove-prefix tramp-prefix path))
     ;; Agent -> Emacs: prepend TRAMP prefix
     ((and (file-name-absolute-p path)
           (not (file-remote-p path)))
      (concat tramp-prefix path))
     (t path))))

(defun my/agent-shell--set-container-runner-from-default-directory ()
  "Set `agent-shell-container-command-runner' based on `default-directory'.
Buffers rooted under `my/agent-shell-workspace-root' run agent backends
and shell tool calls as the `runner' user via SSH-to-localhost.
Buffers on the sandbox remote run agent backends on that host via SSH.
Other buffers run locally."
  (when (boundp 'agent-shell-container-command-runner)
    (let* ((dir (and (stringp default-directory)
                     (expand-file-name default-directory)))
           (in-workspace (and dir
                              (not (file-remote-p dir))
                              (file-in-directory-p dir my/agent-shell-workspace-root)))
           (on-sandbox (and dir
                            (equal (file-remote-p dir 'host)
                                   my/agent-shell-sandbox-host))))
      (setq-local agent-shell-container-command-runner
                  (cond
                   (in-workspace my/agent-shell-runner-prefix)
                   (on-sandbox my/agent-shell-sandbox-runner-prefix)
                   (t nil)))
      (when on-sandbox
        (when (boundp 'agent-shell-openai-codex-acp-command)
          (setq-local agent-shell-openai-codex-acp-command
                      my/agent-shell-sandbox-codex-acp-command))
        (when (boundp 'agent-shell-anthropic-claude-acp-command)
          (setq-local agent-shell-anthropic-claude-acp-command
                      my/agent-shell-sandbox-claude-acp-command))
        ;; Avoid migration warnings/errors from legacy variables.
        (when (boundp 'agent-shell-openai-codex-command)
          (setq-local agent-shell-openai-codex-command nil))
        (when (boundp 'agent-shell-anthropic-claude-command)
          (setq-local agent-shell-anthropic-claude-command nil))
        ;; Avoid remote icon cache fetches (via TRAMP temporary-file-directory)
        ;; which can fail when remote shell startup emits extra output.
        (when (boundp 'agent-shell-header-style)
          (setq-local agent-shell-header-style 'text)))
      (when (boundp 'agent-shell-text-file-capabilities)
        (setq-local agent-shell-text-file-capabilities
                    (not (or in-workspace on-sandbox))))
      (when (boundp 'agent-shell-path-resolver-function)
        (setq-local agent-shell-path-resolver-function
                    (when on-sandbox
                      #'my/agent-shell--resolve-sandbox-path)))
      (when (boundp 'agent-shell-anthropic-default-session-mode-id)
        (setq-local agent-shell-anthropic-default-session-mode-id
                    (when (or in-workspace on-sandbox) "bypassPermissions"))))))

(add-hook 'agent-shell-mode-hook
          #'my/agent-shell--set-container-runner-from-default-directory)

;;;;; region support

(defcustom my/agent-shell-discuss-text-template
  (string-join
   '("Let's discuss this excerpt."
     ""
     "File/buffer: %f"
     "Lines: %b-%e"
     ""
     "```"
     "%x"
     "```\n\n")
   "\n")
  "Template for discuss prompts built from text regions.

The following placeholders are replaced using `format-spec':
  %f file path (or buffer name)
  %b start line
  %e end line
  %x excerpt text."
  :type 'string
  :group 'reader)

(defcustom my/agent-shell-discuss-pdf-template
  (string-join
   '("Let's discuss this PDF excerpt."
     ""
     "PDF: %f"
     "Page: %p"
     ""
     "```"
     "%x"
     "```\n\n")
   "\n")
  "Template for discuss prompts built from PDF selections.

The following placeholders are replaced using `format-spec':
  %f PDF file path (or buffer name)
  %p page number
  %x excerpt text."
  :type 'string
  :group 'reader)

(defun my/agent-shell--discuss-selection ()
  "Return active discuss selection metadata, or nil when unavailable."
  (cond
   ((and (derived-mode-p 'pdf-view-mode)
         (fboundp 'pdf-view-active-region-p)
         (fboundp 'pdf-view-active-region-text)
         (pdf-view-active-region-p))
    (list :kind 'pdf
          :file (when-let* ((file (buffer-file-name)))
                  (abbreviate-file-name file))
          :page (if (fboundp 'pdf-view-current-page)
                    (number-to-string (pdf-view-current-page))
                  "?")
          :excerpt (mapconcat #'identity (pdf-view-active-region-text) "\n\n")))
   ((use-region-p)
    (let* ((beg (region-beginning))
           (end (region-end))
           (line-start (line-number-at-pos beg))
           (line-end (line-number-at-pos (if (> end beg) (1- end) end))))
      (list :kind 'text
            :file (when-let* ((file (buffer-file-name)))
                    (abbreviate-file-name file))
            :line-start (number-to-string line-start)
            :line-end (number-to-string line-end)
            :excerpt (buffer-substring-no-properties beg end))))
   (t nil)))

(defun my/agent-shell--format-discuss-prompt (selection)
  "Build discuss prompt text for SELECTION metadata."
  (let* ((kind (plist-get selection :kind))
         (template (if (eq kind 'pdf)
                       my/agent-shell-discuss-pdf-template
                     my/agent-shell-discuss-text-template))
         (file (or (plist-get selection :file)
                   (buffer-name)))
         (line-start (or (plist-get selection :line-start) "?"))
         (line-end (or (plist-get selection :line-end) "?"))
         (page (or (plist-get selection :page) "?"))
         (excerpt (or (plist-get selection :excerpt) "")))
    (format-spec template
                 `((?f . ,file)
                   (?b . ,line-start)
                   (?e . ,line-end)
                   (?p . ,page)
                   (?x . ,excerpt)))))

(defun my/agent-shell--start-discuss-with-config (agent-config)
  "Start AGENT-CONFIG shell and prefill prompt from active selection."
  (let* ((selection (my/agent-shell--discuss-selection))
         (prompt (and selection
                      (my/agent-shell--format-discuss-prompt selection)))
         (shell-buffer (agent-shell-start :config agent-config)))
    (when prompt
      (let ((inserted (agent-shell-insert :text prompt :shell-buffer shell-buffer)))
        (when-let* ((target-buffer (map-elt inserted :buffer))
                    ((buffer-live-p target-buffer)))
          (with-current-buffer target-buffer
            (let* ((inhibit-read-only t)
                   (start (map-elt inserted :start))
                   (end (map-elt inserted :end)))
              (when (and (integerp start)
                         (integerp end))
                (save-excursion
                  (goto-char start)
                  (when (looking-at-p "\n\n")
                    (delete-char 2)
                    (setq end (- end 2))))
                (goto-char end)
                (when-let* ((window (get-buffer-window target-buffer)))
                  (set-window-point window end))))))))
    shell-buffer))

(defun my/agent-shell-codex-discuss ()
  "Start Codex and prefill a discuss prompt from active selection."
  (interactive)
  (require 'agent-shell-openai)
  (my/agent-shell--start-discuss-with-config
   (agent-shell-openai-make-codex-config)))

(defun my/agent-shell-claude-discuss ()
  "Start Claude Code and prefill a discuss prompt from active selection."
  (interactive)
  (require 'agent-shell-anthropic)
  (my/agent-shell--start-discuss-with-config
   (agent-shell-anthropic-make-claude-code-config)))

(defun my/agent-shell-opencode-discuss ()
  "Start OpenCode and prefill a discuss prompt from active selection."
  (interactive)
  (require 'agent-shell-opencode)
  (my/agent-shell--start-discuss-with-config
   (agent-shell-opencode-make-agent-config)))

(defun my/agent-shell-opencode-local-discuss ()
  "Start OpenCode on a local Ollama model."
  (interactive)
  (require 'agent-shell-opencode)
  (let ((agent-shell-opencode-default-model-id "ollama/gemma4-31b"))
    (my/agent-shell--start-discuss-with-config
     (agent-shell-opencode-make-agent-config))))

;;;;; package

(defvar my-agent-shell-transcripts-dir nil
  "Directory for agent-shell transcript files.")

(defun my/agent-shell-transcripts-dir ()
  "Return the configured transcript directory.

Signal an error when `my-agent-shell-transcripts-dir' is unset."
  (if-let* ((dir-name (my-setting-string 'my-agent-shell-transcripts-dir)))
      (file-name-as-directory (expand-file-name dir-name))
    (user-error "`my-agent-shell-transcripts-dir' is not set")))

(defun my/agent-shell-transcript-file-path-function ()
  "Generate a file path for saving agent shell transcripts."
  (expand-file-name
   (format "%s--transcript%s.md"
           (format-time-string "%Y%m%dT%H%M%S")
           (concat
            (when-let* ((proj (project-current))
                        (name (project-name proj)))
              (with-temp-buffer
                (insert name)
                (goto-char (point-min))
                (when (re-search-forward "[a-z0-9][a-z0-9-]*$")
                  (concat "-" (match-string 0)))))))
   (my/agent-shell-transcripts-dir)))

(defconst my/agent-shell--mouse-commands
  '(mwheel-scroll mac-mwheel-scroll pixel-scroll-precision
    pixel-scroll-start-momentum pixel-scroll-interpolate-down
    pixel-scroll-interpolate-up mouse-set-point mouse-drag-region
    mouse-save-then-kill scroll-bar-toolkit-scroll
    scroll-bar-scroll-down scroll-bar-scroll-up)
  "Mouse commands that should not let agent-shell hover UI move the view.")

(defconst my/agent-shell--scroll-commands
  '(mwheel-scroll mac-mwheel-scroll pixel-scroll-precision
    pixel-scroll-start-momentum pixel-scroll-interpolate-down
    pixel-scroll-interpolate-up scroll-bar-toolkit-scroll
    scroll-bar-scroll-down scroll-bar-scroll-up)
  "Mouse scrolling commands after which agent-shell point should follow the view.")

(defconst my/agent-shell--mouse-events
  '(wheel-up wheel-down wheel-left wheel-right touch-end
    mouse-1 mouse-2 mouse-3 mouse-4 mouse-5 mouse-6 mouse-7)
  "Mouse event basic types that should not let agent-shell hover UI move the view.")

(defconst my/agent-shell--scroll-events
  '(wheel-up wheel-down wheel-left wheel-right touch-end)
  "Mouse event basic types that scroll agent-shell buffers.")

(defun my/agent-shell--event-window (event)
  "Return EVENT's live window, if any."
  (when (and event (eventp event))
    (let* ((start (ignore-errors (event-start event)))
           (window (and start (posn-window start))))
      (when (window-live-p window)
        window))))

(defun my/agent-shell--buffer-p (&optional buffer)
  "Return non-nil when BUFFER is an agent-shell buffer."
  (let ((buffer (or buffer (current-buffer))))
    (and (buffer-live-p buffer)
         (with-current-buffer buffer
           (derived-mode-p 'agent-shell-mode)))))

(defun my/agent-shell--window-p (window)
  "Return non-nil when WINDOW displays an agent-shell buffer."
  (and (window-live-p window)
       (my/agent-shell--buffer-p (window-buffer window))))

(defun my/agent-shell--command-window ()
  "Return the live window affected by the current mouse command."
  (or (my/agent-shell--event-window last-input-event)
      (selected-window)))

(defun my/agent-shell--event-basic-type ()
  "Return `last-input-event' basic type, ignoring non-events."
  (when (eventp last-input-event)
    (ignore-errors (event-basic-type last-input-event))))

(defun my/agent-shell--mouse-command-p ()
  "Return non-nil when the current command came from mouse input."
  (or (memq this-command my/agent-shell--mouse-commands)
      (memq (my/agent-shell--event-basic-type)
            my/agent-shell--mouse-events)))

(defun my/agent-shell--mouse-command-in-buffer-p ()
  "Return non-nil for mouse commands affecting an agent-shell buffer."
  (and (my/agent-shell--mouse-command-p)
       (or (my/agent-shell--buffer-p)
           (my/agent-shell--window-p (my/agent-shell--command-window)))))

(defun my/agent-shell--scroll-command-p ()
  "Return non-nil when the current command scrolls via mouse input."
  (or (memq this-command my/agent-shell--scroll-commands)
      (memq (my/agent-shell--event-basic-type)
            my/agent-shell--scroll-events)))

(defun my/agent-shell--point-outside-display (pos)
  "Return a nearby POS outside display text properties."
  (if (get-text-property pos 'display)
      (or (next-single-property-change pos 'display nil (point-max))
          (point-max))
    pos))

(defun my/agent-shell--visible-window-point (window)
  "Return a stable visible buffer position for WINDOW."
  (with-current-buffer (window-buffer window)
    (save-excursion
      (goto-char (window-start window))
      (ignore-errors
        (vertical-motion (max 0 (/ (max 1 (window-body-height window)) 3))
                         window))
      (let ((pos (my/agent-shell--point-outside-display (point))))
        (if (pos-visible-in-window-p pos window t)
            pos
          (window-start window))))))

(defun my/agent-shell--stable-window-point (window)
  "Return WINDOW's current point if visible, otherwise a visible anchor."
  (with-current-buffer (window-buffer window)
    (or (catch 'pos
          (dolist (pos (list (point) (window-point window)))
            (let ((pos (my/agent-shell--point-outside-display pos)))
              (when (pos-visible-in-window-p pos window t)
                (throw 'pos pos)))))
        (my/agent-shell--visible-window-point window))))

(defun my/agent-shell--stabilize-window-after-scroll (window)
  "Keep agent-shell WINDOW anchored after mouse scrolling."
  (when (my/agent-shell--window-p window)
    (let ((start (window-start window))
          (vscroll (window-vscroll window t))
          (pos (my/agent-shell--stable-window-point window)))
      (with-current-buffer (window-buffer window)
        (setq disable-point-adjustment t)
        (goto-char pos)
        (set-window-point window pos))
      (set-window-start window start t)
      (set-window-vscroll window vscroll t))))

(defun my/agent-shell--preserve-point-for-mouse (orig &rest args)
  "Run ORIG, then anchor agent-shell buffers after mouse scrolling."
  (let ((window (my/agent-shell--command-window)))
    (prog1 (apply orig args)
      (when (and (my/agent-shell--mouse-command-p)
                 (my/agent-shell--window-p window))
        (with-current-buffer (window-buffer window)
          (setq disable-point-adjustment t))
        (when (my/agent-shell--scroll-command-p)
          (my/agent-shell--stabilize-window-after-scroll window))))))

(defun my/agent-shell--skip-mouse-preview-point-motion (orig &rest args)
  "Avoid AUCTeX preview point motion during agent-shell mouse activity."
  (if (my/agent-shell--mouse-command-in-buffer-p)
      (setq disable-point-adjustment t)
    (apply orig args)))

(defun my/agent-shell--quiet-tooltip-help (orig event)
  "Suppress hover help when EVENT is in an agent-shell window."
  (unless (my/agent-shell--window-p (my/agent-shell--event-window event))
    (funcall orig event)))

(defun my/agent-shell-stabilize-display ()
  "Keep agent-shell hover UI from moving the viewport around."
  (setq-local make-cursor-line-fully-visible nil)
  (setq-local auto-window-vscroll nil)
  (setq-local show-help-function nil)
  (setq-local mouse-highlight nil))

(advice-remove 'tooltip-help-tips #'my/agent-shell--quiet-tooltip-help)
(advice-add 'tooltip-help-tips :around #'my/agent-shell--quiet-tooltip-help)

(when (fboundp 'preview-move-point)
  (advice-remove 'preview-move-point
                 #'my/agent-shell--skip-mouse-preview-point-motion)
  (advice-add 'preview-move-point
              :around #'my/agent-shell--skip-mouse-preview-point-motion))

(dolist (cmd my/agent-shell--mouse-commands)
  (when (fboundp cmd)
    (advice-remove cmd #'my/agent-shell--preserve-point-for-mouse)
    (advice-add cmd :around #'my/agent-shell--preserve-point-for-mouse)))

(defun my/agent-shell-mode-hook ()
  (my/set-TeX-master-preview)
  (setq-local preview-tailor-local-multiplier 0.8)
  (setopt-local scroll-conservatively 999)
  (my/agent-shell-stabilize-display)
  (setq-local search-invisible nil))

(defun my/agent-shell-insert-org-timestamp ()
  "Insert an Org timestamp with time at point."
  (interactive)
  (org-timestamp '(16)))

(defun my/agent-shell-yank-fenced-block ()
  "Insert yanked text in a fenced code block."
  (interactive)
  (unless (bolp) (newline))
  (insert "```\n")
  (yank)
  (insert "\n```\n"))

(use-package agent-shell
  :ensure (:host github :repo "xenodium/agent-shell"
                 :depth nil)
  :bind
  (:map agent-shell-mode-map
        ("o" . my/agent-shell-ui-toggle-fragment-or-self-insert)
        ("C-c S" . agent-shell-prompt-steer)
        ("C-c t" . my/agent-shell-insert-org-timestamp)
        ("C-c m" . my/agent-shell-yank-fenced-block))
  (:map project-prefix-map
        ("z x" . my/agent-shell-codex-discuss)
        ("z c" . my/agent-shell-claude-discuss)
        ("z o" . my/agent-shell-opencode-discuss)
        ("z l" . my/agent-shell-opencode-local-discuss))
  :init
  (with-eval-after-load 'project
    (add-to-list 'project-switch-commands
                 '(my/agent-shell-codex-discuss "Codex"))
    (add-to-list 'project-switch-commands
                 '(my/agent-shell-claude-discuss "Claude"))
    (add-to-list 'project-switch-commands
                 '(my/agent-shell-opencode-discuss "OpenCode"))
    (add-to-list 'project-switch-commands
                 '(my/agent-shell-opencode-local-discuss "Local LLM")))
  :commands (agent-shell-openai-start-codex
             agent-shell-anthropic-start-claude-code
             agent-shell-opencode-start-agent)
  :hook
  ((agent-shell-mode . abbrev-mode)
   (agent-shell-mode . my/agent-shell-mode-hook))
  :config
  (require 'agent-shell-opencode)
  (setopt agent-shell-session-strategy 'prompt)
  (setopt agent-shell-session-restore-verbosity 'first-last)
  (setopt agent-shell-openai-authentication
          (agent-shell-openai-make-authentication :login t))
  (setopt agent-shell-file-completion-enabled nil)
  (setopt agent-shell-openai-default-session-mode-id
          "agent-full-access")
  (setopt agent-shell-openai-codex-environment
          (agent-shell-make-environment-variables
           "INITIAL_AGENT_MODE" "agent-full-access"
           "GITHUB_MCP_PAT" (my/getenv "GITHUB_MCP_PAT")))
  (setopt agent-shell-opencode-authentication
          (agent-shell-opencode-make-authentication :none t))
  (setopt agent-shell-opencode-default-model-id "assist/glm-5.3-flash-max")
  (setopt agent-shell-opencode-environment
          (append
           (when-let* ((key (my/getenv "ASSIST_API_KEY")))
             (list (format "ASSIST_API_KEY=%s" key)))
           (agent-shell-make-environment-variables
            "OPENCODE_EXPERIMENTAL_OUTPUT_TOKEN_MAX" "128000"
            :inherit-env t)))
  (setopt agent-shell-transcript-file-path-function
          #'my/agent-shell-transcript-file-path-function))

(with-eval-after-load 'agent-shell-markdown
  (defun my-agent-shell-open-pdf-internally (original file)
    (if (equal (downcase (or (file-name-extension file) "")) "pdf")
        (agent-shell-markdown-visit-file :file file)
      (funcall original file)))

  (advice-add 'agent-shell-markdown--open-externally :around
              #'my-agent-shell-open-pdf-internally))

(defun my/agent-shell--call-or-self-insert (command)
  "Run COMMAND unless we should insert at the prompt instead.

COMMAND is a function (typically an agent-shell motion) that is invoked
with `funcall' when the user is not typing at the last prompt.  When
the user is at the last prompt, not busy, and presses a character key,
insert the character instead of invoking COMMAND."
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in a shell"))
  (if (and (not (shell-maker-busy))
           (shell-maker-point-at-last-prompt-p)
           (integerp last-command-event))
      (self-insert-command 1)
    (funcall command)))

(defun my/agent-shell-ui-toggle-fragment-or-self-insert ()
  "Toggle visibility of fragment body at point or insert at prompt.

Behaves like `agent-shell-ui-toggle-fragment', but if point is at the
input prompt and a character key was pressed, insert the character
instead of toggling."
  (interactive)
  (my/agent-shell--call-or-self-insert #'agent-shell-ui-toggle-fragment))

(use-package latex-to-svg-backend
  :ensure (:host github :repo "alberti42/latex-to-svg-backend")
  :defer t
  :config
  (setopt latex-to-svg-backend-font-scale (/ 4.0 3.0))  )

(use-package agent-shell-math-renderer
  :ensure (:host github :repo "ultronozm/agent-shell-math-renderer"
                 :depth nil
                 ;; Local agent-shell has the needed API but still advertises 0.57.3.
                 :main nil
                 :build (:not elpaca-build-compile)
                 :remotes ("origin"
                           ("upstream" :repo "alberti42/agent-shell-math-renderer")))
  :after agent-shell
  :demand t
  :hook (agent-shell-mode . agent-shell-math-renderer-mode)
  :custom
  ;; Generic tex/latex fences often contain prose snippets, not
  ;; standalone equations.  Render only explicit math fences.
  (agent-shell-math-renderer-fence-languages '("math"))
  (agent-shell-math-renderer-render-submitted-prompts t))

(use-package agent-shell-preview-auto
  :repo-scan
  :ensure (:host github :repo "ultronozm/agent-shell-preview-auto.el"
                 :depth nil
                 :inherit nil)  
  :after agent-shell
  :custom
  (agent-shell-preview-auto-TeX-master my-preview-master)
  :config
  (global-agent-shell-preview-auto-mode 1))

;; (use-package-full preview-auto
;;   :after preview
;;   :demand
;;   :hook (LaTeX-mode . preview-auto-setup)
;;   :config
;;   (setopt preview-LaTeX-command-replacements
;;           '(preview-LaTeX-disable-pdfoutput))
;;   (setq preview-protect-point t)
;;   (setq preview-locating-previews-message nil)
;;   (setq preview-leave-open-previews-visible t))

;;;;; attention

(use-package-full knockknock
  :defer t
  :ensure (:host github :repo "konrad1977/knockknock"
                 :depth nil))

(use-package-full agent-shell-attention
  :repo-scan
  :ensure (:host github :repo "ultronozm/agent-shell-attention.el"
                 :depth nil
                 :inherit nil)
  :after agent-shell
  :demand
  :bind (("C-z a" . agent-shell-attention-jump)
         ("C-z b" . agent-shell-attention-jump-idle))
  :config
  (require 'knockknock)
  (setopt agent-shell-attention-notify-function
          (lambda (_buffer title body)
            ;; A quiet, soft pulse for completed turns.
            (when (and (equal body "Finished")
                       (eq system-type 'darwin)
                       (file-executable-p "/usr/bin/afplay")
                       (file-readable-p "/System/Library/Sounds/Purr.aiff"))
              (make-process
               :name "agent-shell-completion-sound"
               :command '("/usr/bin/afplay" "-v" "0.25"
                          "/System/Library/Sounds/Purr.aiff")
               :connection-type 'pipe
               :buffer nil
               :noquery t
               :sentinel #'ignore))
            (knockknock-notify
             :title title
             :message (mapconcat
                       #'identity
                       (seq-take (string-lines body) 3)
                       "\n")
             :icon "nf-cod-bot"
             :duration 5)))
  (setopt agent-shell-attention-render-function
          #'agent-shell-attention-render-active)
  (setopt agent-shell-attention-indicator-location 'global-mode-string)
  (agent-shell-attention-mode))

;;;;; links

(use-package agent-shell-links
  :repo-scan
  :ensure (:host github :repo "ultronozm/agent-shell-links.el"
                 :depth nil
                 :inherit nil)
  :demand
  :config
  (agent-shell-links-bookmark-setup)
  (with-eval-after-load 'ol
    (org-link-set-parameters
     "agent-shell"
     :follow #'agent-shell-links-org-follow
     :store #'agent-shell-links-org-store)))

(use-package agent-shell-bookmark
  ;; Installed for evaluating migration from `agent-shell-links'.  Keep it
  ;; unloaded for now so `agent-shell-ol' does not replace the current Org
  ;; link handler before existing links are converted.
  :ensure (:host github :repo "dcluna/agent-shell-bookmark"
                 :depth nil
                 :inherit nil)
  :defer t)

;;;;; desktop

(use-package agent-shell-desktop
  :ensure (:host github :repo "timfel/agent-shell-desktop.el")
  :after (agent-shell desktop)
  :config
  (agent-shell-desktop-mode 1))

;;;; codex CLI wrapper

(defvar codex-exec-command-history nil
  "Minibuffer history for `codex-exec-run' prompts.")

(defun codex-exec-run (instruction)
  (interactive
   (list (read-string "Codex instruction: " nil 'codex-exec-command-history)))
  (let* ((buffer (generate-new-buffer "*codex-exec*"))
         proc)
    (with-current-buffer buffer
      (compilation-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "$ codex exec %S\n\n"
                        instruction))))
    (setq proc
          (apply #'start-process
                 "codex-exec" buffer
                 "codex" "exec"
                 (list instruction)))
    (with-current-buffer buffer
      (set-marker (process-mark proc) (point)))
    (pop-to-buffer buffer)))

;;; matrix

(use-package-full ement
  :ensure t
  :commands (ement-connect ement-disconnect ement-list-rooms ement-view-room)
  :init
  ;; Taxy passes a nil section, but Emacs 32's shortdoc requires a string.
  ;; Install before loading shortdoc, since Taxy registers an after-load hook.
  (defun my-taxy-shortdoc-section (args)
    "Supply the missing section name in Taxy's shortdoc ARGS."
    (if (and (eq (car args) 'taxy) (null (cadr args)))
        (list 'taxy "Functions" (nth 2 args))
      args))
  (advice-add 'shortdoc-add-function :filter-args #'my-taxy-shortdoc-section)
  :custom
  ;; Reuse the login token across Emacs restarts (stored outside this repo).
  (ement-save-sessions t)
  (ement-room-compose-method 'compose-buffer))

;;; erc

(use-package-full erc
  :ensure nil
  :defer t
  ;; :hook
  ;; (erc-insert-post-hook . erc-save-buffer-in-logs)
  :config
  (erc-timestamp-mode)
  ;; (defadvice save-buffers-kill-emacs (before save-logs (arg) activate)
  ;;   (save-some-buffers t (lambda () (when (and (eq major-mode 'erc-mode)
  ;;                                              (not (null buffer-file-name)))))))
  (defun oz/escape-applescript (str)
    "Quote \\ and \"."
    (replace-regexp-in-string "\\(\\\\\\|\"\\)" "\\\\\\1" str))
  (defun oz/erc-notifications-notify (orig-fun nick msg)
    "Notify that NICK send some MSG via AppleScript."
    (ns-do-applescript
     (concat "display notification \"" (oz/escape-applescript msg)
             "\" with title \"" (oz/escape-applescript nick) "\"")))
  (advice-add 'erc-notifications-notify :around #'oz/erc-notifications-notify)
  :custom
  (erc-join-buffer 'bury)
  (erc-timestamp-format "[%R-%m/%d]")
  ;; (erc-join-buffer 'window)
  )

;; (use-package erc-join
;;   :after erc
;;   :config
;;   (erc-autojoin-mode)
;;   :custom
;;   ;; (erc-autojoin-channels-alist '(("quakenet.org" "#ultrono")))
;;   )

;; (use-package erc-netsplit
;;   :after erc
;;   :config
;;   (erc-netsplit-mode))


;; logging doesn't seem to be working; not sure what the story is there.
(use-package-full erc-log
  :ensure nil
  :defer t
  :after erc
  :config
  (erc-log-mode)
  :custom
  (erc-log-channels-directory "~/.erc/logs/")
  (erc-log-insert-log-on-open t)
  (erc-log-write-after-send t)
  (erc-log-write-after-insert t))

;; (use-package erc-ring
;;   :after erc
;;   :config
;;   (erc-ring-mode))
;; (use-package erc-netsplit
;;   :after erc
;;   :config
;;   (erc-netsplit-mode))

(use-package-full erc-desktop-notifications
  :ensure nil
  :defer t
  :after erc
  ;; https://emacs.stackexchange.com/questions/28896/how-to-get-notifications-from-erc-in-macos
  )

;; (erc-modules
;;    '(autojoin button completion desktop-notifications fill imenu irccontrols list log match menu move-to-prompt netsplit networks noncommands notifications readonly ring stamp track))

;; use erc-select multiple times to connect to multiple IRC servers?

;; TODO: robust form of check-abbrev?

;;; c/c++

;; Kept as data so cc-mode isn't loaded at startup; the style is
;; registered in `czm-c-mode-common-hook'.
(defconst my/c-style-llvm4
  '("gnu"
    (c-basic-offset . 2)     ; Guessed value
    (c-offsets-alist
     (access-label . -)         ; Guessed value
     (block-close . 0)          ; Guessed value
     (class-close . 0)          ; Guessed value
     (defun-block-intro . ++) ; Guessed value
     ;; (defun-block-intro . ++)     ; Guessed value
     (inclass . ++)  ; Guessed value
     (inline-close . 0)      ; Guessed value
     ;; (inline-close . 0)                   ; Guessed value
     (statement . 0)        ; Guessed value
     (statement-block-intro . ++) ; Guessed value
     ;; (statement-cont . llvm-lineup-statement) ; Guessed value
     (statement-cont . ++)                ; Guessed value
     (substatement . ++)        ; Guessed value
     (topmost-intro . nil)      ; Guessed value
     (topmost-intro-cont . +) ; Guessed value
     (annotation-top-cont . 0)
     (annotation-var-cont . +)
     (arglist-close . c-lineup-close-paren)
     (arglist-cont c-lineup-gcc-asm-reg 0)
     ;; (arglist-cont-nonempty c-lineup-gcc-asm-reg 0)
     (arglist-cont-nonempty . c-lineup-arglist)
     (arglist-intro . ++)
     ;; (arglist-intro . c-lineup-arglist-intro-after-paren)
     (block-open . 0)
     (brace-entry-open . 0)
     (brace-list-close . 0)
     (brace-list-entry . c-lineup-string-cont)
     (brace-list-intro first c-lineup-2nd-brace-entry-in-arglist c-lineup-class-decl-init-+ +)
     (brace-list-open . +)
     (c . c-lineup-C-comments)
     (case-label . 0)
     (catch-clause . 0)
     (class-open . 0)
     (comment-intro . c-lineup-comment)
     (composition-close . 0)
     (composition-open . 0)
     (cpp-define-intro c-lineup-cpp-define +)
     (cpp-macro . -1000)
     (cpp-macro-cont . +)
     (defun-close . 0)
     (defun-open . 0)
     (do-while-closure . 0)
     (else-clause . 0)
     (extern-lang-close . 0)
     (extern-lang-open . 0)
     (friend . 0)
     (func-decl-cont . +)
     (incomposition . +)
     (inexpr-class . +)
     (inexpr-statement . +)
     (inextern-lang . +)
     (inher-cont . c-lineup-multi-inher)
     (inher-intro . +)
     (inlambda . 0)
     (inline-open . 0)
     (inmodule . +)
     (innamespace . 0)
     (knr-argdecl . 0)
     (knr-argdecl-intro . 5)
     (label . 0)
     (lambda-intro-cont . +)
     (member-init-cont . c-lineup-multi-inher)
     (member-init-intro . 4)
     (module-close . 0)
     (module-open . 0)
     (namespace-close . 0)
     (namespace-open . 0)
     (objc-method-args-cont . c-lineup-ObjC-method-args)
     (objc-method-call-cont c-lineup-ObjC-method-call-colons c-lineup-ObjC-method-call +)
     (objc-method-intro .
                        [0])
     (statement-case-intro . ++)
     (statement-case-open . +)
     (stream-op . c-lineup-streamop)
     (string . c-lineup-string-cont)
     (substatement-label . 0)
     (substatement-open . 0)
     (template-args-cont c-lineup-template-args +))))

(defun czm-c-mode-common-hook ()
  (c-add-style "llvm4" my/c-style-llvm4)
  (c-set-style "llvm4")
  (set-fill-column 120)
  (setq next-error-function #'flymake-goto-next-error))

(use-package-full cc-mode
  :ensure nil
  :bind
  ("C-c M-o" . ff-find-other-file)
  (:map c-mode-base-map
        ("C-c C-c" . compile)
        ("C-c C-r" . recompile))
  :hook
  (c-mode-common . c-toggle-hungry-state)
  (c-mode-common . abbrev-mode)
  (c-mode-common . czm-c-mode-common-hook)
  :config
  ;; https://emacs-lsp.github.io/lsp-mode/page/performance/
  (setq gc-cons-threshold 100000000)
  (setq read-process-output-max (* 1024 1024)))

;; (use-package clang-format+
;;   :after clang-format
;;   :hook
;;   (c-mode-common . clang-format+-mode))

(use-package-full cmake-build
  :ensure (:host github :repo "ultronozm/cmake-build.el" :depth nil)
  :bind (("s-m m" . cmake-build-menu)
         ("s-m 1" . cmake-build-set-cmake-profile)
         ("s-m 2" . cmake-build-clear-cache-and-configure)
         ("s-m 3" . cmake-build-set-config)
         ("s-m b" . cmake-build-current)
         ("s-m o" . ff-find-other-file)
         ("s-m r" . cmake-build-run)
         ("s-m c" . cmake-build-clean)
         ("s-m i" . cmake-build-open-project-data))
  :custom
  (cmake-build-override-compile-keymap nil)
  (cmake-build-export-compile-commands t)
  (cmake-build-options "-j 1")
  (cmake-build-options "-j 2")
  (cmake-build-options "-j 16")
  (cmake-build-options "-j 8 --verbose"))

(use-package-full czm-cpp
  :repo-scan
  :ensure (:host github :repo "ultronozm/czm-cpp.el" :files ("*.el" "template") :depth nil
                 :inherit nil)
  :defer t
  :custom
  (czm-cpp-scratch-directory my-scratch-cpp-dir))

(add-to-list 'auto-mode-alist '("\\.ixx\\'" . c++-mode))

(use-package-full c-ts-mode
  :disabled
  :ensure nil ;; emacs built-in
  :defer t
  :preface
  (defun my--c-ts-indent-style()
    "Override the built-in BSD indentation style with some additional rules.
         Docs: https://www.gnu.org/software/emacs/manual/html_node/elisp/Parser_002dbased-Indentation.html
         Notes: `treesit-explore-mode' can be very useful to see where you're at in the tree-sitter tree,
                especially paired with `(setq treesit--indent-verbose t)' to debug what rules is being
                applied at a given point."
    `(;; do not indent preprocessor statements
      ((node-is "preproc") column-0 0)
      ;; do not indent namespace children
      ((n-p-gp nil nil "namespace_definition") grand-parent 0)
      ;; append to bsd style
      ,@(alist-get 'bsd (c-ts-mode--indent-styles 'cpp))))
  :init
  ;; commenting out c-mode remap because it seems a bit premature
  ;; (add-to-list 'major-mode-remap-alist '(c-mode . c-ts-mode))
  ;; (add-to-list 'major-mode-remap-alist '(c++-mode . c++-ts-mode))
  ;; (add-to-list 'major-mode-remap-alist '(c-or-c++-mode . c-or-c++-ts-mode))
  :config
  (require 'treesit-auto)
  (setq c-ts-mode-indent-offset 2)
  (setq c-ts-mode-indent-style #'my--c-ts-indent-style))

(use-package-full cmake-ts-mode
  :ensure nil
  :defer t
  :mode ("CMakeLists\\.txt\\'" "\\.cmake\\'")
  :config
  (require 'treesit-auto))

;;; calc

(defmacro with-calc-language (lang &rest body)
  "Execute the forms in BODY with `calc-language` set to LANG.
The value of `calc-language` is restored after BODY has been processed."
  `(let ((old-lang calc-language))
     (unwind-protect
         (progn
           (calc-set-language ,lang)
           ,@body)
       (calc-set-language old-lang))))

(defun calcFunc-sage-factor ()
  "Use SAGE to factor the top element of the stack in Emacs Calc."
  (interactive)
  (if (equal (length calc-stack) 0)
      (error "Stack is empty"))
  (let* ((top-of-stack (calc-top))
         (top-of-stack-string (math-format-value top-of-stack))
         (sage-code
          (format "SR(\"%s\").factor()" top-of-stack-string))
         (modified-string (symtex-evaluate sage-code))
         (modified-value (math-read-exprs modified-string)))
    (if (eq (car-safe modified-value) 'error)
        (error "Parsing error: %s" (nth 1 modified-value))
      (calc-pop 1)
      (calc-push (car modified-value)))))

;; (defun my-math-read-expr-filter (list-args)
;;   ;; Apply function foo to the first argument of the list
;;   (when (eq calc-language 'latex)
;;     (setcar list-args (symtex--preprocess-for-calc (car list-args))))
;;   ;; Return the modified list
;;   list-args)

;; (advice-add 'math-read-expr :filter-args #'my-math-read-expr-filter)
;; (czm-misc-show-advice #'math-read-expr)
;; (advice-remove 'math-read-expr #'my-math-read-expr-filter)

(defun czm-calc-grab-TeX-region (beg end arg)
  (interactive "r\nP")
  (with-calc-language 'latex
                      (calc-grab-region beg end arg))
  (calc-refresh))

;;; git

(defun czm/vc-git-log-edit-insert-merge-msg ()
  "Prefill an empty Git log buffer from .git/MERGE_MSG.
Does nothing unless a merge is in progress (MERGE_HEAD exists).
Intended for `log-edit-hook', after `log-edit-insert-message-template'."
  (when-let* (((derived-mode-p 'vc-git-log-edit-mode))
              ((log-edit-empty-buffer-p))
              (git-path
               (lambda (name)
                 (expand-file-name
                  (car (process-lines "git" "rev-parse" "--git-path" name)))))
              ((ignore-errors (file-exists-p (funcall git-path "MERGE_HEAD"))))
              (file (funcall git-path "MERGE_MSG"))
              ((file-readable-p file)))
    (let (summary body)
      (with-temp-buffer
        (insert-file-contents file)
        ;; git strips these itself only when it runs an editor.
        (goto-char (point-min))
        (flush-lines "^#")
        (goto-char (point-min))
        (setq summary (buffer-substring-no-properties (point) (pos-eol))
              body (string-trim (buffer-substring-no-properties
                                 (pos-eol) (point-max)))))
      (unless (string-empty-p summary)
        (log-edit-set-header "Summary" summary)
        (goto-char (point-max))
        (unless (string-empty-p body)
          (insert body "\n"))))))

;; VC uses Git plumbing commands, which need explicit text conversion.
;; The gpg driver and per-file attributes are documented in dotfiles/docs/gpg-diffs.md.
(with-eval-after-load 'vc-git
  (setq vc-git-diff-switches '("--textconv")))

(use-package czm-vc
  :ensure (:host github :repo "ultronozm/czm-vc.el"
                 :depth nil)
  :after vc
  :config
  (with-eval-after-load 'vc
    (keymap-set vc-prefix-map "I" #'czm-vc-root-log-incoming)
    (keymap-set vc-prefix-map "K" #'czm-vc-root-shortlog-all)
    (keymap-set vc-prefix-map "C" #'czm-vc-diff-staged)
    (keymap-set vc-prefix-map "N" #'czm-vc-create-directory-with-git-repo)
    (keymap-set vc-prefix-map "z" #'czm-vc-git-sparse-map))
  (with-eval-after-load 'vc-git
    (keymap-global-set "C-x C-g" #'czm-vc-switch-to-git-status-file)
    (add-hook 'vc-git-log-edit-mode-hook
              #'czm-vc-git-log-edit-add-orig-head-to-future-history))
  ;; After `log-edit' loads, so as not to clobber the defcustom's default.
  (with-eval-after-load 'log-edit
    (add-hook 'log-edit-hook #'czm/vc-git-log-edit-insert-merge-msg t))
  (with-eval-after-load 'vc-dir
    (keymap-set vc-dir-mode-map "C-c d" #'czm-vc-dir-dired-marked))
  (with-eval-after-load 'diff-mode
    (keymap-set diff-mode-map "E" #'czm-vc-diff-ediff-hunk))
  (with-eval-after-load 'log-view
    (keymap-set log-view-mode-map "E" #'czm-vc-git-fixup-staged)
    (keymap-set log-view-mode-map "w" #'czm-vc-log-view-copy-revision-or-range-as-kill)
    (keymap-set log-view-mode-map "o" #'log-view-toggle-entry-display))
  (with-eval-after-load 'project
    (keymap-set project-prefix-map "P" #'czm-vc-project-format-patch-last-commit))
  (with-eval-after-load 'diff-mode
    (keymap-set diff-mode-map "C-c d" #'czm-vc-diff-dired-changed-files))
  (with-eval-after-load 'embark
    (czm-vc-embark-setup)
    (my-embark--insert-target-finder-before
     #'czm-vc-embark-target-git-commit-at-point
     #'embark-target-identifier-at-point)))



(use-package transient
  :ensure t
  :defer t)

(use-package llama
  :ensure t
  :defer t)

(use-package magit
  :defer t
  :hook
  (magit-status-mode . visual-line-mode)
  :init
  (with-eval-after-load 'project
    (add-to-list 'project-switch-commands '(magit-project-status "Magit")))
  :config
  (setopt magit-commit-diff-inhibit-same-window t)
  (add-to-list 'display-buffer-alist
               '("\\`\\*?magit-diff:.*\\*?\\'"
                 (display-buffer-in-side-window)
                 (side . right)
                 (slot . 0)
                 (window-width . 0.45)
                 (window-parameters . ((no-delete-other-windows . t)))))
  :bind
  (:repeat-map
   magit-smerge-repeat-map
   ("RET" . magit-smerge-keep-current)
   ("b" . magit-smerge-keep-base)
   ("l" . magit-smerge-keep-lower)
   ("u" . magit-smerge-keep-upper))
  (:map
   vc-prefix-map
   ("b C" . magit-branch-configure)
   ("b d" . magit-branch-delete)
   ("b r" . magit-rebase-branch)
   ("b x h" . magit-reset-hard)
   ("b x m" . magit-reset-mixed))
  (:map project-prefix-map
        ("m" . magit-project-status)))

(setq auth-sources '("~/.authinfo.gpg"))

(use-package forge
  :ensure
  :after magit)

(defun czm-file-is-tex-or-bib (file)
  "Return t if FILE is a .tex or .bib file."
  (or (string-suffix-p ".tex" file)
      (string-suffix-p ".bib" file)))

(use-package-full publish
  :repo-scan
  :ensure (:host github :repo "ultronozm/publish.el" :depth nil)
  :defer t
  :custom
  (publish-repo-root my-publish-math-repo)
  (publish-disallowed-unstaged-file-predicate #'czm-file-is-tex-or-bib))

(use-package-full magit-fill-column
  :repo-scan
  :ensure (:host github :repo "ultronozm/magit-fill-column.el" :depth nil)
  :hook (git-commit-setup . magit-fill-column-set)
  :custom
  (magit-fill-column-alist '(("emacs" . 64)
                             ("auctex" . 64)
                             ("tex-parens" . 64))))

(use-package git-commit
  :ensure nil
  :bind
  (:map git-commit-mode-map
        ("C-c C-l" . magit-generate-changelog)
        ("C-c C-r" . llm-vc-commit-generate-message)))

(use-package-full llm-vc-commit
  :repo-scan
  :ensure (:host github :repo "ultronozm/llm-vc-commit.el" :depth nil)
  :after log-edit
  :bind (:map log-edit-mode-map
              ("C-c C-r" . llm-vc-commit-generate-message))
  :config
  (setq llm-vc-commit-contribute-file
        (expand-file-name "CONTRIBUTE" my-emacs-source-dir))
  (require 'llm-claude)
  (require 'content-quoter)
  (setq llm-vc-commit-model
        (make-llm-claude
         :key (my/getenv "ANTHROPIC_KEY")
         :chat-model "claude-sonnet-5-5")))

(defun my/diff-hl-mode-hook ()
  "Enable `diff-hl-margin-mode' in `lean4-mode' buffers."
  (when (eq major-mode 'lean4-mode)
    (diff-hl-margin-local-mode (if diff-hl-mode 1 -1))))

(use-package diff-hl
  :ensure (:host github
                 :repo "dgutov/diff-hl")
  :defer t
  :bind
  ("H-d" . diff-hl-mode)
  ("H-D" . diff-hl-set-reference-rev-in-project)
  :config
  (keymap-set diff-hl-command-map "e" #'diff-hl-ediff-current-hunk)
  (add-hook 'diff-hl-mode-hook #'my/diff-hl-mode-hook)
  (setopt diff-hl-goto-hunk-old-revisions t)
  (setopt diff-hl-show-staged-changes nil)
  (set-face-attribute 'diff-hl-insert nil
                      :background "#00ff00"
                      :foreground "#00ff00")
  (set-face-attribute 'diff-hl-delete nil
                      :background "#ff0000"
                      :foreground "#ff0000")
  (set-face-attribute 'diff-hl-change nil
                      :background "#ff00ff"
                      :foreground "#ff00ff")
  (set-face-attribute 'diff-hl-reference-insert nil
                      :background "#008800"
                      :foreground "#008800")
  (set-face-attribute 'diff-hl-reference-delete nil
                      :background "#880000"
                      :foreground "#880000")
  (set-face-attribute 'diff-hl-reference-change nil
                      :background "#880088"
                      :foreground "#880088"))

(use-package-full repo-scan
  :repo-scan
  :ensure (:host github :repo "ultronozm/repo-scan.el" :depth nil)
  :defer t
  :custom
  (repo-scan-manifest-files '("~/dotfiles/repos.manifest")))

;;; edit-indirect


(defun my/edit-indirect-setup ()
  (setq fill-column 999999)
  (setq-local dynexp-math-delimiters 'paren)
  (my/maybe-set-preview-master-local)
  (preview-auto-mode))

(defun my/maybe-edit-indirect-setup ()
  (when (memq major-mode '(LaTeX-mode latex-mode))
    (my/edit-indirect-setup)))

(defun my/edit-indirect-region-elisp (beg end)
  (interactive (progn
                 (unless (use-region-p)
                   (user-error "No active region"))
                 (list (region-beginning) (region-end))))
  (let ((edit-indirect-guess-mode-function
         (lambda (_parent _beg _end)
           (emacs-lisp-mode))))
    (edit-indirect-region beg end t)))

(defun my/edit-indirect-region-LaTeX (beg end)
  (interactive (progn
                 (unless (use-region-p)
                   (user-error "No active region"))
                 (list (region-beginning) (region-end))))
  (let ((edit-indirect-guess-mode-function
         (lambda (_parent _beg _end)
           (if (fboundp 'LaTeX-mode)
               (LaTeX-mode)
             (latex-mode)))))
    (edit-indirect-region beg end t)))

(use-package-full edit-indirect
  :ensure (:host github :repo "ultronozm/edit-indirect"
                 :branch "empty-regions"
                 :remotes ("origin" ("upstream" :repo "Fanael/edit-indirect"))
                 :depth nil)
  :commands (edit-indirect-region
             edit-indirect-commit
             edit-indirect-abort edit-indirect-save)
  :init
  (with-eval-after-load 'embark
    (keymap-set embark-region-map "L" #'my/edit-indirect-region-LaTeX))
  :config
  (add-to-list 'display-buffer-alist
               '("\\`\\*edit-indirect"
                 (display-buffer-reuse-window display-buffer-below-selected)))
  (setopt edit-indirect-empty-region-indicator "|")
  (add-hook 'edit-indirect-after-creation-hook #'my/maybe-edit-indirect-setup))

;;; latex

(defun my-consult-document ()
  "Search the current RefTeX document, excluding common.tex."
  (interactive)
  (require 'reftex)
  (require 'consult)
  (require 'seq)
  (reftex-access-scan-info)
  (let* ((files
          (seq-remove
           (lambda (file)
             (and (stringp file)
                  (equal (file-name-nondirectory file) "common.tex")))
           (reftex-all-document-files)))
         (buffers
          (mapcar (lambda (file)
                    (if (bufferp file)
                        file
                      (find-file-noselect file)))
                  files)))
    (consult-line-multi
     (list :buffer-list buffers :sort nil :filter nil))))

(defun my-LaTeX-mode-setup ()
  (turn-on-reftex)
  (apply #'LaTeX-add-environments
         (mapcar (lambda (env) (list env 'LaTeX-env-label))
                 '("lemma" "exercise" "example" "proposition"
                   "corollary" "remark" "definition" "theorem"
                   "proof")))
  (when my-latex-buffer-face
    (setq buffer-face-mode-face my-latex-buffer-face)
    (buffer-face-mode))
  (outline-minor-mode)
  (abbrev-mode)
  (visual-line-mode)
  (setq fill-column 999999)
  (czm-setup-and-activate-tex-fold)
  (local-set-key (kbd "C-c m") #'my-LaTeX-math-map)
  (setq-local preview-tailor-local-multiplier 1.2))

(defun my-TeX-view-master ()
  "View the entire TeX document, ignoring any active region.
Unlike `TeX-view', this command always views the master file,
even if you've recently performed operations on a region.
This is useful when you want to ensure you're viewing the
complete document rather than just a previewed region."
  (interactive)
  (let ((TeX-current-process-region-p nil))
    (call-interactively #'TeX-view)))

(defun my-elpaca-build-auctex-info (e)
  "Build AUCTeX Info manuals and their directory before linking package E."
  (let ((default-directory (elpaca<-source-dir e)))
    (unless (and elpaca-makeinfo-executable elpaca-install-info-executable)
      (elpaca--fail e "AUCTeX manuals require makeinfo and install-info"))
    ;; The upstream target also generates version.texi and preview-dtxdoc.texi.
    (unless (zerop (car (elpaca--call-with-log
                   e 0 "make"
                   (concat "MAKEINFO=" (shell-quote-argument elpaca-makeinfo-executable))
                   (concat "INSTALL_INFO=" (shell-quote-argument elpaca-install-info-executable))
                   "doc/dir")))
      (elpaca--fail e "Building AUCTeX Info manuals failed"))
    ;; Rediscover the generated files even if Elpaca cached the file list.
    (setf (elpaca<-files e) nil)
    (elpaca-note e "AUCTeX Info compiled and indexed")
    (elpaca-continue e)))

(use-package-full latex
  :ensure `(auctex
            :host nil
            :repo ,(if my-auctex-git-permissions
                       "git@git.savannah.gnu.org:/srv/git/auctex.git"
                     "https://git.savannah.gnu.org/git/auctex.git")
            :depth nil
            :inherit nil
            :build ((:before elpaca-build-link my-elpaca-build-auctex-info)
                    (:not elpaca-build-docs))
            :files ("*.el" "doc/*.info*" "doc/dir" "etc" "images" "latex" "style"))
  ;; :demand                             ; otherwise, madness ensues.
  :config
  ;; AUCTeX skips this default if M-RET is bound when its map is built.
  (define-key LaTeX-mode-map (kbd "M-RET") #'LaTeX-insert-item)
  (setopt preview-image-type 'dvi*)
  (setq TeX-data-directory (expand-file-name "elpaca/builds/auctex" user-emacs-directory))
  (setq TeX-lisp-directory TeX-data-directory)
  (add-to-list 'TeX-file-extensions "tex#?\\.~[^~]+~")
  (with-eval-after-load 'org-src
    (push '("latex" . LaTeX) org-src-lang-modes))
  (put 'LaTeX-narrow-to-environment 'disabled nil)
  (TeX-source-correlate-mode)
  (let ((cmds '(other-window ace-window consult-register-load
                             next-line previous-line
                             beginning-of-buffer end-of-buffer)))
    (with-eval-after-load 'preview
      (dolist (cmd cmds)
        (add-to-list 'preview-auto-reveal-commands cmd)))
    (with-eval-after-load 'tex-fold
      (dolist (cmd cmds)
        (add-to-list 'TeX-fold-auto-reveal-commands cmd))))
  (advice-add 'text-scale-adjust :after (lambda (&rest _) (preview-clearout-buffer)))
  (advice-add 'global-text-scale-adjust :after (lambda (&rest _) (preview-clearout-buffer)))
  (defun czm-tex-font-fold-advice (&rest _)
    "Advice to fold macros after `TeX-font' is called."
    (when TeX-fold-mode
      (save-excursion
        (when (looking-at "}")
          (forward-char))
        (when (looking-back "[{}]" (- (point) 1))
          (backward-sexp))
        (let ((macro-start (point)))
          (forward-sexp)
          (font-lock-ensure macro-start (point))
          (goto-char macro-start)
          (TeX-fold-macro)))))
  (advice-add 'TeX-font :after #'czm-tex-font-fold-advice)
  :hook
  (LaTeX-mode . my-LaTeX-mode-setup)
  (TeX-mode . prettify-symbols-mode)
  (prog-mode . my/maybe-set-preview-master-local)
  :bind
  (:map LaTeX-mode-map
        ("M-s l" . my-consult-document)
        ("C-c C-g" . czm-latex-calc-grab)
        ("C-c C-n" . nil) ; TeX-normal-mode
        ("C-c #" . nil)
        ("C-c i" . LaTeX-make-inline)
        ("C-c p e" . LaTeX-repeat-recent-math)
        ([remap next-error])
        ([remap previous-error])
        ("M-n" . next-error)
        ("M-p" . previous-error)
        ("C-c C-v" . my-TeX-view-master))
  :custom
  (TeX-auto-save t)
  (TeX-parse-self t)
  (TeX-outline-extra
   (mapcar (lambda (env) (list env 1)) '("\\\\bibliography\\b" "\\\\printindex\\b" "\\\\begin{thebibliography")))
  ;; Don't ask for section labels.  Do fold after inserting a section.
  (LaTeX-section-hook '(LaTeX-section-heading
                        LaTeX-section-title
                        LaTeX-section-section
                        (lambda ()
                          (forward-line -1)
                          (let ((beg (line-beginning-position))
                                (end (line-end-position)))
                            (font-lock-fontify-region beg end)
                            (TeX-fold-region beg end))
                          (forward-line 1))))

  (preview-auto-cache-preamble t)
  ;; (TeX-fold-quotes-on-insert t)
  (TeX-fold-bib-files (list my-master-bib-file))
  (TeX-ignore-warnings "Package hyperref Warning: Token not allowed in a PDF string")
  (TeX-insert-macro-default-style 'mandatory-args-only)
  ;; (TeX-suppress-ignored-warnings t)
  (LaTeX-insert-into-comments nil)
  :custom-face
  (preview-face ((t (:background unspecified)))))

(defvar-keymap tex-error-repeat-map
  :doc "Keymap to repeat TeX error navigation commands.
Used in `repeat-mode'."
  :repeat t
  "`" #'TeX-next-error
  "~" #'TeX-previous-error)

(defun my-LaTeX-toggle-numbered ()
  "Convert math construct at point to \"equation*\".
If the math construct is already \"equation*\", then toggle with the
numbered variant \"equation\"."
  (interactive)
  (unless (texmathp) (user-error "Not inside math"))
  (let ((current (car texmathp-why)))
    (LaTeX-modify-math
     (pcase current
       ("equation*" "equation")
       ("equation" "equation*")
       (_ "equation*")))))

(defun my-LaTeX-toggle-align ()
  "Toggle math environment at point between \"equation\" and \"align\"."
  (interactive)
  (unless (texmathp) (user-error "Not inside math"))
  (let ((current (car texmathp-why)))
    (LaTeX-modify-math
     (pcase current
       ("align*" "equation*")
       ("equation*" "align*")
       ("align" "equation")
       ("equation" "align")
       (_ "align*")))))

(defun my-LaTeX-toggle-multline ()
  "Toggle math environment at point between \"equation\" and \"multline\"."
  (interactive)
  (unless (texmathp) (user-error "Not inside math"))
  (let ((current (car texmathp-why)))
    (LaTeX-modify-math
     (pcase current
       ("multline*" "equation*")
       ("equation*" "multline*")
       ("multline" "equation")
       ("equation" "multline")
       (_ "multline*")))))

(defvar-keymap my-LaTeX-math-map
  :doc "Math conversion/toggle commands for LaTeX."
  :prefix t
  "c" #'latex-math-from-calc
  "n" #'my-LaTeX-toggle-numbered
  "a" #'my-LaTeX-toggle-align
  "m" #'my-LaTeX-toggle-multline)

(defun czm-copy-standard-tex-files ()
  "Copy standard TeX files to the current directory."
  (interactive)
  ;; ask the user if he really wants to copy files into the current directory
  (if (y-or-n-p (format "Copy standard TeX files to %s? " default-directory))
      (let ((files (list my-common-tex-file my-master-bib-file)))
        (dolist (file files)
          (let ((source (expand-file-name file))
                (dest (expand-file-name (file-name-nondirectory file)
                                        default-directory)))
            (copy-file source dest t))))
    (message "Aborted.")))

(use-package-full preview-tailor
  :repo-scan
  :ensure (:host github :repo "ultronozm/preview-tailor.el" :depth nil)
  :after preview
  :demand
  :config
  (preview-tailor-init)
  :hook
  (kill-emacs . preview-tailor-save)
  :custom
  (preview-tailor-additional-factor-function
   (lambda () (if (string-suffix-p ".lean" (buffer-file-name)) 0.6 0.833))))

(use-package-full czm-tex-util
  :repo-scan
  :ensure (:host github :repo "ultronozm/czm-tex-util.el" :depth nil)
  :after latex)

(defun my/backward-word-fold-macro ()
  (interactive)
  (when TeX-fold-mode
    (save-excursion
      (backward-word)
      (TeX-fold-item 'macro))))

(defun my-yank-after-advice (&rest _)
  "Fold any yanked ref or eqref."
  (and (eq major-mode 'LaTeX-mode)
       TeX-fold-mode
       (string-match "\\\\\\(ref\\|eqref\\){\\([^}]+\\)}"
                     (current-kill 0))
       (my/backward-word-fold-macro)))

(defun my-latex-fold-current-environment (&rest _)
  "Fold the current LaTeX environment after `LaTeX-environment' is called."
  (when (derived-mode-p 'LaTeX-mode)
    (save-excursion
      (let ((begin (save-excursion (LaTeX-find-matching-begin) (point)))
            (end (save-excursion (LaTeX-find-matching-end) (point))))
        (TeX-fold-region begin end)))))

(advice-add 'LaTeX-environment :after #'my-latex-fold-current-environment)

(use-package-full czm-pythontex
  :ensure (:host github :repo "ultronozm/czm-pythontex.el"
                 :depth nil)
  :after latex
  :bind (:map LaTeX-mode-map
              ("C-c '" . czm-tex-pythontex-edit-indirect))
  :config
  (czm-tex-pythontex-flush-left-begin-end-mode 1))

(defun my-TeX-fold-mathrm (&optional argument)
  "Fold a braced \\mathrm ARGUMENT, but leave unbraced uses alone."
  (or argument 'abort))

(defun czm-setup-and-activate-tex-fold ()
  (require 'czm-pythontex)
  (require 'czm-tex-jump)
  (require 'czm-tex-ref)
  (setq TeX-fold-macro-spec-list
        (seq-remove (lambda (item)
                      (and (numberp (car item))
                           (= (car item) 1)))
                    TeX-fold-macro-spec-list))
  (dolist (item `(("[{2}]||[href]" ("href"))
                  ("🌱" ("documentclass"))
                  ("🌌" ("input"))
                  ("📚" ("bibliography"))
                  ("📖" ("bibliographystyle"))
                  ("✅" ("leanok"))
                  ("❡❡ {1}" ("part" "part*"))
                  ("❡ {1}" ("chapter" "chapter*"))
                  ("§ {1}" ("section" "section*"))
                  ("§§ {1}" ("subsection" "subsection*"))
                  ("§§§ {1}" ("subsubsection" "subsubsection*"))
                  ("¶ {1}" ("paragraph" "paragraph*"))
                  ("¶¶ {1}" ("subparagraph" "subparagraph*"))
                  (1 ("emph" "textit" "textsl" "textmd" "textrm" "textsf"
                      "texttt" "textbf" "textsc" "textup"))
                  (,(lambda (text) (propertize text 'face '(underline)))
                   ("underline"))
                  (,(lambda (text) (propertize text 'face '(:strike-through t)))
                   ("sout"))))
    (add-to-list 'TeX-fold-macro-spec-list item))
  (dolist (item `(((my-TeX-fold-mathrm . (0 . 1)) ("mathrm"))))
    (add-to-list 'TeX-fold-macro-spec-list item))
  (dolist (item `((("🌅" . "🌇") ("document"))
                  (("⚡" . "⚡") ("minted" "minted*"))
                  ((czm-tex-fold-format-pythontex-environment . "⚡")
                   ,czm-tex-pythontex-environments)
                  (("♣" . "♣") ("results" "results*"))
                  ((TeX-fold-format-theorem-environment . "◼")
                   ("idea" "solution" "quote"
                    "writingtask"))))
    (add-to-list 'TeX-fold-begin-end-spec-list item))
  ;; (dolist (item (list #'TeX-fold-quotes #'TeX-fold-dashes))
  ;;   (add-to-list 'TeX-fold-region-functions item))
  (setq TeX-fold-region-functions '(TeX-fold-verbs))
  (advice-add 'LaTeX-insert-item :after #'my/backward-word-fold-macro)
  (advice-add 'yank :after #'my-yank-after-advice)
  (TeX-fold-mode 1)
  (auctex-label-numbers-mode 1)
  (remove-hook 'LaTeX-mode-hook #'czm-setup-and-activate-tex-fold)
  (add-hook 'LaTeX-mode-hook #'TeX-fold-mode))

(use-package-full czm-tex-jump
  :repo-scan
  :ensure (:host github :repo "https://github.com/ultronozm/czm-tex-jump.el.git" :depth nil
                 :inherit nil)
  ;; :after avy
  :after latex
  :bind
  (:map LaTeX-mode-map
        ("s-r" . czm-tex-jump))
  :hook (LaTeX-mode . czm-tex-jump-setup))

(use-package-full czm-tex-ref
  :repo-scan
  :ensure (:host github :repo "ultronozm/czm-tex-ref.el"
                 :depth nil)
  :after latex
  :custom
  (czm-tex-ref-master-bib-file my-master-bib-file)
  (czm-tex-ref-rearrange-bib-entries t)
  (czm-tex-ref-labelable-environments '("align" "gather" "flalign" "multline" "lemma" "exercise" "example" "proposition" "corollary" "remark" "definition" "theorem" "eqnarray" "equation" "conjecture" "question" "figure" "table" "problem" "fact" "rem" "prop"))
  :bind
  (:map global-map
        ("C-c 0" . czm-tex-ref-bib))
  (:map LaTeX-mode-map
        ("C-c 9" . czm-tex-ref-label)
        ("C-c 0" . czm-tex-ref-bib)))

(with-eval-after-load 'latex
  (require 'latex-flymake)
  (with-eval-after-load 'attrap
    (setcdr (assoc 'LaTeX-flymake attrap-flymake-backends-alist)
            #'czm-attrap-LaTeX-fixer-flymake)))

(use-package-full dynexp
  :repo-scan
  :ensure (:host github :repo "ultronozm/dynexp.el" :depth nil)
  :after latex
  :hook (LaTeX-mode . dynexp-latex-setup)
  :bind (:map LaTeX-mode-map
              ("SPC" . dynexp-space)
              ("TAB" . dynexp-next)))

(use-package-full czm-tex-edit
  :repo-scan
  :ensure (:host github :repo "ultronozm/czm-tex-edit.el" :depth nil
                 :inherit nil)
  :after latex dynexp
  ;; :demand ; should come after latex and dynexp
  :bind
  (:map LaTeX-mode-map
        ;; ("C-c t a" . czm-tex-edit-alertify) ;; add to TeX-font?
        ;; ("C-c t l" . czm-tex-edit-underline)
        ;; ("C-c t u" . czm-tex-edit-unemphasize)
        ("C-c t e" . czm-tex-edit-external-document-link)
        ;; ("C-c p e" . czm-tex-edit-repeat-most-recent-equation)
        ;; ("C-c p d" . czm-tex-edit-repeat-line-contents)
        ;; ("C-c p r" . czm-tex-edit-repeat-region)
        ("C-c p s" . czm-tex-edit-substackify)
        ;; ("C-c p i" . czm-tex-edit-yank-interior-delete-delim)
        ("C-c p f" . czm-tex-edit-fractionify-region)
        ;; ("C-c p b" . czm-tex-edit-enlarge-parentheses)
        ("C-c p h" . czm-tex-edit-split-equation)
        ("C-<return>" . czm-tex-edit-return)
        ;; ("$" . czm-tex-edit-insert-dollar-or-wrap-region) ; not necessary w/ electric-pair-mode?
        ("\"" . czm-tex-edit-insert-quote-or-wrap-region))
  :config
  (czm-tex-edit-define-color-functions-and-bindings
   "C-c t c"
   (("red" . "r") ("green" . "g") ("blue" . "b") ("yellow" . "y") ("orange" . "o") ("purple" . "p") ("black" . "k") ("white" . "w") ("cyan" . "c") ("magenta" . "m") ("lime" . "l") ("teal" . "t") ("violet" . "v") ("pink" . "i") ("brown" . "n") ("gray" . "a") ("darkgreen" . "d") ("lightblue" . "h") ("lavender" . "e") ("maroon" . "u") ("beige" . "j") ("indigo" . "x") ("turquoise" . "q") ("gold" . "f") ("silver" . "s") ("bronze" . "z"))))

(use-package-full auctex-cont-latexmk
  :repo-scan
  :ensure (:host github :repo "ultronozm/auctex-cont-latexmk.el" :depth nil)
  :after latex
  :bind (:map LaTeX-mode-map ("C-c k" . auctex-cont-latexmk-toggle))
  :custom
  (auctex-cont-latexmk-command
   '("latexmk -pvc -shell-escape -pdf -view=none -e "
     ("$pdflatex=q/pdflatex %O -synctex=1 -file-line-error -interaction=nonstopmode %S/"))))

(defun my/preview-auto-mode-ensure-TeX-master (arg)
  (interactive "P")
  (if arg
      (progn
        (preview-auto-mode -1)
        (preview-clearout-buffer))
    (when (bound-and-true-p TeX-master)
      (my/maybe-set-preview-master-local))
    (preview-auto-mode (if preview-auto-mode -1 1))))

(use-package-full preview-auto
  :repo-scan
  :ensure (:host github :repo "ultronozm/preview-auto.el" :depth nil)
  :after latex
  :hook (LaTeX-mode . preview-auto-setup)
  :init
  (keymap-global-set "H-r" #'my/preview-auto-mode-ensure-TeX-master)
  :config
  (setopt preview-LaTeX-command-replacements
          '(preview-LaTeX-disable-pdfoutput))
  (setq preview-protect-point t)
  (setq preview-locating-previews-message nil)
  (setopt preview-visibility-style 'always
          preview-keep-stale-images t)
  (defun my/auctex-preview-stabilize-display ()
    "Keep AUCTeX preview redisplay from moving the viewport around."
    (setq-local make-cursor-line-fully-visible nil)
    (setq-local auto-window-vscroll nil)
    (setq-local show-help-function nil)
    (setq-local TeX-fold-help-echo-max-length 0)
    (setq-local TeX-fold-auto-reveal-commands
                (remove 'mouse-set-point TeX-fold-auto-reveal-commands))
    (my/auctex-preview-sanitize-buffer-overlays))
  (defun my/auctex-preview-sanitize-string (string)
    "Remove hover-only properties from STRING."
    (when (stringp string)
      (ignore-errors
        (remove-text-properties 0 (length string)
                                '(help-echo nil mouse-face nil)
                                string)))
    string)
  (defun my/auctex-preview-sanitize-overlay (ov)
    "Remove hover-only properties from AUCTeX preview/fold overlay OV."
    (when (overlayp ov)
      (when (memq (overlay-get ov 'category) '(preview-overlay TeX-fold))
        (overlay-put ov 'help-echo nil)
        (overlay-put ov 'mouse-face nil)
        (when-let ((strings (overlay-get ov 'strings)))
          (my/auctex-preview-sanitize-string (car-safe strings))
          (my/auctex-preview-sanitize-string (cdr-safe strings))))))
  (defun my/auctex-preview-sanitize-buffer-overlays ()
    "Remove hover-only AUCTeX overlay properties in the current buffer."
    (when (derived-mode-p 'tex-mode)
      (dolist (ov (overlays-in (point-min) (point-max)))
        (my/auctex-preview-sanitize-overlay ov))))
  (defun my/auctex-preview-sanitize-overlay-advice (orig &rest args)
    "Run ORIG, then strip hover-only properties from preview/fold overlays."
    (prog1 (apply orig args)
      (when-let ((ov (car-safe args)))
        (my/auctex-preview-sanitize-overlay ov))
      (my/auctex-preview-sanitize-buffer-overlays)))
  (add-hook 'LaTeX-mode-hook #'my/auctex-preview-stabilize-display)
  (add-hook 'TeX-mode-hook #'my/auctex-preview-stabilize-display)
  (dolist (fn '(preview-toggle preview-overlay-updated TeX-fold-hide-item))
    (when (fboundp fn)
      (advice-remove fn #'my/auctex-preview-sanitize-overlay-advice)
      (advice-add fn :around #'my/auctex-preview-sanitize-overlay-advice)))
  (defconst my/auctex-preview--mouse-commands
    '(mwheel-scroll mac-mwheel-scroll pixel-scroll-precision
                    pixel-scroll-start-momentum pixel-scroll-interpolate-down
                    pixel-scroll-interpolate-up mouse-set-point mouse-drag-region
                    mouse-save-then-kill scroll-bar-toolkit-scroll
                    scroll-bar-scroll-down scroll-bar-scroll-up)
    "Mouse commands that should not reveal AUCTeX previews or folds.")
  (defconst my/auctex-preview--scroll-commands
    '(mwheel-scroll mac-mwheel-scroll pixel-scroll-precision
                    pixel-scroll-start-momentum pixel-scroll-interpolate-down
                    pixel-scroll-interpolate-up scroll-bar-toolkit-scroll
                    scroll-bar-scroll-down scroll-bar-scroll-up)
    "Mouse scrolling commands after which TeX point should follow the view.")
  (defconst my/auctex-preview--mouse-events
    '(wheel-up wheel-down wheel-left wheel-right touch-end
               mouse-1 mouse-2 mouse-3 mouse-4 mouse-5 mouse-6 mouse-7)
    "Mouse event basic types that should not reveal AUCTeX previews or folds.")
  (defconst my/auctex-preview--scroll-events
    '(wheel-up wheel-down wheel-left wheel-right touch-end)
    "Mouse event basic types that scroll TeX buffers.")
  (defun my/auctex-preview--event-window (event)
    "Return EVENT's live window, if any."
    (when (and event (eventp event))
      (let* ((start (ignore-errors (event-start event)))
             (window (and start (posn-window start))))
        (when (window-live-p window)
          window))))
  (defun my/auctex-preview--event-window-buffer (event)
    "Return EVENT's window buffer, if EVENT points at a live window."
    (when-let ((window (my/auctex-preview--event-window event)))
      (window-buffer window)))
  (defun my/auctex-preview--buffer-p (&optional buffer)
    "Return non-nil when BUFFER is a TeX buffer using automatic previews."
    (let ((buffer (or buffer (current-buffer))))
      (and (buffer-live-p buffer)
           (with-current-buffer buffer
             (and (derived-mode-p 'tex-mode)
                  (bound-and-true-p preview-auto-mode))))))
  (defun my/auctex-preview--window-p (window)
    "Return non-nil when WINDOW displays an automatic-preview TeX buffer."
    (and (window-live-p window)
         (my/auctex-preview--buffer-p (window-buffer window))))
  (defun my/auctex-preview--command-window ()
    "Return the live window affected by the current mouse command."
    (or (my/auctex-preview--event-window last-input-event)
        (selected-window)))
  (defun my/auctex-preview--event-basic-type ()
    "Return `last-input-event' basic type, ignoring non-events."
    (when (eventp last-input-event)
      (ignore-errors (event-basic-type last-input-event))))
  (defun my/auctex-preview--mouse-command-p ()
    "Return non-nil when the current command came from mouse scrolling/clicking."
    (or (memq this-command my/auctex-preview--mouse-commands)
        (memq (my/auctex-preview--event-basic-type)
              my/auctex-preview--mouse-events)))
  (defun my/auctex-preview--scroll-command-p ()
    "Return non-nil when the current command scrolls via mouse input."
    (or (memq this-command my/auctex-preview--scroll-commands)
        (memq (my/auctex-preview--event-basic-type)
              my/auctex-preview--scroll-events)))
  (defun my/auctex-preview--mouse-command-in-preview-buffer-p ()
    "Return non-nil for mouse commands affecting an automatic-preview buffer."
    (and (my/auctex-preview--mouse-command-p)
         (or (my/auctex-preview--buffer-p)
             (my/auctex-preview--window-p
              (my/auctex-preview--command-window)))))
  (defun my/auctex-preview--point-outside-display-overlay (pos)
    "Return a nearby POS outside AUCTeX display overlays."
    (catch 'pos
      (dolist (ov (overlays-at pos))
        (when (or (eq (overlay-get ov 'category) 'TeX-fold)
                  (and (eq (overlay-get ov 'category) 'preview-overlay)
                       (eq (overlay-get ov 'preview-state) 'active)))
          (let ((end (overlay-end ov)))
            (when (and (integerp end) (<= end (point-max)))
              (throw 'pos end)))))
      pos))
  (defun my/auctex-preview--visible-window-point (window)
    "Return a stable visible buffer position for WINDOW."
    (with-current-buffer (window-buffer window)
      (save-excursion
        (goto-char (window-start window))
        (ignore-errors
          (vertical-motion (max 0 (/ (max 1 (window-body-height window)) 3))
                           window))
        (let ((pos (my/auctex-preview--point-outside-display-overlay
                    (point))))
          (if (pos-visible-in-window-p pos window t)
              pos
            (window-start window))))))
  (defun my/auctex-preview--stable-window-point (window)
    "Return WINDOW's current point if visible, otherwise a visible anchor."
    (with-current-buffer (window-buffer window)
      (or (catch 'pos
            (dolist (pos (list (point) (window-point window)))
              (let ((pos (my/auctex-preview--point-outside-display-overlay
                          pos)))
                (when (pos-visible-in-window-p pos window t)
                  (throw 'pos pos)))))
          (my/auctex-preview--visible-window-point window))))
  (defun my/auctex-preview--stabilize-window-after-scroll (window)
    "Keep automatic-preview TeX WINDOW anchored after mouse scrolling."
    (when (my/auctex-preview--window-p window)
      (let ((start (window-start window))
            (vscroll (window-vscroll window t))
            (pos (my/auctex-preview--stable-window-point window)))
        (with-current-buffer (window-buffer window)
          (setq disable-point-adjustment t)
          (goto-char pos)
          (set-window-point window pos))
        (set-window-start window start t)
        (set-window-vscroll window vscroll t))))
  (defun my/auctex-preview--skip-mouse-point-motion (orig &rest args)
    "Avoid `preview-move-point' shoving point during mouse activity."
    (if (my/auctex-preview--mouse-command-in-preview-buffer-p)
        (setq disable-point-adjustment t)
      (apply orig args)))
  (defun my/auctex-preview--skip-mouse-fold-reveal (orig &rest args)
    "Avoid `TeX-fold-post-command' opening/closing folds during mouse activity."
    (unless (my/auctex-preview--mouse-command-in-preview-buffer-p)
      (apply orig args)))
  (defun my/auctex-preview--no-mouse-auto-reveal (orig &rest args)
    "Do not treat mouse activity as an AUCTeX reveal command."
    (and (not (my/auctex-preview--mouse-command-in-preview-buffer-p))
         (apply orig args)))
  (defun my/auctex-preview--preserve-point-for-mouse (orig &rest args)
    "Run ORIG, then anchor preview TeX buffers after mouse scrolling."
    (let ((window (my/auctex-preview--command-window)))
      (prog1 (apply orig args)
        (when (and (my/auctex-preview--mouse-command-p)
                   (my/auctex-preview--window-p window))
          (with-current-buffer (window-buffer window)
            (setq disable-point-adjustment t))
          (when (my/auctex-preview--scroll-command-p)
            (my/auctex-preview--stabilize-window-after-scroll window))))))
  (advice-remove 'preview-move-point
                 #'my/auctex-preview--skip-mouse-point-motion)
  (advice-add 'preview-move-point
              :around #'my/auctex-preview--skip-mouse-point-motion)
  (dolist (fn '(TeX-fold-post-command
                preview-auto-reveal-p TeX-fold-auto-reveal-p))
    (when (fboundp fn)
      (advice-remove fn #'my/auctex-preview--skip-mouse-fold-reveal)
      (advice-remove fn #'my/auctex-preview--no-mouse-auto-reveal)))
  (when (fboundp 'TeX-fold-post-command)
    (advice-add 'TeX-fold-post-command
                :around #'my/auctex-preview--skip-mouse-fold-reveal))
  (dolist (fn '(preview-auto-reveal-p TeX-fold-auto-reveal-p))
    (when (fboundp fn)
      (advice-add fn :around #'my/auctex-preview--no-mouse-auto-reveal)))
  (dolist (cmd my/auctex-preview--mouse-commands)
    (when (fboundp cmd)
      (advice-remove cmd #'my/auctex-preview--preserve-point-for-mouse)
      (advice-add cmd :around
                  #'my/auctex-preview--preserve-point-for-mouse)))
  (defun czm-setup-tex-file--local-common-tex-file ()
    "Return local path to common.tex for current buffer, or nil."
    (let* ((dir (file-name-directory (or buffer-file-name default-directory)))
           (path (and dir (expand-file-name "common.tex" dir))))
      (when (and path (file-readable-p path))
        path)))
  (defconst my/latex-paper-template
    "\\documentclass[reqno]{amsart} \\input{common.tex}

\\begin{document}

<+++>

\\bibliography{refs}{} \\bibliographystyle{plain}
\\end{document}
"
    "Template for a math paper using common.tex.")
  (defun my/insert-latex-template (template)
    "Insert TEMPLATE and initialize its dynexp placeholders and folding."
    (require 'dynexp)
    (let ((last-abbrev-location (point))
          (last-abbrev nil))
      (insert template)
      (dynexp-fold)))
  (defvar my/latex-templates
    '(("Math paper" . czm-setup-tex-file-experimental)
      ("Empty" . ignore))
    "LaTeX template names and commands that insert them.
Additional templates can be registered in init-personal.el.")
  (defun my/auto-insert-latex ()
    "Choose and set up a new LaTeX document, defaulting to a math paper."
    (interactive)
    (let ((choice (completing-read "LaTeX template: " my/latex-templates
                                   nil t nil nil "Math paper")))
      (funcall (cdr (assoc choice my/latex-templates)))))
  (defun czm-setup-tex-file-experimental ()
    "Insert a math paper and set up outline navigation and previews."
    (interactive)
    (my/insert-latex-template my/latex-paper-template)
    (save-buffer)
    (call-interactively #'outline-previous-heading)
    (call-interactively #'foldout-zoom-subtree)
    (forward-line 2)
    (if (czm-setup-tex-file--local-common-tex-file)
        (progn
          (unless (bound-and-true-p preview-auto-mode)
            (preview-auto-mode 1))
          ;; Defer preamble caching so preview-auto/timers settle first.
          (let ((buf (current-buffer)))
            (run-with-timer
             0.05 nil
             (lambda (b)
               (when (buffer-live-p b)
                 (with-current-buffer b
                   (ignore-errors
                     (call-interactively #'preview-cache-preamble)))))
             buf)))
      (message
       "czm-setup-tex-file: missing `common.tex' in %s; skipping preview setup (M-x czm-copy-standard-tex-files)"
       (abbreviate-file-name
        (or (file-name-directory (or buffer-file-name default-directory))
            default-directory)))))
  (defalias 'czm-setup-tex-file #'czm-setup-tex-file-experimental)
  (add-to-list 'auto-insert-alist
               '("\\.tex\\'" . my/auto-insert-latex))
  (setopt preview-auto-chars-above 1200)
  (setopt preview-auto-chars-below 1800)
  (setopt preview-auto-interval 0.3))

(use-package-full buframe
  :defer t)

(use-package-full auctex-label-numbers
  :repo-scan
  :ensure (:host github :repo "ultronozm/auctex-label-numbers.el" :depth nil)
  :after latex)

(use-package-full library
  :repo-scan
  :after latex czm-tex-util
  :defer t
  :ensure (:host github :repo "ultronozm/library.el" :depth nil)
  :custom
  (library-pdf-directory my-pdf-folder)
  (library-bibtex-file my-master-bib-file)
  (library-download-directory my-downloads-folder)
  (library-org-capture-template-key "j"))

(defvar my/library-download-history nil
  "Minibuffer history for `my/library-download-paper'.")

(defun my/library-download-paper (description)
  "Ask a new Codex shell to download and file the paper DESCRIPTION.
Use Low thought level for this session and submit the request immediately.
DESCRIPTION may be a title, citation, DOI, URL, arXiv ID, or local PDF path."
  (interactive (list (read-string "Paper to download and file: "
                                  nil 'my/library-download-history)))
  (when (string-empty-p (string-trim description))
    (user-error "Please describe a paper"))
  (require 'library)
  (require 'agent-shell)
  (require 'agent-shell-openai)
  (let* ((default-directory (file-name-directory
                             (expand-file-name library-bibtex-file)))
         (agent-shell-session-strategy 'new)
         (config (agent-shell-openai-make-codex-config))
         (prompt
          (format
           (concat
            "Download and register this paper in my Emacs library:\n\n%s\n\n"
            "Read %s and use its methods through emacsclient in the running "
            "Emacs session, respecting its configured paths and live buffers. "
            "The bibliography is %s and the PDF directory is %s.\n\n"
            "Identify the paper and obtain accurate BibTeX from authoritative "
            "sources. Check for an existing entry by title, DOI, and arXiv ID; "
            "reuse its citation key and preserve existing metadata. Prefer the "
            "published PDF when accessible; otherwise use arXiv or an author "
            "manuscript and clearly report which version was obtained. Retain "
            "published bibliographic details when known. Do not purchase access.\n\n"
            "Verify the downloaded file is the correct PDF. Use library.el to "
            "deposit the bibliography, name and file the PDF, and create the "
            "journal entry (library-import-pdf). For arXiv, "
            "also fetch sources when library-download-arxiv-include-source is "
            "enabled. Check destination files before replacing anything; "
            "preserve an existing manuscript when upgrading to a published PDF. "
            "For a supplied whole book, register the edited volume separately "
            "and extract the requested chapter by verified printed page numbers; "
            "keep its incollection entry independently usable.\n\n"
            "Complete the download and registration, then report the local PDF "
            "path, citation key, version, and any unavailable items.")
           description
           (expand-file-name "elpaca/repos/library/library.el"
                             user-emacs-directory)
           (expand-file-name library-bibtex-file)
           (expand-file-name library-pdf-directory))))
    (setf (alist-get :default-config-options config)
          (lambda () '(("thought_level" . "low"))))
    (let ((shell-buffer (agent-shell-start :config config)))
      (with-current-buffer shell-buffer
        (agent-shell-insert :text prompt :submit t :shell-buffer shell-buffer))
      shell-buffer)))

(use-package-full tex-parens
  :repo-scan
  :ensure (:host github :repo "ultronozm/tex-parens.el" :depth nil)
  :after latex
  :config
  (repeat-mode 1)
  (defun czm-tex-jump-back-with-breadcrumb ()
    (interactive)
    (save-excursion (insert "<++>"))
    (call-interactively #'tex-parens-backward-down-list))
  (add-to-list 'preview-auto-reveal-commands #'czm-tex-jump-back-with-breadcrumb)
  (bind-keys
   :map tex-parens-structural-edit-map
   ("n" . tex-parens-forward-list)
   ("p" . tex-parens-backward-list)
   ("u" . tex-parens-backward-up-list)
   ("M-u" . tex-parens-up-list)
   ("g" . tex-parens-down-list)
   ("M-g" . tex-parens-backward-down-list)
   ("f" . tex-parens-forward-sexp)
   ("b" . tex-parens-backward-sexp)
   ("a" . tex-parens-beginning-of-list)
   ("A" . tex-parens-kill-to-beginning-of-list)
   ("e" . tex-parens-end-of-list)
   ("E" . tex-parens-kill-to-end-of-list)
   ("i" . tex-parens-mark-inner)
   ("[" . beginning-of-defun)
   ("]" . end-of-defun)
   ("k" . kill-sexp)
   (">" . tex-parens-burp-right)
   ("<" . tex-parens-burp-left)
   ("C-/" . undo)
   ("r" . tex-parens-raise-sexp)
   ("/" . tex-parens-delete-pair)
   ("t" . transpose-sexps)
   ("w" . kill-region)
   ("M-w" . kill-ring-save)
   ("y" . yank)
   ("RET" . TeX-newline))
  :bind
  (:map
   LaTeX-mode-map
   ("M-i" . tex-parens-mark-inner)
   ("s-j" . tex-parens-avy-jump-to-math)
   ("C-M-j" . czm-tex-jump-back-with-breadcrumb)
   ("s-c" . tex-parens-avy-copy-math)
   ("s-e" . tex-parens-end-of-list)
   ("s-a" . tex-parens-beginning-of-list)
   ("s-E" . tex-parens-kill-to-end-of-list)
   ("s-A" . tex-parens-kill-to-beginning-of-list)
   ("C-c p =" . tex-parens-increase-delimiter-size)
   ("C-c p -" . tex-parens-decrease-delimiter-size))
  (:repeat-map
   tex-parens-delimiter-size-repeat-map
   ("=" . tex-parens-increase-delimiter-size)
   ("-" . tex-parens-decrease-delimiter-size))
  :hook
  (LaTeX-mode . tex-parens-mode))

(use-package-full tex-item
  :repo-scan
  :ensure (:host github :repo "ultronozm/tex-item.el" :depth nil)
  :after latex
  :config
  (defvar-keymap tex-item-map
    :repeat t
    "n" #'tex-item-forward
    "p" #'tex-item-backward
    "SPC" #'tex-item-mark
    "k" #'tex-item-kill
    "<backspace>" #'tex-item-backward-kill
    "t" #'tex-item-transpose
    "<down>" #'tex-item-move-down
    "<up>" #'tex-item-move-up)
  (define-key LaTeX-mode-map (kbd "M-g M-i") tex-item-map))

;;; sage

(use-package-full sage
  :ensure (:host nil :repo "https://codeberg.org/ultronozm/sage-mode"
                 :remotes
                 ("origin"
                  ("upstream" :repo "https://codeberg.org/rahguzar/sage-mode"))
                 :depth nil
                 :main "sage.el")
  :defer t
  :config
  (defun my/setup-sage ()
    "Set up completion for Sage mode."
    (setq-local completion-styles '(basic))
    (setq-local corfu-sort-function 'nil)
    (corfu-mode)
    (setq-local orderless-component-separator (rx (or "_" ".")))
    (setq-local gud-pdb-command-name "sage -python -m pdb"))
  (add-hook 'sage-mode-hook #'my/setup-sage)
  (add-hook 'sage-shell-mode-hook #'my/setup-sage)
  (add-to-list 'org-src-lang-modes '("sage" . sage))
  (sage-extend-semantic-python-filepatterns)
  :custom
  (sage-rich-output t))

(with-eval-after-load 'eglot
  (add-to-list
   'eglot-server-programs
   '((python-mode) . ("sage" "-python" "-m" "pylsp"))))

(defun my/sage-debug-current-file ()
  (interactive)
  (let ((gud-pdb-command-name
         (concat "sage -python -m pdb "
                 (shell-quote-argument
                  (file-relative-name (buffer-file-name))))))
    (call-interactively #'pdb)))

(use-package-full mmm-mode
  :defer t
  :custom (mmm-global-mode nil)
  :config
  (face-spec-set 'mmm-default-submode-face
                 '((((background light)) (:background "#ddffff"))
                   (((background dark)) (:background "#004444")))
                 'face-defface-spec))

(use-package-full czm-tex-mint
  :disabled
  :repo-scan
  :ensure (:host github :repo "ultronozm/czm-tex-mint.el" :depth nil)
  :after latex mmm-mode
  ;; :demand t
  :custom (LaTeX-command "latex -shell-escape")
  :config (czm-tex-mint-initialize)
  :bind
  (:map czm-tex-mint-mode-map
        ("C-c C-c" . czm-tex-mint-evaluate)
        ("C-c C-l" . czm-tex-mint-evaluate-latex))
  :hook
  (mmm-sage-shell:sage-mode-enter . czm-tex-mint-enable)
  (mmm-sage-shell:sage-mode-exit . czm-tex-mint-disable))

(use-package-full symtex
  :repo-scan
  :ensure (:host github :repo "ultronozm/symtex.el" :depth nil)
  :after latex
  :bind
  (:map global-map ("C-c V" . symtex-process))
  (:map LaTeX-mode-map ("C-c v" . symtex-dwim)))

;;; lean

(defun czm-set-lean4-local-variables ()
  (setq-local preview-tailor-local-multiplier 0.7)
  (my/maybe-set-preview-master-local)
  (setq-local flymake-show-diagnostics-at-end-of-line nil)
  ;; lean4-mode's non-plain info buffer uses a synchronous JSON-RPC
  ;; request (`$/lean/rpc/connect`), which can make Emacs feel stuck
  ;; over TRAMP.  Prefer the async plain-goal path for remote buffers.
  (when (file-remote-p default-directory)
    (setq-local lean4-info-plain t)
    (setq-local lean4-idle-delay 0.2)))

(use-package lean4-mode
  :repo-scan
  :ensure (:host github
                 :repo "ultronozm/lean4-mode"
                 :branch "eglot"
                 :files ("*.el" "data")
                 :remotes ("origin"
                           ("bustercopley" :repo "bustercopley/lean4-mode")
                           ("leanprover-community" :repo "leanprover-community/lean4-mode"))
                 :inherit nil)
  :diminish
  :hook
  (lean4-mode . czm-set-lean4-local-variables)
  :custom
  (lean4-info-plain t)
  :bind (:map lean4-mode-map
              ("C-c C-k" . quail-show-key))
  :config
  (setopt lean4-idle-delay 0.2)
  (setopt lean4-auto-start-eglot nil)
  (add-to-list 'global-auto-revert-ignore-modes 'lean4-mode)
  (font-lock-add-keywords 'lean4-mode '(("`\\<\\([^`]+\\)\\>`" 1 'font-lock-constant-face prepend)))
  :defer t)

(use-package czm-lean4
  :repo-scan
  :ensure (:host github :repo "ultronozm/czm-lean4.el" :depth nil
                 :inherit nil)
  :after lean4-mode
  :hook
  (lean4-mode . czm-lean4-mode-hook)
  :hook (magit-section-mode . czm-lean4-magit-section-mode-hook)
  :bind (:map lean4-mode-map
              ("C-c v" . czm-lean4-show-variables)
              ;; ("C-c C-p C-p" . czm-lean4-toggle-info-pause)
              ("C-c C-m C-m" . czm-lean4-search-mathlib)
              ("C-c C-m C-h" . czm-lean4-search-mathlib-headings)
              ("C-c C-m C-d" . flymake-overlays-mode)
              ("C-c C-m C-t" . flymake-overlays-smart-toggle)
              ("C-c C-m C-g" . czm-lean4-toggle-goal-overlay)
              ("C-c C-m C-l" . czm-lean4-live-goal-mode)
              ("C-c C-," . czm-lean4-insert-section-or-namespace)
              ("C-c C-." . czm-lean4-insert-comment-block)
              ("C-c C-i" . czm-lean4-toggle-info-split-below)
              ("C-c C-y" . czm-lean4-toggle-info-split-right)
              ("M-]" . czm-lean4-cycle-delimiter-forward)
              ("M-[" . czm-lean4-cycle-delimiter-backward))
  :bind (:map lean4-mode-map
              ("s-f" . czm-lean4-preview-fold-block))
  :custom
  (czm-lean4-info-window-height-fraction 0.4)
  (czm-lean4-info-window-width-fraction 0.47)
  :config
  (with-eval-after-load 'flymake
    (setopt flymake-overlays-fontify-text-function #'czm-lean4-maybe-colorize)
    (require 'flymake-overlays)
    (set-face-attribute 'flymake-overlays-face nil :background
                        "#fff59d" :foreground "black")
    (set-face-attribute 'czm-lean4-overlay-face nil :background
                        "#fff59d" :foreground "black"))
  (advice-add 'lean4-info-buffer-redisplay :around #'czm-lean4-info-buffer-redisplay)
  (with-eval-after-load 'copilot
    (when (boundp 'copilot-completion-map)
      (map-keymap
       (lambda (key cmd)
         (define-key lean4-mode-map (vector key) cmd))
       copilot-completion-map))))

(use-package flymake-overlays
  :repo-scan
  :ensure (:host github :repo "ultronozm/flymake-overlays.el" :depth nil)
  :after flymake
  :bind (:map flymake-mode-map
              ;; ("C-c t" . flymake-overlays-smart-toggle)
              )
  ;; :hook (flymake-mode . flymake-overlays-mode)
  )

(use-package lean4-indent
  :ensure (:host github
                 :repo "ultronozm/lean4-indent.el"
                 :depth nil)
  :demand t
  :after lean4-mode
  :config
  (add-hook 'lean4-mode-hook #'lean4-indent-setup-buffer)
  (define-key lean4-mode-map (kbd "C-c <") #'lean4-indent-shift-left)
  (define-key lean4-mode-map (kbd "C-c >") #'lean4-indent-shift-right))

(use-package lean4-imenu
  :ensure (:host github
                 :repo "ultronozm/lean4-imenu.el"
                 :depth nil)
  :demand t
  :after lean4-mode
  :config
  (add-hook 'lean4-mode-hook
            (lambda ()
              (setq-local eglot-stay-out-of (cons 'imenu eglot-stay-out-of))
              (setq-local imenu-create-index-function #'lean4-imenu-create-index))))

(defun czm-add-lean4-eldoc ()
  (when (with-current-buffer eldoc-icebox-parent-buffer
          (or (eq major-mode 'lean4-mode)
              (equal (buffer-name)
                     "*Lean Goal*")))
    (add-hook 'eldoc-documentation-functions #'lean4-info-eldoc-function
              nil t)
    (eldoc-mode)))
(use-package eldoc-icebox
  :repo-scan
  :ensure (:host github :repo "ultronozm/eldoc-icebox.el" :depth nil)
  :bind (("C-c C-h" . eldoc-icebox-store)
         ("C-c C-n" . eldoc-icebox-toggle-display))
  :hook
  (eldoc-icebox-post-display . shrink-window-if-larger-than-buffer)
  (eldoc-icebox-post-display . czm-lean4-fontify-buffer)
  (eldoc-icebox-post-display . czm-add-lean4-eldoc))

;;; forms

(defun my-form (fields function)
  "Show a form with FIELDS and a button that calls FUNCTION.
FIELDS is a list of symbols.  FUNCTION receives the entered values,
in the order of FIELDS."
  (require 'wid-edit)
  (switch-to-buffer (generate-new-buffer "*Form*"))
  (kill-all-local-variables)
  (let ((inhibit-read-only t))
    (erase-buffer))
  (remove-overlays)
  (let ((widgets (mapcar (lambda (field)
                           (widget-create
                            'text :format (format "%s: %%v"
                                                  (capitalize
                                                   (symbol-name field)))))
                         fields)))
    (widget-insert "\n")
    (widget-create 'push-button
                   :notify (lambda (&rest _)
                             (apply function
                                    (mapcar (lambda (w)
                                              (string-trim (widget-value w)))
                                            widgets)))
                   "Submit"))
  (widget-insert "\n")
  (use-local-map widget-keymap)
  (widget-setup)
  (goto-char (point-min))
  (widget-forward 1))

(defmacro my-with-form (fields &rest body)
  "Show a form with FIELDS; on submit, run BODY with them bound.
FIELDS is a list of symbols, each bound to the entered string."
  (declare (indent 1))
  `(my-form ',fields (lambda ,fields ,@body)))

(defmacro my-lex-format (string)
  "Interpolate each ${VAR} in STRING with the string value of VAR."
  (let ((pos 0) parts)
    (while (string-match "\\${\\([^}]+\\)}" string pos)
      (push (substring string pos (match-beginning 0)) parts)
      (push (intern (match-string 1 string)) parts)
      (setq pos (match-end 0)))
    `(concat ,@(nreverse parts) ,(substring string pos))))

(defun my-seminar-announcement ()
  "Draft a seminar announcement email from a form."
  (interactive)
  (my-with-form (speaker title abstract coordinates)
    (compose-mail nil (concat "Seminar " coordinates))
    (save-excursion
      (rfc822-goto-eoh)
      (forward-line)
      (insert (my-lex-format "Dear all,

${speaker} will give a talk at the time and place noted in the subject.  \
Please see below for the title/abstract.  Hope to see you there!

Thanks, best,

Paul

—

${title}

${abstract}
")))))

;;; misc

(let ((file (locate-user-emacs-file "init-personal.el")))
  (when (file-exists-p file)
    (load file)))

;; Claim the `server' socket for this (intentionally launched) Emacs.  Never
;; silently defer: if some other process owns the socket, emacsclient would
;; talk to that invisible instance instead of this one, so warn loudly.
;; Only installed instances (e.g. the promoted /Applications app) take part:
;; `installation-directory' is non-nil when running uninstalled out of a build
;; tree, and such instances are experiments that should leave the socket alone.
(run-with-idle-timer
 5 nil
 (lambda ()
   (require 'server)
   (cond
    (installation-directory)
    ((not (server-running-p))
     (server-start))
    ((not (and (bound-and-true-p server-process)
               (process-live-p server-process)))
     (display-warning
      'server
      (format "Another Emacs owns the %S socket; emacsclient will not reach \
this instance.  Kill it with: emacsclient -s %s --eval '(kill-emacs)' and \
then M-x server-start here."
              server-name server-name)
      :warning)))))

(setopt python-indent-guess-indent-offset nil)

(use-package-full clipdiff
  :repo-scan
  :defer t
  :ensure (:host github :repo "ultronozm/clipdiff.el" :depth nil))

(use-package-full cython-mode
  :ensure t
  :defer t)

(use-package vundo
  :ensure (:host github :repo "ultronozm/vundo"
                 ;; Full clone so fetching upstream doesn't fail the treeless
                 ;; partial-clone object check; list "origin" first so the
                 ;; branch tracks origin/region-undo (our fork), not upstream.
                 :depth nil
                 :remotes ("origin" ("upstream" :repo "casouri/vundo"))
                 :branch "region-undo")
  :defer t
  :init
  (defun my/vundo (arg)
    "With `C-u' prefix argument, call `vundo'.  Otherwise, call `undo'."
    (interactive "P")
    (if (equal arg '(4))
        (vundo)
      (undo arg)))
  :config
  (setopt vundo-use-region-undo t)
  :bind (([remap undo] . my/vundo)))

(use-package command-log-mode
  :defer t
  :config
  (dolist (item '(dynexp-space
                  dynexp-next
                  LaTeX-babel-insert-hyphen
                  LaTeX-insert-left-brace
                  TeX-newline
                  TeX-insert-backslash))
    (add-to-list 'clm/log-command-exceptions* item)))

(with-eval-after-load 'mailcap
  (dolist (item
           '((".docx" .
              "application/vnd.openxmlformats-officedocument.wordprocessingml.document")))
    (add-to-list 'mailcap-mime-extensions item)))

(use-package-full osx-dictionary
  :bind (("C-z w" . osx-dictionary-search-word-at-point))
  :config
  (defun my-osx-dictionary--candidate ()
    "Return the best lookup candidate for `osx-dictionary'."
    (or (and (use-region-p)
             (buffer-substring-no-properties (region-beginning)
                                             (region-end)))
        (thing-at-point 'symbol t)
        (thing-at-point 'word t)
        (osx-dictionary--region-or-word)))

  (defun my-osx-dictionary-search (&optional word)
    "Look up WORD (a string) using `osx-dictionary'.
When used via Embark, WORD comes from the current target."
    (interactive (list (my-osx-dictionary--candidate)))
    (let* ((raw (or word (my-osx-dictionary--candidate)))
           (clean (and raw (string-trim (substring-no-properties raw)))))
      (unless (and clean (> (length clean) 0))
        (user-error "No word at point or region"))
      (osx-dictionary--view-result clean)))
  (with-eval-after-load 'embark
    (dolist (map '(embark-symbol-map embark-identifier-map embark-region-map))
      (when (boundp map)
        (keymap-set (symbol-value map) "C-d" #'my-osx-dictionary-search)))))

(with-eval-after-load 'image-mode
  (keymap-unset image-mode-map "W"))

(use-package ignore-mouse
  :ensure (:host github :repo "dradetsky/ignore-mouse")
  :defer t
  ;; (ignore-mouse-global-mode)
  )

(use-package-full diff-vc-patch
  :ensure (:host github :repo "ultronozm/diff-vc-patch.el"
                 :depth nil)
  :after diff-mode
  :demand
  :hook (diff-mode . diff-vc-patch-mode))

(use-package-full speedread
  :ensure (:host github :repo "ultronozm/speedread.el"
                 :depth nil)
  :defer t
  :config
  (setopt speedread-display-style 'window)
  (setopt iread-chars 20))

(use-package-full code-cells
  :defer t)

(use-package-full python-repl-eldoc
  :ensure (:host github :repo "ultronozm/python-repl-eldoc.el"
                 :depth nil)
  :after python
  :hook (python-base-mode . python-repl-eldoc-mode))

(use-package-full overleaf
  :defer 5
  :ensure (:host github
                 :repo "ultronozm/overleaf.el"
                 :remotes ("origin" ("upstream" :repo "vale981/overleaf.el"))
                 :depth nil)
  :config
  (with-eval-after-load 'overleaf
    (add-hook 'overleaf-mode-hook
              (lambda ()
                (when (bound-and-true-p aggressive-indent-mode)
                  (aggressive-indent-mode -1)))))
  (let ((cookie-file (expand-file-name "~/.overleaf-cookies.gpg")))
    (setopt overleaf-save-cookies (overleaf-save-cookies-to-file cookie-file))
    (setopt overleaf-cookies
            (overleaf-read-cookies-from-firefox
             :firefox-folder (expand-file-name my-firefox-folder)
             :profile "default-release")))
  (with-eval-after-load 'latex
    (keymap-set LaTeX-mode-map "C-c O" overleaf-command-map))
  (with-eval-after-load 'bibtex
    (keymap-set bibtex-mode-map "C-c O" overleaf-command-map)))
