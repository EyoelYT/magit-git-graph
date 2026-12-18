;;; magit-git-graph.el --- Magit buffer with git-graph's layout  -*- lexical-binding:t -*-

;; Author: Eyoel Tesfu <eyoelytesfu@gmail.com>
;; Package-Requires: ((emacs "29.1") (magit "4.0") (transient "0.5"))

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This package needs the git-graph executable: https://github.com/mlange-42/git-graph

;;; Commentary:

;; Provides a `magit-log' like interface, but the constructs come from the
;; git-graph executable, not git.

;;; Code:

(require 'magit)
(require 'ansi-color)

;;; Variables

(defgroup magit-git-graph nil
  "Show git-graph git log layout in a Magit buffer."
  :group 'magit-log)

(defcustom magit-git-graph-executable "git-graph"
  "The git-graph executable"
  :type 'string)

(defcustom magit-git-graph-default-arguments '("-n256" "--style=round")
  "Arguments for `magit-git-graph'."
  :type '(repeat string))

(defvar-keymap magit-git-graph-mode-map
  :doc "Keymap for `magit-git-graph-mode'."
  :parent magit-log-mode-map
  "<remap> <magit-log-refresh>" #'magit-git-graph)

(define-derived-mode magit-git-graph-mode magit-log-mode "Magit Git Graph"
  "Mode for looking at Git log through git-graph executable.

Each commit is a regular magit commit section, so commands that act on
the commit at point work just like they would in `magit-log-mode'.

\\{magit-git-graph-mode-map}"
  :interactive nil
  :group 'magit-git-graph)

;;; Buffer

(defun magit-git-graph--margin-option (fn &rest args)
  "Give `magit-git-graph-mode' buffers the same margin as `magit-log-mode'."
  (if (eq major-mode 'magit-git-graph-mode)
      'magit-log-margin
    (apply fn args)))

(advice-add 'magit--right-margin-option :around #'magit-git-graph--margin-option)

(defun magit-git-graph--arguments (args)
  "Translate ARGS, as stored in `magit-buffer-log-args', into git-graph arguments."
  (mapcan (lambda (arg)
            (cond ((not (stringp arg)) nil)
                  ((string-match "\\`-n\\([0-9]+\\)\\'" arg)
                   (list "--max-count" (match-string 1 arg)))
                  ((string-match-p
                    (concat "\\`--\\(?:\\(?:style\\|model\\)=.+\\|local\\|sparse"
                            "\\|reverse\\|no-color\\|skip-repo-owner-validation\\)\\'")
                    arg)
                   (list arg))))
          args))

(defun magit-git-graph--output (&rest args)
  "Run git-graph with ARGS and return its output."
  (let ((err (make-nearby-temp-file "git-graph-err")))
    (unwind-protect
        (with-temp-buffer
          (let* ((coding-system-for-read 'utf-8)
                 (exit (apply #'process-file magit-git-graph-executable nil (list t err) nil args)))
            (if (not (eq exit 0))
                (user-error "git-graph failed: %s"
                            (with-temp-buffer (insert-file-contents err)
                                              (string-trim (buffer-string)))))
            (buffer-string)))
      (delete-file err))))

(defun magit-git-graph--run (args revs)
  "Run git-graph with ARGS on REVS, run on all branches if REVS is nil.

Return a list of (HASH GRAPH . GRAPH-ONLY-LINES) as one element per commit.

E.g. each list member looks like this:
('COMMIT-HASH' 'MAIN-GRAPH-LINE' 'EXTRA-GRAPH-LINE-1' 'EXTRA-GRAPH-LINE-2' ...)

Element 1 (HASH): These are the 40+ character commit hash string.

Element 2 (MAIN-GRAPH-LINE): These are the graph characters (like * or |
*) that appear on the same line as the commit hash, with terminal ANSI
color codes converted into Emacs text properties (font-lock-face).

Elements 3+ (GRAPH-ONLY-LINES): These are the connector lines (like |/
or |\\) that appear directly below that commit before the next commit
starts. If there are none, the sublist will only have the first 2
elements."
  (with-temp-buffer
    (let ((commits nil))
      (insert (apply #'magit-git-graph--output
                     "--wrap" "none" "--color" "always" "--format" "%H"
                     (append args (and revs (cons "--" revs)))))
      ;; apply ansi colors on terminal output
      (let ((ansi-color-apply-face-function
             (lambda (beg end face)
               (put-text-property beg end 'font-lock-face
                                  (or face 'magit-log-graph)))))
        (ansi-color-apply-on-region (point-min) (point-max)))
      ;; find the commits
      (dolist (line (split-string (buffer-string) "\n" t))
        (cond ((string-match "\\([0-9a-f]\\{40,\\}\\)[[:space:]]*\\'" line)
               (push (list (match-string-no-properties 1 line)
                           (substring line 0 (match-beginning 1)))
                     commits))
              ;; a line with initial space belongs to the commit above
              ((and commits (string-match-p "[^[:space:]]" line))
               (nconc (car commits) (list (string-trim-right line))))))
      (nreverse commits))))

(defun magit-git-graph--commit-info (hashes)
  "Return a table mapping HASHES to (REFS AUTHOR DATE SUBJECT), as git reports.
Use the same placeholders as `magit-log-heading-format'."
  (let ((table (make-hash-table :test #'equal)))
    (while hashes
      (dolist (line (magit-git-lines "log" "--no-walk=unsorted" "--decorate=full"
                                     (concat "--format=%H%x0c%D%x0c%aN%x0c"
                                             (if magit-log-margin-show-committer-date
                                                 "%ct" "%at")
                                             "%x0c%s")
                                     (seq-take hashes 500)))
        (let ((fields (split-string line "\f")))
          ;; the git-hash is the key, the rest are the values, stored in a list
          (puthash (car fields) (cdr fields) table)))
      (setq hashes (nthcdr 500 hashes)))
    table))

(defun magit-git-graph--insert-commit (rev graph more info margin)
  "Insert a commit section for REV.
GRAPH is its graph prefix, MORE are the graph-only lines below it, INFO
is (REFS AUTHOR DATE SUBJECT), and MARGIN says if Magit's margin is on."
  (pcase-let* ((`(,refs ,author ,date ,subject) info)
               (refs (and refs (not (string-empty-p refs))
                          (magit-format-ref-labels refs))))
    ;; insert the graph, summary, author, etc.
    (magit-insert-section (commit rev)
      (insert (propertize rev 'font-lock-face 'magit-hash) ?\s graph)
      (when (and refs (not magit-log-show-refname-after-summary))
        (insert refs ?\s))
      (insert (magit-log--wash-summary (or subject "")))
      (when (and refs magit-log-show-refname-after-summary)
        (insert ?\s refs))
      (insert ?\n)
      ;; Margin calls in the same order as `magit-log-wash-rev'
      (when margin
        (magit-log-format-margin rev author date))
      (dolist (line more)
        (insert (make-string (1+ (length rev)) ?\s) line ?\n)
        (when margin
          (magit-make-margin-overlay))))))

(defun magit-git-graph-refresh-buffer ()
  (let* ((args (magit-git-graph--arguments magit-buffer-log-args))
         (revs magit-buffer-log-revisions)
         (commits (magit-git-graph--run args revs))
         (info (magit-git-graph--commit-info (mapcar #'car commits)))
         (abbrev (magit-abbrev-length))
         (margin (and (fboundp 'magit--right-margin-active)
                      (magit--right-margin-active))))
    (magit-set-header-line-format
     (string-join (append (list "git-graph") args revs) " "))
    (magit-insert-section (graphbuf)
      (pcase-dolist (`(,hash ,graph . ,more) commits)
        (magit-git-graph--insert-commit (substring hash 0 abbrev) graph more
                                        (gethash hash info) margin))
      (when (eq (length commits) (magit-log-get-commit-limit))
        (magit-insert-section (longer)
          (insert-text-button
           (substitute-command-keys
            (concat "Type \\<magit-git-graph-mode-map>"
                    "\\[magit-log-double-commit-limit] to show more history"))
           'action (lambda (_) (magit-log-double-commit-limit))
           'follow-link t
           'mouse-face 'magit-section-highlight))))))

;;; Menu

(defun magit-git-graph--saved-arguments ()
  (if-let* ((saved (assq 'magit-git-graph transient-values)))
      (cdr saved)
    magit-git-graph-default-arguments))

(defun magit-git-graph--init-value (obj)
  "Use the graph buffer's arguments, else use the set, saved, or default ones."
  (let ((value (cond ((derived-mode-p 'magit-git-graph-mode)
                      magit-buffer-log-args)
                     ((and (slot-boundp obj 'value) (oref obj value)))
                     ((magit-git-graph--saved-arguments)))))
    (oset obj value value)
    value))

(defun magit-git-graph--current-args ()
  "Return the menu's arguments, else return the graph buffer's arguments,
else return the saved arguments."
  (cond ((eq transient-current-command 'magit-git-graph)
         (transient-args 'magit-git-graph))
        ((derived-mode-p 'magit-git-graph-mode)
         magit-buffer-log-args)
        ((magit-git-graph--saved-arguments))))

(defun magit-git-graph--setup (revs args)
  (with-current-buffer
      (magit-setup-buffer #'magit-git-graph-mode nil
        (magit-buffer-log-revisions revs)
        (magit-buffer-log-args args))
    (when (magit-log-goto-same-commit)
      (magit-section-update-highlight))))

(defun magit-git-graph-show (args)
  "Refresh or show the git-graph logs buffer with ARGS.
If ARGS is nil,show all branches."
  (interactive (list (magit-git-graph--current-args)))
  (magit-git-graph--setup (and (derived-mode-p 'magit-git-graph-mode)
                               magit-buffer-log-revisions)
                          args))

;;;###autoload
(defun magit-git-graph-current (args)
  "Show the git-graph log of the current branch."
  (interactive (list (magit-git-graph--current-args)))
  (magit-git-graph--setup (list (or (magit-get-current-branch) "HEAD")) args))

;;;###autoload
(defun magit-git-graph-all (args)
  "Show the git-graph log of all branches."
  (interactive (list (magit-git-graph--current-args)))
  (magit-git-graph--setup nil args))

;;;###autoload
(defun magit-git-graph-related (args)
  "Show the git-graph log current branch, its upstream, and its push branch.
git-graph currently only shows the part between their merge-base and
their tips."
  (interactive (list (magit-git-graph--current-args)))
  (let ((branch (magit-get-current-branch)))
    (magit-git-graph--setup
     (seq-uniq (delq nil (list (or branch "HEAD")
                               (and branch (magit-get-upstream-branch branch))
                               (and branch (magit-get-push-branch branch t)))))
     args)))

;;;###autoload
(defun magit-git-graph-other (revs args)
  "Show REVS read from the minibuffer.
git-graph only shows the part between their merge-base and their tips."
  (interactive (list (magit-log-read-revs) (magit-git-graph--current-args)))
  (magit-git-graph--setup revs args))

;;;###autoload (autoload 'magit-git-graph "magit-git-graph" nil t)
(transient-define-prefix magit-git-graph ()
  "Show the git-graph log."
  :init-value #'magit-git-graph--init-value
  ["Arguments"
   (magit-log:-n)
   ("-S" "Sparse layout"       "--sparse")]
  [["Log"
    ("l" "current"      magit-git-graph-current)
    ("b" "all branches" magit-git-graph-all)
    ("u" "related"      magit-git-graph-related)
    ("o" "other"        magit-git-graph-other)]])

;;;###autoload
(defun magit-git-graph-project ()
  "Prompt to select a project, then run `magit-git-graph-all` with that
project as the root."
  (interactive)
  (if-let* ((projects (project-known-project-roots)))
      (let* ((project (completing-read "Switch to project: " projects nil t))
             (default-directory project))
        (magit-git-graph-all (magit-git-graph--saved-arguments)))
    (user-error "There are no known projects")))

;; Open the menu from Magit's log menu with "l g".
;;;###autoload
(with-eval-after-load 'magit-log
  (transient-append-suffix 'magit-log "s"
    '("g" "git-graph" magit-git-graph)))

(provide 'magit-git-graph)
;;; magit-git-graph.el ends here
