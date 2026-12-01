;;; bebop-session.el --- Session lifecycle for Bebop agent orchestration -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'bebop-core)
(require 'bebop-dashboard)

(defgroup bebop nil
  "Session-based AI agent orchestration built on Chant."
  :group 'tools)

(defcustom bebop-charts-dir "~/Code/Org/charts"
  "Directory for Bebop session chart files."
  :type 'string
  :group 'bebop)

(defcustom bebop-venues-dir "~/Code/Repos/Venues"
  "Directory for git worktrees (venues) created by Bebop sessions."
  :type 'string
  :group 'bebop)

(defcustom bebop-repos-dir "~/Code/Repos"
  "Base directory for git repositories available for venue creation."
  :type 'string
  :group 'bebop)

(defcustom bebop-org-dir (expand-file-name "~/Code/org/")
  "Root directory searched recursively for .org files when picking a chart
via the \"org\" option."
  :type 'directory
  :group 'bebop)

(defcustom bebop-docker-script "~/Code/repos/my-claude/start.sh"
  "Path to the Docker Claude launcher script (my-claude/start.sh).
When `bebop-use-docker' is non-nil, new sessions run this instead of `claude'."
  :type 'string
  :group 'bebop)

(defvar bebop-use-docker nil
  "When non-nil, new sessions and resumes launch Claude inside the Docker sandbox.
Toggle with `bebop-toggle-docker' (bound to ! in the dashboard).")

(defun bebop-toggle-docker ()
  "Toggle Docker sandbox mode for new Bebop sessions.
When active, `bebop-new-session' and `bebop-resume' launch Claude inside
the container defined by `bebop-docker-script' instead of running it directly.
The git airgap (deny git push) is enforced by the container's settings."
  (interactive)
  (setq bebop-use-docker (not bebop-use-docker))
  (bebop--render)
  (message "Bebop: Docker sandbox %s" (if bebop-use-docker "ON" "OFF")))

(defvar bebop--sessions nil
  "Alist of (NAME . SINFO) for all known Bebop sessions.
SINFO is a plist with keys:
  :chart      — path to the session's chart .org file (string or nil)
  :venue      — path to the git worktree (string or nil)
  :created-at — timestamp string
  :last-active — timestamp string")

(defun bebop--on-deck-names ()
  "Return list of session names derivable from charts and venues on disk,
minus any currently running session names."
  (let* ((charts-dir (expand-file-name bebop-charts-dir))
         (venues-dir (expand-file-name bebop-venues-dir))
         (chart-names
          (when (file-directory-p charts-dir)
            (mapcar (lambda (f) (file-name-sans-extension f))
                    (directory-files charts-dir nil "\\.org$" t))))
         (venue-names
          (when (file-directory-p venues-dir)
            (seq-filter
             (lambda (f) (not (string-prefix-p "." f)))
             (seq-filter
              (lambda (f) (file-directory-p (expand-file-name f venues-dir)))
              (directory-files venues-dir nil nil t)))))
         (all-names (seq-uniq (append chart-names venue-names)))
         (running   (mapcar #'car bebop--live-sessions)))
    (seq-remove (lambda (n) (member n running)) all-names)))

(defun bebop--on-deck-icons (name)
  "Return icon string for NAME based on which artifacts exist on disk."
  (let ((has-chart (file-exists-p
                    (expand-file-name (concat name ".org")
                                      (expand-file-name bebop-charts-dir))))
        (has-venue (file-directory-p
                    (expand-file-name name
                                      (expand-file-name bebop-venues-dir)))))
    (concat (if has-chart "⊞" " ")
            (if has-venue " ⎇" ""))))

(defun bebop--on-deck-ticket-slug (name)
  "Return the ticket slug at the end of NAME (e.g. ROOST-1234), or nil."
  (when (string-match "\\([A-Z]+-[0-9]+\\)$" name)
    (match-string 1 name)))

(defun bebop--on-deck-prefix (name)
  "Return the component prefix of NAME: everything before the first --.
Returns an empty string for bare names like ROOST-1234."
  (let ((i (string-match "--" name)))
    (if i (substring name 0 i) "")))

(setq bebop-dashboard-footer-lines
      '("n: new  C/D: chart  V/W: venue  RET: select"
        "k: kill  E: exile  r: resume  g: refresh"))

(defun bebop-resume-at-point (&optional fresh)
  "Resume the on-deck session at point, or call `bebop-resume' interactively.
When point is on an on-deck line (has `bebop-on-deck-name' text property),
call `bebop-resume' with that name pre-filled.  Otherwise call `bebop-resume'
with no argument.  With a prefix argument FRESH, start a new conversation
instead of continuing the last one."
  (interactive "P")
  (bebop-resume (get-text-property (point) 'bebop-on-deck-name) fresh))

(defun bebop--dashboard-entry-at-point-p ()
  "Return non-nil if point is on a navigable dashboard entry line."
  (or (get-text-property (point) 'bebop-session-name)
      (get-text-property (point) 'bebop-on-deck-name)))

(defun bebop--dashboard-next-entry ()
  "Move point to the next active or on-deck session line."
  (interactive)
  (let ((start (point)))
    (when (bebop--dashboard-entry-at-point-p)
      (forward-line 1))
    (while (and (< (point) (point-max))
                (not (bebop--dashboard-entry-at-point-p)))
      (forward-line 1))
    (unless (bebop--dashboard-entry-at-point-p)
      (goto-char start))))

(defun bebop--dashboard-prev-entry ()
  "Move point to the previous active or on-deck session line."
  (interactive)
  (let ((start (point)))
    (forward-line -1)
    (while (and (> (point) (point-min))
                (not (bebop--dashboard-entry-at-point-p)))
      (forward-line -1))
    (unless (bebop--dashboard-entry-at-point-p)
      (goto-char start))))

(defun bebop-kill-session-at-point ()
  "Kill the Bebop session at point.  Requires typing the name to confirm."
  (interactive)
  (let ((name (or (get-text-property (point) 'bebop-session-name)
                  (bebop--session-at-point))))
    (if (null name)
        (message "No session at point")
      (let ((typed (read-string (format "Type \"%s\" (or \"see ya\") to confirm kill: " name))))
        (if (or (string= typed name) (string= typed "see ya"))
            (bebop-kill-session name)
          (message "Cancelled (name mismatch)."))))))

;; Override nav keys to include on-deck lines; k = kill, r = resume, a = archive-chart
(define-key bebop-dashboard-mode-map (kbd "<down>") #'bebop--dashboard-next-entry)
(define-key bebop-dashboard-mode-map (kbd "<up>")   #'bebop--dashboard-prev-entry)
(define-key bebop-dashboard-mode-map (kbd "j")      #'bebop--dashboard-next-entry)
(define-key bebop-dashboard-mode-map (kbd "p")      #'bebop--dashboard-prev-entry)
(define-key bebop-dashboard-mode-map (kbd "k") #'bebop-kill-session-at-point)
(define-key bebop-dashboard-mode-map (kbd "r") #'bebop-resume-at-point)
(define-key bebop-dashboard-mode-map (kbd "E") #'bebop-exile-session-at-point)
;; Exile moved from e to E, behind a typed name (2026-11-25): one stray
;; key and a "yes" discarded onboarding--srg. Unbind e for live Emacsen.
(define-key bebop-dashboard-mode-map (kbd "e") nil)

(defun bebop--session-info (name)
  "Return the session plist for NAME, or nil if not found."
  (cdr (assoc name bebop--sessions)))

(defun bebop--now-string ()
  "Return current timestamp string in ISO-like format."
  (format-time-string "%Y-%m-%dT%H:%M:%S%z"))

(defun bebop--upsert-session (name props)
  "Create or update session NAME with PROPS plist."
  (let ((entry (assoc name bebop--sessions))
        (now (bebop--now-string)))
    (if entry
        (let ((info (cdr entry)))
          (while props
            (plist-put info (car props) (cadr props))
            (setq props (cddr props)))
          (unless (plist-get info :created-at)
            (plist-put info :created-at now))
          (unless (plist-get info :last-active)
            (plist-put info :last-active now)))
      (let ((base (list :chart nil
                        :venue nil
                        :created-at now
                        :last-active now)))
        (while props
          (plist-put base (car props) (cadr props))
          (setq props (cddr props)))
        (push (cons name base) bebop--sessions)))))

(defun bebop--mark-active-session (name)
  "Update last-active timestamp for session NAME."
  (when name
    (let ((entry (assoc name bebop--sessions)))
      (when entry
        (plist-put (cdr entry) :last-active (bebop--now-string))))))

(defun bebop-reconcile-sessions ()
  "Reconcile `bebop--sessions' against dashboard-discovered tmux pairs."
  (let ((now (bebop--now-string)))
    ;; 1. Mark all known sessions as lost (assume no live pair).
    (dolist (entry bebop--sessions)
      (let ((info (cdr entry)))
        (unless (plist-get info :created-at)
          (plist-put info :created-at now))
        (unless (plist-get info :last-active)
          (plist-put info :last-active now))))
    ;; 2. Ensure every live dashboard pair exists in the registry.
    ;; Resolve chart/venue from disk — both for new entries and existing ones
    ;; where the values are still nil (e.g. sessions discovered before this fix).
    (dolist (pair bebop--live-sessions)
      (let* ((name  (car pair))
             (entry (assoc name bebop--sessions))
             (info  (cdr entry))
             (chart-path (expand-file-name (concat name ".org")
                                           (expand-file-name bebop-charts-dir)))
             (venue-path (expand-file-name name
                                           (expand-file-name bebop-venues-dir)))
             (chart (and (file-exists-p chart-path) chart-path))
             (venue (and (file-directory-p venue-path) venue-path)))
        (if entry
            (progn
              (when (and chart (null (plist-get info :chart)))
                (plist-put info :chart chart))
              (when (and venue (null (plist-get info :venue)))
                (plist-put info :venue venue)))
          (push (cons name (list :chart chart
                                 :venue venue
                                 :created-at now
                                 :last-active now))
                bebop--sessions))))
    ;; 3. Remove entries with no live pair.
    (setq bebop--sessions
          (seq-filter
           (lambda (entry)
             (assoc (car entry) bebop--live-sessions))
           bebop--sessions))
    (setq bebop--sessions
          (sort bebop--sessions (lambda (a b) (string< (car a) (car b)))))))

(advice-add 'bebop--discover-existing-sessions :after
            (lambda (&rest _) (bebop-reconcile-sessions)))

(advice-add 'bebop--apply-active-session :after
            (lambda (&rest _) (bebop--mark-active-session bebop--active-session)))

(defun bebop--session-chart (name)
  "Return the chart file path for session NAME, or nil."
  (let ((info (bebop--session-info name)))
    (and info (plist-get info :chart))))

(defun bebop--pane-composing-p (pane)
  "Non-nil when the input box of tmux PANE holds text someone typed."
  (eq 0 (call-process (expand-file-name "bin/bebop-composing" user-emacs-directory)
                      nil nil nil pane)))

(defcustom bebop-jam-typing-timeout 600
  "Seconds a jam waits for you to finish typing before it is dropped."
  :type 'integer
  :group 'bebop)

;; Defined with the handoff ledger (bebop-set.el); bound here.
(defvar bebop-handoff--delivering)

(defun bebop--jam-when-free (name text)
  "Queue TEXT for session NAME until its input box is empty, then jam it."
  (let* ((id (bebop-handoff-record name text "queued"
                                   (bound-and-true-p bebop-handoff--delivering)))
         (deadline (+ (float-time) bebop-jam-typing-timeout))
         (timer nil))
    (setq timer
          (run-at-time
           2 2
           (lambda ()
             (let ((pane (bebop--tmux-pane-id-for (bebop--tmux-window-name name))))
               (cond
                ((null pane)
                 (cancel-timer timer)
                 (bebop-handoff-record name text "dropped" id))
                ((not (bebop--pane-composing-p pane))
                 (cancel-timer timer)
                 (condition-case err
                     (let ((bebop-handoff--delivering id))
                       (bebop-jam name text))
                   (error (bebop-handoff-record name text "dropped" id)
                          (bebop-hud--notify "%s: request not sent: %s"
                                             name (error-message-string err)))))
                ((> (float-time) deadline)
                 (cancel-timer timer)
                 (bebop-handoff-record name text "dropped" id)
                 (bebop-hud--notify "%s: you were typing; request dropped" name)))))))
    id))

(defun bebop-jam (name text)
  "Send TEXT to session NAME's agent as a prompt.
Citizen verb: callable over the emacs server by skills, sibling
agents, and remote machines (e.g. the cross-machine handoff relay).
Uses the same load-buffer → paste-buffer → C-m pattern as
`bebop-send-buffer' so multi-line TEXT arrives as a single prompt.
When someone is typing in NAME's input box, queue TEXT instead and
deliver it once the box is empty (`bebop--jam-when-free').
Signals if NAME has no live tmux window."
  (let* ((window (bebop--tmux-window-name name))
         (pane (bebop--tmux-pane-id-for window)))
    (unless pane
      (user-error "bebop-jam: no live session named %s" name))
    (if (bebop--pane-composing-p pane)
        (progn (bebop--jam-when-free name text)
               (format "queued: %s (someone is typing there)" name))
      (with-temp-buffer
        (insert text)
        (bebop--tmux-paste pane))
      (call-process "tmux" nil nil nil "send-keys" "-t" pane "C-m")
      (run-hook-with-args 'bebop-session-activity-functions name 'send)
      (run-hook-with-args 'bebop-session-handoff-functions name text)
      (format "jammed: %s" name))))

(defun bebop--session-venue (name)
  "Return the venue (worktree) path for session NAME, or nil."
  (let ((info (bebop--session-info name)))
    (and info (plist-get info :venue))))

(defun bebop--session-names ()
  "Return list of known session names."
  (mapcar #'car bebop--sessions))

(defun bebop--nickname-of (name)
  "Return session NAME's nickname from its chart, or nil."
  (bebop--session-nickname
   name (or (bebop--session-chart name)
            (let ((p (expand-file-name (concat name ".org")
                                       (expand-file-name bebop-charts-dir))))
              (and (file-exists-p p) p)))))

(defun bebop--session-label (name)
  "NAME, followed by its nickname in parens when it has one."
  (if-let ((nick (bebop--nickname-of name)))
      (format "%s (%s)" name nick)
    name))

(defun bebop--read-session (prompt names &optional default)
  "Read one of session NAMES with PROMPT; nicknames show and match.
DEFAULT is a bare name. Returns a bare name."
  (let* ((table (mapcar (lambda (n) (cons (bebop--session-label n) n)) names))
         (choice (completing-read prompt table nil t nil nil
                                  (car (rassoc default table)))))
    (or (cdr (assoc choice table)) choice)))

(defun bebop--assert-name-available (name)
  "Signal a user-error if NAME is empty or already used by a running session."
  (when (string-empty-p (string-trim name))
    (user-error "Session name cannot be empty"))
  (when (assoc name bebop--live-sessions)
    (user-error "Session \"%s\" is already running" name)))

(defun bebop--ensure-dir (dir)
  "Expand DIR and create it (with parents) if it does not exist. Return the expanded path."
  (let ((expanded (expand-file-name dir)))
    (unless (file-directory-p expanded)
      (make-directory expanded t))
    expanded))

(defun bebop--list-repos ()
  "Return a list of repository directory names under `bebop-repos-dir'."
  (let ((dir (expand-file-name bebop-repos-dir)))
    (when (file-directory-p dir)
      (seq-filter (lambda (f)
                    (and (file-directory-p (expand-file-name f dir))
                         (not (string-prefix-p "." f))
                         (not (equal f "Venues"))))
                  (directory-files dir nil nil t)))))

(defun bebop--list-venues ()
  "Return a list of worktree directory names under `bebop-venues-dir'."
  (let ((dir (expand-file-name bebop-venues-dir)))
    (when (file-directory-p dir)
      (seq-filter (lambda (f)
                    (and (file-directory-p (expand-file-name f dir))
                         (not (string-prefix-p "." f))))
                  (directory-files dir nil nil t)))))

(defun bebop--list-branches (repo-path)
  "Return a list of branch names for the git repo at REPO-PATH."
  (let ((output (with-temp-buffer
                  (when (eq 0 (call-process "git" nil t nil
                                            "-C" repo-path
                                            "branch" "-a" "--format=%(refname:short)"))
                    (string-trim (buffer-string))))))
    (when output
      (seq-filter (lambda (b) (not (string-empty-p b)))
                  (split-string output "\n" t)))))

(defun bebop--sanitize-name (s)
  "Replace characters invalid in tmux window names or directory names with hyphens."
  (replace-regexp-in-string "[/: ]" "-" s))

(defun bebop--list-charts ()
  "Return a list of chart .org file names under `bebop-charts-dir'."
  (let ((dir (expand-file-name bebop-charts-dir)))
    (when (file-directory-p dir)
      (directory-files dir nil "\\.org\\'" t))))

(defun bebop--prompt-new-venue ()
  "Interactively pick a repo and branch, create a git worktree, and return its path."
  (let* ((repos (bebop--list-repos)))
    (unless repos
      (user-error "No repositories found in %s" bebop-repos-dir))
    (let* ((repo (completing-read "Repository: " repos nil t))
           (repo-path (expand-file-name repo (expand-file-name bebop-repos-dir)))
           (branches (bebop--list-branches repo-path))
           (branch (completing-read "Branch (type a new name to create): " branches)))
      (bebop--add-venue repo branch))))

(defun bebop--add-venue (repo branch)
  "Create the venue for BRANCH of REPO and return its path. Asks nothing.
An existing branch is checked out; a new name is branched from HEAD.
`bebop--prompt-new-venue' asks for REPO and BRANCH; the remote
`bebop-start-session' verb receives them."
  (unless (member repo (bebop--list-repos))
    (user-error "No repository named %s in %s" repo bebop-repos-dir))
  (let* ((repo-path (expand-file-name repo (expand-file-name bebop-repos-dir)))
         (branches (bebop--list-branches repo-path)))
    (let* ((_ (when (string-empty-p (string-trim branch))
                (user-error "Branch name cannot be empty")))
           (sanitized (bebop--sanitize-name branch))
           (worktree-name (format "%s--%s" repo sanitized))
           (venues-dir (bebop--ensure-dir bebop-venues-dir))
           (worktree-path (expand-file-name worktree-name venues-dir)))
      (when (file-directory-p worktree-path)
        (user-error "Worktree already exists: %s" worktree-path))
      (if (member branch branches)
          ;; Existing branch: add worktree without -b
          (unless (eq 0 (call-process "git" nil nil nil
                                      "-C" repo-path
                                      "worktree" "add"
                                      worktree-path branch))
            (user-error "git worktree add failed for existing branch: %s" branch))
        ;; New branch: create from HEAD with -b
        (unless (eq 0 (call-process "git" nil nil nil
                                    "-C" repo-path
                                    "worktree" "add" "-b" branch
                                    worktree-path "HEAD"))
          (user-error "git worktree add -b failed for new branch: %s" branch)))
      (message "Created worktree: %s" worktree-path)
      worktree-path)))

(defun bebop--prompt-existing-venue ()
  "Prompt for an existing venue worktree. Return its full path."
  (let ((venues (bebop--list-venues)))
    (unless venues
      (user-error "No venues found in %s" bebop-venues-dir))
    (let ((choice (completing-read "Existing venue: " venues nil t)))
      (expand-file-name choice (expand-file-name bebop-venues-dir)))))

(defun bebop--prompt-repo-dir ()
  "Prompt user to pick a plain repo directory from `bebop-repos-dir'.
Returns the absolute path of the chosen directory.
Unlike `bebop--prompt-new-venue', no worktree is created."
  (let* ((repos-dir (expand-file-name bebop-repos-dir))
         (entries
          (seq-filter
           (lambda (f)
             (and (file-directory-p (expand-file-name f repos-dir))
                  (not (equal f "Venues"))
                  (not (string-prefix-p "." f))))
           (directory-files repos-dir nil nil t)))
         (_ (unless entries
              (user-error "No repo directories found in %s" repos-dir)))
         (choice (completing-read "Repo: " entries nil t)))
    (expand-file-name choice repos-dir)))

(defun bebop--find-repo-for-venue (venue-path)
  "Guess the repository path for VENUE-PATH using the REPO--BRANCH naming convention."
  (let* ((venue-name (file-name-nondirectory (directory-file-name venue-path)))
         (parts (split-string venue-name "--" nil))
         (repo-name (car parts))
         (repo-path (expand-file-name repo-name (expand-file-name bebop-repos-dir))))
    (when (file-directory-p repo-path)
      repo-path)))

(defun bebop--create-new-chart (name)
  "Create a blank chart file for session NAME. Return the file path."
  (let* ((charts-dir (bebop--ensure-dir bebop-charts-dir))
         (path (expand-file-name (format "%s.org" name) charts-dir)))
    (unless (file-exists-p path)
      (with-temp-file path
        (insert (format "#+TITLE: %s\n" name))))
    path))

(defvar bebop--chart-title-cache (make-hash-table :test #'equal)
  "CHART path → (MTIME . TITLE), so per-render title reads cost one stat.")

(defun bebop--chart-title (chart)
  "Return CHART's #+TITLE value, or nil. Cached on the file's mtime."
  (when (and chart (file-readable-p chart))
    (let ((mtime (file-attribute-modification-time (file-attributes chart)))
          (hit (gethash chart bebop--chart-title-cache)))
      (if (and hit (equal (car hit) mtime))
          (cdr hit)
        (let ((title (with-temp-buffer
                       ;; Keywords sit at the top; never read a whole chart
                       (insert-file-contents chart nil 0 4096)
                       (goto-char (point-min))
                       (let ((case-fold-search t))
                         (when (re-search-forward
                                "^#\\+TITLE:[ \t]*\\(.*?\\)[ \t]*$" nil t)
                           (match-string 1))))))
          (puthash chart (cons mtime title) bebop--chart-title-cache)
          title)))))

(defun bebop--session-nickname (name chart)
  "Return session NAME's nickname: CHART's title when it differs from NAME."
  (let ((title (bebop--chart-title chart)))
    (and title (not (string-empty-p title)) (not (equal title name)) title)))

(defun bebop--replace-chart-title (title)
  "Set the current buffer's #+TITLE to TITLE, adding the line if absent."
  (goto-char (point-min))
  (let ((case-fold-search t))
    (if (re-search-forward "^#\\+TITLE:.*$" nil t)
        (replace-match (format "#+TITLE: %s" title) t t)
      (insert (format "#+TITLE: %s\n" title)))))

(defun bebop--write-chart-title (chart title)
  "Write TITLE as CHART's #+TITLE.
A buffer visiting CHART is reverted and saved, not bypassed — agents
write charts on disk, and a stale buffer saved later would undo the
title. Unsaved edits in that buffer stop the write instead."
  (let ((buf (find-buffer-visiting chart)))
    (if buf
        (with-current-buffer buf
          (when (buffer-modified-p)
            (user-error "%s has unsaved edits; save it first"
                        (file-name-nondirectory chart)))
          (revert-buffer t t t)
          (save-excursion (bebop--replace-chart-title title))
          (save-buffer))
      (with-temp-file chart
        (insert-file-contents chart)
        (bebop--replace-chart-title title)))))

(defun bebop--prompt-existing-chart ()
  "Prompt for an existing chart file. Return its full path."
  (let* ((charts-dir (bebop--ensure-dir bebop-charts-dir))
         (files (bebop--list-charts)))
    (unless files
      (user-error "No chart files found in %s" bebop-charts-dir))
    (let ((choice (completing-read "Chart: " files nil t)))
      (expand-file-name choice charts-dir))))

(defun bebop--prompt-any-org ()
  "Prompt user to pick any .org file under `bebop-org-dir'.
Shows paths relative to bebop-org-dir for readability.
Returns the absolute path."
  (let* ((root  (expand-file-name bebop-org-dir))
         (files (directory-files-recursively root "\\.org$"))
         ;; Exclude archive subdir
         (files (seq-remove (lambda (f) (string-match-p "/archive/" f)) files))
         (display (mapcar (lambda (f) (file-relative-name f root)) files))
         (_ (unless display
              (user-error "No .org files found under %s" bebop-org-dir)))
         (choice (completing-read "Org doc: " display nil t)))
    (expand-file-name choice root)))

;; Only called from org-mode buffers, where org is already loaded —
;; no hard (require 'org) needed.
(declare-function org-at-heading-p "org")
(declare-function org-back-to-heading "org")
(declare-function org-end-of-subtree "org")

(defun bebop--subtree-text ()
  "Return the full org subtree at point as a string.
Signals a user error if point is not within a heading.
(Rehomed from the retired bebop-cue module — still used by the
\"from heading\" chart option in `bebop-new-session'.)"
  (save-excursion
    (condition-case _
        (progn
          (unless (org-at-heading-p)
            (org-back-to-heading t))
          (let* ((beg (point))
                 (end (progn (org-end-of-subtree t t) (point))))
            (buffer-substring-no-properties beg end)))
      (error (user-error "Point is not within an org heading")))))

(defun bebop--cue-to-chart (subtree chart-path)
  "Append SUBTREE text to the end of the chart at CHART-PATH."
  (with-current-buffer (find-file-noselect chart-path)
    (save-excursion
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert "\n")
      (insert subtree)
      (unless (string-suffix-p "\n" subtree)
        (insert "\n")))
    (save-buffer))
  (message "Cued to %s" (file-name-nondirectory chart-path)))

(defun bebop--archive-chart (name chart-path)
  "Move the chart for session NAME from CHART-PATH to the archive directory."
  (let* ((archive-dir (bebop--ensure-dir
                        (expand-file-name "archive"
                                          (expand-file-name bebop-charts-dir))))
         (date-str (format-time-string "%m%d"))
         (archive-name (format "%s-%s.org" name date-str))
         (archive-path (expand-file-name archive-name archive-dir)))
    (rename-file chart-path archive-path t)
    (let ((buf (find-buffer-visiting chart-path)))
      (when buf (kill-buffer buf)))
    (message "Archived chart to %s" archive-path)))

(defun bebop-archive-chart (name)
  "Manually archive the chart for session NAME to the archive subdirectory.
The session is not killed; only the chart file is moved."
  (let ((chart-path (bebop--session-chart name)))
    (unless (and chart-path (file-exists-p chart-path))
      (user-error "No chart file found for session: %s" name))
    (bebop--archive-chart name chart-path)
    (when-let ((buf (find-buffer-visiting chart-path)))
      (kill-buffer buf))
    (bebop--upsert-session name (list :chart nil))
    (message "Archived chart for session: %s" name)))

(defun bebop--prune-worktrees-everywhere ()
  "Run `git worktree prune' in every repo under `bebop-repos-dir'.
Return the number of repos pruned. The blunt instrument for a venue
whose directory name did not follow REPO--BRANCH and so named no repo
to prune precisely. Prune only ever forgets registrations whose
directories are already gone, so a wrong guess costs nothing while a
missing prune costs a branch that cannot be checked out anywhere else."
  (let ((root (expand-file-name bebop-repos-dir))
        (pruned 0))
    (when (file-directory-p root)
      (dolist (entry (directory-files root t "\\`[^.]"))
        (when (and (file-directory-p entry)
                   (file-exists-p (expand-file-name ".git" entry)))
          (call-process "git" nil nil nil "-C" entry "worktree" "prune")
          (setq pruned (1+ pruned)))))
    pruned))

(defun bebop--remove-venue (venue-path)
  "Remove the git worktree at VENUE-PATH.
`git worktree remove --force' first: it takes the directory *and* the
parent repo's registration, which is the only outcome that also frees
the branch. When it fails the directory still goes, via
`delete-directory' — but a worktree whose directory vanished stays in
its parent's list, and its branch stays locked, until someone prunes.
So the fallback prunes, which is the step it used to skip.

`bebop--find-repo-for-venue' guesses the repo from the REPO--BRANCH
name and comes back empty for venues not named that way. Those have no
repo to prune precisely, so every repo under `bebop-repos-dir' gets
one; the count is reported, because a venue whose registration nobody
can locate is worth seeing in the echo area."
  (let ((repo-path (bebop--find-repo-for-venue venue-path)))
    (if (and repo-path
             (eq 0 (call-process "git" nil nil nil
                                 "-C" repo-path
                                 "worktree" "remove" "--force" venue-path)))
        (message "Removed worktree: %s" venue-path)
      (delete-directory venue-path t)
      (if repo-path
          (progn
            (call-process "git" nil nil nil
                          "-C" repo-path "worktree" "prune")
            (message "Removed venue directory: %s (pruned %s)"
                     venue-path (file-name-nondirectory repo-path)))
        (message "Removed venue directory: %s (no repo matched its name; pruned %d repo(s))"
                 venue-path (bebop--prune-worktrees-everywhere))))))

(defun bebop--session-artifacts (name)
  "Return a plist (:chart PATH :venue PATH) of NAME's artifacts on disk.
Registry first, then the name-derived paths: an on-deck session has
artifacts and no registry entry, and a path in the registry may already
be gone. Nil for either facet means nothing to reap."
  (let ((sinfo (bebop--session-info name)))
    (list :chart
          (or (let ((c (and sinfo (plist-get sinfo :chart))))
                (and c (file-exists-p c) c))
              (let ((p (expand-file-name (concat name ".org")
                                         (expand-file-name bebop-charts-dir))))
                (and (file-exists-p p) p)))
          :venue
          (or (let ((v (and sinfo (plist-get sinfo :venue))))
                (and v (file-directory-p v) v))
              (let ((p (expand-file-name name
                                         (expand-file-name bebop-venues-dir))))
                (and (file-directory-p p) p))))))

;; Set and backline facets, reached softly — see Module dependencies.
(declare-function bebop-set--session-set "bebop-set")
(declare-function bebop-set--sticky-p "bebop-set")
(declare-function bebop-set--forget-session "bebop-set")
(declare-function bebop-set--prune-if-empty "bebop-set")
(declare-function bebop-external-clear "bebop-set")
(declare-function bebop--backline-live-p "bebop-backline")
(declare-function bebop-backline-kill "bebop-backline")
(declare-function bebop-backline-venue-services "bebop-backline")
(declare-function bebop-backline-release "bebop-backline")

(defun bebop--teardown-desc (name)
  "Describe what tearing NAME down will discard, for a confirmation prompt.
Every facet, not the three that happen to be visible on the dashboard
row. The prompt is the only place the backline shell, the cached MR and
pipeline status, the ack and activity history, and the set are ever
named before they go — and a prompt that under-reports its blast radius
is a prompt that gets answered yes."
  (let* ((artifacts (bebop--session-artifacts name))
         (venue (plist-get artifacts :venue))
         (slug (or (and venue (file-name-nondirectory
                               (directory-file-name venue)))
                   name))
         (set (and (fboundp 'bebop-set--session-set)
                   (bebop-set--session-set name)))
         (parts (delq nil
                      (list (and (assoc name bebop--live-sessions)
                                 "kill tmux window")
                            (and (fboundp 'bebop--backline-live-p)
                                 (bebop--backline-live-p slug)
                                 "kill backline window")
                            (and (fboundp 'bebop-backline-venue-services)
                                 (let ((held (bebop-backline-venue-services
                                              slug)))
                                   (and held
                                        (format "release %s"
                                                (mapconcat
                                                 (lambda (s)
                                                   (plist-get s :name))
                                                 held ", ")))))
                            (and (plist-get artifacts :chart) "archive chart")
                            (and venue "delete venue")
                            "clear MR + pipeline cache"
                            "drop ack + activity history"
                            (and set
                                 (if (and (fboundp 'bebop-set--sticky-p)
                                          (bebop-set--sticky-p set))
                                     (format "leave set \"%s\"" set)
                                   (format "leave set \"%s\" (removed if emptied)"
                                           set)))))))
    (if parts (string-join parts " + ") "no artifacts")))

(defun bebop--teardown-names ()
  "Return every session name that could be torn down: running and on deck."
  (seq-uniq (append (mapcar #'car bebop--live-sessions)
                    (bebop--on-deck-names))))

(defun bebop-exile-session (name)
  "Exile session NAME: discard its tuple, keeping only the archived chart.
Where `bebop-kill-session' pauses a session — artifacts on disk, ready
to resume — exile reaps it: tmux window, backline, chart to the
archive, venue deleted, caches and set membership dropped, and the set
itself if NAME was its last member. The session will not reappear in On
deck and cannot be resumed.

This command asks; `bebop-teardown-session' does the work."
  (interactive
   (list (bebop--read-session "Exile session: " (bebop--teardown-names))))
  (unless (equal (read-string (format "Exile discards %s for good. Type \"%s\" to confirm: "
                                      (bebop--teardown-desc name) name))
                 name)
    (user-error "Exile cancelled (name mismatch)"))
  (bebop-teardown-session name)
  (message "Exiled session: %s" name))

(defun bebop-exile-session-at-point ()
  "Exile the session at point, or call `bebop-exile-session' interactively.
Reads the row's name from `bebop-on-deck-name' or `bebop-session-name' —
exile targets live sessions too, and live rows carry the latter property.
With neither (point off any row), falls through to the interactive prompt."
  (interactive)
  (let ((session-name (or (get-text-property (point) 'bebop-on-deck-name)
                          (get-text-property (point) 'bebop-session-name))))
    (if session-name
        (bebop-exile-session session-name)
      (call-interactively #'bebop-exile-session))))

(defvar-local bebop-composition--cookies nil
  "Face-remapping cookies active while `bebop-composition-mode' is on.")

(defvar-local bebop--composition-session nil
  "Session name this composition buffer belongs to, or nil for the global buffer.")

(defvar bebop-composition-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'bebop-composition-send)
    map)
  "Keymap for `bebop-composition-mode'.")

(defun bebop-composition-send ()
  "Send this composition buffer to its Claude session."
  (interactive)
  (bebop-send-buffer)
  (when-let ((name (or bebop--composition-session bebop--active-session)))
    (run-hook-with-args 'bebop-session-activity-functions name 'send)))

(defun bebop-composition--header ()
  "Header-line text for the current composition buffer.
A named function, not an inline :eval body: each buffer copies its
header form when the mode turns on, so an inline body never picked up a
hot-reload in buffers already open. The session name carries its
nickname, as in the session pickers."
  (let* ((resolved (and (fboundp 'bebop--resolve-font) (bebop--resolve-font)))
         (base-h (let ((dh (face-attribute 'default :height nil t)))
                   (if (integerp dh) dh 160)))
         (abs-h (round (* bebop-header-height base-h)))
         (label (cond
                 (bebop--composition-session
                  (format "Session: %s"
                          (bebop--session-label bebop--composition-session)))
                 ;; A far session's buffer (bebop-remote.el)
                 ((bound-and-true-p bebop-remote--compose-session)
                  (format "Remote Session: %s"
                          bebop-remote--compose-session))
                 (t "Bebop"))))
    (propertize (concat " " label)
                'face `(:height ,abs-h :weight bold
                        :foreground ,bebop-session-header-color
                        ,@(when resolved (list :family resolved))))))

(defconst bebop-composition--header-format
  '((:eval (bebop-composition--header)))
  "Header-line format every composition buffer shares.")

(defun bebop-composition--enable ()
  "Activate composition-buffer settings in the current buffer."
  (setq-local org-hide-emphasis-markers t)
  (setq-local org-pretty-entities t)
  (setq-local org-use-sub-superscripts nil)
  (setq-local line-spacing 0.15)
  (visual-line-mode 1)
  (when (bound-and-true-p flyspell-mode) (flyspell-mode -1))
  (when (bound-and-true-p company-mode) (company-mode -1))
  (setq-local completion-at-point-functions
              (remove 'ispell-completion-at-point
                      completion-at-point-functions))
  ;; Hide standard mode-line; use header-line instead (mirrors dashboard)
  (setq-local mode-line-format nil)
  (setq-local header-line-format bebop-composition--header-format)
  (face-remap-add-relative 'header-line
                           :background (face-attribute 'default :background nil t)
                           :box nil
                           :underline nil)
  (setq bebop-composition--cookies
        (list
         (face-remap-add-relative 'default          :family "CamingoCode")
         (face-remap-add-relative 'variable-pitch   :family "CamingoCode")
         (face-remap-add-relative 'fixed-pitch       :family "CamingoCode")
         (face-remap-add-relative 'org-block              :inherit 'fixed-pitch)
         (face-remap-add-relative 'org-block-begin-line   :inherit 'fixed-pitch)
         (face-remap-add-relative 'org-block-end-line     :inherit 'fixed-pitch)
         (face-remap-add-relative 'org-code               :inherit 'fixed-pitch)
         (face-remap-add-relative 'org-verbatim           :inherit 'fixed-pitch)
         (face-remap-add-relative 'org-level-1      :family "CamingoCode" :height 1.0 :weight 'bold)
         (face-remap-add-relative 'org-level-2      :family "CamingoCode" :height 1.0 :weight 'bold)
         (face-remap-add-relative 'org-level-3      :family "CamingoCode" :height 1.0 :weight 'bold)
         (face-remap-add-relative 'org-level-4      :family "CamingoCode" :height 1.0 :weight 'bold))))

(defun bebop-composition--disable ()
  "Deactivate composition-buffer settings in the current buffer."
  (dolist (cookie bebop-composition--cookies)
    (face-remap-remove-relative cookie))
  (setq bebop-composition--cookies nil)
  (kill-local-variable 'org-hide-emphasis-markers)
  (kill-local-variable 'org-pretty-entities)
  (kill-local-variable 'org-use-sub-superscripts)
  (kill-local-variable 'line-spacing)
  (kill-local-variable 'mode-line-format)
  (kill-local-variable 'header-line-format)
  (visual-line-mode -1)
  (company-mode 1))

(define-minor-mode bebop-composition-mode
  "Book-like prose mode for Bebop composition buffers.

Layers variable-pitch fonts, soft word-wrap, and per-face font overrides
onto org-mode without altering any global org settings.

\\{bebop-composition-mode-map}"
  :lighter " ♩"
  (if bebop-composition-mode
      (bebop-composition--enable)
    (bebop-composition--disable)))

;; Re-point buffers already open at the shared header form. Top level,
;; so a hot-reload reaches buffers created by older code.
(dolist (buf (buffer-list))
  (with-current-buffer buf
    (when bebop-composition-mode
      (setq-local header-line-format bebop-composition--header-format))))

(defun bebop--get-or-create-composition-buffer (name)
  "Return the composition buffer for session NAME, creating it if absent."
  (let ((buf (get-buffer-create (format "*bebop-session: %s*" name))))
    (with-current-buffer buf
      (unless (eq major-mode 'org-mode)
        (org-mode))
      (unless bebop-composition-mode
        (bebop-composition-mode 1))
      (setq-local bebop--composition-session name)
      (bebop--apply-buffer-settings)
      (local-set-key (kbd "M-a") #'bebop-passthrough))
    buf))

(defvar bebop--select-on-create t
  "Non-nil when a new session becomes the active one.
`bebop-resume-session' binds it to nil. Its callers are background
work (a jam waiting for a resumed agent, a remote machine), and
switching the active session would swap the composition buffer you
are typing in (2026-11-06).")

(defun bebop--create-session (name venue-path chart-path &optional launcher resume)
  "Create Bebop session NAME with optional VENUE-PATH and CHART-PATH.
LAUNCHER, if non-nil, overrides the default `claude' invocation.  Pass
\\='docker to run Claude inside the sandbox defined by `bebop-docker-script'.
RESUME, if non-nil, is (ID . CWD) from `bebop--resume-record': Claude
starts in CWD with `--resume ID' and the old conversation continues.
Registers in `bebop--live-sessions' for dashboard display and polling,
registers in `bebop--sessions' for chart/venue/pending tracking,
creates the per-session composition buffer, and starts in pending mode."
  (when (assoc name bebop--live-sessions)
    (user-error "A pair named \"%s\" already exists in the dashboard" name))
  ;; Ensure the tmux session exists
  (unless (bebop--tmux-session-exists-p)
    (bebop--tmux "new-session" "-d" "-s" bebop-tmux-session))
  ;; Reject duplicate window names
  (when (member name (bebop--tmux-window-list))
    (user-error "tmux window \"%s\" already exists in session \"%s\""
                name bebop-tmux-session))
  (let* ((resume   (unless (eq launcher 'docker) resume))
         (work-dir (if resume
                       (cdr resume)
                     (expand-file-name (or venue-path "~/Code"))))
         (target   (format "%s:%s" bebop-tmux-session name))
         ;; BEBOP_SESSION carries the session's identity into the agent's
         ;; environment — the hook/skill orientation path keys off it.
         (env      (format "BEBOP_SESSION=%s" (shell-quote-argument name)))
         (launch-cmd (if (eq launcher 'docker)
                         (format "cd %s && %s %s"
                                 (shell-quote-argument work-dir)
                                 env
                                 (expand-file-name bebop-docker-script))
                       (format "cd %s && %s claude%s"
                               (shell-quote-argument work-dir)
                               env
                               (if resume
                                   (concat " --resume "
                                           (shell-quote-argument (car resume)))
                                 "")))))
    ;; Create the tmux window and launch Claude Code
    (bebop--tmux "new-window" "-t" bebop-tmux-session "-n" name "-a")
    (bebop--tmux "send-keys" "-t" target launch-cmd "Enter")
    ;; Register with bebop-dashboard (polling, status display, session switching)
    (push (cons name (list :window  target
                           :status  'unknown
                           :pane-id (bebop--tmux-pane-id-for name)))
          bebop--live-sessions)
    ;; Register with bebop (chart, venue, launcher, last-active)
    (bebop--upsert-session name (list :chart chart-path
                                      :venue venue-path
                                      :launcher launcher
                                      :last-active (bebop--now-string)))
    ;; Select the new session in bebop, unless a background caller
    ;; started it (see `bebop--select-on-create').
    (if bebop--select-on-create
        (bebop-select-session name)
      (bebop--render))
    ;; Set up the composition buffer
    (bebop--get-or-create-composition-buffer name)
    ;; Open chart in background (no buffer switch)
    (when (and chart-path (file-exists-p chart-path))
      (find-file-noselect chart-path))
    (bebop--render)
    (message "Bebop session \"%s\" %s." name
             (if resume "resumed its conversation" "created"))))

(defun bebop-new-session ()
  "Create a new Bebop session.

Context-aware: detects whether point is in an org buffer or at a heading and
offers appropriate shortcuts in the chart prompt.

Flow:
  1. Venue  — new / old / repo / none
  2. Name   — editable string; pre-filled from venue dirname if a venue chosen
  3. Chart  — context-dependent options (see below)

Chart options vary by context:
  - In org-mode at a heading: \"from heading\" / new / old / org / none
  - In org-mode (any):        \"use this file\" / new / old / org / none
  - Elsewhere:                new / old / org / none

\"from heading\": creates a new chart in bebop-charts-dir and appends the
current subtree to its * Overture section.

\"use this file\": sets the chart to the current buffer's file path (any
.org file, not limited to bebop-charts-dir).

\"old\": pick from bebop-charts-dir.
\"org\": pick any .org under bebop-org-dir (see bebop--prompt-any-org).
\"new\": create a new blank chart at bebop-charts-dir/NAME.org."
  (interactive)
  (let* (;; ── Step 1: Venue ────────────────────────────────────────────────
         (venue-choice (completing-read "Venue: "
                                        '("new" "old" "repo" "none") nil t))
         (venue-path
          (cond
           ((equal venue-choice "new")  (bebop--prompt-new-venue))
           ((equal venue-choice "old")  (bebop--prompt-existing-venue))
           ((equal venue-choice "repo") (bebop--prompt-repo-dir))
           (t nil)))
         ;; ── Step 2: Name ─────────────────────────────────────────────────
         (default-name (when venue-path
                         (file-name-nondirectory
                          (directory-file-name venue-path))))
         (name (read-string "Session name: " default-name))
         (_ (bebop--assert-name-available name))
         ;; ── Step 3: Chart (context-aware) ────────────────────────────────
         (in-org    (derived-mode-p 'org-mode))
         (at-heading (and in-org
                          (ignore-errors (save-excursion (org-back-to-heading t) t))))
         (current-file (buffer-file-name))
         (chart-options
          (append
           (when at-heading  '("from heading"))
           (when (and in-org current-file) '("use this file"))
           '("new" "old" "org" "none")))
         (chart-choice (completing-read "Chart: " chart-options nil t))
         (chart-path
          (cond
           ((equal chart-choice "from heading")
            (let ((subtree (bebop--subtree-text))
                  (path    (bebop--create-new-chart name)))
              (bebop--cue-to-chart subtree path)
              path))
           ((equal chart-choice "use this file") current-file)
           ((equal chart-choice "new")  (bebop--create-new-chart name))
           ((equal chart-choice "old")  (bebop--prompt-existing-chart))
           ((equal chart-choice "org")  (bebop--prompt-any-org))
           (t nil))))
    (bebop--create-session name venue-path chart-path
                           (when bebop-use-docker 'docker))))

(defun bebop--reap-buffer (buf &optional keep-prompts)
  "Kill BUF while reaping a session; with KEEP-PROMPTS, let it ask.
Without KEEP-PROMPTS the kill is unconditional: query functions off and
the buffer marked unmodified first, because the caller has already
decided to discard the whole session and there is no one present to
consent a second time.

The prompt this suppresses is not a courtesy in a server Emacs. It
either blocks the caller forever or, answered \"no\", tells teardown
the buffer is gone when it is not."
  (when (buffer-live-p buf)
    (if keep-prompts
        (kill-buffer buf)
      (let ((kill-buffer-query-functions nil))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)))))

(defun bebop--reap-runtime (name &optional asking)
  "Reap session NAME's runtime: tmux window, UI buffers, registries.
Steps:
  1. Kill the tmux window (claude:NAME)
  2. Kill the *bebop-session: NAME* composition buffer
  3. Close the Solo frame for this session (if open)
  4. Close the chart buffer (the file itself is not touched)
  5. Drop NAME from the session registries, re-homing the active session

With ASKING non-nil a human is at the keyboard: an open Solo frame is
closed only on confirmation, and buffer kills prompt as they normally
would. This is the kill path, where the frame's buffers may still be
worth reading. Without it the frame goes quietly and no buffer asks
anything — what a discard wants, and what a headless caller requires.

Chart and venue artifacts on disk are left alone; the caller decides
whether this is a pause or a discard."
  (let* ((sinfo      (bebop--session-info name))
         (chart-path (plist-get sinfo :chart))
         (pair-info  (cdr (assoc name bebop--live-sessions))))
    ;; 1. Kill tmux window
    (when pair-info
      (ignore-errors
        (bebop--tmux "kill-window" "-t" (plist-get pair-info :window))))
    ;; 2. Kill composition buffer
    (bebop--reap-buffer (get-buffer (format "*bebop-session: %s*" name))
                        asking)
    ;; 3. Close Solo frame if open — buffer cleanup, asked or assumed
    (let ((solo-frame (cl-find-if
                       (lambda (f) (equal (frame-parameter f 'bebop-solo-session) name))
                       (frame-list))))
      (when solo-frame
        (if (or (null asking)
                (yes-or-no-p (format "Solo frame for \"%s\" is open. Close it and clean up buffers? " name)))
            (progn
              (dolist (buf (delete-dups (mapcar #'window-buffer (window-list solo-frame))))
                (when (and (buffer-live-p buf)
                           (cl-every (lambda (w) (eq (window-frame w) solo-frame))
                                     (get-buffer-window-list buf nil t)))
                  (if asking
                      ;; The frame's own closure was just confirmed; only
                      ;; the shell process query is redundant here.
                      (let ((kill-buffer-query-functions
                             (remq 'process-kill-buffer-query-function
                                   kill-buffer-query-functions)))
                        (kill-buffer buf))
                    (bebop--reap-buffer buf))))
              (delete-frame solo-frame))
          (message "Solo frame left open — it will be stale after this kill."))))
    ;; 4. Close chart buffer (file remains in bebop-charts-dir)
    (when chart-path
      (bebop--reap-buffer (find-buffer-visiting chart-path) asking))
    ;; 5. Remove from registries (simple — no state transition)
    (setq bebop--sessions
          (cl-remove-if (lambda (s) (equal (car s) name)) bebop--sessions))
    (setq bebop--live-sessions
          (cl-remove-if (lambda (p) (equal (car p) name)) bebop--live-sessions))
    ;; Update active pair if needed
    (when (equal bebop--active-session name)
      (setq bebop--active-session (caar bebop--live-sessions))
      (bebop--apply-active-session))))

(defun bebop-kill-session (name)
  "Kill session NAME — pause it, keeping its artifacts.
The runtime goes (tmux window, composition buffer, Solo frame, chart
buffer); the chart and venue stay on disk and the session reappears in
On deck, resumable. To discard instead, use `bebop-exile-session'."
  (run-hook-with-args 'bebop-session-end-functions name)
  (bebop--reap-runtime name t)
  (bebop-refresh)
  (message "Killed Bebop session: %s" name))

(defun bebop-teardown-session (name)
  "Reap session NAME's whole tuple — the discard op.

Steps:
  1. Runtime — tmux window, composition buffer, Solo frame, chart buffer
  2. Backline — the venue's work-shell window, before the venue goes
  3. Fleet — every service this venue held, released back to the machine
  4. Disk — chart moved to the archive, venue removed
  5. Caches — the external-status (MR + pipeline) entry
  6. Choices — set membership, ack snapshots, activity stamps
  7. The set itself, when NAME was its last member

Machine-held services are untouched: a session only ever hands back
what it held, which is why the fleet outlives every teardown.

Non-interactively this never prompts; interactively it reads a name and
confirms first."
  (interactive
   (list (let ((name (bebop--read-session "Tear down session: " (bebop--teardown-names))))
           (if (yes-or-no-p (format "Tear down \"%s\"? (%s) "
                                    name (bebop--teardown-desc name)))
               name
             (user-error "Teardown cancelled")))))
  (let* ((artifacts (bebop--session-artifacts name))
         (chart (plist-get artifacts :chart))
         (venue (plist-get artifacts :venue))
         ;; The backline slug is the venue's directory name, and falls
         ;; back to the session name: a session with no venue can still
         ;; own a backline--NAME window, and deriving the slug from a
         ;; nil venue meant that window outlived every teardown forever.
         ;; `bebop--backline-live-p' gates the kill either way, so the
         ;; fallback can only ever find a window that is really there.
         (slug (or (and venue (file-name-nondirectory
                               (directory-file-name venue)))
                   name))
         (set (and (fboundp 'bebop-set--session-set)
                   (bebop-set--session-set name)))
         ;; Read the held services *before* anything dies: a holder is
         ;; derived from a live process, and killing the backline window
         ;; takes its processes with it. Ask afterwards and the answer is
         ;; always "held nothing", so the machine never gets its
         ;; services back.
         (held (and slug (fboundp 'bebop-backline-venue-services)
                    (bebop-backline-venue-services slug))))
    ;; A name with no facets is a typo, not a session. Every step below
    ;; no-ops on one, so the old code saved twice and reported a
    ;; successful teardown of something that never existed.
    (unless (or chart venue
                (assoc name bebop--live-sessions)
                (member name (bebop--on-deck-names)))
      (user-error "No session named \"%s\" — nothing to tear down" name))
    (bebop--reap-runtime name)
    (when (and slug
               (fboundp 'bebop--backline-live-p)
               (bebop--backline-live-p slug))
      (bebop-backline-kill slug))
    ;; Services go back to the machine one at a time, each failure named
    ;; rather than aborting the rest: a restore command that will not run
    ;; must not strand the chart, the venue, or the set membership.
    (dolist (svc held)
      (condition-case err
          (bebop-backline-release (plist-get svc :name) slug)
        (error (message "Teardown %s: could not release %s — %s"
                        name (plist-get svc :name)
                        (error-message-string err)))))
    ;; Archiving renames the chart, so no buffer may still be visiting
    ;; it — one that is would keep pointing at the old path and write
    ;; the session back there on its next save. `bebop--reap-runtime'
    ;; closes the chart it finds in the session registry, which an
    ;; on-deck session does not have an entry in; and the on-deck chart
    ;; is precisely the one you had open when you decided to discard it.
    ;; So close the resolved chart's buffer here, then verify. Reaching
    ;; the error means a kill hook errored: the runtime is already gone,
    ;; and a second teardown after closing the buffer finishes the job.
    (when chart (bebop--reap-buffer (find-buffer-visiting chart)))
    (when (and chart (find-buffer-visiting chart))
      (user-error "Chart buffer for \"%s\" survived the reap; refusing to archive %s"
                  name chart))
    (when chart (bebop--archive-chart name chart))
    (when venue (bebop--remove-venue venue))
    ;; Observed state and recorded choices are both keyed by name, and
    ;; both are statements about a session that no longer exists.
    (when (fboundp 'bebop-external-clear)
      (bebop-external-clear name))
    (when (fboundp 'bebop-set--forget-session)
      (bebop-set--forget-session name))
    (when (and set (fboundp 'bebop-set--prune-if-empty))
      (bebop-set--prune-if-empty set))
    (bebop-refresh)
    (message "Tore down session: %s" name)))

(defcustom bebop-resume-dir (expand-file-name "~/.emacs.d-local/bebop-resume/")
  "Directory where bin/bebop-hook records each session's conversation."
  :type 'directory
  :group 'bebop)

(defun bebop--resume-record (name)
  "The recorded conversation of session NAME as (ID . CWD), or nil.
Nil when nothing is recorded, or the folder or transcript is gone."
  (let ((file (expand-file-name
               (concat (replace-regexp-in-string
                        "/" "_" (string-remove-prefix "/" name))
                       ".json")
               bebop-resume-dir)))
    (when (file-readable-p file)
      (condition-case nil
          (let* ((r (with-temp-buffer
                      (insert-file-contents file)
                      (json-parse-buffer :object-type 'plist)))
                 (id (plist-get r :id))
                 (cwd (plist-get r :cwd))
                 (tp (plist-get r :tp)))
            (when (and (stringp id) (stringp cwd) (file-directory-p cwd)
                       (stringp tp) (file-exists-p tp))
              (cons id cwd)))
        (error nil)))))

(defun bebop-resume (&optional name fresh)
  "Resume a Bebop session using existing artifacts on disk.

Scans bebop-charts-dir and bebop-venues-dir for matching names and
pre-fills the session creation flow.  NAME may be passed from an
on-deck dashboard line.  The last conversation continues unless FRESH
is non-nil or none is recorded (`bebop--resume-record')."
  (let* ((names (bebop--on-deck-names))
         (_ (unless names
              (user-error "No sessions on deck (no charts or venues on disk)")))
         (chosen (or name
                     (bebop--read-session "On deck: " names)))
         (chart-path (let ((f (expand-file-name
                               (concat chosen ".org")
                               (expand-file-name bebop-charts-dir))))
                       (when (file-exists-p f) f)))
         (venue-path (let ((d (expand-file-name
                               chosen
                               (expand-file-name bebop-venues-dir))))
                       (when (file-directory-p d) d)))
         (session-name (read-string "Session name: " chosen))
         (_ (bebop--assert-name-available session-name))
         ;; Respect the Docker flag; fall back to the launcher the session was
         ;; originally created with (stored in :launcher) if the flag is off.
         (stored   (bebop--session-info chosen))
         (launcher (if bebop-use-docker 'docker
                     (and stored (plist-get stored :launcher)))))
    (bebop--create-session session-name venue-path chart-path launcher
                           (unless fresh (bebop--resume-record chosen)))))

(defun bebop--resume-on-deck (name &optional fresh)
  "Resume on-deck session NAME under its own name, without prompts.
FRESH as in `bebop-resume'. Returns a plist of :chart, :venue and
:conversation, the id continued or nil."
  (let* ((chart (let ((f (expand-file-name (concat name ".org")
                                           (expand-file-name bebop-charts-dir))))
                  (when (file-exists-p f) f)))
         (venue (let ((d (expand-file-name name (expand-file-name bebop-venues-dir))))
                  (when (file-directory-p d) d)))
         (stored (bebop--session-info name))
         (launcher (if bebop-use-docker 'docker
                     (and stored (plist-get stored :launcher))))
         (record (unless (or fresh (eq launcher 'docker))
                   (bebop--resume-record name))))
    (bebop--create-session name venue chart launcher record)
    (list :chart chart :venue venue :conversation (car record))))

(defun bebop--previous-live-snapshot ()
  "Names live at the end of the newest earlier boot, or nil."
  (let* ((boot (bebop--boot-id))
         (files (and (file-directory-p bebop-live-snapshot-dir)
                     (directory-files bebop-live-snapshot-dir t
                                      "\\`[0-9]+\\.eld\\'")))
         (prev (car (last (seq-remove
                           (lambda (f) (equal (file-name-base f) boot))
                           files)))))
    (when prev
      (with-temp-buffer
        (insert-file-contents prev)
        (read (current-buffer))))))

(defun bebop-revive ()
  "Resume every session that was live when this machine last went down."
  (interactive)
  (let* ((names (or (bebop--previous-live-snapshot)
                    (user-error "No live snapshot from an earlier boot")))
         (deck (bebop--on-deck-names))
         (todo (seq-filter (lambda (n) (or (member n deck)
                                           (and (not (assoc n bebop--live-sessions))
                                                (bebop--resume-record n))))
                           names))
         (skipped (seq-remove
                   (lambda (n) (or (member n todo)
                                   (assoc n bebop--live-sessions)))
                   names))
         (resumed nil)
         (failed nil))
    (when (or (not (called-interactively-p 'any))
              (y-or-n-p (format "Revive %d sessions? " (length todo))))
      (let ((bebop--select-on-create nil))
        (dolist (name todo)
          (condition-case err
              (push (cond ((not (member name deck))
                           (bebop--create-session name nil nil nil
                                                  (bebop--resume-record name))
                           name)
                          ((plist-get (bebop--resume-on-deck name) :conversation)
                           name)
                          (t (concat name " (fresh)")))
                    resumed)
            (error (push (format "%s (%s)" name (error-message-string err))
                         failed)))))
      (message "Revived %d: %s%s%s" (length resumed)
               (string-join (nreverse resumed) ", ")
               (if failed
                   (format "; failed: %s" (string-join (nreverse failed) ", "))
                 "")
               (if skipped
                   (format "; cannot resume: %s" (string-join skipped ", "))
                 "")))))

(defcustom bebop-revive-on-startup t
  "Non-nil means Emacs startup revives the previous boot's sessions."
  :type 'boolean
  :group 'bebop)

(defcustom bebop-revive-delay 30
  "Seconds after startup before the automatic revive."
  :type 'number
  :group 'bebop)

(defun bebop--revive-marker (boot)
  "The file that records BOOT's automatic revive."
  (expand-file-name (concat boot ".revived") bebop-live-snapshot-dir))

(defun bebop-auto-revive ()
  "Revive the previous boot's sessions, once per boot."
  (let ((boot (bebop--boot-id)))
    (when (and boot (not (file-exists-p (bebop--revive-marker boot))))
      (let ((result (condition-case err
                        (if (bebop--previous-live-snapshot)
                            (bebop-revive)
                          "No live snapshot from an earlier boot")
                      (error (format "Revive failed: %s"
                                     (error-message-string err))))))
        (make-directory bebop-live-snapshot-dir t)
        (with-temp-file (bebop--revive-marker boot)
          (insert result "\n"))
        (dolist (old (directory-files bebop-live-snapshot-dir t
                                      "\\`[0-9]+\\.revived\\'"))
          (unless (equal (file-name-base old) boot)
            (delete-file old)))))))

(defun bebop--schedule-auto-revive ()
  "Run `bebop-auto-revive' after `bebop-revive-delay', when enabled."
  (when bebop-revive-on-startup
    (run-with-timer bebop-revive-delay nil #'bebop-auto-revive)))

(add-hook 'emacs-startup-hook #'bebop--schedule-auto-revive 90)

(defun bebop-associate-chart (name)
  "Associate an org doc as the chart for session NAME.
Errors if session already has a chart — use `bebop-dissociate-chart' first."
  (interactive
   (list (bebop--read-session "Session: " (bebop--session-names))))
  (when (bebop--session-chart name)
    (user-error "Session \"%s\" already has a chart — use bebop-dissociate-chart first" name))
  (let* ((choice (completing-read "Chart: " '("new" "old" "org") nil t))
         (chart-path
          (cond
           ((equal choice "new") (bebop--create-new-chart name))
           ((equal choice "old") (bebop--prompt-existing-chart))
           (t                    (bebop--prompt-any-org)))))
    (bebop--upsert-session name (list :chart chart-path))
    (find-file-noselect chart-path)
    (bebop--render)
    (message "Associated chart: %s" (file-name-nondirectory chart-path))))

(defun bebop-dissociate-chart (name)
  "Remove the chart association from session NAME."
  (interactive
   (list (bebop--read-session "Session: " (seq-filter #'bebop--session-chart
                                      (bebop--session-names)))))
  (let ((chart (bebop--session-chart name)))
    (when-let ((buf (and chart (find-buffer-visiting chart))))
      (kill-buffer buf))
    (bebop--upsert-session name (list :chart nil))
    (bebop--render)
    (message "Dissociated chart from session: %s" name)))

(defun bebop-associate-venue (name)
  "Associate a repo or worktree as the venue for session NAME.
Errors if session already has a venue — use `bebop-dissociate-venue' first.
Note: does not move the running Claude process's working directory."
  (interactive
   (list (bebop--read-session "Session: " (bebop--session-names))))
  (when (bebop--session-venue name)
    (user-error "Session \"%s\" already has a venue — use bebop-dissociate-venue first" name))
  (let* ((choice (completing-read "Venue: " '("new" "old" "repo") nil t))
         (venue-path
          (cond
           ((equal choice "new")  (bebop--prompt-new-venue))
           ((equal choice "old")  (bebop--prompt-existing-venue))
           (t                     (bebop--prompt-repo-dir)))))
    (bebop--upsert-session name (list :venue venue-path))
    (bebop--render)
    (message "Associated venue: %s" (file-name-nondirectory
                                     (directory-file-name venue-path)))))

(defun bebop-dissociate-venue (name)
  "Remove the venue association from session NAME."
  (interactive
   (list (bebop--read-session "Session: " (seq-filter #'bebop--session-venue
                                      (bebop--session-names)))))
  (bebop--upsert-session name (list :venue nil))
  (bebop--render)
  (message "Dissociated venue from session: %s" name))

(defun bebop-associate-chart-at-point ()
  "Associate a chart for the session at point."
  (interactive)
  (let ((name (get-text-property (point) 'bebop-session-name)))
    (if name (bebop-associate-chart name)
      (call-interactively #'bebop-associate-chart))))

(defun bebop-dissociate-chart-at-point ()
  "Dissociate chart from the session at point."
  (interactive)
  (let ((name (get-text-property (point) 'bebop-session-name)))
    (if name (bebop-dissociate-chart name)
      (call-interactively #'bebop-dissociate-chart))))

(defun bebop-associate-venue-at-point ()
  "Associate a venue for the session at point."
  (interactive)
  (let ((name (get-text-property (point) 'bebop-session-name)))
    (if name (bebop-associate-venue name)
      (call-interactively #'bebop-associate-venue))))

(defun bebop-dissociate-venue-at-point ()
  "Dissociate venue from the session at point."
  (interactive)
  (let ((name (get-text-property (point) 'bebop-session-name)))
    (if name (bebop-dissociate-venue name)
      (call-interactively #'bebop-dissociate-venue))))

(define-key bebop-dashboard-mode-map (kbd "C") #'bebop-associate-chart-at-point)
(define-key bebop-dashboard-mode-map (kbd "D") #'bebop-dissociate-chart-at-point)
(define-key bebop-dashboard-mode-map (kbd "V") #'bebop-associate-venue-at-point)
(define-key bebop-dashboard-mode-map (kbd "W") #'bebop-dissociate-venue-at-point)
(define-key bebop-dashboard-mode-map (kbd "!") #'bebop-toggle-docker)

(provide 'bebop-session)

;;; bebop-session.el ends here
