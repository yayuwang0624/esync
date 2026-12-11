;;; esync.el --- Emacs file sync -- async multi-destination deployment -*- lexical-binding: t -*-

;; Copyright (C) 2025 Claude

;; Author: Claude <claude@anthropic.com>
;; Created: 2025
;; Version: 0.3.0
;; Keywords: files comm deploy
;; URL: https://github.com/your-name/esync
;; Package-Requires: ((emacs "28.1") (async "1.9"))

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program. If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; `esync-mode' is a minor mode that syncs the current file to one or more
;; destination paths.  All transfers are asynchronous (async.el subprocess or
;; make-thread) so Emacs is never blocked.  TRAMP remote paths are supported.
;;
;; ## Setup
;;
;;   (global-esync-mode)
;;
;; ## .dir-locals.el - single destination
;;
;;   ((nil . ((esync-dest-dir . "/scp:server:/srv/proj")
;;            (esync-ignore-patterns . ("/cache")))))
;;
;; ## .dir-locals.el - multiple destinations
;;
;;   ((nil . ((esync-dest-dir . ("/sshx:server1:/srv/proj"
;;                               "/rpc:server2:/srv/proj"))
;;            (esync-ignore-patterns . ("/cache")))))
;;
;; ## Commands
;;
;;   M-x esync-upload    -- manually push current file/dir to all destinations
;;   M-x esync-download  -- pull current file/dir from a chosen destination
;;                          (prompts when multiple destinations are configured)
;;                          and reverts the buffer automatically.
;;   M-x esync-sync      -- two-way rsync of the whole project with a
;;                          destination; C-u for a dry run.
;;
;; ## Two-way sync
;;
;; `esync-sync' is run on demand, never on save.  rsync itself only copies
;; one way, so esync keeps a snapshot of both sides after every sync (in
;; `esync-sync-state-directory') and compares each side against it:
;;
;; - changed on one side      -> copied to the other side
;; - deleted on one side      -> deleted on the other (asks first)
;; - changed on both sides    -> conflict, see `esync-sync-conflict-action';
;;                               at the prompt, L or R keeps that side for
;;                               every remaining conflict
;;
;; The first sync of a pair has no snapshot.  When both sides are git
;; checkouts of the same commit, that commit stands in for it; otherwise
;; files present on one side are copied and files whose contents differ
;; are treated as conflicts.
;;
;; With several destinations `esync-sync' offers to sync all of them: it
;; goes through them in order and then again through all but the last, so
;; the project directory relays every change to every destination.
;; Destinations must be local or ssh-style TRAMP paths (/ssh:host:/dir).
;; To sync without uploading on every save, set `esync-sync-dest-dir'
;; instead of `esync-dest-dir':
;;
;;   ((nil . ((esync-sync-dest-dir . ("/ssh:server1:~/proj/"
;;                                    "/ssh:server2:~/proj/"))
;;            (esync-sync-excludes . (".git/" "#*#" ".#*")))))
;;
;; Paths matched by the root .gitignore are skipped too (see
;; `esync-sync-ignore-files').
;;
;; Automatic upload on save is provided by `esync-mode' / `global-esync-mode'.
;;
;; ## TRAMP + async notes
;;
;; - Plain methods (scp, ssh, sshx, …) run in an async child process started
;;   with `-q' so ~/.authinfo / ~/.netrc is readable.
;; - Methods that need a live parent-process connection (e.g. /rpc: from
;;   tramp-rpc) run in a `make-thread' instead; add method names to
;;   `esync-tramp-thread-methods' as needed.
;; - Set `esync-async-init-file' to load extra setup in child processes.
;;
;; See the TRAMP User Manual for path syntax:
;; https://www.gnu.org/software/emacs/manual/html_node/tramp/Configuration.html

;;; Code:

(require 'cl-lib)
(require 'async)

;;;; Customization

(defgroup esync nil
  "Async multi-destination file sync for Emacs."
  :group 'files)

(defcustom esync-remove-mode-line-unless-availabled t
  "Hide the mode-line lighter when `esync' is not active."
  :type 'boolean
  :group 'esync)

(defcustom esync-default-lighter " Esync"
  "Minor mode lighter shown in the mode-line."
  :type 'string
  :group 'esync)

(defcustom esync-verbose t
  "When non-nil, report async copy results in the echo area."
  :type 'boolean
  :group 'esync)

(defcustom esync-async-init-file nil
  "Path to an Elisp file loaded in every async child process.
Useful for setting up TRAMP auth-sources or load-path.
When nil the child starts with `-q' and no extra init file."
  :type '(choice (const :tag "None" nil) file)
  :group 'esync)

(defcustom esync-new-file-action 'ask
  "What to do when a save creates a local file the destination already has.

- `ask'    -- ask before overwriting each destination file
- `skip'   -- keep the destination file
- `upload' -- upload anyway"
  :type '(choice (const :tag "Ask before overwriting" ask)
                 (const :tag "Keep the destination file" skip)
                 (const :tag "Upload anyway" upload))
  :group 'esync)

;;;; Constants / internal vars

(defconst esync-root-markers '(".git" ".project")
  "Marker files/dirs used to detect the project root.")

(defvar-local esync-lighter esync-default-lighter)

(defvar-local esync--creating-file nil
  "Non-nil when the current save creates the local file.")

;;;; Directory-local variables

;;;###autoload
(progn
  (defvar-local esync-dest-dir nil
    "Destination(s) for deployment.
A string means a single destination directory; a list of strings means
multiple destinations.  Each path may be local or a TRAMP remote path.")
  (put 'esync-dest-dir 'safe-local-variable
       (lambda (obj)
         (or (stringp obj)
             (and (listp obj) (cl-every #'stringp obj))))))

;;;###autoload
(progn
  (defvar-local esync-ignore-patterns '("/\\.dir-locals\\.el\\'" "/\\.git/")
    "Skip deployment when `buffer-file-name' matches any of these regexps.")
  (put 'esync-ignore-patterns 'safe-local-variable
       (lambda (obj)
         (and (listp obj) (cl-every #'stringp obj)))))

;;;###autoload
(progn
  (defvar-local esync-project-root-marker nil
    "Override marker file used to locate the project root.
When nil, `esync--detect-project-root' walks up the directory tree
looking for any entry in `esync-root-markers' (.git or .project).")
  (put 'esync-project-root-marker 'safe-local-variable
       (lambda (obj) (or (null obj) (stringp obj)))))

(defvar esync-base-dir nil
  "Override base directory for path-stripping.  Normally auto-detected.")

;;;; Internal helpers

(defun esync--dest-dirs ()
  "Return `esync-dest-dir' normalised to a list of strings."
  (cond
   ((null esync-dest-dir) nil)
   ((stringp esync-dest-dir) (list esync-dest-dir))
   ((listp esync-dest-dir) esync-dest-dir)
   (t (error "esync-dest-dir has unsupported type: %S"
             esync-dest-dir))))

(defun esync--not-matches-ignore-patterns (filename)
  "Return t when FILENAME does not match any ignore pattern."
  (cl-loop for pat in esync-ignore-patterns
           never (string-match-p pat filename)))

(defun esync--available ()
  "Return non-nil when the current buffer should be deployed."
  (and buffer-file-name
       (esync--dest-dirs)
       (esync--not-matches-ignore-patterns buffer-file-name)))

(defun esync--update-lighter (availablep)
  "Show or hide the mode-line lighter based on AVAILABLEP."
  (setq esync-lighter
        (if (or availablep
                (not esync-remove-mode-line-unless-availabled))
            esync-default-lighter
          nil)))

(defun esync--detect-project-root ()
  "Return the project root by walking up from the current buffer's file.
Buffers without a file (e.g. Dired) start from `default-directory'.
Checks each directory for the presence of any entry in `esync-root-markers'
(.git or .project by default).  Falls back to the buffer's directory if no
marker is found.  Set `esync-project-root-marker' to force a specific marker."
  (let* ((markers (if esync-project-root-marker
                      (list esync-project-root-marker)
                    esync-root-markers))
         (start (or buffer-file-name default-directory))
         (found (cl-some (lambda (marker)
                           (locate-dominating-file start marker))
                         markers)))
    (file-truename (or found (file-name-directory start)))))

(defun esync--base-dir ()
  "Return the base directory used when computing destination paths."
  (cond
   ((null esync-base-dir) (esync--detect-project-root))
   ((stringp esync-base-dir) esync-base-dir)
   ((fboundp esync-base-dir) (funcall esync-base-dir))
   (t (error "esync-base-dir `%s' is invalid"
             esync-base-dir))))

(defun esync--replace-path (src-file-path dest-dir)
  "Compute the destination path for SRC-FILE-PATH inside DEST-DIR.
DEST-DIR may be any path that Emacs can write to, including TRAMP
paths such as /scp:host:/path or /rcp:host:/path."
  ;; Strip file-name handlers only for the string manipulation so that
  ;; TRAMP paths in src/base-dir are treated as plain strings.
  ;; expand-file-name must run with handlers intact so that TRAMP can
  ;; interpret dest-dir correctly.
  (let ((relative (let (file-name-handler-alist)
                    (string-replace (esync--base-dir) "" src-file-path))))
    (expand-file-name relative dest-dir)))

;;;; Async copy

(defcustom esync-tramp-thread-methods '("rpc")
  "TRAMP methods that require a live parent-process connection.
Paths using these methods are copied via `make-thread' in the parent
Emacs process rather than in an async child process, because they rely
on state (connections, loaded packages, running servers) that a fresh
child process cannot replicate.  `tramp-rpc' (/rpc:) is the canonical
example: it needs its SSH ControlMaster and the full tramp-rpc package
already loaded.  Plain methods like ssh/scp/scpx work fine in a child
and are NOT listed here."
  :type '(repeat string)
  :group 'esync)

(defun esync--tramp-method (path)
  "Return the TRAMP method string for PATH, or nil if PATH is not a TRAMP path."
  (and (file-remote-p path)
       (require 'tramp)
       (tramp-file-name-method (tramp-dissect-file-name path))))

(defun esync--needs-thread-p (to-path)
  "Return non-nil if TO-PATH must be copied via thread rather than subprocess.
This is true when the TRAMP method for TO-PATH is listed in
`esync-tramp-thread-methods', meaning it requires live parent-process
state (open connections, loaded packages) that a child cannot replicate."
  (let ((method (esync--tramp-method to-path)))
    (and method (member method esync-tramp-thread-methods))))

(defun esync--do-copy (from-path to-path verbose)
  "Perform the actual copy FROM-PATH → TO-PATH and report result.
Intended to run either in a thread or an async child process.
VERBOSE controls whether a message is emitted on completion."
  (let ((to-dir (file-name-directory to-path))
        (remote-file-name-inhibit-locks t)
        (create-lockfiles nil))
    (unless (file-exists-p to-dir)
      (make-directory to-dir t))
    (condition-case err
        (progn
          (copy-file from-path to-path t)
          (when verbose
            (message "esync: OK %s -> %s" from-path to-path)))
      (error
       (message "esync: FAILED %s -> %s\n  %s"
                from-path to-path (error-message-string err))))))

(defun esync--copy-via-thread (from-path to-path verbose)
  "Copy FROM-PATH → TO-PATH in a background thread inside the parent process.
Used for TRAMP methods in `esync-tramp-thread-methods' (e.g. /rpc:)
that depend on live connections and packages already loaded in the parent.
The caller (`esync--async-copy') is responsible for pre-warming the
TRAMP connection on the main thread before calling this."
  (make-thread
   (lambda () (esync--do-copy from-path to-path verbose))
   (format "esync %s" (file-name-nondirectory from-path))))

(defun esync--copy-via-subprocess (from-path to-path verbose)
  "Copy FROM-PATH → TO-PATH in an async child Emacs process via `async-start'.
Used for TRAMP methods (scp, ssh, scpx, …) that can authenticate
independently in a fresh process using ~/.authinfo / ~/.netrc.
`async-quiet-switch' is set to \"-q\" so auth-source files are readable.
Set `esync-async-init-file' for any additional child-process setup."
  (let ((async-quiet-switch "-q")
        (async-child-init esync-async-init-file))
    (async-start
     `(lambda ()
        (require 'tramp)
        (let ((to-dir (file-name-directory ,to-path)))
          (unless (file-exists-p to-dir)
            (make-directory to-dir t))
          (condition-case err
              (progn
                (copy-file ,from-path ,to-path t)
                (list :ok t :from ,from-path :to ,to-path))
            (error
             (list :ok nil
                   :from ,from-path
                   :to   ,to-path
                   :error (error-message-string err))))))
     (lambda (result)
       (when verbose
         (if (plist-get result :ok)
             (message "esync: OK %s -> %s"
                      (plist-get result :from)
                      (plist-get result :to))
           (message "esync: FAILED %s -> %s\n  %s"
                    (plist-get result :from)
                    (plist-get result :to)
                    (plist-get result :error))))))))

(defun esync--ensure-tramp-connection (path)
  "Ensure the TRAMP connection for PATH is open, in the main thread.
This must be called before handing off any TRAMP copy to a subprocess
or background thread.  It guarantees that:
- Interactive auth prompts (password, host-key confirmation) are
  presented to the user in the normal minibuffer, where they can
  respond or press \\[keyboard-quit] to cancel cleanly.
- Subsequent async operations can reuse the already-open connection
  without needing to authenticate again.

For non-TRAMP (local) paths this is a no-op."
  (when-let* ((remote-root (file-remote-p path)))
    ;; file-exists-p is the canonical lightweight probe: it opens the
    ;; connection if needed, authenticates, and returns quickly.
    ;; Any error or C-g here surfaces naturally to the user.
    (file-exists-p remote-root)))

(defun esync--async-copy (from-path to-path)
  "Asynchronously copy FROM-PATH to TO-PATH, choosing the right strategy.

For any remote path the TRAMP connection is first established on the
main thread (via `esync--ensure-tramp-connection') so that interactive
auth prompts work and C-g cancels cleanly.  Once connected:

- Methods in `esync-tramp-thread-methods' (e.g. /rpc:) use
  `make-thread' to reuse the live parent-process connection.
- All other paths use `async-start' in a fresh child process."
  (let ((verbose esync-verbose)
        ;; Determine strategy before pre-warming, so we only probe the
        ;; relevant end of the transfer (destination for upload, which
        ;; is always the remote side).
        (use-thread (esync--needs-thread-p to-path)))
    ;; Pre-warm: open connection interactively if not already open.
    ;; This is a no-op when the connection is already cached.
    (esync--ensure-tramp-connection to-path)
    (if use-thread
        (esync--copy-via-thread from-path to-path verbose)
      (esync--copy-via-subprocess from-path to-path verbose))))

(defun esync--allow-overwrite-p (to-path new-file)
  "Return non-nil if esync may write TO-PATH.
NEW-FILE non-nil means the current save created the local file.
See `esync-new-file-action'."
  (cond
   ((or (not new-file) (eq esync-new-file-action 'upload)) t)
   ((progn (esync--ensure-tramp-connection to-path)
           (not (file-exists-p to-path)))
    t)
   ((eq esync-new-file-action 'skip)
    (message "esync: kept %s -- local file is new, use `esync-download' to pull it"
             to-path)
    nil)
   (t
    (yes-or-no-p
     (format "esync: %s exists and the local file is new.  Overwrite it? "
             to-path)))))

(defun esync--copy-file ()
  "Fire off async copies of the current buffer's file to all destinations."
  (let ((from-path buffer-file-name)
        (new-file  esync--creating-file))
    (dolist (dest-dir (esync--dest-dirs))
      (let ((to-path (esync--replace-path from-path dest-dir)))
        (when (esync--allow-overwrite-p to-path new-file)
          (esync--async-copy from-path to-path))))))

;;;; Hook

(defun esync--hook-before-save ()
  "Hook function added to `before-save-hook' by `esync-mode'."
  (setq esync--creating-file
        (and buffer-file-name (not (file-exists-p buffer-file-name)))))

(defun esync--hook-after-save ()
  "Hook function added to `after-save-hook' by `esync-mode'."
  (unwind-protect
      (if (esync--available)
          (progn
            (esync--update-lighter t)
            (esync--copy-file))
        (esync--update-lighter nil))
    (setq esync--creating-file nil)))

;;;; Interactive upload / download commands

(defun esync--current-path ()
  "Return the buffer's file, even if missing on disk, or the current directory."
  (cond
   (buffer-file-name (file-truename buffer-file-name))
   ((and default-directory (file-exists-p default-directory))
    (file-truename default-directory))))

(defun esync--remote-path-for (local-path dest-dir)
  "Compute the remote path in DEST-DIR that corresponds to LOCAL-PATH."
  (esync--replace-path local-path dest-dir))

(defun esync--local-path-for (remote-path dest-dir)
  "Compute the local path that corresponds to REMOTE-PATH in DEST-DIR.
This is the inverse of `esync--remote-path-for'."
  (let* ((base-dir  (esync--base-dir))
         ;; Strip dest-dir prefix from remote-path to get the relative part.
         ;; We must inhibit file-name handlers so TRAMP paths are plain strings.
         (relative  (let (file-name-handler-alist)
                      (string-replace (file-name-as-directory dest-dir)
                                      ""
                                      (expand-file-name remote-path)))))
    (expand-file-name relative base-dir)))

;;;###autoload
(defun esync-upload ()
  "Upload the current file (or directory) to all configured destinations.
Respects `esync-ignore-patterns'.  Uses the same async strategy as the
automatic on-save upload (thread for methods in `esync-tramp-thread-methods',
subprocess for everything else)."
  (interactive)
  (let ((dest-dirs (esync--dest-dirs))
        (local-path (esync--current-path)))
    (cond
     ((null dest-dirs)
      (user-error "esync: no destinations configured (set esync-dest-dir in .dir-locals.el)"))
     ((and buffer-file-name (not (file-exists-p buffer-file-name)))
      (user-error "esync: %s does not exist on disk yet -- save it first"
                  buffer-file-name))
     ((null local-path)
      (user-error "esync: no file or directory to upload"))
     ((not (esync--not-matches-ignore-patterns local-path))
      (user-error "esync: %s is excluded by esync-ignore-patterns" local-path))
     (t
      (dolist (dest-dir dest-dirs)
        (let ((remote-path (esync--remote-path-for local-path dest-dir)))
          (when esync-verbose
            (message "esync: uploading %s -> %s" local-path remote-path))
          (esync--async-copy local-path remote-path)))))))

;;;###autoload
(defun esync-download ()
  "Download the current file (or directory) from each configured destination.
When multiple destinations are configured, prompts you to choose one.
After a successful download the current buffer is reverted."
  (interactive)
  (let ((dest-dirs (esync--dest-dirs))
        (local-path (esync--current-path)))
    (cond
     ((null dest-dirs)
      (user-error "esync: no destinations configured (set esync-dest-dir in .dir-locals.el)"))
     ((null local-path)
      (user-error "esync: no file or directory to download"))
     ((and (buffer-modified-p)
           (not (yes-or-no-p
                 (format "esync: %s has unsaved changes the download will discard.  Continue? "
                         (buffer-name)))))
      (message "esync: download cancelled"))
     (t
      (let* ((dest-dir
              (if (cdr dest-dirs)
                  ;; More than one destination: ask which remote to pull from.
                  (completing-read "esync download from: " dest-dirs nil t)
                (car dest-dirs)))
             (remote-path (esync--remote-path-for local-path dest-dir)))
        (when esync-verbose
          (message "esync: downloading %s -> %s" remote-path local-path))
        ;; Download runs async; revert buffer in the callback / thread finish.
        (if (esync--needs-thread-p remote-path)
            (make-thread
             (lambda ()
               (esync--do-copy remote-path local-path esync-verbose)
               ;; Revert must happen on the main thread.
               (run-at-time 0 nil #'esync--revert-buffer local-path))
             (format "esync-dl %s" (file-name-nondirectory local-path)))
          (let ((async-quiet-switch "-q")
                (async-child-init esync-async-init-file)
                (verbose esync-verbose))
            (async-start
             `(lambda ()
                (require 'tramp)
                (let ((local-dir (file-name-directory ,local-path)))
                  (unless (file-exists-p local-dir)
                    (make-directory local-dir t))
                  (condition-case err
                      (progn
                        (copy-file ,remote-path ,local-path t)
                        (list :ok t :from ,remote-path :to ,local-path))
                    (error
                     (list :ok nil
                           :from ,remote-path
                           :to   ,local-path
                           :error (error-message-string err))))))
             (lambda (result)
               (if (plist-get result :ok)
                   (progn
                     (when verbose
                       (message "esync: OK %s -> %s"
                                (plist-get result :from)
                                (plist-get result :to)))
                     (esync--revert-buffer (plist-get result :to)))
                 (message "esync: FAILED %s -> %s\n  %s"
                          (plist-get result :from)
                          (plist-get result :to)
                          (plist-get result :error))))))))))))

(defun esync--revert-buffer (local-path)
  "Revert a buffer visiting LOCAL-PATH if one exists."
  (let ((buf (find-buffer-visiting local-path)))
    (when buf
      (with-current-buffer buf
        (revert-buffer t t t)))))

;;;; Two-way sync (rsync)

(defcustom esync-rsync-program "rsync"
  "The rsync executable used by `esync-sync'."
  :type 'string
  :group 'esync)

(defcustom esync-sync-conflict-action 'ask
  "What `esync-sync' does with a file changed on both sides.

- `ask'    -- ask for each file: keep local, keep remote, or skip;
              L or R keeps that side for every remaining conflict
- `skip'   -- leave both copies alone and report the file
- `newer'  -- keep the copy with the later modification time
- `local'  -- always keep the local copy
- `remote' -- always keep the remote copy"
  :type '(choice (const :tag "Ask for each file" ask)
                 (const :tag "Leave both copies" skip)
                 (const :tag "Keep the newer copy" newer)
                 (const :tag "Keep the local copy" local)
                 (const :tag "Keep the remote copy" remote))
  :group 'esync)

(defcustom esync-sync-confirm-deletions t
  "When non-nil, `esync-sync' asks before propagating deletions."
  :type 'boolean
  :group 'esync)

(defcustom esync-sync-state-directory (locate-user-emacs-file "esync/")
  "Directory holding the snapshots `esync-sync' compares each side against."
  :type 'directory
  :group 'esync)

;;;###autoload
(progn
  (defvar-local esync-sync-dest-dir nil
    "Destination(s) for `esync-sync', local or ssh-style TRAMP directories.
A string or a list of strings.  When nil, `esync-sync' falls back to
`esync-dest-dir'.  Unlike that variable, setting this does not upload
files on save.")
  (put 'esync-sync-dest-dir 'safe-local-variable
       (lambda (obj)
         (or (stringp obj)
             (and (listp obj) (cl-every #'stringp obj))))))

;;;###autoload
(progn
  (defvar-local esync-sync-excludes '(".git/" "#*#" ".#*" "*~")
    "rsync exclude patterns applied by `esync-sync' on both sides.")
  (put 'esync-sync-excludes 'safe-local-variable
       (lambda (obj)
         (and (listp obj) (cl-every #'stringp obj)))))

;;;###autoload
(progn
  (defvar-local esync-sync-ignore-files '(".gitignore")
    "Gitignore-style files at the project root whose patterns `esync-sync' skips.
Only the local copies at the root are read, and their patterns apply to
both sides, so a file ignored on one side is never mistaken for a
deletion.  Negated patterns (!pattern) are not supported and dropped.")
  (put 'esync-sync-ignore-files 'safe-local-variable
       (lambda (obj)
         (and (listp obj) (cl-every #'stringp obj)))))

(defun esync--ignore-file-patterns (root)
  "Return rsync exclude patterns from `esync-sync-ignore-files' in ROOT."
  (cl-loop
   for name in esync-sync-ignore-files
   for file = (expand-file-name name root)
   when (file-readable-p file)
   append
   (with-temp-buffer
     (insert-file-contents file)
     (cl-loop
      for line in (split-string (buffer-string) "\n")
      for pat = (string-trim-right line)
      unless (or (string-empty-p pat)
                 (string-prefix-p "#" pat)
                 (string-prefix-p "!" pat))
      collect
      (let ((pat (if (string-match-p "\\`\\\\[#!]" pat) (substring pat 1) pat)))
        ;; Git anchors a pattern containing an inner slash to the root;
        ;; rsync would match it at any depth.
        (if (and (not (string-prefix-p "/" pat))
                 (not (string-prefix-p "**/" pat))
                 (string-match-p "/." pat))
            (concat "/" pat)
          pat))))))

(defun esync--rsync-location (dir)
  "Return DIR as an rsync location ending in a slash.
TRAMP paths become [USER@]HOST:PATH, so their method must be ssh-like."
  (let ((dir (file-name-as-directory dir)))
    (cond
     ((not (file-remote-p dir)) (expand-file-name dir))
     ((file-remote-p dir 'hop)
      (user-error "esync: multi-hop paths are not supported: %s" dir))
     (t
      (let ((user (file-remote-p dir 'user))
            (path (file-remote-p dir 'localname)))
        ;; rsync resolves relative remote paths against the login home,
        ;; but does not expand a literal "~" in every mode (e.g. with
        ;; --files-from and protected args), so drop the "~/" prefix.
        (format "%s%s:%s"
                (if user (concat user "@") "")
                (file-remote-p dir 'host)
                (if (string-prefix-p "~/" path)
                    (let ((rel (substring path 2)))
                      (if (string-empty-p rel) "./" rel))
                  path)))))))

(defun esync--rsync (args callback)
  "Run rsync with ARGS in the background, see `esync--run' for CALLBACK."
  (esync--run (cons esync-rsync-program args) callback))

(defun esync--files-from (paths)
  "Write PATHS to a temporary file for rsync --from0 --files-from."
  (let ((file (make-temp-file "esync-files-"))
        (coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (dolist (path paths)
        (insert path 0)))
    file))

(defun esync--rsync-unescape (name)
  "Undo rsync's \\#ooo escaping of control characters in NAME."
  (replace-regexp-in-string
   "\\\\#\\([0-7][0-7][0-7]\\)"
   (lambda (m) (string (string-to-number (substring m 2) 8)))
   name t t))

(defun esync--parse-listing (output)
  "Parse rsync --list-only OUTPUT into a table of path -> (SIZE MTIME).
Directories and special files are left out."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (line (split-string output "\n" t))
      (when (string-match
             "\\`\\([-l]\\)[^ ]* +\\([0-9,]+\\) \\([0-9/]+ [0-9:]+\\) \\(.+\\)\\'"
             line)
        (let ((type (match-string 1 line))
              (size (string-replace "," "" (match-string 2 line)))
              (mtime (match-string 3 line))
              (name (match-string 4 line)))
          (when (equal type "l")
            (setq name (replace-regexp-in-string " -> .*\\'" "" name)))
          (puthash (esync--rsync-unescape name) (list size mtime) table))))
    table))

(defun esync--set (paths)
  "Return a hash table with PATHS as keys, for fast membership tests."
  (let ((set (make-hash-table :test #'equal)))
    (dolist (path paths set)
      (puthash path t set))))

(defun esync--all-paths (&rest tables)
  "Return a hash table holding the keys of all TABLES."
  (let ((paths (make-hash-table :test #'equal)))
    (dolist (table tables paths)
      (maphash (lambda (path _) (puthash path t paths)) table))))

(defun esync--sync-state-file (local-loc remote-loc)
  "Return the snapshot file for the pair LOCAL-LOC and REMOTE-LOC."
  (expand-file-name (concat (md5 (concat local-loc "\0" remote-loc)) ".eld")
                    esync-sync-state-directory))

(defun esync--sync-read-state (file)
  "Read the snapshot FILE into a table of path -> (LOCAL-SIG . REMOTE-SIG)."
  (let ((table (make-hash-table :test #'equal)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (dolist (entry (plist-get (read (current-buffer)) :files))
          (puthash (car entry) (cdr entry) table))))
    table))

(defun esync--sync-write-state (file local-loc remote-loc table)
  "Write TABLE as the snapshot FILE for LOCAL-LOC and REMOTE-LOC."
  (make-directory (file-name-directory file) t)
  (let ((entries nil)
        (print-length nil)
        (print-level nil)
        (coding-system-for-write 'utf-8-unix))
    (maphash (lambda (path sigs) (push (cons path sigs) entries)) table)
    (with-temp-file file
      (prin1 (list :local local-loc :remote remote-loc :files entries)
             (current-buffer)))))

(defun esync--sync-plan (local remote base)
  "Compare the LOCAL and REMOTE listings against the BASE snapshot.
Return an alist mapping `push', `pull', `delete-local', `delete-remote'
and `conflict' to lists of paths."
  (let ((plan (list (list 'push) (list 'pull) (list 'delete-local)
                    (list 'delete-remote) (list 'conflict))))
    (maphash
     (lambda (path _)
       (let* ((l (gethash path local))
              (r (gethash path remote))
              (b (gethash path base))
              (action
               (cond
                ((and l r (equal l r)) nil)
                ((null b) (cond ((and l r) 'conflict) (l 'push) (r 'pull)))
                ((not (equal r (cdr b)))
                 (cond ((not (equal l (car b))) (and (or l r) 'conflict))
                       (r 'pull)
                       (t 'delete-local)))
                ((not (equal l (car b))) (if l 'push 'delete-remote)))))
         (when action
           (push path (alist-get action plan)))))
     (esync--all-paths local remote base))
    plan))

(defun esync--sync-sig-desc (sig)
  "Describe the file signature SIG for a conflict prompt."
  (if sig (cadr sig) "deleted"))

(defvar esync--sync-conflict-choice nil
  "Side chosen with L or R for the remaining conflicts of one sync.")

(defun esync--sync-resolve (path l r)
  "Return `local', `remote' or nil (skip) for PATH changed on both sides.
L and R are the local and remote signatures, nil when deleted."
  (pcase (or esync--sync-conflict-choice esync-sync-conflict-action)
    ('skip nil)
    ('local 'local)
    ('remote 'remote)
    ('newer (if (or (null r) (and l (string< (cadr r) (cadr l))))
                'local
              'remote))
    (_
     (let ((inhibit-quit nil))
       (pcase (car (read-multiple-choice
                    (format "esync: %s changed on both sides (local %s, remote %s)"
                            path (esync--sync-sig-desc l) (esync--sync-sig-desc r))
                    '((?l "local" "keep the local copy")
                      (?r "remote" "keep the remote copy")
                      (?L "all local" "keep the local copy of every remaining conflict")
                      (?R "all remote" "keep the remote copy of every remaining conflict")
                      (?s "skip" "leave both copies for now"))))
         (?l 'local)
         (?r 'remote)
         (?L (setq esync--sync-conflict-choice 'local))
         (?R (setq esync--sync-conflict-choice 'remote)))))))

(defun esync--sync-show-plan (root dest plan &optional append)
  "Display PLAN for syncing ROOT with DEST in the *esync-sync* buffer.
With APPEND non-nil, add it after the plans already shown."
  (with-current-buffer (get-buffer-create "*esync-sync*")
    (unless (derived-mode-p 'special-mode)
      (special-mode))
    (let ((inhibit-read-only t))
      (if append
          (goto-char (point-max))
        (erase-buffer))
      (insert (format "esync-sync  %s  <->  %s\n\n" root dest))
      (pcase-dolist (`(,key . ,label)
                     '((pull . "Pull (remote -> local)")
                       (push . "Push (local -> remote)")
                       (delete-local . "Delete locally")
                       (delete-remote . "Delete on remote")
                       (conflict . "Changed on both sides")))
        (when-let* ((paths (alist-get key plan)))
          (insert (format "%s: %d\n" label (length paths)))
          (dolist (path (sort (copy-sequence paths) #'string<))
            (insert "  " path "\n"))
          (insert "\n")))
      (goto-char (point-min)))
    (display-buffer (current-buffer))))

(defun esync--sync-transfer (paths from to excludes callback &optional delete)
  "Copy PATHS from rsync location FROM to TO, then call CALLBACK.
With DELETE non-nil, PATHS are instead missing from FROM and get deleted
from TO.  CALLBACK receives the same arguments as for `esync--rsync'."
  (if (null paths)
      (funcall callback t "")
    (let ((list-file (esync--files-from paths)))
      (esync--rsync (append '("-a" "--from0")
                            (and delete '("--delete-missing-args"))
                            (list (concat "--files-from=" list-file))
                            excludes (list from to))
                    (lambda (ok out)
                      (delete-file list-file)
                      (funcall callback ok out))))))

(defun esync--sync-differing (paths local-loc remote-loc callback)
  "Call CALLBACK with those PATHS whose contents differ between both sides."
  (if (null paths)
      (funcall callback t nil)
    (let ((list-file (esync--files-from paths)))
      (esync--rsync (list "-nc" "-8" "--from0" "--out-format=%n"
                          (concat "--files-from=" list-file)
                          local-loc remote-loc)
                    (lambda (ok out)
                      (delete-file list-file)
                      (funcall callback ok
                               (if ok
                                   (mapcar #'esync--rsync-unescape
                                           (split-string out "\n" t))
                                 out)))))))

(defconst esync--sync-all "*all destinations*"
  "Choice offered by `esync-sync' to sync with every destination.")

;;;###autoload
(defun esync-sync (&optional dry-run)
  "Synchronise the project with a destination in both directions.
Files changed on one side since the last sync are copied to the other,
deletions are propagated, and files changed on both sides are handled
according to `esync-sync-conflict-action'.

The destinations are `esync-sync-dest-dir', else `esync-dest-dir', else
read from the user.  With several destinations, choose one or all of
them; syncing all goes through them in order and then once more through
all but the last, so every destination ends up with every change.

With prefix argument DRY-RUN, only show what would be done."
  (interactive "P")
  (let* ((root (file-name-as-directory (esync--base-dir)))
         (dests (if esync-sync-dest-dir
                    (if (stringp esync-sync-dest-dir)
                        (list esync-sync-dest-dir)
                      esync-sync-dest-dir)
                  (esync--dest-dirs)))
         (targets
          (cond
           ((cdr dests)
            (let ((choice (completing-read "esync sync with: "
                                           (cons esync--sync-all dests) nil t)))
              (if (equal choice esync--sync-all) dests (list choice))))
           (dests dests)
           (t (list (read-directory-name
                     "esync sync with (e.g. /ssh:host:~/dir/): ")))))
         (excludes (mapcar (lambda (pat) (concat "--exclude=" pat))
                           (append esync-sync-excludes
                                   (esync--ignore-file-patterns root)))))
    (when (file-remote-p root)
      (user-error "esync: the project root must be local: %s" root))
    (when dry-run
      (with-current-buffer (get-buffer-create "*esync-sync*")
        (let ((inhibit-read-only t))
          (erase-buffer))))
    (esync--sync-chain root
                       (if (and (cdr targets) (not dry-run))
                           (append targets (butlast targets))
                         targets)
                       excludes dry-run)))

(defun esync--sync-chain (root dests excludes dry-run)
  "Sync ROOT with each of DESTS in turn, stopping at the first failure."
  (when dests
    (esync--sync-one
     root (car dests) excludes dry-run
     (lambda (ok)
       (if ok
           (esync--sync-chain root (cdr dests) excludes dry-run)
         (when (cdr dests)
           (message "esync: stopped before syncing %s"
                    (string-join (delete-dups (copy-sequence (cdr dests))) ", "))))))))

(defun esync--sync-one (root dest excludes dry-run done)
  "Sync ROOT with DEST, then call DONE with non-nil on success.
EXCLUDES are rsync arguments; DRY-RUN only shows the plan."
  (let* ((local-loc (esync--rsync-location root))
         (remote-loc (esync--rsync-location dest))
         (state-file (esync--sync-state-file local-loc remote-loc))
         (list-args (append '("-a" "-8" "--list-only") excludes)))
    (message "esync: scanning %s and %s..." root dest)
    (esync--rsync
     (append list-args (list local-loc))
     (lambda (ok out)
       (if (not ok)
           (esync--sync-fail done "listing %s\n  %s" root out)
         (let ((local (esync--parse-listing out)))
           (esync--rsync
            (append list-args (list remote-loc))
            (lambda (ok out)
              (if (not ok)
                  (esync--sync-fail done "listing %s\n  %s" dest out)
                (let ((remote (esync--parse-listing out))
                      (base (esync--sync-read-state state-file)))
                  (if (> (hash-table-count base) 0)
                      (esync--sync-continue
                       root dest local-loc remote-loc state-file excludes
                       dry-run local remote base done)
                    ;; First sync of this pair: fall back to git.
                    (esync--git-base
                     root dest local remote
                     (lambda (base)
                       (esync--sync-continue
                        root dest local-loc remote-loc state-file excludes
                        dry-run local remote base done))))))))))))))

(defun esync--sync-fail (done format-string &rest args)
  "Report a failed sync with FORMAT-STRING and ARGS, then call DONE with nil."
  (message "esync: FAILED %s" (apply #'format format-string args))
  (funcall done nil))

(defun esync--sync-continue (root dest local-loc remote-loc state-file
                                  excludes dry-run local remote base done)
  "Plan the sync of ROOT with DEST from the LOCAL and REMOTE listings.
BASE is the snapshot to compare against.  LOCAL-LOC, REMOTE-LOC,
STATE-FILE, EXCLUDES, DRY-RUN and DONE are as in `esync--sync-one'."
  (let* ((plan (esync--sync-plan local remote base))
         (candidates (cl-remove-if-not
                      (lambda (path) (and (gethash path local) (gethash path remote)))
                      (alist-get 'conflict plan))))
    ;; Files touched on both sides may still have identical contents.
    (esync--sync-differing
     candidates local-loc remote-loc
     (lambda (ok differing)
       (if (not ok)
           (esync--sync-fail done "comparing contents\n  %s" differing)
         (let ((same (esync--set candidates)))
           (dolist (path differing)
             (remhash path same))
           (setf (alist-get 'conflict plan)
                 (cl-remove-if (lambda (path) (gethash path same))
                               (alist-get 'conflict plan))))
         (if dry-run
             (progn
               (esync--sync-show-plan root dest plan t)
               (message "esync: dry run, nothing changed")
               (funcall done t))
           (run-at-time
            0 nil #'esync--sync-apply
            root dest local-loc remote-loc state-file excludes
            local remote base plan done)))))))

(defun esync--sync-apply (root dest local-loc remote-loc state-file excludes
                               local remote base plan done)
  "Resolve conflicts in PLAN, confirm, and run it.
The arguments are as passed to `esync--sync-continue'."
  (let ((skipped nil)
        (esync--sync-conflict-choice nil))
    (dolist (path (alist-get 'conflict plan))
      (let ((l (gethash path local))
            (r (gethash path remote)))
        (pcase (esync--sync-resolve path l r)
          ('local (push path (alist-get (if l 'push 'delete-remote) plan)))
          ('remote (push path (alist-get (if r 'pull 'delete-local) plan)))
          (_ (push path skipped)))))
    (let* ((pulls (alist-get 'pull plan))
           (pushes (alist-get 'push plan))
           (del-local (alist-get 'delete-local plan))
           (del-remote (alist-get 'delete-remote plan))
           (dirty (cl-loop for path in (append pulls del-local)
                           for buf = (find-buffer-visiting (expand-file-name path root))
                           when (and buf (buffer-modified-p buf))
                           collect (buffer-name buf))))
      (cond
       (dirty
        (message "esync: sync cancelled, save or revert first: %s"
                 (string-join dirty ", "))
        (funcall done nil))
       ((and esync-sync-confirm-deletions
             (or del-local del-remote)
             (progn
               (esync--sync-show-plan root dest plan)
               (not (yes-or-no-p
                     (format "esync: delete %d local and %d files on %s? "
                             (length del-local) (length del-remote) dest)))))
        (message "esync: sync cancelled")
        (funcall done nil))
       (t
        (esync--sync-transfer
         pulls remote-loc local-loc excludes
         (lambda (ok out)
           (if (not ok)
               (esync--sync-fail done "pulling from %s\n  %s" dest out)
             (esync--sync-transfer
              pushes local-loc remote-loc excludes
              (lambda (ok out)
                (if (not ok)
                    (esync--sync-fail done "pushing to %s\n  %s" dest out)
                  (esync--sync-transfer
                   del-remote local-loc remote-loc excludes
                   (lambda (ok out)
                     (if (not ok)
                         (esync--sync-fail done "deleting on %s\n  %s" dest out)
                       (dolist (path del-local)
                         (delete-file (expand-file-name path root) t))
                       (esync--sync-write-state
                        state-file local-loc remote-loc
                        (esync--sync-new-state local remote base plan skipped))
                       (dolist (path pulls)
                         (esync--revert-buffer (expand-file-name path root)))
                       (message "esync: synced %s <-> %s: %d pulled, %d pushed, %d deleted%s"
                                root dest (length pulls) (length pushes)
                                (+ (length del-local) (length del-remote))
                                (if skipped
                                    (format ", %d conflicts skipped: %s"
                                            (length skipped)
                                            (string-join skipped ", "))
                                  ""))
                       (funcall done t)))
                   t))))))))))))

;;;; Git base for a first sync

(defconst esync--git-separator "--esync--"
  "Separator between the file lists printed by `esync--git-command'.")

(defconst esync--git-command
  (concat "git rev-parse HEAD && git ls-files -z && printf '\\0"
          esync--git-separator
          "\\0' && git diff --name-only -z --no-renames --relative HEAD")
  "Shell command printing HEAD, the tracked files and the files changed since HEAD.")

(defun esync--run (command callback)
  "Run COMMAND, a list of program and arguments, in the background.
CALLBACK receives non-nil on success and the output: standard output on
success, error output (or the exit status) on failure."
  (let ((out (generate-new-buffer " *esync-process*"))
        (err (generate-new-buffer " *esync-process-err*")))
    (make-process
     :name "esync"
     :command command
     :buffer out
     :stderr err
     :coding 'utf-8
     :connection-type 'pipe
     :noquery t
     :sentinel
     (lambda (proc _event)
       (unless (process-live-p proc)
         (let* ((status (process-exit-status proc))
                (ok (zerop status))
                (text (if ok
                          (with-current-buffer out (buffer-string))
                        (let ((msg (string-trim
                                    (with-current-buffer err (buffer-string)))))
                          (if (string-empty-p msg)
                              (format "%s exited with status %d" (car command) status)
                            msg)))))
           (kill-buffer out)
           (kill-buffer err)
           (funcall callback ok text)))))))

(defun esync--git-state (dir callback)
  "Read the git state of DIR, which may be an ssh-style TRAMP path.
Call CALLBACK with nil when DIR is not in a git repository, else with
a plist (:head COMMIT :tracked TABLE :changed TABLE) whose paths are
relative to DIR."
  (let* ((dir (file-name-as-directory dir))
         (host (file-remote-p dir 'host))
         (path (if host (file-remote-p dir 'localname) (expand-file-name dir)))
         (cd (concat "cd "
                     (if (string-prefix-p "~/" path)
                         (concat "~/" (shell-quote-argument (substring path 2)))
                       (shell-quote-argument path))
                     " && " esync--git-command))
         (user (and host (file-remote-p dir 'user))))
    (esync--run
     (if host
         (list "ssh" (concat (if user (concat user "@") "") host) cd)
       (list shell-file-name shell-command-switch cd))
     (lambda (ok out)
       (funcall
        callback
        (when-let* ((ok ok)
                    (newline (string-search "\n" out))
                    (sep (string-search (concat "\0" esync--git-separator "\0") out)))
          (list :head (substring out 0 newline)
                :tracked (esync--set (split-string (substring out (1+ newline) sep) "\0" t))
                :changed (esync--set
                          (split-string
                           (substring out (+ sep (length esync--git-separator) 2))
                           "\0" t)))))))))

(defun esync--git-base (root dest local remote callback)
  "Call CALLBACK with a snapshot of ROOT and DEST derived from git.
When both are git checkouts of the same commit, that commit stands in
for the last sync: a tracked file counts as changed on a side only if
git reports it changed there.  Otherwise CALLBACK gets an empty
snapshot.  LOCAL and REMOTE are the current listings."
  (esync--git-state
   root
   (lambda (lgit)
     (if (not lgit)
         (funcall callback (make-hash-table :test #'equal))
       (esync--git-state
        dest
        (lambda (rgit)
          (let ((base (make-hash-table :test #'equal)))
            (if (not (and rgit (equal (plist-get lgit :head) (plist-get rgit :head))))
                (message "esync: no common git commit, first sync compares contents")
              (message "esync: first sync, using git commit %s as the common base"
                       (substring (plist-get lgit :head) 0 7))
              (let ((lchanged (plist-get lgit :changed))
                    (rchanged (plist-get rgit :changed)))
                (maphash
                 (lambda (path _)
                   (puthash path
                            (cons (if (gethash path lchanged) 'changed
                                    (gethash path local))
                                  (if (gethash path rchanged) 'changed
                                    (gethash path remote)))
                            base))
                 (esync--all-paths (plist-get lgit :tracked) lchanged
                                   (plist-get rgit :tracked) rchanged))))
            (funcall callback base))))))))

(defun esync--sync-new-state (local remote base plan skipped)
  "Return the snapshot after running PLAN on the LOCAL and REMOTE listings.
Paths in SKIPPED keep their entry from BASE, so they are reported as
conflicts again next time."
  (let ((state (make-hash-table :test #'equal))
        (skipped (esync--set skipped))
        (pushes (esync--set (alist-get 'push plan)))
        (pulls (esync--set (alist-get 'pull plan)))
        (del-local (esync--set (alist-get 'delete-local plan)))
        (del-remote (esync--set (alist-get 'delete-remote plan))))
    (maphash
     (lambda (path _)
       (if (gethash path skipped)
           (when-let* ((b (gethash path base)))
             (puthash path b state))
         (let ((l (gethash path local))
               (r (gethash path remote)))
           (cond
            ((gethash path pushes) (setq r l))
            ((gethash path pulls) (setq l r))
            ((gethash path del-local) (setq l nil))
            ((gethash path del-remote) (setq r nil)))
           (when (or l r)
             (puthash path (cons l r) state)))))
     (esync--all-paths local remote base))
    state))

;;;; Minor mode

;;;###autoload
(defun turn-on-esync ()
  "Turn on `esync-mode' in the current buffer."
  (esync--update-lighter (esync--available))
  (esync-mode 1))

;;;###autoload
(define-minor-mode esync-mode
  "Minor mode for automatic deployment/synchronisation on save."
  :group 'esync
  :lighter esync-lighter
  (if esync-mode
      (progn
        (add-hook 'before-save-hook #'esync--hook-before-save nil t)
        (add-hook 'after-save-hook #'esync--hook-after-save nil t))
    (remove-hook 'before-save-hook #'esync--hook-before-save t)
    (remove-hook 'after-save-hook #'esync--hook-after-save t)))

;;;###autoload
(define-globalized-minor-mode global-esync-mode esync-mode
  turn-on-esync
  :group 'esync
  :require 'esync)

(provide 'esync)
;;; esync.el ends here
