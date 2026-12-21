;;; init.el --- Emacs init -*- lexical-binding: t; -*-

;; -----------------------------------------------------------------------------

(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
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
(setq elpaca-queue-limit 10)
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; Set before setting up use-package via Elpaca
(setq use-package-enable-imenu-support t
      use-package-always-ensure t)

(elpaca elpaca-use-package
  ;; Enable use-package :ensure support for Elpaca.
  (elpaca-use-package-mode))

(add-to-list 'load-path (expand-file-name "user/" user-emacs-directory))

;; Disabled for now due to issues with HEAD or so
;; (setq elpaca-lock-file (expand-file-name "lock.el" user-emacs-directory))

(defun my/elpaca-save-lock-file ()
  "Write the elpaca lock file to `elpaca-lock-file' without prompting."
  (interactive)
  (elpaca-write-lock-file elpaca-lock-file))

(use-package compile-angel
  :ensure t
  :demand t
  :config
  ;; Set `compile-angel-verbose' to nil to disable compile-angel messages.
  ;; (When set to nil, compile-angel won't show which file is being compiled.)
  (setq compile-angel-verbose t)

  ;; Uncomment the line below to compile automatically when an Elisp file is saved
  ;; (add-hook 'emacs-lisp-mode-hook #'compile-angel-on-save-local-mode)

  ;; The following directive prevents compile-angel from compiling your init
  ;; files. If you choose to remove this push to `compile-angel-excluded-files'
  ;; and compile your pre/post-init files, ensure you understand the
  ;; implications and thoroughly test your code. For example, if you're using
  ;; the `use-package' macro, you'll need to explicitly add:
  ;; (eval-when-compile (require 'use-package))
  ;; at the top of your init file.
  (push "/init.el" compile-angel-excluded-files)
  (push "/early-init.el" compile-angel-excluded-files)

  (push "^/Applications/Emacs\\.app/Contents/Resources/lisp/.*\\.el\\(\\.gz\\)?$"
        compile-angel-excluded-files-regexps)

  ;; A global mode that compiles .el files before they are loaded
  ;; using `load' or `require'.
  (compile-angel-on-load-mode 1))

(use-package emacs
  :ensure nil
  :custom
  ;; Support opening new minibuffers from inside existing minibuffers.
  (enable-recursive-minibuffers t)
  ;; Hide commands in M-x which do not work in the current mode.  Vertico
  ;; commands are hidden in normal buffers. This setting is useful beyond
  ;; Vertico.
  (read-extended-command-predicate #'command-completion-default-include-p)
  ;; Enable indentation+completion using the TAB key.
  ;; `completion-at-point' is often bound to M-TAB.
  (tab-always-indent 'complete)
  (package-install-upgrade-built-in t)
  (ad-redefinition-action 'accept)
  (comment-auto-fill-only-comments t)
  :hook
  (prog-mode . auto-fill-mode)
  :init
  (when (>= emacs-major-version 31)
    (setq kill-region-dwim 'emacs-word))
  (context-menu-mode)
  ;; Do not allow the cursor in the minibuffer prompt
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)
  (defun my/save-package-versions-to-file ()
    "Save list of installed packages and versions."
    (interactive)
    (with-temp-buffer  ;; Create a temporary buffer that will be discarded when done
      (package-initialize)  ;; Make sure packages are initialized
      (insert (format ";; Generated: %s. DO NOT EDIT.\n\n" (format-time-string "%Y-%m-%d %H:%M:%S")))  ;; Add timestamp at the top
      (let ((packages (sort (mapcar #'car package-alist) #'string<)))  ;; Get sorted list of package names
        (dolist (pkg packages)  ;; Loop through each package
          (let* ((pkg-desc (cadr (assq pkg package-alist)))  ;; Get package descriptor
                 (version (package-version-join (package-desc-version pkg-desc))))  ;; Extract and format version
            (insert (format ";; %s: %s\n" pkg version)))))  ;; Format and insert package info
      (write-file package-lock-file))))  ;; Write buffer contents to the specified file

;; The default read-process-output-max of 4096 bytes may inhibit performance to
;; some degree, also.
(setq read-process-output-max (* 4 1024 1024)) ;; 4mb

;; Store custom-file separately, don't freak out when it's not found
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file 'noerror)

(use-package try
  :demand t)

(use-package helpful
  :bind
  (("C-S-h f" . helpful-callable)
   ("C-S-h F" . helpful-function)
   ("C-S-h v" . helpful-variable)
   ("C-S-h k" . helpful-key)
   ("C-S-h x" . helpful-command)
   ("C-S-h d" . helpful-at-point)))

(with-current-buffer "*Messages*"
  (setq-local scroll-conservatively 101))

;; https://emacs.stackexchange.com/a/64551
(defun my/ad-timestamp-message (FORMAT-STRING &rest args)
  "Advice to run before `message' that prepends a timestamp to each message.
        Activate this advice with:
          (advice-add 'message :before 'my/ad-timestamp-message)
        Deactivate this advice with:
          (advice-remove 'message 'my/ad-timestamp-message)"
  (if message-log-max
      (let ((deactivate-mark nil)
            (inhibit-read-only t))
        (with-current-buffer "*Messages*"
          (save-excursion
            (goto-char (point-max))
            (if (not (bolp))
                (newline))
            (insert (format-time-string "[%F %T.%3N] ")))))))

(advice-add 'message :before 'my/ad-timestamp-message)

;;; Common

(use-package ht :ensure t :demand t)
(use-package dash :ensure t :demand t)
(use-package loop :ensure t :demand t)
(use-package s :ensure t :demand t)
(use-package crux :ensure t :demand t)
(use-package async
  :ensure t :demand t
  :commands (async-start))
(use-package load-relative :ensure t :demand t)
(use-package f :ensure t :demand t)

(defmacro after-packages (packages &rest body)
  "Execute BODY after all PACKAGES are loaded.
PACKAGES should be a list of package names as symbols."
  (declare (indent 1))
  (if (null packages)
      `(progn ,@body)
    (let ((result `(progn ,@body)))
      (dolist (pkg (reverse packages))
        (setq result `(with-eval-after-load ',pkg ,result)))
      result)))

;;; OS

(setq confirm-kill-emacs nil)
(setq confirm-kill-processes nil)

(setq auth-sources '("~/.authinfo"))

;; Tidy up .emacs.d mess
(use-package no-littering :ensure t :demand t)

(use-package transient
  :ensure t
  :demand t
  :custom
  ;; Use the full main area above bottom side panels, not a slot
  ;; beside them.
  (transient-display-buffer-action
   '(display-buffer-in-direction
     (direction . bottom)
     (window . main)
     (dedicated . t)
     (inhibit-same-window . t))))

(use-package savehist
  :ensure nil
  :demand t
  :config
  (setq history-length 1000)
  (setq savehist-autosave-interval 60)
  (setq savehist-additional-variables
        '(search-ring                ; Search history
          regexp-search-ring         ; Regexp search history
          extended-command-history   ; M-x history
          mark-ring                  ; Marks
          global-mark-ring           ; Global marks
          shell-command-history      ; Shell command history
          register-alist             ; Registers
          file-name-history          ; Minibuffer file name history
          tablist-named-filter
          evil-jumps-history))
  (savehist-mode +1))

;; Disabling suspend-frame binding
;; Very annoying binding, lets get rid of it.
;; https://github.com/shfx/emacs.d/blob/8715ced2c49ba2f693ad965f2c0b4c1b44c829c8/README.org#disabling-suspend-frame-binding
(global-unset-key (kbd "C-z"))

;; macOS

(setq delete-by-moving-to-trash t)
(if (eq system-type 'darwin)
    (setq trash-directory "~/.Trash"))

;; https://emacs.stackexchange.com/a/41767
;; Alternative to try: https://superuser.com/questions/125569/how-to-fix-emacs-popup-dialogs-on-mac-os-x
(setq use-dialog-box nil)

(defun my/reveal-in-finder ()
  "Show the current file or the Dired file at point in Finder."
  (interactive)
  (call-process "open" nil 0 nil "-R"
                (or (and (derived-mode-p 'dired-mode)
                         (dired-get-filename nil t))
                    buffer-file-name
                    default-directory)))

(use-package exec-path-from-shell
  :ensure t :demand t
  :init
  (setq exec-path-from-shell-debug t)
  (setq exec-path-from-shell-shell-name "/opt/homebrew/bin/fish")
  (setq exec-path-from-shell-arguments nil)
  (setq exec-path-from-shell-variables '("PATH" "MANPATH"))
  :if (or (daemonp) (memq window-system '(mac ns)))
  :config
  (exec-path-from-shell-initialize)
  ;; fish neither adds nor removes duplicate `PATH` entries, so one that
  ;; has been inherited once survives every restart.
  ;;
  ;; Drop them where `PATH` is last rewritten, so ordering doesn't
  ;; matter.
  (setenv "PATH" (string-join (delete-dups (split-string (getenv "PATH") ":")) ":"))
  (setq exec-path (delete-dups exec-path)))

;; Manually ensure Homebrew paths are available
(when (and (or (daemonp) (memq window-system '(mac ns)))
           (file-directory-p "/opt/homebrew/bin"))
  (dolist (dir '("/opt/homebrew/bin" "/opt/homebrew/sbin"))
    (add-to-list 'exec-path dir t)
    (unless (member dir (split-string (getenv "PATH") ":"))
      (setenv "PATH" (concat dir ":" (getenv "PATH"))))))

;; https://www.blogbyben.com/2022/05/gotcha-emacs-on-mac-os-too-many-files.html
(defun my/file-notify-rm-all-watches ()
  "Remove all existing file notification watches from Emacs."
  (interactive)
  (maphash
   (lambda (key _value)
     (file-notify-rm-watch key))
   file-notify-descriptors))

;; https://mise.jdx.dev/ide-integration.html
;; CLI tools installed by Mise
;; See: https://www.emacswiki.org/emacs/ExecPath
(let ((mise-shims (expand-file-name "~/.local/share/mise/shims")))
  (setenv "PATH" (concat (getenv "PATH") ":" mise-shims))
  (setq exec-path (append exec-path (list mise-shims))))

;;; Project

(use-package vc-git :ensure nil :demand t)

(use-package vc
  :ensure nil
  :custom
  (vc-async-checkin t)
  (vc-display-failed-async-commands t)
  (auto-revert-check-vc-info nil)
  :config
  (require 'autorevert)
  (vc-auto-revert-mode 1)
  (when (>= emacs-major-version 31)
    (setq vc-dir-hide-up-to-date-on-revert t)
    (setq vc-allow-rewriting-published-history t)))

(use-package project
  :ensure nil
  :after (consult vc-git transient)
  :init
  (setq project-prune-zombie-projects '((always . always)))
  (setq project-vc-extra-root-markers '(;; Org
                                        "TODO.org"
                                        ;; Clojure(Script)
                                        "project.clj" "deps.edn"
                                        ;; Jujutsu
                                        ".jj"
                                        ;; Flix
                                        "flix.toml"))
  :config
  (add-to-list 'project-vc-ignores "tmp/")
  (add-to-list 'project-vc-ignores ".jj")
  (add-to-list 'project-vc-ignores ".cache/")
  (add-to-list 'project-vc-ignores ".build/")
  (add-to-list 'project-vc-ignores "target/")
  (defun my/project-todo ()
    "Visit the todo file for the current project."
    (interactive)
    (if-let* ((root (when-let* ((p (project-current))) (project-root p))))
        (find-file (expand-file-name "TODO.org" root))
      (user-error "[Project] Not in a project")))
  (defun my/project-find-file-all ()
    "Project find-file including hidden and gitignored files."
    (interactive)
    (let* ((root (project-root (project-current t)))
           (default-directory root)
           (consult-fd-args (if (stringp consult-fd-args)
                                (concat consult-fd-args " --hidden --no-ignore")
                              (append consult-fd-args '("--hidden --no-ignore")))))
      (consult-fd root)))
  (defun my/project-find-file-here ()
    "Project find-file from the current buffer's directory and deeper."
    (interactive)
    (consult-fd default-directory))
  (defun my/project-search-here ()
    "Project ripgrep from the current buffer's directory and deeper."
    (interactive)
    (consult-ripgrep default-directory))
  (defun my/project-search-all ()
    "Project ripgrep including hidden and gitignored files.
Useful .git files (config, hooks/, COMMIT_EDITMSG) are searchable, but
noisy internals (objects/, rr-cache/, logs/, modules/, lfs/) are skipped."
    (interactive)
    (let* ((root (project-root (project-current t)))
           (default-directory root)
           (extra (concat " --hidden --no-ignore"
                          " --glob !.git/objects/"
                          " --glob !.git/rr-cache/"
                          " --glob !.git/logs/"
                          " --glob !.git/modules/"
                          " --glob !.git/lfs/"))
           (consult-ripgrep-args (if (stringp consult-ripgrep-args)
                                     (concat consult-ripgrep-args extra)
                                   (append consult-ripgrep-args (list extra)))))
      (consult-ripgrep root)))
  (setq src-dir (expand-file-name "~/src/"))
  (setq forges-dirs '("github.com" "gitlab.com"))
  (defconst my/project-forges '("github.com" "gitlab.com")
    "Forge subdirectories of ~/src scanned by `my/auto-discover-projects'.")

  (defun my/project--subdirs (dir)
    "Return DIR's immediate non-dotted subdirectories as absolute paths.
Return nil when DIR is not an existing directory.  Reads the filesystem."
    (and (file-directory-p dir)
         (seq-filter #'file-directory-p
                     (directory-files dir t "\\`[^.]" t))))

  (defun my/project--git-tree-p (dir)
    "Return non-nil when DIR is a git working tree (has a .git entry).
Reads the filesystem."
    (file-exists-p (expand-file-name ".git" dir)))

  (defun my/project--scan-roots ()
    "Return project roots under ~/src/<forge>/*/* and each repo's .worktrees/*.
Roots are abbreviated directory names with a trailing slash.  Globs the
known layout rather than walking the tree, so it is fast.  Reads the
filesystem; performs no other side effects."
    (let* ((forges (mapcar (lambda (f)
                             (file-name-as-directory (expand-file-name f "~/src/")))
                           my/project-forges))
           (repos (seq-filter
                   #'my/project--git-tree-p
                   (seq-mapcat (lambda (forge)
                                 (seq-mapcat #'my/project--subdirs
                                             (my/project--subdirs forge)))
                               forges)))
           (worktrees (seq-mapcat
                       (lambda (repo)
                         (my/project--subdirs (expand-file-name ".worktrees" repo)))
                       repos)))
      (seq-uniq
       (mapcar (lambda (d) (file-name-as-directory (abbreviate-file-name d)))
               (append repos worktrees)))))

  (defun my/project--classify (desired known forge-prefixes)
    "Classify project roots for the discovery command.
Return a cons (TO-ADD . STALE).  TO-ADD is DESIRED minus KNOWN.  STALE is
KNOWN roots that start with one of FORGE-PREFIXES yet are absent from
DESIRED.  All arguments are plain strings, so this is pure."
    (declare (pure t) (side-effect-free t))
    (cons (seq-difference desired known #'string=)
          (seq-remove (lambda (root) (member root desired))
                      (seq-filter (lambda (root)
                                    (seq-some (lambda (prefix)
                                                (string-prefix-p prefix root))
                                              forge-prefixes))
                                  known))))

  (defun my/auto-discover-projects (&optional prune)
    "Add projects under ~/src/<forge>/*/* and each repo's .worktrees/*.
With a prefix argument PRUNE, also ask (y/n per project) to forget known
projects under those forges that the scan no longer finds.  Pruning never
touches projects outside ~/src/<forge>, and a plain run only adds."
    (interactive "P")
    (require 'project)
    (project--ensure-read-project-list)
    (let* ((forge-prefixes
            (mapcar (lambda (f)
                      (file-name-as-directory
                       (abbreviate-file-name (expand-file-name f "~/src/"))))
                    my/project-forges))
           (known (mapcar #'car project--list))
           (classified (my/project--classify (my/project--scan-roots)
                                             known forge-prefixes))
           (to-add (car classified))
           (stale (and prune (cdr classified)))
           (to-remove (seq-filter (lambda (root)
                                    (y-or-n-p (format "Forget stale project %s? " root)))
                                  stale)))
      (dolist (root to-add)
        (push (list root) project--list))
      (when to-remove
        (setq project--list
              (seq-remove (lambda (entry) (member (car entry) to-remove))
                          project--list)))
      (when (or to-add to-remove)
        (project--write-project-list))
      (message "Projects → +%d added, -%d removed, %d total%s"
               (length to-add) (length to-remove) (length project--list)
               (if prune "" "  (C-u to prune stale)"))))
  (defun my/copy-project-root ()
    "Select from known projects and yank the root path to the kill ring."
    (interactive)
    (let* ((roots (project-known-project-roots))
           (chosen (completing-read "Copy project root: " roots nil t)))
      (kill-new chosen)
      (message "Yanked: %s" chosen)))
  (defun my/copy-project-root-current ()
    "Yank the current project's root path to the kill ring."
    (interactive)
    (let ((root (project-root (project-current t))))
      (kill-new root)
      (message "Yanked: %s" root)))
  (defun my/goto-project-tab ()
    "Prompt for an existing project tab, with its group in an aligned column.
Tabs whose agent shell is awaiting input sort first and are
highlighted, so the ones needing attention are easiest to reach."
    (interactive)
    (let* ((tabs (seq-filter (lambda (tab) (memq (car tab) '(tab current-tab)))
                             (tab-bar-tabs)))
           (numbered (seq-map-indexed (lambda (tab index) (cons tab (1+ index)))
                                      tabs))
           ;; A stable sort, so awaiting tabs bubble to the top while
           ;; everything else keeps its tab-bar order beneath them.
           (ordered (sort numbered
                          (lambda (a b)
                            (and (my/tab-bar-tab-awaiting-input-p (car a))
                                 (not (my/tab-bar-tab-awaiting-input-p (car b)))))))
           (candidates
            (mapcar
             (lambda (pair)
               (let* ((tab (car pair))
                      (number (cdr pair))
                      (name (format "%d: %s" number (alist-get 'name (cdr tab)))))
                 (when (my/tab-bar-tab-awaiting-input-p tab)
                   (add-face-text-property 0 (length name)
                                            'my/tab-bar-tab-awaiting-input nil name))
                 (cons name number)))
             ordered))
           (column (+ 2 (apply #'max 0 (mapcar (lambda (pair) (string-width (car pair)))
                                               candidates))))
           (affixate
            (lambda (names)
              (mapcar
               (lambda (name)
                 (list name ""
                       (or (when-let* ((number (cdr (assoc-string name candidates)))
                                       (group (funcall tab-bar-tab-group-function
                                                       (nth (1- number) tabs))))
                             (concat (propertize " " 'display `(space :align-to (+ left ,column)))
                                     (my/project-tab-group-label (list group))))
                           "")))
               names)))
           ;; Native completion metadata keeps annotations separate from the
           ;; selectable names and preserves attention order in any frontend.
           ;; A distinct category avoids Marginalia's built-in tab annotator.
           (table (lambda (string predicate action)
                    (if (eq action 'metadata)
                        `(metadata
                          (category . project-tab)
                          (display-sort-function . identity)
                          (cycle-sort-function . identity)
                          (affixation-function . ,affixate))
                      (complete-with-action action candidates string predicate))))
           (choice (completing-read "Goto project: " table nil t)))
      (tab-bar-select-tab (cdr (assoc-string choice candidates)))))
  (defun my/project-git-head (directory)
    "Return DIRECTORY's Git branch, or its short revision when detached.
Read Git metadata directly so annotating the project picker does not spawn a
synchronous Git process for every candidate."
    ;; Completion annotation runs synchronously across every
    ;; candidate. Avoid turning a local convenience into TRAMP
    ;; traffic, and ignore both stale project entries and project.el's
    ;; synthetic "choose a dir" candidate.
    (condition-case nil
        (unless (or (file-remote-p directory)
                    (not (file-directory-p directory)))
          (when-let* ((root (locate-dominating-file directory ".git"))
                      (dot-git (expand-file-name ".git" root))
                      (git-dir
                       (cond
                        ((file-directory-p dot-git) dot-git)
                        ;; Worktrees and submodules use a small .git
                        ;; file that points elsewhere. Following it
                        ;; keeps this on the fast file-reading path
                        ;; instead of falling back to a Git process
                        ;; for precisely the projects used most.
                        ((file-regular-p dot-git)
                         (with-temp-buffer
                           (insert-file-contents-literally dot-git)
                           (when (re-search-forward
                                  "\\`gitdir: \\(.+\\)\\s-*\\'" nil t)
                             (expand-file-name (match-string 1) root))))))
                      (head-file (expand-file-name "HEAD" git-dir))
                      (_ (file-readable-p head-file))
                      (head
                       (with-temp-buffer
                         (insert-file-contents-literally head-file)
                         (string-trim (buffer-string)))))
            (if (string-match "\\`ref: refs/heads/\\(.+\\)\\'" head)
                (match-string 1 head)
              ;; A detached checkout has no useful branch name, but
              ;; its short commit still distinguishes worktrees in the
              ;; project list.
              (when (string-match-p "\\`[[:xdigit:]]\\{8,\\}\\'" head)
                (format "detached@%s" (substring head 0 8))))))
      ;; A broken repository should lose only its annotation, never
      ;; the whole project picker.
      (error nil)))
  (defun my/project-tab-groups ()
    "Index open tabs' groups by known project root in the current frame.
Match visible buffers to their longest known project ancestor, so nested
worktrees stay distinct. Use only in-memory paths; skip remote directories."
    (let* ((roots (sort
                   (delq nil
                         (mapcar (lambda (root)
                                   (unless (file-remote-p root)
                                     (file-name-as-directory (expand-file-name root))))
                                 (project-known-project-roots)))
                   (lambda (a b) (> (length a) (length b)))))
           (groups (make-hash-table :test #'equal)))
      (dolist (tab (tab-bar-tabs))
        (when-let* ((group (funcall tab-bar-tab-group-function tab)))
          (dolist (buffer (my/tab-bar-tab-buffers tab))
            (let ((buffer (if (bufferp buffer) buffer (get-buffer buffer))))
              (when (buffer-live-p buffer)
                (let ((directory (buffer-local-value 'default-directory buffer)))
                  (unless (file-remote-p directory)
                    (when-let* ((root (seq-find
                                       (lambda (root)
                                         (string-prefix-p root (expand-file-name directory)))
                                       roots)))
                      (unless (member group (gethash root groups))
                        (puthash root (append (gethash root groups) (list group)) groups))))))))))
      groups))

  (defun my/project-tab-group-label (groups)
    "Format GROUPS with display-only icons and agent attention colouring."
    (mapconcat
     (lambda (group)
       (let* ((icon (alist-get group my/tab-group-icons nil nil #'equal))
              (label (if icon (concat icon " " group) group)))
         (propertize label 'face
                     (if (my/tab-group-awaiting-input-p group)
                         'my/tab-bar-tab-awaiting-input
                       'marginalia-documentation))))
     groups ", "))

  (defun my/project-switch-project ()
    "Switch projects, annotating their current HEAD and open tab groups."
    (interactive)
    (let* ((heads (make-hash-table :test #'equal))
           (groups (my/project-tab-groups))
           (missing (make-symbol "missing"))
           (annotate
            (lambda (candidate)
              (let ((head (gethash candidate heads missing))
                    (group-label
                     (unless (file-remote-p candidate)
                       (my/project-tab-group-label
                        (gethash (file-name-as-directory (expand-file-name candidate)) groups)))))
                (when (eq head missing)
                  (setq head (my/project-git-head candidate))
                  (puthash candidate head heads))
                (when (or head (and group-label (not (string-empty-p group-label))))
                  (marginalia--fields
                   (head :truncate 32 :face 'marginalia-documentation)
                   (group-label :truncate 1.0))))))
           (completion-extra-properties
            `(:annotation-function ,annotate))
           ;; Marginalia normally replaces the completion table's
           ;; annotation with file metadata. Give it our annotator for
           ;; this invocation.
           (marginalia-annotators
            (when (boundp 'marginalia-annotators)
              (cons (list 'project-file annotate)
                    (symbol-value 'marginalia-annotators)))))
      (call-interactively #'project-switch-project)))
  (transient-define-prefix project-transient-menu ()
    "Project command menu."
    [["Navigation"
      ("b" "Buffers" consult-project-buffer)
      ("l" "Line" consult-line)
      ("d" "Dirs" project-dired)
      ("i" "Sibling file" find-sibling-file)
      ("w" "Matching worktree buf" project-find-matching-buffer)]
     ["Search"
      ("s" "Search" consult-ripgrep)
      ("S" "Search (all)" my/project-search-all)
      ("." "Search (here)" my/project-search-here)
      ("f" "Files" project-find-file)
      ("F" "Files (all)" my/project-find-file-all)
      ("," "Files (here)" my/project-find-file-here)]
     ["Execution"
      ("r" "Run" project-run)
      ("c" "Compile" project-compile)
      ("T" "Terminal(s)" my/ghostel-project-terminal)
      ("G" "New terminal" (lambda () (interactive) (ghostel-project '-)))]
     ["Management"
      ("t" "New tab" tab-new)
      ("C" "Close tab" tab-close)
      ("n" "Rename tab (default)" my/rename-tab-to-project-name)
      ("N" "Rename tab (suffix)" my/rename-tab-to-project-name-with-suffix)
      ("O" "Rename tab (custom)" my/rename-tab-custom)
      ("p" "Switch (Known)" my/project-switch-project)
      ("P" "Switch (All)" consult-ghq-switch-project)
      ("g" "Goto project" my/goto-project-tab)
      ("k" "Kill buffers" project-kill-buffers)
      ("y" "Yank root" my/copy-project-root-current)]])
  (defun project-run (command)
    "Run COMMAND in the current project's root directory."
    (interactive (list (read-shell-command "Run command: "
                                           (or (bound-and-true-p run-command)
                                               (car compilation-history)
                                               ""))))
    (let ((default-directory (project-root (project-current t))))
      (compile command)))
  (add-to-list 'project-switch-commands '(project-run "Run" ?r))
  ;; Drop the built-in `project-find-regexp' entry so `g' isn't bound twice
  ;; once we add `consult-ripgrep' below under the same key.
  (setq project-switch-commands
        (assq-delete-all 'project-find-regexp project-switch-commands))
  (add-to-list 'project-switch-commands '(consult-ripgrep "Find regexp" ?g))
  (add-to-list 'project-switch-commands '(project-dired "Dired" ?d))
  (defun my/project-magit-status ()
    "Start magit-status in the current project root."
    (interactive)
    (let ((default-directory (project-root (project-current t))))
      (magit-status)))
  (add-to-list 'project-switch-commands '(my/project-magit-status "Magit" ?m))
  (add-to-list 'project-switch-commands '(my/project-find-file-all "Find file (all)" ?F))
  (defun my/project-agent-shell ()
    "Open an agent-shell session in the current project root.
Reuses an existing session when there is one."
    (interactive)
    (let ((default-directory (project-root (project-current t))))
      (agent-shell)))

  (defun my/project-agent-shell-new ()
    "Start a new agent-shell session in the current project root."
    (interactive)
    (let ((default-directory (project-root (project-current t))))
      (agent-shell-new-shell)))
  :bind
  ("s-p" . project-transient-menu))

(defun my/project-root ()
  (interactive)
  (when-let* ((project (project-current)))
    (project-root project)))

(defun my/project--tab-name (root)
  "Return a tab label for project ROOT.
For a git worktree at <repo>/.worktrees/<name>, return \"<repo>/<name>\"
so worktrees stay distinguishable; otherwise return ROOT's final path
component."
  (declare (pure t) (side-effect-free t))
  (let* ((dir (directory-file-name root))
         (name (file-name-nondirectory dir))
         (parent (file-name-directory dir)))
    (if (and parent
             (string-equal ".worktrees"
                           (file-name-nondirectory (directory-file-name parent))))
        (concat (file-name-nondirectory
                 (directory-file-name (file-name-directory (directory-file-name parent))))
                "/" name)
      name)))

(defun my/rename-tab-to-project-name ()
  "Rename the current tab to the project name."
  (interactive)
  (when-let* ((root (my/project-root)))
    (tab-rename (my/project--tab-name root))))

(defun my/rename-tab-to-project-name-with-suffix (suffix)
  "Rename the current tab to the project name with SUFFIX."
  (interactive "sSuffix: ")
  (when-let* ((root (my/project-root)))
    (tab-rename (format "%s • %s" (my/project--tab-name root) suffix))))

(defun my/rename-tab-custom (name)
  "Rename the current tab to NAME."
  (interactive "sTab name: ")
  (tab-rename name))

(defun my/ghostel-project-terminal ()
  "List project terminals, or offer to create one if there are none."
  (interactive)
  (if (seq-some (lambda (buffer)
                  (with-current-buffer buffer
                    (derived-mode-p 'ghostel-mode)))
                (project-buffers (project-current t)))
      (ghostel-project-list-buffers)
    (when (y-or-n-p "No project terminals. Create one?")
      (ghostel-project))))

(use-package winner
  :ensure nil
  :hook (after-init . winner-mode))

(use-package easysession
  ;; `:demand' so that `easysession-setup' in `:config' runs during
  ;; init, before the hooks it installs fire.
  :demand t

  :custom
  (easysession-mode-line-misc-info t)  ; Display the session in the modeline
  (easysession-save-interval (* 10 60))  ; Save every 10 minutes
  (easysession-setup-load-session-including-geometry nil)  ; Leave frame size alone
  ;; Leave `easysession-setup-load-session' at its default (t). In daemon
  ;; mode `easysession--daemon-session-loaded' already limits the load to
  ;; once per daemon lifetime, so this isn't a per-frame "autoload" — it's
  ;; the load half of the `server-after-make-frame-hook' pairing described
  ;; below. Setting it to nil disables that hook entirely, which is what
  ;; broke the modeline (back to "-") and the autosave the first time.
  (easysession-mode-line-misc-info-format
   '(" Session: "
     (:eval (or (easysession-get-session-name) "-")) " "))

  :bind
  (("C-c l" . easysession-switch-to)
   ("C-c s" . easysession-save-as))

  :config
  ;; How to only persist and restore visible buffers
  (defun my-easysession-visible-buffer-list ()
    "Return a list of all visible buffers in the current session.
This includes buffers visible in windows or tab-bar tabs."
    (let ((visible-buffers '()))
      (dolist (buffer (buffer-list))
        (when (or
               ;; Windows
               (get-buffer-window buffer 'visible)
               ;; Tab-bar windows
               (and (bound-and-true-p tab-bar-mode)
                    (fboundp 'tab-bar-get-buffer-tab)
                    (tab-bar-get-buffer-tab buffer t nil)))
          (push buffer visible-buffers)))
      visible-buffers))

  (setq easysession-buffer-list-function #'my-easysession-visible-buffer-list)

  ;; How to create an empty session setup
  (defun my-empty-easysession ()
    "Set up a minimal environment when easysession creates a new session."
    (when (and (boundp 'tab-bar-mode) tab-bar-mode)
      (tab-bar-close-other-tabs))
    (delete-other-windows)
    (scratch-buffer))

  (add-hook 'easysession-new-session-hook #'my-empty-easysession)

  ;; BEGIN my/easysession-agent-shell integration
  ;; Persist agent identity, not runtime state or configuration closures.

  ;; Startup can reach session initialization before `agent-shell--start'
  ;; returns, but later callbacks outlive that call's dynamic bindings.  Keep
  ;; a dynamic handoff for startup and buffer-local state for the async phase.
  (defvar my/easysession-agent-shell--starting-state nil
    "Saved session dynamically bound while starting a restoration.")
  (defvar-local my/easysession-agent-shell--saved-state nil
    "Original session record while restoration is pending or has failed.")
  (defvar-local my/easysession-agent-shell--last-error nil
    "Backend error retained for diagnosing a failed restoration.")

  (define-derived-mode my/easysession-agent-shell-unavailable-mode special-mode
    "Agent unavailable"
    "An agent session that could not be restored; C-c C-r retries it."
    (keymap-set my/easysession-agent-shell-unavailable-mode-map
                "C-c C-r" #'my/easysession-agent-shell-retry))

  (defun my/easysession-agent-shell--save ()
    "Return serializable metadata, retaining IDs after a failed restore."
    ;; An autosave during startup or after failure must not replace the old
    ;; session ID with nil; otherwise the next restart loses the conversation.
    (if my/easysession-agent-shell--saved-state
        (copy-tree (alist-get 'data my/easysession-agent-shell--saved-state))
      (when (derived-mode-p 'agent-shell-mode)
        (list (cons 'config-id
                    (alist-get :identifier (agent-shell-get-config (current-buffer))))
              (cons 'session-id (agent-shell-session-id))))))

  (defun my/easysession-agent-shell--failed (state reason &optional buffer)
    "Keep STATE in a named placeholder after REASON, reusing BUFFER if live."
    (let ((buffer (if (buffer-live-p buffer) buffer
                    (get-buffer-create (alist-get 'buffer-name state)))))
      (with-current-buffer buffer
        ;; Keep a named, noninteractive placeholder so frameset references
        ;; still resolve, without leaving an unusable ACP client running.
        ;; The mode change also runs agent-shell's local cleanup hook.
        (my/easysession-agent-shell-unavailable-mode)
        (setq-local my/easysession-agent-shell--saved-state (copy-tree state)
                    my/easysession-agent-shell--last-error reason
                    default-directory (or (alist-get 'default-directory state)
                                          temporary-file-directory))
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "Agent session could not be restored.\n\n%s\n\n"
                          (if (stringp reason) reason
                            (or (alist-get 'message reason) (format "%S" reason)))))
          (when-let* ((details (and (listp reason)
                                   (alist-get 'details (alist-get 'data reason)))))
            (insert (format "%s\n\n" details)))
          (insert "The saved session ID is retained for future EasySession saves.\n"
                  "C-c C-r retries this session without starting a new conversation.\n"))
        (goto-char (point-min)))
      (message "EasySession: agent restore failed in %s: %s"
               (buffer-name buffer)
               (if (stringp reason) reason (alist-get 'message reason)))
      buffer))

  (defun my/easysession-agent-shell--initiate-session (original &rest args)
    "Do not silently create new conversations when a saved session can't resume."
    (with-current-buffer (or (plist-get args :shell-buffer) (current-buffer))
      (when my/easysession-agent-shell--starting-state
        (setq-local my/easysession-agent-shell--saved-state
                    my/easysession-agent-shell--starting-state))
      (if (and my/easysession-agent-shell--saved-state
               (not (or (map-elt agent-shell--state :supports-session-load)
                        (map-elt agent-shell--state :supports-session-resume))))
          (my/easysession-agent-shell--failed
           my/easysession-agent-shell--saved-state
           "This agent does not support loading or resuming saved sessions."
           (current-buffer))
        (apply original args))))

  (defun my/easysession-agent-shell--quiet-resume-failure (args)
    "Replace picker fallback only for EasySession's load/resume requests in ARGS."
    (let ((buffer (or (plist-get args :buffer) (current-buffer)))
          (method (alist-get :method (plist-get args :request))))
      (if (and (buffer-live-p buffer)
               (member method '("session/load" "session/resume"))
               (buffer-local-value 'my/easysession-agent-shell--saved-state buffer))
          ;; Capture an independent record: cleanup and mode changes discard
          ;; buffer-local state, and this callback may run well after startup.
          (let ((state (copy-tree
                        (buffer-local-value 'my/easysession-agent-shell--saved-state buffer))))
            (plist-put args :on-failure
                       (lambda (acp-error _raw-message)
                         (when (buffer-live-p buffer)
                           (my/easysession-agent-shell--failed state acp-error buffer)))))
        args)))

  (defun my/easysession-agent-shell--existing (state)
    "Find an existing live shell for STATE, even if its buffer was renamed."
    ;; Buffer names are presentation, not identity.  Reusing the same session
    ;; also avoids Codex's exclusive-writer conflict when switching layouts.
    (let* ((data (alist-get 'data state))
           (id (alist-get 'session-id data))
           (config-id (alist-get 'config-id data))
           (directory (alist-get 'default-directory state)))
      (seq-find
       (lambda (buffer)
         (with-current-buffer buffer
           (and (derived-mode-p 'agent-shell-mode)
                (equal default-directory directory)
                (equal (or (agent-shell-session-id)
                           (alist-get 'session-id
                                      (alist-get 'data my/easysession-agent-shell--saved-state)))
                       id)
                (eq (alist-get :identifier (agent-shell-get-config buffer)) config-id))))
       (buffer-list))))

  (defun my/easysession-agent-shell--restore (state)
    "Resume STATE in the background, preserving names and handling failure quietly."
    (let* ((data (alist-get 'data state))
           (id (alist-get 'session-id data))
           (config-id (alist-get 'config-id data))
           (directory (alist-get 'default-directory state))
           (my/easysession-agent-shell--starting-state state)
           buffer)
      (condition-case err
          (progn
            ;; EasySession can restore the first frame before agent-shell's
            ;; deferred load.  Load it here, not when registering the handler.
            (require 'agent-shell)
            (unless (and (stringp id) (not (string-empty-p id)))
              (error "No saved agent session ID; not starting a new conversation"))
            ;; Unattended restoration must not initiate TRAMP authentication.
            (unless (and (stringp directory)
                         (not (file-remote-p directory))
                         (file-directory-p directory))
              (error "Saved agent directory is unavailable or remote: %s" directory))
            (let ((config (and config-id
                               (agent-shell--resolve-config-designator config-id))))
              (unless config (error "Agent configuration unavailable: %S" config-id))
              (setq buffer
                    (or (my/easysession-agent-shell--existing state)
                        ;; `:no-focus' alone doesn't suppress the `prompt'
                        ;; strategy's UI.  An explicit ID still takes precedence
                        ;; over `new', so this never requests a fresh session.
                        (let ((default-directory directory)
                              (enable-local-variables :safe))
                          (agent-shell--start :config config :session-id id
                                              :session-strategy 'new :cwd directory
                                              :new-session t :no-focus t)))))
            (shell-maker-set-buffer-name buffer (alist-get 'buffer-name state))
            (with-current-buffer buffer
              (when (and (derived-mode-p 'agent-shell-mode)
                         (not (agent-shell-initialized-p)))
                (setq-local my/easysession-agent-shell--saved-state (copy-tree state))
                (agent-shell-subscribe-to
                 :shell-buffer buffer :event 'init-finished
                 :on-event (lambda (_event)
                             (when (buffer-live-p buffer)
                               (with-current-buffer buffer
                                 (setq my/easysession-agent-shell--saved-state nil)))))))
            buffer)
        (error (my/easysession-agent-shell--failed state (error-message-string err) buffer)))))

  (defun my/easysession-agent-shell-retry ()
    "Retry the saved agent session represented by the current placeholder."
    (interactive)
    (unless (derived-mode-p 'my/easysession-agent-shell-unavailable-mode)
      (user-error "Not a failed agent restoration"))
    (let ((state (copy-tree my/easysession-agent-shell--saved-state))
          (windows (get-buffer-window-list (current-buffer) nil t)))
      (kill-buffer (current-buffer))
      (let ((buffer (my/easysession-agent-shell--restore state)))
        (dolist (window windows)
          (when (window-live-p window) (set-window-buffer window buffer))))))

  ;; Background startup can still open a picker on failure or create a new
  ;; conversation when resuming is unsupported.  These advices prevent both
  ;; during restoration; normal interactive shells are unaffected.
  ;;
  ;; Recheck these private APIs when upgrading agent-shell.
  (with-eval-after-load 'agent-shell
    (advice-add 'agent-shell--initiate-session :around
                #'my/easysession-agent-shell--initiate-session)
    (advice-add 'agent-shell--send-request :filter-args
                #'my/easysession-agent-shell--quiet-resume-failure))
  ;; Register before EasySession loads the first frame. Waiting for the
  ;; deferred agent-shell load leaves only "Old buffer" frameset placeholders.
  ;; Failed restorations also stay saveable, retaining their session IDs.
  (dolist (mode '(agent-shell-mode my/easysession-agent-shell-unavailable-mode))
    (easysession-add-managed-major-mode mode
      :save #'my/easysession-agent-shell--save
      :restore #'my/easysession-agent-shell--restore))
  ;; END my/easysession-agent-shell integration

  ;; `easysession--persist-session-on-frame-delete-maybe' unloads the
  ;; session whenever only one real frame remains at delete time. It never
  ;; checks that the frame being deleted is actually one of the real ones.
  ;;
  ;; Tooltip and child frames (help echo, eldoc, Corfu) get created and
  ;; destroyed constantly. They always pass the "one real frame" check when
  ;; you have a single frame open, so every tooltip hide unloaded the
  ;; session.
  ;;
  ;; Only a guard, so upstream's function still runs for real frames. If
  ;; it's fixed upstream (github.com/jamescherti/easysession.el), this
  ;; becomes a no-op and can be removed.
  (defun my/easysession--real-frame-p (frame)
    (memq frame (easysession--frame-list)))

  (advice-add 'easysession--persist-session-on-frame-delete-maybe :before-while
              #'my/easysession--real-frame-p)

  ;; Emacs runs as a daemon here, so `easysession-save-mode' saves and then
  ;; unloads the session when the last client frame closes. `easysession-setup'
  ;; adds the other half, reloading it on `server-after-make-frame-hook', and
  ;; enables `easysession-save-mode' itself. Without it the session name stays
  ;; nil after a frame cycle, the modeline shows "-", and the autosave timer
  ;; no-ops.
  (easysession-setup))

;;; Modal

(use-package evil
  :ensure t
  :demand t
  :init
  (setq evil-want-integration t) ;; This is optional since it's already set to t by default.
  (setq evil-want-keybinding nil)
  ;; Performance optimizations
  (setq evil-ex-search-vim-style-regexp t
        evil-ex-substitute-global nil
        evil-want-fine-undo t)
  :config
  (evil-set-undo-system 'undo-fu)
  (global-unset-key (kbd "C-u"))
  (global-set-key (kbd "C-u") 'evil-scroll-up)
  ;; 1. Use =C-y= instead of your system paste shortcut
  ;;
  ;; 2. Add this to your config to enable clipboard integration with isearch:
  ;;    (define-key isearch-mode-map (kbd "s-v") 'isearch-yank-kill)
  ;;    Or for evil-specific:
  ;;    (define-key evil-ex-search-keymap (kbd "s-v") 'evil-ex-search-paste-from-register)
  ;;
  ;; 3. Consider =evil-search-module= options:
  ;;    (setq evil-search-module 'evil-search) ;; or 'isearch
  (define-key isearch-mode-map (kbd "s-v") 'isearch-yank-kill)
  ;; Get C-u M-x back
  (define-key evil-normal-state-map (kbd "C-c u") 'universal-argument)

  ;; When running as daemon, :q should delete frame instead of killing Emacs
  (defun my/evil-quit-or-delete-frame ()
    "Kill buffer if multiple buffers exist, delete frame if multiple frames, otherwise quit."
    (interactive)
    (cond
     ;; If there are multiple buffers in the current window, kill the buffer
     ((> (length (buffer-list (selected-frame))) 1)
      (kill-buffer (current-buffer)))
     ;; If there are multiple frames, delete the current frame
     ((> (length (frame-list)) 1)
      (delete-frame))
     ;; Otherwise, quit Emacs
     (t
      (evil-quit))))

  ;; Make :q close the buffer, and close frame if it's the last buffer
  (defun my/evil-quit ()
    "Kill current buffer. If last buffer in frame, close the frame."
    (interactive)
    (let ((buf-name (buffer-name)))
      (kill-current-buffer)
      ;; If we switched to a default buffer, close the frame
      (when (member (buffer-name) '("*scratch*" "*Messages*"))
        (delete-frame))))

  (evil-ex-define-cmd "q[uit]" 'my/evil-quit)

  (evil-mode 1))

;;; Evil mark indicators in left margin
(defvar-local my/evil-mark-overlays nil)

(defun my/evil-mark-refresh ()
  "Redraw Evil mark indicators in the left margin of the current buffer."
  (mapc #'delete-overlay my/evil-mark-overlays)
  (setq my/evil-mark-overlays nil)
  (let ((by-line (make-hash-table :test #'eql)))
    (dolist (entry evil-markers-alist)
      (let* ((char (car entry))
             (marker (cdr entry))
             (pos (and (markerp marker)
                       (or (and (>= char ?a) (<= char ?z))
                           (and (>= char ?A) (<= char ?Z)))
                       (marker-position marker))))
        (when pos
          (let ((line (line-number-at-pos pos)))
            (puthash line
                     (cons (cons (car entry) pos)
                           (gethash line by-line nil))
                     by-line)))))
    (let ((max-width 0))
      (maphash (lambda (_line marks)
                 (setq max-width (max max-width (length marks))))
               by-line)
      (maphash (lambda (_line marks)
                 (let* ((marks (sort marks (lambda (a b) (< (cdr a) (cdr b)))))
                        (pos (cdar marks))
                        (label (mapconcat (lambda (m) (char-to-string (car m))) marks ""))
                        (padded (concat label (make-string (- max-width (length label)) ?\s)))
                        (ov (make-overlay pos (1+ pos))))
                   (overlay-put ov 'before-string
                                (propertize " "
                                  'display `((margin left-margin)
                                             ,(propertize padded
                                                'face 'font-lock-warning-face))))
                   (push ov my/evil-mark-overlays)))
               by-line)
      (setq left-margin-width max-width)
      (dolist (win (get-buffer-window-list nil nil t))
        (set-window-margins win max-width (cdr (window-margins win)))))))

(defun my/evil-mark-ensure-margin ()
  "Restore left margin width after window changes."
  (when (and (boundp 'my/evil-mark-overlays) my/evil-mark-overlays)
    (set-window-margins nil left-margin-width (cdr (window-margins nil)))))

(defun my/evil-mark-or-delete (char)
  "Set mark CHAR, or delete it if already at point."
  (interactive (list (evil-read-key)))
  (let* ((existing (assq char evil-markers-alist))
         (marker (and existing (markerp (cdr existing)) (cdr existing)))
         (pos (and marker (marker-position marker))))
    (if (and pos (= pos (point)))
        (evil-delete-marks (char-to-string char))
      (evil-set-marker char)))
  (my/evil-mark-refresh))

(advice-add 'evil-set-marker :after (lambda (&rest _) (my/evil-mark-refresh)))
(advice-add 'evil-delete-marks :after (lambda (&rest _) (my/evil-mark-refresh)))
(add-hook 'window-configuration-change-hook #'my/evil-mark-ensure-margin)

(with-eval-after-load 'evil
  (evil-define-key 'normal 'global (kbd "m") #'my/evil-mark-or-delete))

;; Make Cmd+Q (s-q) close frame without killing Emacs daemon
(defun my/quit-or-close-frame ()
  "Close frame if running as daemon, otherwise quit Emacs."
  (interactive)
  (if (daemonp)
      (delete-frame)
    (save-buffers-kill-terminal)))

(global-set-key (kbd "s-q") 'my/quit-or-close-frame)

;; Prevent Cmd+T from falling through to the macOS font panel.
;; Major-mode bindings, such as `python-pytest-dispatch', take
;; precedence over this.
(global-set-key (kbd "s-t") #'ignore)

(use-package evil-org
  :after (org evil)
  :hook (org-mode . evil-org-mode)
  :config
  (require 'evil-org-agenda)
  (evil-org-agenda-set-keys)
  ;; RET in normal state follows the link at point (e.g. org-roam node links).
  ;; `org-return-follows-link' only applies when RET runs `org-return', which it
  ;; doesn't in evil normal state, so bind it explicitly here.
  (evil-define-key 'normal org-mode-map
    (kbd "RET") #'org-open-at-point
    (kbd "<return>") #'org-open-at-point)
  ;; M-RET: insert a same-level heading without splitting the current line.
  ;; In evil normal state point sits on the last char, so plain `org-meta-return'
  ;; carries that char onto the new heading. `org-insert-heading-respect-content'
  ;; inserts after the line's content instead; then drop into insert state.
  (defun my/org-insert-heading-same-level ()
    "Insert a new same-level heading after the current content and enter insert state."
    (interactive)
    (org-insert-heading-respect-content)
    (evil-insert-state))
  (evil-define-key '(normal insert) org-mode-map
    (kbd "M-RET") #'my/org-insert-heading-same-level
    (kbd "M-<return>") #'my/org-insert-heading-same-level))

(use-package evil-collection
  :after (evil magit forge)
  :config
  ;; Prevent evil-collection-forge from trying to set bindings before forge is ready
  (setq forge-add-default-bindings nil)
  ;; evil-collection-agent-shell binds `gt' to open the transcript,
  ;; clobbering Evil's tab switching. Its setup runs after our
  ;; agent-shell config, so rebind via its setup hook to win.
  (defun my/evil-collection-agent-shell-keep-tab-keys (mode _keymaps &rest _)
    (when (eq mode 'agent-shell)
      (evil-define-key 'normal agent-shell-mode-map
        (kbd "gt") #'tab-bar-switch-to-next-tab
        (kbd "gT") #'tab-bar-switch-to-prev-tab)))
  (add-hook 'evil-collection-setup-hook #'my/evil-collection-agent-shell-keep-tab-keys)
  (evil-collection-init)
  ;; `corfu-map` lives in `minor-mode-map-alist`, which evil's emulation
  ;; keymaps override. `evil-define-key` attaches bindings to an
  ;; auxiliary keymap that evil checks at the right priority, so
  ;; TAB/RET work when the popup is visible.
  ;;
  ;; `corfu-map` is only active while the popup is showing, so these
  ;; bindings have no effect outside of completion.
  (with-eval-after-load 'corfu
    (evil-define-key 'insert corfu-map
      (kbd "TAB") #'corfu-next
      [tab] #'corfu-next
      (kbd "RET") #'corfu-insert
      [return] #'corfu-insert)))

;; Add surrounding:
;;
;; You can surround in visual-state with S<textobject> or gS<textobject>. Or in normal-state with ys<textobject> or yS<textobject>.
;;
;; Change surrounding:
;;
;; You can change a surrounding with cs<old-textobject><new-textobject>.
;;
;; Delete surrounding:
;;
;; You can delete a surrounding with ds<textobject>.
;;
;; Spaces or not:
;; Use left or right of surrounder
(use-package evil-surround
  :after (evil evil-collection)
  :config
  (global-evil-surround-mode 1))

;;; VCS

(use-package smerge-mode
  :ensure nil
  :after transient
  :config
  (transient-define-prefix smerge-transient-menu ()
    ["Navigation"
     ("n" "Next conflict" smerge-next)
     ("p" "Previous conflict" smerge-prev)]
    ["Resolve"
     ("a" "Keep all variants" smerge-keep-all)
     ("b" "Keep base" smerge-keep-base)
     ("l" "Keep lower" smerge-keep-lower)
     ("u" "Keep upper" smerge-keep-upper)
     ("c" "Keep current" smerge-keep-current)]
    ["Diff"
     ("E" "Ediff" smerge-ediff)
     ("C" "Combine" smerge-combine-with-next)]
    ["Other"
     ("r" "Resolve" smerge-resolve)
     ("R" "Resolve all" smerge-resolve-all)
     ("q" "Quit" smerge-mode)])
  :bind (:map smerge-mode-map
              ("?" . smerge-transient-menu)))

;; Unset isearch's s-g binding before magit uses it
(global-unset-key (kbd "s-g"))
;; Set magit on s-g
(global-set-key (kbd "s-g") 'magit-status)

(with-eval-after-load 'git-commit
  (defun my/find-conventional-commit-scopes ()
    "Refresh commit scope cache for the current project async."
    (when-let* ((root (or (and (fboundp 'magit-toplevel) (magit-toplevel))
                          (and (fboundp 'my/project-root) (my/project-root))
                          default-directory))
                (cache-dir (expand-file-name ".cache" root))
                (cache-file (expand-file-name "commit-scopes.txt" cache-dir)))
      (let ((existing (gethash root my/commit-scope-processes)))
        (unless (and existing (process-live-p existing))
          (unless (file-exists-p cache-dir)
            (make-directory cache-dir t))
          (let* ((buf (generate-new-buffer " *commit-scope-refresh*"))
                 (proc (make-process
                        :name "commit-scope-refresh"
                        :buffer buf
                        :command (list "git" "-C" root "log" "--pretty=format:%s" "-n" "500")
                        :sentinel (lambda (proc _event)
                                    (when (eq (process-status proc) 'exit)
                                      (with-current-buffer (process-buffer proc)
                                        (goto-char (point-min))
                                        (let (scopes)
                                          (while (re-search-forward
                                                  "\\(?:feat\\|fix\\|docs\\|style\\|refactor\\|perf\\|test\\|build\\|ci\\|cd\\|chore\\|revert\\)(\\([^)]+\\))"
                                                  nil t)
                                            (dolist (s (split-string (match-string 1) "," t "[ \t]+"))
                                              (push (string-trim s) scopes)))
                                          (write-region
                                           (mapconcat #'identity (delete-dups scopes) "\n")
                                           nil cache-file nil 'silent)))
                                      (kill-buffer (process-buffer proc)))))))
            (puthash root proc my/commit-scope-processes))))))

  (defvar my/commit-scope-processes (make-hash-table :test 'equal)
    "Map of project root -> active commit-scope-refresh process.")

  (defun my/get-commit-scopes ()
    "Return cached scopes, triggering a background refresh for next time."
    (let* ((root (or (and (fboundp 'magit-toplevel) (magit-toplevel))
                     default-directory))
           (cache-file (expand-file-name ".cache/commit-scopes.txt" root)))
      (my/find-conventional-commit-scopes)
      (when (file-exists-p cache-file)
        (with-temp-buffer
          (insert-file-contents cache-file)
          (split-string (buffer-string) "\n" t)))))

  (defun my/conventional-commit-prompt ()
    "Prompt for conventional commit type and scope."
    (let ((commit-types '("feat" "fix" "docs" "style" "refactor" "perf"
                          "test" "build" "ci" "cd" "chore" "revert")))
      (if (y-or-n-p "Use conventional commit format? ")
          (let* ((type (completing-read "Commit type: " commit-types nil t))
                 (scopes (my/get-commit-scopes))
                 (scope (completing-read "Scope (optional): " scopes nil nil)))
            (insert type
                    (if (string-empty-p scope) "" (concat "(" scope ")"))
                    ": ")
            (when (fboundp 'evil-insert-state) (evil-insert-state)))
        (when (fboundp 'evil-insert-state) (evil-insert-state)))))

  (add-hook 'git-commit-setup-hook #'my/conventional-commit-prompt))

;; Shim for magit-diff.el as it uses `any' (commit f45a9ed "Use any"),
;; which is a new Emacs 31 built-in aliased to `member-if'.
;;
;; The compat library only loads compat-31.el on Emacs < 31, so on
;; this pre-release dev build (31.0.50, Sept 2025) where `any' hasn't
;; landed yet, nothing defines it and magit errors with (void-function
;; any). Remove this once the Emacs build in use includes `any'.
(unless (fboundp 'any)
  (defalias 'any #'cl-member-if))

(use-package magit
  :after (transient isearch)
  :commands
  (magit-status magit-blame magit-blame-quit)
  :init
  (setopt magit-format-file-function #'magit-format-file-nerd-icons)
  ;; Bleeding-edge Magit (HEAD) calls `all' (a list predicate) in the
  ;; :safe predicates of `git-commit-trailers' and
  ;; `magit-branch-name-suggestions', but this Emacs 31 build predates
  ;; it.  Without this shim, staging in any repo whose dir-/file-locals
  ;; set either variable fails during `hack-local-variables' with
  ;; "or: Symbol's function definition is void: all".
  (unless (fboundp 'all)
    (defalias 'all #'cl-every))
  :custom
  (magit-diff-use-indicator-faces t)
  (magit-git-executable
   (or (with-temp-buffer
         (and (eq 0 (call-process "/usr/bin/xcrun" nil '(t nil) nil "--find" "git"))
              (let ((git (string-trim (buffer-string))))
                (and (file-executable-p git) git))))
       (executable-find "git")
       "/opt/homebrew/bin/git"))
  :config
  (defun my/magit-checkout-detach ()
    "Detach HEAD at the current commit."
    (interactive)
    (magit-run-git "checkout" "--detach")
    (magit-refresh))
  (transient-append-suffix 'magit-branch "l"
    '("D" "detach" my/magit-checkout-detach))
  (magit-add-section-hook 'magit-status-sections-hook
                          #'magit-insert-worktrees
                          nil t))

(use-package git-spice
  :load-path "~/src/github.com/jesse-c/git-spice.el"
  :after magit
  :custom
  (git-spice-executable "git-spice")
  :config
  (git-spice-setup-magit-section)
  (transient-append-suffix 'magit-dispatch "!"
    '("%" "Git Spice" git-spice-menu))
  (evil-define-key* 'normal magit-status-mode-map (kbd "~") #'git-spice-menu))

(use-package magit-todos
  :after magit
  :config)
;; This can be slow on large repositories, so it's not enabled by default.
;; You can enable it manually with M-x magit-todos-mode.
;; (magit-todos-mode 1)


(use-package magit-delta
  :after magit
  :hook (magit-mode . magit-delta-mode))

(use-package ghub
  :after (magit transient)
  :defer 1)

(use-package forge
  :after (magit transient ghub)
  :defer 1)

(use-package pr-review
  :defer 1)

(use-package git-modes
  :after magit)

;; This package is easiest way to open particular link on
;; github/gitlab/bitbucket/stash/git.savannah.gnu.org/sourcehut from
;; Emacs. It supports various kind of emacs buffer.
(use-package browse-at-remote
  :after magit)

;; Do NOT backfill `vc-run-delayed-success': this Emacs build's
;; `vc-exec-after' takes a process (not an okstatus integer) as its SUCCESS
;; arg, so a backfill makes diff-hl's async updates throw `processp, 1' in
;; vc--process-sentinel on every save.  diff-hl already falls back to
;; `diff-hl--when-done' when the symbol is absent.

(use-package diff-hl
  :hook ((prog-mode . diff-hl-mode)
         (dired-mode . diff-hl-dired-mode)
         (magit-pre-refresh . diff-hl-magit-pre-refresh)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :custom
  (diff-hl-side 'right)
  (diff-hl-show-staged-changes t)
  (diff-hl-update-async t)
  :config
  (diff-hl-margin-mode 1)

  (defface diff-hl-insert-bg
    '((t :background "#1e1e2e" :extend t))
    "Face for highlighting inserted lines with background colour."
    :group 'diff-hl)

  (defface diff-hl-change-bg
    '((t :background "#1e1e2e" :extend t))
    "Face for highlighting changed lines with background colour."
    :group 'diff-hl)

  (defface diff-hl-delete-bg
    '((t :background "#1e1e2e" :extend t))
    "Face for highlighting lines marking deletions with background colour."
    :group 'diff-hl)

  (defvar my/diff-hl-colours
    '((mocha
       (2 . ("#212230" "#202132" "#2e2024"))   ; 2% green, blue, red
       (3 . ("#222530" "#212231" "#312027"))   ; 3% green, blue, red
       (4 . ("#232630" "#212331" "#34212a")))  ; 4% green, blue, red
      (latte
       (2 . ("#eceef2" "#edeef3" "#f2ecee"))   ; 2% green, blue, red
       (3 . ("#e9ecf0" "#ebedf2" "#f0e9ec"))   ; 3% green, blue, red
       (4 . ("#e6e9ee" "#e9ebf1" "#eee6e9")))) ; 4% green, blue, red
    "diff-hl background colours for different Catppuccin flavours and intensities.")

  (defun my/set-diff-hl-bg-for-theme (&optional intensity)
    "Set diff-hl background colours based on current Catppuccin flavour.
  INTENSITY is the tint percentage (2, 3, or 4). Defaults to 3."
    (interactive)
    (let* ((intensity (or intensity 3))
           (flavor (if (boundp 'catppuccin-flavor) catppuccin-flavor 'mocha))
           (colours (alist-get intensity (alist-get flavor my/diff-hl-colours)))
           (insert-bg (nth 0 colours))
           (change-bg (nth 1 colours))
           (delete-bg (nth 2 colours)))
      (when colours
        (set-face-attribute 'diff-hl-insert-bg nil :background insert-bg :extend t)
        (set-face-attribute 'diff-hl-change-bg nil :background change-bg :extend t)
        (set-face-attribute 'diff-hl-delete-bg nil :background delete-bg :extend t)
        (when (bound-and-true-p diff-hl-mode)
          (diff-hl-mode -1)
          (diff-hl-mode 1)))))

  ;; (my/set-diff-hl-bg-for-theme 2)  ; Very subtle
  (my/set-diff-hl-bg-for-theme 3)  ; Medium subtle (default)
  ;; (my/set-diff-hl-bg-for-theme 4)  ; More visible

  (defun my/diff-hl-add-background-to-hunks (&rest _args)
    "Add background highlighting to diff-hl hunk overlays."
    (dolist (ovl (overlays-in (point-min) (point-max)))
      (when (overlay-get ovl 'diff-hl-hunk)
        (pcase (overlay-get ovl 'diff-hl-hunk-type)
          ('insert (overlay-put ovl 'face 'diff-hl-insert-bg))
          ('change (overlay-put ovl 'face 'diff-hl-change-bg))
          ('delete (overlay-put ovl 'face 'diff-hl-delete-bg))))))

  (ignore-errors (advice-remove 'diff-hl--update-overlays #'my/diff-hl-add-background-to-hunks))

  (advice-add 'diff-hl--update-overlays :after #'my/diff-hl-add-background-to-hunks)
  :bind
  (("M-p" . diff-hl-previous-hunk)
   ("M-n" . diff-hl-next-hunk)))

;; Create URLs to files and commits in repository hosting services
(use-package git-link
  :after magit
  :defer 1
  :custom
  (git-link-use-commit t)
  (git-link-add-to-kill-ring t)
  :config
  (require 'git-link-transient))

;; Why was this line changed
(use-package git-messenger
  :after magit)

;; View versions of a file
(use-package git-timemachine
  :after transient
  :commands git-timemachine)

(use-package git-commit-ts-mode
  :ensure t
  (:host github :repo "danilshvalov/git-commit-ts-mode")
  :init
  (add-to-list 'major-mode-remap-alist
               '(git-commit-mode . git-commit-ts-mode)))

(use-package difftastic
  :after (magit transient)
  :config
  (difftastic-bindings-mode))

;;; Tree-sitter

(use-package treesit
  :ensure nil
  :custom
  (treesit-font-lock-level 2)
  (treesit-auto-install-grammar t)
  :config
  (defun my/treesit-disable-in-large-buffers ()
    (when (> (buffer-size) 100000)
      (setq-local treesit-font-lock-level 1)))
  :init
  (if (>= emacs-major-version 31)
      (setq treesit-enabled-modes t)
    (setq major-mode-remap-alist
          '((python-mode . python-ts-mode)
            (rust-mode . rust-ts-mode)
            (bash-mode . bash-ts-mode)
            (typescript-mode . typescript-ts-mode)
            (json-mode . json-ts-mode))))
  :hook
  (find-file-hook . my/treesit-disable-in-large-buffers))

;;; LSP

(use-package eglot
  :ensure nil
  :after transient
  :init
  ;; https://github.com/minad/corfu/wiki#filter-list-of-all-possible-completions-with-completion-style-like-orderless
  (setq completion-category-overrides '((eglot (styles orderless))
                                        (eglot-capf (styles orderless))))
  (when (< emacs-major-version 31)
    (add-to-list 'major-mode-remap-alist
                 '(conf-toml-mode . toml-ts-mode)))
  :custom
  (eglot-autoshutdown t)
  (eglot-sync-connect 0)   ;; 0 = async, nil = block indefinitely (wrong), t/number = sync timeout
  (eglot-extend-to-xref t)
  (eglot-max-file-watches 1000)
  ;; Formatting is handled by apheleia; color/link/lens are noise.
  ;; Inlay hints and document highlights are kept.
  (eglot-ignored-server-capabilities
   '(:documentFormattingProvider
     :documentRangeFormattingProvider
     :documentOnTypeFormattingProvider
     :colorProvider
     :documentLinkProvider
     :codeLensProvider))
  (eglot-workspace-configuration
   '(:Lua (:diagnostics (:unusedLocalExclude ["_*"]
                         :globals ["hs" "spoon"]))
     :rust-analyzer (:diagnostics (:disabled ["unlinked-file"]))))
  :config
  (fset #'jsonrpc--log-event #'ignore)
  ;; Defer eglot startup to improve file opening performance
  (defvar-local my/eglot-ensure-timer nil
    "Pending Eglot startup for this buffer.")

  (defun my/eglot-ensure-deferred ()
    "Start Eglot after a short delay in the originating file buffer."
    (when (timerp my/eglot-ensure-timer)
      (cancel-timer my/eglot-ensure-timer))
    (when buffer-file-name
      (let ((buffer (current-buffer))
            (mode major-mode))
        (setq my/eglot-ensure-timer
              (run-with-idle-timer
               1.5 nil
               (lambda ()
                 ;; A bare `eglot-ensure' timer runs in whichever buffer is
                 ;; current then, including Org or a startup placeholder.
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (setq my/eglot-ensure-timer nil)
                     (when (and buffer-file-name (eq major-mode mode))
                       (eglot-ensure))))))))))

  ;; Sanitize and truncate diagnostic messages to prevent JSON serialization errors
  (defun my/eglot-sanitize-diagnostic-message (msg)
    "Sanitize a diagnostic message by fixing Unicode and truncating if needed."
    (when (stringp msg)
      (let ((sanitized msg))
        ;; Replace non-breaking spaces with regular spaces
        (setq sanitized (replace-regexp-in-string "\u00a0" " " sanitized))
        ;; Replace any other problematic Unicode characters
        (setq sanitized (encode-coding-string sanitized 'utf-8 t))
        (setq sanitized (decode-coding-string sanitized 'utf-8 t))
        ;; Truncate if too long
        (when (> (length sanitized) 1000)
          (setq sanitized (concat (substring sanitized 0 997) "...")))
        sanitized)))

  (defun my/eglot-sanitize-diagnostic-messages (orig-fun object &rest args)
    "Sanitize diagnostic messages before JSON serialization."
    (condition-case err
        (apply orig-fun object args)
      (wrong-type-argument
       ;; If we get a JSON serialization error, try to sanitize diagnostic messages
       (when (and (listp object)
                  (plist-member object :params))
         (let* ((params (plist-get object :params))
                (context (plist-get params :context))
                (diagnostics (plist-get context :diagnostics)))
           (when (vectorp diagnostics)
             ;; Sanitize diagnostic messages
             (dotimes (i (length diagnostics))
               (let* ((diag (aref diagnostics i))
                      (msg (plist-get diag :message)))
                 (when msg
                   (plist-put diag :message (my/eglot-sanitize-diagnostic-message msg))))))))
       ;; Try again with sanitized messages
       (apply orig-fun object args))))

  (advice-add 'jsonrpc--json-encode :around #'my/eglot-sanitize-diagnostic-messages)

  (if (>= emacs-major-version 31)
      (progn
        (setq eglot-events-buffer-config '(:size 0 :format full))
        (setq eglot-code-action-indications nil)
        (setq eglot-documentation-renderer 'markdown-ts-view-mode))
    (setq eglot-events-buffer-size 0)
    ;; Remove code action display from eldoc to avoid duplication with sideline-eglot
    (defun my/eglot-remove-code-action-eldoc ()
      "Remove eglot code action display from eldoc-documentation-functions."
      (remove-hook 'eldoc-documentation-functions #'eglot-code-action-suggestion t))
    (add-hook 'eglot-managed-mode-hook #'my/eglot-remove-code-action-eldoc))

  :hook
  (clojure-mode . my/eglot-ensure-deferred)
  (clojure-ts-mode . my/eglot-ensure-deferred)
  (elixir-mode . my/eglot-ensure-deferred)
  (elixir-ts-mode . my/eglot-ensure-deferred)
  (heex-ts-mode . my/eglot-ensure-deferred)
  (flix-mode . my/eglot-ensure-deferred)
  (go-mode . my/eglot-ensure-deferred)
  (go-ts-mode . my/eglot-ensure-deferred)
  (latex-mode . my/eglot-ensure-deferred)
  (lua-mode . my/eglot-ensure-deferred)
  (lua-ts-mode . my/eglot-ensure-deferred)
  (markdown-mode . my/eglot-ensure-deferred)
  (md-ts-mode . my/eglot-ensure-deferred)
  (python-base-mode . my/eglot-ensure-deferred)
  (rust-mode . my/eglot-ensure-deferred)
  (rust-ts-mode . my/eglot-ensure-deferred)
  (swift-mode . my/eglot-ensure-deferred)
  (swift-ts-mode . my/eglot-ensure-deferred)
  (toml-mode . my/eglot-ensure-deferred)
  (toml-ts-mode . my/eglot-ensure-deferred)
  (conf-toml-mode . my/eglot-ensure-deferred)
  (javascript-mode . my/eglot-ensure-deferred)
  (typescript-mode . my/eglot-ensure-deferred)
  (typescript-ts-mode . my/eglot-ensure-deferred)
  (tsx-ts-mode . my/eglot-ensure-deferred)
  (typst-ts-mode . my/eglot-ensure-deferred)
  (vespa-schema-mode . my/eglot-ensure-deferred)
  (yaml-mode . my/eglot-ensure-deferred)
  (yaml-ts-mode . my/eglot-ensure-deferred)
  (pkl-mode . my/eglot-ensure-deferred)
  (sql-mode . my/eglot-ensure-deferred)
  (just-mode . my/eglot-ensure-deferred)
  (sh-mode . my/eglot-ensure-deferred)
  (bash-ts-mode . my/eglot-ensure-deferred)
  (terraform-mode . my/eglot-ensure-deferred)
  :bind
  ("s-l" . eglot-transient-menu)
  :config
  (add-to-list 'eglot-server-programs
               `(sql-mode . ,(eglot-alternatives
                              '(("sqls")))))
  (add-to-list 'eglot-server-programs
               `(clojure-mode . ,(eglot-alternatives
                                  '(("clojure-lsp")))))
  (add-to-list 'eglot-server-programs
               `(clojure-ts-mode . ,(eglot-alternatives
                                     '(("clojure-lsp")))))
  (add-to-list 'eglot-server-programs
               `(elixir-mode . ,(eglot-alternatives
                                 '(("expert" "--stdio")))))
  (add-to-list 'eglot-server-programs
               `(elixir-ts-mode . ,(eglot-alternatives
                                    '(("expert" "--stdio")))))
  (add-to-list 'eglot-server-programs
               `(heex-mode . ,(eglot-alternatives
                               '(("expert" "--stdio")))))
  (add-to-list 'eglot-server-programs
               `(heex-ts-mode . ,(eglot-alternatives
                                  '(("expert" "--stdio")))))
  (add-to-list 'eglot-server-programs
               `(go-mode . ,(eglot-alternatives
                             '(("gopls")))))
  (add-to-list 'eglot-server-programs
               `(go-ts-mode . ,(eglot-alternatives
                                '(("gopls")))))
  (add-to-list 'eglot-server-programs
               `(javascript-mode . ,(eglot-alternatives
                                     '(("typescript-language-server" "--stdio")))))
  (add-to-list 'eglot-server-programs
               `(typescript-mode . ,(eglot-alternatives
                                     '(("typescript-language-server" "--stdio")))))
  (add-to-list 'eglot-server-programs
               `(typescript-ts-mode . ,(eglot-alternatives
                                        '(("typescript-language-server" "--stdio")))))
  (add-to-list 'eglot-server-programs
               `(tsx-ts-mode . ,(eglot-alternatives
                                 '(("typescript-language-server" "--stdio")))))
  (add-to-list 'eglot-server-programs
               `(latex-mode . ,(eglot-alternatives
                                '(("texlab")))))
  (add-to-list 'eglot-server-programs
               `(yaml-mode . ,(eglot-alternatives
                               '(("yaml-language-server" "--stdio")))))
  (add-to-list 'eglot-server-programs
               `(yaml-ts-mode . ,(eglot-alternatives
                                  '(("yaml-language-server" "--stdio")))))
  (add-to-list 'eglot-server-programs
               `(swift-mode . ,(eglot-alternatives
                                '(("sourcekit-lsp")))))
  (add-to-list 'eglot-server-programs
               `(swift-ts-mode . ,(eglot-alternatives
                                   '(("sourcekit-lsp")))))
  (add-to-list 'eglot-server-programs
               `(rust-mode . ,(eglot-alternatives
                               '(("rust-analyzer")))))
  (add-to-list 'eglot-server-programs
               `(rust-ts-mode . ,(eglot-alternatives
                                  '(("rust-analyzer")))))
  (add-to-list 'eglot-server-programs
               `(python-base-mode . ,(eglot-alternatives
                                       '(("ty" "server")))))
  (add-to-list 'eglot-server-programs
               `(vespa-schema-mode . ,(eglot-alternatives
                                       (list (list "java" "-jar" (expand-file-name "~/.local/bin/vespa-lsp.jar"))))))
  (add-to-list 'eglot-server-programs
               `(pkl-mode . ,(eglot-alternatives
                              (list (list "java" "-jar" (expand-file-name "~/.local/bin/pkl-lsp.jar"))))))
  (add-to-list 'eglot-server-programs
               `(flix-mode . ,(eglot-alternatives
                               '(("flix" "lsp")))))
  (add-to-list 'eglot-server-programs
               `(markdown-mode . ,(eglot-alternatives
                                   '(("marksman")))))
  (add-to-list 'eglot-server-programs
               `(md-ts-mode . ,(eglot-alternatives
                                      '(("marksman")))))
  (add-to-list 'eglot-server-programs
               `(typst-ts-mode . ,(eglot-alternatives
                                   '(("tinymist" "lsp")))))
  (add-to-list 'eglot-server-programs
               `(toml-mode . ,(eglot-alternatives
                               '(("taplo" "lsp" "stdio")))))
  (add-to-list 'eglot-server-programs
               `(toml-ts-mode . ,(eglot-alternatives
                                  '(("taplo" "lsp" "stdio")))))
  (add-to-list 'eglot-server-programs
               `(conf-toml-mode . ,(eglot-alternatives
                                    '(("taplo" "lsp" "stdio")))))
  (add-to-list 'eglot-server-programs
               `(lua-mode . ,(eglot-alternatives
                              '(("lua-language-server")))))
  (add-to-list 'eglot-server-programs
               `(lua-ts-mode . ,(eglot-alternatives
                                 '(("lua-language-server")))))
  (add-to-list 'eglot-server-programs
               `(just-ts-mode . ,(eglot-alternatives
                                  '(("just-lsp")))))
  (add-to-list 'eglot-server-programs
               `((sh-mode bash-ts-mode) . ,(eglot-alternatives
                                            '(("bash-language-server" "start")))))
  (add-to-list 'eglot-server-programs
               `(terraform-mode . ,(eglot-alternatives
                                    '(("terraform-ls" "serve")))))

  (transient-define-prefix eglot-server-menu ()
    "Eglot server commands."
    ["Server Commands"
     [("c" "Connect" eglot)
      ("C" "Reconnect" eglot-reconnect)
      ("q" "Shutdown" eglot-shutdown)
      ("Q" "Shutdown all" eglot-shutdown-all)]
     [("e" "Events" eglot-events-buffer)]])

  (transient-define-prefix eglot-transient-menu ()
    "Eglot commands menu."
    ["Navigation"
     [("." "Find definitions" xref-find-definitions
       :description "Find definitions of identifier at point")
      ("," "Pop back" xref-pop-marker-stack
       :description "Return to position before last jump")
      ("/" "Find references" xref-find-references
       :description "Find references to identifier at point")]
     [("i" "Find implementations" eglot-find-implementation
       :description "Find implementations of identifier at point")
      ("t" "Find type definition" eglot-find-typeDefinition
       :description "Find type definition of identifier at point")
      ("D" "Find declaration" eglot-find-declaration
       :description "Find declaration of identifier at point")]]
    ["Code actions"
     [("a" "Code actions" eglot-code-actions)
      ("f" "Format buffer" eglot-format-buffer)
      ("F" "Format region" eglot-format)]
     [("R" "Rename symbol" eglot-rename)]]
    ["Diagnostics"
     [("d" "Show all errors" flycheck-list-errors)
      ("n" "Next error" flycheck-next-error)
      ("p" "Previous error" flycheck-previous-error)
      ("v" "Verify setup" flycheck-verify-setup)]]
    ["Server"
     ("s" "Commands" eglot-server-menu)]))

(use-package eglot-booster
  :ensure t
  (:host github :repo "jesse-c/eglot-booster")
  :after eglot
  ;; :custom
  ;; (eglot-booster-executable "~/src/github.com/jesse-c/emacs-lsp-booster/target/release/emacs-lsp-booster")
  :config
  (eglot-booster-mode))


;; Undo

(setq undo-limit        (* 10  1024 1024))   ;; 10 MB  (default 160 KB)
(setq undo-strong-limit (* 100 1024 1024))   ;; 100 MB (default 240 KB)
(setq undo-outer-limit  (* 1024 1024 1024))  ;; 1 GB   (default 24 MB)

(use-package undo-fu
  :ensure t)

(use-package undo-fu-session
  :after undo-fu
  :config
  (undo-fu-session-global-mode))

(use-package vundo
  :ensure t
  (:host github :repo "casouri/vundo")
  :defer 1
  :custom
  (vundo-glyph-alist vundo-unicode-symbols)
  (vundo-compact-display t))

;; Formatting

(use-package apheleia
  :config
  (apheleia-global-mode +1)
  ;; NOTE: these deno fmt mappings for JSON/TS/TSX are global. Prettier-based
  ;; repos (e.g. swapcommerce/window-shop-monorepo) override them per-project
  ;; via a checked-in .dir-locals.el that sets `apheleia-formatter' to
  ;; `prettier', because deno fmt's style diverges from Prettier and fails
  ;; those repos' lint. If you add more Prettier repos, add a .dir-locals.el
  ;; there too rather than changing these globals.
  (add-to-list 'apheleia-formatters '(denofmt-json . ("deno" "fmt" "--indent-width" "2" "--ext" "json" "-")))
  (add-to-list 'apheleia-mode-alist '(json-mode . denofmt-json))
  (add-to-list 'apheleia-mode-alist '(json-ts-mode . denofmt-json))
  (add-to-list 'apheleia-formatters '(denofmt-ts . ("deno" "fmt" "--ext" "ts" "-")))
  (add-to-list 'apheleia-formatters '(denofmt-tsx . ("deno" "fmt" "--ext" "tsx" "-")))
  (add-to-list 'apheleia-mode-alist '(typescript-ts-mode . denofmt-ts))
  (add-to-list 'apheleia-mode-alist '(tsx-ts-mode . denofmt-tsx))
  (add-to-list 'apheleia-mode-alist '(python-base-mode . ruff))
  (add-to-list 'apheleia-formatters '(fish-indent . ("fish_indent")))
  (add-to-list 'apheleia-mode-alist '(fish-mode . fish-indent))
  (add-to-list 'apheleia-mode-alist '(ruby-ts-mode . rufo))
  (add-to-list 'apheleia-mode-alist '(emacs-lisp-mode . nil))
  (add-to-list 'apheleia-formatters '(stylua . ("stylua" "--indent-type" "Spaces" "--indent-width" "2" "-")))
  (add-to-list 'apheleia-mode-alist '(lua-mode . stylua))
  (add-to-list 'apheleia-mode-alist '(lua-ts-mode . stylua)))

;; Scrolling

(pixel-scroll-precision-mode) ;; Smooth scrolling

(setq scroll-conservatively 0
      scroll-step 0
      scroll-margin 0
      scroll-preserve-screen-position t)

;; Use ESC as universal get me out of here command
(define-key key-translation-map (kbd "ESC") (kbd "C-g"))

;; Tab-bar
(use-package tab-bar
  :ensure nil ;; built-in
  :demand t
  :custom
  (tab-bar-tab-hints t) ;; Show tab numbers
  (tab-bar-show t)
  (tab-bar-new-tab-choice "*scratch*")
  :config
  (require 'seq)
  (require 'subr-x)
  ;; Show named groups without changing the other tab-bar controls.
  (setq tab-bar-format
        (mapcar (lambda (item)
                  (if (eq item 'tab-bar-format-tabs)
                      'tab-bar-format-tabs-groups
                    item))
                tab-bar-format))
  (tab-bar-mode 1)

  (defun my/tab-group-assign (&optional group-name tab-number)
    "Assign GROUP-NAME to TAB-NUMBER, defaulting to the current tab.
Interactively, use the built-in group prompt and numeric prefix argument.
An empty GROUP-NAME removes the assignment."
    (interactive (list nil current-prefix-arg))
    (if group-name
        (tab-bar-change-tab-group group-name tab-number)
      (let ((current-prefix-arg tab-number))
        (call-interactively #'tab-bar-change-tab-group))))

  (defun my/tab-group-unassign (&optional tab-number)
    "Remove TAB-NUMBER from its group without moving it.
Default to the current tab. A numeric prefix targets another tab."
    (interactive "P")
    (let ((tab-bar-tab-post-change-group-functions
           (remq #'tab-bar-move-tab-to-group tab-bar-tab-post-change-group-functions)))
      (my/tab-group-assign "" (when tab-number (prefix-numeric-value tab-number)))))

  (defun my/tab-group-move (&optional tab)
    "Move TAB beside its group using the built-in command.
TAB defaults to the current tab."
    (interactive)
    (tab-bar-move-tab-to-group tab))

  (defun my/tab-group-assign-and-move (&optional group-name tab-number)
    "Assign GROUP-NAME to TAB-NUMBER, then move that tab beside its group.
Interactively, prompt for a group and use the numeric prefix to target a tab.
TAB-NUMBER defaults to the current tab."
    (interactive (list nil current-prefix-arg))
    (let* ((tabs (funcall tab-bar-tabs-function))
           (tab (if tab-number
                    (nth (1- (prefix-numeric-value tab-number)) tabs)
                  (seq-find (lambda (tab) (eq (car tab) 'current-tab)) tabs))))
      (unless tab (user-error "No tab at position %s" tab-number))
      (my/tab-group-assign group-name tab-number)
      (my/tab-group-move tab)))

  (defun my/tab-group--ordered-tabs (tabs)
    "Return TABS with unassigned tabs first and each group contiguous.
Preserve group order by first appearance and tab order within each group.
Reuse the original tab objects without modifying TABS."
    (let ((groups (make-hash-table :test #'equal)) order unassigned)
      (dolist (tab tabs)
        (let ((group (alist-get 'group tab)))
          (if (not group)
              (push tab unassigned)
            (unless (gethash group groups) (push group order))
            (push tab (gethash group groups)))))
      (append (nreverse unassigned)
              (mapcan (lambda (group) (nreverse (gethash group groups)))
                      (nreverse order)))))

  (defun my/tab-group-move-all ()
    "Arrange all tabs in this frame with unassigned tabs first.
Make assigned groups contiguous, ordered by their first appearance.
Preserve order within groups and keep the current tab selected."
    (interactive)
    (tab-bar-tabs-set (my/tab-group--ordered-tabs (funcall tab-bar-tabs-function)))
    (force-mode-line-update))

  (defcustom my/tab-group-icons nil
    "Unicode icons keyed by tab group name, used only in displayed labels."
    :type '(alist :key-type string :value-type string)
    :group 'tab-bar)

  (defun my/tab-group--renamed-tabs (tabs old-name new-name)
    "Return TABS with group OLD-NAME renamed to NEW-NAME.
Copy only the renamed tabs, leaving TABS unmodified."
    (mapcar (lambda (tab)
              (if (equal (alist-get 'group (cdr tab)) old-name)
                  (cons (car tab)
                        (mapcar (lambda (entry)
                                  (if (eq (car-safe entry) 'group)
                                      (cons 'group new-name)
                                    entry))
                                (cdr tab)))
                tab))
            tabs))

  (defun my/tab-group-rename (new-name &optional old-name)
    "Rename group OLD-NAME to NEW-NAME, defaulting to the current tab's group.
Every tab in the group is renamed and keeps its position. The group's
icon moves with it. Refuse a NEW-NAME that's empty or already a group."
    (interactive
     (let ((group (funcall tab-bar-tab-group-function (tab-bar--current-tab))))
       (unless group (user-error "Assign this tab to a group first"))
       (list (read-string (format "Rename group %s to: " group) nil nil group)
             group)))
    (let* ((tabs (funcall tab-bar-tabs-function))
           (old-name (or old-name
                         (funcall tab-bar-tab-group-function (tab-bar--current-tab))))
           (new-name (string-trim new-name)))
      (unless old-name (user-error "Assign this tab to a group first"))
      (when (string-empty-p new-name) (user-error "Group name can't be empty"))
      (unless (equal new-name old-name)
        (when (seq-some (lambda (tab) (equal (alist-get 'group (cdr tab)) new-name)) tabs)
          (user-error "Group %s already exists" new-name))
        (tab-bar-tabs-set (my/tab-group--renamed-tabs tabs old-name new-name))
        (when-let* ((icon (alist-get old-name my/tab-group-icons nil nil #'equal)))
          (customize-save-variable
           'my/tab-group-icons
           (cons (cons new-name icon)
                 (assoc-delete-all old-name (copy-tree my/tab-group-icons)))))
        (force-mode-line-update t))))

  (defconst my/tab-group-icon-choices
    '(("None (clear icon)" . "")
      ("◇  Diamond outline" . "◇")
      ("◆  Diamond" . "◆")
      ("●  Circle" . "●")
      ("○  Circle outline" . "○")
      ("▣  Square" . "▣")
      ("⌂  Home" . "⌂")
      ("⚙  Gear" . "⚙")
      ("★  Star" . "★")
      ("☆  Star outline" . "☆")
      ("⚑  Flag" . "⚑")
      ("☰  List" . "☰")
      ("✓  Check" . "✓")
      ("λ  Lambda" . "λ"))
    "Compact Unicode symbols offered by `my/tab-group-set-icon'.")

  (defun my/tab-group-set-icon (icon &optional group-name)
    "Set ICON for GROUP-NAME, defaulting to the current tab's group.
Interactively, pick a displayable Unicode symbol or clear the icon.
An empty ICON clears the assignment. Save selections to `custom-file'.
Group names and tab order are unchanged."
    (interactive
     (let* ((tab (seq-find (lambda (tab) (eq (car tab) 'current-tab))
                           (funcall tab-bar-tabs-function)))
            (group (funcall tab-bar-tab-group-function tab)))
       (unless group (user-error "Assign this tab to a group first"))
       (let* ((choices (seq-filter
                        (lambda (choice)
                          (or (string-empty-p (cdr choice))
                              (and (= (char-width (string-to-char (cdr choice))) 1)
                                   (char-displayable-p (string-to-char (cdr choice))))))
                        my/tab-group-icon-choices))
              (choice (completing-read (format "Icon for %s: " group)
                                       choices nil t)))
         (list (cdr (assoc choice choices)) group))))
    (let* ((tab (seq-find (lambda (tab) (eq (car tab) 'current-tab))
                          (funcall tab-bar-tabs-function)))
           (group (or group-name (funcall tab-bar-tab-group-function tab)))
           (icons (copy-tree my/tab-group-icons)))
      (unless group (user-error "Assign this tab to a group first"))
      (unless (and (stringp icon)
                   (or (string-empty-p icon)
                       (and (= (length icon) 1)
                            (= (char-width (string-to-char icon)) 1)
                            (char-displayable-p (string-to-char icon)))))
        (user-error "Use one displayable single-column Unicode symbol"))
      (if (string-empty-p icon)
          (setq icons (assoc-delete-all group icons))
        (setf (alist-get group icons nil nil #'equal) icon))
      (customize-save-variable 'my/tab-group-icons icons)
      (force-mode-line-update t)))

  (defun my/tab-group-awaiting-input-p (group-name)
    "Non-nil if any tab in GROUP-NAME has an agent waiting on input."
    (when (and group-name
               (bound-and-true-p my/agent-shell-awaiting-buffers)
               (fboundp 'my/tab-bar-tab-awaiting-input-p))
      (seq-some (lambda (tab)
                  (and (equal group-name (funcall tab-bar-tab-group-function tab))
                       (my/tab-bar-tab-awaiting-input-p tab)))
                (funcall tab-bar-tabs-function))))

  (defun my/tab-group-format (tab i &optional current-p)
    "Format TAB's group with its icon and aggregated agent attention colour.
Preserve the built-in group styling and numeric hint for I and CURRENT-P."
    (let* ((group (funcall tab-bar-tab-group-function tab))
           (icon (alist-get group my/tab-group-icons nil nil #'equal))
           (name (tab-bar-tab-group-format-default tab i current-p))
           (label (if icon
                      (concat (propertize (concat icon " ") 'face
                                          (if current-p 'tab-bar-tab-group-current
                                            'tab-bar-tab-group-inactive))
                              name)
                    name)))
      (when (my/tab-group-awaiting-input-p group)
        (add-face-text-property 0 (length label)
                                'my/tab-bar-tab-awaiting-input nil label))
      label))

  (setq tab-bar-tab-group-format-function #'my/tab-group-format))

(global-tab-line-mode)

(global-set-key (kbd "C-<tab>") #'tab-bar-switch-to-next-tab)
(global-set-key (kbd "C-S-<tab>") #'tab-bar-switch-to-prev-tab)

;; Actions

(use-package consult
  :defer 1
  :after (xref)
  :custom
  (consult-async-input-debounce 0.1)  ; Wait n ms after typing before searching.
  (consult-async-input-throttle 0.15) ; Start at most one search every n ms.
  (consult-async-refresh-delay 0.1)   ; Refresh candidates at most every n ms.
  ;; Replace bindings. Lazily loaded by `use-package'.
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ("C-c h" . consult-history)
         ("C-c k" . consult-kmacro)
         ("C-c m" . consult-man)
         ("C-c i" . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
         ("s-b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
         ;; M-g bindings in `goto-map'
         ("M-g e" . consult-compile-error)
         ("M-g f" . consult-flycheck)
         ("M-g g" . consult-goto-line)             ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings in `search-map'
         ("M-s d" . consult-fd)                  ;; Alternative: consult-find
         ("M-s c" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
         ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)                 ;; orig. next-matching-history-element
         ("M-r" . consult-history))                ;; orig. previous-matching-history-element

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Tweak the register preview for `consult-register-load',
  ;; `consult-register-store' and the built-in commands.  This improves the
  ;; register formatting, adds thin separator lines, register sorting and hides
  ;; the window mode line.
  (advice-add #'register-preview :override #'consult-register-window)
  (setq register-preview-delay 0.5)

  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 any))

  ;; Default project search (the "Search" entry) respects .gitignore and skips
  ;; hidden files.  Use "Search (all)" (S) to include hidden/gitignored files.
  (setq consult-ripgrep-args
        "rg --null --line-buffered --color=never --max-columns=1000 --path-separator /\
         --smart-case --no-heading --with-filename --line-number")

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<")) ;; "C-+"

(use-package consult-xref-stack
  :ensure t
  (:host github :repo "brett-lempereur/consult-xref-stack")
  :after consult
  :commands consult-xref-stack-backward)

(use-package consult-flycheck
  :after (consult flycheck))

(use-package consult-org-roam
  :after (consult org-roam)
  :init
  ;; `consult-org-roam-buffer--with-title' can run before its items
  ;; function has populated this cache. The package uses the variable
  ;; without declaring it, which otherwise causes node visits to fail
  ;; when switching buffers.
  (defvar org-roam-buffer-open-buffer-list nil)
  :config
  (consult-org-roam-mode 1)
  :custom
  ;; Use `ripgrep' for searching with `consult-org-roam-search'
  (consult-org-roam-grep-func #'consult-ripgrep))

(use-package consult-yasnippet
  :after (consult yasnippet))

(use-package consult-eglot
  :after (consult eglot))

(use-package consult-eglot-embark
  :after (consult eglot consult-eglot)
  :config
  (defun my/toggle-consult-eglot-embark-mode ()
    "Toggle consult-eglot-embark-mode based on buffer Eglot status."
    (cond
     ((eglot-managed-p)
      (consult-eglot-embark-mode 1))  ;; Enable when buffer is managed by Eglot
     (t
      (consult-eglot-embark-mode -1)))) ;; Disable when buffer is not managed by Eglot
  :hook
  (eglot-managed-mode . my/toggle-consult-eglot-embark-mode))

(use-package consult-todo
  :after (consult hl-todo))

(use-package consult-gh
  :after (consult forge ghub magit pr-review)
  :defer t
  ;; :config
  ;; Disabled, as currently having issues
  ;; (consult-gh-with-pr-review-mode +1))
  :commands
  (consult-gh-auth-switch
   consult-gh-repo-list
   consult-gh-issue-list
   consult-gh-pr-list
   consult-gh-search-repos
   consult-gh-search-issues
   consult-gh-search-prs
   consult-gh-search-code
   consult-gh-find-file
   consult-gh-repo-create
   consult-gh-issue-create
   consult-gh-pr-create
   consult-gh-dashboard
   consult-gh-notifications
   consult-gh-workflow-list
   consult-gh-workflow-run
   consult-gh-run-list
   consult-gh-run-rerun))

(use-package consult-gh-embark
  :after consult-gh
  :config
  (consult-gh-embark-mode +1))

(use-package consult-gh-forge
  :disabled
  :after (consult-gh forge ghub magit)
  :config
  (consult-gh-forge-mode +1))

(use-package consult-gh-transient
  :ensure nil
  :after consult-gh)

(use-package consult-ghq
  :after (consult affe))

(use-package consult-project-extra
  ;; Suggested bindings
  ;; :bind
  ;; (("C-c p f" . consult-project-extra-find)
  ;;  ("C-c p o" . consult-project-extra-find-other-window)))
  :after (consult flycheck))

(use-package embark
  :after (evil evil-collection)
  :commands (embark-act embark-dwim embark-bindings)
  :bind
  ("C-:" . embark-act)
  ("C-;" . embark-dwim)
  (:map minibuffer-local-map
        ("C-c e" . embark-export))
  (:map vertico-map
        ("C-c e" . embark-export))
  :config
  ;; Tip: after invoking avy (e.g. C-'), press "." at the next candidate
  ;; to run embark-act at that location without moving point there first.
  (defun my/avy-action-embark (pt)
    (unwind-protect
        (save-excursion (goto-char pt) (embark-act))
      (select-window (cdr (ring-ref avy-ring 0))))
    t)
  (with-eval-after-load 'avy
    (setf (alist-get ?. avy-dispatch-alist) 'my/avy-action-embark))

  (defun my/embark-pytest-def-p ()
    "Return non-nil if point is inside a Python test function in a test_*.py file and python-ts-mode is active."
    (and buffer-file-name
         (string-match-p "/test_.*\\.py\\'" buffer-file-name)
         (eq major-mode 'python-ts-mode)
         (require 'treesit nil t)
         (treesit-ready-p 'python)
         (let* ((node (treesit-node-at (point)))
                (func-node (when node
                             (treesit-parent-until
                              node
                              (lambda (n)
                                (string= (treesit-node-type n) "function_definition"))))))
           (when func-node
             (let* ((name-node (treesit-node-child-by-field-name func-node "name"))
                    (func-name (and name-node (treesit-node-text name-node))))
               (and func-name (string-prefix-p "test_" func-name)))))))

  (defun my/embark-python-pytest-run-def-at-point ()
    "Run pytest on the test function at point using treesit."
    (interactive)
    (if (my/embark-pytest-def-p)
        (call-interactively #'python-pytest-run-def-at-point-treesit)
      (user-error "Not on a Python test function in a test_*.py file")))

  (defun my/embark-rust-test-def-p ()
    "Return non-nil if point is inside a Rust test function and rust-ts-mode is active."
    (and buffer-file-name
         (string-match-p "\\.rs\\'" buffer-file-name)
         (eq major-mode 'rust-ts-mode)
         (require 'treesit nil t)
         (treesit-ready-p 'rust)
         (let* ((node (treesit-node-at (point)))
                (func-node (when node
                             (treesit-parent-until
                              node
                              (lambda (n) (equal (treesit-node-type n) "function_item"))))))
           (when func-node
             ;; Check if function has #[test] or #[cfg(test)] attribute
             (let ((func-start (treesit-node-start func-node))
                   (func-text (treesit-node-text func-node)))
               (save-excursion
                 (goto-char func-start)
                 (forward-line -10) ; Look backwards for attributes
                 (re-search-forward "#\\[\\(test\\|cfg(test)\\)\\]" func-start t)))))))

  (defun my/embark-rust-cargo-test-def-at-point ()
    "Run cargo test on the test function at point using treesit."
    (interactive)
    (if (my/embark-rust-test-def-p)
        (let* ((node (treesit-node-at (point)))
               (func-node (treesit-parent-until
                           node
                           (lambda (n) (equal (treesit-node-type n) "function_item"))))
               (name-node (when func-node
                            (treesit-node-child-by-field-name func-node "name")))
               (func-name (when name-node (treesit-node-text name-node))))
          (if func-name
              ;; Run cargo test directly with the function name
              (let ((default-directory (or (locate-dominating-file default-directory "Cargo.toml") default-directory)))
                (compile (format "cargo test %s" (shell-quote-argument func-name))))
            (user-error "Could not determine test function name")))
      (user-error "Not on a Rust test function")))

  (defun my/embark-test-def-at-point ()
    "Run appropriate test command based on major mode."
    (interactive)
    (cond
     ((eq major-mode 'python-ts-mode)
      (my/embark-python-pytest-run-def-at-point))
     ((eq major-mode 'rust-ts-mode)
      (my/embark-rust-cargo-test-def-at-point))
     (t
      (user-error "No test runner configured for %s" major-mode))))

  (define-key embark-identifier-map (kbd "T") #'my/embark-test-def-at-point)

  ;; Follow a footnote like a link, between its reference and definition.
  (dolist (type '(org-footnote-reference org-footnote-definition))
    (add-to-list 'embark-default-action-overrides (cons type #'org-footnote-action))))

(use-package embark-consult
  :after (embark consult)
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;;; Whitespace
(setq-default indent-tabs-mode nil)

(setq-default tab-width 2)
(setq-default standard-indent 2)
(setq-default evil-shift-width 2)

(use-package dtrt-indent
  :diminish
  :config
  (dtrt-indent-global-mode t))

(setq require-final-newline t) ;; Add new line in the end of a file on save.
(setq-default show-trailing-whitespace nil) ;; By default, don't underline trailing spaces

;; Delete trailing spaces
;; (add-hook 'before-save-hook #'delete-trailing-whitespace)
;; Prefer ws-butler as it's aware about unchanged vs changed trailing
;; whitespace.
(use-package ws-butler
  :hook
  (prog-mode . ws-butler-mode)
  (text-mode . ws-butler-mode))

;; Setting default coding system
;; https://github.com/shfx/emacs.d/blob/8715ced2c49ba2f693ad965f2c0b4c1b44c829c8/README.org#setting-default-coding-system
(set-language-environment 'utf-8)
(setq locale-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-selection-coding-system 'utf-8)
(prefer-coding-system 'utf-8)

;; Cursors

;; If you have several windows visible, Emacs draws a cursor in each of them,
;; even the ones you’re not working in. It also highlights selections in
;; non-focused windows.
(setq-default cursor-in-non-selected-windows nil)
(setq highlight-nonselected-windows nil)

;; Font/Typography
(add-to-list 'default-frame-alist '(font . "JetBrains Mono 12"))

;; Assume left-to-right text everywhere and skip the bidirectional parenthesis
;; algorithm.
(setq-default bidi-display-reordering 'left-to-right
              bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)

;; Emacs normally fontifies (syntax-highlights) text even while you’re actively
;; typing. This can cause micro-stutters, especially in tree-sitter modes or
;; large buffers.
(setq redisplay-skip-fontification-on-input t)

;; Avoid font-cache compaction pauses at the cost of increased memory
;; usage.
(setq inhibit-compacting-font-caches t)

;; Show matching parentheses shortly after point becomes idle.
(setq show-paren-delay 0.05)

(global-set-key (kbd "C-=") 'text-scale-increase)
(global-set-key (kbd "C--") 'text-scale-decrease)

;; Initial frame content
(setq inhibit-splash-screen t) ;; No startup screen
(setq inhibit-startup-message t) ;; No startup message
(setq initial-scratch-message nil) ;; Empty scratch buffer

;; Keyboard-centric user interface
(scroll-bar-mode  -1)
(tool-bar-mode    -1)
(tooltip-mode     -1)
(when (featurep 'tty-child-frames)
  (tty-tip-mode 1))
(menu-bar-mode    -1)
(setq visible-bell 1)

(setq confirm-kill-emacs 'y-or-n-p); ;; y and n instead of yes and no when quitting
(fset 'yes-or-no-p 'y-or-n-p)

;; https://emacsredux.com/blog/2025/06/01/let-s-make-keyboard-quit-smarter/
(define-advice keyboard-quit
    (:around (quit) quit-current-context)
  "Quit the current context.

When there is an active minibuffer and we are not inside it close
it.  When we are inside the minibuffer use the regular
`minibuffer-keyboard-quit' which quits any active region before
exiting.  When there is no minibuffer `keyboard-quit' unless we
are defining or executing a macro."
  (if (active-minibuffer-window)
      (if (minibufferp)
          (minibuffer-keyboard-quit)
        (abort-recursive-edit))
    (unless (or defining-kbd-macro
                executing-kbd-macro)
      (funcall-interactively quit))))

(use-package repeat
  :ensure nil
  :hook (after-init . repeat-mode)
  :custom
  (repeat-too-dangerous '(kill-this-buffer))
  (repeat-exit-timeout 5))

;; Ligatures
;; https://github.com/mickeynp/ligature.el/wiki#jetbrains-mono
(use-package ligature
  :demand t
  :config
  (ligature-set-ligatures 'prog-mode '("--" "---" "==" "===" "!=" "!==" "=!="
                                       "=:=" "=/=" "<=" ">=" "&&" "&&&" "&=" "++" "+++" "***" ";;" "!!"
                                       "??" "???" "?:" "?." "?=" "<:" ":<" ":>" ">:" "<:<" "<>" "<<<" ">>>"
                                       "<<" ">>" "||" "-|" "_|_" "|-" "||-" "|=" "||=" "##" "###" "####"
                                       "#{" "#[" "]#" "#(" "#?" "#_" "#_(" "#:" "#!" "#=" "^=" "<$>" "<$"
                                       "$>" "<+>" "<+" "+>" "<*>" "<*" "*>" "</" "</>" "/>" "<!--" "<#--"
                                       "-->" "->" "->>" "<<-" "<-" "<=<" "=<<" "<<=" "<==" "<=>" "<==>"
                                       "==>" "=>" "=>>" ">=>" ">>=" ">>-" ">-" "-<" "-<<" ">->" "<-<" "<-|"
                                       "<=|" "|=>" "|->" "<->" "<~~" "<~" "<~>" "~~" "~~>" "~>" "~-" "-~"
                                       "~@" "[||]" "|]" "[|" "|}" "{|" "[<" ">]" "|>" "<|" "||>" "<||"
                                       "|||>" "<|||" "<|>" "..." ".." ".=" "..<" ".?" "::" ":::" ":=" "::="
                                       ":?" ":?>" "//" "///" "/*" "*/" "/=" "//=" "/==" "@_" "__" "???"
                                       "<:<" ";;;"))
  ;; Don't enable globally, for performance
  ;; (global-ligature-mode t)
  :hook
  (prog-mode . ligature-mode))

;; Default frame size
(add-to-list 'default-frame-alist '(height . 100))
(add-to-list 'default-frame-alist '(width . 120))

;;; File system

;; Don't bother with auto save and backups
(setq auto-save-default nil) ;; stop creating #autosave# files
(setq make-backup-files nil) ;; stop creating backup~ files

(setq auto-save-file-name-transforms '((".*" "~/.config/emacs/auto-save-list/" t)))
(setq create-lockfiles nil)

(defun my/copy-buffer-name ()
  "Copy the buffer name."
  (interactive)
  (kill-new (buffer-file-name)))

(defun my/copy-project-buffer-name ()
  "Copy the buffer name relative to the project."
  (interactive)
  (kill-new (file-relative-name buffer-file-name (my/project-root))))

(recentf-mode t)

(save-place-mode 1)

(use-package dired
  :ensure nil
  :commands (dired)
  :custom
  ;; macOS ships BSD `ls`, which rejects GNU options like
  ;; `--group-directories-first` and `--dired`. Prefer GNU coreutils'
  ;; `gls` (`brew install coreutils`) when present, else fall back to
  ;; BSD-safe switches and suppress the `--dired` flag.
  (dired-listing-switches
   (if (or (not (eq system-type 'darwin)) (executable-find "gls"))
       "-agho --group-directories-first"
     "-agho"))
  (dired-kill-when-opening-new-dired-buffer t)
  (dired-dwim-target t)
  (dired-recursive-copies 'always)
  (dired-create-destination-dirs 'ask)
  (dired-clean-confirm-killing-deleted-buffers nil)
  (dired-mouse-drag-files t)
  :hook
  (dired-mode . dired-hide-details-mode)
  :config
  (when (eq system-type 'darwin)
    (if (executable-find "gls")
        (setq insert-directory-program "gls"
              dired-use-ls-dired t)
      (setq dired-use-ls-dired nil)))
  (defun my/dired-evil-copy-filename-bindings ()
    "Bind Dired filename-copy commands after Evil integrations are loaded."
    (evil-define-key 'normal dired-mode-map
      "y" #'dired-copy-filename-as-kill
      "Y" (lambda () (interactive) (dired-copy-filename-as-kill 0))))
  (my/dired-evil-copy-filename-bindings)
  ;; evil-collection's Dired integration also binds `Y`, and it may load
  ;; after this deferred Dired configuration.
  ;;
  ;; Reapply our absolute-path binding once that integration has
  ;; installed its bindings.
  (with-eval-after-load 'evil-collection-dired
    (my/dired-evil-copy-filename-bindings)))

;; Themes
(defun my/theme-by-current-theme ()
  "Get the light or dark theme based on the current theme."
  (interactive)
  (let ((appearance (my/get-macos-appearance)))
    (cond
     ((eq appearance 'dark) 'mocha)
     ((eq appearance 'light) 'latte))))

(defun my/load-theme-by-current-theme ()
  "Load the right theme based on the current system theme."
  (interactive)
  (progn
    (setq catppuccin-flavor (my/theme-by-current-theme))
    (load-theme 'catppuccin t)
    (when (fboundp 'my/set-diff-hl-bg-for-theme)
      (my/set-diff-hl-bg-for-theme))))

(defun my/get-macos-appearance ()
  "Get macOS appearance, returns 'dark or 'light."
  (if (string-match-p "Dark"
                      (shell-command-to-string "defaults read -g AppleInterfaceStyle 2>/dev/null"))
      'dark
    'light))

(defun my/disable-all-themes ()
  "Disable all enabled themes."
  (interactive)
  ;; List of enabled Custom Themes, highest precedence
  ;; first.
  (dolist (theme custom-enabled-themes)
    (disable-theme theme)))

(defun my/disable-and-load-theme (theme)
  "Disable all themes and then load theme THEME."
  (interactive)
  (my/disable-all-themes)
  (load-theme theme))

(defun my/catppuccin-set-and-reload (flavour)
  "Sets the Catppuccin FLAVOUR and then reloads the theme."
  (interactive)
  (progn
    (setq catppuccin-flavor flavour)
    (catppuccin-reload)))

(defun my/catppuccin-latte ()
  "Set the Catppuccin latte flavour and then reloads the theme."
  (interactive)
  (my/catppuccin-set-and-reload 'latte))

(defun my/catppuccin-mocha ()
  "Set the Catppuccin mocha flavour and then reloads the theme."
  (interactive)
  (my/catppuccin-set-and-reload 'mocha))

(use-package catppuccin-theme
  :config
  (my/load-theme-by-current-theme))

;; Icons

(use-package nerd-icons-dired
  :after (nerd-icons)
  :hook (dired-mode . nerd-icons-dired-mode))

(use-package nerd-icons
  :custom
  (nerd-icons-font-family "JetBrainsMono Nerd Font Mono"))

(use-package nerd-icons-completion
  :after nerd-icons
  :config
  (nerd-icons-completion-mode))

(use-package kind-icon
  :after corfu
  :custom
  (kind-icon-default-face 'corfu-default) ; to compute blended backgrounds correctly
  :config
  ;; Wrap kind-icon to also show completion source with icons
  (defun my/kind-icon-with-source (metadata)
    "Show kind icon and completion source icon together."
    (let ((kind-formatter (kind-icon-margin-formatter metadata))
          (source-icon (cond
                        ((eq (completion-metadata-get metadata 'category) 'eglot-capf) "server-network")
                        ((eq (completion-metadata-get metadata 'category) 'cape-file) "file-document-outline")
                        ((eq (completion-metadata-get metadata 'category) 'cape-dabbrev) "format-text")
                        ((eq (completion-metadata-get metadata 'category) 'tempel) "code-braces")
                        ((eq (completion-metadata-get metadata 'category) 'codeium) "robot")
                        (t nil))))
      (if source-icon
          (lambda (cand)
            (concat (funcall kind-formatter cand)
                    " "
                    (propertize " " 'display
                                (svg-lib-icon source-icon nil
                                              :height 0.85
                                              :scale 1
                                              :face 'font-lock-comment-face))
                    " "))
        kind-formatter)))

  ;; TODO:
  ;; (add-to-list 'corfu-margin-formatters #'my/kind-icon-with-source)
  (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter))

;;; Completion

(use-package vertico
  :custom
  (vertico-cycle t)
  :init
  (vertico-mode))

(use-package vertico-directory
  :ensure nil
  :after vertico
  ;; Tip: M-DEL deletes one path component at a time when navigating
  ;; files, e.g. ~/foo/bar/baz → ~/foo/bar/ instead of
  ;; letter-by-letter.
  :bind (:map vertico-map
              ("M-DEL" . vertico-directory-delete-word)))

(use-package vertico-posframe
  :custom
  (vertico-posframe-parameters
   '((left-fringe . 4)
     (right-fringe . 4)
     (internal-border-width . 4)))
  (vertico-multiform-commands
   '((treemacs (:not posframe))
     (consult-line (:not posframe))
     (consult-ripgrep (:not posframe))
     (t posframe)))
  :config
  ;; The `child-frame-border' face is unspecified by default, so posframe falls
  ;; back to the frame background colour, making the border invisible.
  ;;
  ;; The ;; border appears on first use (posframe caches the frame) but disappears
  ;; whenever the frame is recreated (e.g. after a theme reload or resize).
  ;;
  ;; Fix it by explicitly setting the border to Catppuccin's `surface1` each time the
  ;; theme loads, so it stays correct across both Mocha (dark) and Latte (light).
  (defun my/set-posframe-border ()
    (set-face-attribute 'child-frame-border nil
                        :background (catppuccin-get-color 'surface1)))
  (add-hook 'after-load-theme-hook #'my/set-posframe-border)
  (my/set-posframe-border)
  (vertico-posframe-mode 1))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles basic partial-completion)))))

;; CAPF

(use-package dabbrev
  :ensure nil
  :config
  (add-to-list 'dabbrev-ignored-buffer-regexps "\\` ")
  ;; Available since Emacs 29 (Use `dabbrev-ignored-buffer-regexps' on older Emacs)
  (add-to-list 'dabbrev-ignored-buffer-modes 'authinfo-mode)
  (add-to-list 'dabbrev-ignored-buffer-modes 'doc-view-mode)
  (add-to-list 'dabbrev-ignored-buffer-modes 'pdf-view-mode)
  (add-to-list 'dabbrev-ignored-buffer-modes 'tags-table-mode))

(use-package corfu
  :after (dabbrev tempel tempel-collection)
  :defer 0.5
  :custom
  (corfu-auto t)
  ;; We need to at least allow `qt`
  (corfu-auto-prefix 2)
  (corfu-auto-delay 0.3)
  (corfu-popupinfo-delay 0.1)
  (corfu-cycle t)                ;; Enable cycling for `corfu-next/previous'
  (corfu-quit-at-boundary nil)   ;; Never quit at completion boundary
  (corfu-quit-no-match t)        ;; Quit when there is no match
  (corfu-preview-current t)
  (corfu-preselect 'prompt)      ;; Pres-elect the prompt
  ;; `show', not nil since tempel snippet names (`qt', `src', ...) are the
  ;; candidate label itself, so a bare `nil' treats them as an exact
  ;; match with nothing left to complete and never pops the UI.
  (corfu-on-exact-match 'show)
  (corfu-separator ?\s)          ;; Orderless field separator
  (global-corfu-minibuffer t)    ;; Enable Corfu in the minibuffer
  :init
  ;; Load corfu extensions
  (require 'corfu-info)
  (require 'corfu-popupinfo)
  (corfu-popupinfo-mode)
  (add-hook 'emacs-startup-hook
            (lambda ()
              (run-with-idle-timer 0.5 nil #'global-corfu-mode)))
  :bind (:map corfu-map
              ("S-SPC"      . corfu-insert-separator)
              ("TAB"        . corfu-next)
              ([tab]        . corfu-next)                ;; In case "TAB" doesn't work
              ("S-TAB"      . corfu-previous)
              ([backtab]    . corfu-previous)            ;; In case "S-TAB" does't work
              ("RET"        . corfu-insert)
              ("M-g"        . corfu-info-location)       ;; Jump to definition
              ("M-h"        . corfu-info-documentation)) ;; Show documentation
  :hook
  (eshell-mode . (lambda ()
                   (setq-local corfu-auto nil)
                   (corfu-mode))))

(use-package cape
  :after corfu
  :demand t
  ;; Bind prefix keymap providing all Cape commands under a mnemonic key.
  ;; Press C-c p ? to for help.
  :bind ("C-c p" . cape-prefix-map)) ;; Alternative key: M-<tab>, M-p, M-+
;; Alternatively bind Cape commands individually.
;; :bind (("C-c p d" . cape-dabbrev)
;;        ("C-c p h" . cape-history)
;;        ("C-c p f" . cape-file)
;;        ...)
;; Add to the global default value of `completion-at-point-functions' which is
;; used by `completion-at-point'.  The order of the functions matters, the
;; first function returning a result wins.  Note that the list of buffer-local
;; completion functions takes precedence over the global list.

(after-packages (cape tempel corfu)
  ;; Global completion functions
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  ;; Add codeium if available
  (when (fboundp 'codeium-completion-at-point)
    (add-hook 'completion-at-point-functions #'codeium-completion-at-point))

  ;; Elisp mode: add cape-elisp-block for symbol completion
  (add-hook 'emacs-lisp-mode-hook
            (lambda ()
              (add-hook 'completion-at-point-functions #'cape-elisp-block nil t)))

  ;; Org/Markdown: add cape-elisp-block for code blocks
  (defun my/setup-cape-elisp-block ()
    "Add cape-elisp-block to completion-at-point-functions."
    (add-hook 'completion-at-point-functions #'cape-elisp-block nil t))

  (add-hook 'org-mode-hook #'my/setup-cape-elisp-block)
  (add-hook 'markdown-mode-hook #'my/setup-cape-elisp-block)

  ;; Various modes: add tempel and cape functions
  (defun my/setup-tempel-capf ()
    "Add tempel-complete to completion-at-point-functions."
    (add-hook 'completion-at-point-functions #'tempel-complete nil t))

  ;; Remove python-completion-at-point in python buffers (prefer eglot)
  (defun my/remove-python-capf ()
    "Remove python-completion-at-point to avoid duplicates with eglot."
    (remove-hook 'completion-at-point-functions #'python-completion-at-point t))

  (add-hook 'conf-mode-hook #'my/setup-tempel-capf)
  (add-hook 'prog-mode-hook #'my/setup-tempel-capf)
  (add-hook 'text-mode-hook #'my/setup-tempel-capf)
  (add-hook 'python-base-mode-hook #'my/remove-python-capf)
  (add-hook 'python-mode-hook #'my/remove-python-capf)
  (add-hook 'python-ts-mode-hook #'my/remove-python-capf))

(after-packages (cape eglot)
  ;; eglot-specific: wrap eglot capf with cape-wrap-buster to keep candidates fresh
  (advice-add 'eglot-completion-at-point :around #'cape-wrap-buster))

;; ElDoc

(use-package eldoc
  :ensure nil
  :config
  (global-eldoc-mode))

;; This package displays ElDoc documentations in a childframe. The
;; childframe is selectable and scrollable with mouse, even though the
;; cursor is hidden.
(use-package eldoc-box
  ;; Not only after Eglot, as Org buffers use it for Org-roam links.
  :after eldoc
  :diminish (eldoc-box-hover-mode eldoc-box-hover-at-point-mode)
  :custom
  (eldoc-box-clear-with-C-g t)
  :config
  (setf (alist-get 'internal-border-width eldoc-box-frame-parameters) 2)
  ;; Catppuccin sets eldoc-box-border to its own color which gets baked into
  ;; the frame-local child-frame-border face on every display. Override it
  ;; after each display and after theme changes to match vertico-posframe.
  (defun my/eldoc-box-set-border (frame)
    (when (frame-live-p frame)
      (set-face-background 'child-frame-border
        (catppuccin-get-color 'surface1)
        frame))
    frame)
  (advice-add 'eldoc-box--get-frame :filter-return #'my/eldoc-box-set-border)
  :hook
  (eglot-managed-mode . eldoc-box-hover-at-point-mode))

;;; Editor

(global-set-key (kbd "s-r") (lambda () (interactive) (revert-buffer t t)))

;; Navigation
(with-eval-after-load 'transient
  (transient-define-prefix nav-transient-menu ()
    "Navigation commands menu."
    [
     ["Changes"
      ("c" "Last change" evil-goto-last-change)
      ("p" "Previous hunk" diff-hl-previous-hunk)
      ("n" "Next hunk" diff-hl-next-hunk)]
     ["Things"
      ("g" "Imenu" consult-imenu)
      ("m" "Marks" consult-mark)
      ("t" "TODOs" consult-todo)]
     ["Position"
      ("b" "Jump backward" evil-jump-backward)
      ("f" "Jump forward" evil-jump-forward)
      ("w" "Goto word" avy-goto-word-0)
      ("j" "Go to char (timer)" avy-goto-char-timer)
      ("W" "Goto menu" casual-avy-tmenu)]]
    [["Xref"
      ("a" "Back" xref-go-back)
      ("o" "Forward" xref-go-forward)
      ("A" "Back / Stack" consult-xref-stack-backward)
      ("O" "Forward / Stack" consult-xref-stack-forward)
      ("d" "Definitions" xref-find-definitions)
      ("r" "References" xref-find-references)
      ("s" "Symbols" xref-find-apropos)
      ("D" "Definitions (buffer)" xref-find-definitions-buffer)
      ("R" "References (buffer)" xref-find-references-buffer)
      ("S" "Symbols (buffer)" xref-find-apropos-buffer)]
     ["Errors"
      ("I" "Previous error" flycheck-previous-error)
      ("i" "Next error" flycheck-next-error)
      ("e" "Goto format error" apheleia-goto-error)]
     ["Structure"
      ("," "Function beginning" beginning-of-defun)
      ("." "Function ending" end-of-defun)]
     ["Folds"
      ("zo" "Open" kirigami-open-fold)
      ("zc" "Close" kirigami-close-fold)
      ("za" "Toggle" kirigami-toggle-fold)
      ("zr" "Open all" kirigami-open-folds)
      ("zm" "Close all" kirigami-close-folds)]]))

(after-packages (evil transient)
  (evil-define-key 'normal 'global (kbd "s-u") #'nav-transient-menu)
  (evil-define-key 'motion 'global (kbd "s-u") #'nav-transient-menu))

(use-package xref
  :ensure nil
  :hook ((xref-after-return xref-after-jump) . recenter)
  :custom
  ;; Tip: Default functions that create buffers
  ;; (xref-show-xrefs-function #'xref-show-definitions-completing-read)
  ;; (xref-show-definitions-function #'xref-show-definitions-completing-read))
  (xref-history-storage 'xref-window-local-history)
  :config
  ;; Available in Emacs 31.1+.
  (when (fboundp 'global-xref-mouse-mode)
    (global-xref-mouse-mode 1)))

;; Helper commands for buffer-based xref (override consult-xref default)
(defun xref-find-definitions-buffer ()
  "Find definitions using the default xref buffer (bypasses consult-xref)."
  (interactive)
  (let ((xref-show-xrefs-function #'xref--show-xref-buffer)
        (xref-show-definitions-function #'xref-show-definitions-buffer))
    (xref-find-definitions-at-point)))

(defun xref-find-references-buffer ()
  "Find references using the default xref buffer (bypasses consult-xref)."
  (interactive)
  (let ((xref-show-xrefs-function #'xref--show-xref-buffer)
        (xref-show-definitions-function #'xref-show-definitions-buffer))
    (xref-find-references-at-point)))

(defun xref-find-apropos-buffer ()
  "Find apropos using the default xref buffer (bypasses consult-xref)."
  (interactive)
  (let ((xref-show-xrefs-function #'xref--show-xref-buffer)
        (xref-show-definitions-function #'xref-show-definitions-buffer))
    (call-interactively 'xref-find-apropos)))

(use-package wgrep
  :defer t)

(use-package rg
  :after wgrep
  :config
  ;; Optionally customise this with:
  ;; rg-keymap-prefix
  (rg-enable-default-bindings)
  (rg-enable-menu)
  :hook
  (rg-mode . wgrep-rg-setup))

;; Spelling & Grammar

;; By default, Emacs thinks a sentence is a full-stop followed by 2 spaces. Let’s make it full-stop and 1 space.
;; http://sriramkswamy.github.io/dotemacs/
(setq sentence-end-double-space nil)

(use-package string-inflection
  :defer t)

;; Example:
;;  :bind (("M-$" . jinx-correct)
;;         ("C-M-$" . jinx-languages))
(use-package jinx
  :defer 1
  :init
  (defun my/jinx-with-system-library-path (fn &rest args)
    "Keep Emacs's bundled GCC library paths out of Jinx compilation."
    (if (eq system-type 'darwin)
        (let ((process-environment (copy-sequence process-environment)))
          ;; Emacs's `LIBRARY_PATH` can select a CLT SDK incompatible with
          ;; the active Xcode linker. Let the compiler choose its own
          ;; SDK, by sitting it to `nil.`
          (setenv "LIBRARY_PATH" nil)
          (apply fn args))
      (apply fn args)))
  (advice-add 'jinx--load-module :around #'my/jinx-with-system-library-path)
  :hook
  ;; Text modes + agent-shell input area only, as the output is
  ;; read-only, so jinx skips it.
  ((text-mode org-mode markdown-mode agent-shell-mode) . jinx-mode)
  :config
  ;; Embark integration
  ;;
  ;; Register jinx overlays as a first-class target so embark-act on a
  ;; misspelling shows correct/next/previous actions. Snippet from
  ;; minad, jinx author[1].
  ;;
  ;; [1]: https://github.com/minad/jinx/discussions/213
  (with-eval-after-load 'embark
    (embark-define-overlay-target jinx category (eq %p 'jinx-overlay))
    (add-to-list 'embark-target-finders 'embark-target-jinx-at-point)
    (add-to-list 'embark-keymap-alist '(jinx jinx-repeat-map embark-general-map))
    (add-to-list 'embark-repeat-actions #'jinx-next)
    (add-to-list 'embark-repeat-actions #'jinx-previous)
    (add-to-list 'embark-target-injection-hooks
                 (list #'jinx-correct #'embark--ignore-target))
    (add-to-list 'embark-default-action-overrides '(jinx . jinx-correct)))

  (defun my/jinx-nth-suggestion (word n)
    "Return suggestion N for WORD, numbered as in `jinx-correct'."
    (let ((suggestion (nth (1- n) (jinx--correct-suggestions word))))
      (cond
       ((null suggestion) (user-error "No suggestion %d for `%s'" n word))
       ((eq (get-text-property 0 'face suggestion) 'jinx-save)
        (user-error "Suggestion %d for `%s' is a save action" n word))
       (t suggestion))))

  (defun my/jinx-correct (&optional arg)
    "Correct the nearest misspelling, taking suggestion ARG if it's a count.
Like Vim's z=, so 1z= takes the first suggestion without prompting.
Any other ARG goes to `jinx-correct'."
    (interactive "*P")
    (if (and (integerp arg) (> arg 0))
        (save-excursion
          (let* ((overlay (car (jinx--force-overlays (window-start) (window-end) t)))
                 (word (buffer-substring-no-properties
                        (overlay-start overlay) (overlay-end overlay))))
            (jinx--correct-replace overlay (my/jinx-nth-suggestion word arg))))
      (jinx-correct arg)))

  ;; Beyond highlighting a misspelling: show its top suggestion faded after
  ;; it, or autocorrect it and show the original struck through. Both are
  ;; overlays, not buffer text, so motions, search and saving never see them.

  (defvar-local my/jinx-assist--hints nil
    "Hint overlays in this buffer.")

  (defvar-local my/jinx-assist--marks nil
    "Autocorrection overlays in this buffer, latest first.")

  (defvar-local my/jinx-assist--cache nil
    "Top suggestion per word, as (DICTS . TABLE), so a language change resets it.")

  (defcustom my/jinx-assist 'autocorrect
    "How jinx helps with a misspelling, beyond highlighting it.
nil          Nothing more.
`hint'       Show the top suggestion, faded, after the word at point.
`hint-all'   Show it after every misspelled word in the window.
`autocorrect'  Replace a word with its top suggestion as you finish
             typing it, if it's one letter off or two letters swapped,
             and show the original struck through after it until you
             leave the line.  `zu' puts the original back, `zg' also adds
             it to the dictionary.
Setting it with `setopt' or Customize clears hints and marks everywhere."
    :type '(choice (const :tag "Off" nil)
                   (const :tag "Hint for the word at point" hint)
                   (const :tag "Hint for every visible word" hint-all)
                   (const :tag "Autocorrect" autocorrect))
    :group 'jinx
    ;; One variable, so there's no mix of settings that don't go together.
    ;; Clearing here means switching never leaves the old mode's overlays.
    :set (lambda (symbol value)
           (set-default-toplevel-value symbol value)
           (dolist (buffer (buffer-list))
             (with-current-buffer buffer
               (mapc #'delete-overlay my/jinx-assist--hints)
               (mapc #'delete-overlay my/jinx-assist--marks)
               (setq my/jinx-assist--hints nil
                     my/jinx-assist--marks nil)))))

  (defface my/jinx-hint '((t :inherit shadow :slant italic))
    "Face for the suggestion shown after a misspelled word."
    :group 'jinx)

  (defface my/jinx-autocorrected '((t :inherit shadow :strike-through t))
    "Face for the original word shown after an autocorrection."
    :group 'jinx)

  ;; Deciding what to suggest or fix.

  (defun my/jinx-assist--text (overlay)
    "Return the text OVERLAY covers."
    (buffer-substring-no-properties (overlay-start overlay) (overlay-end overlay)))

  (defun my/jinx-assist--suggestion (word)
    "Return the top suggestion for WORD, or nil, looking each word up once."
    ;; Hints redraw every idle period, and asking enchant is the slow part.
    (unless (eq (car my/jinx-assist--cache) jinx--dicts)
      (setq my/jinx-assist--cache (cons jinx--dicts (make-hash-table :test #'equal))))
    (let ((table (cdr my/jinx-assist--cache)))
      (pcase (gethash word table 'missing)
        ('missing (puthash word
                           (seq-some (lambda (dict) (car (jinx--mod-suggest dict word)))
                                     jinx--dicts)
                           table))
        (suggestion suggestion))))

  (defun my/jinx-assist--near-miss-p (typo fix)
    "Return non-nil if FIX is close enough to TYPO to replace it unasked."
    ;; A typo is one letter off or two letters swapped. Anything further
    ;; is more likely jargon, like gql to Gil. A space means jinx split
    ;; a word it doesn't know, like chezmoi to "chez moi".
    (and (not (string-search " " fix))
         (pcase (string-distance typo fix)
           (1 t)
           (2 (equal (seq-sort #'< typo) (seq-sort #'< fix))))))

  (defun my/jinx-assist--word-end-p (char)
    "Return non-nil if typing CHAR finishes a word."
    ;; Use jinx's idea of a word, not the buffer's. agent-shell makes '
    ;; punctuation, so "doesn't" would become "does't".
    (and (characterp char)
         (not (eq (with-syntax-table jinx--syntax-table (char-syntax char))
                  ?w))))

  (defun my/jinx-assist--uncapitalize (word)
    "Return WORD in lower case if only its first letter is upper case."
    (let ((case-fold-search nil))
      (if (string-match-p "\\`[[:upper:]][[:lower:]]+\\'" word)
          (downcase word)
        word)))

  ;; Hints.

  (defun my/jinx-assist--hint (overlay)
    "Return a hint overlay after the misspelling OVERLAY, or nil."
    (when-let* ((fix (my/jinx-assist--suggestion (my/jinx-assist--text overlay))))
      (let ((hint (make-overlay (overlay-end overlay) (overlay-end overlay))))
        ;; `cursor' keeps the cursor before the hint when point is at the
        ;; end of the word, rather than drawn after it.
        (overlay-put hint 'after-string
                     (propertize (concat " " fix) 'face 'my/jinx-hint 'cursor t))
        hint)))

  (defun my/jinx-assist--hint-targets (start end)
    "Return the misspellings to hint between START and END."
    (when jinx-mode
      (pcase my/jinx-assist
        ('hint-all (jinx--get-overlays start end t))
        ;; jinx--get-overlays sorts by distance from point, so the first is
        ;; the word point is in or touching.
        ('hint (seq-take (jinx--get-overlays (max (point-min) (1- (point)))
                                             (min (point-max) (1+ (point))))
                         1)))))

  (defun my/jinx-assist--render (start end)
    "Redraw this buffer's hints between START and END, and drop stale marks."
    (mapc #'delete-overlay my/jinx-assist--hints)
    (setq my/jinx-assist--hints
          (delq nil (mapcar #'my/jinx-assist--hint
                            (my/jinx-assist--hint-targets start end))))

    ;; A mark is only worth showing while I'm still on its line. Deleted
    ;; overlays have no buffer, which also drops ones that evaporated
    ;; because their text went, e.g. with Evil's u.
    (let ((bol (line-beginning-position))
          (eol (line-end-position)))
      (dolist (mark my/jinx-assist--marks)
        (unless (and (overlay-start mark) (<= bol (overlay-start mark) eol))
          (delete-overlay mark))))
    (setq my/jinx-assist--marks (seq-filter #'overlay-buffer my/jinx-assist--marks)))

  (defun my/jinx-assist-update ()
    "Update hints and marks in the selected window, per `my/jinx-assist'."
    ;; It runs on every idle period, so an error would repeat each time.
    (with-demoted-errors "my/jinx-assist: %S"
      (with-current-buffer (window-buffer)
        (my/jinx-assist--render (window-start) (window-end)))))

  ;; Autocorrect.

  (defun my/jinx-assist--mark (start fix typo)
    "Return an overlay marking FIX at START as autocorrected from TYPO."
    (let ((mark (make-overlay start (+ start (length fix)))))
      (overlay-put mark 'my/jinx-typo typo)
      (overlay-put mark 'my/jinx-fix fix)
      (overlay-put mark 'evaporate t)
      (overlay-put mark 'after-string
                   (concat " " (propertize typo 'face 'my/jinx-autocorrected)))
      mark))

  (defun my/jinx-assist--autocorrect ()
    "Autocorrect the word the character just typed finishes.
For `post-self-insert-hook'."
    (when (and (bound-and-true-p jinx-mode)
               (eq my/jinx-assist 'autocorrect)
               (my/jinx-assist--word-end-p last-command-event))
      (let ((end (1- (point))))
        ;; jinx checks on a timer, so check the word now. Going through
        ;; jinx keeps its predicates, which skip URLs, code and so on.
        (jinx--check-region (max (point-min) (1- end)) end)
        (when-let* ((overlay (seq-find (lambda (ov) (= (overlay-end ov) end))
                                       (jinx--get-overlays (max (point-min) (1- end)) end)))
                    (start (overlay-start overlay))
                    (typo (my/jinx-assist--text overlay))
                    (fix (my/jinx-assist--suggestion typo))
                    ((my/jinx-assist--near-miss-p typo fix)))
          (save-excursion (jinx--correct-replace overlay fix))
          (push (my/jinx-assist--mark start fix typo) my/jinx-assist--marks)))))

  (defun my/jinx-assist--revert (save)
    "Put back the original of the autocorrection at point, or else the latest.
With SAVE non-nil, also add it to the personal dictionary."
    (let* ((marks (seq-filter #'overlay-buffer my/jinx-assist--marks))
           (mark (or (seq-find (lambda (mark)
                                 (<= (overlay-start mark) (point) (overlay-end mark)))
                               marks)
                     (car marks)
                     (user-error "No autocorrection to undo")))
           (typo (overlay-get mark 'my/jinx-typo)))
      ;; Putting the typo back over an edited word would lose the edit.
      (unless (equal (my/jinx-assist--text mark) (overlay-get mark 'my/jinx-fix))
        (user-error "`%s' has been edited since it was autocorrected"
                    (my/jinx-assist--text mark)))
      ;; Deletes the mark too, and the next render drops it from the list.
      (save-excursion (jinx--correct-replace mark typo))
      (when save
        ;; A typo at the start of a sentence is capitalised. Save it in
        ;; lower case, as jinx and aspell accept a lower case word in
        ;; either form, but not the other way round.
        (jinx--save-personal 'add ?@ (my/jinx-assist--uncapitalize typo))
        ;; Otherwise the word stays highlighted until jinx next checks it.
        (jinx--recheck-overlays))
      (message (if save "Kept `%s' and added it to the dictionary" "Put back `%s'")
               typo)))

  (defun my/jinx-autocorrect-undo ()
    "Undo the autocorrection at point, or else the latest."
    (interactive "*")
    (my/jinx-assist--revert nil))

  (defun my/jinx-autocorrect-undo-and-save ()
    "Undo the autocorrection at point, or else the latest, and add the word."
    (interactive "*")
    (my/jinx-assist--revert t))

  ;; This leans on jinx internals, which an update can rename. Say so at
  ;; startup instead of failing on each keystroke. The jinx--mod-*
  ;; functions come from jinx's C module, which only loads with the mode.
  (when-let* ((missing (seq-remove #'fboundp '(jinx--check-region
                                               jinx--correct-replace
                                               jinx--correct-suggestions
                                               jinx--force-overlays
                                               jinx--get-overlays
                                               jinx--recheck-overlays
                                               jinx--save-personal))))
    (display-warning 'jinx (format "my/jinx-assist needs %S, gone from jinx"
                                   missing)))

  (add-hook 'post-self-insert-hook #'my/jinx-assist--autocorrect)

  ;; Cancel first, so re-evaluating this doesn't stack timers.
  (cancel-function-timers #'my/jinx-assist-update)
  (run-with-idle-timer 0.5 t #'my/jinx-assist-update)

  ;; Vim's spelling keys. Evil has them on ispell and flyspell, which I
  ;; don't use. M-$ doesn't reach Emacs, as skhd has Option+Shift+4.
  (evil-define-key 'normal jinx-mode-map (kbd "z=") #'my/jinx-correct)
  (evil-define-key 'normal jinx-mode-map
    (kbd "zu") #'my/jinx-autocorrect-undo
    (kbd "zg") #'my/jinx-autocorrect-undo-and-save)
  (evil-define-key '(normal motion) jinx-mode-map
    (kbd "]s") #'jinx-next
    (kbd "[s") #'jinx-previous))

;; Documentation

(use-package devdocs
  :defer t)

;; Snippets

(use-package tempel
  :demand t
  :bind (("M-+" . tempel-complete) ;; Alternative tempel-expand
         ("M-*" . tempel-insert)))

(use-package tempel-collection
  :ensure t
  :after tempel)

(use-package eglot-tempel
  :after (eglot tempel)
  :init
  (eglot-tempel-mode t))

;; Comments

(global-set-key (kbd "s-/") 'comment-line)

;; Structured editing

(use-package combobulate
  :ensure t
  (:host github :repo "mickeynp/combobulate")
  :custom
  (combobulate-key-prefix "C-c o")
  :hook
  (css-mode . combobulate-mode)
  (css-ts-mode . combobulate-mode)
  (go-mode . combobulate-mode)
  (go-ts-mode . combobulate-mode)
  (html-mode . combobulate-mode)
  (json-mode . combobulate-mode)
  (json-ts-mode . combobulate-mode)
  (js-mode . combobulate-mode)
  (js-ts-mode . combobulate-mode)
  (jsx-mode . combobulate-mode)
  (markdown-mode . combobulate-mode)
  (md-ts-mode . combobulate-mode)
  (python-base-mode . combobulate-mode)
  (ruby-mode . combobulate-mode)
  (ruby-ts-mode . combobulate-mode)
  (rust-mode . combobulate-mode)
  (rust-ts-mode . combobulate-mode)
  (toml-mode . combobulate-mode)
  (toml-ts-mode . combobulate-mode)
  (tsx-ts-mode . combobulate-mode)
  (typescript-mode . combobulate-mode)
  (typescript-ts-mode . combobulate-mode)
  (yaml-mode . combobulate-mode)
  (yaml-ts-mode . combobulate-mode)
  :config
  ;; skhd grabs alt-k for yabai, so M-k never reaches Emacs.
  (transient-suffix-put 'combobulate "M-k" :key "C-M-k")
  (keymap-unset combobulate-key-map "M-k")
  (keymap-set combobulate-key-map "C-M-k" #'combobulate-kill-node-dwim)
  ;; Emacs 32 string queries only accept `#match?', `#eq?' and
  ;; `#pred?', but combobulate writes `#match', `#equal' and `#pred'.
  ;;
  ;; Its JSON highlight rules then error during fontification, e.g.
  ;; with ```json fences in Markdown src blocks.
  (when (string= emacs-version "32.0.50")
    (advice-add 'combobulate-query-builder-to-string :filter-return
                (lambda (query)
                  (thread-last query
                               (replace-regexp-in-string (rx "#" (group (| "match" "pred")) " ") "#\\1? ")
                               (string-replace "#equal " "#eq? "))))))

;; Security

(use-package age
  :custom
  (age-program "rage")
  (age-default-identity (expand-file-name "~/.ssh/id_rsa"))
  (age-default-recipient (expand-file-name "~/.ssh/id_rsa.pub"))
  :config
  (age-file-enable))

;; Search / Find / Replace
(setq isearch-lazy-count t)

(use-package isearch
  :ensure nil) ;; built-in

(use-package semext
  :ensure t
  (:host github :repo "ahyatt/semext")
  :defer t
  :config
  (require 'llm-openai)
  (setopt semext-provider (make-llm-openai :key (my/get-password "api.openai.com" "me")))
  :commands
  (semext-forward-part
   semext-backward-part
   semext-query-replace
   semext-search-forward
   semext-search-backward
   semext-clear-cache))

(use-package ast-grep
  :ensure t
  (:host github :repo "SunskyXH/ast-grep.el")
  :defer t
  :commands (ast-grep-search ast-grep-project ast-grep-directory))

(use-package re-builder
  :ensure nil
  :custom
  ;; Recommended. Similar to read but you don’t have the issue of
  ;; backslash plague that haunts the default settings. Example:
  ;; \\(foo\\\|bar\\)
  (reb-re-syntax 'string))

;; Editor Config - only check at project.el root
(use-package editorconfig
  :diminish editorconfig-mode
  :ensure nil
  :custom
  (editorconfig-get-properties-function 'editorconfig-core-get-properties-hash)
  :config
  (defun my/enable-editorconfig-maybe ()
    "Enable editorconfig only when .editorconfig exists at project root."
    ;; Always reset first to clear any previous project's config
    (editorconfig-mode -1)
    (when-let* ((project (project-current))
                (root (project-root project))
                (editorconfig-file (expand-file-name ".editorconfig" root)))
      (when (file-exists-p editorconfig-file)
        (editorconfig-apply))))
  :config
  (defun my/disable-editorconfig-on-project-switch (&rest _)
    "Disable editorconfig when switching projects."
    (editorconfig-mode -1))
  (advice-add 'project-switch-project :before #'my/disable-editorconfig-on-project-switch)
  :hook (find-file . my/enable-editorconfig-maybe))

;;; AI

(require 'auth-source)

(defun my/get-password (hostname username)
  "Return the password for the given HOSTNAME and USERNAME from .authinfo file."
  (interactive "sHostname: \nsUsername: ")
  (require 'auth-source)
  (let ((match (auth-source-search :host hostname
                                   :user username
                                   :require '(:secret)
                                   :max 1)))
    (if match
        (funcall (plist-get (car match) :secret))
      (error "No password found for %s@%s in .authinfo" username hostname))))

(use-package gptel
  :after transient
  :custom
  (gptel-use-tools t)
  (gptel-confirm-tool-calls t)
  (gptel-stream t)
  (gptel-default-mode 'org-mode)
  (gptel-display-buffer-action
   '((display-buffer-reuse-window display-buffer-in-side-window)
     (side . right)
     (window-width . 80)
     (slot . 0)))
  :init
  (defvar gptel-save-directory (expand-file-name "chats" user-emacs-directory)
    "Directory to save gptel conversations.")
  :config
  (require 'gptel-integrations)

  ;; Register backends once at startup; switch via gptel-menu (s-a)
  (setq gptel-backend
        (gptel-make-anthropic "Claude"
          :stream t
          :key (lambda () (my/get-password "anthropic.com" "me")))
        gptel-model 'claude-sonnet-4-6)

  (gptel-make-openai "OpenAI"
    :stream t
    :key (lambda () (my/get-password "api.openai.com" "me")))

  (gptel-make-gemini "Gemini"
    :stream t
    :key (lambda () (my/get-password "aistudio.google.com" "apikey")))

  (defun my/gptel-toggle-sidebar ()
    "Toggle a custom sidebar for a persistent buffer."
    ;; https://github.com/nehrbash/dotfiles/blob/main/Emacs.org#gpt
    (interactive)
    (let ((buffer-name "AI Chat"))
      (if-let* ((window (get-buffer-window buffer-name)))
          ;; If the sidebar is already open, close it.
          (delete-window window)
        ;; Else, create the sidebar
        (let* ((chat-buffer (gptel buffer-name))
               (window (get-buffer-window chat-buffer)))
          (display-buffer-in-side-window
           chat-buffer gptel-display-buffer-action)
          (when window
            (set-window-dedicated-p window t)
            (set-window-parameter window 'no-other-window t)
            (select-window window))
          (setq mode-line-format nil)))))
  (defun my/gptel-reset-chat ()
    "Reset the AI Chat buffer by killing and recreating it."
    (interactive)
    (let ((buffer-name "AI Chat"))
      (when (get-buffer buffer-name)
        (kill-buffer buffer-name)
        (message "AI Chat buffer has been reset"))))
  (defun my/gptel-send-at-eol ()
    "Move to end of line, and then send to gptel."
    (interactive)
    (call-interactively 'end-of-buffer)
    (call-interactively 'gptel-send))
  (defun my/gptel-save-chat ()
    "Save current gptel buffer to chat directory with timestamp."
    (interactive)
    (when (and (boundp 'gptel-mode) gptel-mode)
      (unless (file-exists-p gptel-save-directory)
        (make-directory gptel-save-directory t))
      (let* ((timestamp (format-time-string "%Y%m%d-%H%M%S"))
             (buffer-name-clean (replace-regexp-in-string "[^a-zA-Z0-9_-]" "_" (buffer-name)))
             (filename (expand-file-name (concat buffer-name-clean "-" timestamp ".org")
                                         gptel-save-directory)))
        (write-region (point-min) (point-max) filename)
        (message "Saved chat to %s" filename))))
  (defun my/gptel-close-chat (&optional buffer)
    "Close current gptel buffer or prompt to select one.
If BUFFER is provided, close that buffer directly."
    (interactive)
    (let* ((gptel-buffers (cl-remove-if-not
                           (lambda (b) (with-current-buffer b (bound-and-true-p gptel-mode)))
                           (buffer-list))))
      (cond
       (buffer (kill-buffer buffer))
       ((bound-and-true-p gptel-mode)
        (kill-buffer (current-buffer)))
       (t (let ((buf (completing-read "Close gptel buffer: "
                                      (mapcar #'buffer-name gptel-buffers)
                                      nil t)))
            (when buf (kill-buffer buf)))))))
  (defun my/gptel-select-chat ()
    "Select a gptel buffer to switch to."
    (interactive)
    (let* ((gptel-buffers (cl-remove-if-not
                           (lambda (b) (with-current-buffer b (bound-and-true-p gptel-mode)))
                           (buffer-list)))
           (buffer (completing-read "Select gptel buffer: "
                                    (mapcar #'buffer-name gptel-buffers)
                                    nil t)))
      (when buffer
        (switch-to-buffer buffer))))
  :hook
  (gptel-post-stream . gptel-auto-scroll)
  (gptel-post-response-functions . gptel-end-of-response)
  (gptel-post-rewrite-functions . (lambda (&rest _)
                                    "Reset the rewrite directive after accepting a rewrite."
                                    (setq-local gptel--rewrite-message "Refactor: ")))
  (gptel-mode . (lambda () (org-indent-mode -1)))
  :bind
  ("s-a" . gptel-menu)
  ("<f5>" . my/gptel-toggle-sidebar)
  (:map gptel-mode-map
        ("C-c C-s" . my/gptel-save-chat)
        ("C-c C-c" . my/gptel-send-at-eol)
        ("C-c C-k" . my/gptel-close-chat)
        ("C-c C-b" . my/gptel-select-chat)))

(use-package gptel-quick
  :ensure t
  (:host github :repo "karthink/gptel-quick")
  :after (gptel posframe embark)
  :commands gptel-quick
  :config
  (keymap-set embark-general-map "?" #'gptel-quick))

(use-package mcp-hub
  :ensure t
  (:host github :repo "lizqwerscott/mcp.el")
  :init
  (setq mcp-hub-servers
        `(("github" . (
                       :command "docker"
                       :args ("run" "-i" "--rm" "-e" ,(concat "GITHUB_PERSONAL_ACCESS_TOKEN=" (my/get-password "api.github.com" "jesse-c^mcp")) "ghcr.io/github/github-mcp-server")))
          ("tavily" . (
                       :command "npx"
                       :args ("-y" "tavily-mcp@latest")
                       :env (:TAVILY_API_KEY ,(my/get-password "tavily.com" "apikey"))))
          ("playwright" . (
                           :command "npx"
                           :args ("-y" "@playwright/mcp@latest")))
          ("dash" . (
                     :command "uvx"
                     :args ("--from" "git+https://github.com/Kapeli/dash-mcp-server.git" "dash-mcp-server")))
          ("emacs" . (
                       :command "uv"
                       :args ("--directory" "/Users/jesse/src/github.com/jesse-c/emacs-mcp-server" "run" "emacs-mcp-server")))
          ("cua" . (
                     :command "uvx"
                     :args ("--from" "cua-cli[mcp]" "cua" "serve-mcp")
                     :env (:CUA_USE_HOST_COMPUTER_SERVER "true")))
          ("exa" . (:url "https://mcp.exa.ai/mcp"))))
  :init
  ;; Defer MCP hub startup to improve Emacs startup performance
  (defun my/mcp-hub-start-deferred ()
    "Start MCP hub after a delay to improve startup performance."
    (run-with-idle-timer 2.0 nil #'mcp-hub-start-all-server))
  :hook
  (after-init . my/mcp-hub-start-deferred))

(use-package acp
  :defer t)

(use-package agent-shell
  :after (acp shell-maker)
  :demand t
  :custom
  (agent-shell-file-completion-enabled t)
  (agent-shell-header-style nil)
  (agent-shell-anthropic-key nil)
  (agent-shell-show-welcome-message nil)
  (agent-shell-prefer-viewport-interaction nil)
  (agent-shell-activity-group-expand-by-default 'latest)
  (agent-shell-show-usage-at-turn-end t)
  (agent-shell-usage-format-function #'agent-shell-usage-one-line-format)
  ;; Turned on by default upstream 2026-09-21; hits a "No live prompt
  ;; to render above" assertion in agent-shell-prompt.el. Off until
  ;; that settles.
  (agent-shell-persistent-prompt-enabled nil)
  :config
  (defun my/agent-shell-anthropic-auth-login ()
    (interactive)
    (setq agent-shell-anthropic-authentication
          (agent-shell-anthropic-make-authentication :login t))
    (message "Anthropic authentication configured with login"))

  (defun my/agent-shell-anthropic-auth-api ()
    (interactive)
    (setq agent-shell-anthropic-authentication
          (agent-shell-anthropic-make-authentication
           :api-key (lambda () (my/get-password "anthropic.com" "me"))))
    (message "Anthropic authentication configured with API key"))

  ;; Set default auth
  (my/agent-shell-anthropic-auth-login)

  ;; Let the global C-<tab> switch tabs.
  ;; Session mode cycling stays on C-c C-m.
  (dolist (map (list agent-shell-mode-map
                     agent-shell-viewport-edit-mode-map
                     agent-shell-viewport-view-mode-map))
    (keymap-unset map "C-<tab>" t))
  ;; evil-collection binds C-<tab> in normal state too.
  (add-hook 'evil-collection-setup-hook
            (lambda (mode _keymaps)
              (when (eq mode 'agent-shell)
                (evil-define-key 'normal agent-shell-mode-map (kbd "C-<tab>") nil))))

  ;; Define environment functions after agent-shell is fully loaded
  ;; to avoid void-function errors during byte-compilation
  (defun my/agent-shell-anthropic-env-z ()
    "Use alternative Anthropic-compatible endpoint."
    (interactive)
    (setq agent-shell-anthropic-claude-environment
          (agent-shell-make-environment-variables
           "ANTHROPIC_BASE_URL" "https://api.z.ai/api/anthropic"
           "ANTHROPIC_AUTH_TOKEN" (my/get-password "z.ai" "apikey")
           "ANTHROPIC_MODEL" "glm-5.1"
           "ANTHROPIC_DEFAULT_OPUS_MODEL" "glm-5.1"
           "ANTHROPIC_DEFAULT_SONNET_MODEL" "glm-5.1"
           "ANTHROPIC_DEFAULT_HAIKU_MODEL" "glm-5.1-flash"
           "CLAUDE_CODE_SUBAGENT_MODEL" "glm-5.1"))
    (message "Agent shell: Using Z with Claude"))

  (defun my/agent-shell-anthropic-env-deepseek ()
    "Use DeepSeek Anthropic-compatible endpoint."
    (interactive)
    (setq agent-shell-anthropic-claude-environment
          (agent-shell-make-environment-variables
           "ANTHROPIC_BASE_URL" "https://api.deepseek.com/anthropic"
           "ANTHROPIC_AUTH_TOKEN" (my/get-password "deepseek.com" "apikey")
           "ANTHROPIC_MODEL" "deepseek-v4-pro"
           "ANTHROPIC_DEFAULT_OPUS_MODEL" "deepseek-v4-pro"
           "ANTHROPIC_DEFAULT_SONNET_MODEL" "deepseek-v4-pro"
           "ANTHROPIC_DEFAULT_HAIKU_MODEL" "deepseek-v4-flash"
           "CLAUDE_CODE_SUBAGENT_MODEL" "deepseek-v4-pro"))
    (message "Agent shell: Using DeepSeek with Claude"))

  (defun my/agent-shell-anthropic-env-default ()
    "Use standard Claude environment."
    (interactive)
    (setq agent-shell-anthropic-claude-environment nil)
    (message "Agent shell: Using standard Claude"))

  (setq agent-shell-google-authentication
        (agent-shell-google-make-authentication :login t))
  (setq agent-shell-openai-authentication
        (agent-shell-openai-make-authentication
         :api-key (lambda () (my/get-password "api.openai.com" "me"))))
  (setq agent-shell-goose-authentication
        (agent-shell-make-goose-authentication
         :openai-api-key (lambda () (my/get-password "api.openai.com" "me"))))
  (setq agent-shell-google-authentication
        (agent-shell-google-make-authentication
         :api-key (lambda () (my/get-password "aistudio.google.com" "apikey"))))

  (defun my/agent-shell-opencode-lmstudio-qwen ()
    "Use LM Studio Qwen model via opencode's native LMStudio provider."
    (interactive)
    (setq agent-shell-opencode-default-model-id "lmstudio/qwen/qwen3.6-27b")
    (message "OpenCode: Using LM Studio (Qwen)"))

  (defun my/agent-shell-opencode-lmstudio-gemma ()
    "Use LM Studio Gemma model via opencode's native LMStudio provider."
    (interactive)
    (setq agent-shell-opencode-default-model-id "lmstudio/google/gemma-4-26b-a4b")
    (message "OpenCode: Using LM Studio (Gemma)"))

  (defun my/agent-shell-opencode-default ()
    "Reset opencode to its default model."
    (interactive)
    (setq agent-shell-opencode-default-model-id nil)
    (message "OpenCode: Using default model"))

  (defun my/agent-shell-codex-omlx ()
    "Use oMLX local endpoint with Codex."
    (interactive)
    (setq agent-shell-openai-authentication
          (agent-shell-openai-make-authentication :api-key "1234"))
    (setq agent-shell-openai-codex-environment
          (agent-shell-make-environment-variables
           "OPENAI_BASE_URL" "http://127.0.0.1:8000/v1"
           "OMLX_API_KEY" "1234"))
    (setq agent-shell-openai-default-model-id "Qwen3.6-35B-A3B-4bit")
    (message "Codex: Using oMLX (Qwen)"))

  (defun my/agent-shell-codex-default ()
    "Reset Codex to default OpenAI settings."
    (interactive)
    (setq agent-shell-openai-authentication
          (agent-shell-openai-make-authentication
           :api-key (lambda () (my/get-password "api.openai.com" "me"))))
    (setq agent-shell-openai-codex-environment nil)
    (setq agent-shell-openai-default-model-id nil)
    (message "Codex: Using OpenAI"))

  (defun my/agent-shell-copy-session-name ()
    "Copy the current session name to the kill ring."
    (declare (modes agent-shell-mode))
    (interactive)
    (unless (derived-mode-p 'agent-shell-mode)
      (user-error "Not in a shell"))
    (if-let* ((title (map-nested-elt (agent-shell--state) '(:session :title))))
        (progn
          (kill-new title)
          (message "Copied session name: %s" title))
      (user-error "No active session")))

  ;; Evil state-specific RET/TAB behavior:
  ;;   corfu popup visible → select/cycle candidate
  ;;   otherwise → newline / indent  (normal mode RET still sends)
  ;;
  ;; Background: corfu activates corfu-map via minor-mode-overriding-map-alist
  ;; under completion-in-region-mode, not via a top-level minor-mode entry.
  ;; evil-define-key doesn't find that association, so the major-mode binding
  ;; here always wins over the corfu-map evil aux-keymap approach.  We check
  ;; corfu--candidates directly instead.
  (evil-define-key 'insert agent-shell-mode-map
    (kbd "RET") (lambda () (interactive)
                  (if (and (bound-and-true-p corfu--candidates) corfu--candidates)
                      (corfu-insert)
                    (newline)))
    [return]    (lambda () (interactive)
                  (if (and (bound-and-true-p corfu--candidates) corfu--candidates)
                      (corfu-insert)
                    (newline)))
    (kbd "TAB") (lambda () (interactive)
                  (if (and (bound-and-true-p corfu--candidates) corfu--candidates)
                      (corfu-next)
                    (indent-for-tab-command)))
    [tab]       (lambda () (interactive)
                  (if (and (bound-and-true-p corfu--candidates) corfu--candidates)
                      (corfu-next)
                    (indent-for-tab-command))))
  (evil-define-key 'normal agent-shell-mode-map (kbd "RET") #'comint-send-input)
  (evil-define-key '(normal insert) agent-shell-mode-map
    (kbd "s-a") #'agent-shell-help-menu)

  ;; Fragment folding: TAB toggles, zo opens, zc closes (Evil-style)
  (defun my/agent-shell-open-fragment ()
    "Expand fragment at point (zo)."
    (interactive)
    (when-let* ((target (agent-shell-ui--enclosing-fragment-position))
                (state (get-text-property target 'agent-shell-ui-state))
                ((map-elt state :collapsed)))
      (save-excursion
        (goto-char target)
        (agent-shell-ui--toggle-fragment-at-point))))

  (defun my/agent-shell-close-fragment ()
    "Collapse fragment at point (zc)."
    (interactive)
    (when-let* ((target (agent-shell-ui--enclosing-fragment-position))
                (state (get-text-property target 'agent-shell-ui-state))
                ((not (map-elt state :collapsed))))
      (save-excursion
        (goto-char target)
        (agent-shell-ui--toggle-fragment-at-point))))

  (evil-define-key 'normal agent-shell-mode-map
    (kbd "TAB") #'agent-shell-ui-toggle-fragment
    (kbd "<tab>") #'agent-shell-ui-toggle-fragment
    (kbd "zo") #'kirigami-open-fold
    (kbd "zc") #'kirigami-close-fold
    (kbd "zr") #'kirigami-open-folds
    (kbd "zm") #'kirigami-close-folds)

  ;; Prompt queue isn't in the package's `transient-define-prefix`, so
  ;; add it.
  ;;
  ;; Checked on every invocation rather than once here: something in
  ;; startup races this `:config` block against
  ;; `agent-shell-help-menu' existing, and on the losing runs the
  ;; group silently never gets added.
  ;;
  ;; Re-checking (and no-op-ing via) `transient-get-suffix' if it's
  ;; already there) on every call is cheap and removes the race.
  (defun my/agent-shell-ensure-prompt-queue-menu (&rest _)
    "Ensure the prompt queue group is present in `agent-shell-help-menu'."
    (unless (ignore-errors (transient-get-suffix 'agent-shell-help-menu "q"))
      (transient-append-suffix 'agent-shell-help-menu '(1)
        [["Prompt queue"
          ("q" "Queue" agent-shell-prompt-queue)
          ("Q" "Remove" agent-shell-prompt-queue-remove)
          ("R" "Resume" agent-shell-prompt-queue-resume)]])))
  (advice-add 'agent-shell-help-menu :before #'my/agent-shell-ensure-prompt-queue-menu)

  ;; Keep the latest activity group visible, but expand tool bodies on demand.
  (setq agent-shell-tool-use-expand-by-default nil)

  ;; Codeium proposes a completion region that reaches back into the
  ;; read-only prompt, so corfu's replace fails with "Text is
  ;; read-only". Clamp the region to the writable text and strip the
  ;; corresponding prefix from the candidates.
  ;;
  ;; Advice rather than swapping the capf in `agent-shell-mode-hook':
  ;; `agent-shell-completion-mode' has already made
  ;; `completion-at-point-functions' buffer-local and ended it in `t' by
  ;; the time that hook runs, so codeium is only reachable through the
  ;; global value and a swap there silently no-ops.
  (defun my/codeium--read-only-end (beg end)
    "Position after the last `read-only' character in [BEG, END), or nil."
    (let ((pos beg) (last nil))
      (while (and pos (< pos end))
        (let ((next (or (next-single-property-change pos 'read-only nil end) end)))
          (when (get-text-property pos 'read-only)
            (setq last next))
          (setq pos (if (> next pos) next end))))
      last))

  (defun my/codeium-capf-respect-read-only (orig &rest args)
    "Clamp codeium's completion region so it never spans read-only text."
    (let ((result (apply orig args)))
      (if-let* ((result)
                (beg (car result))
                (end (cadr result))
                (ro-end (my/codeium--read-only-end beg end))
                (prefix (buffer-substring-no-properties beg ro-end))
                (cands (delq nil
                             (mapcar (lambda (c)
                                       (when (string-prefix-p prefix c)
                                         (substring c (length prefix))))
                                     (all-completions prefix (caddr result))))))
          (apply #'list ro-end end cands (cdddr result))
        result)))

  (advice-add 'codeium-completion-at-point
              :around #'my/codeium-capf-respect-read-only)

  ;; Configure `*agent-shell-diff*` buffers to start in Emacs state
  (add-hook 'diff-mode-hook
            (lambda ()
              (when (string-match-p "\\*agent-shell-diff\\*" (buffer-name))
                (evil-emacs-state))))

  ;; Auto-approve read-only shell commands for any agent without prompting.
  ;; The predicate lives in user/my-agent-shell-safe.el.  Keep it there: this
  ;; `:config' block runs under dynamic binding, because `:after' expands to
  ;; nested `eval-after-load', so a lambda closing over a `let' written here
  ;; captures nothing and signals `void-variable' on every call.
  (require 'my-agent-shell-safe)
  (setq agent-shell-permission-responder-function
        #'my/agent-shell-permission-responder)
  (add-to-list 'project-switch-commands '(my/project-agent-shell "Agent shell" ?a))
  (add-to-list 'project-switch-commands '(my/project-agent-shell-new "Agent shell (new)" ?A)))

;;;; Agent-shell attention markers in the tab bar
;;
;; agent-shell ships no tab-bar integration, but it exposes an event
;; bus (`agent-shell-subscribe-to', which `agent-shell-mode-hook'
;; documents as the place to call it from). Flag a shell when it wants
;; something, clear the flag once I look at it, and colour the owning
;; tab's label.

(defface my/tab-bar-tab-awaiting-input
  '((t :inherit warning))
  "Face for a tab bar tab whose agent shell is waiting on input.
Inherits `warning' so it tracks the theme, which is also where
`doom-modeline-buffer-modified' gets its yellow."
  :group 'tab-bar)

(defconst my/agent-shell-awaiting-events '(permission-request turn-complete)
  "Events after which a shell is waiting on me.")

(defconst my/agent-shell-resolved-events '(input-submitted permission-response)
  "Events after which a shell is no longer waiting on me.")

(defvar my/agent-shell-awaiting-buffers nil
  "Shell buffers waiting on me.
Stored rather than derived from `buffer-list': the tab bar asks once
per tab on every redisplay, and scanning there cost ~1ms a pass with
141 buffers open.")

(defvar-local my/agent-shell--subscriptions nil
  "This shell's event tokens, so setup can revoke them before re-adding.")

(defun my/tab-bar-tab-buffers (tab)
  "Return the buffers displayed in TAB.
The current tab has live windows; the rest carry a frozen window
state, which holds buffers or buffer names depending on whether it
was written readably."
  (if (eq (car tab) 'current-tab)
      (mapcar #'window-buffer (window-list nil 'nomini))
    (when-let* ((state (alist-get 'ws tab)))
      (window-state-buffers state))))

(defun my/tab-bar-tab-awaiting-input-p (tab)
  "Non-nil when TAB holds an agent shell waiting on input.
Bails on the first test when nothing is flagged, which is the usual
case, so redisplay pays almost nothing for this."
  (when-let* ((awaiting my/agent-shell-awaiting-buffers)
              (buffers (my/tab-bar-tab-buffers tab)))
    (seq-some (lambda (buffer)
                (or (memq buffer buffers)
                    (member (buffer-name buffer) buffers)))
              awaiting)))

(defun my/tab-bar-tab-name-format-agent-shell (name tab _i)
  "Highlight NAME when TAB has an agent shell waiting on input."
  (when (my/tab-bar-tab-awaiting-input-p tab)
    ;; APPEND nil, so this takes precedence over the tab face that
    ;; `tab-bar-tab-name-format-face' merges in. Position within
    ;; `tab-bar-tab-name-format-functions' therefore doesn't matter.
    (add-face-text-property 0 (length name)
                            'my/tab-bar-tab-awaiting-input nil name))
  name)

(defun my/agent-shell-set-awaiting (awaiting)
  "Add or remove the current shell from `my/agent-shell-awaiting-buffers'."
  (let ((buffer (current-buffer)))
    (unless (eq awaiting (and (memq buffer my/agent-shell-awaiting-buffers) t))
      (setq my/agent-shell-awaiting-buffers
            (if awaiting
                (cons buffer my/agent-shell-awaiting-buffers)
              (delq buffer my/agent-shell-awaiting-buffers)))
      ;; ALL non-nil, which is what tab-bar.el itself uses to redraw the
      ;; tab bar after a tab changes. There is no tab-bar-specific call.
      (force-mode-line-update t))))

(defun my/agent-shell-forget-awaiting ()
  "Drop this shell from the awaiting set as it dies.
Without this the list pins killed buffers, keeping their processes
and markers alive for as long as Emacs runs."
  (setq my/agent-shell-awaiting-buffers
        (delq (current-buffer) my/agent-shell-awaiting-buffers)))

(defun my/agent-shell-update-awaiting (event)
  "Set or clear this shell's awaiting flag from EVENT."
  (my/agent-shell-set-awaiting
   (and (memq (alist-get :event event) my/agent-shell-awaiting-events)
        ;; Nothing to flag if I'm already looking at it. Test the selected
        ;; window's buffer rather than asking for this buffer's window,
        ;; which returns the first of several and so misreads splits.
        (not (eq (current-buffer) (window-buffer (selected-window))))
        t)))

(defun my/agent-shell-clear-awaiting-on-view (window)
  "Clear the awaiting flag once I select WINDOW showing this shell."
  (when (eq window (selected-window))
    (my/agent-shell-set-awaiting nil)))

(defun my/agent-shell-watch-for-attention ()
  "Track whether this shell is waiting on input, for the tab bar marker.
Revokes previous subscriptions first: `agent-shell-subscribe-to' conses
unconditionally, so re-running this (a restart, or wiring up shells that
already existed) would otherwise stack duplicate handlers."
  (mapc (lambda (token) (agent-shell-unsubscribe :subscription token))
        my/agent-shell--subscriptions)
  (setq my/agent-shell--subscriptions
        ;; Narrow subscriptions rather than one catch-all: an unfiltered
        ;; handler also runs for `agent-message-chunk', which fires once
        ;; per streamed chunk, many times a turn.
        (mapcar (lambda (event)
                  (agent-shell-subscribe-to
                   :shell-buffer (current-buffer)
                   :event event
                   :on-event #'my/agent-shell-update-awaiting))
                (append my/agent-shell-awaiting-events
                        my/agent-shell-resolved-events)))
  ;; Buffer-locally, so it is handed the window with this buffer current.
  ;; The default value would be handed the frame instead.
  (add-hook 'window-selection-change-functions
            #'my/agent-shell-clear-awaiting-on-view nil t)
  (add-hook 'kill-buffer-hook #'my/agent-shell-forget-awaiting nil t))

(add-hook 'agent-shell-mode-hook #'my/agent-shell-watch-for-attention)

;; Guarded, because the defcustom only exists once tab-bar.el is loaded.
;; `add-to-list' rather than setting the whole list, so a future Emacs
;; changing its default modifiers still gets them.
(with-eval-after-load 'tab-bar
  (add-to-list 'tab-bar-tab-name-format-functions
               #'my/tab-bar-tab-name-format-agent-shell))

(use-package agent-shell-ediff
  :ensure t
  (:host github :repo "cassandracomar/agent-shell-ediff")
  :after agent-shell
  :custom
  (agent-shell-ediff-quick-quit t)
  :config
  (agent-shell-ediff-mode -1))

(use-package agent-shell-math-renderer
  :ensure t
  :after agent-shell
  :hook (agent-shell-mode . agent-shell-math-renderer-mode)
  :custom
  (agent-shell-math-renderer-engine 'ratex)
  ;; Optional: re-tint equations the instant you switch themes, and
  ;; rescale them when the frame font changes.
  :config
  (add-hook 'enable-theme-functions
            #'agent-shell-math-renderer-on-appearance-change)
  (add-hook 'after-setting-font-hook
            #'agent-shell-math-renderer-on-appearance-change))

;; Temp fixes for two upstream bugs, both in
;; user/my-agent-shell-patches.el.
;;
;; acp reporting benign agent stderr as errors, and acp swallowing
;; handler errors into a log buffer that's disabled by default. They
;; advise internal functions, so each install checks its targets still
;; exist and warns rather than failing when an update renames one.
;;
;; The file is optional, holds throwaway fixes that come and go, so
;; tolerate it being absent.
(when (require 'my-agent-shell-patches nil t)
  ;; Keep the diagnostic machinery installed, but do not warn about
  ;; silent prompts unless explicitly enabled for an investigation.
  ;;
  ;; Set this here rather than relying only on its `defvar' default: a
  ;; stale compiled copy may already have initialised it to the old
  ;; non-nil default.
  (setq my/acp-silent-prompt-alert-enabled nil)
  (with-eval-after-load 'acp
    (my/agent-shell-patches-install my/acp-patches))
  (with-eval-after-load 'agent-shell
    (my/agent-shell-patches-install my/agent-shell-patches)))

(use-package codeium
  :ensure t
  (:host github :repo "Exafunction/codeium.el")

  :init
  ;; codeium-completion-at-point is autoloaded, but you can
  ;; optionally set a timer, which might speed up things as the
  ;; codeium local language server takes ~0.2s to start up
  (add-hook 'emacs-startup-hook
            (lambda () (run-with-timer 0.1 nil #'codeium-init)))

  :defer t
  :config
  (setq use-dialog-box nil) ;; do not use popup boxes

  ;; if you don't want to use customize to save the api-key
  ;; (setq codeium/metadata/api_key "xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx")

  ;; get codeium status in the modeline
  (setq codeium-mode-line-enable
        (lambda (api) (not (memq api '(CancelRequest Heartbeat AcceptCompletion)))))
  (add-to-list 'mode-line-format '(:eval (car-safe codeium-mode-line)) t)

  ;; use M-x codeium-diagnose to see apis/fields that would be sent to the local language server
  (setq codeium-api-enabled
        (lambda (api)
          (memq api '(GetCompletions Heartbeat CancelRequest GetAuthToken RegisterUser auth-redirect AcceptCompletion))))

  ;; Limit the string sent to codeium for better performance
  (defun my/codeium/document/text ()
    (buffer-substring-no-properties (max (- (point) 3000) (point-min)) (min (+ (point) 1000) (point-max))))
  ;; if you change the text, you should also change the cursor_offset
  ;; warning: this is measured by UTF-8 encoded bytes
  (defun my/codeium/document/cursor_offset ()
    (codeium-utf8-byte-length
     (buffer-substring-no-properties (max (- (point) 3000) (point-min)) (point)
                                     (setq codeium/document/text 'my/codeium/document/text)
                                     (setq codeium/document/cursor_offset 'my/codeium/document/cursor_offset))))
  ;; https://github.com/yuzhou721/dotemacs/blob/a1c88c0ee489110f05e7d38ac0006e8f2064a7ab/lisp/config/init-ai.el#L37C1-L40C52
  (defun my/codeium ()
    "Decouple codeium from other completions"
    (interactive)
    (cape-interactive #'codeium-completion-at-point)))

;;; Terminal / Shell

(use-package eat
  :disabled
  :ensure t
  (:host "www.codeberg.org" :repo "akib/emacs-eat.git")
  :defer 1
  :hook
  (eshell-load-hook . eat-eshell-mode))

(use-package vterm
  :defer 1
  :init
  (setq vterm-always-compile-module t))

(use-package mistty
  :disabled
  :ensure t
  :defer t
  :commands mistty
  :bind (("C-c s" . mistty)
         :map mistty-prompt-map

         ;; fish: directory history
         ("M-<up>" . mistty-send-key)
         ("M-<down>" . mistty-send-key)
         ("M-<left>" . mistty-send-key)
         ("M-<right>" . mistty-send-key)))

(use-package shell-maker)

;; Tip: `C-c u M-x` ghostel for an additional Ghostel terminal
;;
;; Universal-argument is mapped to `to C-c u`.
(use-package ghostel
  :demand t
  :bind (("C-x m" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-q"  . delete-window)
         ("C-s"  . consult-line)
         ("C-k"  . my/ghostel-send-C-k-and-kill)
         ;; I'm used to go up/down the shell history with M-n/p from eshell
         ;; Simulate this behavior in ghostel by sending C-p and C-n
         ("M-p" . (lambda () (interactive) (ghostel-send-key "p" "ctrl")))
         ("M-n" . (lambda () (interactive) (ghostel-send-key "n" "ctrl")))
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . my/ghostel-project-terminal))
  :init
  (setq ghostel-module-auto-install 'download)
  :config
  (defun my/ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer))
  (add-to-list 'project-switch-commands '(ghostel-project "Terminal" ?t))
  (add-to-list 'project-switch-commands '(my/ghostel-project-terminal "Terminals" ?T)))

(defun my/ghostty-tab-candidates ()
  "Return alist of (LABEL . (WIN-IDX . TAB-IDX)) for all Ghostty tabs."
  (let ((script "tell application \"Ghostty\"
    set out to \"\"
    set wi to 1
    repeat with w in windows
      set ti to 1
      repeat with tb in tabs of w
        set out to out & wi & \"|\" & ti & \"|\" & (name of tb) & \"\n\"
        set ti to ti + 1
      end repeat
      set wi to wi + 1
    end repeat
    return out
  end tell")
        (tmp (make-temp-file "ghostty-list" nil ".applescript")))
    (unwind-protect
        (let* ((raw (progn (with-temp-file tmp (insert script))
                           (string-trim (shell-command-to-string
                                         (concat "osascript " (shell-quote-argument tmp))))))
               (lines (seq-filter (lambda (l) (not (string-empty-p l)))
                                  (split-string raw "\n")))
               (multi (> (length (seq-uniq
                                  (mapcar (lambda (l) (substring l 0 (string-search "|" l)))
                                          lines)))
                         1)))
          (mapcar (lambda (line)
                    (let* ((p1 (string-search "|" line))
                           (p2 (string-search "|" line (1+ p1)))
                           (wi (string-to-number (substring line 0 p1)))
                           (ti (string-to-number (substring line (1+ p1) p2)))
                           (name (substring line (1+ p2)))
                           (label (if multi (format "Win %d: %s" wi name) name)))
                      (cons label (cons wi ti))))
                  lines))
      (delete-file tmp))))

(defun my/ghostty-send-text-to-tab (win-idx tab-idx text)
  "Send TEXT to Ghostty window WIN-IDX tab TAB-IDX, then submit."
  (interactive
   (minibuffer-with-setup-hook
       (lambda () (when (bound-and-true-p corfu-mode) (corfu-mode -1)))
     (let* ((candidates (my/ghostty-tab-candidates))
            (choice (completing-read "Tab: " candidates nil t))
            (target (cdr (assoc choice candidates)))
            (text (read-string "Text: "))
            (msg (read-string "Message (optional): "))
            (final-text (if (string-empty-p msg) text (concat msg "\n\n" text))))
       (list (car target) (cdr target) final-text))))
  (let ((tmp (make-temp-file "ghostty-send")))
    (unwind-protect
        (progn
          (with-temp-file tmp (insert text))
          (call-process
           "osascript" nil nil nil
           "-e" (format "
  tell application \"Ghostty\"
    set t to focused terminal of tab %d of window %d
    set txt to do shell script \"cat %s\"
    input text txt to t
    send key \"return\" to t
  end tell" tab-idx win-idx (shell-quote-argument tmp))))
      (delete-file tmp))))

(defun my/ghostty-send-region-to-tab (text win-idx tab-idx)
    "Send region to a Ghostty tab selected from a completing-read list."
    (interactive
     (let* ((beg (region-beginning))
            (end (region-end))
            (text (buffer-substring-no-properties beg end))
            (source (when (buffer-file-name)
                      (format "# %s:%d-%d\n"
                              (buffer-file-name)
                              (line-number-at-pos beg)
                              (line-number-at-pos end))))
            (include-source (and source (y-or-n-p "Include source? ")))
            (msg (read-string "Message (optional): "))
            (body (if include-source (concat source text) text))
            (final-text (if (string-empty-p msg) body (concat msg "\n\n" body))))
       (minibuffer-with-setup-hook
           (lambda () (when (bound-and-true-p corfu-mode) (corfu-mode -1)))
         (let* ((candidates (my/ghostty-tab-candidates))
                (target (cdr (assoc (completing-read "Tab: " candidates nil t) candidates))))
           (list final-text (car target) (cdr target))))))
    (let ((tmp (make-temp-file "ghostty-send")))
      (unwind-protect
          (progn
            (with-temp-file tmp (insert text))
            (call-process
             "osascript" nil nil nil
             "-e" (format "
  tell application \"Ghostty\"
    set t to focused terminal of tab %d of window %d
    set txt to do shell script \"cat %s\"
    input text txt to t
  end tell" tab-idx win-idx (shell-quote-argument tmp))))
        (delete-file tmp))))

(defun my/copy-region-with-source ()
  "Copy region to kill ring, optionally prefixed with file path and line range."
  (interactive)
  (let* ((beg (region-beginning))
         (end (region-end))
         (text (buffer-substring-no-properties beg end))
         (source (when (buffer-file-name)
                   (format "# %s:%d-%d\n"
                           (buffer-file-name)
                           (line-number-at-pos beg)
                           (line-number-at-pos end))))
         (include-source (and source (y-or-n-p "Include source? ")))
         (final-text (if include-source (concat source text) text)))
    (kill-new final-text)
    (message "Copied%s" (if include-source " with source" ""))))

;; Tip: On state modes:
;;
;; - `C-z` to toggle between Emacs escape modes
;; - `C-S-z` to toggle between Ghostel escape modes
(use-package evil-ghostel
  :after (ghostel evil)
  :hook (ghostel-mode . evil-ghostel-mode)
  :config
  (evil-define-key '(normal insert emacs) evil-ghostel-mode-map
    (kbd "C-S-z")   #'evil-ghostel-toggle-send-escape
    (kbd "C-<tab>") #'tab-bar-switch-to-next-tab
    (kbd "C-S-<tab>") #'tab-bar-switch-to-prev-tab)
  ;; evil-ghostel registers "w" in its ctrl-passthrough list, binding C-w in
  ;; insert state to send ctrl-w to the terminal via evil-define-key* (immediate).
  ;; Use evil-define-key* here too so our override wins after normalisation.
  (evil-define-key* '(normal insert emacs) evil-ghostel-mode-map
    (kbd "C-w") evil-window-map)
  (with-eval-after-load 'doom-modeline
    (doom-modeline-def-segment my/evil-ghostel-escape
      "Show the evil-ghostel ESC routing mode."
      (when (bound-and-true-p evil-ghostel-mode)
        (propertize (format " ESC:%s" evil-ghostel--escape-mode)
                    'face (doom-modeline-face 'doom-modeline-buffer-minor-mode))))
    (advice-add 'evil-ghostel-toggle-send-escape :after
                (lambda (&rest _) (force-mode-line-update)))
    (doom-modeline-def-modeline 'main
      '(eldoc bar window-state workspace-name window-number modals matches follow buffer-info remote-host buffer-position word-count parrot selection-info)
      '(compilation objed-state misc-info project-name persp-name battery grip irc mu4e gnus github debug repl lsp minor-modes my/evil-ghostel-escape input-method indent-info buffer-encoding major-mode process vcs check time))))

;;; Notes

(setq org-dir (expand-file-name "~/Documents/org/"))
(setq org-tasks-path (file-name-concat org-dir "tasks.org"))

(defvar org-roam-dir (file-name-concat org-dir "roam/"))
(defvar org-roam-dailies-dir "daily/")
(defvar org-roam-dailies-path (file-name-concat org-roam-dir org-roam-dailies-dir))

;; Using tasks
;;
;; 1. Capture them with the <C-o> entry point.
;; 2. Refile with <g> (refresh) or <r> (rebuild) in the agenda view
;;
;; Tip: Use the Casual menu at <C-s>
;; Tip: <C-c C-w> (refile) in the capture buffer
;; Tip: Use tasks as trees of tasks

;; https://xenodium.com/emacs-dwim-do-what-i-mean
(defun ar/fetch-url-title (url)
  "Fetch the title of URL."
  (with-current-buffer (url-retrieve-synchronously url)
    (set-buffer-multibyte t)
    (goto-char (point-min))
    (re-search-forward "^$" nil t)
    (dom-text (car (dom-by-tag (libxml-parse-html-region (point) (point-max)) 'title)))))

(defun ar/org-insert-link-dwim ()
  "Like `org-insert-link' but with personal dwim preferences."
  (interactive)
  (let* ((point-in-link (org-in-regexp org-link-any-re 1))
         (clipboard-url (when (string-match-p "^http" (current-kill 0))
                          (current-kill 0)))
         (region-content (when (region-active-p)
                           (buffer-substring-no-properties (region-beginning)
                                                           (region-end)))))
    (cond ((and region-content clipboard-url (not point-in-link))
           (delete-region (region-beginning) (region-end))
           (insert (org-make-link-string clipboard-url region-content)))
          ((and clipboard-url (not point-in-link))
           (insert (org-make-link-string
                    clipboard-url
                    (read-string "title: " (ar/fetch-url-title clipboard-url)))))
          (point-in-link
           (let* ((context (org-element-context))
                  (type (org-element-type context))
                  (url (when (eq type 'link)
                         (org-element-property :raw-link context))))
             (if (and url (string-prefix-p "http" url))
                 (let ((title (ar/fetch-url-title url)))
                   (if title
                       (progn
                         (delete-region (org-element-property :begin context)
                                        (org-element-property :end context))
                         (insert (org-make-link-string url title)))
                     (call-interactively 'org-insert-link)))
               (call-interactively 'org-insert-link))))
          (t
           (call-interactively 'org-insert-link)))))

(use-package org
  :ensure nil
  :defer 1
  :custom
  (org-log-done t)
  ;; Example: [%] or [0/0} then C-c C-C
  (org-hierarchical-todo-statistics t)
  (org-agenda-window-setup 'other-window)
  ;; Something instead of "...", such as " ▾ "
  (org-ellipsis " ↲ ")
  ;; Entities are things like \alpha
  (org-pretty-entities t)
  ;; Stop the empty space
  (org-edit-src-content-indentation 0)
  ;; Display it as if with the appropriate major mode
  (org-src-fontify-natively t)
  ;; Tab should behave as if editing that kind of code
  (org-src-tab-acts-natively t)
  ;; A timestamp or a note will be logged when an entry is refiled
  (org-log-refile t)
  (org-confirm-babel-evaluate nil)
  (org-startup-with-inline-images t)
  (org-todo-keywords '((sequence "TODO(t)" "BLOCKED(b)" "IN-PROGRESS(i)" "REVIEW(r)" "|" "DONE(d)" "CANCELLED(c)")))
  (calendar-week-start-day 1)
  (visual-line-fringe-indicators '(nil right-curly-arrow))
  :config
  ;; Refresh inline images after a babel block regenerates one (e.g.
  ;; mermaid, plantuml, dot)
  (add-hook 'org-babel-after-execute-hook #'org-redisplay-inline-images)
  (setq org-agenda-files (list org-tasks-path))
  (setq diary-show-holidays-flag nil)
  ;; Performance optimisations
  (setq org-agenda-inhibit-startup t)
  (setq org-agenda-span 'day)
  (setq org-agenda-use-tag-inheritance t)
  (setq org-agenda-ignore-properties '(effort appt stats category))
  ;; Hide file names and categories in agenda since we only use one file, show tags
  (setq org-agenda-prefix-format "  %i %?-12t% s")
  ;; Show tags in agenda by not hiding them
  (setq org-agenda-remove-tags nil)
  (setq org-agenda-hide-tags-regexp nil)
  ;; Custom agenda commands
  (setq org-agenda-custom-commands
        '(("d" "Today's tasks"
           ((agenda "" ((org-agenda-span 1)
                        (org-agenda-show-log t)
                        (org-agenda-log-mode-items '(closed clock state))))
            (todo "TODO" ((org-agenda-todo-ignore-scheduled t)))))
          ("w" "Week view"
           ((agenda "" ((org-agenda-span 7)
                        (org-agenda-start-on-weekday nil)
                        (org-agenda-start-day "today")
                        (org-agenda-show-log t)
                        (org-agenda-log-mode-items '(closed clock state))))
            (todo "TODO" ((org-agenda-todo-ignore-scheduled t)))))
          ("m" "Month view"
           ((agenda "" ((org-agenda-span 30)
                        (org-agenda-start-on-weekday nil)
                        (org-agenda-start-day "today")
                        (org-agenda-show-log t)
                        (org-agenda-log-mode-items '(closed clock state))))
            (todo "TODO" ((org-agenda-todo-ignore-scheduled t)))))))
  ;; Auto-save agenda files when modified
  (advice-add 'org-agenda-todo :after #'org-save-all-org-buffers)
  (advice-add 'org-agenda-priority :after #'org-save-all-org-buffers)
  (advice-add 'org-agenda-schedule :after #'org-save-all-org-buffers)
  (advice-add 'org-agenda-deadline :after #'org-save-all-org-buffers)
  ;; Auto-refresh agenda when agenda files are saved
  (defvar my/org-agenda-current-key nil
    "The key of the current custom agenda command.")

  (defun my/org-agenda-with-key (key)
    "Open org-agenda with KEY and remember it for refresh."
    (interactive)
    (setq my/org-agenda-current-key key)
    (org-agenda nil key))

  (defun my/org-agenda-refresh-on-save ()
    "Refresh org-agenda buffers when an agenda file is saved."
    (when (and (derived-mode-p 'org-mode)
               (member (buffer-file-name) (org-agenda-files)))
      (when (get-buffer "*Org Agenda*")
        (if my/org-agenda-current-key
            (org-agenda nil my/org-agenda-current-key)
          (with-current-buffer "*Org Agenda*"
            (org-agenda-redo-all t))))))
  (add-hook 'after-save-hook #'my/org-agenda-refresh-on-save)
  ;; Optional refile for completed tasks (disabled by default)
  (defun my/auto-refile-done-tasks ()
    "Prompt to refile DONE and CANCELLED tasks."
    (when (and (member org-state '("DONE" "CANCELLED"))
               (org-get-heading t t t t)
               (y-or-n-p "Refile this completed task? "))
      (let ((org-refile-targets '((org-agenda-files :maxlevel . 2))))
        (org-refile))))
  ;; Uncomment the line below to enable auto-refile prompting
  ;; (add-hook 'org-after-todo-state-change-hook #'my/auto-refile-done-tasks)
  ;; Function to interactively collect tags
  (defun my/collect-tags ()
    "Collect tags one by one, stopping at empty input, and format them as :tag1:tag2:..."
    (let ((tags '())
          tag)
      (while (not (string-empty-p (setq tag (read-string "Tag (empty to finish): "))))
        (push tag tags))
      (if tags
          (concat ":" (string-join (nreverse tags) ":") ":")
        "")))
  (defun my/org-toggle-statistics-cookie ()
    "Toggle a statistics cookie ([/] or [%]) on the current heading.
The cookie shows the count/percentage of DONE tasks among children."
    (interactive)
    (save-excursion
      (org-back-to-heading t)
      (let* ((heading (org-get-heading t t t t))
             (cookie-pattern "\\s-+\\[[0-9]*/[0-9%]*\\]"))
        (if (string-match cookie-pattern heading)
            ;; Remove existing cookie
            (org-edit-headline (replace-match "" t t heading))
          ;; Add new cookie
          (org-edit-headline (concat heading " [/]"))
          (org-update-statistics-cookies t)))))
  (setq org-capture-templates
        '(("t" "Task" entry
           (file org-tasks-path)
           "* TODO %^{Description} %(my/collect-tags)\n  SCHEDULED: %^t"
           :immediate-finish nil
           :refile-targets ((org-agenda-files :maxlevel . 2)))))
  (defun my/load-org-babel-languages ()
    "Load org-babel languages on first org file."
    (org-babel-do-load-languages
     'org-babel-load-languages
     '((org . t)
       (python . t)
       (verb . t)
       (emacs-lisp . t)
       (shell . t)
       (calc . t)
       (elixir . t)
       (rust . t)
       (mermaid . t)
       (git-permalink . t)))
    (remove-hook 'org-mode-hook #'my/load-org-babel-languages))
  (add-hook 'org-mode-hook #'my/load-org-babel-languages)
  (defun my/warn-long-lines-org ()
    "Warn about long lines in org files with option to wrap them."
    (when (and (derived-mode-p 'org-mode)
               (save-excursion
                 (goto-char (point-min))
                 (re-search-forward "^.\\{801,\\}$" nil t)))
      (let ((choice (read-char-choice
                     "File contains very long lines. (w)rap lines, (s)ave anyway, or (c)ontinue? "
                     '(?w ?s ?c))))
        (cond
         ((eq choice ?w)
          (my/wrap-long-lines-org 800)
          (message "Long lines wrapped to 800 characters."))
         ((eq choice ?s)
          ;; Save anyway, do nothing
          nil)
         ((eq choice ?c)
          (signal 'quit nil))))))

  (defun my/wrap-long-lines-org (limit)
    "Wrap lines longer than LIMIT characters in org-mode buffers."
    (interactive "nLimit: ")
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line-start (line-beginning-position))
              (line-end (line-end-position)))
          (when (> (- line-end line-start) limit)
            (goto-char line-start)
            (while (and (< (current-column) limit)
                        (< (point) line-end))
              (forward-char))
            ;; Move back to find a good break point (space or punctuation)
            (while (and (> (current-column) 0)
                        (not (looking-back "\\s-\\|[.,;!?]" 1)))
              (backward-char))
            ;; If we couldn't find a good break point, use the limit
            (when (= (current-column) 0)
              (goto-char line-start)
              (forward-char limit))
            ;; Insert newline if we're not at the end of line
            (when (< (point) line-end)
              (insert "\n")
              ;; Update line-end since we inserted a newline
              (setq line-end (line-end-position)))))
        (forward-line 1))))
  :hook
  (org-mode . visual-line-mode)
  (org-mode . org-indent-mode)
  (org-after-todo-state-change .
                               (lambda ()
                                 (when (string= org-state "DONE")
                                   (org-cycle))))
  (org-after-todo-state-change . org-update-parent-todo-statistics)
  (org-mode .
            (lambda ()
              (flycheck-mode 1)
              (flycheck-select-checker 'org-long-lines-custom)))

  (org-mode .
            (lambda ()
              (add-hook 'before-save-hook #'my/warn-long-lines-org nil t)
              (add-hook 'before-save-hook
                        (lambda () (org-update-statistics-cookies t))
                        nil t))))

(use-package ob-async
  :after org)

;; Tip: src blocks: C-c ' to edit as buffer
(use-package org-roam
  :defer t
  :after (org transient)
  :init
  ;; `:init' runs unconditionally at load time, unlike the deferred `:config'
  ;; below. `local.el' populates this alist via its own `with-eval-after-load
  ;; 'org-roam', and same-file eval-after-load handlers run in reverse of
  ;; registration order, so this defvar must not itself be deferred behind
  ;; org-roam loading or it can lose that race and end up unbound.
  (defvar my/org-roam-capture-types nil
    "Alist of (DESCRIPTION . COMMAND) offered by `my/org-roam-capture-dispatch'.")

  (defun my/org-roam-capture-dispatch ()
    "Pick an Org-roam capture type and run it."
    (interactive)
    (funcall (cdr (assoc (completing-read "Roam capture: " my/org-roam-capture-types nil t)
                         my/org-roam-capture-types))))
  :custom
  (org-roam-directory (file-truename org-roam-dir))
  (org-roam-dailies-directory org-roam-dailies-dir)
  (org-roam-completion-everywhere nil)
  (org-roam-mode-sections (list #'org-roam-backlinks-section
                                #'my/org-roam-forward-links-section
                                #'org-roam-reflinks-section))
  :config
  ;; If you're using a vertical completion framework, you might want a more informative completion interface
  (setq org-roam-node-display-template (concat "${title:*} " (propertize "${tags:10}" 'face 'org-tag)))
  ;; RETURN will follow links in org-mode files
  (setq org-return-follows-link  t)

  (defun my/org-roam--repair-property-drawer ()
    "Remove blank lines from a leading `:PROPERTIES:' drawer at point.
Org does not recognize a drawer containing a blank line, which makes
`org-entry-put' insert a duplicate drawer instead of editing the
existing one."
    (when (looking-at-p "^[ \t]*:PROPERTIES:[ \t]*$")
      (let ((end (save-excursion
                   (when (re-search-forward "^[ \t]*:END:[ \t]*$" nil t)
                     (point-marker)))))
        (when end
          (while (re-search-forward "^[ \t]*\n" end t)
            (replace-match ""))))))

  (defun my/org-roam-update-timestamps ()
    "Maintain `:CREATED:' and `:MODIFIED:' file properties on Org-roam files.
`:CREATED:' is set once, parsed from the `%<%Y%m%d%H%M%S>' prefix
Org-roam's default capture template already stamps every filename
with. `:MODIFIED:' is rewritten on every save."
    (when (and buffer-file-name (org-roam-file-p))
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (my/org-roam--repair-property-drawer)
          (unless (org-entry-get (point) "CREATED")
            (when-let* ((name (file-name-nondirectory buffer-file-name))
                        ((string-match "\\`\\([0-9]\\{14\\}\\)-" name))
                        (ts (match-string 1 name))
                        (time (encode-time (list (string-to-number (substring ts 12 14))
                                                 (string-to-number (substring ts 10 12))
                                                 (string-to-number (substring ts 8 10))
                                                 (string-to-number (substring ts 6 8))
                                                 (string-to-number (substring ts 4 6))
                                                 (string-to-number (substring ts 0 4))))))
              (org-entry-put (point) "CREATED" (format-time-string "[%Y-%m-%d %a %H:%M]" time))))
          (org-entry-put (point) "MODIFIED" (format-time-string "[%Y-%m-%d %a %H:%M]" (current-time)))))))

  (defun my/org-roam-dailies-ensure-heading-ids ()
    "Give every top-level heading in an Org-roam dailies file an `:ID:' property."
    (require 'org-roam-dailies)
    (when (and buffer-file-name (org-roam-dailies--daily-note-p))
      (org-map-entries #'org-id-get-create "LEVEL=1" 'file)))

  (defvar my/org-hover-width 80
    "Width to cut each line of an Org hover summary to.")

  (defun my/org-roam-node-excerpt (node lines width)
    "Return the first LINES lines of NODE's text, each cut to WIDTH.
Skip blank lines, headings, drawers, keywords, and planning lines, as
they're structure rather than what the note says, and show links as
their descriptions."
    (with-temp-buffer
      (insert-file-contents (org-roam-node-file node))
      (goto-char (org-roam-node-point node))
      (let* ((heading-p (looking-at-p "\\*+ "))
             (start (if heading-p (line-beginning-position 2) (point)))
             ;; Stop a heading node at the next heading, so its excerpt
             ;; doesn't run into its children or siblings.
             (end (save-excursion
                    (goto-char start)
                    (if (and heading-p (re-search-forward "^\\*+ " nil t))
                        (match-beginning 0)
                      (point-max)))))
        (thread-last (buffer-substring-no-properties start end)
                     (string-lines)
                     (mapcar #'string-trim)
                     (seq-remove (lambda (line)
                                   (or (string-empty-p line)
                                       (string-match-p (rx bos (| (seq ":" (+ (any "A-Za-z_+-")) ":")
                                                                  (seq (+ "*") " ")
                                                                  "#+" "CLOSED:" "SCHEDULED:" "DEADLINE:"))
                                                       line))))
                     (take lines)
                     (mapcar (lambda (line)
                               (truncate-string-to-width (org-link-display-format line) width nil nil "…")))))))

  (defun my/org-roam-titles (titles max)
    "Return the first MAX unique TITLES, noting how many were left out."
    (let ((titles (delete-dups titles)))
      (append (take max titles)
              (when (> (length titles) max)
                (list (format "+%d more" (- (length titles) max)))))))

  (defun my/org-hover-format (fields)
    "Format FIELDS, each (SYMBOL NAME VALUE [PLAIN]), one per line.
Skip fields without a VALUE. Put a string VALUE after its name, and a
list below it, bulleted unless PLAIN."
    (let* ((fields (seq-filter #'caddr fields))
           (label (lambda (field) (format "%s %s:" (nth 0 field) (nth 1 field))))
           ;; Symbols like ✎ draw wider than others, so line up single
           ;; values at a column just past the longest label, rather than
           ;; with spaces.
           (column (1+ (apply #'max 0 (mapcar (lambda (field) (string-width (funcall label field)))
                                              (seq-filter (lambda (field) (stringp (nth 2 field))) fields)))))
           (fit (lambda (text width) (truncate-string-to-width text width nil nil "…"))))
      (string-join
       (mapcar (lambda (field)
                 (seq-let (_symbol _name value plain) field
                   (if (stringp value)
                       (concat (funcall label field)
                               (propertize " " 'display `(space :align-to ,column))
                               (funcall fit value (- my/org-hover-width column)))
                     (string-join (cons (funcall label field)
                                        (mapcar (lambda (item)
                                                  (funcall fit (if plain item (concat "• " item))
                                                           my/org-hover-width))
                                                value))
                                  "\n"))))
               fields)
       "\n")))

  (defun my/org-roam-node-summary (node)
    "Return NODE's title, dates, tags, links, and the start of its body."
    (let* ((props (org-roam-node-properties node))
           (date (lambda (prop)
                   (when-let* ((timestamp (cdr (assoc prop props))))
                     (string-trim timestamp "\\[" "]"))))
           (backlinks (mapcar (lambda (backlink)
                                (org-roam-node-title (org-roam-backlink-source-node backlink)))
                              (org-roam-backlinks-get node)))
           ;; Org-roam only has an API for backlinks, so read forward links
           ;; from its database.
           (forward-links (delq nil (mapcar (lambda (row)
                                              (when-let* ((dest (org-roam-node-from-id (car row))))
                                                (org-roam-node-title dest)))
                                            (org-roam-db-query
                                             [:select :distinct [dest] :from links
                                              :where (and (= source $s1) (= type "id"))]
                                             (org-roam-node-id node)))))
           (body (my/org-roam-node-excerpt node 3 my/org-hover-width)))
      ;; A link's description can differ from the title it points to.
      (my/org-hover-format
       `(("◆" "Title" ,(org-roam-node-title node))
         ("◷" "Created" ,(funcall date "CREATED"))
         ("✎" "Modified" ,(funcall date "MODIFIED"))
         ("⌗" "Tags" ,(org-roam-node-tags node))
         ("←" "Backlinks" ,(my/org-roam-titles backlinks 8))
         ("→" "Links" ,(my/org-roam-titles forward-links 8))
         ("¶" "Body" ,body t)))))

  (defun my/org-roam-eldoc-link (&rest _)
    "Return a summary of the Org-roam node linked at point, for ElDoc."
    (when-let* ((link (org-element-lineage (org-element-context) 'link t))
                ((equal (org-element-property :type link) "id"))
                (node (org-roam-node-from-id (org-element-property :path link))))
      (my/org-roam-node-summary node)))

  (defun my/org-eldoc-footnote (&rest _)
    "Return the title, link, and text of the footnote at point, for ElDoc."
    (when-let* ((reference (org-element-lineage (org-element-context) 'footnote-reference t))
                (label (org-element-property :label reference))
                (definition (nth 3 (org-footnote-get-definition label))))
      (let* ((definition (string-clean-whitespace definition))
             ;; Footnotes are usually a source link and a note, so take the
             ;; first link as the source.
             (bracket-p (string-match org-link-bracket-re definition))
             (link-p (or bracket-p (string-match org-link-plain-re definition)))
             (link (when link-p (match-string (if bracket-p 1 0) definition)))
             (title (when bracket-p (match-string 2 definition)))
             ;; Drop the separator left behind by the link, like the "; " in
             ;; "[[a][A]]; [[b][B]]".
             (text (org-link-display-format
                    (string-trim (if link-p (replace-match "" t t definition) definition)
                                 (rx (* (any " ,;:."))))))
             (lines (unless (string-empty-p text)
                      (string-lines (string-fill text my/org-hover-width)))))
        (my/org-hover-format
         `(("◆" "Title" ,title)
           ;; File links are long absolute paths, so keep more of the
           ;; useful end in view.
           ("↗" "Link" ,(when link
                          (if (string-prefix-p "file:" link)
                              (abbreviate-file-name (string-remove-prefix "file:" link))
                            link)))
           ("¶" "Text" ,(if (> (length lines) 3)
                            (append (take 2 lines) (list (concat (nth 2 lines) "…")))
                          lines)
            t))))))

  (defun my/org-roam-find-by-tag ()
    "Find a tagged Org-roam node using space-separated Orderless terms.
Match only tags, in any order, while displaying node titles as context."
    (interactive)
    (require 'orderless)
    ;; Work with the nodes returned by Org-roam so the selected candidate can
    ;; be passed directly to `org-roam-node-visit'.  Untagged nodes cannot
    ;; match this picker, so leave them out from the start.
    (let* ((nodes (seq-filter #'org-roam-node-tags (org-roam-node-list)))
           (candidates
            (mapcar (lambda (node)
                      (let* ((id (org-roam-node-id node))
                             (candidate
                              (concat
                               (format "%s  %s"
                                       (propertize
                                        (string-join
                                         (mapcar (lambda (tag) (concat "#" tag))
                                                 (org-roam-node-tags node))
                                         " ")
                                        'face 'org-tag)
                                       (org-roam-node-title node))
                               ;; Keep candidates unique without displaying IDs.
                               (propertize (format " [%s]" id) 'invisible t))))
                        (add-text-properties
                         0 (length candidate)
                         `(org-roam-node-id ,id
                           org-roam-node-tags ,(org-roam-node-tags node)
                           org-roam-node-title ,(org-roam-node-title node))
                         candidate)
                        (cons candidate node)))
                    nodes))
           ;; Keep a tags-only version of each display candidate.  Orderless
           ;; filters these strings instead of accidentally matching titles.
           (tag-strings
            (mapcar (lambda (entry)
                      (cons (car entry)
                            (string-join (org-roam-node-tags (cdr entry)) " ")))
                    candidates))
           ;; Advertise the Org-roam category so Embark dispatches to the
           ;; node exporter below.  Preserve database order in the UI.
           (table
            (lambda (string pred action)
              (if (eq action 'metadata)
                  '(metadata
                    (category . org-roam-node)
                    (display-sort-function . identity)
                    (cycle-sort-function . identity))
                (complete-with-action action candidates string pred))))
           (matches
            (lambda (string table pred _point)
              (let ((tags (orderless-filter string (mapcar #'cdr tag-strings))))
                (seq-filter
                 (lambda (candidate)
                   (member (cdr (assoc candidate tag-strings)) tags))
                 (all-completions "" table pred)))))
           ;; Keep tag-only matching local to this picker.
           (completion-styles-alist
            (cons (list 'my/org-roam-tags
                        (lambda (string table pred point)
                          (let ((found (funcall matches string table pred point)))
                            (cond ((null found) nil)
                                  ((member string found) t)
                                  ((null (cdr found))
                                   (cons (car found) (length (car found))))
                                  (t (cons string point)))))
                        matches
                        "Match Org-roam tags with Orderless.")
                  completion-styles-alist))
           (completion-styles '(my/org-roam-tags))
           (completion-category-defaults nil)
           (completion-category-overrides nil))
      (unless candidates
        (user-error "No tagged Org-roam nodes found"))
      (org-roam-node-visit
       (cdr (assoc (completing-read "Find by tag: " table nil t)
                   candidates)))))

  (define-derived-mode my/org-roam-node-export-mode tabulated-list-mode
    "Org-roam Nodes"
    "Mode for Org-roam nodes exported from tag completion."
    ;; A tabulated list gives exported results sortable columns and a stable
    ;; row ID without exposing the Org-roam UUID.
    (setq tabulated-list-format [("Tags" 30 t)
                                 ("Title" 60 t)]
          tabulated-list-padding 2)
    (tabulated-list-init-header))

  (defun my/org-roam-node-export-visit ()
    "Visit the Org-roam node on the current exported row."
    (interactive)
    (if-let* ((id (tabulated-list-get-id))
              (node (org-roam-node-from-id id)))
        (org-roam-node-visit node)
      (user-error "No Org-roam node on this row")))

  (keymap-set my/org-roam-node-export-mode-map "RET"
              #'my/org-roam-node-export-visit)
  ;; Evil's normal-state RET takes precedence over the major-mode map.
  (evil-define-key 'normal my/org-roam-node-export-mode-map (kbd "RET")
    #'my/org-roam-node-export-visit)

  (defun my/org-roam-node-export (candidates)
    "Export Org-roam CANDIDATES to a useful tabulated node buffer."
    (set-buffer (get-buffer-create "*Org-roam tag results*"))
    (my/org-roam-node-export-mode)
    ;; Recover the node data attached to each completion candidate and use
    ;; the UUID only as `tabulated-list-mode's invisible row identifier.
    (setq tabulated-list-entries
          (mapcar
           (lambda (candidate)
             (let ((id (get-text-property 0 'org-roam-node-id candidate)))
               (list id
                     (vector
                      (string-join
                       (get-text-property 0 'org-roam-node-tags candidate) " ")
                      (get-text-property 0 'org-roam-node-title candidate)))))
           candidates))
    (tabulated-list-print t))

  ;; `embark-export' dispatches exporters by completion category.
  (with-eval-after-load 'embark
    (setf (alist-get 'org-roam-node embark-exporters-alist)
          #'my/org-roam-node-export))
  (transient-define-prefix org-structure-transient-menu ()
    ["Structure"
     [("i" "Insert" org-meta-return)
      ("t" "Toggle" org-toggle-heading)]]
    [("p" "Set property" org-set-property)])
  (transient-define-prefix org-transient-menu ()
    "Org command menu."
    ["Capture"
     [("c" "All" org-capture)
      ("C" "All (Roam)" org-roam-capture)]
     [("k" "Task" (lambda () (interactive) (org-capture nil "t")))
      ("r" "Roam" my/org-roam-capture-dispatch)]]
    ["Navigation"
     [("s" "Search" consult-org-roam-search)
      ("f" "Find" org-roam-node-find)
      ("F" "Find by tag" my/org-roam-find-by-tag)]
     [("i" "Insert" org-roam-node-insert)
      ("g" "Graph" org-roam-graph)]]
    ["Dailies"
     [("t" "Goto today" org-roam-dailies-goto-today)
      ("y" "Goto yesterday" org-roam-dailies-goto-yesterday)
      ("d" "Goto date" org-roam-dailies-goto-date)]
     [("T" "Capture today" org-roam-dailies-capture-today)
      ("Y" "Capture yesterday" org-roam-dailies-capture-yesterday)
      ("D" "Capture date" org-roam-dailies-capture-date)]
     [("p" "Goto previous" org-roam-dailies-goto-previous-note)
      ("n" "Goto next" org-roam-dailies-goto-next-note)]]
    ["Agenda"
     [("d" "Day view" (lambda () (interactive) (my/org-agenda-with-key "d")))
      ("w" "Week view" (lambda () (interactive) (my/org-agenda-with-key "w")))]
     [("a" "Default" (lambda () (interactive) (my/org-agenda-with-key "a")))]]
    [("S" "Structure" org-structure-transient-menu)])

  (cl-defun my/org-roam-forward-links-get (node &key unique)
    "Return the forward (outgoing) links for NODE.
Mirrors `org-roam-backlinks-get', but matches the `links' table on
SOURCE instead of DEST, since forward links point away from NODE
rather than toward it."
    (let* ((sql (if unique
                    [:select :distinct [source dest pos properties]
                     :from links
                     :where (= source $s1)
                     :and (= type "id")
                     :group :by dest
                     :having (funcall min pos)]
                  [:select [source dest pos properties]
                   :from links
                   :where (= source $s1)
                   :and (= type "id")]))
           (links (org-roam-db-query sql (org-roam-node-id node))))
      (cl-loop for link in links
               collect (pcase-let ((`(,source-id ,dest-id ,pos ,properties) link))
                         (org-roam-populate
                          (org-roam-backlink-create
                           :source-node (org-roam-node-create :id source-id)
                           :target-node (org-roam-node-create :id dest-id)
                           :point pos
                           :properties properties))))))

  (defun my/org-roam-forward-links-sort (a b)
    "Sort forward links A and B by the title of the node they point to."
    (string< (org-roam-node-title (org-roam-backlink-target-node a))
             (org-roam-node-title (org-roam-backlink-target-node b))))

  (cl-defun my/org-roam-forward-links-section (node &key (unique nil))
    "Forward (outgoing) links section for NODE.
Mirrors `org-roam-backlinks-section', except the heading names the
node being linked *to*, and the preview comes from NODE's own file
at the link's position rather than from the other node's file."
    (when-let* ((links (seq-sort #'my/org-roam-forward-links-sort
                                  (my/org-roam-forward-links-get node :unique unique))))
      ;; `org-roam-backlinks-section' ends with an extra newline outside its
      ;; node sections. Drop only that one, as the node sections' own newlines
      ;; must stay inside them or folding them leaves a blank line behind.
      (when (and (eq (char-before) ?\n)
                 (eq (char-before (1- (point))) ?\n))
        (delete-char -1))
      (magit-insert-section (org-roam-forward-links)
        (magit-insert-heading "Forward links:")
        (dolist (link links)
          (magit-insert-section section (org-roam-node-section)
            (let ((outline (if-let* ((outline (plist-get (org-roam-backlink-properties link) :outline)))
                                (mapconcat #'org-link-display-format outline " > ")
                              "Top")))
              (insert (concat (propertize (org-roam-node-title (org-roam-backlink-target-node link))
                                          'font-lock-face 'org-roam-title)
                              (format " (%s)"
                                      (propertize outline 'font-lock-face 'org-roam-olp)))))
            (magit-insert-heading)
            (oset section node (org-roam-backlink-target-node link))
            (magit-insert-section section (org-roam-preview-section)
              (insert (org-roam-fontify-like-in-org-mode
                       (org-roam-preview-get-contents (org-roam-node-file node)
                                                      (org-roam-backlink-point link)))
                      "\n")
              (oset section file (org-roam-node-file node))
              (oset section point (org-roam-backlink-point link))
              (insert ?\n))))
        (insert ?\n))))

  ;; Auto-show org-roam backlinks in a scrollable bottom window, à la
  ;; Flycheck's errors list. The window appears when the node at point has
  ;; backlinks and disappears when it does not. Its height fits the content
  ;; up to `my/org-roam-backlinks-window-max-height' lines, scrolling beyond.
  (add-to-list 'display-buffer-alist
               `(,(rx bos "*org-roam*" eos)
                 (display-buffer-reuse-window
                  display-buffer-in-side-window)
                 (side              . bottom)
                 (slot              . 1)
                 (window-height     . 10)
                 (window-parameters . ((no-delete-other-windows . t)))))

  (defvar my/org-roam-backlinks-window-max-height 10
    "Max body height (in lines) of the org-roam backlinks bottom window.")

  (defun my/org-roam-backlinks-fit-window (&rest _)
    "Fit the *org-roam* side window to its content, bounded.
Runs after each render so the height tracks the node at point. The
height is preserved afterwards so `balance-windows' (and similar)
leave this window alone; the preservation is released around our own
fit so re-renders can still resize it."
    (when-let* ((w (get-buffer-window org-roam-buffer)))
      (when (window-parameter w 'window-side)
        (window-preserve-size w nil nil)  ; release so we can resize
        (fit-window-to-buffer w my/org-roam-backlinks-window-max-height 4)
        (window-preserve-size w nil t)))) ; re-preserve against balance-windows

  (defun my/org-roam-collapse-node-sections (&rest _)
    "Collapse each backlink/reflink node section in the *org-roam* buffer.
Keeps section headings and node titles visible, folding their previews.
Run after render because org-roam does not apply
`magit-section-initial-visibility-alist' to its own sections."
    (when (get-buffer org-roam-buffer)
      (with-current-buffer org-roam-buffer
        (when (and (derived-mode-p 'magit-section-mode)
                   (bound-and-true-p magit-root-section))
          (cl-labels ((walk (sec)
                        (when (eq (oref sec type) 'org-roam-node-section)
                          (magit-section-hide sec))
                        (dolist (c (oref sec children)) (walk c))))
            (dolist (c (oref magit-root-section children)) (walk c)))))))

  (defun my/org-roam-backlinks-after-render (&rest _)
    "Collapse node sections, then fit the *org-roam* side window.
Collapse first so the window is fitted to the folded height."
    (my/org-roam-collapse-node-sections)
    (my/org-roam-backlinks-fit-window))

  (advice-add 'org-roam-buffer-render-contents :after
              #'my/org-roam-backlinks-after-render)
  ;; Org-roam only re-renders when the node changes, so a window reopened
  ;; for the same node would otherwise be left unfitted and unpreserved.
  (advice-add 'org-roam-buffer-toggle :after #'my/org-roam-backlinks-fit-window)

  (defvar my/org-roam-backlinks-auto--running nil
    "Reentrancy guard for `my/org-roam-backlinks-auto'.")

  (defun my/org-roam-backlinks-auto (&rest _)
    "Show *org-roam* in a bottom window iff the node at point has backlinks
or forward links. Hide it again when the current buffer is not a
node, or the node has neither. Designed to run from
`window-selection-change-functions'."
    (unless (or my/org-roam-backlinks-auto--running
                (minibufferp)
                (string= (buffer-name) org-roam-buffer))
      (let ((my/org-roam-backlinks-auto--running t))
        (let* ((node (and (buffer-file-name)
                          (org-roam-file-p)
                          (ignore-errors (org-roam-node-at-point))))
               (links (and node (or (org-roam-backlinks-get node)
                                    (my/org-roam-forward-links-get node))))
               (visible (eq (org-roam-buffer--visibility) 'visible)))
          (cond
           ((and links (not visible)) (org-roam-buffer-toggle))
           ((and (not links) visible) (org-roam-buffer-toggle)))))))

  (defun my/org-roam-backlinks-auto-enable ()
    "Enable the automatic org-roam backlinks bottom window."
    (interactive)
    (add-hook 'window-selection-change-functions #'my/org-roam-backlinks-auto)
    (message "Org-roam backlinks auto-window enabled"))

  (defun my/org-roam-backlinks-auto-disable ()
    "Disable the automatic org-roam backlinks bottom window."
    (interactive)
    (remove-hook 'window-selection-change-functions #'my/org-roam-backlinks-auto)
    (when (eq (org-roam-buffer--visibility) 'visible)
      (org-roam-buffer-toggle))
    (message "Org-roam backlinks auto-window disabled"))

  (my/org-roam-backlinks-auto-enable)
  ;; Force global keybinding to override macOS system binding for cmd-o
  ;; (global-set-key (kbd "s-o") 'org-transient-menu)
  :bind
  (("s-o" . org-transient-menu)
   ("C-c n l" . org-roam-buffer-toggle)
   ("C-c n f" . org-roam-node-find)
   ("C-c n g" . org-roam-graph)
   ("C-c n i" . org-roam-node-insert)
   ("C-c n c" . org-roam-capture)
   ("C-c n j" . org-roam-dailies-capture-today)
   :map org-mode-map
   ("C-M-i" . completion-at-point))
  :hook
  (after-init . org-roam-db-autosync-mode)
  (org-mode . (lambda ()
                ;; `org-roam-db-autosync-mode' loads only org-roam-db, not
                ;; org-roam itself.  Load the deferred :config (and its
                ;; helpers) before installing callbacks that use them.
                (require 'org-roam)
                (add-hook 'before-save-hook #'my/org-roam-update-timestamps nil t)
                (add-hook 'before-save-hook #'my/org-roam-dailies-ensure-heading-ids nil t)
                ;; Org has no hover popup, so summarise linked nodes in a
                ;; box at point, as Eglot buffers do for symbols.
                (add-hook 'eldoc-documentation-functions #'my/org-roam-eldoc-link nil t)
                (add-hook 'eldoc-documentation-functions #'my/org-eldoc-footnote nil t)
                (eldoc-box-hover-at-point-mode)))
  (kill-emacs . (lambda ()
                  (when (fboundp 'org-roam-db-sync)
                    (message "Syncing org-roam database...")
                    (org-roam-db-sync)))))

(use-package org-ql
  :after org
  :defer t)

(use-package org-roam-ql
  :after (org org-roam org-ql)
  :defer t)

(use-package org-roam-ql-ql
  :after (org org-roam org-ql org-roam-ql)
  :defer t
  :config
  (org-roam-ql-ql-init))

;; Example:
;;
;; #+transclude: [[id:30AF155E-EC51-4B5D-80E0-C19ED52E14BF]]
;;
;; Then run `M-x org-transclusion-add`
(use-package org-transclusion
  :after org
  :defer 1)

;; Example:
;;
;; #+begin_src git-permalink :url https://github.com/emacs-mirror/emacs/blob/a4dcc8b9a94466c792be3743760a4a45cf6e1e61/lisp/emacs-lisp/ring.el#L48-L52
;; #+end_src
(use-package ob-git-permalink
  :defer t
  :commands org-babel-execute:git-permalink)

(use-package ob-mermaid
  :defer t
  :commands org-babel-execute:mermaid)

;; #+begin_src gptel
;; What is the capital of France?
;; #+end_src
;;
;; #+RESULTS:
;; : The capital of France is Paris.
(use-package ob-gptel
  :ensure t
  (:host github :repo "jwiegley/ob-gptel")
  :after org
  :commands org-babel-execute:gptel)

(use-package org-modern
  :after org
  :hook
  (org-mode . org-modern-mode)
  (org-agenda-finalize . org-modern-agenda)
  :custom
  (org-modern-tag t)
  (org-modern-star 'replace))

(use-package ox-pandoc
  :after org
  :custom
  ;; Inline example:
  ;;
  ;; #+PANDOC_OPTIONS: wrap:none
  (org-pandoc-options-for-markdown        '((wrap . "none")))
  (org-pandoc-options-for-markdown_mmd    '((wrap . "none")))
  (org-pandoc-options-for-markdown_github '((wrap . "none"))))

(use-package org-download
  :after (org org-roam))

(use-package org-link-favicon
  :disabled
  :ensure nil
  :after (org nerd-icons)
  :load-path "user/"
  :hook (org-mode . org-link-favicon-mode)
  :commands (org-link-favicon-refresh-buffer
             org-link-favicon-clear-cache))

;;; UI

(use-package ansi-color
  :ensure nil
  :config
  ;; Process ANSI colour codes in compilation buffer
  (defun colourise-compilation-buffer ()
    (let ((inhibit-read-only t))
      (ansi-color-apply-on-region compilation-filter-start (point))))

  (defun my/ansi-colourise-log-buffer ()
    "Apply ANSI colours to a `.log' buffer and follow incremental updates."
    (when (and buffer-file-name
               (string-match-p "\\.log\\'" buffer-file-name))
      (let ((inhibit-read-only t))
        (ansi-color-apply-on-region (point-min) (point-max)))
      (add-hook 'after-change-functions
                (lambda (start end _len)
                  (let ((inhibit-read-only t))
                    (ansi-color-apply-on-region start end)))
                nil t)))
  :hook
  (compilation-filter . colourise-compilation-buffer)
  (find-file . my/ansi-colourise-log-buffer)
  (after-revert . my/ansi-colourise-log-buffer)
  (fundamental-mode . (lambda ()
                        (when (string-match-p "\\*gs\\*" (buffer-name))
                          (add-hook 'after-change-functions
                                    (lambda (start end _len)
                                      (let ((inhibit-read-only t))
                                        (ansi-color-apply-on-region start end)))
                                    nil t)))))

(add-hook 'emacs-startup-hook
          (lambda () (run-with-timer 0.1 nil #'which-key-mode)))

(defun my/set-frame-transparency (alpha-value)
  (if (and (>= alpha-value 0) (<= alpha-value 100))
      (progn
        (set-frame-parameter nil 'alpha alpha-value)
        (message "Frame transparency set to %d%%" alpha-value))
    (message "Invalid transparency value. Please enter a number between 0 and 100.")))

(my/set-frame-transparency 99)

;; https://www.reddit.com/r/emacs/comments/1mrqi6p/emacs_toggle_transparency_with_interactive/
(defun my/toggle-frame-transparency ()
  "Toggle frame transparency with user-specified opacity value.
Prompts user whether to enable transparency. If yes, asks for opacity value (0-100).
If no, restores full opacity. Only affects the active frame."
  (interactive)
  (if (y-or-n-p "Enable frame transparency? ")
      (let ((alpha-value (read-number "Enter transparency value (0-100, default 99): " 99)))
        (my/set-frame-transparency alpha-value))
    (progn
      (set-frame-parameter nil 'alpha 100)
      (message "Frame transparency disabled (full opacity restored)"))))

(use-package indent-bars
  :ensure t
  :custom
  (indent-bars-treesit-support t)
  (indent-bars-no-descend-string t)
  :hook
  (prog-mode . indent-bars-mode))

(use-package aggressive-indent
  :disabled
  :hook
  (prog-mode . aggressive-indent-mode))

;; Windows
(global-set-key (kbd "C-h") 'windmove-left) ; Use F1 instead of C-h for help-command
(global-set-key (kbd "C-l") 'windmove-right)
(global-set-key (kbd "C-k") 'windmove-up)
(global-set-key (kbd "C-j") 'windmove-down)

(global-set-key (kbd "C-q") 'delete-window)

(defun my/split-window-below-and-move ()
  "Make the new split focused."
  (interactive)
  (split-window-below)
  (other-window 1))

(defun my/split-window-right-and-move ()
  "Make the new split focused."
  (interactive)
  (split-window-right)
  (other-window 1))

(global-set-key (kbd "C-S-x") 'my/split-window-below-and-move)
(global-set-key (kbd "C-S-v") 'my/split-window-right-and-move)

(use-package zoom-window)

;; This simple library shows the current recursion level in the
;; mode-line. For example, if you enable-recursive-minibuffers.
(use-package recursion-indicator
  :config
  (recursion-indicator-mode))

;; Mode line
(use-package diminish
  :demand t)

(use-package doom-modeline
  :demand t
  :after (nerd-icons)
  :init (doom-modeline-mode 1))

;; Line numbers
(setq column-number-mode t) ;; Show the current line number
(setq display-line-numbers-type 'relative)
;; https://github.com/daviwil/dotfiles/blob/6a819647464e733446056caabc2f8ba40469178f/.emacs.d/modules/dw-core.el#L90C1-L93C61
(dolist (mode '(text-mode-hook
                prog-mode-hook
                conf-mode-hook
                md-ts-mode-hook))
  (add-hook mode (lambda () (display-line-numbers-mode 1))))

(use-package so-long
  :ensure nil
  :custom
  (so-long-threshold 6000)
  :config
  ;; Trigger the long-line safeguards sooner and cover
  ;; prose/configuration modes as well as the programming modes
  ;; included by default.
  (dolist (mode '(text-mode conf-mode))
    (add-to-list 'so-long-target-modes mode))

  ;; Disable expensive modes used by this configuration when `so-long'
  ;; activates. Built-in defaults already cover font-lock, line
  ;; numbers, etc.
  (dolist (mode '(indent-bars-mode
                  hl-todo-mode
                  hs-minor-mode
                  outline-minor-mode
                  eglot--managed-mode
                  eldoc-mode
                  eldoc-box-hover-at-point-mode
                  corfu-mode
                  jinx-mode
                  undo-fu-session-mode
                  auto-revert-mode
                  apheleia-mode
                  ligature-mode))
    (add-to-list 'so-long-minor-modes mode))

  ;; Avoid wrapping and visual-line calculations for pathological
  ;; logical lines. Navigation then operates on logical rather than
  ;; screen lines.
  (setf (alist-get 'truncate-lines so-long-variable-overrides nil t) t)
  (setf (alist-get 'line-move-visual so-long-variable-overrides nil t) nil))

(global-so-long-mode 1)

;; Buffers
(defun my/clean-up-buffers ()
  "Clean-up buffers that have built up."
  (interactive)
  (kill-matching-buffers ".*\.ex" nil t)
  (kill-matching-buffers ".*\.exs" nil t)
  (kill-matching-buffers ".*\.yaml" nil t))

(use-package posframe)

;; Pretty parens
(use-package rainbow-delimiters
  :diminish
  :hook
  (prog-mode-hook . rainbow-delimiters-mode))

;; Highlight current line
(global-hl-line-mode t)

(use-package affe)

(use-package hl-todo
  :hook ((prog-mode . hl-todo-mode)
         (text-mode . hl-todo-mode)))

(use-package hydra
  :defer 1)

(use-package casual
  :after (dired re-builder)
  :bind
  ("s-c" . casual-editkit-main-tmenu)
  (:map dired-mode-map
        ("s-c" . casual-dired-tmenu))
  (:map reb-mode-map
        ("s-c" . casual-re-builder-tmenu))
  (:map isearch-mode-map
        ("s-c" . casual-isearch-tmenu))
  (:map Info-mode-map
        ("s-c" . casual-info-tmenu))
  (:map ibuffer-mode-map
        ("s-c" . casual-ibuffer-tmenu))
  ;; (:map calendar-mode-map
  ;;       ("s-c" . casual-calendar))
  (:map calc-mode-map
        ("s-c" . casual-calc-tmenu))
  (:map calc-alg-map
        ("s-c" . casual-calc-tmenu))
  (:map bookmark-bmenu-mode-map
        ("s-c" . casual-bookmarks-tmenu))
  (:map org-agenda-mode-map
        ("s-c" . casual-agenda-tmenu))
  (:map org-mode-map
        ("s-c" . casual-org-tmenu)))

(use-package casual-avy
  :after (avy casual)
  :commands casual-avy-tmenu)

(use-package ibuffer
  :ensure nil
  :custom
  (ibuffer-human-readable-size (>= emacs-major-version 31)))

(use-package marginalia
  ;; Bind `marginalia-cycle' locally in the minibuffer.  To make the binding
  ;; available in the *Completions* buffer, add it to the
  ;; `completion-list-mode-map'.
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle))
  :init
  (marginalia-mode)
  :config
  ;; helpful
  (add-to-list 'marginalia-command-categories '(helpful-callable . function))
  (add-to-list 'marginalia-command-categories '(helpful-variable . variable))
  (add-to-list 'marginalia-command-categories '(helpful-command  . command))
  ;; org
  (add-to-list 'marginalia-command-categories '(org-goto   . org-heading))
  (add-to-list 'marginalia-command-categories '(org-refile . org-heading))
  ;; project.el
  (add-to-list 'marginalia-command-categories '(project-find-file        . project-file))
  (add-to-list 'marginalia-command-categories '(project-switch-to-buffer . buffer))
  ;; consult
  (add-to-list 'marginalia-command-categories '(consult-find                 . file))
  (add-to-list 'marginalia-command-categories '(consult-completion-in-region . imenu))
  ;; prompt → category classification (karthink)
  (pcase-dolist (`(,regexp . ,category)
                 '(("\\burl\\b"          . url)
                   ("\\bHistory\\b"      . history)
                   ("\\bdefinitions?\\b" . xref-location)
                   ("\\bxref\\b"         . xref-location)))
    (setf (alist-get regexp marginalia-prompt-categories nil nil #'equal)
          category))
  ;; show project-relative paths in buffer annotations (shfx)
  (define-advice marginalia--buffer-file (:around (fn &rest args) my/project-relative)
    (let ((path (apply fn args)))
      (if-let* ((project-root (marginalia--project-root))
                (root (abbreviate-file-name project-root))
                ((string-prefix-p root path)))
          (string-remove-prefix root path)
        path))))

;; Movement

(use-package avy
  :defer t
  :bind
  (("C-'" . avy-goto-word-0))
  :commands (avy-goto-word-0))

;; Folding

(use-package hideshow
  :ensure nil   ;; built-in
  :hook (prog-mode . hs-minor-mode))

(use-package kirigami
  :after evil
  :bind
  (:map evil-normal-state-map
        ("zo" . kirigami-open-fold)
        ("zO" . kirigami-open-fold-rec)
        ("zc" . kirigami-close-fold)
        ("za" . kirigami-toggle-fold)
        ("zr" . kirigami-open-folds)
        ("zm" . kirigami-close-folds))
  :config
  ;; agent-shell uses its own fragment fold system
  (add-to-list 'kirigami-fold-list
               `((agent-shell-mode)
                 :toggle    agent-shell-ui-toggle-fragment
                 :open      my/agent-shell-open-fragment
                 :open-rec  my/agent-shell-open-fragment
                 :close     my/agent-shell-close-fragment
                 :open-all  ,(lambda ()
                               (setq agent-shell-ui--fold-toggle-state 'collapsed)
                               (agent-shell-ui-toggle-all-fragments))
                 :close-all ,(lambda ()
                               (setq agent-shell-ui--fold-toggle-state 'expanded)
                               (agent-shell-ui-toggle-all-fragments)))
               t))

;;; Language: All

(setq compilation-max-output-line-length 800)

(use-package flycheck
  :config
  (setq flycheck-indication-mode 'left-fringe)
  (define-fringe-bitmap 'flycheck-fringe-bitmap-double-arrow
    [0 0 0 0 0 24 60 126 126 60 24 0 0 0 0 0 0 0 0 0])
  (flycheck-define-error-level 'error
    :severity 100
    :overlay-category 'flycheck-error-overlay
    :fringe-bitmap 'flycheck-fringe-bitmap-double-arrow
    :fringe-face 'flycheck-fringe-error)
  (flycheck-define-error-level 'warning
    :severity 10
    :overlay-category 'flycheck-warning-overlay
    :fringe-bitmap 'flycheck-fringe-bitmap-double-arrow
    :fringe-face 'flycheck-fringe-warning)
  (flycheck-define-error-level 'info
    :severity -10
    :overlay-category 'flycheck-info-overlay
    :fringe-bitmap 'flycheck-fringe-bitmap-double-arrow
    :fringe-face 'flycheck-fringe-info)
  ;; Custom org-mode long lines checker
  (defun my/org-long-lines-checker (checker callback)
    "Custom flycheck checker function for long lines in org-mode."
    (let ((errors '())
          (line-num 1)
          (threshold 1000))
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line-length (- (line-end-position) (line-beginning-position))))
            (when (> line-length threshold)
              (push (flycheck-error-new-at
                     line-num 1 'warning
                     (format "Line too long (%d characters, max %d)" line-length threshold)
                     :checker checker
                     :filename (buffer-file-name))
                    errors)))
          (forward-line 1)
          (setq line-num (1+ line-num))))
      (funcall callback 'finished (reverse errors))))
  (flycheck-define-generic-checker 'org-long-lines-custom
    "A custom checker for long lines in org-mode files."
    :start #'my/org-long-lines-checker
    :modes '(org-mode))
  (add-to-list 'flycheck-checkers 'org-long-lines-custom)
  (setq-default flycheck-python-checkers '(ruff))
  (setq flycheck-display-errors-function nil) ;; Using flycheck-annotate-mode
  (setq flycheck-eglot-exclusive nil)
  (global-flycheck-eglot-mode 1)
  (setq flycheck-disabled-checkers '(python-flake8 python-mypy python-pylint python-pyright))
  (setq flycheck-checker-error-threshold 500)
  (setq flycheck-fixable-indicator 'left-fringe)

  ;; Auto-show flycheck errors list in small bottom window
  (add-to-list 'display-buffer-alist
               `(,(rx bos "*Flycheck errors*" eos)
                 (display-buffer-reuse-window
                  display-buffer-in-side-window)
                 (side            . bottom)
                 (reusable-frames . visible)
                 (window-height   . 0.075)))

  (defun my/flycheck-list-errors-auto ()
    "Auto-show flycheck errors list if errors exist, otherwise close it."
    (if flycheck-current-errors
        (unless (get-buffer-window "*Flycheck errors*")
          (flycheck-list-errors))
      ;; Close if no errors
      (when-let* ((window (get-buffer-window "*Flycheck errors*")))
        (quit-window nil window))))

  (defun my/flycheck-auto-list-enable ()
    "Enable automatic flycheck errors list display."
    (interactive)
    (add-hook 'flycheck-after-syntax-check-hook #'my/flycheck-list-errors-auto)
    (message "Flycheck auto-list enabled"))

  (defun my/flycheck-auto-list-disable ()
    "Disable automatic flycheck errors list display."
    (interactive)
    (remove-hook 'flycheck-after-syntax-check-hook #'my/flycheck-list-errors-auto)
    ;; Close the window if it's open
    (when-let* ((window (get-buffer-window "*Flycheck errors*")))
      (quit-window nil window))
    (message "Flycheck auto-list disabled"))

  :hook
  ((prog-mode . flycheck-mode)
   (text-mode . flycheck-mode)
   (flycheck-mode . flycheck-annotate-mode)))


(setq user-emacs-cache-directory (expand-file-name ".cache" user-emacs-directory))

(use-package dape
  :after transient
  :custom
  (dape-inlay-hints t)
  (dape-cwd-function 'my/project-root)
  (dape-buffer-window-arrangement 'right)
  (dape-breakpoint-margin-string "●")
  (dape-default-breakpoints-file (expand-file-name "dap-breakpoints" user-emacs-cache-directory))
  (window-sides-vertical t)
  :commands (dape)
  :config
  ;; To not display info and/or buffers on startup
  (remove-hook 'dape-on-start-hooks 'dape-info)
  (remove-hook 'dape-on-start-hooks 'dape-repl)
  ;; To display info and/or repl buffers on stopped
  (add-hook 'dape-on-stopped-hooks 'dape-info)
  (add-hook 'dape-on-stopped-hooks 'dape-repl)
  (transient-define-prefix dape-transient-menu ()
    "Transient for dape."
    [["Stepping"
      ("n"  "Next" dape-next :transient t)
      ("s"  "Step in" dape-step-in :transient t)
      ("o"  "Step out" dape-step-out :transient t)
      ("c"  "Continue" dape-continue :transient t)
      ("r"  "Restart" dape-restart :transient t)]
     ["Breakpoints"
      ("bb" "Toggle" dape-breakpoint-toggle :transient nil)
      ("be" "Expression" dape-breakpoint-expression :transient t)
      ("bd" "Remove at pt" dape-breakpoint-remove-at-point :transient t)
      ("bD" "Remove all" dape-breakpoint-remove-all :transient t)
      ("bl" "Log" dape-breakpoint-log :transient t)]
     ["Info"
      ("ii" "Info" dape-info :transient nil)
      ("im" "Memory" dape-memory :transient t)
      ("is" "Select Stack" dape-select-stack :transient t)
      ("R"  "Repl" dape-repl :transient nil)]
     ["Quit"
      ("qq" "Quit" dape-quit :transient nil)
      ("qk" "Kill" dape-kill :transient nil)]])
  (add-to-list 'dape-configs
               `(py modes (python-mode python-ts-mode)
                    ensure (lambda (config) (dape-ensure-command config)
                             (let ((python (dape-config-get config 'command)))
                               (unless
                                   (zerop
                                    (call-process-shell-command
                                     (format "%s -c \"import debugpy.adapter\"" python)))
                                 (user-error "%s module debugpy is not installed"
                                             python))))
                    command python-shell-interpreter
                    command-args ("-m" "debugpy.adapter" "--host" "0.0.0.0" "--port" :autoport)
                    port :autoport
                    :request "launch"
                    :type "python"
                    :mode "debug"
                    :cwd dape-cwd
                    :program dape-buffer-default
                    :args []
                    :justMyCode nil
                    :console "integratedTerminal"
                    :showReturnValue t
                    :stopOnEntry nil))
  (add-to-list 'dape-configs
               `(pytest modes (python-mode python-ts-mode)
                        ensure (lambda (config) (dape-ensure-command config)
                                 (let ((python (dape-config-get config 'command)))
                                   (unless
                                       (zerop
                                        (call-process-shell-command
                                         (format "%s -c \"import debugpy.adapter\"" python)))
                                     (user-error "%s module debugpy is not installed"
                                                 python))))
                        command python-shell-interpreter
                        command-args ("-m" "debugpy.adapter" "--host" "0.0.0.0" "--port" :autoport)
                        port :autoport
                        :request "launch"
                        :type "python"
                        :mode "test"
                        :cwd dape-cwd
                        :module "pytest"
                        :args [dape-buffer-default]
                        :justMyCode nil
                        :console "integratedTerminal"
                        :showReturnValue t
                        :stopOnEntry nil))
  :hook
  (dape-start . (lambda () (save-some-buffers t t)))
  (dape-compile . kill-buffer)
  ;; Pulse source line (performance hit)
  (dape-display-source . pulse-momentary-highlight-one-line)
  ;; Persist breakpoints across sessions
  ;;
  ;; Ignore errors as the breakpoints file may not exist.
  (kill-emacs . (lambda () (ignore-errors (dape-breakpoint-save))))
  (after-init . (lambda () (ignore-errors (dape-breakpoint-load))))
  :bind
  (("s-d" . dape-transient-menu)))

;;; Language: Documents

(use-package pandoc-mode
  :after hydra
  :hook
  (markdown-mode . pandoc-mode)
  (org-mode . pandoc-mode)
  (rst-mode . pandoc-mode)
  (latex-mode . pandoc-mode)
  (pandoc-mode . pandoc-load-default-settings))

;;; Language: Lisps

(use-package parinfer-rust-mode
  :diminish
  :hook (emacs-lisp-mode . parinfer-rust-mode))

;;; Language: Elixir

;; Manually do for now
(add-to-list 'auto-mode-alist '("\\.ex\\'" . elixir-ts-mode))
(add-to-list 'auto-mode-alist '("\\.exs\\'" . elixir-ts-mode))
(add-to-list 'auto-mode-alist '("\\.heex\\'" . heex-ts-mode))

(use-package elixir-ts-mode
  :ensure nil   ;; built-in
  :demand t
  :config
  (add-to-list 'treesit-language-source-alist '(elixir "https://github.com/elixir-lang/tree-sitter-elixir"))
  (add-to-list 'treesit-language-source-alist '(heex "https://github.com/phoenixframework/tree-sitter-heex")))

(use-package heex-ts-mode
  :ensure nil   ;; built-in
  :demand t)

;; Elixir: lib/foo.ex <-> test/foo_test.exs
(add-to-list 'find-sibling-rules
             '("\\`\\(.*\\)/lib/\\(.*\\)\\.ex\\'"
               "\\1/test/\\2_test.exs"))
(add-to-list 'find-sibling-rules
             '("\\`\\(.*\\)/test/\\(.*\\)_test\\.exs\\'"
               "\\1/lib/\\2.ex"))

(use-package mix
  :hook
  (elixir-mode . mix-minor-mode)
  (elixir-ts-mode . mix-minor-mode))

(use-package flycheck-credo
  :after (flycheck)
  :config
  (flycheck-credo-setup)
  :hook
  (elixir-mode . flycheck-mode))

(use-package ob-elixir
  :defer t
  :commands org-babel-execute:elixir)

;;; Language: Erlang

(use-package erlang-ts
  :disabled
  :mode ("\\.erl\\'" . erlang-ts-mode)
  :defer t)

;;; Language: Python

;; Python: foo.py <-> test_foo.py
(add-to-list 'find-sibling-rules
             '("\\`\\(.*\\)/\\([^/]*\\)\\.py\\'"
               "\\1/test_\\2.py"))
(add-to-list 'find-sibling-rules
             '("\\`\\(.*\\)/test_\\([^/]*\\)\\.py\\'"
               "\\1/\\2.py"))

(defun my/python-refactor-optional-to-union (start end)
  "Refactor Optional[X] to X | None in the region from START to END.
Only works in python-base-mode and derived modes."
  (interactive "r")
  (unless (derived-mode-p 'python-base-mode)
    (user-error "This command only works in Python mode"))
  (save-excursion
    (save-restriction
      (narrow-to-region start end)
      (goto-char (point-min))
      (let ((case-fold-search nil)
            (count 0))
        ;; Match Optional[...] with balanced brackets, allowing whitespace
        (while (re-search-forward "\\bOptional\\[" nil t)
          (let* ((opt-start (match-beginning 0))
                 (bracket-start (1- (point))))
            (goto-char bracket-start)
            (condition-case nil
                (progn
                  (forward-sexp)
                  (let* ((bracket-end (point))
                         (inner-type (string-trim
                                      (buffer-substring-no-properties
                                       (1+ bracket-start)
                                       (1- bracket-end)))))
                    (delete-region opt-start bracket-end)
                    (insert inner-type " | None")
                    (setq count (1+ count))))
              (error
               (message "Warning: Unbalanced brackets at position %d" opt-start)
               (goto-char (1+ bracket-start))))))
        (message "Refactored %d Optional type%s"
                 count
                 (if (= count 1) "" "s"))))))

(setq-default python-indent-offset 4)

(use-package poetry
  :defer t
  :commands poetry)

(use-package python-pytest
  :after pet
  :bind
  (:map python-base-mode-map
        ("s-t" . python-pytest-dispatch)))

(use-package pet
  :custom
  (pet-debug 1)
  :config
  (pet-def-config-accessor pre-commit-config
                           :file-name ".pre-commit-config.yaml"
                           :parser pet-parse-config-file)

  ;; Handle local pre-commit hooks which don't have virtualenvs managed by pre-commit
  (advice-add 'pet-executable-find :around
              (lambda (original-fn executable &optional search-globally)
                "Skip pre-commit lookup for local hooks, but search poetry/pipenv/virtualenv normally.

LOCAL hooks are defined in .pre-commit-config.yaml with 'repo: local' and
run directly on the system. They don't have virtualenvs in the pre-commit
database, but may be available via poetry, pipenv, or a project virtualenv."
                (if-let* ((repo-config
                           (and (not (string-prefix-p "python" executable))
                                (seq-find
                                 (lambda (repo)
                                   (seq-find
                                    (lambda (hook)
                                      (equal (let-alist hook .id) executable))
                                    (let-alist repo .hooks)))
                                 (let-alist (pet-pre-commit-config) .repos))))
                          (is-local (equal (let-alist repo-config .repo) "local")))
                    ;; For local hooks, skip the pre-commit path logic and let it search through
                    ;; poetry/pipenv/virtualenv/pyenv/system paths by temporarily disabling pre-commit checks
                    (let ((pet-pre-commit-orig (symbol-function 'pet-use-pre-commit-p)))
                      (unwind-protect
                          (progn
                            (advice-add 'pet-use-pre-commit-p :override #'ignore)
                            (funcall original-fn executable search-globally))
                        (advice-remove 'pet-use-pre-commit-p #'ignore)))
                  ;; For non-local hooks, use the original logic
                  (funcall original-fn executable search-globally))))

  (defun my/pet-python-setup ()
    (pet-mode 1)

    (pet-eglot-setup)
    (pet-flycheck-setup)

    (setq-local flycheck-disabled-checkers
                '(python-flake8 python-mypy python-pylint python-pyright))

    ;; Replace default eglot-check -> python-flake8 with eglot-check -> python-ruff
    (setf (flycheck-checker-get 'eglot-check 'next-checkers) nil)
    (flycheck-add-next-checker 'eglot-check 'python-ruff))
  :hook
  (python-base-mode . my/pet-python-setup))

;;; Language: Fish

(use-package fish-mode)

;;; Language: Clojure(Script)

(use-package clojure-mode)

(use-package clojure-ts-mode
  :hook
  (clojure-ts-mode . cider-mode)
  (clojure-ts-mode . rainbow-delimiters-mode))

(use-package flycheck-clojure
  :after (clojure-mode clojure-ts-mode flycheck)
  :commands flycheck-clojure-setup
  :hook
  (flycheck-mode . flycheck-clojure-setup))

;;; Language: Flix

;; Define flix mode
(define-derived-mode flix-mode prog-mode "Flix"
  "Major mode for editing Flix source code."
  :group 'flix
  (setq-local comment-start "//")
  (setq-local comment-end "")
  (setq-local compile-command "flix build")
  (setq-local run-command "flix run"))

;; Associate .flix files with flix-mode
(add-to-list 'auto-mode-alist '("\\.flix\\'" . flix-mode))

;;; Language: Rust

(use-package rust-mode
  :init
  (setq rust-mode-treesitter-derive t))

(use-package ob-rust
  :defer t
  :commands org-babel-execute:rust)

(use-package flycheck-rust
  :after (rust-mode flycheck)
  :hook
  (flycheck-mode . flycheck-rust-setup))

(use-package cargo-mode
  :hook
  (rust-mode . cargo-minor-mode)
  :config
  (setq compilation-scroll-output t)
  (defun my/cargo-transient-with-test ()
    "Call cargo-transient and immediately select test."
    (interactive)
    (cargo-transient)
    (call-interactively (key-binding "t")))
  (defun my/cargo-transient-with-run ()
    "Call cargo-transient and immediately select run."
    (interactive)
    (cargo-transient)
    (call-interactively (key-binding "r"))))
;; Disabled as I have my own for these
;; :bind
;; (:map rust-ts-mode-map
;;       ("s-t" . my/cargo-transient-with-test)
;;       ("s-r" . my/cargo-transient-with-run)))

(use-package cargo-transient
  :custom
  (cargo-transient-buffer-name-function #'project-prefixed-buffer-name))

;;; Language: Swift

(use-package swift-mode)

(use-package swift-ts-mode
  :config
  (add-to-list 'treesit-language-source-alist
               '(swift "https://github.com/alex-pinkus/tree-sitter-swift"
                       "with-generated-files")))

(use-package flycheck-swift
  :after (swift-mode flycheck)
  :hook
  (flycheck-mode . flycheck-swift-setup))

;;; Language: JavaScript

(add-to-list 'auto-mode-alist '("\\.cjs\\'" . js-ts-mode))
(add-to-list 'auto-mode-alist '("\\.mjs\\'" . js-ts-mode))

;;; Language: TypeScript

(with-eval-after-load 'treesit
  (add-to-list 'treesit-language-source-alist
               '(typescript "https://github.com/tree-sitter/tree-sitter-typescript"
                            "master" "typescript/src"))
  (add-to-list 'treesit-language-source-alist
               '(tsx "https://github.com/tree-sitter/tree-sitter-typescript"
                     "master" "tsx/src")))

;;; Language: JSON

(with-eval-after-load 'treesit
  (add-to-list 'treesit-language-source-alist
               '(json "https://github.com/tree-sitter/tree-sitter-json")))

(use-package json-mode)

(define-derived-mode jsonl-ts-mode json-ts-mode "JSONL"
  "Major mode for JSON Lines: one JSON value per line."
  ;; Formatting would spread each record over many lines.
  (setq-local apheleia-inhibit t)
  (setq-local truncate-lines t))

(add-to-list 'auto-mode-alist '("\\.jsonl\\'" . jsonl-ts-mode))

;; Flycheck matches checkers on the exact mode, so the derived mode gets no
;; JSON checker by default. jq accepts a stream of values, unlike Python's.
(with-eval-after-load 'flycheck
  (flycheck-add-mode 'json-jq 'jsonl-ts-mode))

;; https://eshelyaron.com/posts/2023-05-17-orientation-in-json-documents-with-emacs-and-tree-sitter.html
(defun esy/json-path-to-position (pos)
  "Return the JSON path from the document's root to the element at POS.

The path is represented as a list of strings and integers,
corresponding to the object keys and array indices that lead from
the root to the element at POS."
  (named-let loop ((node (treesit-node-at pos)) (acc nil))
    (if-let* ((parent (treesit-parent-until
                       node
                       (lambda (n)
                         (member (treesit-node-type n)
                                 '("pair" "array"))))))
        (loop parent
              (cons
               (pcase (treesit-node-type parent)
                 ("pair"
                  (treesit-node-text
                   (treesit-node-child (treesit-node-child parent 0) 1) t))
                 ("array"
                  (named-let check ((i 1))
                    (if (< pos (treesit-node-end (treesit-node-child parent i)))
                        (/ (1- i) 2)
                      (check (+ i 2))))))
               acc))
      acc)))

(defun esy/json-path-at-point (point &optional kill)
  "Display the JSON path at POINT.  When KILL is non-nil, kill it too.

Interactively, POINT is point and KILL is the prefix argument."
  (interactive "d\nP" json-ts-mode)
  (let ((path (mapconcat (lambda (o) (format "%s" o))
                         (esy/json-path-to-position point)
                         ".")))
    (if kill
        (progn (kill-new path) (message "Copied: %s" path))
      (message path))
    path))

;;; Language: Docker

(use-package docker
  :after transient)

(use-package dockerfile-mode)

;;; Language: YAML

(use-package yaml-mode)

;;; Language: CSV

(use-package csv-mode)

;;; Language: Just

(use-package just-ts-mode
  :defer t
  :mode ("\\.just\\'" . just-ts-mode)
  :after transient
  :config
  (add-to-list 'treesit-language-source-alist '(just "https://github.com/IndianBoy42/tree-sitter-just")))

(defun just-transient--find-justfile ()
  "Find the Justfile in the project root or VC root."
  (let* ((project-root (or (and (fboundp 'projectile-project-root)
                                (projectile-project-root))
                           (locate-dominating-file default-directory ".git")))
         (justfile (and project-root (expand-file-name "justfile" project-root))))
    (when (and justfile (file-exists-p justfile))
      justfile)))

(defun just-transient--parse-recipes (justfile)
  "Parse the Justfile and return a list of (recipe . docstring)."
  (with-temp-buffer
    (insert-file-contents justfile)
    (let ((recipes '()))
      (goto-char (point-min))
      (while (re-search-forward "^\\([a-zA-Z0-9_-]+\\):" nil t)
        (let ((recipe (match-string 1))
              (docstring (save-excursion
                           (if (re-search-backward "^# ?\\(.*\\)$" (line-beginning-position 0) t)
                               (match-string 1)
                             ""))))
          (push (cons recipe docstring) recipes)))
      (nreverse recipes))))

(defun just-transient--run-recipe-compilation (recipe)
  "Run just RECIPE in the project root with proper environment handling."
  (let* ((default-directory (file-name-directory (just-transient--find-justfile)))
         (buffer-name (format "*just:%s*" recipe))
         (shell (or (getenv "SHELL") "/bin/sh"))
         (cmd (format "%s -c 'cd %s && just %s'"
                      shell
                      (shell-quote-argument default-directory)
                      recipe)))
    ;; Set custom compilation buffer name
    (let ((compilation-buffer-name-function
           (lambda (_mode) buffer-name)))
      ;; Start compilation with shell execution
      (compile cmd))))

(defun just-transient--run-recipe-interactive-shell (recipe)
  "Run just RECIPE in the project root using a proper shell."
  (let ((default-directory (file-name-directory (just-transient--find-justfile)))
        (cmd (format "just %s" recipe))
        (buffer-name (format "*just:%s*" recipe)))

    (cond
     ;; If vterm is available, use it
     ((fboundp 'vterm)
      (let ((vterm-buffer (generate-new-buffer buffer-name)))
        (with-current-buffer vterm-buffer
          (vterm-mode)
          (vterm-send-string (format "cd %s && %s\n"
                                     (shell-quote-argument default-directory)
                                     cmd)))
        (display-buffer vterm-buffer)))

     ;; If shell-pop is available
     ((fboundp 'shell-pop)
      (let ((shell-pop-shell-type '("shell" "*shell*" (lambda () (shell))))
            (shell-pop-term-shell (getenv "SHELL")))
        (shell-pop--shell-buffer-name buffer-name)
        (shell-pop 1)
        (comint-send-string nil (concat cmd "\n"))))

     ;; Otherwise use a normal shell buffer
     (t
      (let ((shell-buffer (get-buffer-create buffer-name)))
        (with-current-buffer shell-buffer
          (shell)
          (goto-char (point-max))
          (comint-send-string nil (concat "cd " (shell-quote-argument default-directory) "\n"))
          (comint-send-string nil (concat cmd "\n")))
        (display-buffer shell-buffer))))))


(defun just-transient--make-transient ()
  "Create and invoke the transient menu for Just recipes."
  (interactive)
  (let* ((justfile (just-transient--find-justfile))
         (recipes (and justfile (just-transient--parse-recipes justfile)))
         (used-prefixes (make-hash-table :test 'equal))
         (menu-items '()))

    (if (not justfile)
        (message "No Justfile found in project root or VC root.")

      ;; Build menu items by looping over all recipes
      (dolist (recipe recipes)
        (let* ((recipe-name (car recipe))
               (doc (cdr recipe))
               ;; Use first character as prefix, fallback to next available if taken
               (prefix (substring recipe-name 0 1))
               (counter 0)
               (description (if (string-empty-p doc)
                                recipe-name
                              (format "%s: %s" recipe-name doc))))

          ;; Find an available prefix if the first character is taken
          (while (and (gethash prefix used-prefixes) (< counter 26))
            (setq counter (1+ counter))
            (if (< counter (length recipe-name))
                (setq prefix (substring recipe-name counter (1+ counter)))
              (setq prefix (char-to-string (+ ?a counter)))))

          ;; Mark prefix as used
          (puthash prefix t used-prefixes)

          ;; Add the menu item
          (push `(,prefix ,description
                          (lambda () (interactive) (just-transient--run-recipe-compilation ,recipe-name)))
                menu-items)))

      ;; Define and invoke the transient menu
      (eval
       `(transient-define-prefix just-transient-menu ()
          "Run a Justfile recipe."
          ["Recipes"
           ,@(nreverse menu-items)]))

      (just-transient-menu))))

;;; Language: Markdown

(use-package md-ts-mode
  :ensure t
  :config
  (add-to-list 'treesit-language-source-alist '(markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown/src"))
  (add-to-list 'treesit-language-source-alist '(markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown-inline/src"))
  (md-ts-mode-enable-global))

(use-package grip-mode
  :ensure t
  :custom
  (grip-command 'mdopen)
  (grip-preview-in-webkit t)
  ;; mdopen's startup path has no sleep before webkit navigates,
  ;; unlike the Python grip path. WebKit hits the server before it's
  ;; ready, and shows blank. A small sleep on first enable avoids
  ;; that.
  (grip-sleep-time 2)
  :bind (:map markdown-mode-command-map
              ("g" . grip-mode)))

;;; Language: ePub

(use-package nov
  :mode ("\\.epub\\'" . nov-mode))

;;; Language: Vespa

(define-derived-mode vespa-schema-mode prog-mode "Vespa Schema"
  "Major mode for editing Vespa schema definition files."
  :group 'vespa
  (setq-local comment-start "#")
  (setq-local comment-end ""))

(add-to-list 'auto-mode-alist '("\\.sd\\'" . vespa-schema-mode))

;;; Language: HTTP

(use-package verb
  :defer t
  :commands org-babel-execute:verb
  :config
  ;; verb adds itself to org-babel-load-languages on load, which
  ;; causes a recursive load cycle in ob-async subprocesses (org ->
  ;; ob-verb -> org).
  ;;
  ;; The autoload on `org-babel-execute:verb` is
  ;; enough.
  ;;
  ;; Remove it from the eager-load list, so subprocesses don't try to
  ;; require it during startup.
  (setq org-babel-load-languages
        (assoc-delete-all 'verb org-babel-load-languages)))

;;; Language: Typst

;; typst-ts-compile.el has ;;;###autoload on define-compilation-mode,
;; which puts it in the autoloads file where compile.el isn't loaded yet.
;; elpaca-use-package defers :init until after autoloads are loaded, so
;; we must require compile at top-level before elpaca processes queues.
(require 'compile)

(use-package typst-ts-mode
  :ensure t
  (:host codeberg :repo "meow_king/typst-ts-mode")
  :custom
  (typst-ts-watch-options '("--open"))
  (typst-ts-mode-grammar-location (expand-file-name "tree-sitter/libtree-sitter-typst.so" user-emacs-directory))
  (typst-ts-mode-enable-raw-blocks-highlight t)
  :config
  (keymap-set typst-ts-mode-map "C-c C-c" #'typst-ts-tmenu))

(use-package websocket
  :defer t)

(use-package typst-preview
  :ensure t
  (:host github :repo "havarddj/typst-preview.el" :rev :newest)
  :after websocket
  :defer t
  :custom
  (typst-preview-executable "tinymist preview")
  (typst-preview-browser "default"))

;;; Language: Emacs Lisp

(setq-default lisp-indent-offset 2)

(use-package flycheck-package
  :after (flycheck)
  :hook
  (emacs-lisp-mode . flycheck-package-setup))

(use-package eros
  :commands (eros-mode eros-eval-defun)
  :hook (emacs-lisp-mode-hook . eros-mode)
  :bind (:map emacs-lisp-mode-map
              ("C-c C-c" . eros-eval-defun)
              ("C-c C-k" . eval-buffer)))

(use-package inspector
  :defer t
  :custom
  (inspector-switch-to-buffer nil))

(use-package tree-inspector
  :after inspector
  :defer t)

(use-package eros-inspector
  :after (inspector eros)
  :defer t)

;; Provide helpful Elisp API examples
(use-package elisp-demos
  :after helpful
  :defer t
  :config
  (advice-add 'helpful-update :after #'elisp-demos-advice-helpful-update))

;; A few things from isamert:
;;
;; https://isamert.net/2023/08/14/elisp-editing-development-tips.html

(defun im/eval-dwim (lastf regionf defunf)
  "Generate an interactive function that you can bind to a key for evaluating.
The returned function will call LASTF, REGIONF or DEFUNF
depending on the context when called.  If you have an active
region, REGIONF will be called, if you are in middle of an
expression DEFUNF will be called.  If your cursor is near a
closing parenthesis, LASTF will be called."
  (lambda ()
    (interactive)
    (cond
     ((use-region-p)
      (call-interactively regionf))
     ((or (-contains? '(?\) ?\") (char-before))
          (-contains? '(?\ ?\)) (char-after)))
      (call-interactively lastf))
     (t
      (call-interactively defunf)))))

(after-packages (eros)
  (bind-key "C-'" (im/eval-dwim #'eros-eval-last-sexp #'eval-region #'eros-eval-defun)))

(defmacro im/tap (form)
  "Evaluate FORM and return its result.
Additionally, print a message to the *Messages* buffer showing
the form and its result.

This macro is useful for debugging and inspecting the
intermediate results of Elisp code without changing your code
structure. Just wrap the form with `im/tap' that you want to see
it's output without introducing an intermediate let-form."
  `(let ((result ,form))
     (message "[im/tap :: %s] → %s" ,(prin1-to-string form) result)
     result))

(defun im/debug (thing)
  "Like `im/tap' but uses `pp-display-expression' to display the
result instead of `message'."
  (pp-display-expression thing "*im/debug*")
  thing)

;;; Language: Go

;; Go: foo.go <-> foo_test.go
(add-to-list 'find-sibling-rules
             '("\\`\\(.*\\)/\\([^/]*\\)\\.go\\'"
               "\\1/\\2_test.go"))
(add-to-list 'find-sibling-rules
             '("\\`\\(.*\\)/\\([^/]*\\)_test\\.go\\'"
               "\\1/\\2.go"))

;;; Language: PDF

(use-package pdf-tools
  :defer t)

;;; Language: TOML

(use-package tomlparse
  :init
  (add-to-list 'treesit-language-source-alist
               '(toml "https://github.com/tree-sitter-grammars/tree-sitter-toml")))

;;; Language: XML

;; https://www.emacswiki.org/emacs/NxmlMode#h5o-12
(with-eval-after-load 'nxml-mode
  (defun my/nxml-where ()
    "Display the hierarchy of XML elements the point is on as a path."
    (interactive)
    (let ((path nil))
      (save-excursion
        (save-restriction
          (widen)
          (while (and (< (point-min) (point) ;; Doesn't error if point is at beginning of buffer
                         (condition-case nil
                             (progn
                               (nxml-backward-up-element) ; always returns nil
                               t)
                           (error nil))))
            (setq path (cons (xmltok-start-tag-local-name) path))))
        (let ((result (format "/%s" (mapconcat 'identity path "/"))))
          (when (called-interactively-p t)
            (message "%s" result))
          result))))

  (defun my/nxml-where-copy ()
    "Copy the hierarchy of XML elements the point is on to the clipboard."
    (interactive)
    (let ((path (my/nxml-where)))
      (kill-new path))))

;;; Language: Terraform

(use-package terraform-mode
  :hook
  (terraform-mode . outline-minor-mode))

;;; Language: pkl

(define-derived-mode pkl-mode prog-mode "pkl"
  "Major mode for editing pkl files."
  :group 'pkl

  ;; Comment syntax (//, /* */, ///)
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "\\(///?\\|/\\*\\)\\s-*")
  (setq-local comment-style 'indent)

  ;; Syntax table for comment font-locking
  (modify-syntax-entry ?/ ". 124b" (syntax-table))
  (modify-syntax-entry ?* ". 23" (syntax-table))
  (modify-syntax-entry ?\n "> b" (syntax-table)))

(add-to-list 'auto-mode-alist '("\\.pkl\\'" . pkl-mode))

;;; Language: HTML

(add-to-list 'treesit-language-source-alist '(html "https://github.com/tree-sitter/tree-sitter-html"))

;;; Cron

(defun my/crontab-open ()
  "Open a read-only *crontab* buffer showing the output of `crontab -l'."
  (interactive)
  (let ((has-mode (require 'crontab-mode nil t))
        (buf (get-buffer-create "*crontab*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (shell-command-to-string "crontab -l"))
        (if has-mode (crontab-mode) (fundamental-mode))
        (goto-char (point-min)))
      (setq buffer-read-only t))
    (display-buffer buf)))

;;; macOS Calendar

(defconst my/calendar-jxa-script "\
ObjC.import('EventKit');
function run() {
  const store = $.EKEventStore.alloc.init;
  const EKEvent = $.EKEntityTypeEvent;
  const status = $.EKEventStore.authorizationStatusForEntityType(EKEvent);
  if (status !== 3) { // not full/authorized -> request once
    let answered = false, ok = false;
    const cb = function(granted, err) { ok = granted; answered = true; };
    if (store.respondsToSelector('requestFullAccessToEventsCompletion:')) {
      store.requestFullAccessToEventsCompletion(cb);
    } else {
      store.requestAccessToEntityTypeCompletion(EKEvent, cb);
    }
    const deadline = $.NSDate.dateWithTimeIntervalSinceNow(15);
    while (!answered && $.NSDate.date.compare(deadline) < 0) {
      $.NSRunLoop.currentRunLoop.runModeBeforeDate(
        $.NSDefaultRunLoopMode, $.NSDate.dateWithTimeIntervalSinceNow(0.02));
    }
    if (!ok) return 'NO_ACCESS';
  }

  const now = $.NSDate.date;
  const cal = $.NSCalendar.currentCalendar;
  const start = now.dateByAddingTimeInterval(-86400);
  const end = cal.dateByAddingUnitValueToDateOptions($.NSCalendarUnitDay, 7, now, 0);
  const pred = store.predicateForEventsWithStartDateEndDateCalendars(start, end, $());
  const found = store.eventsMatchingPredicate(pred);

  const list = [];
  for (let i = 0; i < found.count; i++) {
    const e = found.objectAtIndex(i);
    if (!e.isAllDay) list.push(e);
  }
  const t = function(d) { return d.timeIntervalSince1970; };
  list.sort(function(a, b) { return t(a.startDate) - t(b.startDate); });

  const nowT = t(now);
  const isNow = function(e) { return t(e.startDate) <= nowT && t(e.endDate) > nowT; };
  const current = list.find(isNow);
  const next = list.find(function(e) { return t(e.startDate) > nowT; });
  const finished = list.filter(function(e) { return t(e.endDate) <= nowT; });
  const last = finished.length > 0 ? finished[finished.length - 1] : null;
  const fmt = function(e) { return e ? (ObjC.unwrap(e.title) || '(untitled)') : 'NONE'; };
  return 'CURRENT:' + fmt(current) + '\\nNEXT:' + fmt(next) + '\\nLAST:' + fmt(last);
}"
  "JXA program (run via osascript) printing current and next calendar events on separate tagged lines.")

(defun my/calendar--fetch ()
  "Run the JXA script and return (:current C :next N :last L), or `no-access'.
C, N, and L are strings or nil."
  (let* ((out (with-temp-buffer
                (call-process-region my/calendar-jxa-script nil
                                     "osascript" nil t nil "-l" "JavaScript")
                (string-trim (buffer-string))))
         (lines (s-lines out)))
    (if (member "NO_ACCESS" lines)
        'no-access
      (cl-flet ((extract (tag) (let* ((prefix (concat tag ":"))
                                      (line (seq-find (lambda (l) (string-prefix-p prefix l)) lines))
                                      (v (and line (substring line (length prefix)))))
                                 (unless (equal v "NONE") v))))
        (list :current (extract "CURRENT")
              :next (extract "NEXT")
              :last (extract "LAST"))))))

(defun my/calendar--get (key fallback-message)
  "Return the event title for KEY from the calendar fetch, or nil.
Show FALLBACK-MESSAGE interactively when there's no event."
  (let ((result (my/calendar--fetch)))
    (if (eq result 'no-access)
        (progn
          (when (called-interactively-p 'interactive)
            (message "Calendar access denied — grant Emacs access in System Settings › Privacy & Security › Calendars"))
          nil)
      (let ((title (plist-get result key)))
        (when (called-interactively-p 'interactive)
          (message "%s" (or title fallback-message)))
        title))))

(defun my/calendar-current-event ()
  "Return the title of the currently active macOS Calendar event, or nil."
  (interactive)
  (my/calendar--get :current "No current event"))

(defun my/calendar-next-event ()
  "Return the title of the next upcoming macOS Calendar event, or nil."
  (interactive)
  (my/calendar--get :next "No upcoming events in the next 7 days"))

(defun my/calendar-last-event ()
  "Return the title of the most recently finished macOS Calendar event, or nil."
  (interactive)
  (my/calendar--get :last "No recently finished event"))

(defun my/calendar-insert-current-event ()
  "Insert the current macOS Calendar event title at point."
  (interactive)
  (if-let* ((title (my/calendar-current-event)))
      (insert title)
    (message "No current calendar event to insert")))

(defun my/calendar-insert-next-event ()
  "Insert the next macOS Calendar event title at point."
  (interactive)
  (if-let* ((title (my/calendar-next-event)))
      (insert title)
    (message "No upcoming calendar event to insert")))

(defun my/calendar-insert-last-event ()
  "Insert the most recently finished macOS Calendar event title at point."
  (interactive)
  (if-let* ((title (my/calendar-last-event)))
      (insert title)
    (message "No recently finished calendar event to insert")))

(defconst my/calendar-jxa-today-script "\
ObjC.import('EventKit');
function run() {
  const store = $.EKEventStore.alloc.init;
  const EKEvent = $.EKEntityTypeEvent;
  const status = $.EKEventStore.authorizationStatusForEntityType(EKEvent);
  if (status !== 3) {
    let answered = false, ok = false;
    const cb = function(granted, err) { ok = granted; answered = true; };
    if (store.respondsToSelector('requestFullAccessToEventsCompletion:')) {
      store.requestFullAccessToEventsCompletion(cb);
    } else {
      store.requestAccessToEntityTypeCompletion(EKEvent, cb);
    }
    const deadline = $.NSDate.dateWithTimeIntervalSinceNow(15);
    while (!answered && $.NSDate.date.compare(deadline) < 0) {
      $.NSRunLoop.currentRunLoop.runModeBeforeDate(
        $.NSDefaultRunLoopMode, $.NSDate.dateWithTimeIntervalSinceNow(0.02));
    }
    if (!ok) return 'NO_ACCESS';
  }

  const now = $.NSDate.date;
  const tz = $.NSTimeZone.localTimeZone;
  const tzOffset = tz.secondsFromGMTForDate(now);
  const nowT = now.timeIntervalSince1970;
  const dayStart = Math.floor((nowT + tzOffset) / 86400) * 86400 - tzOffset;
  const startOfDay = $.NSDate.dateWithTimeIntervalSince1970(dayStart);
  const endOfDay = $.NSDate.dateWithTimeIntervalSince1970(dayStart + 86400);

  const pred = store.predicateForEventsWithStartDateEndDateCalendars(startOfDay, endOfDay, $());
  const found = store.eventsMatchingPredicate(pred);

  const list = [];
  for (let i = 0; i < found.count; i++) {
    const e = found.objectAtIndex(i);
    if (!e.isAllDay) list.push(e);
  }
  list.sort(function(a, b) {
    return a.startDate.timeIntervalSince1970 - b.startDate.timeIntervalSince1970;
  });

  if (list.length === 0) return 'NONE';

  const fmt = $.NSDateFormatter.alloc.init;
  fmt.dateFormat = $('HH:mm');
  return list.map(function(e) {
    const start = ObjC.unwrap(fmt.stringFromDate(e.startDate));
    const end   = ObjC.unwrap(fmt.stringFromDate(e.endDate));
    const title = ObjC.unwrap(e.title) || '(untitled)';
    return start + '-' + end + '\\t' + title;
  }).join('\\n');
}"
  "JXA program returning today's non-all-day events as HH:MM-HH:MM TAB title lines.")

(defun my/calendar--fetch-today ()
  "Return today's events as ((DISPLAY . TITLE) ...), nil if none, or `no-access'."
  (let* ((out (with-temp-buffer
                (call-process-region my/calendar-jxa-today-script nil
                                     "osascript" nil t nil "-l" "JavaScript")
                (string-trim (buffer-string)))))
    (cond
     ((equal out "NO_ACCESS") 'no-access)
     ((equal out "NONE") nil)
     (t (mapcar (lambda (line)
                  (pcase (split-string line "\t" t)
                    (`(,time ,title) (cons (format "%-12s %s" time title) title))))
                (s-lines out))))))

(defun my/calendar-pick-event ()
  "Pick a calendar event from today via `completing-read'.
Returns the event title string, or nil if none available."
  (interactive)
  (let ((events (my/calendar--fetch-today)))
    (cond
     ((eq events 'no-access)
      (message "Calendar access denied — grant Emacs access in System Settings › Privacy & Security › Calendars")
      nil)
     ((null events)
      (message "No events today")
      nil)
     (t
      (let* ((picked (completing-read "Event: " (mapcar #'car events) nil t))
             (entry  (assoc picked events)))
        (when (called-interactively-p 'interactive)
          (message "%s" (cdr entry)))
        (cdr entry))))))

(defun my/calendar-insert-picked-event ()
  "Pick a calendar event from today and insert its title at point."
  (interactive)
  (if-let* ((title (my/calendar-pick-event)))
      (insert title)
    (message "No event inserted")))

(defconst my/calendar-jxa-today-events-script "\
ObjC.import('EventKit');
function run() {
  const store = $.EKEventStore.alloc.init;
  const EKEvent = $.EKEntityTypeEvent;
  const status = $.EKEventStore.authorizationStatusForEntityType(EKEvent);
  if (status !== 3) {
    let answered = false, ok = false;
    const cb = function(granted, err) { ok = granted; answered = true; };
    if (store.respondsToSelector('requestFullAccessToEventsCompletion:')) {
      store.requestFullAccessToEventsCompletion(cb);
    } else {
      store.requestAccessToEntityTypeCompletion(EKEvent, cb);
    }
    const deadline = $.NSDate.dateWithTimeIntervalSinceNow(15);
    while (!answered && $.NSDate.date.compare(deadline) < 0) {
      $.NSRunLoop.currentRunLoop.runModeBeforeDate(
        $.NSDefaultRunLoopMode, $.NSDate.dateWithTimeIntervalSinceNow(0.02));
    }
    if (!ok) return 'NO_ACCESS';
  }

  const now = $.NSDate.date;
  const tzOffset = $.NSTimeZone.localTimeZone.secondsFromGMTForDate(now);
  const dayStart = Math.floor((now.timeIntervalSince1970 + tzOffset) / 86400) * 86400 - tzOffset;
  const pred = store.predicateForEventsWithStartDateEndDateCalendars(
    $.NSDate.dateWithTimeIntervalSince1970(dayStart),
    $.NSDate.dateWithTimeIntervalSince1970(dayStart + 86400), $());
  const found = store.eventsMatchingPredicate(pred);

  const unwrap = function(s) { return s.isNil() ? null : ObjC.unwrap(s); };
  // Everyone but me with a mailto: address. Google groups come through as
  // people too, so they're kept.
  const attendees = function(e) {
    const ps = e.attendees;
    const out = [];
    if (ps.isNil()) return out;
    for (let i = 0; i < ps.count; i++) {
      const p = ps.objectAtIndex(i);
      const url = p.URL.isNil() ? null : unwrap(p.URL.absoluteString);
      if (!p.isCurrentUser && url && url.startsWith('mailto:')) {
        const email = decodeURIComponent(url.slice('mailto:'.length));
        out.push({ name: unwrap(p.name) || email, email: email });
      }
    }
    return out;
  };

  const list = [];
  for (let i = 0; i < found.count; i++) {
    const e = found.objectAtIndex(i);
    if (!e.isAllDay) list.push({
      title: unwrap(e.title) || '(untitled)',
      start: e.startDate.timeIntervalSince1970,
      end: e.endDate.timeIntervalSince1970,
      notes: unwrap(e.notes),
      attendees: attendees(e)
    });
  }
  list.sort(function(a, b) { return a.start - b.start; });
  return JSON.stringify(list);
}"
  "JXA program returning today's non-all-day events as JSON, with notes and attendees.")

(defun my/calendar-today-events ()
  "Return today's events as a list of alists, or `no-access'.
Each has `title', `start' and `end' (epoch seconds), `notes', and
`attendees', a list of alists with `name' and `email'."
  (let ((out (with-temp-buffer
               (call-process-region my/calendar-jxa-today-events-script nil
                                    "osascript" nil t nil "-l" "JavaScript")
               (string-trim (buffer-string)))))
    (if (equal out "NO_ACCESS")
        'no-access
      (json-parse-string out :object-type 'alist :array-type 'list :null-object nil))))

(defun my/calendar-read-today-event ()
  "Pick one of today's calendar events and return its alist."
  (pcase (my/calendar-today-events)
    ('no-access (user-error "Calendar access denied — grant Emacs access in System Settings › Privacy & Security › Calendars"))
    ('nil (user-error "No events today"))
    (events
     (let ((choices (mapcar (lambda (event)
                              (let-alist event
                                (cons (format "%s-%s  %s"
                                              (format-time-string "%H:%M" .start)
                                              (format-time-string "%H:%M" .end)
                                              .title)
                                      event)))
                            events)))
       (cdr (assoc (completing-read "Event: " choices nil t) choices))))))

;;; Dotfiles

(use-package chezmoi
  :config
  ;; (REGEXP nil NON-NIL): strip .tmpl suffix and retry auto-mode-alist,
  ;; so e.g. config.fish.tmpl -> fish-mode
  (add-to-list 'auto-mode-alist '("\\.tmpl\\'" nil t))
  :hook
  ;; Turn off ligatures because they show up poorly.
  (chezmoi-mode-hook . (lambda () (when (require 'ligature)
                                    (ligature-mode (if chezmoi-mode 0 1))))))

;; Machine-local config outside Chezmoi's control, e.g. work-specific
;; Org-roam capture types. See `home/dot_config/fish/local.fish' for the
;; equivalent Fish convention.
(let ((local-file (locate-user-emacs-file "local.el")))
  (when (file-exists-p local-file)
    (load local-file)))

(provide 'init)

;;; init.el ends here
