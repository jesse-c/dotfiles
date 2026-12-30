;;; easysession-agent-shell-tests.el --- Tests for inline session support -*- lexical-binding: t; -*-

;; Run with `make test' from the repository root.
(require 'ert)
(require 'cl-lib)
(require 'easysession-agent-shell-fixture)

(defun my/easysession-agent-shell-tests--state (&optional name)
  (copy-tree
   `((buffer-name . ,(or name " *agent-restore-test*"))
     (major-mode . agent-shell-mode)
     (default-directory . ,temporary-file-directory)
     (data . ((config-id . codex) (session-id . "saved-test-session"))))))

(defmacro my/easysession-agent-shell-tests--buffer (&rest body)
  "Run BODY in a disposable shell buffer with package boundaries stubbed.
Load the real integration from init.el, without starting an agent process."
  (declare (indent 0))
  `(let ((buffer (generate-new-buffer " *agent-restore-test*"))
         (original-require (symbol-function 'require)))
     (unwind-protect
         (cl-letf (((symbol-function 'require)
                    (lambda (feature &rest args)
                      (if (eq feature 'agent-shell) t
                        (apply original-require feature args))))
                   ((symbol-function 'agent-shell-session-id)
                    (lambda () (alist-get :id (alist-get :session agent-shell--state))))
                   ((symbol-function 'agent-shell-get-config)
                    (lambda (&optional b)
                      (with-current-buffer (or b (current-buffer))
                        (alist-get :agent-config agent-shell--state))))
                   ((symbol-function 'shell-maker-set-buffer-name)
                    (lambda (b name) (with-current-buffer b (rename-buffer name))))
                   ((symbol-function 'agent-shell--start)
                    (lambda (&rest _) (ert-fail "Unexpected agent process start"))))
           (with-current-buffer buffer ,@body))
       (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest my/easysession-agent-shell/serializable-metadata ()
  (my/easysession-agent-shell-tests--buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell--state
                '((:session . ((:id . "saved-test-session")))
                  (:agent-config . ((:identifier . codex)))))
    (let ((data (my/easysession-agent-shell--save)))
      (should (equal data (read (prin1-to-string data))))
      (should (equal data '((config-id . codex)
                            (session-id . "saved-test-session")))))))

(ert-deftest my/easysession-agent-shell/failed-state-persists ()
  (my/easysession-agent-shell-tests--buffer
    (let ((state (my/easysession-agent-shell-tests--state (buffer-name)))
          (windows (current-window-configuration)))
      (my/easysession-agent-shell--failed state "Backend rejected the ID" buffer)
      (should (derived-mode-p 'my/easysession-agent-shell-unavailable-mode))
      (should buffer-read-only)
      (should (equal (my/easysession-agent-shell--save) (alist-get 'data state)))
      (should (compare-window-configurations windows (current-window-configuration)))
      (should (equal (my/easysession-agent-shell--save)
                     (read (prin1-to-string (alist-get 'data state))))))))

(ert-deftest my/easysession-agent-shell/background-start-and-name ()
  (my/easysession-agent-shell-tests--buffer
    (let ((state (my/easysession-agent-shell-tests--state (concat (buffer-name) " renamed")))
          args directory)
      (cl-letf (((symbol-function 'my/easysession-agent-shell--existing) (lambda (_) nil))
                ((symbol-function 'agent-shell--resolve-config-designator) (lambda (_) '((:identifier . codex))))
                ((symbol-function 'agent-shell--start)
                 (lambda (&rest received)
                   (setq args received directory default-directory)
                   (setq major-mode 'agent-shell-mode)
                   buffer))
                ((symbol-function 'agent-shell-initialized-p) (lambda (&rest _) t)))
        (should (eq (my/easysession-agent-shell--restore state) buffer))
        (should (equal directory temporary-file-directory))
        (should (equal (plist-get args :session-id) "saved-test-session"))
        (should (eq (plist-get args :session-strategy) 'new))
        (should (plist-get args :new-session))
        (should (plist-get args :no-focus))
        (should (equal (buffer-name) (alist-get 'buffer-name state)))))))

(ert-deftest my/easysession-agent-shell/renamed-shell-reused ()
  (my/easysession-agent-shell-tests--buffer
    (let ((state (my/easysession-agent-shell-tests--state (concat (buffer-name) " renamed"))))
      (setq major-mode 'agent-shell-mode
            default-directory temporary-file-directory)
      (setq-local agent-shell--state
                  '((:session . ((:id . "saved-test-session")))
                    (:agent-config . ((:identifier . codex)))))
      (should (eq (my/easysession-agent-shell--existing state) buffer))
      (cl-letf (((symbol-function 'agent-shell--resolve-config-designator) (lambda (_) '((:identifier . codex))))
                ((symbol-function 'agent-shell-initialized-p) (lambda (&rest _) t))
                ((symbol-function 'agent-shell--start) (lambda (&rest _) (ert-fail "Duplicate shell"))))
        (should (eq (my/easysession-agent-shell--restore state) buffer))
        (should (equal (buffer-name) (alist-get 'buffer-name state)))))))

(ert-deftest my/easysession-agent-shell/different-project-not-reused ()
  (my/easysession-agent-shell-tests--buffer
    (setq major-mode 'agent-shell-mode default-directory "/some/other/project/")
    (setq-local agent-shell--state
                '((:session . ((:id . "saved-test-session")))
                  (:agent-config . ((:identifier . codex)))))
    (should-not (my/easysession-agent-shell--existing (my/easysession-agent-shell-tests--state)))))

(ert-deftest my/easysession-agent-shell/resume-failure-never-picks ()
  (my/easysession-agent-shell-tests--buffer
    (setq-local my/easysession-agent-shell--saved-state
                (my/easysession-agent-shell-tests--state (buffer-name)))
    (dolist (method '("session/load" "session/resume"))
      (let* ((args (list :buffer buffer :request (list (cons :method method))
                         :on-failure (lambda (&rest _) (ert-fail "Interactive fallback"))))
             (filtered (my/easysession-agent-shell--quiet-resume-failure args)))
        (funcall (plist-get filtered :on-failure) '((code . -32000) (message . "Session missing")) nil)
        (should (derived-mode-p 'my/easysession-agent-shell-unavailable-mode))
        (should (equal (alist-get 'session-id (my/easysession-agent-shell--save)) "saved-test-session"))
        (should (equal (alist-get 'message my/easysession-agent-shell--last-error) "Session missing"))))))

(ert-deftest my/easysession-agent-shell/interactive-shell-unaffected ()
  (my/easysession-agent-shell-tests--buffer
    (let* ((callback (lambda (&rest _) t))
           (args (list :buffer buffer :request '((:method . "session/load")) :on-failure callback)))
      (should (eq (plist-get (my/easysession-agent-shell--quiet-resume-failure args) :on-failure) callback)))))

(ert-deftest my/easysession-agent-shell/non-resume-request-unaffected ()
  (my/easysession-agent-shell-tests--buffer
    (setq-local my/easysession-agent-shell--saved-state (my/easysession-agent-shell-tests--state))
    (let* ((callback (lambda (&rest _) t))
           (args (list :buffer buffer :request '((:method . "session/new")) :on-failure callback)))
      (should (eq (plist-get (my/easysession-agent-shell--quiet-resume-failure args) :on-failure) callback)))))

(ert-deftest my/easysession-agent-shell/killed-buffer-not-resurrected ()
  (my/easysession-agent-shell-tests--buffer
    (setq-local my/easysession-agent-shell--saved-state
                (my/easysession-agent-shell-tests--state (buffer-name)))
    (let* ((name (buffer-name))
           (args (my/easysession-agent-shell--quiet-resume-failure
                  (list :buffer buffer :request '((:method . "session/resume"))))))
      (kill-buffer buffer)
      (funcall (plist-get args :on-failure) '((message . "Late failure")) nil)
      (should-not (get-buffer name)))))

(ert-deftest my/easysession-agent-shell/unsupported-resume-never-starts-new ()
  (my/easysession-agent-shell-tests--buffer
    (setq-local my/easysession-agent-shell--saved-state
                (my/easysession-agent-shell-tests--state (buffer-name))
                agent-shell--state '((:supports-session-load) (:supports-session-resume)))
    (my/easysession-agent-shell--initiate-session
     (lambda (&rest _) (ert-fail "Must not start a new conversation")) :shell-buffer buffer)
    (should (derived-mode-p 'my/easysession-agent-shell-unavailable-mode))))

(ert-deftest my/easysession-agent-shell/supported-resume-delegates ()
  (my/easysession-agent-shell-tests--buffer
    (setq-local my/easysession-agent-shell--saved-state (my/easysession-agent-shell-tests--state)
                agent-shell--state '((:supports-session-load . t)))
    (should (eq (my/easysession-agent-shell--initiate-session (lambda (&rest _) 'delegated)
                                                            :shell-buffer buffer)
                'delegated))))

(ert-deftest my/easysession-agent-shell/missing-config-placeholder ()
  (my/easysession-agent-shell-tests--buffer
    (cl-letf (((symbol-function 'agent-shell--resolve-config-designator) (lambda (_) nil))
              ((symbol-function 'agent-shell--start) (lambda (&rest _) (ert-fail "Missing config launched"))))
      (my/easysession-agent-shell--restore (my/easysession-agent-shell-tests--state (buffer-name)))
      (should (derived-mode-p 'my/easysession-agent-shell-unavailable-mode)))))

(ert-deftest my/easysession-agent-shell/missing-directory-placeholder ()
  (my/easysession-agent-shell-tests--buffer
    (let ((state (my/easysession-agent-shell-tests--state (buffer-name))))
      (setf (alist-get 'default-directory state) "/nonexistent/easysession-validation/")
      (my/easysession-agent-shell--restore state)
      (should (derived-mode-p 'my/easysession-agent-shell-unavailable-mode))
      (should (equal default-directory (alist-get 'default-directory state))))))

(ert-deftest my/easysession-agent-shell/missing-id-never-starts-new ()
  (my/easysession-agent-shell-tests--buffer
    (let ((state (my/easysession-agent-shell-tests--state (buffer-name))))
      (setf (alist-get 'session-id (alist-get 'data state)) nil)
      (cl-letf (((symbol-function 'agent-shell--start) (lambda (&rest _) (ert-fail "Missing ID launched"))))
        (my/easysession-agent-shell--restore state)
        (should (derived-mode-p 'my/easysession-agent-shell-unavailable-mode))))))

(ert-deftest my/easysession-agent-shell/async-success-clears-pending-state ()
  (my/easysession-agent-shell-tests--buffer
    (let (callback)
      (cl-letf (((symbol-function 'my/easysession-agent-shell--existing) (lambda (_) nil))
                ((symbol-function 'agent-shell--resolve-config-designator) (lambda (_) '((:identifier . codex))))
                ((symbol-function 'agent-shell--start) (lambda (&rest _) (setq major-mode 'agent-shell-mode) buffer))
                ((symbol-function 'agent-shell-initialized-p) (lambda (&rest _) nil))
                ((symbol-function 'agent-shell-subscribe-to) (lambda (&rest args) (setq callback (plist-get args :on-event)))))
        (my/easysession-agent-shell--restore (my/easysession-agent-shell-tests--state (buffer-name)))
        (should my/easysession-agent-shell--saved-state)
        (funcall callback '((:event . init-finished)))
        (should-not my/easysession-agent-shell--saved-state)))))

(ert-deftest my/easysession-agent-shell/retry-preserves-state ()
  (my/easysession-agent-shell-tests--buffer
    (let* ((state (my/easysession-agent-shell-tests--state (buffer-name)))
           (replacement (generate-new-buffer " *agent-retry-test*"))
           received)
      (unwind-protect
          (progn
            (my/easysession-agent-shell--failed state "Retryable failure" buffer)
            (should (eq (key-binding (kbd "C-c C-r")) #'my/easysession-agent-shell-retry))
            (cl-letf (((symbol-function 'my/easysession-agent-shell--restore)
                       (lambda (saved) (setq received saved) replacement)))
              (my/easysession-agent-shell-retry)
              (should (equal received state))
              (should-not (buffer-live-p buffer))))
        (kill-buffer replacement)))))

(ert-deftest my/easysession-agent-shell/pending-state-set-before-session-init ()
  (my/easysession-agent-shell-tests--buffer
    (setq-local agent-shell--state '((:supports-session-resume . t)))
    (let ((my/easysession-agent-shell--starting-state
           (my/easysession-agent-shell-tests--state)))
      (my/easysession-agent-shell--initiate-session
       (lambda (&rest _) (should my/easysession-agent-shell--saved-state))
       :shell-buffer buffer))))

(ert-deftest my/easysession-agent-shell/ordinary-session-init-unaffected ()
  (my/easysession-agent-shell-tests--buffer
    (setq-local agent-shell--state '((:supports-session-load) (:supports-session-resume)))
    (should (eq (my/easysession-agent-shell--initiate-session
                 (lambda (&rest _) 'normal-interactive-start) :shell-buffer buffer)
                'normal-interactive-start))))

(provide 'easysession-agent-shell-tests)
;;; easysession-agent-shell-tests.el ends here
