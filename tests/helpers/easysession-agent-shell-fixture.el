;;; easysession-agent-shell-fixture.el --- Load session integration for tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;; Evaluate the real integration with no agent-shell loaded.  Registration
;; must not depend on its deferred load or start any processes.
(defvar my-easysession-agent-shell-tests--managed-modes nil)
(let ((features (remq 'agent-shell features)))
  (cl-letf (((symbol-function 'easysession-add-managed-major-mode)
             (lambda (mode &rest props)
               (push (cons mode props) my-easysession-agent-shell-tests--managed-modes))))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../../home/dot_config/emacs/init.el"
                         (file-name-directory load-file-name)))
      (search-forward ";; BEGIN my/easysession-agent-shell integration")
      (forward-line 1)
      (let ((end (save-excursion
                   (search-forward ";; END my/easysession-agent-shell integration")
                   (line-beginning-position))))
        (while (< (point) end)
          (forward-comment (point-max))
          (when (< (point) end)
            (eval (read (current-buffer)) t)))))))

(defvar agent-shell--state nil)

(provide 'easysession-agent-shell-fixture)
