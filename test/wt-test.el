;;; wt-test.el --- Tests of wt -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'wt)

(defvar wt-test--dir nil)

(defun wt-test--git (dir &rest args)
  (let ((default-directory (file-name-as-directory dir)))
    (unless (zerop (apply #'call-process "git" nil nil nil "-c" "user.name=t" "-c" "user.email=t@t" args))
      (error "Failed git %s" args))))

(defun wt-test--path (name) (expand-file-name name wt-test--dir))

(defmacro wt-test--with-repos (&rest body)
  "Run BODY with the repositories big, which has worktrees a and b, and small in `wt-test--dir'."
  (declare (indent 0))
  `(let* ((wt-test--dir (file-truename (make-temp-file "wt-test-" t)))
          (wt--repo-cache (make-hash-table :test #'equal))
          (wt--tmux-agents nil)
          (wt-open-function #'dired)
          (process-environment (cons (concat "XDG_CACHE_HOME=" wt-test--dir) process-environment))
          (buffers (buffer-list)))
     (unwind-protect
         (progn
           ;; Else the repository that the tests run in shows too
           (dolist (buffer buffers) (with-current-buffer buffer (setq default-directory temporary-file-directory)))
           (dolist (name '("big" "small"))
             (make-directory (wt-test--path name))
             (wt-test--git (wt-test--path name) "init" "-q" "-b" "main")
             (wt-test--git (wt-test--path name) "commit" "-q" "--allow-empty" "-m" "i"))
           (dolist (name '("a" "b"))
             (wt-test--git (wt-test--path "big") "worktree" "add" "-q" (concat "../big-ws/" name) "-b" name))
           (cl-letf (((symbol-function 'wt--poll-tmux) #'ignore)) ,@body))
       (when-let* ((window (wt--sidebar-window))) (delete-window window))
       (tab-bar-close-other-tabs)
       (dolist (buffer (buffer-list)) (unless (memq buffer buffers) (kill-buffer buffer)))
       (delete-directory wt-test--dir t))))

(defun wt-test--rows ()
  (with-current-buffer wt--sidebar-name
    (mapcar #'string-trim-right (split-string (string-trim-right (buffer-string)) "\n"))))

(ert-deftest wt-test-worktrees ()
  "The same worktrees from anywhere in the repository, without those whose folder is gone."
  (wt-test--with-repos
    (let ((trees (wt--worktrees (wt--repo (wt-test--path "big-ws/a")))))
      (should (equal (mapcar #'wt--label trees) '("big" "a" "b")))
      (should (equal (mapcar #'wt-tree-branch trees) '("main" "a" "b")))
      (should (equal (mapcar #'wt--tab-name trees) '("big" "big:a" "big:b"))))
    (delete-directory (wt-test--path "big-ws/b") t)
    (should (length= (wt--worktrees (wt--repo (wt-test--path "big"))) 2))
    (should-not (wt--repo wt-test--dir))))

(ert-deftest wt-test-sidebar ()
  "The current project has all its worktrees, and the others those with buffers or agents."
  (wt-test--with-repos
    (dired (wt-test--path "big"))
    (dired-noselect (wt-test--path "small"))
    (wt-sidebar)
    (should (equal (wt-test--rows) '(" big" "  a" "  b" "" " small")))
    (setq wt--tmux-agents (list (cons (wt-test--path "big-ws/b") "wait")))
    (dired (wt-test--path "small"))
    (wt--sidebar-draw)
    (should (equal (mapcar (lambda (row) (replace-regexp-in-string " +!" " !" row)) (wt-test--rows))
                   '(" big" "  b !" "" " small")))
    (wt-sidebar)
    (should-not (wt--sidebar-window))))

(ert-deftest wt-test-switch ()
  "Each worktree has one tab, and the sidebar comes along."
  (wt-test--with-repos
    (dired (wt-test--path "big"))
    (wt-sidebar)
    (cl-flet ((tabs () (mapcar (lambda (tab) (alist-get 'name (cdr tab))) (tab-bar-tabs))))
      (wt-switch (wt-test--path "big-ws/a"))
      (should (equal (tabs) '("big" "big:a")))
      (should (equal (wt--current-root) (wt-test--path "big-ws/a")))
      (should (wt--sidebar-window))
      (wt-switch (wt-test--path "big"))
      (wt-switch (wt-test--path "big-ws/a"))
      (should (equal (tabs) '("big" "big:a"))))))

(ert-deftest wt-test-own-agent ()
  "The mark of a finished agent stays until its terminal is seen."
  (wt-test--with-repos
    (let ((file (wt-test--path "state")) (terminal (dired-noselect (wt-test--path "big-ws/a"))))
      (with-current-buffer terminal (setq wt-agent-file file))
      (write-region "done\n" nil file nil 'silent)
      (dired (wt-test--path "big"))
      (should (equal (gethash (wt-test--path "big-ws/a") (wt--agents)) '("done")))
      (switch-to-buffer terminal)
      (should-not (gethash (wt-test--path "big-ws/a") (wt--agents)))
      (should-not (file-exists-p file)))))

(ert-deftest wt-test-candidates ()
  "The current worktree comes first, then the one that waits."
  (wt-test--with-repos
    (dired (wt-test--path "big"))
    (setq wt--tmux-agents (list (cons (wt-test--path "big-ws/b") "wait")))
    (should (equal (mapcar (lambda (row) (get-text-property 0 'consult--candidate row)) (wt--candidates))
                   (mapcar #'wt-test--path '("big" "big-ws/b" "big-ws/a"))))))

;;; wt-test.el ends here
