;;; diff-review-fork-test.el --- Fork tests for diff-review  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the fork's additions, kept apart from diff-review-test.el so
;; upstream merges do not conflict.  They use that file's helpers, so load it first.

;;; Code:

(ert-deftest diff-review-test-file-only-thread-in-overview ()
  "A file-only comment draws its full thread in Comments and replies/resolves there."
  (diff-review-test--with-repo
    (delete-other-windows)
    (let ((review (diff-review-test--open repo)))
      (let ((rw (diff-review--add-comment nil nil nil "Review note.\nReview second."))
            (fo (diff-review--add-comment "a.txt" nil nil "File note.\nFile second.")))
        (puthash "replies" (vector (diff-review--message "claude" "File reply.")) fo)
        (puthash "comments" diff-review--comments diff-review--data)
        (diff-review--write)
        (diff-review--render-all)
        (should (string-match-p "2 comments, 2 open" (buffer-string)))
        (should (string-match-p "File note\\." (buffer-string)))
        (should (string-match-p "File second\\.\n.*claude.*\n.*File reply\\." (buffer-string)))
        (goto-char (point-min))
        (search-forward "  a.txt  ")
        (beginning-of-line)
        (should (looking-at "  a\\.txt  "))
        (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_p _s) "Overview reply."))
                  ((symbol-function 'y-or-n-p) (lambda (_p) t)))
          (diff-review-reply)
          (should (string-match-p "Overview reply\\." (buffer-string)))
          ;; Point stays on the thread, so resolve works right after reply.
          (diff-review-toggle-resolved)
          (should (string-match-p "2 comments, 1 open" (buffer-string)))
          (should (eq t (gethash "resolved" (diff-review--comment (gethash "id" fo)))))
          ;; Review-wide thread also supports reply, resolve and delete from the overview.
          (goto-char (point-min))
          (search-forward "  review  ")
          (forward-line 1)             ; on the body line inside the section
          (diff-review-reply)
          (diff-review-toggle-resolved)
          (let ((live-rw (diff-review--comment (gethash "id" rw))))
            (should (= 1 (length (gethash "replies" live-rw))))
            (should (eq t (gethash "resolved" live-rw))))
          (diff-review-delete-comment)
          (should-not (diff-review--comment (gethash "id" rw)))
          (should (= 1 (length diff-review--comments))))))))

(ert-deftest diff-review-test-file-only-thread-in-file ()
  "A file-only comment draws above line 1, opens at line 1, and replies/resolves."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (diff-review--in-review
      (diff-review--add-comment "a.txt" nil nil "Whole file.\nSecond line."))
    (let ((o (diff-review-test--thread-overlay)))
      (should o)
      (should (equal (diff-review-test--threads) '(("Whole file.\nSecond line." 1 1 nil))))
      ;; Point starts on line 1, so the thread opens and names the file, not line 1.
      (let ((drawn (overlay-get o 'before-string)))
        (should (string-match-p "a\\.txt" drawn))
        (should-not (string-match-p "line 1" drawn))
        (should (string-match-p "Second line\\." drawn)))
      (should-not (overlay-get o 'after-string))
      (should-not (overlay-get o 'face))
      ;; Moving off line 1 closes the thread; moving back opens it.
      (forward-line 2) (diff-review--track-threads)
      (should-not (string-match-p "Second line\\." (overlay-get o 'before-string)))
      (goto-char (point-min)) (diff-review--track-threads)
      (should (string-match-p "Second line\\." (overlay-get o 'before-string)))
      ;; Reply and resolve work from the file buffer.
      (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_p _s) "In-file reply.")))
        (diff-review-reply)
        (diff-review-toggle-resolved)
        (let ((c (aref (gethash "comments" (diff-review-test--review-json repo)) 0)))
          (should (equal (gethash "body" (aref (gethash "replies" c) 0)) "In-file reply."))
          (should (eq (gethash "resolved" c) t)))
        (should (string-match-p "resolved"
                                (overlay-get (diff-review-test--thread-overlay) 'before-string)))))))

(ert-deftest diff-review-test-comment-file ()
  "A file-level comment stores path with no lines or blob and round-trips through JSON."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_p _s) "Whole file note.")))
      (goto-char (point-min))
      (forward-line 2)
      (diff-review-comment-file))
    (let* ((json (diff-review-test--review-json repo))
           (c (aref (gethash "comments" json) 0)))
      (should (equal (gethash "path" c) "a.txt"))
      (should-not (gethash "lines" c))
      (should-not (gethash "blob" c))
      (should (equal (gethash "body" c) "Whole file note.")))
    ;; Re-reading from disk keeps it unchanged and RET from overview jumps to line 1.
    (let ((review diff-review--review))
      (with-current-buffer review
        (revert-buffer t t)
        (let ((c (aref diff-review--comments 0)))
          (should (equal (gethash "path" c) "a.txt"))
          (should-not (gethash "lines" c))
          (should-not (gethash "blob" c)))
        (goto-char (point-min))
        (search-forward "  a.txt  ")
        (beginning-of-line)
        (diff-review-open-at-point))
      (should (diff-review-test--at "a.txt" 1))
      (with-current-buffer (window-buffer)
        (should (overlay-get (diff-review-test--thread-overlay) 'diff-review-open))))))

(ert-deftest diff-review-test-file-mode-next-file-and-menu-bindings ()
  "File mode binds next/previous file and transient menu; menu keys are unique."
  (should (eq (keymap-lookup diff-review-file-command-map "f") #'diff-review-next-file))
  (should (eq (keymap-lookup diff-review-file-command-map "b") #'diff-review-previous-file))
  (should (eq (keymap-lookup diff-review-file-command-map "m") nil))
  (should (eq (keymap-lookup diff-review-file-command-map "?") #'diff-review-menu))
  (should (eq (keymap-lookup diff-review-mode-map "?") #'diff-review-menu))
  (should (commandp #'diff-review-menu))
  (let ((keys nil))
    (cl-labels ((walk (node)
                  (cond
                   ((and (listp node) (plist-get node :key))
                    (let ((key (plist-get node :key)))
                      (should-not (member key keys))
                      (push key keys)))
                   ((consp node) (walk (car node)) (walk (cdr node)))
                   ((vectorp node) (mapc #'walk node)))))
      (walk (get 'diff-review-menu 'transient--layout)))
    (should (> (length keys) 0)))
  (diff-review-test--with-repo
    (diff-review-test--open repo)
    (diff-review-next-file)
    (should (equal (plist-get (diff-review--in-review (diff-review--file)) :path) "src/b.txt"))
    (execute-kbd-macro (kbd (concat diff-review-command-prefix " f")))
    (should (equal (plist-get (diff-review--in-review (diff-review--file)) :path) "a.txt"))
    (execute-kbd-macro (kbd (concat diff-review-command-prefix " b")))
    (should (equal (plist-get (diff-review--in-review (diff-review--file)) :path) "src/b.txt"))))

(ert-deftest diff-review-test-multiple-command-prefixes ()
  "Setting `diff-review-command-prefix' to a list binds every prefix."
  (let ((prefix diff-review-command-prefix))
    (unwind-protect
        (progn
          (customize-set-variable 'diff-review-command-prefix '("C-c -" "C-c ,"))
          (should (eq (keymap-lookup diff-review-file-mode-map "C-c - n")
                      #'diff-review-next-hunk))
          (should (eq (keymap-lookup diff-review-file-mode-map "C-c , n")
                      #'diff-review-next-hunk))
          (should (equal (key-description
                          (where-is-internal #'diff-review-next-hunk
                                             diff-review-file-mode-map t))
                         "C-c - n"))
          (customize-set-variable 'diff-review-command-prefix nil)
          (should (equal diff-review-file-mode-map '(keymap))))
      (customize-set-variable 'diff-review-command-prefix prefix))))

(ert-deftest diff-review-test-viewed-and-next-renders-last-file ()
  "Marking the last unviewed file via `diff-review-viewed-and-next' redraws lists."
  (diff-review-test--with-repo
    (diff-review-test--open repo)
    (let ((rev (current-buffer)))
      (diff-review-next-file)
      (diff-review--follow)
      (with-current-buffer rev
        (diff-review--set-viewed (diff-review--file 1) t)
        (diff-review--render-all))
      (with-current-buffer (window-buffer)
        (diff-review-viewed-and-next))
      (with-current-buffer rev
        (should (diff-review--viewed-p (diff-review--file 0)))
        (should (string-match-p "b\\.txt.*✓" (buffer-string)))
        (should (string-match-p "2/2 viewed" (buffer-string)))
        (with-current-buffer diff-review--sidebar
          (should (string-match-p "b\\.txt.*✓" (buffer-string))))))))

(ert-deftest diff-review-test-viewed-and-next-uses-current-file-buffer ()
  "`diff-review-viewed-and-next' marks the current file buffer even when index differs."
  (diff-review-test--with-repo
    (diff-review-test--open repo)
    (let ((rev (current-buffer)))
      (diff-review-next-file)           ; index 0: src/b.txt
      (diff-review--follow)
      (diff-review-next-file)           ; open a.txt (index 1) so it enters file mode
      (diff-review--follow)
      (with-current-buffer rev
        (setq diff-review--index 0))    ; simulate index diverging from active file buffer
      (with-current-buffer (find-file-noselect (expand-file-name "a.txt" repo))
        (diff-review-viewed-and-next))
      (with-current-buffer rev
        (should (diff-review--viewed-p (diff-review--file 1)))
        (should-not (diff-review--viewed-p (diff-review--file 0)))))))

(ert-deftest diff-review-test-quit-saves-modified-review ()
  "`diff-review-quit' writes a modified review buffer before killing it."
  (diff-review-test--with-repo
    (let ((file (expand-file-name "review.json" repo)))
      (diff-review-test--open repo)
      (let ((rev (current-buffer)))
        (puthash "note" "saved-on-quit" diff-review--data)
        (set-buffer-modified-p t)
        (diff-review-quit)
        (should-not (buffer-live-p rev))
        (with-temp-buffer
          (insert-file-contents file)
          (should (string-match-p "saved-on-quit" (buffer-string))))))))

(ert-deftest diff-review-test-comment-review-and-overview-comment-file ()
  "Top-level review comments and overview file comments are stored cleanly."
  (diff-review-test--with-repo
    (diff-review-test--open repo)
    (cl-letf (((symbol-function 'diff-review--read-body)
               (lambda (prompt) (format "body for %s" prompt)))
              ((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _) (car choices))))
      (diff-review-comment-review)
      (diff-review-comment-file))
    (should (= (length diff-review--comments) 2))
    (should (null (gethash "path" (aref diff-review--comments 0))))
    (should (equal (gethash "path" (aref diff-review--comments 1)) "src/b.txt"))
    (should (null (gethash "lines" (aref diff-review--comments 1))))))

(ert-deftest diff-review-test-goto-file-and-lowercase-approve ()
  "Lowercase bindings exist for approve and goto-file; menu disables unavailable items."
  (should (eq (keymap-lookup diff-review-mode-map "a") #'diff-review-approve))
  (should (eq (keymap-lookup diff-review-file-command-map "i") #'diff-review-approve))
  (should (eq (keymap-lookup diff-review-mode-map "j") #'diff-review-goto-file))
  (should (eq (keymap-lookup diff-review-file-command-map "j") #'diff-review-goto-file))
  (should (eq (keymap-lookup diff-review-mode-map "w") #'diff-review-comment-review))
  (let ((keys nil))
    (cl-labels ((walk (node)
                  (cond
                   ((and (listp node) (plist-get node :key))
                    (let ((key (plist-get node :key)))
                      (should (equal key (downcase key)))
                      (should-not (member key keys))
                      (push key keys)))
                   ((consp node) (walk (car node)) (walk (cdr node)))
                   ((vectorp node) (mapc #'walk node)))))
      (walk (get 'diff-review-menu 'transient--layout)))
    (should (> (length keys) 0)))
  (diff-review-test--with-repo
    (diff-review-test--open repo)
    (should-not (diff-review--has-tip-p))
    (should-not (diff-review--in-file-p))
    (should (diff-review--has-files-p))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt _choices &rest _) "a.txt")))
      (diff-review-goto-file))
    (should (equal (plist-get (diff-review--file) :path) "a.txt"))
    (with-current-buffer (window-buffer)
      (should (diff-review--in-file-p)))))

(ert-deftest diff-review-test-default-branch-prefers-origin-main ()
  "`diff-review-default-branch' prefers upstream / origin/HEAD / origin/main."
  (diff-review-test--with-repo
    (diff-review-test--without-git-config
      (diff-review-test--git "update-ref" "refs/remotes/origin/main" "HEAD")
      (should (equal (diff-review-default-branch) "origin/main"))
      (diff-review-test--git "update-ref" "refs/remotes/origin/master" "HEAD")
      (should (equal (diff-review-default-branch) "origin/main"))
      (diff-review-test--git "update-ref" "refs/remotes/upstream/main" "HEAD")
      (diff-review-test--git "remote" "add" "upstream" "https://example.com/repo.git")
      (diff-review-test--git "branch" "--set-upstream-to=upstream/main" "main")
      ;; Current branch is main, so upstream/main shares the branch name -> falls back to origin/main.
      (should (equal (diff-review-default-branch) "origin/main"))
      ;; On a topic branch tracking upstream/main, upstream/main is selected.
      (diff-review-test--git "checkout" "-q" "-b" "feat/x")
      (diff-review-test--git "branch" "--set-upstream-to=upstream/main" "feat/x")
      (should (equal (diff-review-default-branch) "upstream/main")))))

(provide 'diff-review-fork-test)
;;; diff-review-fork-test.el ends here
