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

(provide 'diff-review-fork-test)
;;; diff-review-fork-test.el ends here
