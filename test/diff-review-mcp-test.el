;;; diff-review-mcp-test.el --- Tests for diff-review-mcp  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for `diff-review-mcp' opening reviews via the MCP tool handler.

;;; Code:

(require 'ert)
(require 'diff-review-mcp)
(require 'diff-review-test)

(defun diff-review-mcp-test--call (args)
  "Invoke `open_review' tool on `diff-review-mcp-service' with ARGS plist."
  (let* ((svc (mcpkit-get-service 'diff-review))
         (tool (map-elt (mcpkit-service-tools svc) "open_review"))
         (called nil)
         (err nil)
         (res nil))
    (should tool)
    (funcall (mcpkit-tool-handler tool) args
             (lambda (e r) (setq called t err e res r)))
    (should called)
    (when err (error "%s" err))
    res))

(ert-deftest diff-review-mcp-test-service-registered ()
  "The diff-review MCP service exposes `open_review'."
  (let ((svc (mcpkit-get-service 'diff-review)))
    (should svc)
    (should (map-elt (mcpkit-service-tools svc) "open_review"))))

(ert-deftest diff-review-mcp-test-open-file ()
  "Opening an explicit review file creates and returns review metadata."
  (diff-review-test--with-repo
    (let* ((file (expand-file-name "review.json" repo))
           (res (diff-review-mcp-test--call
                 (list :file file :root repo :base "HEAD~1"))))
      (should (eq t (plist-get res :opened)))
      (should (equal (expand-file-name file) (plist-get res :file)))
      (should (equal "HEAD~1" (plist-get res :base)))
      (should (get-buffer (plist-get res :buffer))))))

(ert-deftest diff-review-mcp-test-open-branch ()
  "Opening a branch review uses the branch file under common git dir."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "feat" "-b" "feature")))
      (diff-review-test--commit-in wt "a.txt" "a\nB\nc\nd\nF\n" "feat commit")
      (let ((res (diff-review-mcp-test--call
                  (list :root repo :branch "feature" :base "main"))))
        (should (eq t (plist-get res :opened)))
        (should (equal "main" (plist-get res :base)))
        (should (equal "feature" (plist-get res :head)))
        (should (string-suffix-p "review/feature.json" (plist-get res :file)))))))

(ert-deftest diff-review-mcp-test-open-dir-auto-branch ()
  "Passing a worktree path on a feature branch opens its review."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "feat" "-b" "feature")))
      (diff-review-test--commit-in wt "a.txt" "a\nB\nc\nd\nF\n" "feat commit")
      (let ((res (diff-review-mcp-test--call (list :path wt))))
        (should (eq t (plist-get res :opened)))
        (should (equal "feature" (plist-get res :head)))))))

(ert-deftest diff-review-mcp-test-open-range ()
  "Passing head and base opens a commit range review."
  (diff-review-test--with-repo
    (let ((res (diff-review-mcp-test--call
                (list :root repo :base "HEAD~1" :head "HEAD"))))
      (should (eq t (plist-get res :opened)))
      (should (equal "HEAD~1" (plist-get res :base)))
      (should (equal "HEAD" (plist-get res :head))))))

(ert-deftest diff-review-mcp-test-non-repo-errors ()
  "A non-repository path reports an error."
  (let ((dir (make-temp-file "diff-review-mcp-notrepo" t)))
    (unwind-protect
        (should-error (diff-review-mcp-test--call (list :path dir)))
      (delete-directory dir t))))

(provide 'diff-review-mcp-test)
;;; diff-review-mcp-test.el ends here
