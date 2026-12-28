;;; diff-review-test.el --- Tests for diff-review  -*- lexical-binding: t; -*-

;;; Commentary:

;; Each test builds a git repository in a temp folder, with a commit and a
;; dirty worktree, and drives windows in the batch frame.  Batch Emacs never
;; redisplays, so `diff-review--follow', which the redisplay hook runs,
;; is called where a window change would have triggered it.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'diff-review)
(require 'hl-line)
(require 'tramp)

(defconst diff-review-test--temp (file-truename temporary-file-directory)
  "Where the tests' repositories are.")

(defun diff-review-test--git (&rest args)
  "Run git with ARGS in `default-directory', which has to be a test's."
  (unless (file-in-directory-p default-directory diff-review-test--temp)
    (error "Not a test's repository: %s" default-directory))
  (with-temp-buffer
    (unless (zerop (apply #'call-process "git" nil t nil
                          "-c" "user.name=t" "-c" "user.email=t@t" args))
      (error "git %s failed: %s" (string-join args " ") (string-trim (buffer-string))))))

(defun diff-review-test--write (path text)
  (when-let* ((dir (file-name-directory path)))
    (make-directory dir t))
  (with-temp-file path (insert text)))

(defmacro diff-review-test--with-repo (&rest body)
  "Run BODY with `repo' bound to a fresh repository, cleaned up after.
The repository has two commits and a dirty worktree touching two files."
  (declare (indent 0))
  `(let* ((repo (file-name-as-directory (make-temp-file "diff-review-test" t)))
          (default-directory repo)
          (diff-review-sidebar-width 20))
     (unwind-protect
         (progn
           (diff-review-test--git "init" "-q" "-b" "main")
           (diff-review-test--write "a.txt" "a\nb\nc\n")
           (diff-review-test--write "src/b.txt" "x\n")
           (diff-review-test--git "add" ".")
           (diff-review-test--git "commit" "-q" "-m" "one")
           (diff-review-test--write "a.txt" "a\nB\nc\nd\n")
           (diff-review-test--write "src/b.txt" "y\n")
           (diff-review-test--git "commit" "-q" "-am" "two")
           (diff-review-test--write "a.txt" "a\nB\nc\nd\ne\n")
           (diff-review-test--write "src/b.txt" "z\n")
           ,@body)
       (dolist (buffer (buffer-list))
         (when (or (buffer-local-value 'diff-review--review buffer)
                   (derived-mode-p 'diff-review-mode)
                   (and (buffer-file-name buffer)   ; the repo's files, and its worktrees'
                        (string-prefix-p (directory-file-name (file-truename repo))
                                         (file-truename (buffer-file-name buffer)))))
           (kill-buffer buffer)))
       (delete-other-windows)
       (switch-to-buffer "*scratch*")
       (delete-directory repo t)
       (dolist (dir (file-expand-wildcards (concat (directory-file-name repo) "-*") t))
         (delete-directory dir t)))))

(defun diff-review-test--worktree (repo name &rest args)
  "Add a worktree of REPO beside it, NAME in its folder's name, with ARGS; its path."
  (let ((dir (file-name-as-directory (concat (directory-file-name repo) "-" name)))
        (default-directory repo))
    (apply #'diff-review-test--git "worktree" "add" "-q" dir args)
    dir))

(defun diff-review-test--commit-in (dir path text message)
  "Write TEXT to PATH in worktree DIR and commit it there as MESSAGE."
  (let ((default-directory dir))
    (diff-review-test--write path text)
    (diff-review-test--git "add" path)
    (diff-review-test--git "commit" "-q" "-m" message)))

(defun diff-review-test--same-file-p (a b)
  "Whether paths A and B name one file, through symlinks."
  (equal (directory-file-name (file-truename a)) (directory-file-name (file-truename b))))

;;;; Git paths belong to the host that ran Git

(defmacro diff-review-test--with-remote-paths (&rest body)
  "Run BODY for SSH and RPC `prefix' values, without connecting."
  (declare (indent 0))
  `(let ((tramp-methods
          (cons (cons "rpc" (cdr (assoc "ssh" tramp-methods))) tramp-methods)))
     (dolist (prefix '("/ssh:example.test:" "/rpc:example.test:"))
       ,@body)))

(ert-deftest diff-review-test-remote-toplevel ()
  "A host-local Git root keeps the connection, even from a subdirectory."
  (diff-review-test--with-remote-paths
    (let ((directory (concat prefix "/work/repo/sub/")))
      (cl-letf (((symbol-function 'process-file)
                 (lambda (_program _input _output _display &rest args)
                   (should (equal default-directory directory))
                   (should (equal args '("rev-parse" "--show-toplevel")))
                   (insert "/work/repo\n")
                   0)))
        (should (equal (diff-review--toplevel directory)
                       (concat prefix "/work/repo/")))))))

(ert-deftest diff-review-test-remote-common-dir ()
  "Absolute and relative shared gitdirs are resolved on the remote host."
  (diff-review-test--with-remote-paths
    (dolist (gitdir '("/work/main/.git" "../main/.git"))
      (let ((root (concat prefix "/work/linked/")))
        (cl-letf (((symbol-function 'process-file)
                   (lambda (_program _input _output _display &rest args)
                     (should (equal default-directory root))
                     (should (equal args '("rev-parse" "--git-common-dir")))
                     (insert gitdir "\n")
                     0))
                  ((symbol-function 'file-truename)
                   (lambda (path)
                     (should (equal path (concat prefix "/work/main/.git")))
                     path)))
          (should (equal (diff-review--common-dir root)
                         (concat prefix "/work/main/.git/"))))))))

(ert-deftest diff-review-test-remote-worktrees ()
  "Worktree paths keep their host and the parser keeps branch metadata."
  (diff-review-test--with-remote-paths
    (let ((root (concat prefix "/work/linked/")))
      (cl-letf (((symbol-function 'process-file)
                 (lambda (_program _input _output _display &rest args)
                   (should (equal default-directory root))
                   (should (equal args '("worktree" "list" "--porcelain")))
                   (insert "worktree /work/main\nHEAD abc\nbranch refs/heads/main\n\n"
                           "worktree /work/linked\nHEAD def\ndetached\nlocked testing\n\n")
                   0)))
        (let ((worktrees (diff-review--worktrees root)))
          (should (equal (plist-get (car worktrees) :path)
                         (concat prefix "/work/main/")))
          (should (equal (plist-get (car worktrees) :branch) "main"))
          (should (equal (plist-get (cadr worktrees) :path) root))
          (should (equal (plist-get (cadr worktrees) :head) "def"))
          (should-not (plist-get (cadr worktrees) :branch))
          (should (equal (plist-get (cadr worktrees) :locked) "testing")))))))

(ert-deftest diff-review-test-remote-missing-root ()
  "A failed Git query still reports no repository."
  (diff-review-test--with-remote-paths
    (cl-letf (((symbol-function 'process-file) (lambda (&rest _) 128)))
      (should-not (diff-review--toplevel (concat prefix "/outside/"))))))

;; A real TRAMP connection, to a shell on this machine, as TRAMP's own tests make one.

(defmacro diff-review-test--over-tramp (&rest body)
  "Run BODY with `default-directory', a folder here, reached through TRAMP."
  (declare (indent 0))
  `(let ((tramp-methods
          (cons '("mock" (tramp-login-program "sh") (tramp-login-args (("-i")))
                  (tramp-remote-shell "/bin/sh") (tramp-remote-shell-args ("-c"))
                  (tramp-connection-timeout 10))
                tramp-methods))
         (tramp-persistency-file-name nil)
         (tramp-verbose 1)
         (default-directory (format "/mock:%s:%s" (system-name) (file-truename default-directory))))
     (unwind-protect (progn ,@body)
       (dolist (buffer (buffer-list))
         (when (and (buffer-live-p buffer)
                    (or (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                                                 'diff-review-mode)
                        (and (buffer-file-name buffer) (file-remote-p (buffer-file-name buffer)))))
           (kill-buffer buffer)))
       (tramp-cleanup-all-connections))))

(ert-deftest diff-review-test-remote-branch-review ()
  "Over TRAMP a file opens from the throwaway worktree, takes a thread, and goes."
  (diff-review-test--with-repo
    (diff-review-test--git "checkout" "-q" "-f" "-b" "feature")
    (diff-review-test--commit-in repo "a.txt" "a\nB\nc\nd\nE\n" "feature one")
    (diff-review-test--git "checkout" "-q" "main")
    (diff-review-test--over-tramp
      (diff-review-branch "feature")
      (let ((review (current-buffer)))
        (diff-review--open 0)
        (should (file-remote-p buffer-file-name))
        (should buffer-read-only)
        (should (equal (buffer-string) "a\nB\nc\nd\nE\n"))
        (diff-review--in-review
          (diff-review--add-comment "a.txt" '(5 . 5) (plist-get (diff-review--file 0) :hash) "Why?"))
        (should (diff-review-test--thread-overlay))
        ;; Its lock names a process of this host, so that is where to look for it.
        (with-current-buffer review
          (cl-letf (((symbol-function 'process-attributes)
                     (lambda (pid)
                       (and (not (file-remote-p default-directory)) (= pid (emacs-pid))))))
            (should (diff-review--held-p
                     (car (last (diff-review--worktrees diff-review--root)))))))
        (diff-review-quit)))
    (should (= (length (diff-review--worktrees repo)) 1))))

(defun diff-review-test--open (repo &optional name base head)
  "Visit review NAME in REPO in the selected window, and settle the sidebar."
  (diff-review-find-file (expand-file-name (or name "review.json") repo) repo
                         (or base "main") head)
  (diff-review--follow)
  (current-buffer))

(defun diff-review-test--sidebar (window)
  "The sidebar window of WINDOW, when it shows that review's sidebar buffer."
  (let ((sidebar (diff-review--sidebar-window window)))
    (and sidebar
         (eq (window-buffer sidebar)
             (buffer-local-value 'diff-review--sidebar
                                 (with-current-buffer (window-buffer window)
                                   (diff-review--review-buffer))))
         sidebar)))

;;;; The overview

(ert-deftest diff-review-test-overview-faces-survive-font-lock ()
  (diff-review-test--with-repo
    (diff-review-test--open repo)
    (diff-review--add-comment "src/b.txt" '(1 . 1) nil "Why?")
    (dolist (buffer (list (current-buffer) diff-review--sidebar))
      (with-current-buffer buffer
        (font-lock-set-defaults)
        (font-lock-fontify-region (point-min) (point-max))
        (goto-char (point-min))
        (when (derived-mode-p 'diff-review-mode)
          (should (eq (get-text-property (point) 'face) 'diff-review-title))
          (search-forward "+2")
          (should (eq (get-text-property (1- (point)) 'face) 'diff-indicator-added)))
        (search-forward "src/")
        (should (eq (get-text-property (1- (point)) 'face) 'diff-review-directory))
        (search-forward "M b.txt")
        (should (eq (get-text-property (match-beginning 0) 'face) 'diff-review-file-changed))))
    (search-forward "src/b.txt:1")
    (should (eq (get-text-property (1- (point)) 'face) 'diff-review-comment-location))))

(ert-deftest diff-review-test-overview-stats-column ()
  "Only tree counts align, allowing for the marks before them."
  (diff-review-test--with-repo
    (let ((diff-review-stats-column 24))
      (diff-review-test--open repo)
      (diff-review--add-comment "src/b.txt" '(1 . 1) nil "Why?")
      (should (equal (window-margins) '(nil)))
      (goto-char (point-min))
      (search-forward "src/")
      (should-not (text-property-not-all (point-min) (point) 'display nil))
      (should (equal (last (get-text-property (1+ (point)) 'display) 3) '(space :align-to 24)))
      (search-forward "M b.txt")
      (let ((mark (diff-review--comment-mark "src/b.txt")))
        (should (equal (last (get-text-property (1+ (point)) 'display) 3)
                       `(space :align-to ,(- 24 (string-width mark))))))
      (search-forward "Comments")
      (should-not (text-property-not-all (point) (point-max) 'display nil))
      (with-current-buffer diff-review--sidebar
        (goto-char (point-min))
        (search-forward "src/")
        (should (equal (get-text-property (point) 'display) '(space :align-to (- right 6)))))
      (let ((diff-review-stats-column 0))
        (diff-review--render)
        (should (string-search "M a.txt +1" (buffer-string)))
        (should-not (text-property-not-all (point-min) (point-max) 'display nil))))))

;;;; The sidebar is the review window's atomic partner

(ert-deftest diff-review-test-sidebar-inside-the-cell ()
  "In a 2x2 layout the sidebar is carved out of the review's own cell."
  (diff-review-test--with-repo
    (delete-other-windows)
    (split-window-right) (split-window-below) (other-window 2) (split-window-below) (other-window 1)
    (diff-review-test--open repo)
    (let* ((main (selected-window)) (sidebar (diff-review-test--sidebar main)))
      (should (eq major-mode 'diff-review-mode))
      (should sidebar)
      (should (eq (window-next-sibling sidebar) main))
      (should (eq (window-atom-root main) (window-parent main)))
      (should (= (window-total-width sidebar) 20))
      (should (= (length (window-list)) 5)))))

(ert-deftest diff-review-test-walking-keeps-the-sidebar ()
  "Files show in the review's window, from the overview and from the sidebar."
  (diff-review-test--with-repo
    (delete-other-windows)
    (diff-review-test--open repo)
    (let* ((main (selected-window)) (sidebar (diff-review-test--sidebar main)))
      (diff-review-next-file)
      (diff-review--follow)
      (should (eq (selected-window) main))
      (should (equal (buffer-name (window-buffer main)) "b.txt"))   ; src/ first
      (should (eq (diff-review-test--sidebar main) sidebar))
      (select-window sidebar)
      (diff-review-next-file)
      (diff-review--follow)
      (should (eq (selected-window) main))
      (should (equal (buffer-name (window-buffer main)) "a.txt"))
      (should (eq (diff-review-test--sidebar main) sidebar))
      (diff-review-overview)
      (should (eq (selected-window) main))
      (should (eq (buffer-local-value 'major-mode (window-buffer main)) 'diff-review-mode)))))

(ert-deftest diff-review-test-toggle-from-the-sidebar ()
  (diff-review-test--with-repo
    (delete-other-windows)
    (diff-review-test--open repo)
    (let* ((main (selected-window)) (sidebar (diff-review-test--sidebar main)))
      (select-window sidebar)
      (diff-review-toggle-sidebar)
      (should-not (window-live-p sidebar))
      (should (eq (selected-window) main))
      (should-not (window-parameter main 'window-atom))
      (should (= (length (window-list)) 1))
      (diff-review-toggle-sidebar)
      (should (diff-review-test--sidebar main)))))

(ert-deftest diff-review-test-window-commands-treat-the-pair-as-one ()
  (diff-review-test--with-repo
    (delete-other-windows)
    (split-window-right) (other-window 1)
    (diff-review-test--open repo)
    (let ((main (selected-window)))
      (delete-other-windows)
      (should (= (length (window-list)) 2))
      (should (diff-review-test--sidebar main))
      (switch-to-buffer "*scratch*")
      (diff-review--follow)
      (should (= (length (window-list)) 1))
      (should-not (window-parameter main 'window-atom))
      (split-window-right) (other-window 1)
      (diff-review-test--open repo)
      (should (diff-review-test--sidebar (selected-window)))
      (delete-window)
      (should (= (length (window-list)) 1)))))

(ert-deftest diff-review-test-sidebar-resizes-and-keeps-its-width ()
  "The user resizes the sidebar; balancing and a hide and show keep the width."
  (diff-review-test--with-repo
    (delete-other-windows)
    (diff-review-test--open repo)
    (let* ((main (selected-window))
           (review (window-buffer main))
           (sidebar (diff-review-test--sidebar main)))
      (should-not (buffer-local-value 'window-size-fixed (window-buffer sidebar)))
      (should (window-preserved-size sidebar t))
      (should (= (window-total-width sidebar) 20))
      (adjust-window-trailing-edge sidebar 6 t)       ; a drag on its edge
      (should (= (window-total-width sidebar) 26))
      (diff-review-sidebar--resized sidebar)          ; what redisplay would run
      (should (= (buffer-local-value 'diff-review--sidebar-width review) 26))
      (balance-windows)
      (should (= (window-total-width sidebar) 26))
      (with-selected-window sidebar (enlarge-window 4 t))   ; C-x }
      (should (= (window-total-width sidebar) 30))
      (diff-review-sidebar--resized sidebar)
      (balance-windows)
      (should (= (window-total-width sidebar) 30))
      (diff-review-toggle-sidebar)
      (diff-review-toggle-sidebar)
      (let ((again (diff-review-test--sidebar main)))
        (should (= (window-total-width again) 30))
        (should (window-preserved-size again t))))))

;;;; Ending a review gives the window back

(ert-deftest diff-review-test-kill-shows-what-the-window-showed-before ()
  (diff-review-test--with-repo
    (delete-other-windows)
    (split-window-right) (other-window 1)
    (let ((before (get-buffer-create "before")) (w (selected-window)))
      (switch-to-buffer before)
      (diff-review-test--open repo)
      (diff-review-next-file) (diff-review-next-file) (diff-review-overview)
      (should (eq (caar (window-prev-buffers w)) before))
      (should-not (seq-some (lambda (e) (buffer-local-value 'diff-review--review (car e)))
                            (window-prev-buffers w)))
      (kill-current-buffer)
      (diff-review--follow)
      (should (eq (window-buffer w) before))
      (should (= (length (window-list)) 2)))))

(ert-deftest diff-review-test-quit-from-a-file ()
  (diff-review-test--with-repo
    (delete-other-windows)
    (let ((before (get-buffer-create "before")) (w (selected-window)))
      (switch-to-buffer before)
      (diff-review-test--open repo)
      (diff-review-next-file)
      (set-buffer (window-buffer w))
      (should diff-review-file-mode)
      (diff-review-quit)
      (diff-review--follow)
      (should (eq (window-buffer w) before))
      (should (= (length (window-list)) 1))
      (should (buffer-live-p (get-buffer "b.txt")))
      (should-not (buffer-local-value 'diff-review-file-mode (get-buffer "b.txt"))))))

(ert-deftest diff-review-test-commit-review-kills-its-blobs ()
  (diff-review-test--with-repo
    (delete-other-windows)
    (let ((before (get-buffer-create "before")) (w (selected-window)))
      (switch-to-buffer before)
      (diff-review-test--open repo "head.json" "HEAD^" "HEAD")
      (diff-review-next-file)
      (set-buffer (window-buffer w))
      (should diff-review-file-mode)
      (should-not buffer-file-name)
      (let ((blob (current-buffer)))
        (diff-review-quit)
        (diff-review--follow)
        (should-not (buffer-live-p blob))
        (should (eq (window-buffer w) before))))))

;;;; Nothing outside a review is touched

(ert-deftest diff-review-test-revisiting-a-blob-reuses-it ()
  "A second visit to a revision buffer keeps it, and leaves no stray overlay."
  (diff-review-test--with-repo
    (delete-other-windows)
    (diff-review-test--open repo "head.json" "HEAD^" "HEAD")
    (let ((review (current-buffer)) first)
      (with-current-buffer review (diff-review--open 1))
      (setq first (window-buffer))
      (with-current-buffer review (diff-review--open 0))
      (with-current-buffer review (diff-review--open 1))
      (should (eq (window-buffer) first))
      (with-current-buffer first
        (should diff-review--overlays)
        (should (= (length (overlays-in (point-min) (point-max)))
                   (length diff-review--overlays)))
        (should-not (seq-some (lambda (o) (= (overlay-start o) (overlay-end o)))
                              (overlays-in (point-min) (point-max))))))))

(ert-deftest diff-review-test-previous-hunk-lands-on-the-last-hunk ()
  "Walking back into a file lands on its last hunk, not its first."
  (diff-review-test--with-repo
    (diff-review-test--write "a.txt" "a\nB\nc\nd\ne\nf\ng\n")   ; hunks at 2 and 4, end at 7
    (diff-review-test--write "c.txt" "c\n")
    (diff-review-test--git "add" "c.txt")
    (diff-review-test--git "commit" "-q" "-am" "three")
    (delete-other-windows)
    (diff-review-test--open repo "range.json" "HEAD~2" "HEAD")
    (diff-review--open 2)                 ; c.txt, after src/b.txt and a.txt
    (with-current-buffer (window-buffer)
      (should-not (seq-some (lambda (h) (< (diff-review--hunk-line h) (line-number-at-pos)))
                            diff-review--hunks))
      (diff-review-previous-hunk))
    (with-current-buffer (window-buffer)
      (should (equal (plist-get (diff-review--in-review (diff-review--file)) :path) "a.txt"))
      (should (= (line-number-at-pos) 4)))))

(ert-deftest diff-review-test-hook-lives-with-the-reviews ()
  (diff-review-test--with-repo
    (delete-other-windows)
    (should-not (memq #'diff-review--follow (default-value 'window-buffer-change-functions)))
    (let ((one (diff-review-test--open repo))
          (two (diff-review-test--open repo "head.json" "HEAD^" "HEAD")))
      (should (memq #'diff-review--follow (default-value 'window-buffer-change-functions)))
      (with-current-buffer one (diff-review-quit))
      (should (memq #'diff-review--follow (default-value 'window-buffer-change-functions)))
      (with-current-buffer two (diff-review-quit))
      (should-not (memq #'diff-review--follow (default-value 'window-buffer-change-functions))))))

(ert-deftest diff-review-test-dedicated-window-stays-dedicated ()
  "The review's own window keeps its dedication through the files and after."
  (diff-review-test--with-repo
    (delete-other-windows)
    (let ((before (get-buffer-create "before")) (w (selected-window)))
      (switch-to-buffer before)
      (diff-review-test--open repo)
      (set-window-dedicated-p w t)
      (diff-review-next-file)
      (should (equal (buffer-name (window-buffer w)) "b.txt"))
      (should (eq (window-dedicated-p w) t))
      (set-buffer (window-buffer w))
      (diff-review-quit)
      (should (eq (window-buffer w) before))
      (should (eq (window-dedicated-p w) t)))))

(ert-deftest diff-review-test-dedicated-window-survives-its-blob ()
  "Ending a commit review kills its blobs without deleting a dedicated window."
  (diff-review-test--with-repo
    (delete-other-windows)
    (split-window-right)
    (let ((before (get-buffer-create "before")) (w (selected-window)))
      (switch-to-buffer before)
      (diff-review-test--open repo "head.json" "HEAD^" "HEAD")
      (set-window-dedicated-p w t)
      (diff-review-next-file)
      (set-buffer (window-buffer w))
      (should-not buffer-file-name)
      (diff-review-quit)
      (should (window-live-p w))
      (should (eq (window-buffer w) before))
      (should (eq (window-dedicated-p w) t)))))

(ert-deftest diff-review-test-dedicated-window-survives-the-overview ()
  "Quitting from the overview gives a dedicated window back, still dedicated."
  (diff-review-test--with-repo
    (delete-other-windows)
    (split-window-right)
    (let ((before (get-buffer-create "before")) (w (selected-window)))
      (switch-to-buffer before)
      (diff-review-test--open repo)
      (set-window-dedicated-p w t)
      (diff-review-next-file)
      (diff-review-overview)
      (diff-review-quit)
      (should (window-live-p w))
      (should (eq (window-buffer w) before))
      (should (eq (window-dedicated-p w) t)))))

(ert-deftest diff-review-test-dedicated-window-outside-is-left-alone ()
  "A file does not take a window dedicated to something outside the review."
  (diff-review-test--with-repo
    (delete-other-windows)
    (let ((review (diff-review-test--open repo))
          (other (get-buffer-create "other"))
          (w (split-window-right)))
      (set-window-buffer w other)
      (set-window-dedicated-p w t)
      (select-window w)
      (with-current-buffer review (diff-review-next-file))
      (should (eq (window-buffer w) other))
      (should (eq (window-dedicated-p w) t))
      (should (equal (buffer-name (window-buffer)) "b.txt")))))

(ert-deftest diff-review-test-click-on-file-lines-only ()
  (diff-review-test--with-repo
    (delete-other-windows)
    (let ((review (diff-review-test--open repo)) (w (selected-window)))
      (goto-char (point-min))
      ;; A posn, as a click gives: 29.1's `mouse-on-link-p' fails on a bare
      ;; position without `follow-link'.
      (should-not (mouse-on-link-p `(,w ,(point) (0 . 0) 0)))
      (should-not (eq (key-binding [mouse-1] nil nil (point)) #'diff-review-mouse-open))
      (should-not (eq (key-binding [mouse-2] nil nil (point)) #'diff-review-mouse-open))
      ;; No hover highlight: lines sharing one mouse-face light up as one block.
      (should-not (text-property-not-all (point-min) (point-max) 'mouse-face nil))
      (let ((file (text-property-any (point-min) (point-max) 'diff-review-index 0)))
        (should (mouse-on-link-p `(,w ,file (0 . 0) 0)))
        (should (eq (key-binding [mouse-2] nil nil file) #'diff-review-mouse-open))
        (diff-review-mouse-open `(mouse-2 (,w ,file (0 . 0) 0)))
        (should (eq (buffer-local-value 'diff-review--review (window-buffer w)) review))))))

;;;; The review's state stays inside the review

(ert-deftest diff-review-test-header-line-comes-back ()
  "A file's own header line is back after the review, even when revisited."
  (diff-review-test--with-repo
    (delete-other-windows)
    (with-current-buffer (find-file-noselect (expand-file-name "src/b.txt" repo))
      (setq header-line-format "mine"))
    (diff-review-test--open repo)
    (diff-review-next-file) (diff-review-next-file) (diff-review-previous-file)
    (let ((b (get-buffer "b.txt")))
      (should (eq (window-buffer) b))
      (should-not (equal (buffer-local-value 'header-line-format b) "mine"))
      (diff-review-quit)
      (should (equal (buffer-local-value 'header-line-format b) "mine")))))

(ert-deftest diff-review-test-header-line-left-alone ()
  (diff-review-test--with-repo
    (delete-other-windows)
    (let ((diff-review-file-header nil))
      (with-current-buffer (find-file-noselect (expand-file-name "src/b.txt" repo))
        (setq header-line-format "mine"))
      (diff-review-test--open repo)
      (diff-review-next-file)
      (should (equal (buffer-local-value 'header-line-format (window-buffer)) "mine")))))

(defun diff-review-test--removed-lines (overlay)
  "OVERLAY's inline removed lines, a string, or nil: a bar alone has no newline."
  (when-let* ((s (overlay-get overlay 'before-string)))
    (and (string-search "\n" s) s)))

(defun diff-review-test--inline-shown-p ()
  "Whether the selected window's file shows any removed lines inline."
  (seq-some #'diff-review-test--removed-lines
            (buffer-local-value 'diff-review--overlays (window-buffer))))

(ert-deftest diff-review-test-inline-toggle-is-per-review ()
  "Toggling removed lines leaves the option and other reviews as they were."
  (diff-review-test--with-repo
    (delete-other-windows)
    (let ((diff-review-inline-removed t)
          (other (diff-review-test--open repo "head.json" "HEAD^" "HEAD")))
      (diff-review-test--open repo)
      (diff-review-next-file)                   ; src/b.txt, which lost a line
      (should (diff-review-test--inline-shown-p))
      (with-current-buffer (window-buffer) (diff-review-toggle-inline-removed))
      (should-not (diff-review-test--inline-shown-p))
      (should (eq diff-review-inline-removed t))
      (with-current-buffer other
        (should (eq diff-review--inline-removed t))
        (diff-review-next-file))
      (should (eq (buffer-local-value 'diff-review--review (window-buffer)) other))
      (should (diff-review-test--inline-shown-p)))))

(ert-deftest diff-review-test-empty-review ()
  (diff-review-test--with-repo
    (diff-review-test--git "commit" "-q" "-am" "three")
    (delete-other-windows)
    (diff-review-test--open repo)
    (should (= (length diff-review--files) 0))
    (should-error (diff-review-next-file) :type 'user-error)))

;;;; The file keys leave the major mode's alone

(ert-deftest diff-review-test-file-keys-under-the-prefix ()
  (with-temp-buffer
    (org-mode)
    (setq-local diff-review-file-mode t)  ; its keymap active, without a review
    (should (eq (key-binding (kbd "C-c C-n")) #'org-next-visible-heading))
    (should (eq (keymap-lookup nil (concat diff-review-command-prefix " n"))
                #'diff-review-next-hunk))))

(ert-deftest diff-review-test-nil-prefix-binds-nothing ()
  (let ((prefix diff-review-command-prefix))
    (unwind-protect
        (progn
          (customize-set-variable 'diff-review-command-prefix nil)
          (should (equal diff-review-file-mode-map '(keymap)))
          (customize-set-variable 'diff-review-command-prefix "C-c r")
          (should (eq (keymap-lookup diff-review-file-mode-map "C-c r n")
                      #'diff-review-next-hunk)))
      (customize-set-variable 'diff-review-command-prefix prefix))))

;;;; The prefix once: repeat-mode and next-error

(defun diff-review-test--at-a (repo &optional text)
  "Show a.txt of REPO's review, as TEXT, with point at the top.
TEXT defaults to changes at lines 2 and 4."
  (diff-review-test--write "a.txt" (or text "a\nX\nc\nD\n"))
  (delete-other-windows)
  (diff-review-test--open repo)
  (diff-review--open (seq-position diff-review--files "a.txt"
                                   (lambda (file path) (equal (plist-get file :path) path))))
  (goto-char (point-min)))

(defun diff-review-test--at (path line)
  "Whether the selected window shows the review's PATH with point on LINE."
  (with-current-buffer (window-buffer)
    (and (equal (plist-get (diff-review--in-review (diff-review--file)) :path) path)
         (= (line-number-at-pos) line))))

(ert-deftest diff-review-test-prefix-once-with-repeat-mode ()
  "File keys repeat after the prefix but never take over outside a file."
  (should (eq (get 'diff-review-next-hunk 'repeat-map) 'diff-review-file-command-map))
  (diff-review-test--with-repo
    (let ((was repeat-mode)
          (original (key-binding "n")))
      (diff-review-test--at-a repo)
      (unwind-protect
          (progn
            (repeat-mode 1)
            (execute-kbd-macro (kbd (concat diff-review-command-prefix " n n")))
            (should (diff-review-test--at "a.txt" 4))
            (execute-kbd-macro (kbd (concat diff-review-command-prefix " p l")))
            (should (eq (key-binding "n") #'diff-review-next-file))
            (execute-kbd-macro "t")
            (should (eq (key-binding "n") #'diff-review-next-file))
            (execute-kbd-macro "q")
            (should (eq (key-binding "n") original)))
        (repeat-mode (if was 1 -1))))))

(ert-deftest diff-review-test-hunks-answer-to-next-error ()
  "M-g n and M-g p walk hunks, across files; the review's end restores the function."
  (diff-review-test--with-repo
    (let ((b (find-file-noselect (expand-file-name "src/b.txt" repo)))
          (next-error-last-buffer nil))
      (with-current-buffer b (setq-local next-error-function #'ignore))
      (diff-review-test--at-a repo)
      (execute-kbd-macro (kbd "M-g n"))
      (should (diff-review-test--at "a.txt" 2))
      (execute-kbd-macro (kbd "M-g n"))
      (should (diff-review-test--at "a.txt" 4))
      (execute-kbd-macro (kbd "M-g p"))
      (should (diff-review-test--at "a.txt" 2))
      (execute-kbd-macro (kbd "M-g p"))   ; back into src/b.txt, which comes first
      (should (diff-review-test--at "src/b.txt" 1))
      ;; `next-error' last walked from a.txt, which no longer shows.
      (execute-kbd-macro (kbd "M-g n"))
      (should (diff-review-test--at "a.txt" 2))
      (let ((a (window-buffer)))
        (diff-review-quit)
        (should (eq (buffer-local-value 'next-error-function b) #'ignore))
        (should-not (local-variable-p 'next-error-function a))))))

(ert-deftest diff-review-test-next-error-reset-and-count ()
  "C-u M-g n goes to the first hunk, on line 1 too; M-2 M-g n counts across files."
  (diff-review-test--with-repo
    (let ((next-error-last-buffer nil))
      (diff-review-test--at-a repo "X\nB\nc\nD\n")   ; hunks at 1 and 4
      (forward-line 3)
      (execute-kbd-macro (kbd "C-u M-g n"))
      (should (diff-review-test--at "a.txt" 1))
      (execute-kbd-macro (kbd "M-g p"))       ; src/b.txt, whose one hunk is line 1
      (should (diff-review-test--at "src/b.txt" 1))
      (execute-kbd-macro (kbd "M-2 M-g n"))
      (should (diff-review-test--at "a.txt" 4)))))

;;;; Key help follows the user's keys

(defun diff-review-test--header-keys ()
  "The key hints of the selected window's file header, from the first key."
  (with-current-buffer (window-buffer)
    (let ((header (diff-review--file-header)))
      (substring header (string-match "\\(C-c\\|\\]\\)" header)))))

(ert-deftest diff-review-test-header-keys-share-the-prefix ()
  "The prefix shows once; keys keep `help-key-binding', labels are `shadow'."
  (diff-review-test--with-repo
    (delete-other-windows)
    (diff-review-test--open repo)
    (diff-review-next-file)
    (let ((keys (diff-review-test--header-keys)))
      (should (equal (substring-no-properties keys)
                     "C-c _  n next hunk · v viewed · c comment · z focus · l overview"))
      (dolist (at '(0 4 7))                     ; C, _ and n
        (should (eq (get-text-property at 'face keys) 'help-key-binding)))
      (should (eq (get-text-property 9 'face keys) 'shadow)))))

(ert-deftest diff-review-test-header-keys-in-full ()
  "Keys with no shared prefix, as the README's Evil snippet binds, show in full."
  (diff-review-test--with-repo
    (delete-other-windows)
    (diff-review-test--open repo)
    (diff-review-next-file)
    (let ((emulation-mode-map-alists     ; where Evil's state maps sit
           `(((t . ,(define-keymap
                      "] c" #'diff-review-next-hunk
                      "z v" #'diff-review-viewed-and-next
                      "g c" #'diff-review-comment
                      "z f" #'diff-review-toggle-focus
                      "g l" #'diff-review-overview))))))
      (should (equal (substring-no-properties (diff-review-test--header-keys))
                     "] c next hunk · z v viewed · g c comment · z f focus · g l overview")))))

(ert-deftest diff-review-test-mode-help-lists-the-keys ()
  "`C-h m' has a table of the prefix keys, and renders with no prefix."
  (let ((prefix diff-review-command-prefix))
    (unwind-protect
        (progn
          (should (string-match-p "C-c _ n\\s-+diff-review-next-hunk"
                                  (documentation 'diff-review-file-mode)))
          (customize-set-variable 'diff-review-command-prefix nil)
          (should (string-match-p "M-x diff-review-next-hunk"
                                  (documentation 'diff-review-file-mode))))
      (customize-set-variable 'diff-review-command-prefix prefix))))

;;;; Appearance is the user's

(ert-deftest diff-review-test-customize-group ()
  (let ((members (mapcar #'car (get 'diff-review 'custom-group))))
    (dolist (symbol '(diff-review-title diff-review-file-added diff-review-file-deleted
                      diff-review-file-changed diff-review-unchanged
                      diff-review-tint-added diff-review-tint-removed
                      diff-review-hunk-recenter))
      (should (memq symbol members)))))

(ert-deftest diff-review-test-display-modes-are-left-alone ()
  "Neither list turns on `hl-line-mode' nor hides the cursor."
  (diff-review-test--with-repo
    (delete-other-windows)
    (let ((review (diff-review-test--open repo)))
      (should-not (buffer-local-value 'hl-line-mode review))
      (with-current-buffer (buffer-local-value 'diff-review--sidebar review)
        (should-not hl-line-mode)
        (should cursor-type)))))

(defun diff-review-test--faces (buffer)
  "The faces of BUFFER's review overlays and of their inline removed lines."
  (with-current-buffer buffer
    (mapcan (lambda (o)
              (cons (overlay-get o 'face)
                    (when-let* ((s (diff-review-test--removed-lines o)))
                      (list (get-text-property (string-search "\n" s) 'face s)))))
            diff-review--overlays)))

(ert-deftest diff-review-test-tints-switch-off ()
  (diff-review-test--with-repo
    (delete-other-windows)
    (diff-review-test--open repo)
    (diff-review-next-file)
    (let ((file (window-buffer)))
      (should (seq-some #'identity (diff-review-test--faces file)))
      (let ((diff-review-tint-added nil) (diff-review-tint-removed nil))
        (with-current-buffer file (diff-review--decorate))
        (should (with-current-buffer file
                  (seq-some #'diff-review-test--removed-lines diff-review--overlays)))
        (should-not (seq-some #'identity (diff-review-test--faces file)))))))

(ert-deftest diff-review-test-tint-leaves-the-hunk-bare ()
  "Tinting the removed lines of a plain file does not touch the hunk's strings."
  (let ((lines (list "old")))
    (diff-review--removed-string (diff-review--fontify lines 'fundamental-mode)
                                 'diff-review-removed)
    (should-not (text-properties-at 0 (car lines)))))

(ert-deftest diff-review-test-fontify-keeps-the-lines ()
  "Fontifying the removed lines together gives them back one by one, with faces."
  (let* ((lines (list "(defun a ()" "" "  \"s\")"))
         (texts (diff-review--fontify lines 'emacs-lisp-mode)))
    (should (equal texts lines))
    (should (get-text-property 1 'face (car texts)))
    (should-not (text-properties-at 0 (car lines)))))

(ert-deftest diff-review-test-glyph-falls-back ()
  (cl-letf (((symbol-function 'display-graphic-p) #'ignore)
            ((symbol-function 'char-displayable-p) #'ignore))
    (should (equal (diff-review--glyph "←" "<-") "<-")))
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
    (should (equal (diff-review--glyph "←" "<-") "←"))))

;;;; Fringe bars

(defmacro diff-review-test--with-bitmap (&rest body)
  "Run BODY as if this Emacs had the bar's bitmap.
A build without a window system, like CI's, has none and draws no bars."
  (declare (indent 0))
  `(if (and (fboundp 'fringe-bitmap-p) (fringe-bitmap-p 'diff-review-bar))
       (progn ,@body)
     (cl-letf (((symbol-function 'fringe-bitmap-p) (lambda (b) (eq b 'diff-review-bar))))
       ,@body)))

(defun diff-review-test--file (name)
  "Walk the selected window's review to file NAME, and return its buffer."
  (dotimes (_ 5)
    (unless (string-suffix-p name (or (buffer-file-name (window-buffer)) ""))
      (diff-review-next-file)))
  (should (string-suffix-p name (buffer-file-name (window-buffer))))
  (window-buffer))

(defun diff-review-test--bars (buffer)
  "The bars BUFFER's review overlays draw, as (LINE . DISPLAY-SPEC), in order."
  (with-current-buffer buffer
    (let (bars)
      (dolist (o diff-review--overlays)
        (when-let* ((s (overlay-get o 'before-string)))
          (dotimes (i (length s))
            (when-let* ((spec (get-text-property i 'display s)))
              (push (cons (line-number-at-pos (overlay-start o)) spec) bars)))))
      (sort (nreverse bars) (lambda (a b) (< (car a) (car b)))))))

(ert-deftest diff-review-test-a-bar-on-every-changed-line ()
  "The removed line's bar comes before the added line it was replaced by."
  (diff-review-test--with-bitmap
    (diff-review-test--with-repo
      (delete-other-windows)
      (diff-review-test--open repo "head.json" "HEAD^")
      (should (equal (diff-review-test--bars (diff-review-test--file "a.txt"))
                     '((2 left-fringe diff-review-bar diff-indicator-removed)
                       (2 left-fringe diff-review-bar diff-indicator-added)
                       (4 left-fringe diff-review-bar diff-indicator-added)
                       (5 left-fringe diff-review-bar diff-indicator-added)))))))

(ert-deftest diff-review-test-bars-in-the-right-fringe ()
  (diff-review-test--with-bitmap
    (diff-review-test--with-repo
      (delete-other-windows)
      (diff-review-test--open repo "head.json" "HEAD^")
      (let ((file (diff-review-test--file "a.txt"))
            (diff-review-fringe 'right))
        (with-current-buffer file (diff-review--decorate))
        (should (equal (delete-dups (mapcar #'cadr (diff-review-test--bars file)))
                       '(right-fringe)))))))

(ert-deftest diff-review-test-no-bars-keeps-the-hunks ()
  "Without bars, or without the bitmap of an Emacs built for terminals only,
the hunks keep their overlays, removed lines and moves."
  (diff-review-test--with-repo
    (delete-other-windows)
    (diff-review-test--open repo "head.json" "HEAD^")
    (let ((file (diff-review-test--file "a.txt")))
      (dolist (setup (list (lambda (body) (let ((diff-review-fringe nil)) (funcall body)))
                           (lambda (body)
                             (cl-letf (((symbol-function 'fringe-bitmap-p) nil))
                               (funcall body)))))
        (funcall setup
                 (lambda ()
                   (with-current-buffer file
                     (diff-review--decorate)
                     (should-not (diff-review-test--bars file))
                     (should (seq-some #'diff-review-test--removed-lines diff-review--overlays))
                     (goto-char (point-min))
                     (diff-review-next-hunk)
                     (should (= (line-number-at-pos) 2))
                     (diff-review-next-hunk)
                     (should (= (line-number-at-pos) 4)))))))))

(ert-deftest diff-review-test-loads-without-fringes ()
  "An Emacs built without a window system has no `define-fringe-bitmap'."
  (cl-letf (((symbol-function 'define-fringe-bitmap) nil))
    (load (locate-library "diff-review.el") nil t)))

(ert-deftest diff-review-test-org-indent-kept-on-added-lines ()
  "`org-indent-mode' indents with `line-prefix', which a review overlay's would hide."
  (diff-review-test--with-bitmap
    (diff-review-test--with-repo
      (delete-other-windows)
      (diff-review-test--write "n.org" "* a\nx\n")
      (diff-review-test--git "add" ".")
      (diff-review-test--git "commit" "-q" "-m" "org")
      (diff-review-test--write "n.org" "* a\nx\ny\n")
      (diff-review-test--open repo)
      (with-current-buffer (diff-review-test--file "n.org")
        (org-indent-mode 1)
        (org-indent-add-properties (point-min) (point-max))
        (let ((y (diff-review--line-pos 3)))
          (should (diff-review-test--bars (current-buffer)))
          (should (get-text-property y 'line-prefix))
          (should (equal (get-char-property y 'line-prefix)
                         (get-text-property y 'line-prefix))))))))

;;;; The default base is the user's

(defmacro diff-review-test--without-git-config (&rest body)
  "Run BODY with git reading no global or system config."
  (declare (indent 0))
  `(let ((process-environment (append '("GIT_CONFIG_GLOBAL=/dev/null"
                                        "GIT_CONFIG_NOSYSTEM=1")
                                      process-environment)))
     ,@body))

(ert-deftest diff-review-test-default-branch-order ()
  "origin/HEAD, then init.defaultBranch, main and master that exist, then main."
  (diff-review-test--with-repo
    (diff-review-test--without-git-config
      (diff-review-test--git "branch" "-m" "main" "work")
      (should (equal (diff-review-default-branch) "main"))
      (diff-review-test--git "branch" "master")
      (should (equal (diff-review-default-branch) "master"))
      (diff-review-test--git "branch" "main")
      (should (equal (diff-review-default-branch) "main"))
      (diff-review-test--git "config" "init.defaultBranch" "trunk")
      (should (equal (diff-review-default-branch) "main"))
      (diff-review-test--git "branch" "trunk")
      (should (equal (diff-review-default-branch) "trunk"))
      (diff-review-test--git "update-ref" "refs/remotes/origin/develop" "HEAD")
      (diff-review-test--git "symbolic-ref" "refs/remotes/origin/HEAD"
                             "refs/remotes/origin/develop")
      (should (equal (diff-review-default-branch) "develop")))))

(ert-deftest diff-review-test-new-review-on-master ()
  "Without a remote, a repository on master is reviewed against master."
  (diff-review-test--with-repo
    (diff-review-test--without-git-config
      (diff-review-test--git "branch" "-m" "main" "master")
      (diff-review-find-file (expand-file-name "review.json" repo))
      (should (equal diff-review--base-name "master"))
      (should (equal (diff-review--git "rev-parse" "master") diff-review--base))
      (should (string-match-p "\"base\": \"master\""
                              (with-temp-buffer
                                (insert-file-contents (expand-file-name "review.json" repo))
                                (buffer-string)))))))

(ert-deftest diff-review-test-default-base-string ()
  (diff-review-test--with-repo
    (let ((diff-review-default-base "HEAD~1"))
      (diff-review-find-file (expand-file-name "review.json" repo))
      (should (equal diff-review--base-name "HEAD~1")))))

(ert-deftest diff-review-test-default-base-function-once ()
  "The function is called once, at the root, and the file keeps its answer."
  (diff-review-test--with-repo
    (let* ((calls nil)
           (diff-review-default-base (lambda () (push default-directory calls) "main"))
           (file (expand-file-name "sub/review.json" repo)))
      (diff-review-find-file file repo)
      (should (equal calls (list repo)))
      (kill-buffer)
      (let ((diff-review-default-base "HEAD~1"))
        (diff-review-find-file file)
        (should (equal diff-review--base-name "main"))))))

(ert-deftest diff-review-test-unknown-base-names-the-setting ()
  (diff-review-test--with-repo
    (with-current-buffer (diff-review-test--open repo)
      (setq diff-review--base-name "nope")
      (let ((err (should-error (diff-review--scan) :type 'user-error)))
        (should (string-match-p "\"nope\".*\"base\".*diff-review-default-base"
                                (cadr err)))))))

(ert-deftest diff-review-test-hunks-ignore-external-diff-and-color ()
  "External diff drivers and forced color do not break hunk parsing."
  (diff-review-test--with-repo
    (diff-review-test--git "config" "diff.external" "false")
    (diff-review-test--git "config" "color.diff" "always")
    (let ((review (diff-review-test--open repo)))
      (diff-review-next-file)
      (with-current-buffer (window-buffer)
        (should (equal diff-review--hunks '((:line 1 :count 1 :removed ("y"))))))
      (with-current-buffer review
        (should (equal (diff-review--hunks-between
                        (diff-review--git "rev-parse" "HEAD~1:a.txt")
                        (diff-review--git "rev-parse" "HEAD:a.txt"))
                       '((2 1 1) (3 0 1))))))))

;; Evil's keys are set when it loads, once per Emacs, so each case runs in
;; a child Emacs with this one's load path.
(defun diff-review-test--evil (form)
  "Return the value of FORM, evaluated in a fresh batch Emacs."
  (with-temp-buffer
    (unless (zerop (call-process
                    (expand-file-name invocation-name invocation-directory) nil t nil
                    "-Q" "--batch" "--eval"
                    (prin1-to-string
                     `(progn (setq load-path ',load-path)
                             (prin1 ,form)))))
      (error "Child Emacs failed: %s" (buffer-string)))
    (car (read-from-string (buffer-string)))))

(ert-deftest diff-review-test-evil-keys ()
  "With Evil, the lists start in normal state with TAB folding; a file gets no keys."
  (when (and (locate-library "evil") (require 'evil nil t))
  (should (equal (diff-review-test--evil
                  '(progn (require 'evil)
                          (require 'diff-review)
                          (list (evil-initial-state 'diff-review-mode)
                                (lookup-key (evil-get-auxiliary-keymap
                                             diff-review-mode-map 'normal)
                                            (kbd "TAB"))
                                (assq 'diff-review-file-mode
                                      (cdr (assq 'normal evil-minor-mode-keymaps-alist))))))
                 '(normal magit-section-toggle nil)))))

(ert-deftest diff-review-test-evil-keys-off ()
  "`diff-review-evil-keys' nil leaves Evil untouched."
  (when (and (locate-library "evil") (require 'evil nil t))
  (should (equal (diff-review-test--evil
                  '(progn (setq diff-review-evil-keys nil)
                          (require 'diff-review)
                          (require 'evil)
                          (list (evil-initial-state 'diff-review-mode)
                                (evil-get-auxiliary-keymap
                                 diff-review-mode-map 'normal nil t))))
                 '(nil nil)))))

;;;; Comments

(defun diff-review-test--review-json (repo)
  "The review file of REPO, parsed."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "review.json" repo))
    (json-parse-string (buffer-string) :null-object nil :false-object nil)))

(defun diff-review-test--thread-overlay ()
  "The overlay of the one thread drawn in this buffer."
  (car (diff-review--thread-overlays)))

(defun diff-review-test--threads ()
  "This buffer's threads as (BODY FIRST LAST STALE), by position."
  (mapcar (lambda (o)
            (list (gethash "body" (overlay-get o 'diff-review-comment))
                  (car (diff-review--thread-span o)) (cdr (diff-review--thread-span o))
                  (overlay-get o 'diff-review-stale)))
          (diff-review--thread-overlays)))

(ert-deftest diff-review-test-comment-round-trip ()
  "A comment on a region, a reply, a resolve and a delete go through the file."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_prompt _string) "Why?\n"))
              ((symbol-function 'y-or-n-p) (lambda (_prompt) t)))
      (let ((transient-mark-mode t))
        (forward-line 1) (push-mark (point) t t) (forward-line 2)   ; lines 2 and 3
        (diff-review-comment))
      (should (= 1 (length (diff-review--thread-overlays))))
      (let ((c (overlay-get (diff-review-test--thread-overlay) 'diff-review-comment)))
        (should (equal (gethash "path" c) "a.txt"))
        (should (equal (gethash "lines" c) [2 3]))
        (should (equal (gethash "blob" c)
                       (diff-review--in-review (plist-get (diff-review--file) :hash))))
        (should (equal (gethash "body" c) "Why?"))
        (should (and (gethash "id" c) (gethash "author" c) (gethash "at" c))))
      (goto-char (point-min)) (forward-line 3)   ; line 4, just under the thread
      (diff-review-reply)
      (diff-review-toggle-resolved)
      (let ((c (aref (gethash "comments" (diff-review-test--review-json repo)) 0)))
        (should (equal (gethash "body" (aref (gethash "replies" c) 0)) "Why?"))
        (should (eq (gethash "resolved" c) t)))
      (should (string-match-p "resolved"
                              (overlay-get (diff-review-test--thread-overlay) 'after-string)))
      (should (string-match-p "1 comment, 0 open"
                              (with-current-buffer diff-review--review (buffer-string))))
      (diff-review-delete-comment)
      (should (null (diff-review--thread-overlays)))
      (should (equal (gethash "comments" (diff-review-test--review-json repo)) [])))))

(ert-deftest diff-review-test-buffer-blob-ignores-git-warnings ()
  "A warning git prints while hashing a file buffer stays out of its blob."
  (diff-review-test--with-repo
    (diff-review-test--git "config" "core.autocrlf" "true")   ; LF text makes git warn
    (diff-review-test--at-a repo)
    (should (string-match-p "\\`[0-9a-f]\\{40\\}\\'" (diff-review--buffer-blob)))))

(ert-deftest diff-review-test-only-the-thread-at-point-is-open ()
  "A thread draws open while point is on its lines or just under, else as one line."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (diff-review--in-review
      (diff-review--add-comment "a.txt" '(2 . 2) nil "first line\nsecond line"))
    (let ((text (lambda () (overlay-get (diff-review-test--thread-overlay) 'after-string))))
      (goto-char (point-min)) (diff-review--track-threads)
      (should-not (string-match-p "second line" (funcall text)))
      (forward-line 1) (diff-review--track-threads)
      (should (string-match-p "second line" (funcall text)))
      (should (string-match-p "line 2" (funcall text)))
      (forward-line 1) (diff-review--track-threads)   ; line 3, under the thread
      (should (string-match-p "second line" (funcall text)))
      (forward-line 1) (diff-review--track-threads)
      (should-not (string-match-p "second line" (funcall text)))
      (diff-review-toggle-threads)
      (should (string-match-p "second line" (funcall text))))))

(ert-deftest diff-review-test-threads-on-the-same-lines-open-together ()
  "Two threads on one line both open at point, tint their lines, and r asks which."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (diff-review--in-review
      (diff-review--add-comment "a.txt" '(2 . 2) nil "one")
      (diff-review--add-comment "a.txt" '(2 . 3) nil "two"))
    (let ((threads (lambda ()
                     (seq-filter (lambda (o) (overlay-get o 'diff-review-comment))
                                 (overlays-in (point-min) (point-max))))))
      (goto-char (point-min)) (diff-review--track-threads)
      (should (seq-every-p (lambda (o) (null (overlay-get o 'face))) (funcall threads)))
      (forward-line 1) (diff-review--track-threads)
      (should (= 2 (seq-count (lambda (o) (overlay-get o 'diff-review-open)) (funcall threads))))
      (should (seq-every-p (lambda (o) (and (overlay-get o 'face)
                                            (string-match-p "reply" (overlay-get o 'after-string))))
                           (funcall threads)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt names &rest _) (seq-find (lambda (n) (string-search ": two" n)) names)))
                ((symbol-function 'read-string-from-buffer) (lambda (_p _s) "ok")))
        (diff-review-reply))
      (let ((c (seq-find (lambda (c) (equal (gethash "body" c) "two"))
                         (diff-review--in-review diff-review--comments))))
        (should (= 1 (length (gethash "replies" c))))))))

;;;; The JSON

(ert-deftest diff-review-test-toggle-raw ()
  "C-c C-c shows the file as its JSON in the same window, the review ended, and back."
  (diff-review-test--with-repo
    (let* ((review (diff-review-test--open repo))
           (window (selected-window)))
      (should (diff-review-test--sidebar window))
      (diff-review-toggle-raw)
      (should (eq (window-buffer window) review))
      (with-current-buffer review
        (should-not (derived-mode-p 'diff-review-mode))
        (should diff-review-raw-mode)
        (should-not buffer-read-only)
        (should-not (buffer-modified-p))
        (should (equal (buffer-string)
                       (with-temp-buffer
                         (insert-file-contents (expand-file-name "review.json" repo))
                         (buffer-string)))))
      (should-not (diff-review--sidebar-window window))
      (should-not (memq #'diff-review--follow window-buffer-change-functions))
      (diff-review-toggle-raw)
      (should (eq (window-buffer window) review))
      (with-current-buffer review
        (should (derived-mode-p 'diff-review-mode))
        (should-not diff-review-raw-mode))
      (diff-review--follow)
      (should (diff-review-test--sidebar window)))))

(ert-deftest diff-review-test-toggle-raw-keeps-broken-json ()
  "JSON that is no longer a review stays as it is, in the raw buffer."
  (diff-review-test--with-repo
    (let ((review (diff-review-test--open repo)))
      (diff-review-toggle-raw)
      (with-current-buffer review
        (goto-char (point-min))
        (insert "oops")
        (save-buffer)
        (should-error (diff-review-toggle-raw) :type 'user-error)
        (should diff-review-raw-mode)
        (should-not (derived-mode-p 'diff-review-mode))
        (should (string-prefix-p "oops" (buffer-string)))))))

(ert-deftest diff-review-test-revert-leaves-nothing-behind ()
  "A plain revert, which re-runs the major mode, takes the review off with it."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (diff-review--in-review (diff-review--add-comment "a.txt" '(2 . 2) nil "here"))
    (should (overlays-in (point-min) (point-max)))
    (revert-buffer t t)
    (should-not diff-review-file-mode)
    (should-not (overlays-in (point-min) (point-max)))
    (should-not (memq #'diff-review--track-threads post-command-hook))))

(ert-deftest diff-review-test-comment-names-the-buffer-s-file ()
  "A comment from a file that is not the one shown names its own file.
Redrawing after a write keeps each file's threads in that file."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (let ((a (window-buffer)))
      (diff-review--in-review (diff-review--open (diff-review--file-index "src/b.txt")))
      (with-current-buffer a
        (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_p _s) "from a")))
          (goto-char (point-min))
          (diff-review-comment))
        (should (equal (mapcar #'car (diff-review-test--threads)) '("from a")))
        (should (equal (gethash "path" (aref (diff-review--in-review diff-review--comments) 0))
                       "a.txt")))
      (with-current-buffer (window-buffer)   ; src/b.txt
        (should (null (diff-review--thread-overlays)))
        (should (string-match-p " 1/2 M src/b.txt" (diff-review--file-header)))))))

(ert-deftest diff-review-test-comment-on-unsaved-text ()
  "A comment's lines and blob describe the buffer's text, saved or not."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (goto-char (point-min))
    (insert "new\n")                    ; unsaved: a is on line 2 now
    (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_p _s) "on a")))
      (diff-review-comment))
    (set-buffer-modified-p nil)
    (let ((c (aref (diff-review--in-review diff-review--comments) 0)))
      (should (equal (gethash "lines" c) [2 2]))
      (should-not (equal (gethash "blob" c)
                         (plist-get (diff-review--this-file) :hash)))   ; not the saved file's
      (should (equal (mapcar #'cdr (diff-review-test--threads)) '((2 2 nil)))))))

(ert-deftest diff-review-test-thread-on-the-last-line ()
  "A comment on the empty line a file ends with hangs under the last line of text."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_p _s) "at the end")))
      (goto-char (point-max))
      (diff-review-comment))
    (let ((c (aref (diff-review--in-review diff-review--comments) 0)))
      (should (equal (gethash "lines" c) [5 5]))
      (should (equal (mapcar #'cdr (diff-review-test--threads)) '((4 4 nil)))))))

(ert-deftest diff-review-test-lines-count-the-whole-file ()
  "In a narrowed buffer a comment's lines, and its drawing, count from the file's top."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (narrow-to-region (diff-review--line-pos 3) (point-max))
    (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_p _s) "narrow")))
      (goto-char (point-min))
      (diff-review-comment))
    (should (equal (gethash "lines" (aref (diff-review--in-review diff-review--comments) 0))
                   [3 3]))
    (should (equal (mapcar #'cdr (diff-review-test--threads)) '((3 3 nil))))
    (widen)))

(ert-deftest diff-review-test-threads-that-read-alike-stay-apart ()
  "Two threads at point with the same author and opening line are offered apart."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (let (second offered)
      (diff-review--in-review
        (diff-review--add-comment "a.txt" '(2 . 2) nil "same\nfirst")
        (setq second (diff-review--add-comment "a.txt" '(2 . 2) nil "same\nsecond")))
      (goto-char (point-min)) (forward-line 1)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt names &rest _)
                   (setq offered names)
                   (seq-find (lambda (n) (string-search (gethash "id" second) n)) names)))
                ((symbol-function 'read-string-from-buffer) (lambda (_p _s) "to the second")))
        (diff-review-reply))
      (should (= 2 (length (seq-uniq offered))))
      (let ((c (diff-review--in-review (diff-review--comment (gethash "id" second)))))
        (should (= 1 (length (gethash "replies" c))))))))

(ert-deftest diff-review-test-thread-under-an-unterminated-last-line ()
  "A thread on the last line of a file with no final newline draws under it."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo "a\nX\nc\nD")
    (diff-review--in-review (diff-review--add-comment "a.txt" '(4 . 4) nil "last"))
    (should (string-prefix-p "\n" (overlay-get (diff-review-test--thread-overlay) 'after-string)))
    (goto-char (point-min))
    (diff-review--in-review (diff-review--add-comment "a.txt" '(1 . 1) nil "first"))
    (should-not (string-prefix-p "\n" (overlay-get (car (diff-review--thread-overlays))
                                                   'after-string)))))

(ert-deftest diff-review-test-thread-follows-its-lines ()
  "A thread written against an older blob maps its lines; one inside a change is outdated."
  (diff-review-test--with-repo
    ;; HEAD has a B c d; the worktree gets a line on top, and d changed.
    (diff-review-test--at-a repo "0\na\nB\nc\nD\n")
    (let ((old (diff-review--in-review (diff-review--git "rev-parse" "HEAD:a.txt"))))
      (diff-review--in-review
        (diff-review--add-comment "a.txt" '(2 . 2) old "on B")
        (diff-review--add-comment "a.txt" '(4 . 4) old "on d")
        (diff-review--add-comment "a.txt" '(5 . 5) nil "no blob")))
    (should (equal (sort (diff-review-test--threads) (lambda (a b) (string< (car a) (car b))))
                   '(("no blob" 5 5 nil) ("on B" 3 3 nil) ("on d" 4 4 t))))))

(ert-deftest diff-review-test-agent-comment-as-written ()
  "An agent's comment, with false and a key of its own, comes back as it went in."
  (diff-review-test--with-repo
    (diff-review-test--write
     "review.json"
     (concat "{\"format\": \"diff-review/1\", \"base\": \"main\", \"comments\": ["
             "{\"id\": \"x1\", \"path\": \"a.txt\", \"lines\": [4, 4], \"author\": \"agent\", "
             "\"at\": \"2026-11-06T10:00:00+13:00\", \"body\": \"hm\", \"severity\": \"nit\", "
             "\"resolved\": false}]}"))
    (diff-review-test--at-a repo)
    (should (equal (mapcar #'cdr (diff-review-test--threads)) '((4 4 nil))))
    (diff-review--in-review (diff-review--set-viewed (diff-review--file) t))   ; a write
    (let ((text (with-temp-buffer
                  (insert-file-contents (expand-file-name "review.json" repo))
                  (buffer-string))))
      (should (string-match-p "\"severity\": \"nit\"" text))
      (should (string-match-p "\"resolved\": null" text)))))

(ert-deftest diff-review-test-overview-lists-the-threads ()
  "The overview lists every thread, RET reaching its lines, in or outside the diff."
  (diff-review-test--with-repo
    (delete-other-windows)
    (diff-review-test--write "notes.md" "n1\nn2\n")   ; not in the diff
    (let ((review (diff-review-test--open repo)))
      (let ((c (diff-review--add-comment nil nil nil "Overall fine.\nSecond line.")))
        (puthash "replies" (vector (diff-review--message "claude" "Thanks.")) c)
        (puthash "comments" diff-review--comments diff-review--data))
      (diff-review--add-comment "src/b.txt" '(1 . 1) nil "b?")
      (diff-review--add-comment "notes.md" '(2 . 2) nil "outside")
      (should (string-match-p "3 comments, 3 open" (buffer-string)))
      (goto-char (point-min))
      (search-forward "\nComments\n")
      (should (looking-at "  review  "))
      (should (string-match-p "Second line\.\n.*claude.*\n.*Thanks\." (buffer-string)))
      (diff-review-open-at-point)             ; folds the review-wide thread
      (should (eq (window-buffer) review))
      (should (invisible-p (save-excursion (forward-line 1) (point))))
      (search-forward "  src/b.txt:1  ")
      (beginning-of-line)
      (diff-review-open-at-point)
      (should (diff-review-test--at "src/b.txt" 1))
      (should (with-current-buffer (window-buffer) (diff-review--thread-overlays)))
      (diff-review-overview)
      (with-current-buffer review
        (goto-char (point-min))
        (search-forward "  notes.md:2  ")
        (diff-review-open-at-point))
      (should (diff-review-test--at "notes.md" 2))   ; in the review, unchanged
      (with-current-buffer (window-buffer)
        (should diff-review-file-mode)
        (should (null diff-review--hunks))
        (should (equal (mapcar #'cdr (diff-review-test--threads)) '((2 2 nil)))))
      (with-current-buffer review
        (should (string-match-p "2 files changed" (buffer-string)))
        (should (string-match-p "^  notes.md" (buffer-string)))))))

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

(ert-deftest diff-review-test-walk-the-threads ()
  "N and P walk the threads, across files; src/b.txt comes first, directories first."
  (diff-review-test--with-repo
    (diff-review-test--at-a repo)
    (diff-review--in-review
      (diff-review--add-comment "a.txt" '(4 . 4) nil "one")
      (diff-review--add-comment "src/b.txt" '(1 . 1) nil "two"))
    (goto-char (point-min))
    (diff-review-next-comment)
    (should (diff-review-test--at "a.txt" 4))
    (with-current-buffer (window-buffer) (diff-review-previous-comment))
    (should (diff-review-test--at "src/b.txt" 1))
    (with-current-buffer (window-buffer) (diff-review-next-comment))
    (should (diff-review-test--at "a.txt" 4))
    (with-current-buffer (window-buffer) (diff-review-next-comment))
    (should (diff-review-test--at "a.txt" 4))))

(ert-deftest diff-review-test-focus-keeps-a-thread ()
  "Folding the unchanged lines leaves a thread and its context in view."
  (diff-review-test--with-repo
    (let ((lines (lambda (from) (mapconcat (lambda (i) (format "l%d\n" i)) (number-sequence from 30) ""))))
      (diff-review-test--write "long.txt" (funcall lines 1))
      (diff-review-test--git "add" ".")
      (diff-review-test--git "commit" "-q" "-m" "three")
      (diff-review-test--write "long.txt" (concat "L1\n" (funcall lines 2))))
    (delete-other-windows)
    (diff-review-test--open repo)
    (diff-review--add-comment "long.txt" '(20 . 20) nil "deep")
    (diff-review--open (seq-position diff-review--files "long.txt"
                                     (lambda (f p) (equal (plist-get f :path) p))))
    (diff-review-toggle-focus)
    (let ((hidden (lambda (line)
                    (let ((pos (diff-review--line-pos line)))
                      (seq-some (lambda (o) (and (overlay-get o 'display)
                                                 (<= (overlay-start o) pos) (> (overlay-end o) pos)))
                                diff-review--overlays)))))
      (should (funcall hidden 10))
      (should-not (funcall hidden 20))
      (should (funcall hidden 28)))))

;;;; A branch's review

(ert-deftest diff-review-test-branch-review-follows-the-branch ()
  "From main's clone the branch's review is under the common git dir, its
files the worktree's own; a commit on the branch is noticed, and a rescan follows it."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature")))
      (diff-review-test--commit-in wt "a.txt" "a\nB\nc\nd\nE\n" "feature one")
      (delete-other-windows)
      (diff-review-branch "feature")
      (diff-review--follow)
      (let ((review (current-buffer)) real)
        (should (diff-review-test--same-file-p
                 buffer-file-name (expand-file-name ".git/review/feature.json" repo)))
        (should (equal diff-review--head "feature"))
        (should (equal (mapcar (lambda (f) (plist-get f :path)) diff-review--files) '("a.txt")))
        (should (equal diff-review--tip (diff-review--git "rev-parse" "feature")))
        ;; The file is the worktree's: a real file in its tree, for xref and eglot.
        (diff-review--open 0)
        (setq real (window-buffer))
        (with-current-buffer real
          (should diff-review-file-mode)
          (should-not buffer-read-only)
          (should (diff-review-test--same-file-p buffer-file-name (expand-file-name "a.txt" wt))))
        (with-current-buffer review (diff-review--set-viewed (diff-review--file 0) t))
        ;; The branch moves: the overview says so when shown, and a rescan follows.
        (diff-review-test--commit-in wt "a.txt" "a\nB\nc\nd\nE\nf\n" "feature two")
        (diff-review-test--commit-in wt "src/b.txt" "w\n" "feature three")
        (diff-review-overview)
        (should-not (string-match-p "moved to" (buffer-string)))
        (diff-review--check-tip (selected-window))
        (should (string-match-p "feature moved to [0-9a-f]\\{7\\}," (buffer-string)))
        (should (string-match-p "rescan" (buffer-string)))
        ;; Until the rescan the review is of the tip it scanned: the worktree has
        ;; moved on, so the file comes from a throwaway of that tip, with its hunks.
        (diff-review--open 0)
        (with-current-buffer (window-buffer)
          (should buffer-read-only)
          (should (equal (buffer-string) "a\nB\nc\nd\nE\n"))
          (should (equal (mapcar (lambda (h) (plist-get h :line)) diff-review--hunks) '(5))))
        (with-current-buffer review (diff-review-refresh))
        (should (eq (window-buffer) real))        ; the worktree's file again
        (set-buffer review)
        (should-not diff-review--moved)
        (should-not (string-match-p "moved to" (buffer-string)))
        (should (equal diff-review--tip (diff-review--git "rev-parse" "feature")))
        (should (equal (mapcar (lambda (f) (plist-get f :path)) diff-review--files)
                       '("src/b.txt" "a.txt")))
        (should-not (diff-review--viewed-p (diff-review--file 1)))   ; a.txt changed again
        (with-current-buffer real              ; reread under the review, still a real file
          (should diff-review-file-mode)
          (should (equal (buffer-string) "a\nB\nc\nd\nE\nf\n")))
        ;; Unsaved edits in the worktree's buffer: the branch's blob shows, the edits stay.
        (with-current-buffer real (goto-char (point-max)) (insert "edit\n"))
        (with-current-buffer review (diff-review--open 1))
        (with-current-buffer (window-buffer)
          (should diff-review-file-mode)
          (should-not buffer-file-name)
          (should (equal (buffer-string) "a\nB\nc\nd\nE\nf")))   ; a blob, without its last newline
        (should-not (buffer-local-value 'diff-review-file-mode real))
        (should (buffer-modified-p real))
        (with-current-buffer real (revert-buffer t t))
        (with-current-buffer review (diff-review--open 1))
        (should (eq (window-buffer) real))
        ;; The file dirtied on disk: a rescan gives the window the blob instead.
        (with-temp-file (expand-file-name "a.txt" wt) (insert "dirty\n"))
        (with-current-buffer review (diff-review-refresh))
        (with-current-buffer (window-buffer)
          (should diff-review-file-mode)
          (should-not buffer-file-name)
          (should (equal (buffer-string) "a\nB\nc\nd\nE\nf")))
        (should-not (buffer-local-value 'diff-review-file-mode real))
        ;; The same file, with its marks, from inside the worktree.
        (with-current-buffer review (diff-review--set-viewed (diff-review--file 0) t))
        (let ((file buffer-file-name))
          (kill-buffer review)
          (let ((default-directory wt))
            (diff-review-branch "feature"))
          (should (diff-review-test--same-file-p buffer-file-name file))
          (should (diff-review--viewed-p (diff-review--file 0)))
          (should-not (diff-review--viewed-p (diff-review--file 1))))))))

(ert-deftest diff-review-test-branch-with-repositories ()
  "A nested repository a branch adds, and a submodule it removes, open no buffer."
  (diff-review-test--with-repo
    (dolist (name '("gone" "nested"))
      (let ((dir (expand-file-name (concat name "/") repo)))
        (make-directory dir)
        (let ((default-directory dir)) (diff-review-test--git "init" "-q"))
        (diff-review-test--commit-in dir "s.txt" name "one")))
    (diff-review-test--git "add" "gone")
    (diff-review-test--git "commit" "-q" "-m" "three")
    (diff-review-test--git "checkout" "-q" "-b" "feature")
    (diff-review-test--git "rm" "-q" "--cached" "gone")
    (diff-review-test--git "add" "nested" "a.txt")
    (diff-review-test--git "commit" "-q" "-m" "feature")
    (diff-review-test--git "checkout" "-q" "-f" "main")
    (delete-other-windows)
    (diff-review-branch "feature")
    (let ((review (current-buffer)))
      (should (equal (mapcar (lambda (f) (plist-get f :status)) diff-review--files)
                     '("M" "D" "A")))
      (dolist (i '(1 2))
        (should (string-match-p "is a repository"
                                (cadr (should-error (diff-review--open i) :type 'user-error))))
        (should (eq (window-buffer) review)))
      (diff-review--open 0)
      (should (equal (buffer-local-value 'diff-review--file-path (window-buffer)) "a.txt"))
      (set-buffer (window-buffer))
      (diff-review-next-hunk)           ; the last: there is no file after it to show
      (should (equal (buffer-local-value 'diff-review--file-path (window-buffer)) "a.txt")))))

(ert-deftest diff-review-test-branch-gone ()
  "A review of a deleted branch says so instead of failing."
  (diff-review-test--with-repo
    (diff-review-test--open repo ".git/review/x.json" "main" "no-such-branch")
    (should (string-match-p "commit under review is gone: git has no no-such-branch"
                            (buffer-string)))
    (should-not (string-match-p "No changes\\|\"format\"" (buffer-string)))
    (should (equal diff-review--files []))
    (should-error (diff-review-next-file) :type 'user-error)
    (should-error (diff-review-approve) :type 'user-error)))

(ert-deftest diff-review-test-branch-file-and-candidates ()
  "A slash in the branch makes folders; the picker offers the other worktrees' branches."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feat/x")) seen)
      (should (diff-review-test--same-file-p (diff-review--branch-file repo "feat/x")
                                             (expand-file-name ".git/review/feat/x.json" repo)))
      (let ((case-fold-search nil))      ; git's HEAD is read whatever the user's setting
        (should (plist-get (car (diff-review--worktrees repo)) :head)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _) (setq seen collection) (car collection))))
        (should (equal (diff-review--read-branch) "feat/x"))
        (should (equal seen '("feat/x")))
        (let ((default-directory wt))
          (should (equal (diff-review--read-branch) "main"))))
      (delete-other-windows)
      (diff-review-branch "feat/x")
      (should (file-exists-p (expand-file-name ".git/review/feat/x.json" repo)))
      (should (equal diff-review--head "feat/x"))
      (should (equal diff-review--head-name "feat/x")))))

(ert-deftest diff-review-test-branch-review-outlives-its-worktree ()
  "A review made from a worktree opens from main after the worktree is gone, marks kept."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature")))
      (diff-review-test--commit-in wt "a.txt" "a\nB\nc\nd\nE\n" "feature one")
      (delete-other-windows)
      (diff-review-find-file (diff-review--branch-file repo "feature") wt nil "feature")
      (diff-review--set-viewed (diff-review--file 0) t)
      (kill-buffer)                     ; the current buffer, and its default-directory, change
      (let ((default-directory repo))
        (diff-review-test--git "worktree" "remove" "--force" wt)
        (diff-review-branch "feature"))
      (should (diff-review-test--same-file-p diff-review--root repo))
      (should (diff-review--viewed-p (diff-review--file 0))))))

(defun diff-review-test--dwim (dir &optional picked pick)
  "Call `diff-review' in DIR, with PICK; the picker answers PICKED, or fails.
The review shows in the selected window.
Return the candidates the picker was offered, or nil when it was not asked."
  (let ((default-directory dir) offered)
    (save-current-buffer      ; the test's buffer stays, and its default-directory
     (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 (setq offered collection)
                 (or picked (error "Prompted")))))
       (diff-review pick)))
    (sort offered #'string<)))

(ert-deftest diff-review-test-dwim-in-a-worktree ()
  "From a feature worktree, its root or a folder in it, the branch's review
opens with no prompt, the file it already has kept as it is."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature"))
          (file (expand-file-name ".git/review/feature.json" repo)))
      (diff-review-test--commit-in wt "src/b.txt" "w\n" "feature one")
      (diff-review-test--write
       file (concat "{\"format\": \"diff-review/1\", \"root\": \"" repo "\","
                    " \"base\": \"main\", \"head\": \"feature\", \"viewed\": {},"
                    " \"comments\": [{\"id\": \"c1\", \"author\": \"t\", \"body\": \"Why?\"}],"
                    " \"verdict\": {\"state\": \"changes\", \"head\": \"x\"}}\n"))
      (dolist (dir (list wt (expand-file-name "src/" wt)))
        (delete-other-windows)
        (should-not (diff-review-test--dwim dir))
        (with-current-buffer (window-buffer)
          (should (derived-mode-p 'diff-review-mode))
          (should (diff-review-test--same-file-p buffer-file-name file))
          (should (equal diff-review--head "feature"))
          (should (equal (gethash "state" (gethash "verdict" diff-review--data)) "changes"))
          (should (equal (gethash "body" (aref (gethash "comments" diff-review--data) 0))
                         "Why?"))
          (kill-buffer))))))

(ert-deftest diff-review-test-dwim-on-the-base ()
  "On the base, or detached: the one other worktree's branch, a prompt among
several, an error with none; a prefix always prompts; outside git, an error."
  (diff-review-test--with-repo
    (let ((file (lambda (branch) (expand-file-name (concat ".git/review/" branch ".json") repo)))
          (wt (diff-review-test--worktree repo "wt" "-b" "feature")))
      (delete-other-windows)
      ;; No other worktree but the base's own: nothing to review, and no main.json.
      (let ((default-directory wt)) (diff-review-test--git "checkout" "-q" "--detach"))
      (should-error (diff-review-test--dwim repo) :type 'user-error)
      (should-not (file-exists-p (funcall file "main")))
      ;; One: it opens.
      (let ((default-directory wt)) (diff-review-test--git "checkout" "-q" "feature"))
      (should-not (diff-review-test--dwim repo))
      (should (diff-review-test--same-file-p (buffer-file-name (window-buffer)) (funcall file "feature")))
      (kill-buffer (window-buffer))
      ;; A prefix: the picker, even with one.
      (should (equal (diff-review-test--dwim repo "feature" t) '("feature")))
      (should (diff-review-test--same-file-p (buffer-file-name (window-buffer)) (funcall file "feature")))
      (kill-buffer (window-buffer))
      ;; A worktree on an unborn branch is not one to review.
      (let ((orphan (diff-review-test--worktree repo "orphan" "--detach")))
        (let ((default-directory orphan))
          (diff-review-test--git "checkout" "-q" "--orphan" "empty"))
        (should-not (diff-review-test--dwim repo))
        (kill-buffer (window-buffer))
        (diff-review-test--git "worktree" "remove" "--force" orphan))
      ;; Two: the picker, offering both.
      (diff-review-test--worktree repo "wt2" "-b" "other")
      (should (equal (diff-review-test--dwim repo "other") '("feature" "other")))
      (should (diff-review-test--same-file-p (buffer-file-name (window-buffer)) (funcall file "other")))
      (kill-buffer (window-buffer))
      ;; Detached, in a worktree: as on the base, the base's branch not counted,
      ;; though `diff-review-branch' offers it.
      (let ((detached (diff-review-test--worktree repo "detached" "--detach")))
        (should (equal (diff-review-test--dwim detached "feature") '("feature" "main" "other")))
        (kill-buffer (window-buffer))
        (let ((default-directory wt)) (diff-review-test--git "checkout" "-q" "--detach"))
        (should-not (diff-review-test--dwim detached))
        (should (diff-review-test--same-file-p (buffer-file-name (window-buffer)) (funcall file "other")))
        (kill-buffer (window-buffer)))
      (let ((outside (file-name-as-directory (make-temp-file "diff-review-nogit" t))))
        (unwind-protect (should-error (diff-review-test--dwim outside) :type 'user-error)
          (delete-directory outside t))))))

(ert-deftest diff-review-test-changed-throwaway-is-kept ()
  "A throwaway worktree with changes in it is not removed on quit."
  (diff-review-test--with-repo
    (diff-review-test--git "branch" "stale")
    (diff-review-test--git "commit" "-q" "-am" "three")
    (delete-other-windows)
    (diff-review-test--open repo "stale.json" "HEAD~2" "stale")
    (diff-review--open 1)
    (let* ((review (diff-review--review-buffer))
           (dir (buffer-local-value 'diff-review--worktree review))
           (edited (find-file-noselect (expand-file-name "src/b.txt" dir))))
      (with-current-buffer edited           ; unsaved edits, past the read-only
        (let ((inhibit-read-only t)) (insert "x")))
      (with-current-buffer review (diff-review-quit))
      (should (buffer-live-p edited))
      (should (file-directory-p dir))
      ;; Changes on disk keep it as well.
      (set-buffer-modified-p nil)
      (kill-buffer edited)
      (diff-review-test--open repo "stale2.json" "HEAD~2" "stale")
      (diff-review--open 1)
      (with-temp-file (expand-file-name "note.txt" dir) (insert "mine\n"))
      (diff-review-quit)
      (should (file-exists-p (expand-file-name "note.txt" dir))))))

(ert-deftest diff-review-test-symlink-is-a-revision-buffer ()
  "A tracked symlink shows its blob, the link, not the file it points at."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature")))
      (let ((default-directory wt))
        (make-symbolic-link "a.txt" "link")
        (diff-review-test--git "add" "link")
        (diff-review-test--git "commit" "-q" "-m" "a link"))
      (delete-other-windows)
      (diff-review-branch "feature")
      (should (equal (plist-get (diff-review--file 0) :path) "link"))
      (diff-review--open 0)
      (with-current-buffer (window-buffer)
        (should diff-review-file-mode)
        (should-not buffer-file-name)
        (should (equal (buffer-string) "a.txt"))))))

(ert-deftest diff-review-test-real-file-stays-with-its-review ()
  "Two reviews at one checked-out commit: the second does not take the first's buffer."
  (diff-review-test--with-repo
    (diff-review-test--git "commit" "-q" "-am" "three")   ; main clean, at HEAD
    (delete-other-windows)
    (let ((one (diff-review-test--open repo "one.json" "HEAD^" "HEAD")))
      (diff-review--open 1)
      (let ((real (window-buffer))
            (two (diff-review-test--open repo "two.json" "HEAD~2" "HEAD")))
        (should (buffer-file-name real))
        (diff-review--open 1)
        (with-current-buffer (window-buffer)
          (should-not (eq (current-buffer) real))
          (should-not buffer-file-name)
          (should (eq diff-review--review two)))
        (should (eq (buffer-local-value 'diff-review--review real) one))
        (with-current-buffer one (diff-review-quit))
        (with-current-buffer two (diff-review--open 1))   ; free now: the real file
        (should (eq (window-buffer) real))))))

(ert-deftest diff-review-test-revision-buffers-are-the-reviews-own ()
  "Two reviews of the same head name and path keep separate revision buffers."
  (diff-review-test--with-repo
    (delete-other-windows)
    (let ((one (diff-review-test--open repo "one.json" "HEAD^" "HEAD")))
      (diff-review--open 1)
      (let ((first (window-buffer))
            (two (diff-review-test--open repo "two.json" "HEAD^" "HEAD")))
        (diff-review--open 1)
        (should-not (eq (window-buffer) first))
        (should (eq (buffer-local-value 'diff-review--review first) one))
        (should (eq (buffer-local-value 'diff-review--review (window-buffer)) two))
        (with-current-buffer two (diff-review-quit))
        (should (buffer-live-p first))
        (with-current-buffer one (diff-review--open 1))
        (should (eq (window-buffer) first))))))

(ert-deftest diff-review-test-file-absent-from-a-clean-checkout ()
  "A file the matching worktree has not on disk, as a sparse checkout omits, is a blob."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature")))
      (diff-review-test--commit-in wt "a.txt" "a\nB\nc\nd\nE\n" "feature one")
      (let ((default-directory wt))
        (diff-review-test--git "update-index" "--skip-worktree" "a.txt")
        (delete-file "a.txt"))
      (delete-other-windows)
      (diff-review-branch "feature")
      (diff-review--open 0)
      (with-current-buffer (window-buffer)
        (should diff-review-file-mode)
        (should-not buffer-file-name)
        (should (equal (buffer-string) "a\nB\nc\nd\nE"))))))

(defun diff-review-test--worktree-entries (repo)
  "The paths `git worktree list' gives for REPO."
  (let ((default-directory repo))
    (mapcar (lambda (w) (plist-get w :path)) (diff-review--worktrees repo))))

(ert-deftest diff-review-test-throwaway-worktree ()
  "Commits no worktree has are checked out under review/worktrees, read-only;
a moved tip gets a new worktree, the old one going; the last goes on quit."
  (diff-review-test--with-repo
    (diff-review-test--git "branch" "stale")               ; at two
    (diff-review-test--git "commit" "-q" "-am" "three")    ; main moves on
    (delete-other-windows)
    (diff-review-test--open repo "stale.json" "HEAD~2" "stale")
    (let* ((review (current-buffer))
           (hash (diff-review--git "rev-parse" "stale"))
           (dir (expand-file-name (concat ".git/review/worktrees/" hash) repo))
           file)
      (should-not (file-directory-p dir))
      (diff-review--open 1)                                 ; a.txt, after src/b.txt
      (setq file (window-buffer))
      (should (diff-review-test--same-file-p (buffer-local-value 'diff-review--worktree review) dir))
      (should (seq-some (lambda (p) (diff-review-test--same-file-p p dir))
                        (diff-review-test--worktree-entries repo)))
      (with-current-buffer file
        (should diff-review-file-mode)
        (should buffer-read-only)
        (should (diff-review-test--same-file-p buffer-file-name (expand-file-name "a.txt" dir)))
        (should (equal (buffer-string) "a\nB\nc\nd\n")))
      (with-current-buffer review (diff-review--open 0))   ; the next file: the same worktree, read-only
      (with-current-buffer (window-buffer)
        (should buffer-read-only)
        (should (diff-review-test--same-file-p buffer-file-name (expand-file-name "src/b.txt" dir))))
      (with-current-buffer review (diff-review--open 1))
      (should (eq (window-buffer) file))
      ;; A second review of the commit gets no share of the worktree: blobs, and no removal.
      (let ((second (diff-review-test--open repo "second.json" "HEAD~2" "stale")))
        (diff-review--open 1)
        (with-current-buffer (window-buffer)
          (should diff-review-file-mode)
          (should-not buffer-file-name))
        (should-not (buffer-local-value 'diff-review--worktree second))
        (with-current-buffer second (diff-review-quit))
        (should (file-directory-p dir))
        (with-current-buffer review (diff-review--open 1))
        (should (eq (window-buffer) file)))
      ;; stale moves, by a commit in a worktree that then goes: still nobody has it.
      (let ((tmp (diff-review-test--worktree repo "tmp" "stale")))
        (diff-review-test--commit-in tmp "a.txt" "a\nB\nc\nd\nE\n" "stale two")
        (diff-review-test--git "worktree" "remove" tmp))
      (let ((other (find-file-noselect (expand-file-name "src/b.txt" dir))))   ; as xref would
        (should (buffer-local-value 'buffer-read-only other))
        (with-current-buffer review (diff-review-refresh))
        (should-not (buffer-live-p other)))   ; gone with the old commit's worktree
      (let* ((new (with-current-buffer review (diff-review--git "rev-parse" "stale")))
             (new-dir (expand-file-name (concat ".git/review/worktrees/" new) repo)))
        (should-not (equal new hash))
        (should (equal (buffer-local-value 'diff-review--tip review) new))
        (should-not (file-directory-p dir))
        (should (file-directory-p new-dir))
        (should-not (buffer-live-p file))
        (setq file (window-buffer))
        (with-current-buffer file
          (should diff-review-file-mode)
          (should buffer-read-only)
          (should (diff-review-test--same-file-p buffer-file-name (expand-file-name "a.txt" new-dir)))
          (should (equal (buffer-string) "a\nB\nc\nd\nE\n"))
          ;; Edited past the read-only, the file is shown as the commit has it.
          (setq buffer-read-only nil)
          (goto-char (point-max))
          (insert "edit\n"))
        (with-current-buffer review (diff-review--open 1))
        (with-current-buffer (window-buffer)
          (should-not buffer-file-name)
          (should (equal (buffer-string) "a\nB\nc\nd\nE")))
        (with-current-buffer file (revert-buffer t t))
        (with-current-buffer review (diff-review--open 1))
        (should (eq (window-buffer) file))
        (setq dir new-dir))
      (let ((other (find-file-noselect (expand-file-name "src/b.txt" dir))))   ; as xref would
        (should (buffer-local-value 'buffer-read-only other))
        (with-current-buffer review (diff-review-quit))
        (should-not (buffer-live-p file))
        (should-not (buffer-live-p other)))
      (should-not (file-directory-p dir))
      (should-not (seq-some (lambda (p) (string-match-p "review/worktrees" p))
                            (diff-review-test--worktree-entries repo))))))

(defun diff-review-test--dead-pid ()
  "The pid of a process that has exited."
  (let ((process (start-process "diff-review-test" nil "true")))
    (while (process-live-p process) (sleep-for 0.02))
    (process-id process)))

(ert-deftest diff-review-test-leftover-worktree-is-pruned ()
  "A throwaway worktree a killed Emacs left goes when the next review adds one;
one a running Emacs holds stays."
  (diff-review-test--with-repo
    (diff-review-test--git "branch" "stale")
    (diff-review-test--git "commit" "-q" "-am" "three")
    (diff-review-test--write "c.txt" "c\n")
    (diff-review-test--git "add" "c.txt")
    (diff-review-test--git "commit" "-q" "-m" "four")
    (delete-other-windows)
    (diff-review-test--open repo "stale.json" "HEAD~3" "stale")
    (let* ((review (current-buffer))
           (old (expand-file-name (concat ".git/review/worktrees/" (diff-review--git "rev-parse" "stale"))
                                  repo))
           (new (expand-file-name (concat ".git/review/worktrees/" (diff-review--git "rev-parse" "HEAD~1"))
                                  repo)))
      (let ((dead (diff-review-test--dead-pid)))
        (cl-letf (((symbol-function 'emacs-pid) (lambda () dead)))   ; an Emacs that is gone
          (diff-review--open 1))
        (should (file-directory-p old))
        (should (equal (plist-get (seq-find (lambda (w) (diff-review-test--same-file-p (plist-get w :path) old))
                                            (diff-review--worktrees repo))
                                  :locked)
                       (format "diff-review %d" dead))))
      (with-current-buffer review               ; Emacs dies: no close runs
        (remove-hook 'kill-buffer-hook #'diff-review--close t)
        (kill-buffer))
      (remove-hook 'window-buffer-change-functions #'diff-review--follow)
      (should (file-directory-p old))
      (diff-review-test--open repo "mid.json" "HEAD~3" "HEAD~1")
      (diff-review--open 1)
      (should-not (file-directory-p old))
      (should (file-directory-p new))
      (let ((entries (diff-review-test--worktree-entries repo)))
        (should (seq-some (lambda (p) (diff-review-test--same-file-p p new)) entries))
        (should-not (seq-some (lambda (p) (diff-review-test--same-file-p p old)) entries)))
      ;; Another review needing a throwaway leaves this Emacs's in place.
      (diff-review-test--open repo "again.json" "HEAD~3" "stale")
      (diff-review--open 1)
      (should (file-directory-p old))
      (should (file-directory-p new)))))

;;;; The verdict

(defun diff-review-test--verdict (review)
  "The verdict in REVIEW's file on disk, as an alist."
  (with-temp-buffer
    (insert-file-contents (buffer-file-name review))
    (alist-get 'verdict (json-parse-string (buffer-string) :object-type 'alist))))

(ert-deftest diff-review-test-verdict-turns ()
  "Approve, a commit on the branch, request changes: the three turns, in the
file, the overview, the sidebar's and the file's headers."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature"))
          (diff-review-author "rev"))
      (diff-review-test--commit-in wt "a.txt" "a\nB\nc\nd\nE\n" "feature one")
      (delete-other-windows)
      (diff-review-branch "feature")
      (diff-review--follow)
      (let ((review (current-buffer))
            (summary (lambda (review)
                       (with-current-buffer review
                         (substring-no-properties (diff-review--summary)))))
            (header (lambda ()
                      (with-current-buffer (window-buffer)
                        (substring-no-properties (diff-review--file-header))))))
        (should (eq (diff-review--turn) 'reviewer))
        (should-not (string-match-p "approved\\|changes" (funcall summary review)))
        ;; Approved at the tip: the merge's turn.
        (execute-kbd-macro "A")
        (let ((verdict (diff-review-test--verdict review)))
          (should (equal (alist-get 'state verdict) "approved"))
          (should (equal (alist-get 'head verdict) (diff-review--git "rev-parse" "feature")))
          (should (equal (alist-get 'by verdict) "rev"))
          (should (alist-get 'at verdict)))
        (should (eq (diff-review--turn) 'merge))
        (should (string-match-p "approved" (buffer-string)))
        (should (string-match-p "approved\\'" (with-current-buffer diff-review--sidebar
                                                (substring-no-properties
                                                 (diff-review-sidebar--header)))))
        (diff-review--open 0)
        (should (string-match-p "approved" (funcall header)))
        ;; A commit on the branch: the reviewer's turn, noticed before the rescan.
        (diff-review-test--commit-in wt "a.txt" "a\nB\nc\nd\nE\nf\n" "feature two")
        (diff-review-overview)
        (diff-review--check-tip (selected-window))
        (should (eq (diff-review--turn) 'reviewer))
        (should (string-match-p "approved, stale" (funcall summary review)))
        (diff-review-refresh)
        (should (eq (diff-review--turn) 'reviewer))
        (diff-review--open 0)
        (should (string-match-p "approved, stale" (funcall header)))
        ;; Changes at the new tip: the author's turn.
        (diff-review-overview)
        (execute-kbd-macro "C")
        (should (equal (alist-get 'state (diff-review-test--verdict review)) "changes"))
        (should (equal (alist-get 'head (diff-review-test--verdict review))
                       (diff-review--git "rev-parse" "feature")))
        (should (eq (diff-review--turn) 'author))
        (diff-review--open 0)
        (should (string-match-p "changes requested" (funcall header)))
        (should-not (string-match-p "stale" (funcall header)))))))

(defun diff-review-test--capture (&optional previous)
  "Commit the worktree of `default-directory' on no branch, after PREVIOUS; its hash."
  (diff-review--capture default-directory
                        (diff-review--git-at default-directory "rev-parse" "HEAD") previous))

(ert-deftest diff-review-test-captured-worktree-does-not-drift ()
  "A review of a captured worktree keeps its files, marks, threads and verdict.
Through edits, a commit and a reopening; a ref, on no branch, keeps the
commit reachable, so git does not collect it."
  (diff-review-test--with-repo
    (diff-review-test--write "new.txt" "n\n")
    (diff-review-test--write "ita.txt" "i\n")
    (diff-review-test--git "add" "-N" "ita.txt")
    (diff-review-test--git "add" "src/b.txt")
    (let* ((git (lambda (&rest args) (apply #'diff-review--git-at repo args)))
           (state (lambda () (list (funcall git "status" "--porcelain")
                                   (funcall git "ls-files" "--stage")
                                   (funcall git "rev-parse" "HEAD"))))
           (before (funcall state))
           (base (funcall git "rev-parse" "HEAD"))
           (tip (diff-review-test--capture))
           (name ".git/review/snapshot.json")
           (reachable (lambda (from) (member tip (split-string (funcall git "rev-list" from)))))
           (check
            (lambda ()
              (should (equal (list diff-review--base diff-review--tip) (list base tip)))
              (should (equal (sort (mapcar (lambda (f) (plist-get f :path)) diff-review--files)
                                   #'string<)
                             '("a.txt" "ita.txt" "new.txt" "src/b.txt")))
              (should (diff-review--viewed-p
                       (diff-review--file (diff-review--file-index "new.txt"))))
              (should (eq (diff-review--turn) 'merge))
              (let ((comment (aref diff-review--comments 0)))
                (diff-review--open (diff-review--file-index "a.txt"))
                (should buffer-read-only)
                (should (equal (buffer-string) "a\nB\nc\nd\ne\n"))
                (should (equal (diff-review--thread-lines comment (diff-review--buffer-blob))
                               '(5 5 nil)))   ; and not outdated
                (diff-review-overview)))))
      (should (equal (funcall state) before))
      (should-not (funcall reachable "--all"))
      (diff-review-test--git "update-ref" (concat "refs/diff-review/snapshots/" tip) tip)
      (should (funcall reachable "--all"))
      (should-not (funcall reachable "--branches"))
      (diff-review-test--open repo name base tip)
      (diff-review--set-viewed (diff-review--file (diff-review--file-index "new.txt")) t)
      (diff-review--add-comment "a.txt" '(5 . 5)
                                (funcall git "rev-parse" (concat tip ":a.txt")) "Why?")
      (diff-review--set-verdict "approved")
      (funcall check)
      (diff-review-test--commit-in repo "a.txt" "rewritten\n" "three")
      (diff-review-test--commit-in repo "new.txt" "rewritten\n" "four")
      (diff-review-refresh)
      (funcall check)
      (diff-review-quit)
      (diff-review-test--open repo name)
      (funcall check))))

(ert-deftest diff-review-test-recapture-carries-the-review ()
  "A review of a ref moved to a second capture goes on, as a branch's does.
Nothing moves until the ref does.  Then the threads follow their lines or
read outdated, a file that is gone keeps its thread, the marks clear on
the changed files alone, and the verdict is stale."
  (diff-review-test--with-repo
    (diff-review-test--write "new.txt" "n\n")
    (let* ((git (lambda (&rest args) (apply #'diff-review--git-at repo args)))
           (ref "refs/diff-review/snapshots/main")
           (base (funcall git "rev-parse" "HEAD"))
           (first (diff-review-test--capture))
           (file (lambda (path) (diff-review--file (diff-review--file-index path))))
           (thread (lambda (i)
                     (let ((comment (aref diff-review--comments i)))
                       (diff-review--open (diff-review--file-index (gethash "path" comment)))
                       (prog1 (diff-review--thread-lines comment (diff-review--buffer-blob))
                         (diff-review-overview))))))
      (diff-review-test--git "update-ref" ref first)
      (diff-review-test--open repo ".git/review/snapshot.json" base ref)
      (dolist (at '(("a.txt" 5 . 5) ("src/b.txt" 1 . 1) ("new.txt" 1 . 1)))
        (diff-review--add-comment (car at) (cdr at)
                                  (funcall git "rev-parse" (concat first ":" (car at))) "Why?"))
      (diff-review--set-viewed (funcall file "a.txt") t)
      (diff-review--set-viewed (funcall file "src/b.txt") t)
      (diff-review--set-verdict "changes")
      ;; The author's round: a line above one thread, another's line changed, a file gone.
      (let ((default-directory repo))
        (diff-review-test--write "a.txt" "top\na\nB\nc\nd\ne\n")
        (delete-file "new.txt")
        (diff-review-refresh)
        (should (equal diff-review--tip first))
        (should (equal (funcall thread 0) '(5 5 nil)))
        (should (eq (diff-review--turn) 'author))
        (diff-review-test--write "src/b.txt" "fixed\n")
        (let ((second (diff-review-test--capture first)))
          (diff-review-test--git "update-ref" ref second first)
          (diff-review-refresh)
          (should (equal (list diff-review--base diff-review--tip) (list base second)))))
      (should (equal (funcall thread 0) '(6 6 nil)))
      (should (nth 2 (funcall thread 1)))
      (should-not (diff-review--file-index "new.txt"))
      (should (= (diff-review--open-count diff-review--comments) 3))
      (should-not (diff-review--viewed-p (funcall file "a.txt")))
      (should (eq (diff-review--turn) 'reviewer))
      (should (member first (split-string (funcall git "rev-list" ref)))))))

(ert-deftest diff-review-test-verdict-written-beside ()
  "An agent's verdict shows after the reread, and Emacs's own keeps its keys."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature")))
      (diff-review-test--commit-in wt "a.txt" "a\nB\nc\nd\nE\n" "feature one")
      (delete-other-windows)
      (diff-review-branch "feature")
      (let* ((review (current-buffer))
             (data (with-temp-buffer
                     (insert-file-contents (buffer-file-name review))
                     (json-parse-string (buffer-string)))))
        (puthash "verdict" (map-into `(("state" . "changes")
                                       ("head" . ,(diff-review--git "rev-parse" "feature"))
                                       ("by" . "agent") ("at" . "2026-11-07T10:02:00+13:00")
                                       ("round" . 2))
                                     '(hash-table :test equal))
                 data)
        (with-temp-file (buffer-file-name review) (insert (json-serialize data)))
        (revert-buffer)                 ; as auto-revert does
        (should (eq (diff-review--turn) 'author))
        (should (string-match-p "changes requested" (buffer-string)))
        (diff-review-approve)
        (let ((verdict (diff-review-test--verdict review)))
          (should (equal (alist-get 'state verdict) "approved"))
          (should (equal (alist-get 'round verdict) 2)))))))

(ert-deftest diff-review-test-verdict-needs-a-commit ()
  "A review of the worktree has no commit to give a verdict on."
  (diff-review-test--with-repo
    (diff-review-test--open repo)
    (should-error (diff-review-approve) :type 'user-error)
    (should-not (diff-review-test--verdict (current-buffer)))))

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

;;;; Snapshots

(defun diff-review-test--in (dir fn)
  "Call FN with DIR as the folder it runs in, then go to the buffer the window shows.
Returns the last message."
  (let (said)
    (with-temp-buffer                   ; `default-directory' is each buffer's own
      (setq default-directory dir)
      (ert-with-message-capture messages
        (funcall fn)
        (setq said (car (last (split-string (string-trim messages) "\n"))))))
    (set-buffer (window-buffer))
    said))

(defun diff-review-test--snapshot (dir)
  "Take a snapshot from DIR and show its review; the closing message."
  (diff-review-test--in dir #'diff-review-snapshot))

(defun diff-review-test--pick (dir command regexp)
  "Call COMMAND in DIR, picking the snapshot matching REGEXP: the ones offered."
  (let (offered)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt names &rest _)
                 (setq offered names)
                 (seq-find (lambda (name) (string-match-p regexp name)) names))))
      (diff-review-test--in dir command))
    offered))

(defun diff-review-test--reopen (dir regexp)
  "Reopen from DIR the snapshot matching REGEXP: the ones offered."
  (diff-review-test--pick dir (lambda () (diff-review-snapshot t)) regexp))

(defun diff-review-test--delete-snapshot (dir regexp answer)
  "Delete from DIR the snapshot matching REGEXP if ANSWER: the ones offered."
  (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) answer)))
    (diff-review-test--pick dir #'diff-review-snapshot-delete regexp)))

(defmacro diff-review-test--typing (keys &rest body)
  "Run BODY with KEYS, a list, the answers to its questions."
  (declare (indent 1))
  `(let ((unread-command-events ,keys)
         (use-dialog-box nil)           ; what batch Emacs would ask with
         (y-or-n-p-use-read-key t))
     (prog1 (progn ,@body)
       (should-not unread-command-events))))

(defun diff-review-test--state (dir)
  "What a snapshot of DIR must leave alone."
  (mapcar (lambda (args) (apply #'diff-review--git-at dir args))
          '(("rev-parse" "HEAD") ("for-each-ref" "refs/heads") ("ls-files" "--stage" "--debug")
            ("--no-optional-locks" "status" "--porcelain" "--ignored") ("stash" "list"))))

(defun diff-review-test--snapshot-refs (repo)
  "The snapshots' refs of REPO, without their prefix."
  (mapcar (lambda (ref) (string-remove-prefix "refs/diff-review/snapshots/" ref))
          (split-string (diff-review--git-at repo "for-each-ref" "--format=%(refname)"
                                             "refs/diff-review/")
                        "\n" t)))

(defun diff-review-test--snapshot-files (repo)
  "The snapshots' review files of REPO, relative to their folder."
  (let ((dir (expand-file-name ".git/review/snapshots/" repo)))
    (and (file-directory-p dir)
         (mapcar (lambda (file) (file-relative-name file dir))
                 (directory-files-recursively dir "")))))

(defun diff-review-test--head (dir) (diff-review--git-at dir "rev-parse" "HEAD"))

(defun diff-review-test--statuses ()
  "The files of this review as (PATH . STATUS)."
  (mapcar (lambda (f) (cons (plist-get f :path) (plist-get f :status))) diff-review--files))

(defun diff-review-test--open-path (path)
  "Show PATH of this review and make its buffer current."
  (diff-review--in-review (diff-review--open (diff-review--file-index path)))
  (set-buffer (window-buffer)))

(ert-deftest diff-review-test-snapshot-takes-every-change ()
  "All that git would commit is in it, ignored files are not, and the rest stays.
From a subdirectory, and from a linked worktree."
  (diff-review-test--with-repo
    (dolist (name '("gone" "moved" "same" "staged" "sub/kept"))
      (diff-review-test--write (concat name ".txt") (concat name "\nand\nmore\n")))
    (diff-review-test--write ".gitignore" "*.log\n")
    (diff-review-test--git "add" ".")
    (diff-review-test--git "commit" "-q" "-m" "three")
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature")))
      (dolist (dir (list repo wt))
        (let ((default-directory dir))
          (diff-review-test--write "a.txt" "unstaged\n")
          (diff-review-test--write "staged.txt" "staged now\n")
          (diff-review-test--git "add" "staged.txt")
          (diff-review-test--write "staged.txt" "and changed again\n")
          (delete-file "gone.txt")
          (diff-review-test--git "mv" "moved.txt" "sub/moved.txt")
          (diff-review-test--write "sub/new file.txt" "untracked\n")
          (diff-review-test--write "ita.txt" "intent\n")
          (diff-review-test--git "add" "-N" "ita.txt")
          (diff-review-test--write "x.log" "ignored\n")
          ;; As long as what is staged, in the same second: git reads it again
          ;; because the index is no newer, which a copy has to say too.
          (diff-review-test--write "same.txt" "1234\n")
          (diff-review-test--git "add" "same.txt")
          (diff-review-test--write "same.txt" "5678\n"))
        (sleep-for 1.1)
        (let ((before (diff-review-test--state dir))
              (base (diff-review-test--head dir))
              (branch (if (equal dir repo) "main" "feature")))
          (should (equal (diff-review-test--snapshot (expand-file-name "sub/" dir))
                         (format "Captured the %s snapshot" branch)))
          (should (equal (diff-review-test--state dir) before))
          (should (equal (diff-review-test--statuses)
                         '(("sub/moved.txt" . "R") ("sub/new file.txt" . "A")
                           ("a.txt" . "M") ("gone.txt" . "D") ("ita.txt" . "A")
                           ("same.txt" . "M") ("staged.txt" . "M"))))
          (should (equal (diff-review--git "show" (concat diff-review--tip ":same.txt")) "5678"))
          (should (equal (diff-review--git "show" (concat diff-review--tip ":staged.txt"))
                         "and changed again"))
          (should (diff-review-test--same-file-p diff-review--root dir))
          (should (equal (gethash "base" diff-review--data) base))
          (should (equal (gethash "head" diff-review--data)
                         (format "refs/diff-review/snapshots/%s/%s" branch base)))
          (should (diff-review-test--same-file-p
                   buffer-file-name
                   (format "%s.git/review/snapshots/%s/%s.json" repo branch base)))
          (should (equal (diff-review--git "branch" "--contains" diff-review--tip) "")))))))

(ert-deftest diff-review-test-snapshot-does-not-drift ()
  "Edits, a commit, a rescan and a reopening change nothing in the review."
  (diff-review-test--with-repo
    (diff-review-test--snapshot repo)
    (let* ((tip diff-review--tip)
           (base diff-review--base)
           (check (lambda ()
                    (should (equal (list diff-review--base diff-review--tip) (list base tip)))
                    (should (equal (diff-review-test--statuses)
                                   '(("src/b.txt" . "M") ("a.txt" . "M"))))
                    (diff-review-test--open-path "a.txt")
                    (should buffer-read-only)
                    (should (equal (buffer-string) "a\nB\nc\nd\ne\n"))
                    (diff-review-overview)
                    (set-buffer (window-buffer)))))
      (funcall check)
      (diff-review-test--commit-in repo "a.txt" "rewritten\n" "three")
      (diff-review-test--write (expand-file-name "src/b.txt" repo) "again\n")
      (funcall check)
      (diff-review-refresh)
      (funcall check)
      (diff-review-quit)
      (diff-review-test--reopen repo "main")
      (funcall check))))

(ert-deftest diff-review-test-snapshot-again ()
  "A second capture carries the open review on, run from any part of it.
One after a commit starts a new review and leaves the older one alone."
  (diff-review-test--with-repo
    (diff-review-test--write "new.txt" "n\n")
    (delete-other-windows)
    (switch-to-buffer "*scratch*")
    (diff-review-test--snapshot repo)
    (diff-review--follow)
    (let* ((review (current-buffer))
           (base diff-review--base)
           (first diff-review--tip)
           (last first)
           (write (lambda (path text)
                    (diff-review-test--write (expand-file-name path repo) text)))
           (thread (lambda (i)
                     (with-current-buffer review
                       (let ((comment (aref diff-review--comments i)))
                         (with-current-buffer
                             (diff-review--open
                              (diff-review--file-index (gethash "path" comment)))
                           (diff-review--thread-lines comment (diff-review--buffer-blob)))))))
           (again (lambda ()            ; where the user is, in the selected window
                    (set-buffer (window-buffer))
                    (diff-review-snapshot)
                    (should (eq (window-buffer) review))
                    (set-buffer review)
                    (should (equal diff-review--base base))
                    (should-not (equal diff-review--tip last))
                    (should (equal (diff-review--git "rev-parse" (concat diff-review--tip "^1")
                                                     (concat diff-review--tip "^2"))
                                   (concat base "\n" last)))
                    (setq last diff-review--tip))))
      (dolist (at '(("a.txt" 5 . 5) ("src/b.txt" 1 . 1)))
        (diff-review--add-comment (car at) (cdr at)
                                  (diff-review--git "rev-parse" (concat first ":" (car at)))
                                  "Why?"))
      (dolist (path '("a.txt" "src/b.txt" "new.txt"))
        (diff-review--set-viewed (diff-review--file (diff-review--file-index path)) t))
      (diff-review--set-verdict "changes")
      ;; The files move on, and the review with them only when asked to.
      (funcall write "a.txt" "top\na\nB\nc\nd\ne\n")
      (funcall write "src/b.txt" "fixed\n")
      (diff-review-refresh)
      (should (equal diff-review--tip first))
      (should (eq (diff-review--turn) 'author))
      ;; From the overview.
      (funcall again)
      (should (eq (diff-review--turn) 'reviewer))
      (should (string-match-p "changes requested, stale" (buffer-string)))
      (should (equal (seq-filter (lambda (f) (diff-review--viewed-p f)) diff-review--files)
                     (list (diff-review--file (diff-review--file-index "new.txt")))))
      (should (equal (funcall thread 0) '(6 6 nil)))
      (should (nth 2 (funcall thread 1)))
      ;; From one of its files, in the throwaway worktree, which gives way to a new one.
      (should (file-in-directory-p (buffer-file-name (window-buffer))
                                   (expand-file-name ".git/review/worktrees/" repo)))
      (funcall write "src/b.txt" "fixed again\n")
      (funcall again)
      (diff-review-test--open-path "src/b.txt")
      (should (equal (buffer-string) "fixed again\n"))
      ;; From a file there that the review did not open, as xref would.
      (find-file (expand-file-name "new.txt" (file-name-directory
                                              (directory-file-name default-directory))))
      (should-not diff-review-file-mode)
      (funcall write "src/b.txt" "three\n")
      (funcall again)
      ;; From its sidebar.
      (diff-review--follow)
      (funcall write "src/b.txt" "four\n")
      (select-window (diff-review-test--sidebar (selected-window)))
      (funcall again)
      ;; With nothing changed since.
      (should (equal (diff-review-test--in repo #'diff-review-snapshot)
                     "Nothing changed since the last capture"))
      (should (equal diff-review--tip last))
      (should (= (length diff-review--comments) 2))
      ;; Every blob a comment names is kept.
      (should (member first (split-string (diff-review--git "rev-list" diff-review--head))))
      (let ((file buffer-file-name)
            (json (lambda (file) (with-temp-buffer (insert-file-contents file) (buffer-string))))
            kept)
        (setq kept (funcall json file))
        (diff-review-test--commit-in repo "a.txt" "committed\n" "three")
        (should (string-match-p
                 (format "\\`Captured the main snapshot; an older snapshot is kept: main  [-0-9]+ [0-9:]+  %s\\'"
                         (substring base 0 10))
                 (diff-review-test--snapshot repo)))
        (should-not (eq (current-buffer) review))
        (should (equal diff-review--base (diff-review-test--head repo)))
        (should (equal (diff-review-test--statuses) '(("src/b.txt" . "M") ("new.txt" . "A"))))
        (should (equal diff-review--comments []))
        (should (equal (diff-review--git "rev-parse" (concat "refs/diff-review/snapshots/main/" base))
                       last))
        (should (equal (funcall json file) kept)))
      ;; Ending both gives the window what it showed before them.
      (diff-review-quit)
      (should (eq (window-buffer) review))
      (with-current-buffer review (diff-review-quit))
      (should (equal (buffer-name (window-buffer)) "*scratch*")))
    (should (= (length (diff-review--worktrees repo)) 1))))

(ert-deftest diff-review-test-snapshot-in-an-open-review-elsewhere ()
  "Captured from the worktree, the review open in another window moves too."
  (diff-review-test--with-repo
    (delete-other-windows)
    (diff-review-test--snapshot repo)
    (let ((review (current-buffer)))
      (diff-review-test--open-path "src/b.txt")
      (split-window-right)
      (other-window 1)
      (find-file (expand-file-name "a.txt" repo))
      ;; An agent's write not reread yet: no question about it.
      (with-temp-file (buffer-file-name review)
        (insert-file-contents (buffer-file-name review))
        (set-file-times (buffer-file-name review) (time-add nil 5)))
      (diff-review-test--write (expand-file-name "src/b.txt" repo) "two\n")
      (diff-review-test--snapshot repo)
      (should (eq (window-buffer) review))
      (other-window 1)
      (should (equal (with-current-buffer (window-buffer) (buffer-string)) "two\n")))))

(ert-deftest diff-review-test-snapshots-of-worktrees-do-not-mix ()
  "Each worktree has its own: linked, detached in a folder with a space, and
detached in a folder named as another worktree's branch."
  (diff-review-test--with-repo
    (let* ((base (diff-review-test--head repo))
           (dirs (list repo
                       (diff-review-test--worktree repo "wt" "-b" "feature")
                       (diff-review-test--worktree repo "d/my folder" "--detach")
                       (diff-review-test--worktree repo "d/feature" "--detach")))
           reviews)
      (dolist (dir dirs)
        (diff-review-test--write (expand-file-name "own.txt" dir) dir)
        (push (progn (diff-review-test--snapshot dir) (current-buffer)) reviews))
      (should (= (length (seq-uniq reviews)) 4))
      (should (equal (sort (diff-review-test--snapshot-refs repo) #'string<)
                     (mapcar (lambda (name) (concat name "/" base))
                             '("HEAD/feature" "HEAD/my-folder" "feature" "main"))))
      (should (equal (sort (diff-review-test--snapshot-files repo) #'string<)
                     (mapcar (lambda (name) (concat name "/" base ".json"))
                             '("HEAD/feature" "HEAD/my-folder" "feature" "main"))))
      (cl-loop for review in (reverse reviews)
               for dir in dirs
               for name in '("main snapshot" "feature snapshot"
                             "detached snapshot" "detached snapshot")
               do (with-current-buffer review
                    (should (diff-review-test--same-file-p diff-review--root dir))
                    ;; Two of a name are told apart as `uniquify-buffer-name-style' has it.
                    (should (string-match-p (format "\\`%s\\(<[^>]+>\\)?\\'" name) (buffer-name)))
                    (should (equal (diff-review--git "show" (concat diff-review--tip ":own.txt"))
                                   dir))))
      ;; The main worktree, detached itself, and a branch a tag shares its name with.
      (diff-review-test--git "tag" "feature")
      (diff-review-test--snapshot (nth 1 dirs))
      (should (eq (current-buffer) (nth 2 reviews)))
      (let ((default-directory repo)) (diff-review-test--git "checkout" "-q" "--detach"))
      (diff-review-test--snapshot repo)
      (should (equal diff-review--head (concat "refs/diff-review/snapshots/HEAD/" base))))))

(ert-deftest diff-review-test-snapshot-needs-no-identity ()
  (diff-review-test--with-repo
    (diff-review-test--git "config" "user.useConfigOnly" "true")
    (let ((process-environment (append '("GIT_CONFIG_GLOBAL=/dev/null" "GIT_CONFIG_NOSYSTEM=1")
                                       process-environment)))
      (should-error (diff-review--git-at repo "commit-tree" "HEAD^{tree}" "-m" "x"))
      (diff-review-test--snapshot repo)
      (should (equal (diff-review--git "log" "-1" "--format=%an %cn" diff-review--tip)
                     "diff-review diff-review")))))

(ert-deftest diff-review-test-snapshot-offers-to-save ()
  "The worktree's buffers alone; a no captures the disk and is named."
  (diff-review-test--with-repo
    (diff-review-test--write ".gitignore" "*.log\n")
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature"))
          (nested (expand-file-name "nested/" repo))
          (edit (lambda (file)
                  (with-current-buffer (find-file-noselect file)
                    (goto-char (point-max))
                    (insert "unsaved\n"))))
          asked)
      (make-directory nested)
      (let ((default-directory nested)) (diff-review-test--git "init" "-q"))
      (diff-review-test--commit-in nested "in.txt" "in\n" "one")
      (dolist (file (list (expand-file-name "a.txt" repo) (expand-file-name "src/b.txt" repo)
                          (expand-file-name "x.log" repo) (expand-file-name "in.txt" nested)
                          (expand-file-name "a.txt" wt)))
        (funcall edit file))
      (diff-review-test--write "#a.txt#" "auto-saved\n")
      (cl-letf* ((ask (symbol-function 'map-y-or-n-p))
                 ((symbol-function 'map-y-or-n-p)
                  (lambda (prompter actor list &rest rest)
                    (setq asked (mapcar #'buffer-file-name list))
                    (apply ask prompter actor list rest))))
        (let* ((said (diff-review-test--typing (list ?y ?n) (diff-review-test--snapshot repo)))
               (saved (if (string-suffix-p "a.txt" (car asked)) "a.txt" "src/b.txt"))
               (left (if (equal saved "a.txt") "src/b.txt" "a.txt"))
               (has (lambda (path)
                      (string-suffix-p "\nunsaved"
                                       (diff-review--git "show" (concat diff-review--tip ":" path))))))
          (should (equal (sort (mapcar (lambda (f) (file-relative-name (file-truename f)
                                                                       (file-truename repo)))
                                       asked)
                               #'string<)
                         '("a.txt" "src/b.txt")))
          (should (equal said (format "Captured the main snapshot; without the unsaved edits in %s; \
without the contents of the repositories nested" left)))
          (should (funcall has saved))
          (should-not (funcall has left))
          ;; Nor the unsaved text by its auto-save, nor the lock beside the file.
          (should (file-symlink-p (expand-file-name (concat (file-name-directory left) ".#"
                                                            (file-name-nondirectory left))
                                                    repo)))
          (should (equal (sort (mapcar #'car (diff-review-test--statuses)) #'string<)
                         '(".gitignore" "a.txt" "nested" "src/b.txt"))))))))

(ert-deftest diff-review-test-snapshot-with-repositories ()
  "A nested repository and a dirty submodule are named, and open no buffer.
Hunks and comments are walked past them."
  (diff-review-test--with-repo
    (let ((process-environment (append '("GIT_CONFIG_COUNT=1" "GIT_CONFIG_KEY_0=protocol.file.allow"
                                         "GIT_CONFIG_VALUE_0=always")
                                       process-environment))
          (lib (file-name-as-directory (concat (directory-file-name repo) "-lib")))
          (refused (lambda (path)
                     (let ((shown (window-buffer)))
                       (should (string-match-p
                                (concat path " is a repository")
                                (cadr (should-error
                                       (diff-review--in-review
                                         (diff-review--open (diff-review--file-index path)))
                                       :type 'user-error))))
                       (should (eq (window-buffer) shown))
                       (should-not (seq-some (lambda (b)
                                               (with-current-buffer b
                                                 (and (derived-mode-p 'dired-mode)
                                                      (string-prefix-p (file-truename repo)
                                                                       (file-truename default-directory)))))
                                             (buffer-list)))))))
      (delete-other-windows)
      (dolist (dir (list lib (expand-file-name "m/nested one/" repo)))
        (make-directory dir t)
        (let ((default-directory dir)) (diff-review-test--git "init" "-q"))
        (diff-review-test--commit-in dir "s.txt" dir "one"))
      (diff-review-test--git "submodule" "add" "-q" lib "clean")
      (diff-review-test--git "submodule" "add" "-q" lib "dirty")
      (diff-review-test--git "submodule" "add" "-q" lib "moved")
      (diff-review-test--git "commit" "-q" "-m" "submodules")
      (diff-review-test--write "dirty/s.txt" "changed\n")
      (diff-review-test--commit-in (expand-file-name "moved/" repo) "s.txt" "moved\n" "two")
      (diff-review-test--write "a.txt" "changed\n")
      (diff-review-test--write "z.txt" "z\n")
      (should (equal (diff-review-test--snapshot repo)
                     "Captured the main snapshot; without the contents of the repositories dirty, m/nested one"))
      ;; src/b.txt and a.txt were committed with nothing: they are changes still.
      (should (equal (diff-review-test--statuses)
                     '(("m/nested one" . "A") ("src/b.txt" . "M")
                       ("a.txt" . "M") ("moved" . "M") ("z.txt" . "A"))))
      (let ((review (current-buffer)))
        (funcall refused "m/nested one")
        (funcall refused "moved")
        (diff-review-next-file)           ; on from the one refused
        (should (equal (buffer-local-value 'diff-review--file-path (window-buffer)) "z.txt"))
        (diff-review-test--open-path "a.txt")
        (diff-review-next-hunk)
        (should (equal (buffer-local-value 'diff-review--file-path (window-buffer)) "z.txt"))
        (set-buffer (window-buffer))
        (diff-review-previous-hunk)
        (should (equal (buffer-local-value 'diff-review--file-path (window-buffer)) "a.txt"))
        (with-current-buffer review     ; the repository between the two has one as well
          (dolist (path '("a.txt" "moved" "z.txt"))
            (diff-review--add-comment path '(1 . 1) nil "Why?")))
        (diff-review-test--open-path "a.txt")
        (diff-review-next-comment)
        (should (equal (buffer-local-value 'diff-review--file-path (window-buffer)) "z.txt"))
        (set-buffer (window-buffer))
        (diff-review-previous-comment)
        (should (equal (buffer-local-value 'diff-review--file-path (window-buffer)) "a.txt"))
        (set-buffer review)
        ;; Its commit is what a mark is of.
        (diff-review--set-viewed (diff-review--file 0) t)
        (should (diff-review--viewed-p (diff-review--file 0)))
        (diff-review-quit))
      (should (= (length (diff-review--worktrees repo)) 1))
      ;; Nothing to capture but what is inside one: the refusal names it.
      (diff-review--git-at repo "add" "--all")
      (diff-review--git-at repo "-c" "user.name=t" "-c" "user.email=t@t" "commit" "-q" "-m" "all")
      (should (string-match-p
               "\\`No changes .* the contents of the repositories dirty\\'"
               (cadr (should-error (diff-review-test--snapshot repo) :type 'user-error)))))))

(ert-deftest diff-review-test-snapshot-labels ()
  "The short label shows wherever a branch's name would: not the ref, nor a hash."
  (diff-review-test--with-repo
    (delete-other-windows)
    (diff-review-test--git "checkout" "-q" "-b" "feat/x")
    (delete-file "src/b.txt")
    (find-file-noselect "a.txt")        ; the live one, for the names to tell apart
    (diff-review-test--snapshot repo)
    (diff-review--follow)
    (let ((review (current-buffer))
          (hash "[0-9a-f]\\{12\\}\\|refs/"))
      (should (equal (buffer-name) "feat/x snapshot"))
      (goto-char (point-min))
      (should (equal (buffer-substring (point) (line-end-position))
                     (format "feat/x snapshot %s %s" (diff-review--glyph "←" "<-")
                             (substring diff-review--base 0 10))))
      (with-current-buffer diff-review--sidebar
        (should (string-match-p "feat/x snapshot" (diff-review-sidebar--header)))
        (should-not (string-match-p hash (diff-review-sidebar--header)))
        (should-not (string-match-p hash (buffer-name))))
      (diff-review-test--open-path "a.txt")
      (should (equal (buffer-name) "a.txt<feat/x snapshot>"))
      (should (string-match-p "a\\.txt  feat/x snapshot " (diff-review--file-header)))
      (should-not (string-match-p hash (diff-review--file-header)))
      ;; A revision buffer: another review holds the throwaway worktree's file.
      (with-current-buffer review
        (let ((blob (diff-review--blob-for (diff-review--file (diff-review--file-index "a.txt")))))
          (should (equal (buffer-name blob) "*feat/x snapshot: a.txt*")))))
    (should-not (diff-review--snapshot-label "feature"))
    (should-not (diff-review--snapshot-label nil))
    (should (equal (diff-review--snapshot-label "refs/diff-review/snapshots/head/abc")
                   "head snapshot"))))

(ert-deftest diff-review-test-snapshot-reopen ()
  "The picker has every worktree's; one without its file starts a new review."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature"))
          (base (diff-review-test--head repo)))
      (should-error (diff-review-test--reopen repo "") :type 'user-error)
      (diff-review-test--write (expand-file-name "only.txt" wt) "only\n")
      (diff-review-test--snapshot wt)
      (diff-review--set-verdict "approved")
      (let ((review (current-buffer)))
        (diff-review-test--snapshot repo)
        (let ((offered (diff-review-test--reopen repo "^feature")))
          (should (= (length offered) 2))
          (dolist (line '("main  [-0-9]\\{10\\} [0-9:]\\{5\\}  %s  2 files: a.txt, src/b.txt"
                          "feature  [-0-9]\\{10\\} [0-9:]\\{5\\}  %s  1 file: only.txt"))
            (should (seq-find (lambda (name)
                                (string-match-p (format (concat "\\`" line "\\'")
                                                        (substring base 0 10))
                                                name))
                              offered))))
        (should (eq (current-buffer) review))
        ;; From inside a review as well.
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_ names &rest _) (seq-find (lambda (n) (string-prefix-p "main" n)) names))))
          (diff-review-snapshot t))
        (set-buffer (window-buffer))
        (should (equal (buffer-name) "main snapshot"))
        (let ((file (buffer-file-name review)))
          (kill-buffer review)
          (diff-review-test--reopen repo "^feature")
          (should (eq (diff-review--turn) 'merge))
          (diff-review-quit)
          (delete-file file)
          (diff-review-test--reopen repo "^feature")
          (should (file-exists-p file))
          (should (eq (diff-review--turn) 'reviewer))
          (should (equal diff-review--base base))
          (should (equal (diff-review-test--statuses) '(("only.txt" . "A"))))
          (should (diff-review-test--same-file-p diff-review--root wt)))))))

(ert-deftest diff-review-test-snapshot-root-gone ()
  "A removed worktree's review goes on in the main one, as every review does."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature")))
      (diff-review-test--write (expand-file-name "only.txt" wt) "only\n")
      (diff-review-test--snapshot wt)
      (diff-review-test--git "worktree" "remove" "--force" wt)
      (diff-review-snapshot)            ; from its overview, still open
      (set-buffer (window-buffer))
      (should (equal (buffer-name) "main snapshot"))
      (should (diff-review-test--same-file-p diff-review--root repo))
      (kill-buffer "feature snapshot")
      (diff-review-test--reopen repo "^feature")
      (should (diff-review-test--same-file-p diff-review--root repo))
      (should (equal (diff-review-test--statuses) '(("only.txt" . "A")))))))

(ert-deftest diff-review-test-snapshot-delete ()
  "The pin, the file and an open review go, and nothing of another snapshot."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature"))
          (base (diff-review-test--head repo)))
      (delete-other-windows)
      (switch-to-buffer "*scratch*")
      (should-error (diff-review-test--delete-snapshot repo "" t) :type 'user-error)
      (diff-review-test--write (expand-file-name "only.txt" wt) "only\n")
      (diff-review-test--snapshot wt)
      (let ((other (current-buffer)) (tip diff-review--tip) review file)
        (diff-review-test--snapshot repo)
        (setq review (current-buffer) file (buffer-file-name))
        (diff-review-test--open-path "a.txt")
        (setq file (buffer-file-name))
        (diff-review-test--delete-snapshot repo "^main" nil)
        (should (buffer-live-p review))
        (should (= (length (diff-review-test--snapshot-refs repo)) 2))
        ;; From one of its own files.
        (diff-review-test--delete-snapshot (file-name-directory file) "^main" t)
        (should-not (buffer-live-p review))
        (should-not (find-buffer-visiting file))
        (should-not (file-exists-p file))
        (should (equal (diff-review-test--snapshot-refs repo) (list (concat "feature/" base))))
        (should (equal (diff-review-test--snapshot-files repo)
                       (list (concat "feature/" base ".json"))))
        (should (buffer-live-p other))
        (with-current-buffer other
          (diff-review-refresh)
          (should (equal diff-review--tip tip)))
        ;; One with no review open, nor a file.
        (kill-buffer other)
        (delete-file (format "%s.git/review/snapshots/feature/%s.json" repo base))
        (diff-review-test--delete-snapshot repo "^feature" t)
        (should-not (diff-review-test--snapshot-refs repo))))))

(ert-deftest diff-review-test-snapshot-refused-leaves-nothing ()
  "No changes, no commit, a conflict, a cancelled save, a file that cannot be
written: each is said, and leaves no pin, no file and no index."
  (diff-review-test--with-repo
    (let* ((temporary-file-directory (concat (directory-file-name repo) "-tmp/"))
           (refused
            (lambda (dir type said)
              (let ((before (and (diff-review--commit-of dir "HEAD")
                                 (diff-review-test--state dir)))
                    (err (condition-case err
                             (progn (diff-review-test--snapshot dir) nil)
                           ((error quit) err))))
                (should (memq type (get (car err) 'error-conditions)))
                (when said (should (string-match-p said (error-message-string err))))
                (should-not (diff-review-test--snapshot-refs dir))
                (should-not (diff-review-test--snapshot-files dir))
                (should-not (directory-files temporary-file-directory nil "[^.]"))
                (should-not (seq-remove (lambda (f) (equal f "index"))
                                        (directory-files (expand-file-name ".git" dir) nil "index")))
                (when before (should (equal (diff-review-test--state dir) before))))))
           (new (concat temporary-file-directory "../" (file-name-nondirectory (directory-file-name repo))
                        "-new/")))
      (make-directory temporary-file-directory)
      ;; A cancelled save.
      (let ((buffer (find-file-noselect (expand-file-name "a.txt" repo))))
        (with-current-buffer buffer (insert "unsaved"))
        (diff-review-test--typing (list ?\C-g) (funcall refused repo 'quit nil))
        (with-current-buffer buffer (set-buffer-modified-p nil)))
      ;; A review file that cannot be written: its folder is a file, then itself a folder.
      (make-directory (expand-file-name ".git/review/" repo))
      (let ((block (expand-file-name ".git/review/snapshots" repo)))
        (write-region "" nil block nil 'quiet)
        (funcall refused repo 'file-error nil)
        (delete-file block))
      (cl-letf (((symbol-function 'json-pretty-print-buffer) (lambda (&rest _) (signal 'quit nil))))
        (funcall refused repo 'quit nil))
      ;; No changes.
      (diff-review-test--git "checkout" "-q" ".")
      (diff-review-test--write ".git/info/exclude" "*.log\n")
      (diff-review-test--write "x.log" "ignored\n")
      (funcall refused repo 'user-error "No changes")
      ;; A conflict.
      (diff-review-test--git "checkout" "-q" "-b" "feature")
      (diff-review-test--commit-in repo "a.txt" "theirs\n" "feature")
      (diff-review-test--git "checkout" "-q" "main")
      (diff-review-test--commit-in repo "a.txt" "ours\n" "main")
      (ignore-errors (diff-review-test--git "merge" "-q" "feature"))
      (funcall refused repo 'user-error "Unresolved conflicts")
      ;; No commit.
      (make-directory new)
      (let ((default-directory new))
        (diff-review-test--git "init" "-q")
        (diff-review-test--write "a.txt" "a\n"))
      (funcall refused new 'user-error "No commit yet"))
    (should-error (diff-review-test--snapshot temporary-file-directory) :type 'user-error)))

(ert-deftest diff-review-test-snapshots-at-once ()
  "Of two captures from the same one, the second fails and loses nothing."
  (diff-review-test--with-repo
    (diff-review-test--snapshot repo)
    (let* ((base diff-review--base) (ref diff-review--head) (last diff-review--tip)
           (capture (lambda (text)
                      (diff-review-test--write (expand-file-name "a.txt" repo) text)
                      (diff-review--capture repo base last)))
           (one (funcall capture "one\n"))
           (two (funcall capture "two\n")))
      (diff-review--pin-snapshot repo ref one last base)
      (should-error (diff-review--pin-snapshot repo ref two last base))
      (should (equal (diff-review--commit-of repo ref) one))
      (should (file-exists-p buffer-file-name))
      ;; And of two first ones.
      (should-error (diff-review--pin-snapshot repo ref two nil base))
      (should (equal (diff-review--commit-of repo ref) one)))))

(ert-deftest diff-review-test-commit-gone ()
  "A review whose commit is gone says so and shows none of the live files.
Its comments stay, and it is a review again when the commit is back."
  (diff-review-test--with-repo
    (diff-review-test--snapshot repo)
    (let ((file buffer-file-name) (ref diff-review--head) (tip diff-review--tip))
      (diff-review--add-comment "a.txt" '(1 . 1) nil "Why this?")
      (diff-review--set-verdict "approved")
      (dolist (open (list (lambda ()      ; reopened, then rescanned while open
                            (diff-review-quit)
                            (diff-review--git-at repo "update-ref" "-d" ref)
                            (diff-review-find-file file))
                          (lambda ()
                            (diff-review--git-at repo "update-ref" ref tip)
                            (diff-review-refresh)
                            (should (= (length diff-review--files) 2))
                            (diff-review-test--open-path "a.txt")
                            (diff-review--git-at repo "update-ref" "-d" ref)
                            (diff-review-refresh)
                            (diff-review-overview))))
        (funcall open)
        (set-buffer (window-buffer))
        (diff-review--follow)
        (should (derived-mode-p 'diff-review-mode))
        (should (equal (buffer-name) "main snapshot"))
        (should (string-match-p (concat "commit under review is gone: git has no " ref)
                                (buffer-string)))
        (should (string-match-p "a.txt:1  .*  Why this\\?" (buffer-string)))
        (should-not (string-match-p "No changes\\|\"format\"" (buffer-string)))
        (should (equal diff-review--files []))
        (should-not (diff-review--file-buffers))
        (should (string-match-p "gone" (with-current-buffer diff-review--sidebar
                                         (diff-review-sidebar--header))))
        (should-error (diff-review-next-file) :type 'user-error)
        (should-error (diff-review-approve) :type 'user-error)
        (diff-review--goto-comment (gethash "id" (aref diff-review--comments 0)))
        (should (derived-mode-p 'diff-review-mode))))))

(ert-deftest diff-review-test-remote-snapshot ()
  "Over TRAMP: captured, opened, commented on, captured again and deleted."
  (diff-review-test--with-repo
    (diff-review-test--write "new.txt" "n\n")
    (diff-review-test--over-tramp
      (let ((before (diff-review-test--state repo))
            (root default-directory))
        (should (equal (diff-review-test--snapshot (concat root "src/"))
                       "Captured the main snapshot"))
        (should (equal (diff-review-test--state repo) before))
        (should (file-remote-p buffer-file-name))
        (should (equal diff-review--root root))
        (should (equal (diff-review-test--statuses)
                       '(("src/b.txt" . "M") ("a.txt" . "M") ("new.txt" . "A"))))
        (diff-review-test--open-path "a.txt")
        (should (equal (buffer-string) "a\nB\nc\nd\ne\n"))
        (diff-review--in-review
          (diff-review--add-comment "a.txt" '(5 . 5) (plist-get (diff-review--file 1) :hash) "Why?"))
        (diff-review-test--write (expand-file-name "a.txt" repo) "top\na\nB\nc\nd\ne\n")
        (diff-review-snapshot)          ; from the file
        (set-buffer (window-buffer))
        (diff-review-test--open-path "a.txt")
        (should (equal (buffer-string) "top\na\nB\nc\nd\ne\n"))
        (should (equal (diff-review--thread-span (diff-review-test--thread-overlay)) '(6 . 6)))
        (diff-review-test--delete-snapshot root "^main" t)
        (should-not (diff-review-test--snapshot-refs repo))
        (should-not (diff-review-test--snapshot-files repo))))))

(ert-deftest diff-review-test-snapshot-path-for-an-agent ()
  "The README's path is the review file of the worktree a shell is in."
  (diff-review-test--with-repo
    (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature")))
      (diff-review-test--write (expand-file-name "only.txt" wt) "only\n")
      (dolist (at `(("main" . ,repo) ("feature" . ,wt)))
        (diff-review-test--snapshot (cdr at))
        (let ((path (with-temp-buffer
                      (setq default-directory (cdr at))
                      (call-process "sh" nil t nil "-c"
                                    (format "printf %%s \"$(git rev-parse --git-common-dir)/review/snapshots/%s/$(git rev-parse HEAD).json\"" (car at)))
                      (expand-file-name (buffer-string)))))
          (should (diff-review-test--same-file-p path buffer-file-name)))))))

(provide 'diff-review-test)
;;; diff-review-test.el ends here
