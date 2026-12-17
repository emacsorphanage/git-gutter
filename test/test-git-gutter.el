;;; test-git-gutter.el --- Test for git-gutter.el

;; Copyright (C) 2016-2020 Syohei YOSHIDA and Neil Okamoto

;; Author: Syohei YOSHIDA <syohex@gmail.com>
;; Maintainer: Neil Okamoto <neil.okamoto+melpa@gmail.com>

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;;; Code:

(require 'ert)
(require 'subr-x)                       ; `string-trim' on Emacs 27
(require 'vc)
(require 'git-gutter)

;; suppress log message
(setq git-gutter:verbosity 0)

(ert-deftest git-gutter:sign-width ()
  "helper function `git-gutter:sign-width'"
  (let ((got1 (git-gutter:sign-width "a"))
        (got2 (git-gutter:sign-width "0123456789")))
    (should (= got1 1))
    (should (= got2 10))))

(ert-deftest git-gutter:propertized-sign ()
  "helper function `git-gutter:propertized-sign'"
  (should (string= (git-gutter:propertized-sign 'added) "+")))

(ert-deftest git-gutter:changes-to-number ()
  "helper function `git-gutter:changes-to-number'"
  (should (= (git-gutter:changes-to-number "") 1))
  (should (= (git-gutter:changes-to-number "123") 123)))

(defun with-temporary-directory (test-fn)
  "Create a temp directory and execute TEST-FN within."
  (let (tmpdir)
    (unwind-protect
        (progn
          (setq tmpdir (make-temp-file "git-gutter-test-" t))
          (let* ((default-directory tmpdir))
            (funcall test-fn)))
      (delete-directory tmpdir t))))

(ert-deftest git-gutter:in-git-repository-p ()
  "True only if default-directory is a git repo."

  (with-temporary-directory
   (lambda ()
     ;; not in a git repository
     (should-not (git-gutter:in-git-repository-p))

     ;; now create the repo and check again
     (vc-create-repo 'Git)
     (should (git-gutter:in-git-repository-p))
     
     ;; ...but not inside the .git subdirectory itself #36
     (with-current-buffer (find-file-noselect ".git/config")
       (should-not (git-gutter:in-git-repository-p))))))

(ert-deftest git-gutter ()
  "Should return nil if buffer does not related with file or file is not existed"
  (with-current-buffer (get-buffer-create "*not-related-file*")
    (should-not (git-gutter)))
  (let ((buf (find-file-noselect "not-found")))
    (with-current-buffer buf
      (should-not (git-gutter)))))

(ert-deftest git-gutter:collect-deleted-line ()
  "Should return lines which start with '-'"
  (let* ((input (mapconcat 'identity
                           (list "-apple" "-melon" "+orange")
                           "\n"))
         (got (git-gutter:collect-deleted-line input)))
    (should (equal got '("apple" "melon")))))

(ert-deftest git-gutter:insert-deleted-lines ()
  "Should insert deleted line"
  (let ((input (mapconcat 'identity
                          (list "-apple" "-melon" "+orange")
                          "\n")))
    (with-temp-buffer
      (git-gutter:insert-deleted-lines input)
      (should (string= (buffer-string)
                       "apple\nmelon\n")))))

(ert-deftest git-gutter:diff-content ()
  "Should return diff hunk"
  (let* ((input "@@-1,1+1,1@@
foo
bar
@@ -2,2 +2,2 @@")
         (got (with-temp-buffer
                (insert input)
                (goto-char (point-min))
                (goto-char (line-end-position))
                (git-gutter:diff-content))))
    (should (string= got "@@-1,1+1,1@@\nfoo\nbar"))))

(defmacro git-gutter-test:with-shown-buffer (&rest body)
  "Run BODY in a new buffer shown in the selected window."
  (declare (indent 0))
  `(let ((old-buf (window-buffer)))
     (with-temp-buffer
       (unwind-protect
           (progn
             (set-window-buffer nil (current-buffer))
             ,@body)
         (set-window-buffer nil old-buf)))))

(ert-deftest git-gutter:set-window-margin ()
  "Should change window margin"
  (git-gutter-test:with-shown-buffer
    (git-gutter:set-window-margin 4)
    (should (= (car (window-margins)) 4))
    (should (= left-margin-width 4))))

(ert-deftest git-gutter:set-window-margin-widen-only ()
  "A margin wider than the signs is left alone, also when released."
  (git-gutter-test:with-shown-buffer
    (setq left-margin-width 1)
    (set-window-margins nil 4)
    (git-gutter:set-window-margin 1)
    (should (= (car (window-margins)) 4))
    (should (= left-margin-width 1))
    (git-gutter:set-window-margin 0)
    (should (= (car (window-margins)) 4))
    (should (= left-margin-width 1))))

(ert-deftest git-gutter:set-window-margin-release ()
  "Releasing sets back only the margins git-gutter widened."
  (git-gutter-test:with-shown-buffer
    (git-gutter:set-window-margin 1)
    (git-gutter:set-window-margin 2)
    (should (equal (car (window-margins)) 2))
    (git-gutter:set-window-margin 0)
    (should (memq (car (window-margins)) '(nil 0)))
    (should (= left-margin-width 0))
    ;; Another package widened the margin after git-gutter.
    (git-gutter:set-window-margin 1)
    (set-window-margins nil 4)
    (setq left-margin-width 3)
    (git-gutter:set-window-margin 0)
    (should (= (car (window-margins)) 4))
    (should (= left-margin-width 3))))

(ert-deftest git-gutter-mode-success ()
  "Case git-gutter-mode enabled"
  (with-temporary-directory
   (lambda ()
     (vc-create-repo 'Git)
     (let ((buf (find-file-noselect "test.el")))
       (unwind-protect
           (with-current-buffer buf
             (git-gutter-mode 1)
             (should git-gutter-mode))
         (kill-buffer buf))))))

(ert-deftest git-gutter-mode-failed ()
  "Case git-gutter-mode disabled"
  (with-temp-buffer
    (git-gutter-mode 1)
    (should-not git-gutter-mode))

  (let ((default-directory nil))
    (git-gutter-mode 1)
    (should-not git-gutter-mode))

  (let ((default-directory "foo"))
    (git-gutter-mode 1)
    (should-not git-gutter-mode))

  (when (file-directory-p ".git") ;; #36
    (with-current-buffer (find-file-noselect ".git/config")
      (git-gutter-mode 1)
      (should-not git-gutter-mode))))

(ert-deftest global-git-gutter-mode-success ()
  "Case global-git-gutter-mode enabled"
  (with-temporary-directory
   (lambda ()
     (vc-create-repo 'Git)
     (let ((buf (find-file-noselect "test.el")))
       (unwind-protect
           (with-current-buffer buf
             (global-git-gutter-mode 1)
             (should git-gutter-mode))
         (kill-buffer buf))))))

(ert-deftest global-git-gutter-mode-failed ()
  "Case global-git-gutter-mode disabled"

  (with-temp-buffer
    (global-git-gutter-mode t)
    (should-not git-gutter-mode))

  (let* ((git-gutter:disabled-modes '(emacs-lisp-mode))
         (buf (find-file-noselect "test-git-gutter.el")))
    (unwind-protect
        (with-current-buffer buf
          (global-git-gutter-mode t)
          (should-not git-gutter-mode))
      (kill-buffer buf))))

(ert-deftest git-gutter-git-diff-arguments ()
  "Command line options of `git diff'"

  (let ((git-gutter:diff-option "-a -b -c")
        (file "git-gutter.el"))
    (let ((got (git-gutter:git-diff-arguments file)))
      (should (equal got '("-a" "-b" "-c" "--" "git-gutter.el"))))

    (let* ((git-gutter:start-revision "HEAD")
           (got (git-gutter:git-diff-arguments file)))
      (should (equal got '("-a" "-b" "-c" "HEAD" "--" "git-gutter.el"))))))

(ert-deftest git-gutter-hg-diff-arguments ()
  "Command line options of `hg diff'"

  (let ((git-gutter:mercurial-diff-option "-a -b -c")
        (file "git-gutter.el"))
    (let ((got (git-gutter:hg-diff-arguments file)))
      (should (equal got '("-a" "-b" "-c" "git-gutter.el"))))

    (let* ((git-gutter:start-revision "30000")
           (got (git-gutter:hg-diff-arguments file)))
      (should (equal got '("-a" "-b" "-c" "-r" "30000" "git-gutter.el"))))))

(ert-deftest git-gutter-bzr-diff-arguments ()
  "Command line options of `bzr diff'"

  (let ((git-gutter:bazaar-diff-option "-a -b -c")
        (file "git-gutter.el"))
    (let ((got (git-gutter:bzr-diff-arguments file)))
      (should (equal got '("-a" "-b" "-c" "git-gutter.el"))))

    (let* ((git-gutter:start-revision "30000")
           (got (git-gutter:bzr-diff-arguments file)))
      (should (equal got '("-a" "-b" "-c" "-r" "30000" "git-gutter.el"))))))

(ert-deftest git-gutter-jj-diff-arguments ()
  "Command line options of `jj diff'"

  (let ((git-gutter:jj-diff-option "-a -b -c")
        (file "git-gutter.el"))
    (let ((got (git-gutter:jj-diff-arguments file)))
      (should (equal got '("-a" "-b" "-c" "file:\"git-gutter.el\""))))

    (let* ((git-gutter:start-revision "30000")
           (got (git-gutter:jj-diff-arguments file)))
      (should (equal got '("-a" "-b" "-c" "--from" "30000" "file:\"git-gutter.el\""))))))

(ert-deftest git-gutter-read-header ()
  "Read header of diff hunk"

  (let ((got (git-gutter:read-hunk-header "@@ -658,31 +688,30 @@")))
    (should (= (nth 0 got) 658))
    (should (= (nth 1 got) 31))
    (should (= (nth 2 got) 688))
    (should (= (nth 3 got) 30)))

  (let ((got (git-gutter:read-hunk-header "@@ -100 +200 @@")))
    (should (= (nth 0 got) 100))
    (should (= (nth 1 got) 1))
    (should (= (nth 2 got) 200))
    (should (= (nth 3 got) 1))))

(ert-deftest git-gutter-show-backends ()
  "Show only handled backends."

  (let ((git-gutter:handled-backends '(bzr))
        (expected "Bzr"))
    (should (string= (git-gutter:show-backends) expected)))

  (let ((git-gutter:handled-backends '(git hg bzr))
        (expected "Git/Hg/Bzr"))
    (should (string= (git-gutter:show-backends) expected))))

;; `clone-buffer' copies the buffer-local `kill-buffer-hook' of an
;; indirect buffer into a buffer that has no base buffer.
(ert-deftest git-gutter:kill-indirect-buffer-without-base ()
  "Killing a clone of an indirect buffer does not signal an error."
  (let* ((base (generate-new-buffer "git-gutter-base"))
         (indirect (make-indirect-buffer
                    base (generate-new-buffer-name "git-gutter-indirect")))
         (clone (with-current-buffer indirect (clone-buffer))))
    (unwind-protect
        (progn
          (should-not (buffer-base-buffer clone))
          (kill-buffer clone)
          (should-not (buffer-live-p clone)))
      (kill-buffer base))))

;; Staging tests: commit a file with lines 1..10, change line 5,
;; stage that hunk with `git-gutter:stage-hunk', and check the index.

(defun git-gutter-test:git (&rest args)
  "Run git with ARGS in `default-directory'; signal an error on failure."
  (with-temp-buffer
    (unless (zerop (apply #'process-file "git" nil t nil
                          "-c" "user.name=test" "-c" "user.email=test@example.com"
                          args))
      (error "git %S failed: %s" args (buffer-string)))
    (buffer-string)))

(defun git-gutter-test:stage-line-5 (file)
  "Change line 5 of FILE, stage the hunk with git-gutter, return `git diff --cached'."
  (let ((buf (find-file-noselect file)))
    (unwind-protect
        (with-current-buffer buf
          (goto-char (point-min))
          (forward-line 4)
          (delete-region (point) (line-end-position))
          (insert "FIVE")
          (save-buffer)
          (git-gutter-mode 1)
          (git-gutter)
          (with-timeout (10 (error "git-gutter did not finish"))
            (while (not git-gutter:enabled)
              (accept-process-output nil 0.1)))
          (goto-char (point-min))
          (forward-line 4)
          (let ((git-gutter:ask-p nil))
            (git-gutter:stage-hunk))
          (git-gutter-test:git "diff" "--cached" "--no-color"))
      (with-current-buffer buf (set-buffer-modified-p nil))
      (kill-buffer buf))))

(ert-deftest git-gutter:stage-hunk-in-subdirectory ()
  "Stage a hunk of a file that is not in the top directory of the repository."
  (with-temporary-directory
   (lambda ()
     (git-gutter-test:git "init" "-q")
     (make-directory "sub")
     (with-temp-file "sub/f.txt"
       (dotimes (i 10) (insert (format "%d\n" (1+ i)))))
     (git-gutter-test:git "add" "sub/f.txt")
     (git-gutter-test:git "commit" "-q" "-m" "init")
     (let ((cached (git-gutter-test:stage-line-5
                    (expand-file-name "sub/f.txt"))))
       (should (string-match-p "^\\+FIVE\r?$" cached))))))

(ert-deftest git-gutter:stage-hunk-in-bare-repository ()
  "Stage a hunk when GIT_DIR and GIT_WORK_TREE point to a bare repository."
  (with-temporary-directory
   (lambda ()
     (let ((git-dir (expand-file-name "repo.git"))
           (work-tree (file-name-as-directory (expand-file-name "home")))
           (process-environment (copy-sequence process-environment)))
       (git-gutter-test:git "init" "-q" "--bare" git-dir)
       (setenv "GIT_DIR" git-dir)
       (setenv "GIT_WORK_TREE" work-tree)
       (make-directory (expand-file-name ".config/x" work-tree) t)
       (let ((default-directory work-tree))
         (with-temp-file ".config/x/f.txt"
           (dotimes (i 10) (insert (format "%d\n" (1+ i)))))
         (git-gutter-test:git "add" ".config/x/f.txt")
         (git-gutter-test:git "commit" "-q" "-m" "init")
         (let ((cached (git-gutter-test:stage-line-5
                        (expand-file-name ".config/x/f.txt"))))
           (should (string-match-p "^\\+FIVE\r?$" cached))))))))

;; Window change hooks.  Emacs runs these hooks only during redisplay,
;; which batch mode does not do, so the tests call the hook functions
;; directly.

(defmacro git-gutter-test:with-file-in-repo (&rest body)
  "Run BODY in a buffer with `git-gutter-mode' on, visiting a committed file."
  (declare (indent 0))
  `(with-temporary-directory
    (lambda ()
      (git-gutter-test:git "init" "-q")
      (with-temp-file "f.txt" (insert "1\n"))
      (git-gutter-test:git "add" "f.txt")
      (git-gutter-test:git "commit" "-q" "-m" "init")
      (let ((buf (find-file-noselect (expand-file-name "f.txt"))))
        (unwind-protect
            (with-current-buffer buf
              (git-gutter-mode 1)
              ;; Wait for the diff process: on Windows, a running process
              ;; keeps the temporary directory from being deleted.
              (with-timeout (10 (error "git-gutter did not finish"))
                (while (not git-gutter:enabled)
                  (accept-process-output nil 0.1)))
              ,@body)
          (kill-buffer buf))))))

(defmacro git-gutter-test:count-git-gutter-calls (&rest body)
  "Run BODY with `git-gutter' replaced by a counter; return the count."
  (declare (indent 0))
  `(let ((calls 0))
     (cl-letf (((symbol-function 'git-gutter)
                (lambda () (setq calls (1+ calls)))))
       ,@body)
     calls))

(ert-deftest git-gutter:window-change-hooks-installed ()
  "`git-gutter-mode' adds and removes its buffer-local window change hooks."
  (git-gutter-test:with-file-in-repo
    (should (memq #'git-gutter:window-buffer-change-function
                  window-buffer-change-functions))
    (should (memq #'git-gutter:window-selection-change-function
                  window-selection-change-functions))
    (git-gutter-mode -1)
    (should-not (memq #'git-gutter:window-buffer-change-function
                      window-buffer-change-functions))
    (should-not (memq #'git-gutter:window-selection-change-function
                      window-selection-change-functions))))

(ert-deftest git-gutter:window-selection-change-function ()
  "Update only for the selected window, and only with `git-gutter-mode' on."
  (git-gutter-test:with-file-in-repo
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (let* ((selected (selected-window))
             ;; The batch frame of Emacs 27 is too small to split with the
             ;; default minimum window size.
             (other (let ((window-min-width 1)
                          (window-min-height 1))
                      (split-window-right))))
        (set-window-buffer other (current-buffer))
        (should (= 1 (git-gutter-test:count-git-gutter-calls
                       (git-gutter:window-selection-change-function selected))))
        (should (= 0 (git-gutter-test:count-git-gutter-calls
                       (git-gutter:window-selection-change-function other))))
        (git-gutter-mode -1)
        (should (= 0 (git-gutter-test:count-git-gutter-calls
                       (git-gutter:window-selection-change-function selected))))))))

(ert-deftest git-gutter:window-buffer-change-function ()
  "Update when a window starts showing a buffer with `git-gutter-mode' on."
  (git-gutter-test:with-file-in-repo
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (should (= 1 (git-gutter-test:count-git-gutter-calls
                     (git-gutter:window-buffer-change-function (selected-window)))))
      (git-gutter-mode -1)
      (should (= 0 (git-gutter-test:count-git-gutter-calls
                     (git-gutter:window-buffer-change-function (selected-window))))))))

;; `git-gutter:view-for-unchanged' puts an overlay on every line outside
;; the hunks: the unchanged sign, or a blank followed by the separator.

(defun git-gutter-test:unchanged-overlay-lines (hunks)
  "Lines 1..10 of a buffer that get an unchanged overlay for HUNKS."
  (with-temp-buffer
    (dotimes (i 10) (insert (format "%d\n" (1+ i))))
    (git-gutter:view-for-unchanged
     (mapcar (lambda (range)
               (make-git-gutter-hunk :type 'modified :content ""
                                     :start-line (car range)
                                     :end-line (cdr range)))
             hunks))
    (sort (mapcar (lambda (ov) (line-number-at-pos (overlay-start ov)))
                  (seq-filter (lambda (ov) (overlay-get ov 'git-gutter))
                              (overlays-in (point-min) (point-max))))
          #'<)))

(ert-deftest git-gutter:view-for-unchanged-lines ()
  "The unchanged sign goes on the lines outside the hunks."
  (let ((git-gutter:unchanged-sign ".")
        (git-gutter:separator-sign nil))
    (should (equal (git-gutter-test:unchanged-overlay-lines '((3 . 4) (7 . 7)))
                   '(1 2 5 6 8 9 10)))
    (should (equal (git-gutter-test:unchanged-overlay-lines '((1 . 1) (10 . 10)))
                   '(2 3 4 5 6 7 8 9)))
    (should (equal (git-gutter-test:unchanged-overlay-lines nil)
                   '(1 2 3 4 5 6 7 8 9 10)))))

(ert-deftest git-gutter:view-for-unchanged-separator-only ()
  "With only a separator, unchanged lines still get an overlay."
  (let ((git-gutter:unchanged-sign nil)
        (git-gutter:separator-sign "|"))
    (should (equal (git-gutter-test:unchanged-overlay-lines '((3 . 4)))
                   '(1 2 5 6 7 8 9 10)))))

;; `git-gutter:update-diffinfo' keeps the overlays whose sign did not
;; change, so that the signs do not flicker.

(defun git-gutter-test:hunk (type start end)
  (make-git-gutter-hunk :type type :content "" :start-line start :end-line end))

(defun git-gutter-test:sign-overlays ()
  "The sign overlays of the current buffer, sorted by position."
  (sort (seq-filter (lambda (ov) (overlay-get ov 'git-gutter))
                    (overlays-in (point-min) (point-max)))
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun git-gutter-test:sign-lines ()
  "(LINE SIGN) for each sign overlay of the current buffer."
  (mapcar (lambda (ov)
            (list (line-number-at-pos (overlay-start ov))
                  (substring-no-properties
                   (cadr (get-text-property 0 'display (overlay-get ov 'before-string))))))
          (git-gutter-test:sign-overlays)))

(defmacro git-gutter-test:with-lines (&rest body)
  "Run BODY in a buffer with lines 1..10 and the default signs."
  (declare (indent 0))
  `(let ((git-gutter:unchanged-sign ".")
         (git-gutter:separator-sign nil)
         (git-gutter:visual-line nil)
         (git-gutter:view-diff-function #'git-gutter:view-diff-infos)
         (git-gutter:clear-function #'git-gutter:clear-diff-infos))
     (with-temp-buffer
       (dotimes (i 10) (insert (format "%d\n" (1+ i))))
       (add-hook 'after-change-functions #'git-gutter--after-change nil t)
       ,@body)))

(ert-deftest git-gutter:update-diffinfo-keeps-overlays ()
  "An update with the same hunks keeps every overlay unchanged."
  (git-gutter-test:with-lines
    (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 4)))
    (let ((before (git-gutter-test:sign-overlays))
          (strings (mapcar (lambda (ov) (overlay-get ov 'before-string))
                           (git-gutter-test:sign-overlays))))
      (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 4)))
      (should (equal (git-gutter-test:sign-overlays) before))
      (should (cl-every #'eq strings
                        (mapcar (lambda (ov) (overlay-get ov 'before-string))
                                (git-gutter-test:sign-overlays)))))))

(ert-deftest git-gutter:update-diffinfo-changes-only-changed-signs ()
  "An update changes the signs of the changed lines and keeps the others."
  (git-gutter-test:with-lines
    (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 4)))
    (let ((line-8 (nth 7 (git-gutter-test:sign-overlays)))
          (string-8 (overlay-get (nth 7 (git-gutter-test:sign-overlays)) 'before-string)))
      (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 3)
                                        (git-gutter-test:hunk 'added 6 6)))
      (should (equal (git-gutter-test:sign-lines)
                     '((1 ".") (2 ".") (3 "=") (4 ".") (5 ".") (6 "+")
                       (7 ".") (8 ".") (9 ".") (10 "."))))
      (should (eq (nth 7 (git-gutter-test:sign-overlays)) line-8))
      (should (eq (overlay-get line-8 'before-string) string-8)))
    ;; The same signs as drawing into an empty buffer.
    (let ((incremental (git-gutter-test:sign-lines)))
      (remove-overlays (point-min) (point-max) 'git-gutter t)
      (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 3)
                                        (git-gutter-test:hunk 'added 6 6)))
      (should (equal (git-gutter-test:sign-lines) incremental)))))

(ert-deftest git-gutter:update-diffinfo-deletes-unused-overlays ()
  "Overlays that no line needs any more are deleted."
  (git-gutter-test:with-lines
    (let ((git-gutter:unchanged-sign nil))
      (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 4)))
      (should (equal (git-gutter-test:sign-lines) '((3 "=") (4 "="))))
      (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'deleted 7 7)))
      (should (equal (git-gutter-test:sign-lines) '((7 "-"))))
      (git-gutter:update-diffinfo nil)
      (should (null (git-gutter-test:sign-overlays))))))

(ert-deftest git-gutter:update-diffinfo-visual-line-moves-overlay ()
  "With `git-gutter:visual-line', a longer line keeps its overlay."
  (git-gutter-test:with-lines
    (let ((git-gutter:visual-line t)
          (git-gutter:unchanged-sign nil))
      (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 3)))
      (let ((ov (car (git-gutter-test:sign-overlays))))
        (goto-char (overlay-start ov))
        (end-of-line)
        (insert "abc")
        (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 3)))
        (should (equal (git-gutter-test:sign-overlays) (list ov)))
        (should (= (overlay-end ov) (save-excursion (goto-char (overlay-start ov))
                                                    (1+ (line-end-position)))))))))

(ert-deftest git-gutter:deleted-lines-leave-no-sign ()
  "Deleting whole lines deletes their overlays instead of stacking them."
  (dolist (visual '(nil t))
    ;; Delete three empty lines at once, and one by one with backspace.
    (dolist (delete '(region backspace))
      (git-gutter-test:with-lines
        (let ((git-gutter:visual-line visual))
          (goto-char (point-min))
          (forward-line 2)
          (insert "\n\n\n")
          (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'added 3 5)))
          (if (eq delete 'region)
              (delete-region (save-excursion (forward-line -3) (point)) (point))
            (dotimes (_ 3)
              (delete-char -1)))
          ;; Line 3 shows the sign of the old line 6, which it is now.
          (should (equal (git-gutter-test:sign-lines)
                         (mapcar (lambda (line) (list line "."))
                                 (number-sequence 1 10)))))))))

;; `git-gutter:view-diff-infos' skips the hunks and ranges of unchanged
;; lines whose signs are still right.
(defmacro git-gutter-test:counting-put-signs (&rest body)
  "Run BODY and return the positions `git-gutter:put-signs' got."
  (declare (indent 0))
  `(let ((points nil))
     (cl-letf* ((put (symbol-function 'git-gutter:put-signs))
                ((symbol-function 'git-gutter:put-signs)
                 (lambda (sign pts &optional wrap-sign)
                   (setq points (append points pts))
                   (funcall put sign pts wrap-sign))))
       ,@body)
     points))

(ert-deftest git-gutter:update-diffinfo-skips-unchanged-hunks ()
  "Only the hunk with an edit and the ranges beside it are drawn again."
  (git-gutter-test:with-lines
    (let ((hunks (list (git-gutter-test:hunk 'modified 3 3)
                       (git-gutter-test:hunk 'added 7 8))))
      (git-gutter:update-diffinfo hunks)
      (should (null (git-gutter-test:counting-put-signs
                      (git-gutter:update-diffinfo hunks))))
      ;; Edit line 7.
      (goto-char (point-min))
      (forward-line 6)
      (insert "x")
      (should (equal (mapcar #'line-number-at-pos
                             (git-gutter-test:counting-put-signs
                               (git-gutter:update-diffinfo hunks)))
                     '(7 8)))
      ;; A new line above moves the hunks down; their signs moved with the text.
      (goto-char (point-min))
      (insert "new\n")
      (should (equal (sort (mapcar #'line-number-at-pos
                                   (git-gutter-test:counting-put-signs
                                     (git-gutter:update-diffinfo
                                      (list (git-gutter-test:hunk 'added 1 1)
                                      (git-gutter-test:hunk 'modified 4 4)
                                            (git-gutter-test:hunk 'added 8 9)))))
                           #'<)
                     '(1 2 3)))
      (should (equal (git-gutter-test:sign-lines)
                     '((1 "+") (2 ".") (3 ".") (4 "=") (5 ".") (6 ".") (7 ".")
                       (8 "+") (9 "+") (10 ".") (11 ".")))))))

(ert-deftest git-gutter:update-diffinfo-without-edit-tracking ()
  "Without `git-gutter--after-change', every sign is drawn again."
  (git-gutter-test:with-lines
    (remove-hook 'after-change-functions #'git-gutter--after-change t)
    (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 3)))
    (should (= 10 (length (git-gutter-test:counting-put-signs
                           (git-gutter:update-diffinfo
                            (list (git-gutter-test:hunk 'modified 3 3)))))))))

(ert-deftest git-gutter:update-diffinfo-overlays-in-no-group ()
  "The first update deletes sign overlays that belong to no group."
  (git-gutter-test:with-lines
    (let ((git-gutter:unchanged-sign nil))
      (git-gutter:put-signs "=" (list (point-min)))
      (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'added 3 3)))
      (should (equal (git-gutter-test:sign-lines) '((3 "+")))))))

(ert-deftest git-gutter:update-diffinfo-separator-change ()
  "Changing `git-gutter:separator-sign' draws the signs again."
  (git-gutter-test:with-lines
    (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 3)))
    (let ((git-gutter:separator-sign "|"))
      (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 3)))
      (should (equal (cadr (assq 3 (git-gutter-test:sign-lines))) "=|")))))

(defun git-gutter-test:sign-state ()
  "The sign overlays of the current buffer as comparable lists."
  (mapcar (lambda (ov)
            (list (overlay-start ov) (overlay-end ov)
                  (cadr (get-text-property 0 'display (overlay-get ov 'before-string)))
                  (overlay-get ov 'wrap-prefix)
                  (overlay-get ov 'priority)))
          (git-gutter-test:sign-overlays)))

(defun git-gutter-test:random-hunks (lines)
  "Random sorted, disjoint hunks in a buffer of LINES lines."
  (let ((line 1) hunks)
    (while (< line lines)
      (setq line (+ line (random 4)))
      (let* ((type (nth (random 3) '(added modified deleted)))
             (end (if (eq type 'deleted) line (min lines (+ line (random 3))))))
        (when (<= line lines)
          (push (git-gutter-test:hunk type line end) hunks))
        (setq line (+ end 1 (random 3)))))
    (nreverse hunks)))

(ert-deftest git-gutter:update-diffinfo-random-edits ()
  "After random edits, the signs are those drawn into a fresh buffer."
  (random "git-gutter")
  (dolist (visual '(nil t))
    (dolist (unchanged '(nil "."))
      (git-gutter-test:with-lines
        (let ((git-gutter:visual-line visual)
              (git-gutter:unchanged-sign unchanged)
              (hunks nil)
              (kept 0))
          (dotimes (_ 200)
            (dotimes (_ (random 3))
              (goto-char (1+ (random (buffer-size))))
              (pcase (random 4)
                (0 (insert "ab"))
                (1 (insert "\n"))
                (2 (insert "x\ny\n"))
                (3 (delete-region (point) (min (point-max) (+ (point) (random 6)))))))
            ;; Keep the hunks half of the time, so that groups are kept.
            (let ((hunks (if (and hunks (zerop (random 2)))
                             hunks
                           (git-gutter-test:random-hunks
                            (line-number-at-pos (point-max)))))
                  (text (buffer-string))
                  (groups git-gutter--groups))
              (git-gutter:update-diffinfo hunks)
              (cl-incf kept (cl-count-if (lambda (g) (memq g groups))
                                         git-gutter--groups))
              (let ((incremental (git-gutter-test:sign-state)))
                (with-temp-buffer
                  (insert text)
                  (git-gutter:update-diffinfo hunks)
                  ;; Compare the printed forms: before Emacs 29,
                  ;; `equal-including-properties' compares property
                  ;; values with `eq'.
                  (should (equal (prin1-to-string incremental)
                                 (prin1-to-string (git-gutter-test:sign-state))))))))
          ;; The test reached the code that keeps groups.
          (should (> kept 20)))))))

(ert-deftest git-gutter:joined-lines-leave-one-sign ()
  "Joining lines deletes the overlays that no longer start a line."
  (dolist (visual '(nil t))
    (git-gutter-test:with-lines
      (let ((git-gutter:visual-line visual)
            (git-gutter:unchanged-sign nil))
        (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 6)))
        ;; Join lines 3 to 6 into one line, as an undo of splits would.
        (goto-char (point-min))
        (forward-line 2)
        (dotimes (_ 3)
          (end-of-line)
          (delete-char 1))
        (should (equal (git-gutter-test:sign-lines) '((3 "="))))
        (dolist (ov (git-gutter-test:sign-overlays))
          (goto-char (overlay-start ov))
          (should (bolp)))
        ;; The next update draws the joined line once.
        (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 3)))
        (should (equal (git-gutter-test:sign-lines) '((3 "="))))))
    ;; Only the group's last overlay goes: join lines 5 and 6.
    (git-gutter-test:with-lines
      (let ((git-gutter:visual-line visual)
            (git-gutter:unchanged-sign nil))
        (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 6)))
        (goto-char (point-min))
        (forward-line 4)
        (end-of-line)
        (delete-char 1)
        ;; Same start, sign and number of lines: the old group is asked
        ;; whether it was edited, with its last overlay deleted.
        (git-gutter:update-diffinfo (list (git-gutter-test:hunk 'modified 3 6)))
        (should (equal (git-gutter-test:sign-lines)
                       '((3 "=") (4 "=") (5 "=") (6 "="))))))))

(ert-deftest git-gutter:update-diffinfo-other-view-function ()
  "With another view function, the clear function runs first."
  (git-gutter-test:with-lines
    (let* ((calls nil)
           (git-gutter:clear-function (lambda () (push 'clear calls)))
           (git-gutter:view-diff-function (lambda (_) (push 'view calls))))
      (git-gutter:update-diffinfo nil)
      (should (equal calls '(view clear))))))

;; Staged signs.

(defun git-gutter-test:write-lines (file lines)
  "Write LINES, a list of strings, to FILE, one per line."
  (with-temp-file file
    (dolist (line lines) (insert line "\n"))))

(defun git-gutter-test:hunks-with-staged (setup)
  "Commit f.txt with lines 1..10, call SETUP, and return the hunks.
SETUP changes, stages and commits files in `default-directory'.  The
result lists (TYPE START-LINE END-LINE) for each hunk, with staged signs
on."
  (let (result)
    (with-temporary-directory
     (lambda ()
       (git-gutter-test:git "init" "-q")
       (git-gutter-test:write-lines "f.txt" (mapcar #'number-to-string (number-sequence 1 10)))
       (git-gutter-test:git "add" "f.txt")
       (git-gutter-test:git "commit" "-q" "-m" "init")
       (funcall setup)
       (let* ((git-gutter:staged-sign "*")
              (buf (find-file-noselect (expand-file-name "f.txt"))))
         (unwind-protect
             (with-current-buffer buf
               (git-gutter-mode 1)
               (with-timeout (10 (error "git-gutter did not finish"))
                 (while (not git-gutter:enabled)
                   (accept-process-output nil 0.1)))
               (setq result
                     (mapcar (lambda (h)
                               (list (git-gutter-hunk-type h)
                                     (git-gutter-hunk-start-line h)
                                     (git-gutter-hunk-end-line h)))
                             git-gutter:diffinfos)))
           (kill-buffer buf)))))
    result))

(ert-deftest git-gutter:staged-sign-with-unstaged-lines-above ()
  "A staged change keeps its line when unstaged lines are added above it."
  (should (equal (git-gutter-test:hunks-with-staged
                  (lambda ()
                    (git-gutter-test:write-lines
                     "f.txt" '("1" "2" "3" "4" "5" "6" "7" "EIGHT" "9" "10"))
                    (git-gutter-test:git "add" "f.txt")
                    (git-gutter-test:write-lines
                     "f.txt" '("new1" "new2" "new3"
                               "1" "2" "3" "4" "5" "6" "7" "EIGHT" "9" "10"))))
                 '((added 1 3) (staged 11 11)))))

(ert-deftest git-gutter:staged-sign-line-changed-again ()
  "A staged line that is changed again shows the unstaged sign only."
  (should (equal (git-gutter-test:hunks-with-staged
                  (lambda ()
                    (git-gutter-test:write-lines
                     "f.txt" '("1" "2" "3" "4" "FIVE" "6" "7" "8" "9" "10"))
                    (git-gutter-test:git "add" "f.txt")
                    (git-gutter-test:write-lines
                     "f.txt" '("1" "2" "3" "4" "five" "6" "7" "8" "9" "10"))))
                 '((modified 5 5)))))

(ert-deftest git-gutter:staged-sign-off-by-default ()
  "Without `git-gutter:staged-sign', a staged change shows no sign."
  (let (hunks)
    (with-temporary-directory
     (lambda ()
       (git-gutter-test:git "init" "-q")
       (git-gutter-test:write-lines "f.txt" '("1" "2" "3"))
       (git-gutter-test:git "add" "f.txt")
       (git-gutter-test:git "commit" "-q" "-m" "init")
       (git-gutter-test:write-lines "f.txt" '("1" "TWO" "3"))
       (git-gutter-test:git "add" "f.txt")
       (let ((buf (find-file-noselect (expand-file-name "f.txt"))))
         (unwind-protect
             (with-current-buffer buf
               (should-not git-gutter:staged-sign)
               (git-gutter-mode 1)
               (with-timeout (10 (error "git-gutter did not finish"))
                 (while (not git-gutter:enabled)
                   (accept-process-output nil 0.1)))
               (setq hunks git-gutter:diffinfos))
           (kill-buffer buf)))))
    (should-not hunks)))

(ert-deftest git-gutter:staged-hunks ()
  "Lines changed since HEAD but not unstaged become staged hunks."
  (let ((staged (git-gutter:staged-hunks
                 (list (make-git-gutter-hunk :type 'modified :content ""
                                             :start-line 5 :end-line 10))
                 (list (make-git-gutter-hunk :type 'modified :content ""
                                             :start-line 7 :end-line 8)))))
    (should (equal (mapcar (lambda (h)
                             (list (git-gutter-hunk-type h)
                                   (git-gutter-hunk-start-line h)
                                   (git-gutter-hunk-end-line h)))
                           staged)
                   '((staged 5 6) (staged 9 10))))))

(ert-deftest git-gutter:staged-hunk-commands ()
  "Hunk commands leave a staged hunk alone; statistics skip it."
  (with-temp-buffer
    (insert "1\n2\n3\n")
    (setq-local git-gutter:diffinfos
                (list (make-git-gutter-hunk :type 'staged :content "@@ -2 +2 @@\n-two\n+2"
                                            :start-line 2 :end-line 2)))
    (goto-char (point-min))
    (forward-line 1)
    (let ((git-gutter:ask-p nil)
          (called nil))
      (should (equal (git-gutter:query-action
                      "Revert" (lambda (_) (setq called t)) #'ignore)
                     "Hunk is already staged"))
      (should-not called))
    (should (equal (git-gutter:statistic) '(0 . 0)))))

(ert-deftest git-gutter:live-update-through-symlink ()
  "Live update works when the file's directory is reached through a symlink."
  (with-temporary-directory
   (lambda ()
     (make-directory "real/repo" t)
     (skip-unless (ignore-errors (make-symbolic-link "real" "link") t))
     (let ((default-directory (file-name-as-directory (expand-file-name "real/repo"))))
       (git-gutter-test:git "init" "-q")
       (git-gutter-test:write-lines "f.txt" '("1" "2" "3"))
       (git-gutter-test:git "add" "f.txt")
       (git-gutter-test:git "commit" "-q" "-m" "init"))
     (let* ((file (expand-file-name "link/repo/f.txt"))
            (buf (find-file-noselect file)))
       (unwind-protect
           (with-current-buffer buf
             (git-gutter-mode 1)
             (with-timeout (10 (error "git-gutter did not finish"))
               (while (not git-gutter:enabled)
                 (accept-process-output nil 0.1)))
             (goto-char (point-min))
             (delete-region (point) (line-end-position))
             (insert "ONE")
             (git-gutter:live-update)
             (with-timeout (10 (error "live update did not finish"))
               (while git-gutter--live-update-process
                 (accept-process-output nil 0.1)))
             (should (equal (mapcar #'git-gutter-hunk-start-line git-gutter:diffinfos)
                            '(1))))
         (with-current-buffer buf (set-buffer-modified-p nil))
         (kill-buffer buf))))))

;; Live update reuses the repository root and the original version.

(defun git-gutter-test:live-update-and-wait ()
  "Change the first line, run a live update, and wait for its diff."
  (goto-char (point-min))
  (insert "x")
  (git-gutter:live-update)
  (with-timeout (10 (error "live update did not finish"))
    (while git-gutter--live-update-process
      (accept-process-output nil 0.1))))

(ert-deftest git-gutter:live-update-cache ()
  "Live update runs `git show' once, until a full update clears the cache."
  (git-gutter-test:with-file-in-repo
    (let ((shows 0))
      (cl-letf* ((process-file-orig (symbol-function 'process-file))
                 ((symbol-function 'process-file)
                  (lambda (program &rest args)
                    (when (and (equal program "git") (member "show" args))
                      (setq shows (1+ shows)))
                    (apply process-file-orig program args))))
        (git-gutter-test:live-update-and-wait)
        (git-gutter-test:live-update-and-wait)
        (should (= shows 1))
        (should (equal (mapcar #'git-gutter-hunk-start-line git-gutter:diffinfos) '(1)))
        (let ((original (cdr git-gutter:live-update-cache)))
          (should (file-exists-p original))
          (git-gutter)
          (should-not git-gutter:live-update-cache)
          (should-not (file-exists-p original)))
        (with-timeout (10 (error "git-gutter did not finish"))
          (while (not git-gutter:enabled)
            (accept-process-output nil 0.1)))
        (git-gutter-test:live-update-and-wait)
        (should (= shows 2)))
      (set-buffer-modified-p nil))))

(ert-deftest git-gutter:live-update-start-revision ()
  "With a start revision, live update compares the buffer with that revision."
  (with-temporary-directory
   (lambda ()
     (git-gutter-test:git "init" "-q")
     (git-gutter-test:write-lines "f.txt" '("1" "2" "3" "4" "5"))
     (git-gutter-test:git "add" "f.txt")
     (git-gutter-test:git "commit" "-q" "-m" "init")
     (git-gutter-test:write-lines "f.txt" '("1" "TWO" "3" "4" "5"))
     (git-gutter-test:git "commit" "-q" "-a" "-m" "second")
     ;; Open the file after the commits: on Windows, editing a buffer
     ;; whose file changed on disk asks about the conflict, also after
     ;; `revert-buffer'.
     (let ((buf (find-file-noselect (expand-file-name "f.txt"))))
       (unwind-protect
           (with-current-buffer buf
             (git-gutter-mode 1)
             (git-gutter-test:wait-for-full-update)
             (git-gutter:set-start-revision "HEAD^")
             (git-gutter-test:wait-for-full-update)
             (goto-char (point-min))
             (forward-line 3)
             (delete-region (point) (line-end-position))
             (insert "FOUR")
             (git-gutter:live-update)
             (with-timeout (10 (error "live update did not finish"))
               (while git-gutter--live-update-process
                 (accept-process-output nil 0.1)))
             (should (equal (mapcar (lambda (h)
                                      (list (git-gutter-hunk-type h)
                                            (git-gutter-hunk-start-line h)))
                                    git-gutter:diffinfos)
                            '((modified 2) (modified 4)))))
         (with-current-buffer buf (set-buffer-modified-p nil))
         (kill-buffer buf))))))

(ert-deftest git-gutter:set-start-revision-during-diff ()
  "Setting the start revision while a diff runs shows that revision's signs."
  (dolist (staged '(nil t))
    (let ((git-gutter:staged-sign (and staged "S")))
      (git-gutter-test:with-file-in-repo
        (git-gutter-test:write-lines "f.txt" '("1" "2" "3"))
        (git-gutter-test:git "commit" "-q" "-a" "-m" "second")
        (revert-buffer t t)
        (git-gutter-test:wait-for-full-update)
        (git-gutter)
        (should (get-buffer (git-gutter:diff-process-buffer (git-gutter:base-file))))
        (git-gutter:set-start-revision "HEAD^")
        (git-gutter-test:wait-for-full-update)
        (should (equal (mapcar (lambda (h)
                                 (list (git-gutter-hunk-type h)
                                       (git-gutter-hunk-start-line h)))
                               git-gutter:diffinfos)
                       '((added 2))))))))

(defun git-gutter-test:wait-for-full-update ()
  "Wait until the diff process of `git-gutter' has finished."
  (with-timeout (10 (error "git-gutter did not finish"))
    (while (get-buffer (git-gutter:diff-process-buffer (git-gutter:base-file)))
      (accept-process-output nil 0.1))))

(ert-deftest git-gutter:live-update-narrowed ()
  "Live update diffs the whole buffer, also when it is narrowed."
  (git-gutter-test:with-file-in-repo
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert "1\n2\n3\n4\n5\n")
      (save-buffer))
    ;; `save-buffer' started a full update.  Its result would replace the
    ;; live update's if it came later.
    (git-gutter-test:wait-for-full-update)
    (git-gutter-test:git "commit" "-q" "-a" "-m" "five lines")
    (goto-char (point-min))
    (forward-line 2)
    (narrow-to-region (point) (progn (forward-line 2) (point)))
    (git-gutter-test:live-update-and-wait)
    (should (equal (mapcar (lambda (hunk)
                             (list (git-gutter-hunk-type hunk)
                                   (git-gutter-hunk-start-line hunk)
                                   (git-gutter-hunk-end-line hunk)))
                           git-gutter:diffinfos)
                   '((modified 3 3))))
    (widen)
    (should (equal (buffer-string) "1\n2\nx3\n4\n5\n"))
    (set-buffer-modified-p nil)))

(ert-deftest git-gutter:late-full-update-ignored ()
  "A full update that finishes after a later live update is ignored."
  (git-gutter-test:with-file-in-repo
    (cl-letf (((symbol-function 'git-gutter:start-diff-process1)
               ;; A diff that finishes after 1 s with a hunk for lines 1-2.
               (lambda (_file proc-buf)
                 (start-file-process
                  "git-gutter" proc-buf
                  (expand-file-name invocation-name invocation-directory)
                  "-Q" "--batch" "--eval"
                  "(progn (sleep-for 1) (princ \"@@ -1 +1,2 @@\\n\"))"))))
      (git-gutter)
      (git-gutter-test:live-update-and-wait)
      (git-gutter-test:wait-for-full-update))
    (should (equal (mapcar (lambda (hunk)
                             (list (git-gutter-hunk-type hunk)
                                   (git-gutter-hunk-start-line hunk)
                                   (git-gutter-hunk-end-line hunk)))
                           git-gutter:diffinfos)
                   '((modified 1 1))))
    (set-buffer-modified-p nil)))

(defun git-gutter-test:hunk-list ()
  "(TYPE START-LINE END-LINE) for each hunk in `git-gutter:diffinfos'."
  (mapcar (lambda (hunk)
            (list (git-gutter-hunk-type hunk)
                  (git-gutter-hunk-start-line hunk)
                  (git-gutter-hunk-end-line hunk)))
          git-gutter:diffinfos))

(defun git-gutter-test:wait-for-live-update ()
  "Wait until no live update is running or due."
  (with-timeout (10 (error "live update did not finish"))
    (while (or git-gutter--live-update-pending git-gutter--live-update-process)
      (accept-process-output nil 0.1))))

(ert-deftest git-gutter:live-update-one-temp-file ()
  "Live update writes the buffer to one file, and runs again if it was due."
  (let ((temporary-file-directory
         (file-name-as-directory (make-temp-file "git-gutter-tmp" t))))
    (unwind-protect
        (progn
          (git-gutter-test:with-file-in-repo
            (should-not git-gutter--live-update-file)
            (goto-char (point-min))
            (insert "x")
            (git-gutter:live-update)
            ;; The first diff is still running: this update is only noted.
            (goto-char (point-max))
            (insert "new\n")
            (git-gutter:live-update)
            (should git-gutter--live-update-pending)
            (git-gutter-test:wait-for-live-update)
            ;; The first diff alone gives ((modified 1 1)).
            (should (equal (git-gutter-test:hunk-list) '((modified 1 2))))
            (should (equal (directory-files temporary-file-directory t
                                            "\\`git-gutter-cur")
                           (list git-gutter--live-update-file)))
            (set-buffer-modified-p nil))
          ;; `git-gutter-test:with-file-in-repo' killed the buffer.
          (should-not (directory-files temporary-file-directory nil
                                       "\\`git-gutter-")))
      (delete-directory temporary-file-directory t))))

(ert-deftest git-gutter:kill-emacs-deletes-temp-files ()
  "`kill-emacs-hook' deletes the cached original and the buffer's copy."
  (git-gutter-test:with-file-in-repo
    (should (memq #'git-gutter--delete-temp-files kill-emacs-hook))
    (git-gutter-test:live-update-and-wait)
    (let ((original (cdr git-gutter:live-update-cache))
          (copy git-gutter--live-update-file))
      (should (file-exists-p original))
      (should (file-exists-p copy))
      (git-gutter--delete-temp-files)
      (should-not (file-exists-p original))
      (should-not (file-exists-p copy))
      (should-not git-gutter:live-update-cache)
      (should-not git-gutter--live-update-file))
    (set-buffer-modified-p nil)))

(ert-deftest git-gutter:change-major-mode-deletes-temp-files ()
  "A new major mode deletes live update's files before it kills the cache."
  (git-gutter-test:with-file-in-repo
    (git-gutter-test:live-update-and-wait)
    (let ((original (cdr git-gutter:live-update-cache))
          (copy git-gutter--live-update-file))
      (should (file-exists-p original))
      (should (file-exists-p copy))
      (fundamental-mode)
      (should-not (file-exists-p original))
      (should-not (file-exists-p copy)))
    (set-buffer-modified-p nil)))

(ert-deftest git-gutter:live-update-same-file-name ()
  "Live updates of two files with the same name do not wait for each other."
  (with-temporary-directory
   (lambda ()
     (git-gutter-test:git "init" "-q")
     (make-directory "a")
     (make-directory "b")
     (with-temp-file "a/f.txt" (insert "1\n"))
     (with-temp-file "b/f.txt" (insert "1\n"))
     (git-gutter-test:git "add" ".")
     (git-gutter-test:git "commit" "-q" "-m" "init")
     (let ((bufs (list (find-file-noselect (expand-file-name "a/f.txt"))
                       (find-file-noselect (expand-file-name "b/f.txt")))))
       (unwind-protect
           (progn
             (dolist (buf bufs)
               (with-current-buffer buf
                 (git-gutter-mode 1)
                 (with-timeout (10 (error "git-gutter did not finish"))
                   (while (not git-gutter:enabled)
                     (accept-process-output nil 0.1)))))
             (dolist (buf bufs)
               (with-current-buffer buf
                 (goto-char (point-min))
                 (insert "x")
                 ;; B's live update starts while A's diff still runs.
                 (git-gutter:live-update)
                 (should-not git-gutter--live-update-pending)))
             (dolist (buf bufs)
               (with-current-buffer buf
                 (git-gutter-test:wait-for-live-update)
                 (should (equal (git-gutter-test:hunk-list) '((modified 1 1))))
                 (set-buffer-modified-p nil))))
         (mapc #'kill-buffer bufs))))))

(ert-deftest git-gutter:killing-clone-keeps-full-update ()
  "Killing a clone does not stop the base buffer's full update."
  (git-gutter-test:with-file-in-repo
    (let ((clone (clone-indirect-buffer nil nil)))
      (goto-char (point-min))
      (insert "x")
      (save-buffer)
      ;; `save-buffer' started a full update.
      (should (get-buffer (git-gutter:diff-process-buffer (git-gutter:base-file))))
      (kill-buffer clone)
      (should (get-buffer (git-gutter:diff-process-buffer (git-gutter:base-file))))
      (git-gutter-test:wait-for-full-update)
      (should (equal (git-gutter-test:hunk-list) '((modified 1 1)))))))

(defmacro git-gutter-test:with-and-without-indirect-advice (&rest body)
  "Run BODY twice: with the advice on `make-indirect-buffer', and without.
Natively compiled callers of `make-indirect-buffer' may skip the advice."
  (declare (indent 0))
  `(dolist (advice '(t nil))
     (unless advice
       (advice-remove 'make-indirect-buffer #'git-gutter:make-indirect-buffer))
     (unwind-protect
         (progn ,@body)
       (advice-add 'make-indirect-buffer :around #'git-gutter:make-indirect-buffer))))

(ert-deftest git-gutter:clone-has-own-temp-files ()
  "Killing a clone does not delete the base buffer's live update files."
  (git-gutter-test:with-and-without-indirect-advice
    (git-gutter-test:with-file-in-repo
      (git-gutter-test:live-update-and-wait)
      (let ((original (cdr git-gutter:live-update-cache))
            (copy git-gutter--live-update-file))
        (kill-buffer (clone-indirect-buffer nil nil))
        (should (file-exists-p original))
        (should (file-exists-p copy)))
      (goto-char (point-max))
      (insert "new\n")
      (git-gutter:live-update)
      (git-gutter-test:wait-for-live-update)
      (should (equal (git-gutter-test:hunk-list) '((modified 1 2))))
      (set-buffer-modified-p nil))))

(ert-deftest git-gutter:clone-live-update-does-not-wait ()
  "A base buffer and its clone run their live updates at the same time.
Each has its own files."
  (git-gutter-test:with-and-without-indirect-advice
    (git-gutter-test:with-file-in-repo
      (git-gutter-test:live-update-and-wait)
      (let* ((base (current-buffer))
             (clone (clone-indirect-buffer nil nil)))
        (unwind-protect
            (progn
              (goto-char (point-min))
              (insert "x")
              (git-gutter:live-update)
              (with-current-buffer clone
                (setq git-gutter:enabled t
                      git-gutter:last-chars-modified-tick nil)
                (git-gutter:live-update)
                (should-not git-gutter--live-update-pending)
                ;; The diff may already have exited: test only that the
                ;; clone started its own.
                (should (processp git-gutter--live-update-process))
                (should-not (eq git-gutter--live-update-process
                                (buffer-local-value 'git-gutter--live-update-process
                                                    base))))
              (should-not (equal (buffer-local-value 'git-gutter--live-update-file clone)
                                 git-gutter--live-update-file))
              (should-not (equal (buffer-local-value 'git-gutter:live-update-cache clone)
                                 git-gutter:live-update-cache))
              (dolist (buf (list (current-buffer) clone))
                (with-current-buffer buf
                  (git-gutter-test:wait-for-live-update)
                  (should (equal (git-gutter-test:hunk-list) '((modified 1 1)))))))
          (kill-buffer clone)))
      (should (file-exists-p (cdr git-gutter:live-update-cache)))
      (set-buffer-modified-p nil))))

(ert-deftest git-gutter:update-diffinfo-random-edits-through-clone ()
  "Edits made in a clone do not leave wrong signs in the base buffer.
The base buffer does not see them in its `after-change-functions'."
  (random "git-gutter-clone")
  (git-gutter-test:with-and-without-indirect-advice
    (dolist (visual '(nil t))
      (git-gutter-test:with-lines
        (let ((git-gutter:visual-line visual)
              (git-gutter:unchanged-sign ".")
              (clone (clone-indirect-buffer nil nil))
              (hunks nil))
          (unwind-protect
              (dotimes (_ 100)
                (with-current-buffer clone
                  (dotimes (_ (random 3))
                    (goto-char (1+ (random (buffer-size))))
                    (pcase (random 4)
                      (0 (insert "ab"))
                      (1 (insert "\n"))
                      (2 (insert "x\ny\n"))
                      (3 (delete-region (point) (min (point-max) (+ (point) (random 6))))))))
                (setq hunks (if (and hunks (zerop (random 2)))
                                hunks
                              (git-gutter-test:random-hunks
                               (line-number-at-pos (point-max)))))
                (let ((text (buffer-string)))
                  (git-gutter:update-diffinfo hunks)
                  (let ((incremental (prin1-to-string (git-gutter-test:sign-state))))
                    (with-temp-buffer
                      (insert text)
                      (git-gutter:update-diffinfo hunks)
                      (should (equal incremental
                                     (prin1-to-string (git-gutter-test:sign-state))))))))
            (kill-buffer clone)))))))

(ert-deftest git-gutter:write-current-content-coding ()
  "The current content is written in `buffer-file-coding-system'."
  (let ((file (make-temp-file "git-gutter-test")))
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-coding-system 'iso-latin-1-unix)
          (insert "\u00e9\n\u6f22\n")
          (git-gutter:write-current-content file)
          (should (equal (with-temp-buffer
                           (set-buffer-multibyte nil)
                           (insert-file-contents-literally file)
                           (buffer-string))
                         "\351\n \n")))
      (delete-file file))))

(ert-deftest git-gutter:live-update-cache-deleted-on-kill ()
  "Killing the buffer deletes the cached original version."
  (let (original)
    (git-gutter-test:with-file-in-repo
      (git-gutter-test:live-update-and-wait)
      (setq original (cdr git-gutter:live-update-cache))
      (should (file-exists-p original))
      (set-buffer-modified-p nil))
    (should-not (file-exists-p original))))

(ert-deftest git-gutter:live-update-keeps-signs-when-diff-fails ()
  "When diff fails, live update keeps the signs it has."
  (git-gutter-test:with-file-in-repo
    (git-gutter-test:live-update-and-wait)
    (should (equal (mapcar #'git-gutter-hunk-start-line git-gutter:diffinfos) '(1)))
    ;; Remove the original version behind the cache's back: diff exits 2.
    (delete-file (cdr git-gutter:live-update-cache))
    (git-gutter-test:live-update-and-wait)
    (should (equal (mapcar #'git-gutter-hunk-start-line git-gutter:diffinfos) '(1)))
    (set-buffer-modified-p nil)))

;; `write-file' gives the buffer a new file name, maybe in another repository.

(ert-deftest git-gutter:write-file-out-of-repository ()
  "Writing the buffer to a file outside every repository turns the mode off."
  (let ((outside (make-temp-file "git-gutter-test-" t)))
    (unwind-protect
        (git-gutter-test:with-file-in-repo
          (git-gutter-test:live-update-and-wait)
          (write-file (expand-file-name "g.txt" outside))
          (should-not git-gutter-mode)
          (should-not git-gutter:vcs-type)
          (should-not git-gutter:live-update-cache)
          (insert "y")
          (git-gutter:live-update))
      (delete-directory outside t))))

(ert-deftest git-gutter:write-file-to-another-repository ()
  "Writing the buffer into another repository uses that repository."
  (let ((other (file-name-as-directory (make-temp-file "git-gutter-test-" t))))
    (unwind-protect
        (git-gutter-test:with-file-in-repo
          (let ((default-directory other))
            (git-gutter-test:git "init" "-q"))
          (write-file (expand-file-name "g.txt" other))
          (should git-gutter-mode)
          (git-gutter-test:wait-for-full-update)
          (git-gutter-test:live-update-and-wait)
          (should (equal (car git-gutter:live-update-cache)
                         (file-truename other)))
          (set-buffer-modified-p nil))
      (delete-directory other t))))

(ert-deftest git-gutter:live-update-without-repository ()
  "Live update does nothing when the repository is gone."
  (git-gutter-test:with-file-in-repo
    (delete-directory ".git" t)
    (goto-char (point-min))
    (insert "x")
    (git-gutter:live-update)
    (should (equal git-gutter:live-update-cache '(nil . nil)))
    (should-not git-gutter--live-update-process)
    (set-buffer-modified-p nil)))

(ert-deftest git-gutter:live-update-interval ()
  "nil, 0 and negative values of `git-gutter:update-interval' mean off."
  (dolist (case '((nil . nil) (0 . nil) (-1 . nil) (0.1 . 0.1) (2 . 2)))
    (let ((git-gutter:update-interval (car case)))
      (should (equal (git-gutter:live-update-interval) (cdr case))))))

(ert-deftest git-gutter:update-interval-nil ()
  "With the default nil, the mode turns on and starts no timer."
  (should-not (default-value 'git-gutter:update-interval))
  (let ((git-gutter:update-interval nil)
        (git-gutter:update-timer nil))
    (git-gutter-test:with-file-in-repo
      (should git-gutter-mode)
      (should-not git-gutter:update-timer)
      (should-error (git-gutter:start-update-timer) :type 'user-error))))

(ert-deftest git-gutter:update-interval-watcher ()
  "Setting `git-gutter:update-interval' restarts or cancels the timer."
  (let ((old (default-value 'git-gutter:update-interval))
        (git-gutter:update-timer nil))
    (unwind-protect
        (progn
          ;; No buffer has the mode on: the mode starts the timer later.
          (setq git-gutter:update-interval 2)
          (should-not git-gutter:update-timer)
          (git-gutter-test:with-file-in-repo
            (let ((timer git-gutter:update-timer))
              (should (timerp timer))
              (should (= (float-time (timer--time timer)) 2))
              (setq git-gutter:update-interval 0.5)
              (should (timerp git-gutter:update-timer))
              (should (= (float-time (timer--time git-gutter:update-timer)) 0.5))
              (should-not (memq timer timer-idle-list))
              (setq timer git-gutter:update-timer)
              (setq git-gutter:update-interval nil)
              (should-not git-gutter:update-timer)
              (should-not (memq timer timer-idle-list))
              ;; A `let' binding leaves the timer alone.
              (let ((git-gutter:update-interval 1))
                (should-not git-gutter:update-timer)))))
      (when git-gutter:update-timer
        (cancel-timer git-gutter:update-timer))
      (setq git-gutter:update-timer nil)
      (setq git-gutter:update-interval old))))

(ert-deftest git-gutter:update-hooks-watcher ()
  "Setting `git-gutter:update-hooks' changes the hooks of enabled buffers."
  (let ((old (default-value 'git-gutter:update-hooks)))
    (unwind-protect
        (git-gutter-test:with-file-in-repo
          (should (memq 'git-gutter after-revert-hook))
          (setq git-gutter:update-hooks '(after-save-hook))
          (should (memq 'git-gutter after-save-hook))
          (should-not (memq 'git-gutter after-revert-hook))
          (setq git-gutter:update-hooks '(after-revert-hook))
          (should-not (memq 'git-gutter after-save-hook))
          (should (memq 'git-gutter after-revert-hook))
          ;; Turning the mode off removes the hooks that it added.
          (git-gutter-mode -1)
          (should-not (memq 'git-gutter after-revert-hook)))
      (setq git-gutter:update-hooks old))))

(ert-deftest git-gutter:statistic-matches-git ()
  "`git-gutter:statistic' counts the lines that `git diff --numstat' counts."
  (with-temporary-directory
   (lambda ()
     (git-gutter-test:git "init" "-q")
     (git-gutter-test:write-lines "f.txt" (mapcar #'number-to-string (number-sequence 1 10)))
     (git-gutter-test:git "add" "f.txt")
     (git-gutter-test:git "commit" "-q" "-m" "init")
     ;; Delete lines 2-4, change line 6, add two lines after line 8.
     (git-gutter-test:write-lines "f.txt" '("1" "5" "SIX" "7" "8" "new1" "new2" "9" "10"))
     (let* ((numstat (split-string (git-gutter-test:git "diff" "--numstat" "f.txt")))
            (expected (cons (string-to-number (nth 0 numstat))
                            (string-to-number (nth 1 numstat))))
            (buf (find-file-noselect (expand-file-name "f.txt"))))
       (should (equal expected '(3 . 4)))
       (unwind-protect
           (with-current-buffer buf
             (git-gutter-mode 1)
             (with-timeout (10 (error "git-gutter did not finish"))
               (while (not git-gutter:enabled)
                 (accept-process-output nil 0.1)))
             (should (equal (mapcar #'git-gutter-hunk-type git-gutter:diffinfos)
                            '(deleted modified added)))
             (should (equal (git-gutter:statistic) expected)))
         (kill-buffer buf))))))

;; jj backend.  These tests need the jj program and skip without it,
;; unless GIT_GUTTER_TEST_REQUIRE_JJ is set, as in the CI jobs that
;; install jj; then a missing jj fails the tests.

(defun git-gutter-test:require-jj ()
  "Skip the current test if jj is missing, or fail if CI requires jj."
  (unless (executable-find "jj")
    (when (getenv "GIT_GUTTER_TEST_REQUIRE_JJ")
      (error "GIT_GUTTER_TEST_REQUIRE_JJ is set, but jj is not installed"))
    (ert-skip "jj is not installed")))

(defmacro git-gutter-test:with-jj-repo (&rest body)
  "Run BODY in a new jj repository, with jj configured only by the test."
  (declare (indent 0))
  `(with-temporary-directory
    (lambda ()
      (let ((process-environment (copy-sequence process-environment)))
        (with-temp-file "jj-config.toml")
        (setenv "JJ_CONFIG" (expand-file-name "jj-config.toml"))
        (setenv "JJ_USER" "test")
        (setenv "JJ_EMAIL" "test@example.com")
        (make-directory "repo")
        (let ((default-directory (file-name-as-directory (expand-file-name "repo"))))
          (git-gutter-test:jj "git" "init" ".")
          ,@body)))))

(defun git-gutter-test:jj (&rest args)
  "Run jj with ARGS in `default-directory'; signal an error on failure."
  (with-temp-buffer
    (unless (zerop (apply #'process-file "jj" nil t nil args))
      (error "jj %S failed: %s" args (buffer-string)))
    (buffer-string)))

(defun git-gutter-test:jj-hunks (file &optional change-buffer)
  "Open FILE with the jj backend and return its hunks as (TYPE START-LINE).
With CHANGE-BUFFER, call it in the buffer and run a live update."
  (let* ((git-gutter:handled-backends '(jj))
         (buf (find-file-noselect file)))
    (unwind-protect
        (with-current-buffer buf
          (git-gutter-mode 1)
          (with-timeout (10 (error "git-gutter did not finish"))
            (while (not git-gutter:enabled)
              (accept-process-output nil 0.1)))
          (when change-buffer
            (funcall change-buffer)
            (git-gutter:live-update)
            (with-timeout (10 (error "live update did not finish"))
              (while git-gutter--live-update-process
                (accept-process-output nil 0.1))))
          (mapcar (lambda (h)
                    (list (git-gutter-hunk-type h) (git-gutter-hunk-start-line h)))
                  git-gutter:diffinfos))
      (with-current-buffer buf (set-buffer-modified-p nil))
      (kill-buffer buf))))

(ert-deftest git-gutter:jj-diff-saved-change ()
  "A saved change shows, also in a subdirectory file with parentheses."
  (git-gutter-test:require-jj)
  (git-gutter-test:with-jj-repo
    (make-directory "sub dir")
    (git-gutter-test:write-lines "sub dir/a (1).txt" '("1" "2" "3" "4" "5"))
    (git-gutter-test:jj "commit" "-m" "init")
    (git-gutter-test:write-lines "sub dir/a (1).txt" '("1" "2" "THREE" "4" "5"))
    (should (equal (git-gutter-test:jj-hunks (expand-file-name "sub dir/a (1).txt"))
                   '((modified 3))))))

(ert-deftest git-gutter:jj-start-revision ()
  "With a start revision, the file is compared with that revision."
  (git-gutter-test:require-jj)
  (git-gutter-test:with-jj-repo
    (git-gutter-test:write-lines "f.txt" '("1" "2" "3" "4" "5"))
    (git-gutter-test:jj "commit" "-m" "init")
    (git-gutter-test:write-lines "f.txt" '("1" "TWO" "3" "4" "5"))
    (git-gutter-test:jj "commit" "-m" "second")
    (git-gutter-test:write-lines "f.txt" '("1" "TWO" "3" "FOUR" "5"))
    (let ((git-gutter:start-revision "@--"))
      (should (equal (git-gutter-test:jj-hunks (expand-file-name "f.txt"))
                     '((modified 2) (modified 4)))))))

(ert-deftest git-gutter:jj-live-update ()
  "Live update shows an unsaved change."
  (git-gutter-test:require-jj)
  (git-gutter-test:with-jj-repo
    (make-directory "sub")
    (git-gutter-test:write-lines "sub/f.txt" '("1" "2" "3" "4" "5"))
    (git-gutter-test:jj "commit" "-m" "init")
    (should (equal (git-gutter-test:jj-hunks
                    (expand-file-name "sub/f.txt")
                    (lambda ()
                      (goto-char (point-min))
                      (delete-region (point) (line-end-position))
                      (insert "ONE")))
                   '((modified 1))))))

(ert-deftest git-gutter:jj-live-update-start-revision ()
  "With a start revision, live update compares the buffer with that revision."
  (git-gutter-test:require-jj)
  (git-gutter-test:with-jj-repo
    (git-gutter-test:write-lines "f.txt" '("1" "2" "3" "4" "5"))
    (git-gutter-test:jj "commit" "-m" "init")
    (git-gutter-test:write-lines "f.txt" '("1" "TWO" "3" "4" "5"))
    (git-gutter-test:jj "commit" "-m" "second")
    (let ((git-gutter:start-revision "@--"))
      (should (equal (git-gutter-test:jj-hunks
                      (expand-file-name "f.txt")
                      (lambda ()
                        (goto-char (point-min))
                        (forward-line 3)
                        (delete-region (point) (line-end-position))
                        (insert "FOUR")))
                     '((modified 2) (modified 4)))))))

;; The popup buffer follows point.

(defun git-gutter-test:content-hunk (type start end content)
  (make-git-gutter-hunk :type type :content content
                        :start-line start :end-line end))

(defmacro git-gutter-test:with-popup (&rest body)
  "Run BODY in a shown buffer with lines 1..10 and three hunks.
The hunks are lines 2-3 (\"A\"), a deleted hunk at line 5 (\"B\") and
line 8 (\"C\").  BODY starts with point on line 2 and the popup buffer
showing hunk A in a window."
  (declare (indent 0))
  `(let ((post-command-hook nil)
         (git-gutter--popup-last-line nil))
     (git-gutter-test:with-shown-buffer
       (dotimes (i 10) (insert (format "%d\n" (1+ i))))
       (setq-local git-gutter:diffinfos
                   (list (git-gutter-test:content-hunk 'modified 2 3 "A")
                         (git-gutter-test:content-hunk 'deleted 5 nil "B")
                         (git-gutter-test:content-hunk 'added 8 8 "C")))
       (goto-char (point-min))
       (forward-line 1)
       (unwind-protect
           (progn
             (git-gutter:popup-hunk)
             ,@body)
         (let ((popup (get-buffer git-gutter:popup-buffer)))
           (when popup
             (dolist (win (get-buffer-window-list popup nil t))
               (unless (one-window-p) (delete-window win)))
             (kill-buffer popup)))))))

(defun git-gutter-test:popup-text ()
  (with-current-buffer git-gutter:popup-buffer
    (buffer-string)))

(defun git-gutter-test:goto-line (line)
  (goto-char (point-min))
  (forward-line (1- line)))

(ert-deftest git-gutter:hunk-at-point ()
  "The hunk at point, or nil off every hunk."
  (with-temp-buffer
    (dotimes (i 10) (insert (format "%d\n" (1+ i))))
    (let ((hunks (list (git-gutter-test:content-hunk 'modified 2 3 "A")
                       (git-gutter-test:content-hunk 'deleted 5 nil "B"))))
      (cl-loop for (line . content) in '((1 . nil) (2 . "A") (3 . "A")
                                         (4 . nil) (5 . "B") (6 . "B")
                                         (7 . nil))
               do (git-gutter-test:goto-line line)
               (should (equal (let ((hunk (git-gutter--hunk-at-point hunks)))
                                (and hunk (git-gutter-hunk-content hunk)))
                              content)))
      (git-gutter-test:goto-line 1)
      (should-error (git-gutter:search-here-diffinfo hunks)))))

(ert-deftest git-gutter:popup-follows-point ()
  "The popup buffer shows the hunk point moves onto."
  (git-gutter-test:with-popup
    (should (get-buffer-window git-gutter:popup-buffer))
    (should (memq #'git-gutter--popup-follow post-command-hook))
    (should (equal (git-gutter-test:popup-text) "A\n"))
    (should-not (buffer-local-value 'cursor-in-non-selected-windows
                                    (get-buffer git-gutter:popup-buffer)))
    (git-gutter-test:goto-line 6)
    (git-gutter--popup-follow)
    (should (equal (git-gutter-test:popup-text) "B\n"))
    (git-gutter-test:goto-line 8)
    (git-gutter--popup-follow)
    (should (equal (git-gutter-test:popup-text) "C\n"))))

(ert-deftest git-gutter:popup-keeps-diff-mode ()
  "A redraw of the popup buffer does not turn on `diff-mode' again."
  (git-gutter-test:with-popup
    (let* ((runs 0)
           (count (lambda () (cl-incf runs))))
      (add-hook 'diff-mode-hook count)
      (unwind-protect
          (progn
            (git-gutter-test:goto-line 6)
            (git-gutter--popup-follow)
            (git-gutter-test:goto-line 4)
            (git-gutter--popup-follow)
            (should (= runs 0))
            (should (equal (git-gutter-test:popup-text) git-gutter-test:hint))
            (with-current-buffer git-gutter:popup-buffer
              (should buffer-read-only)
              (should view-mode)))
        (remove-hook 'diff-mode-hook count)))))

(ert-deftest git-gutter:popup-follow-same-content ()
  "New hunk structs with the same content do not redraw the popup buffer."
  (git-gutter-test:with-popup
    (let ((calls 0))
      (cl-letf* ((orig (symbol-function 'git-gutter--update-popup))
                 ((symbol-function 'git-gutter--update-popup)
                  (lambda (hunks) (cl-incf calls) (funcall orig hunks))))
        (setq git-gutter:diffinfos
              (mapcar #'copy-git-gutter-hunk git-gutter:diffinfos))
        (git-gutter-test:goto-line 3)
        (git-gutter--popup-follow)
        (should (= calls 0))
        (git-gutter-test:goto-line 5)
        (git-gutter--popup-follow)
        (should (= calls 1))))))

(ert-deftest git-gutter:popup-keeps-hunk-in-other-buffer ()
  "In another buffer, the popup buffer keeps its hunk."
  (git-gutter-test:with-popup
    (let ((source (current-buffer)))
      (with-temp-buffer
        (insert "x\ny\n")
        (setq-local git-gutter:diffinfos
                    (list (git-gutter-test:content-hunk 'added 1 2 "D")))
        (set-window-buffer nil (current-buffer))
        (git-gutter--popup-follow)
        (should (equal (git-gutter-test:popup-text) "A\n"))
        (set-window-buffer nil source)))))

(defun git-gutter-test:popup-header ()
  (buffer-local-value 'header-line-format (get-buffer git-gutter:popup-buffer)))

(defconst git-gutter-test:hint (concat git-gutter--popup-hint "\n")
  "The text of the popup buffer that shows no hunk.")

(ert-deftest git-gutter:popup-hint-outside-hunk ()
  "Off every hunk the popup buffer shows only the hint, as a comment of
`diff-mode', and its window stays."
  (git-gutter-test:with-popup
    (git-gutter-test:goto-line 4)
    (git-gutter--popup-follow)
    (should (equal (git-gutter-test:popup-text) git-gutter-test:hint))
    (should-not (git-gutter-test:popup-header))
    (with-current-buffer git-gutter:popup-buffer
      (should (derived-mode-p 'diff-mode))
      (should buffer-read-only)
      (should-not cursor-in-non-selected-windows)
      (font-lock-ensure)
      (should (eq (get-text-property 3 'face) 'font-lock-comment-face)))
    (should (get-buffer-window git-gutter:popup-buffer))
    (git-gutter-test:goto-line 2)
    (git-gutter--popup-follow)
    (should (equal (git-gutter-test:popup-text) "A\n"))
    (should-not (git-gutter-test:popup-header))))

(ert-deftest git-gutter:popup-hunk-off-every-hunk ()
  "Off every hunk, `git-gutter:popup-hunk' shows the empty popup window."
  (git-gutter-test:with-popup
    (delete-window (get-buffer-window git-gutter:popup-buffer))
    (git-gutter-test:goto-line 4)
    (git-gutter:popup-hunk)
    (should (get-buffer-window git-gutter:popup-buffer))
    (should (memq #'git-gutter--popup-follow post-command-hook))
    (should (equal (git-gutter-test:popup-text) git-gutter-test:hint))
    (git-gutter-test:goto-line 8)
    (git-gutter--popup-follow)
    (should (equal (git-gutter-test:popup-text) "C\n"))))

(ert-deftest git-gutter:popup-hunk-off-every-hunk-other-buffer ()
  "Off every hunk, the popup shows the hint, also if its hunk is from another buffer."
  (git-gutter-test:with-popup
    (let ((source (current-buffer)))
      (with-temp-buffer
        (insert "x\n")
        (set-window-buffer nil (current-buffer))
        (with-current-buffer git-gutter:popup-buffer
          (setq header-line-format "old header"))
        (git-gutter:popup-hunk)
        (should (get-buffer-window git-gutter:popup-buffer))
        (should (equal (git-gutter-test:popup-text) git-gutter-test:hint))
        (should-not (git-gutter-test:popup-header))
        (should (eq git-gutter--popup-source (current-buffer)))
        (set-window-buffer nil source)))))

(ert-deftest git-gutter:popup-region ()
  "With an active region, the popup shows all hunks that overlap it."
  (git-gutter-test:with-popup
    (let ((transient-mark-mode t))
      (git-gutter-test:select-lines 1 6)
      (git-gutter--popup-follow)
      (should (equal (git-gutter-test:popup-text) "A\nB\n"))
      (git-gutter:popup-hunk)
      (should (equal (git-gutter-test:popup-text) "A\nB\n"))
      (deactivate-mark)
      (git-gutter-test:goto-line 8)
      (git-gutter--popup-follow)
      (should (equal (git-gutter-test:popup-text) "C\n")))))

(ert-deftest git-gutter:popup-follow-stops-without-window ()
  "The hook removes itself when no window shows the popup buffer."
  (git-gutter-test:with-popup
    (delete-window (get-buffer-window git-gutter:popup-buffer))
    (git-gutter-test:goto-line 8)
    (git-gutter--popup-follow)
    (should-not (memq #'git-gutter--popup-follow post-command-hook))
    (should (equal (git-gutter-test:popup-text) "A\n"))))

;; `git-gutter-reveal-mode' shows the hunk at point in the buffer.

(defmacro git-gutter-test:with-reveal (&rest body)
  "Run BODY in a shown buffer with lines 1..10, three hunks and the mode on.
The hunks are lines 2-3 (\"A\"), line 5 (\"B\") and line 8 (\"A\").
BODY starts with point on line 1."
  (declare (indent 0))
  `(let ((git-gutter:reveal-delay 0)
         (git-gutter--reveal-timer nil))
     (git-gutter-test:with-lines
       (set-window-buffer nil (current-buffer))
       (setq-local git-gutter:diffinfos
                   (list (git-gutter-test:content-hunk 'modified 2 3 "A")
                         (git-gutter-test:content-hunk 'deleted 5 5 "B")
                         (git-gutter-test:content-hunk 'added 8 8 "A")))
       (git-gutter-reveal-mode 1)
       (goto-char (point-min))
       (unwind-protect
           (progn ,@body)
         (git-gutter--reveal-cancel-timer)))))

(defun git-gutter-test:overlay-states (overlays)
  "(LINE TEXT) of each of OVERLAYS, sorted by line."
  (sort (mapcar (lambda (ov)
                  (list (line-number-at-pos (overlay-start ov))
                        (substring-no-properties (overlay-get ov 'after-string))))
                overlays)
        (lambda (a b) (< (car a) (car b)))))

(defun git-gutter-test:reveal-state ()
  "(LINE TEXT) of the overlay that shows a hunk, a list of them for
several hunks, or nil."
  (let ((states (git-gutter-test:overlay-states git-gutter--reveal-overlays)))
    (if (cdr states) states (car states))))

(defun git-gutter-test:reveal-move (line)
  (git-gutter-test:goto-line line)
  (git-gutter--reveal-post-command))

(ert-deftest git-gutter:inline-hunk-string ()
  "The hunk in the faces of `diff-mode'."
  (let ((text (git-gutter--inline-hunks-string
               (list (git-gutter-test:content-hunk 'modified 1 1 "@@ -1 +1 @@\n-a\n+b")))))
    (should (equal (substring-no-properties text) "@@ -1 +1 @@\n-a\n+b\n"))
    (should (get-text-property (string-match "-a" text) 'face text))))

(ert-deftest git-gutter:inline-hunk-string-refined ()
  "The words that changed within a line have the faces of `diff-refine'."
  (skip-unless (bound-and-true-p diff-refine))
  (let* ((case-fold-search nil)
         (text (git-gutter--inline-hunks-string
                (list (git-gutter-test:content-hunk
                       'modified 1 1 "@@ -1 +1 @@\n-one two three\n+one TWO three"))))
         (faces (lambda (pos)
                  (let ((face (get-text-property pos 'face text)))
                    (if (listp face) face (list face))))))
    (should (memq 'diff-refine-removed
                  (funcall faces (string-match "two" text))))
    (should (memq 'diff-refine-added
                  (funcall faces (string-match "TWO" text))))
    (should-not (memq 'diff-refine-added
                      (funcall faces (string-match "three" text
                                                   (string-match "TWO" text)))))))

(ert-deftest git-gutter:reveal-follows-point ()
  "The hunk appears after its last line while point is in it."
  (git-gutter-test:with-reveal
    (git-gutter--reveal-post-command)
    (should-not (git-gutter-test:reveal-state))
    (git-gutter-test:reveal-move 3)
    (should (equal (git-gutter-test:reveal-state) '(4 "A\n")))
    (let ((ov (car git-gutter--reveal-overlays)))
      (git-gutter-test:reveal-move 2)
      (should (eq (car git-gutter--reveal-overlays) ov)))
    (git-gutter-test:reveal-move 5)
    (should (equal (git-gutter-test:reveal-state) '(6 "B\n")))
    ;; Same content, another hunk: the overlay moves.
    (git-gutter-test:reveal-move 8)
    (should (equal (git-gutter-test:reveal-state) '(9 "A\n")))
    (git-gutter-test:reveal-move 10)
    (should-not (git-gutter-test:reveal-state))
    (should-not (overlays-in (point-min) (point-max)))))

(ert-deftest git-gutter:reveal-end-of-file ()
  "After a last line without a newline, the hunk starts on a new line."
  (git-gutter-test:with-reveal
    (goto-char (point-max))
    (delete-char -1)
    (setq git-gutter:diffinfos
          (list (git-gutter-test:content-hunk 'added 10 10 "C")))
    (git-gutter-test:reveal-move 10)
    (should (equal (overlay-start (car git-gutter--reveal-overlays)) (point-max)))
    (should (equal (substring-no-properties
                    (overlay-get (car git-gutter--reveal-overlays) 'after-string))
                   "\nC\n"))))

(defun git-gutter-test:select-lines (first last)
  "Select lines FIRST to LAST, point on LAST, as `C-SPC' and `C-n' do."
  (git-gutter-test:goto-line first)
  (set-mark (point))
  (git-gutter-test:goto-line last)
  (end-of-line)
  (activate-mark))

(ert-deftest git-gutter:reveal-region ()
  "With an active region, each hunk that overlaps it shows its diff below
itself."
  (git-gutter-test:with-reveal
    (let ((transient-mark-mode t))
      ;; Lines 2-5: the hunks of lines 2-3 and 5.
      (git-gutter-test:select-lines 2 5)
      (git-gutter--reveal-post-command)
      (should (equal (git-gutter-test:reveal-state) '((4 "A\n") (6 "B\n"))))
      ;; Lines 1-2: the hunk of lines 2-3.
      (git-gutter-test:select-lines 1 2)
      (git-gutter--reveal-post-command)
      (should (equal (git-gutter-test:reveal-state) '(4 "A\n")))
      ;; Lines 9-10: no hunk.
      (git-gutter-test:select-lines 9 10)
      (git-gutter--reveal-post-command)
      (should-not (git-gutter-test:reveal-state))
      ;; Without the region, the hunk at point.
      (deactivate-mark)
      (git-gutter-test:goto-line 8)
      (git-gutter--reveal-post-command)
      (should (equal (git-gutter-test:reveal-state) '(9 "A\n"))))))

(defun git-gutter-test:pins ()
  "(LINE TEXT) of each pin overlay, sorted by line."
  (git-gutter-test:overlay-states (mapcar #'git-gutter--pin-overlay git-gutter--pins)))

(defconst git-gutter-test:diff-a "@@ -2,2 +2,2 @@\n-x\n+2\n")
(defconst git-gutter-test:diff-b "@@ -6 +5,0 @@\n-y\n")
(defconst git-gutter-test:diff-c "@@ -8,0 +8 @@\n+8\n")

(defmacro git-gutter-test:with-pins (&rest body)
  "Run BODY in a buffer with lines 1..10 and three hunks with real contents.
Lines 2-3 are modified, line 5 deleted after it, line 8 added."
  (declare (indent 0))
  `(git-gutter-test:with-lines
     (set-window-buffer nil (current-buffer))
     (setq-local git-gutter:diffinfos
                 (list (git-gutter-test:content-hunk 'modified 2 3 "@@ -2,2 +2,2 @@\n-x\n+2")
                       (git-gutter-test:content-hunk 'deleted 5 5 "@@ -6 +5,0 @@\n-y")
                       (git-gutter-test:content-hunk 'added 8 8 "@@ -8,0 +8 @@\n+8")))
     (let ((transient-mark-mode t))
       ,@body)))

(ert-deftest git-gutter:pin-hunk ()
  "A pinned hunk stays below it when point leaves; pinning it again does
nothing; `git-gutter:unpin-hunk' unpins it."
  (git-gutter-test:with-pins
    (git-gutter-test:goto-line 3)
    (git-gutter:pin-hunk)
    (should (equal (git-gutter-test:pins) '((4 "@@ -2,2 +2,2 @@\n-x\n+2\n"))))
    (git-gutter-test:goto-line 10)
    (should (equal (git-gutter-test:pins) '((4 "@@ -2,2 +2,2 @@\n-x\n+2\n"))))
    (git-gutter-test:goto-line 2)
    (let ((inhibit-message t))
      (git-gutter:pin-hunk))
    (should (= (length git-gutter--pins) 1))
    (git-gutter:unpin-hunk)
    (should-not git-gutter--pins)
    (should-not (overlays-in (point-min) (point-max)))))

(ert-deftest git-gutter:pin-region ()
  "Each hunk of the region is pinned on its own; unpinning one of them
leaves the others pinned."
  (git-gutter-test:with-pins
    (git-gutter-test:select-lines 2 9)
    (git-gutter:pin-hunk)
    (should-not (use-region-p))
    (should (equal (git-gutter-test:pins)
                   `((4 ,git-gutter-test:diff-a) (6 ,git-gutter-test:diff-b)
                     (9 ,git-gutter-test:diff-c))))
    (git-gutter-test:goto-line 5)
    (git-gutter:unpin-hunk)
    (should (equal (mapcar #'car (git-gutter-test:pins)) '(4 9)))))

(ert-deftest git-gutter:pin-region-over-pinned-and-unpinned ()
  "A region over pinned and unpinned hunks pins those not pinned yet;
unpinning a region unpins exactly its hunks."
  (git-gutter-test:with-pins
    (git-gutter-test:select-lines 2 6)
    (git-gutter:pin-hunk)
    ;; Lines 5-8: the hunk of line 5, pinned, and of line 8, not pinned.
    (git-gutter-test:select-lines 5 8)
    (git-gutter:pin-hunk)
    (should (equal (mapcar #'car (git-gutter-test:pins)) '(4 6 9)))
    (git-gutter-test:select-lines 3 5)
    (git-gutter:unpin-hunk)
    (should (equal (mapcar #'car (git-gutter-test:pins)) '(9)))))

(ert-deftest git-gutter:reveal-and-pin-all-hunks ()
  "Pin every hunk not pinned yet, keep the pins that exist, and unpin
them all."
  (git-gutter-test:with-pins
    (git-gutter-test:goto-line 2)
    (git-gutter:pin-hunk)
    (git-gutter:reveal-and-pin-all-hunks)
    (should (equal (mapcar #'car (git-gutter-test:pins)) '(4 6 9)))
    ;; Again: nothing changes.
    (git-gutter:reveal-and-pin-all-hunks)
    (should (= (length git-gutter--pins) 3))
    (git-gutter:unpin-all-hunks)
    (should-not git-gutter--pins)
    (should-not (overlays-in (point-min) (point-max)))))

(defun git-gutter-test:click-on (overlay text)
  "A down-mouse-1 event on the first TEXT in the after-string of OVERLAY."
  (let* ((string (overlay-get overlay 'after-string))
         (index (string-match (regexp-quote text) string)))
    (list 'down-mouse-1 (list (selected-window) (overlay-start overlay) '(0 . 0) 0
                         (cons string index) (overlay-start overlay)
                         nil nil nil nil))))

(defun git-gutter-test:pin-showing (text)
  "The overlay of the pin whose diff contains TEXT."
  (git-gutter--pin-overlay
   (cl-find-if (lambda (pin)
                 (string-match-p (regexp-quote text)
                                 (overlay-get (git-gutter--pin-overlay pin)
                                              'after-string)))
               git-gutter--pins)))

(ert-deftest git-gutter:click-on-shown-hunk ()
  "A click on a shown diff moves point to the start of its hunk; there,
`git-gutter:unpin-hunk' unpins it."
  (git-gutter-test:with-pins
    (git-gutter-test:select-lines 2 9)
    (git-gutter:pin-hunk)
    (let ((ov (git-gutter-test:pin-showing "-y")))
      (should (eq (lookup-key (get-text-property
                               0 'keymap (overlay-get ov 'after-string))
                              [down-mouse-1])
                  #'git-gutter--goto-clicked-hunk))
      (goto-char (point-max))
      (git-gutter--goto-clicked-hunk (git-gutter-test:click-on ov "-y"))
      (should (= (line-number-at-pos) 5))
      (git-gutter:unpin-hunk)
      (should (equal (mapcar #'car (git-gutter-test:pins)) '(4 9))))))

(ert-deftest git-gutter:pin-follows-hunk ()
  "After an update, a pin follows its hunk: moved, or edited inside; it
disappears with its hunk."
  (git-gutter-test:with-pins
    (git-gutter-test:goto-line 8)
    (git-gutter:pin-hunk)
    ;; Lines above were added: the same hunk two lines down.
    (git-gutter:update-diffinfo
     (list (git-gutter-test:content-hunk 'added 10 10 "@@ -8,0 +10 @@\n+8")))
    (should (equal (git-gutter-test:pins) '((11 "@@ -8,0 +10 @@\n+8\n"))))
    ;; The hunk was edited: other changed lines, the same place.
    (git-gutter:update-diffinfo
     (list (git-gutter-test:content-hunk 'added 10 10 "@@ -8,0 +10 @@\n+8!")))
    (should (equal (git-gutter-test:pins) '((11 "@@ -8,0 +10 @@\n+8!\n"))))
    ;; The hunk is gone.
    (git-gutter:update-diffinfo nil)
    (should-not git-gutter--pins)
    (should-not (overlays-in (point-min) (point-max)))))

(ert-deftest git-gutter:pin-reveal ()
  "`git-gutter-reveal-mode' does not show a pinned hunk again."
  (git-gutter-test:with-pins
    (let ((git-gutter:reveal-delay 0))
      (git-gutter-reveal-mode 1)
      (git-gutter-test:goto-line 2)
      (git-gutter--reveal-post-command)
      (should (car git-gutter--reveal-overlays))
      (git-gutter:pin-hunk)
      (should-not (car git-gutter--reveal-overlays))
      (should (= (length (overlays-in (point-min) (point-max))) 1))
      (git-gutter:unpin-hunk)
      (should (car git-gutter--reveal-overlays))
      (git-gutter-reveal-mode -1))))

(ert-deftest git-gutter:reveal-hunk ()
  "Without the mode, `git-gutter:reveal-hunk' shows what the mode shows,
and it goes as there: when point leaves the hunk, or on an edit."
  (git-gutter-test:with-pins
    (should-not git-gutter-reveal-mode)
    (git-gutter-test:goto-line 2)
    (git-gutter:reveal-hunk)
    (should (equal (git-gutter-test:reveal-state) '(4 "@@ -2,2 +2,2 @@\n-x\n+2\n")))
    (should (memq #'git-gutter--reveal-post-command post-command-hook))
    ;; Within the hunk: it stays.
    (git-gutter-test:goto-line 3)
    (git-gutter--reveal-post-command)
    (should (git-gutter-test:reveal-state))
    ;; On another hunk: it goes, and the next hunk does not appear.
    (git-gutter-test:goto-line 8)
    (git-gutter--reveal-post-command)
    (should-not (git-gutter-test:reveal-state))
    (should-not (memq #'git-gutter--reveal-post-command post-command-hook))
    ;; An edit.
    (git-gutter:reveal-hunk)
    (should (git-gutter-test:reveal-state))
    (insert "x")
    (should-not (git-gutter-test:reveal-state))
    (should-not (memq #'git-gutter--reveal-after-change after-change-functions))))

(ert-deftest git-gutter:reveal-hunk-region-and-pin ()
  "`git-gutter:reveal-hunk' shows each hunk of the region below itself;
pinning keeps them, in place of the revealed diffs."
  (git-gutter-test:with-pins
    (git-gutter-test:select-lines 2 5)
    (git-gutter:reveal-hunk)
    (should (equal (git-gutter-test:reveal-state)
                   `((4 ,git-gutter-test:diff-a) (6 ,git-gutter-test:diff-b))))
    (git-gutter:pin-hunk)
    (should-not git-gutter--reveal-overlays)
    (should (equal (git-gutter-test:pins)
                   `((4 ,git-gutter-test:diff-a) (6 ,git-gutter-test:diff-b))))
    (should (= (length (overlays-in (point-min) (point-max))) 2))))

(ert-deftest git-gutter:popup-hunk-inline-at-point-obsolete ()
  "The old name runs `git-gutter:reveal-hunk'."
  (should (eq (indirect-function 'git-gutter:popup-hunk-inline-at-point)
              (indirect-function 'git-gutter:reveal-hunk)))
  (should (get 'git-gutter:popup-hunk-inline-at-point 'byte-obsolete-info)))

(ert-deftest git-gutter:reveal-delay ()
  "With a delay, the idle timer shows the hunk."
  (git-gutter-test:with-reveal
    (let ((git-gutter:reveal-delay 0.5))
      (git-gutter-test:reveal-move 2)
      (should-not (git-gutter-test:reveal-state))
      (should (timerp git-gutter--reveal-timer))
      (git-gutter--reveal-timer-function (current-buffer))
      (should (equal (git-gutter-test:reveal-state) '(4 "A\n")))
      ;; Off every hunk before the timer fires: no timer, no hunk.
      (git-gutter-test:reveal-move 5)
      (git-gutter-test:reveal-move 10)
      (should-not git-gutter--reveal-timer)
      (should-not (git-gutter-test:reveal-state)))))

(ert-deftest git-gutter:reveal-hidden-while-editing ()
  "An edit hides the hunk; the next command shows it again."
  (git-gutter-test:with-reveal
    (git-gutter-test:reveal-move 2)
    (should (git-gutter-test:reveal-state))
    (insert "x")
    (should-not (git-gutter-test:reveal-state))
    (git-gutter--reveal-post-command)
    (should (equal (git-gutter-test:reveal-state) '(4 "A\n")))))

(ert-deftest git-gutter:reveal-update ()
  "An update shows the new hunk at point, and clearing the gutter hides it."
  (git-gutter-test:with-reveal
    (git-gutter-test:reveal-move 2)
    (git-gutter:update-diffinfo
     (list (git-gutter-test:content-hunk 'modified 2 3 "A2")))
    (should (equal (git-gutter-test:reveal-state) '(4 "A2\n")))
    (git-gutter:clear-gutter)
    (should-not (git-gutter-test:reveal-state))))

(ert-deftest git-gutter:reveal-mode-off ()
  "Turning the mode off removes the hunk and the hooks."
  (git-gutter-test:with-reveal
    (git-gutter-test:reveal-move 2)
    (git-gutter-reveal-mode -1)
    (should-not (git-gutter-test:reveal-state))
    (should-not (overlays-in (point-min) (point-max)))
    (should-not (memq #'git-gutter--reveal-post-command post-command-hook))))

;; `git-gutter:hunk-header' lists the commits that made a hunk.

(defmacro git-gutter-test:with-history (&rest body)
  "Run BODY in a buffer visiting f.txt, with a history and a start revision.
The start revision has lines 1..6.  Alice then changes line 2, Bob
changes line 3 and deletes line 5; the buffer adds line NEW, not
committed.  BODY runs with the hunks of the full update."
  (declare (indent 0))
  `(with-temporary-directory
    (lambda ()
      (git-gutter-test:git "init" "-q")
      (git-gutter-test:write-lines "f.txt" '("1" "2" "3" "4" "5" "6"))
      (git-gutter-test:git "add" "f.txt")
      (git-gutter-test:git "commit" "-q" "-m" "base")
      (let ((base (string-trim (git-gutter-test:git "rev-parse" "HEAD"))))
        (git-gutter-test:write-lines "f.txt" '("1" "TWO" "3" "4" "5" "6"))
        (git-gutter-test:git "commit" "-q" "-a" "-m" "alice"
                             "--author=Alice <alice@example.com>"
                             "--date=2026-01-01T00:00:00")
        (git-gutter-test:write-lines "f.txt" '("1" "TWO" "THREE" "4" "6"))
        (git-gutter-test:git "commit" "-q" "-a" "-m" "bob"
                             "--author=Bob <bob@example.com>"
                             "--date=2026-02-01T00:00:00")
        (git-gutter-test:write-lines "f.txt" '("1" "TWO" "THREE" "4" "6" "NEW"))
        (let ((buf (find-file-noselect (expand-file-name "f.txt"))))
          (unwind-protect
              (with-current-buffer buf
                (setq git-gutter:start-revision base)
                (git-gutter-mode 1)
                (with-timeout (10 (error "git-gutter did not finish"))
                  (while (not git-gutter:enabled)
                    (accept-process-output nil 0.1)))
                ,@body)
            (kill-buffer buf)))))))

(defun git-gutter-test:hunk-lines (hunk)
  "The lines of `git-gutter:hunk-header' for HUNK, after git has answered.
Wait in a buffer outside the repository: the sentinels of git run in
the current buffer, as in a real session."
  (let ((buffer (current-buffer)))
    (with-temp-buffer
      (setq default-directory "/")
      (with-timeout (10 (error "git did not finish"))
        (while (eq (with-current-buffer buffer (git-gutter--hunk-commits hunk t))
                   'pending)
          (accept-process-output nil 0.05)))))
  (git-gutter--hunk-header-lines hunk))

(defun git-gutter-test:all-hunk-lines ()
  "((TYPE START-LINE LINES) ...) for the hunks of the current buffer."
  (mapcar (lambda (hunk)
            (list (git-gutter-hunk-type hunk) (git-gutter-hunk-start-line hunk)
                  (git-gutter-test:hunk-lines hunk)))
          git-gutter:diffinfos))

(ert-deftest git-gutter:hunk-commits ()
  "Each hunk lists the commits that made it, newest first."
  (git-gutter-test:with-history
    (let ((git-gutter:hunk-header "%s (%a, %e, %d)"))
      (should (equal (git-gutter-test:all-hunk-lines)
                     '((modified 2 ("bob (Bob, bob@example.com, 2026-02-01)"
                                    "alice (Alice, alice@example.com, 2026-01-01)"))
                       (deleted 4 ("bob (Bob, bob@example.com, 2026-02-01)"))
                       (added 6 ("Not committed yet"))))))))

(defun git-gutter-test:revert ()
  "Revert the buffer, keep its start revision, and run a full update.
Reverting kills the start revision, and starts a diff without it."
  (let ((revision git-gutter:start-revision))
    (revert-buffer t t)
    (git-gutter:set-start-revision revision)))

(ert-deftest git-gutter:hunk-commits-uncommitted-deletion ()
  "A deletion not committed yet is listed as such."
  (git-gutter-test:with-history
    (git-gutter-test:write-lines "f.txt" '("TWO" "THREE" "4" "6" "NEW"))
    (git-gutter-test:revert)
    (with-timeout (10 (error "git-gutter did not finish"))
      (while (get-buffer (git-gutter:diff-process-buffer (git-gutter:base-file)))
        (accept-process-output nil 0.1)))
    (let ((git-gutter:hunk-header "%s"))
      ;; Old lines 1-3, new lines 1-2: line 1 was deleted after HEAD.
      (should (equal (git-gutter-test:all-hunk-lines)
                     '((modified 1 ("Not committed yet" "bob" "alice"))
                       (deleted 3 ("bob"))
                       (added 5 ("Not committed yet"))))))))

(ert-deftest git-gutter:hunk-commits-clean-file ()
  "In a file equal to HEAD, a deleted line that `git blame --reverse'
finds in HEAD is not listed as not committed."
  (git-gutter-test:with-history
    ;; The file as in HEAD.
    (git-gutter-test:write-lines "f.txt" '("1" "TWO" "THREE" "4" "6"))
    (git-gutter-test:revert)
    (with-timeout (10 (error "git-gutter did not finish"))
      (while (get-buffer (git-gutter:diff-process-buffer (git-gutter:base-file)))
        (accept-process-output nil 0.1)))
    (let ((git-gutter:hunk-header "%s"))
      (dolist (hunk git-gutter:diffinfos)
        (should-not (member "Not committed yet" (git-gutter-test:hunk-lines hunk)))))))

(ert-deftest git-gutter:hunk-commits-of-several-hunks ()
  "Several hunks list each of their commits once, newest first."
  (git-gutter-test:with-history
    (let ((git-gutter:hunk-header "%s"))
      (dolist (hunk git-gutter:diffinfos)
        (git-gutter-test:hunk-lines hunk))
      (should (equal (git-gutter--hunks-header-lines git-gutter:diffinfos)
                     '("Not committed yet" "bob" "alice"))))))

(ert-deftest git-gutter:hunk-commits-format ()
  "The default format, %r, %H, %%, and a function."
  (git-gutter-test:with-history
    (let ((bob (string-trim (git-gutter-test:git "rev-parse" "HEAD")))
          (hunk (nth 1 git-gutter:diffinfos)))
      (should (equal (git-gutter-test:hunk-lines hunk)
                     (list (format "%s bob (Bob, 2026-02-01)" (substring bob 0 7)))))
      (let ((git-gutter:hunk-header "%r %H %%"))
        (should (equal (git-gutter--hunk-header-lines hunk)
                       (list (format "%s %s %%" git-gutter:start-revision bob)))))
      (let ((git-gutter:hunk-header
             (lambda (info) (upcase (plist-get info :author)))))
        (should (equal (git-gutter--hunk-header-lines hunk) '("BOB"))))
      (let ((git-gutter:hunk-header nil))
        (should-not (git-gutter--hunk-header-lines hunk))))))

(ert-deftest git-gutter:hunk-commits-errors ()
  "An invalid format shows no line and signals no error, also with
`debug-on-error'."
  (git-gutter-test:with-history
    (let ((hunk (nth 1 git-gutter:diffinfos))
          (debug-on-error t)
          (inhibit-message t))
      (git-gutter-test:hunk-lines hunk)
      (let ((git-gutter:hunk-header "%z"))
        (should-not (git-gutter--hunk-header-lines hunk))))))

(ert-deftest git-gutter:hunk-commits-without-start-revision ()
  "Without a start revision, no line and no git."
  (git-gutter-test:with-history
    (setq git-gutter:start-revision nil)
    (should-not (git-gutter--hunk-header-lines (car git-gutter:diffinfos)))
    (should-not git-gutter--blame-new)
    (should-not git-gutter--blame-old)))

(ert-deftest git-gutter:hunk-commits-shown ()
  "The popup shows the lines before the hunk, the inline view above it."
  (git-gutter-test:with-history
    (let ((hunk (nth 1 git-gutter:diffinfos)))
      (unwind-protect
          (progn
            (git-gutter:update-popuped-buffer hunk)
            ;; While git runs, then when it has answered.
            (should (string-prefix-p "…\n@@" (git-gutter-test:popup-text)))
            (git-gutter-test:hunk-lines hunk)
            (with-current-buffer git-gutter:popup-buffer
              (should (string-prefix-p "bob (Bob, 2026-02-01)\n@@"
                                       (substring (buffer-string) 8)))
              (should (eq (get-text-property 1 'font-lock-face)
                          'git-gutter:hunk-header))
              (should-not header-line-format)))
        (kill-buffer git-gutter:popup-buffer))
      (let ((text (git-gutter--inline-hunks-string (list hunk))))
        (should (string-match-p "\\`[0-9a-f]\\{7\\} bob (Bob, 2026-02-01)\n@@ -5 \\+4,0 @@"
                                (substring-no-properties text)))
        (should (eq (get-text-property 0 'face text) 'git-gutter:hunk-header))))))

(ert-deftest git-gutter:hunk-commits-reveal ()
  "The overlay of `git-gutter-reveal-mode' shows the commits when git answers."
  (git-gutter-test:with-history
    (let ((git-gutter:reveal-delay 0))
      (git-gutter-reveal-mode 1)
      (goto-char (point-min))
      (forward-line 1)
      (git-gutter--reveal-post-command)
      (should (string-prefix-p "…\n" (overlay-get (car git-gutter--reveal-overlays)
                                                 'after-string)))
      (git-gutter-test:hunk-lines (car git-gutter:diffinfos))
      (should (string-match-p "\\`[0-9a-f]\\{7\\} bob .*\n[0-9a-f]\\{7\\} alice "
                              (overlay-get (car git-gutter--reveal-overlays)
                                           'after-string)))
      (git-gutter-reveal-mode -1))))

(ert-deftest git-gutter:hunk-commits-cache ()
  "The line tables are built once.  A full update keeps them; an edit
rebuilds the table of the buffer's lines once Emacs is idle; a move of
HEAD rebuilds both, and the hunk shown in the popup gets its new commits."
  (git-gutter-test:with-history
    (let ((new 0) (old 0)
          (hunk (car git-gutter:diffinfos)))
      (cl-letf* ((build-new (symbol-function 'git-gutter--build-blame-new))
                 (build-old (symbol-function 'git-gutter--build-blame-old))
                 ((symbol-function 'git-gutter--build-blame-new)
                  (lambda () (cl-incf new) (funcall build-new)))
                 ((symbol-function 'git-gutter--build-blame-old)
                  (lambda () (cl-incf old) (funcall build-old))))
        (dolist (h git-gutter:diffinfos)
          (git-gutter-test:hunk-lines h))
        (should (equal (list new old) '(1 1)))
        (git-gutter-test:full-update)
        (git-gutter-test:hunk-lines hunk)
        (should (equal (list new old) '(1 1)))
        ;; An edit: no build until Emacs is idle.
        (goto-char (point-max))
        (insert "more\n")
        (should (equal (git-gutter--hunk-header-lines hunk) '("…")))
        (should (equal (list new old) '(1 1)))
        (should (timerp git-gutter--blame-timer))
        (git-gutter--blame-timer-function (current-buffer))
        (should (equal (list new old) '(2 1)))
        (git-gutter-test:hunk-lines hunk)
        (unwind-protect
            (progn
              (git-gutter:update-popuped-buffer hunk)
              ;; Commit the buffer: HEAD moves.
              (save-buffer)
              (git-gutter-test:git "commit" "-q" "-a" "-m" "carol"
                                   "--author=Carol <carol@example.com>")
              (git-gutter-test:full-update)
              (let ((head (string-trim (git-gutter-test:git "rev-parse" "HEAD"))))
                (with-timeout (10 (error "HEAD was not read"))
                  (while (not (equal git-gutter--hunk-commits-head head))
                    (accept-process-output nil 0.05))))
              (let ((git-gutter:hunk-header "%s"))
                (should (equal (git-gutter-test:hunk-lines (car (last git-gutter:diffinfos)))
                               '("carol"))))
              (should (equal (list new old) '(3 2)))
              ;; The popup showed the first hunk: it is shown again.
              (should (string-match-p "bob" (git-gutter-test:popup-text))))
          (kill-buffer git-gutter:popup-buffer))))))

(defun git-gutter-test:full-update ()
  "Run a full update and wait until it has finished."
  (git-gutter)
  (with-timeout (10 (error "git-gutter did not finish"))
    (while (get-buffer (git-gutter:diff-process-buffer (git-gutter:base-file)))
      (accept-process-output nil 0.1))))

;;; test-git-gutter.el end here
