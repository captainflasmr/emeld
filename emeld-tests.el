;;; emeld-tests.el --- Tests for emeld.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026 James Dyer

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Code:

;; The package is now multi-file (emeld-core/-git/-sidebar/-dired, umbrella
;; emeld.el).  Put the repo root — and test/, for the example fixture
;; generator — on `load-path', then load the whole.
(let ((root (file-name-directory (or load-file-name buffer-file-name
                                     default-directory))))
  (add-to-list 'load-path root)
  (add-to-list 'load-path (expand-file-name "test" root)))
(require 'emeld)
(require 'emeld-example)
(require 'ert)

(ert-deftest emeld-glob-matching ()
  "Test glob to regexp conversion and matching."
  (let ((emeld-filter-groups '(("Test" "*.elc" "tmp/*" ".git")))
        (emeld--active-filter-groups '("Test")))
    (should (emeld--filtered-p "test.elc" "src/test.elc"))
    (should-not (emeld--filtered-p "test.el" "src/test.el"))
    (should (emeld--filtered-p "foo" "tmp/foo"))
    (should (emeld--filtered-p ".git" ".git"))))

(ert-deftest emeld-group-active-default ()
  "Test default active state from filter groups."
  (should (emeld--group-active-default '("Active" t "*.elc")))
  (should-not (emeld--group-active-default '("Inactive" "*.elc")))
  (should-not (emeld--group-active-default '("Explicit inactive" nil "*.elc")))
  ;; Should be nil for a group with no boolean
  (should-not (emeld--group-active-default '("No bool" "*.pyc" "*.pyc"))))


(ert-deftest emeld-group-globs ()
  "Test extracting globs from filter groups."
  (should (equal (emeld--group-globs '("Active" t "*.elc" "*.pyc"))
                 '("*.elc" "*.pyc")))
  (should (equal (emeld--group-globs '("Inactive" "*.elc" "*.pyc"))
                 '("*.elc" "*.pyc")))
  (should (equal (emeld--group-globs '("Explicit" nil "*.o"))
                 '("*.o"))))

(ert-deftest emeld-ensure-dir-locals-creates-defaults ()
  "A missing `.dir-locals.el' is created with the default filter groups."
  (let ((dir (make-temp-file "emeld-locals" t)))
    (unwind-protect
        (let ((file (expand-file-name dir-locals-file dir)))
          (should-not (file-exists-p file))
          (emeld--ensure-dir-locals (file-name-as-directory dir))
          (should (file-exists-p file))
          ;; The written value reads back as the defaults.
          (with-temp-buffer
            (insert-file-contents file)
            (let ((vars (cdar (read (current-buffer)))))
              (should (equal (cdr (assq 'emeld-filter-groups vars))
                             emeld-filter-groups)))))
      (delete-directory dir t))))

(ert-deftest emeld-ensure-dir-locals-keeps-existing ()
  "An existing `.dir-locals.el' is never overwritten."
  (let ((dir (make-temp-file "emeld-locals" t)))
    (unwind-protect
        (let ((file (expand-file-name dir-locals-file dir)))
          (with-temp-file file (insert "((nil . ((some-var . 1))))\n"))
          (emeld--ensure-dir-locals (file-name-as-directory dir))
          (with-temp-buffer
            (insert-file-contents file)
            (should (equal (read (current-buffer))
                           '((nil . ((some-var . 1))))))))
      (delete-directory dir t))))

(ert-deftest emeld-read-gitignore-simple-patterns ()
  "Test extracting simple glob patterns from .gitignore.
Patterns with leading/trailing slashes are stripped; those with
internal slashes are skipped."
  (let* ((dir (make-temp-file "emeld-test" t)))
    (unwind-protect
        (let ((gitignore (expand-file-name ".gitignore" dir)))
          (with-temp-file gitignore
            (insert (string-join
                     '("# comment"
                       "*.o"
                       "build/"
                       "*.log"
                       "/src/generated"
                       "!keep.el"
                       ""
                       "*.pyc"
                       "/.idea"
                       "/.agent-shell/")
                     "\n")))
          (should (equal (emeld--read-gitignore-simple-patterns dir)
                         '("*.o" "build" "*.log" "*.pyc" ".idea" ".agent-shell"))))
      (delete-directory dir t))))

(ert-deftest emeld-git-ignored-p ()
  "Test git-ignore detection with a temporary git repository."
  (skip-unless (executable-find "git"))
  (let* ((dir (make-temp-file "emeld-test" t))
         (emeld-respect-gitignore t)
         (emeld--gitignore-cache nil))
    (unwind-protect
        (let ((gitignore (expand-file-name ".gitignore" dir))
              (log-file (expand-file-name "test.log" dir))
              (el-file (expand-file-name "test.el" dir)))
          (call-process "git" nil nil nil "init" "-q" dir)
          (call-process "git" nil nil nil "-C" dir "config" "user.email" "test@test.com")
          (call-process "git" nil nil nil "-C" dir "config" "user.name" "Test")
          (with-temp-file gitignore
            (insert "*.log\n"))
          (call-process "git" nil nil nil "-C" dir "add" ".gitignore")
          (call-process "git" nil nil nil "-C" dir "commit" "-q" "-m" "init")
          (with-temp-file log-file (insert "log"))
          (with-temp-file el-file (insert "el"))
          (should (emeld--git-ignored-p "test.log" dir))
          (should-not (emeld--git-ignored-p "test.el" dir))
          ;; Disabling the feature short-circuits regardless of git state.
          (let ((emeld-respect-gitignore nil))
            (should-not (emeld--git-ignored-p "test.log" dir))))
      (delete-directory dir t))))

(ert-deftest emeld-git-ignored-p-nested ()
  "Files inside a wholly-ignored directory are detected via ancestor walk.
`git ls-files --directory' collapses such directories, so membership has
to climb parents rather than match the leaf path directly."
  (skip-unless (executable-find "git"))
  (let* ((dir (make-temp-file "emeld-test" t))
         (emeld-respect-gitignore t)
         (emeld--gitignore-cache nil))
    (unwind-protect
        (progn
          (call-process "git" nil nil nil "init" "-q" dir)
          (call-process "git" nil nil nil "-C" dir "config" "user.email" "test@test.com")
          (call-process "git" nil nil nil "-C" dir "config" "user.name" "Test")
          (with-temp-file (expand-file-name ".gitignore" dir)
            (insert "build/\n*.log\n"))
          (call-process "git" nil nil nil "-C" dir "add" ".gitignore")
          (call-process "git" nil nil nil "-C" dir "commit" "-q" "-m" "init")
          (make-directory (expand-file-name "src/build" dir) t)
          (with-temp-file (expand-file-name "src/build/out.o" dir) (insert "o"))
          (with-temp-file (expand-file-name "src/app.log" dir) (insert "l"))
          (with-temp-file (expand-file-name "src/app.el" dir) (insert "e"))
          ;; The collapsed directory itself and a file beneath it.
          (should (emeld--git-ignored-p "src/build" dir))
          (should (emeld--git-ignored-p "src/build/out.o" dir))
          ;; A nested pattern match and a kept sibling.
          (should (emeld--git-ignored-p "src/app.log" dir))
          (should-not (emeld--git-ignored-p "src/app.el" dir)))
      (delete-directory dir t))))

(ert-deftest emeld-git-ignored-p-absolute-terminates ()
  "An absolute REL-PATH must not spin forever in the ancestor walk.
Regression for a freeze where the walk fixpointed at \"/\".  The test
runs under a timeout so an infinite loop fails rather than hangs."
  (let* ((emeld-respect-gitignore t)
         (emeld--gitignore-cache (make-hash-table :test #'equal))
         (set (make-hash-table :test #'equal)))
    (puthash "drivers" t set)
    (puthash (file-name-as-directory (expand-file-name "/abs/root")) set
             emeld--gitignore-cache)
    (with-timeout (5 (ert-fail "emeld--git-ignored-p did not terminate"))
      ;; Absolute paths cannot match the relative-keyed set, but they must
      ;; return (nil) rather than loop.
      (should-not (emeld--git-ignored-p "/home/x/foo" "/abs/root"))
      (should-not (emeld--git-ignored-p "/abs/root/drivers/gpu/x.c" "/abs/root"))
      (should-not (emeld--git-ignored-p "/" "/abs/root"))
      ;; Relative lookups against the same set still resolve correctly.
      (should (emeld--git-ignored-p "drivers/gpu/x.c" "/abs/root"))
      (should-not (emeld--git-ignored-p "kernel/sched.c" "/abs/root")))))

(ert-deftest emeld-git-ignored-set-pending-does-not-block ()
  "A `pending' cache entry returns nil without a synchronous compute.
This is what keeps the async pre-warm from ever blocking the UI."
  (let ((emeld--gitignore-cache (make-hash-table :test #'equal))
        (key (file-name-as-directory (expand-file-name "/some/root"))))
    (puthash key 'pending emeld--gitignore-cache)
    (should-not (emeld--git-ignored-set "/some/root"))
    ;; The entry stays `pending (no compute was attempted/cached over it).
    (should (eq 'pending (gethash key emeld--gitignore-cache)))))

(ert-deftest emeld-same-merge-no-duplicate-dirs ()
  "Adding identical files merges into existing dirs without duplication.
Guards the O(1) dir-merge optimisation: directories created by the
initial scan are pre-seeded into the path hash, so the same-file pass
must reuse them rather than create siblings with the same name."
  (let* ((emeld-respect-gitignore nil)
         (emeld-filter-groups nil)
         (emeld--active-filter-groups nil)
         (emeld--left-root "/l/")
         (emeld--right-root "/r/")
         (root (emeld-node-create :name "root" :is-dir t :expanded t))
         ;; Pre-existing dir "src" with one changed file, as the initial scan
         ;; would leave it.
         (src (emeld-node-create :name "src" :is-dir t :parent root
                                 :diff-status 'different))
         (path-hash (make-hash-table :test #'equal)))
    (setf (emeld-node-children src)
          (list (emeld-node-create :name "changed.c" :parent src
                                   :diff-status 'different)))
    (setf (emeld-node-children root) (list src))
    (emeld--seed-dir-path-hash root "" path-hash)
    ;; Two identical files in the existing dir, plus a new nested dir.
    (emeld--add-same-entry-to-tree root "src/a.c" path-hash "/l" "/r")
    (emeld--add-same-entry-to-tree root "src/b.c" path-hash "/l" "/r")
    (emeld--add-same-entry-to-tree root "src/gen/x.c" path-hash "/l" "/r")
    ;; Re-adding an identical file is deduped.
    (emeld--add-same-entry-to-tree root "src/a.c" path-hash "/l" "/r")
    (let* ((src-children (emeld-node-children src))
           (src-dirs (cl-remove-if-not #'emeld-node-is-dir src-children)))
      ;; Exactly one "src" under root (no duplicate dir node).
      (should (= 1 (length (cl-remove-if-not
                            (lambda (n) (string= (emeld-node-name n) "src"))
                            (emeld-node-children root)))))
      ;; changed.c + a.c + b.c + the gen/ dir = 4 children, a.c not doubled.
      (should (= 4 (length src-children)))
      (should (= 1 (length (cl-remove-if-not
                            (lambda (n) (string= (emeld-node-name n) "a.c"))
                            src-children))))
      ;; The nested dir was created once and holds x.c.
      (should (= 1 (length src-dirs)))
      (should (string= "gen" (emeld-node-name (car src-dirs))))
      (should (= 1 (length (emeld-node-children (car src-dirs))))))))

(ert-deftest emeld-filtered-p-with-gitignore ()
  "Test that emeld--filtered-p checks .gitignore when enabled."
  (skip-unless (executable-find "git"))
  (let* ((dir (make-temp-file "emeld-test" t)))
    (unwind-protect
        (let ((gitignore (expand-file-name ".gitignore" dir))
              (log-file (expand-file-name "test.log" dir))
              (el-file (expand-file-name "test.el" dir))
              (emeld-respect-gitignore t)
              (emeld-filter-groups nil)
              (emeld--active-filter-groups nil)
              (emeld--gitignore-cache nil)
              (emeld--left-root dir)
              (emeld--right-root nil))
          (call-process "git" nil nil nil "init" "-q" dir)
          (call-process "git" nil nil nil "-C" dir "config" "user.email" "test@test.com")
          (call-process "git" nil nil nil "-C" dir "config" "user.name" "Test")
          (with-temp-file gitignore
            (insert "*.log\n"))
          (call-process "git" nil nil nil "-C" dir "add" ".gitignore")
          (call-process "git" nil nil nil "-C" dir "commit" "-q" "-m" "init")
          (with-temp-file log-file (insert "log"))
          (with-temp-file el-file (insert "el"))
          (should (emeld--filtered-p "test.log" "test.log"))
          (should-not (emeld--filtered-p "test.el" "test.el")))
      (delete-directory dir t))))

(ert-deftest emeld-diff-exclude-args-with-gitignore ()
  "Test that --exclude args include gitignore patterns when enabled."
  (skip-unless (executable-find "git"))
  (let* ((dir (make-temp-file "emeld-test" t)))
    (unwind-protect
        (let ((gitignore (expand-file-name ".gitignore" dir))
              (emeld-respect-gitignore t)
              (emeld-filter-groups nil)
              (emeld--active-filter-groups nil)
              (emeld--left-root dir)
              (emeld--right-root nil))
          (call-process "git" nil nil nil "init" "-q" dir)
          (call-process "git" nil nil nil "-C" dir "config" "user.email" "test@test.com")
          (call-process "git" nil nil nil "-C" dir "config" "user.name" "Test")
          (with-temp-file gitignore
            (insert (string-join
                     '("# comment"
                       "*.o"
                       "build/"
                       "*.log"
                       "!keep.el"
                       ""
                       "*.pyc"
                       "/.idea"
                       "/.agent-shell/")
                     "\n")))
          (call-process "git" nil nil nil "-C" dir "add" ".gitignore")
          (call-process "git" nil nil nil "-C" dir "commit" "-q" "-m" "init")
          (let ((args (emeld--diff-exclude-args)))
            (should (member "--exclude=*.o" args))
            (should (member "--exclude=build" args))
            (should (member "--exclude=*.log" args))
            (should (member "--exclude=*.pyc" args))
            (should (member "--exclude=.idea" args))
            (should (member "--exclude=.agent-shell" args))
            (should-not (member "--exclude=!keep.el" args))
            (should (member "--exclude=node_modules" args))))
      (delete-directory dir t))))

(ert-deftest emeld-mark-by-status ()
  "Marking by status targets the right leaves for modified / left-only / sync."
  (let* ((root (emeld-node-create :name "root" :is-dir t))
         (dirA (emeld-node-create :name "dirA" :is-dir t :parent root
                                  :diff-status 'different))
         (f1 (emeld-node-create :name "f1" :parent dirA :diff-status 'different))
         (f2 (emeld-node-create :name "f2" :parent dirA :diff-status 'same))
         (f3 (emeld-node-create :name "f3" :parent root :diff-status 'left-only))
         (f4 (emeld-node-create :name "f4" :parent root :diff-status 'different))
         (f5 (emeld-node-create :name "f5" :parent root :diff-status 'right-only))
         (emeld--root-node root))
    (setf (emeld-node-children dirA) (list f1 f2))
    (setf (emeld-node-children root) (list dirA f3 f4 f5))
    ;; modified only — marked on the left (source) side by default
    (let ((emeld--marked-paths (make-hash-table :test #'equal)))
      (should (= 2 (emeld--mark-nodes-by-status '(different))))
      (should (emeld--marked-side-p "dirA/f1" 'left))
      (should (emeld--marked-side-p "f4" 'left))
      (should-not (emeld--marked-side-p "dirA/f1" 'right))
      (should-not (gethash "dirA/f2" emeld--marked-paths))
      (should-not (gethash "f3" emeld--marked-paths))
      (should-not (gethash "dirA" emeld--marked-paths)))
    ;; left-only only
    (let ((emeld--marked-paths (make-hash-table :test #'equal)))
      (should (= 1 (emeld--mark-nodes-by-status '(left-only))))
      (should (emeld--marked-side-p "f3" 'left)))
    ;; sync set (to copy left→right): modified + left-only, never right-only
    (let ((emeld--marked-paths (make-hash-table :test #'equal)))
      (should (= 3 (emeld--mark-nodes-by-status '(different left-only))))
      (should (emeld--marked-side-p "dirA/f1" 'left))
      (should (emeld--marked-side-p "f4" 'left))
      (should (emeld--marked-side-p "f3" 'left))
      (should-not (gethash "f5" emeld--marked-paths)))))

(ert-deftest emeld-mark-side-toggle ()
  "`emeld--set-mark' tracks per-side marks and drops empty entries."
  (let ((emeld--marked-paths (make-hash-table :test #'equal)))
    (emeld--set-mark "x" 'left t)
    (should (emeld--marked-side-p "x" 'left))
    (should-not (emeld--marked-side-p "x" 'right))
    (emeld--set-mark "x" 'right t)
    (should (emeld--marked-side-p "x" 'left))
    (should (emeld--marked-side-p "x" 'right))
    ;; Unmarking one side leaves the other and keeps the entry.
    (emeld--set-mark "x" 'left nil)
    (should-not (emeld--marked-side-p "x" 'left))
    (should (emeld--marked-side-p "x" 'right))
    (should (gethash "x" emeld--marked-paths))
    ;; Unmarking the last side removes the entry entirely.
    (emeld--set-mark "x" 'right nil)
    (should-not (gethash "x" emeld--marked-paths))))

(ert-deftest emeld-file-meta-string ()
  "`emeld--file-meta-string' annotates existing files only, in dir mode."
  (let ((f (make-temp-file "emeld-meta" nil ".txt")))
    (unwind-protect
        (progn
          (with-temp-file f (insert "hello"))
          ;; Off by default.
          (let ((emeld-show-file-meta nil) (emeld--git-mode nil))
            (should-not (emeld--file-meta-string f nil)))
          ;; On: size tag with the meta face.
          (let ((emeld-show-file-meta t) (emeld--git-mode nil))
            (let ((s (emeld--file-meta-string f nil)))
              (should (string-match-p "(5 " s))
              (should (eq (get-text-property 0 'face s) 'emeld-meta-face)))
            ;; Directories, missing paths, and git mode give nil.
            (should-not (emeld--file-meta-string f t))
            (should-not (emeld--file-meta-string "/nonexistent-emeld" nil)))
          (let ((emeld-show-file-meta t) (emeld--git-mode t))
            (should-not (emeld--file-meta-string f nil))))
      (delete-file f))))

(ert-deftest emeld-render-file-meta ()
  "Rendered file rows carry per-side size tags when enabled."
  (let ((l (make-temp-file "emeld-meta-l" nil ".txt"))
        (r (make-temp-file "emeld-meta-r" nil ".txt")))
    (unwind-protect
        (progn
          (with-temp-file l (insert "twelve-bytes!"))
          (with-temp-file r (insert "six!"))
          (with-temp-buffer
            (setq-local emeld--marked-paths (make-hash-table :test #'equal))
            (setq-local emeld--git-mode nil)
            (let ((emeld-show-file-meta t)
                  (emeld-show-strikethrough t)
                  (node (emeld-node-create :name "f.txt" :left-path l
                                           :right-path r
                                           :diff-status 'different)))
              (emeld--render-nodes (list node) "" 60)
              (should (string-match-p "(13 " (buffer-string)))
              (should (string-match-p "(4 " (buffer-string))))))
      (delete-file l)
      (delete-file r))))

(ert-deftest emeld-file-meta-cached-across-renders ()
  "A node's file-meta tag is computed once and reused by later renders."
  (let* ((file (make-temp-file "emeld-meta" nil ".txt"))
         (calls 0)
         (real (symbol-function 'file-attributes)))
    (unwind-protect
        (with-temp-buffer
          (setq-local emeld--marked-paths (make-hash-table :test #'equal))
          (setq-local emeld--git-mode nil)
          (let ((emeld-show-file-meta t)
                (node (emeld-node-create :name (file-name-nondirectory file)
                                         :diff-status 'different
                                         :left-path file :right-path file)))
            (cl-letf (((symbol-function 'file-attributes)
                       (lambda (path &optional id-format)
                         (cl-incf calls)
                         (funcall real path id-format))))
              (emeld--render-nodes (list node) "" 60)
              (let ((first calls)
                    (first-text (buffer-string)))
                ;; Both sides are tagged on the first render (two stats).
                (should (= 2 first))
                (erase-buffer)
                (emeld--render-nodes (list node) "" 60)
                ;; The second render is served entirely from the cache.
                (should (= 2 calls))
                (should (equal first-text (buffer-string)))))))
      (delete-file file))))

(ert-deftest emeld-file-meta-toggle-live ()
  "Toggling `emeld-show-file-meta' updates rendered rows at once, no rescan."
  (let* ((file (make-temp-file "emeld-meta-t" nil ".txt"))
         (calls 0)
         (real (symbol-function 'file-attributes)))
    (unwind-protect
        (with-temp-buffer
          (setq-local emeld--marked-paths (make-hash-table :test #'equal))
          (setq-local emeld--git-mode nil)
          (let ((emeld-show-file-meta nil)
                (node (emeld-node-create :name (file-name-nondirectory file)
                                         :diff-status 'different
                                         :left-path file :right-path file)))
            (cl-letf (((symbol-function 'file-attributes)
                       (lambda (path &optional id-format)
                         (cl-incf calls)
                         (funcall real path id-format))))
              ;; Off: no tag, and nothing is stat'ed or cached.
              (emeld--render-nodes (list node) "" 60)
              (should-not (string-match-p "(" (buffer-string)))
              (should (= 0 calls))
              ;; Toggle on: the tag appears on this very render.
              (setq emeld-show-file-meta t)
              (erase-buffer)
              (emeld--render-nodes (list node) "" 60)
              (should (string-match-p "(" (buffer-string)))
              (should (= 2 calls))
              ;; Toggle off: it disappears again, still without a rescan.
              (setq emeld-show-file-meta nil)
              (erase-buffer)
              (emeld--render-nodes (list node) "" 60)
              (should-not (string-match-p "(" (buffer-string))))))
      (delete-file file))))

(ert-deftest emeld-reclassify-drops-meta-cache ()
  "Re-classifying after a copy drops the node's cached meta tags."
  (let* ((left (make-temp-file "emeld-metaL" t))
         (right (make-temp-file "emeld-metaR" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.txt" left) (insert "same"))
          (with-temp-file (expand-file-name "a.txt" right) (insert "same"))
          (with-temp-buffer
            (setq-local emeld--left-root left
                        emeld--right-root right
                        emeld--marked-paths (make-hash-table :test #'equal))
            (setq-local emeld--git-mode nil)
            (let ((node (emeld-node-create :name "a.txt" :diff-status 'different
                                           :left-path (expand-file-name "a.txt" left)
                                           :right-path (expand-file-name "a.txt" right))))
              (setf (emeld-node-left-meta node) " (4 B 01-01 00:00)")
              (emeld--reclassify-copied-node node)
              (should-not (emeld-node-left-meta node))
              (should-not (emeld-node-right-meta node))
              (should (eq 'same (emeld-node-diff-status node))))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-swap-panes-rotates-meta-cache ()
  "Swapping panes carries cached meta tags over with their paths."
  (with-temp-buffer
    (setq-local emeld--git-mode nil)
    (setq-local emeld--left-root "/x/" emeld--right-root "/y/")
    (let ((node (emeld-node-create :name "f.txt" :diff-status 'different
                                   :left-path "/x/f.txt" :right-path "/y/f.txt"))
          (root (emeld-node-create :name "root" :is-dir t :expanded t)))
      (setf (emeld-node-children root) (list node)
            (emeld-node-parent node) root
            emeld--root-node root
            (emeld-node-left-meta node) " L"
            (emeld-node-right-meta node) " R")
      (cl-letf (((symbol-function 'emeld--render) (lambda () nil)))
        (emeld-swap-panes))
      (should (equal "/y/f.txt" (emeld-node-left-path node)))
      (should (equal "/x/f.txt" (emeld-node-right-path node)))
      (should (equal " R" (emeld-node-left-meta node)))
      (should (equal " L" (emeld-node-right-meta node))))))

(ert-deftest emeld-status-marker-lookup ()
  "Markers default to M/A/D; dirs and unlisted statuses get none."
  (should (equal "M " (emeld--status-marker
                       (emeld-node-create :name "f" :diff-status 'different))))
  (should (equal "A " (emeld--status-marker
                       (emeld-node-create :name "f" :diff-status 'left-only))))
  (should (equal "D " (emeld--status-marker
                       (emeld-node-create :name "f" :diff-status 'right-only))))
  (should (equal "" (emeld--status-marker
                     (emeld-node-create :name "f" :diff-status 'same))))
  ;; Directories never get a marker, even with a matching status.
  (should (equal "" (emeld--status-marker
                     (emeld-node-create :name "d" :is-dir t
                                        :diff-status 'different))))
  ;; A custom alist restyles, opts `same' in and disables others.
  (let ((emeld-status-markers '((same . "= "))))
    (should (equal "= " (emeld--status-marker
                         (emeld-node-create :name "f" :diff-status 'same))))
    (should (equal "" (emeld--status-marker
                       (emeld-node-create :name "f" :diff-status 'different))))))

(ert-deftest emeld-render-status-markers ()
  "Rendered rows carry the status marker before the name on both sides."
  (with-temp-buffer
    (setq-local emeld--marked-paths (make-hash-table :test #'equal))
    (setq-local emeld--git-mode nil)
    (let ((emeld-show-file-meta nil)
          (emeld-show-strikethrough t)
          (nodes (list (emeld-node-create :name "m.txt" :left-path "/x/m.txt"
                                          :right-path "/x/m.txt"
                                          :diff-status 'different)
                       (emeld-node-create :name "l.txt" :left-path "/x/l.txt"
                                          :diff-status 'left-only)
                       (emeld-node-create :name "r.txt" :right-path "/x/r.txt"
                                          :diff-status 'right-only))))
      (emeld--render-nodes nodes "" 80)
      (let ((text (buffer-string)))
        (dolist (pattern '("M m\\.txt" "A l\\.txt" "D r\\.txt"))
          (let ((n 0) (pos 0))
            (while (string-match pattern text pos)
              (setq n (1+ n) pos (match-end 0)))
            (should (equal 2 n))))))
    ;; Disabling the markers leaves the file names bare.
    (erase-buffer)
    (let ((emeld-status-markers nil)
          (node (emeld-node-create :name "f.txt" :left-path "/x/f.txt"
                                   :right-path "/x/f.txt"
                                   :diff-status 'different)))
      (emeld--render-nodes (list node) "" 60)
      (should-not (string-match-p "M f\\.txt" (buffer-string))))))

(ert-deftest emeld-fit-cell-truncates-at-limit ()
  "A cell over its column budget is trimmed and ends with an ellipsis."
  (with-temp-buffer
    (insert "abcdefghij")
    (should (emeld--fit-cell (point-min) 5))
    (should (<= (save-excursion (goto-char (point-max)) (current-column)) 5))
    (should (string-match-p "…" (buffer-string)))
    ;; A cell that already fits is untouched and reports no truncation.
    (erase-buffer)
    (insert "abc")
    (should-not (emeld--fit-cell (point-min) 5))
    (should (equal "abc" (buffer-string)))))

(ert-deftest emeld-node-help-echo-shows-full-paths ()
  "A rendered row's help-echo exposes the untruncated side paths."
  (with-temp-buffer
    (setq-local emeld--marked-paths (make-hash-table :test #'equal))
    (setq-local emeld--git-mode nil)
    (let ((node (emeld-node-create :name "f.txt"
                                   :left-path "/x/f.txt"
                                   :right-path "/y/f.txt"
                                   :diff-status 'different)))
      (emeld--render-nodes (list node) "" 40)
      (goto-char (point-min))
      (should (eq 'emeld--node-help-echo
                  (get-text-property (point) 'help-echo)))
      (let ((help (emeld--node-help-echo nil (current-buffer) (point))))
        (should (string-match-p "/x/f\\.txt" help))
        (should (string-match-p "/y/f\\.txt" help))))))

(ert-deftest emeld-render-hard-split-keeps-right-pane ()
  "An overlong left name is ellipsized instead of moving the right pane."
  (with-temp-buffer
    (setq-local emeld--marked-paths (make-hash-table :test #'equal))
    (setq-local emeld--git-mode nil)
    (let* ((emeld-show-file-meta nil)
           (short (emeld-node-create :name "left.txt"
                                     :name-right "right.txt"
                                     :left-path "/x/left"
                                     :right-path "/y/right"
                                     :diff-status 'different))
           (long (emeld-node-create :name (make-string 80 ?L)
                                    :name-right "right.txt"
                                    :left-path "/x/left"
                                    :right-path "/y/right"
                                    :diff-status 'different)))
      ;; A short left cell establishes the right pane's normal start.
      (emeld--render-nodes (list short) "" 40 nil 100)
      (goto-char (point-min))
      (search-forward "right.txt")
      (let ((control-col (save-excursion (goto-char (match-beginning 0))
                                         (current-column))))
        ;; The overlong left name is ellipsized and does not move the right
        ;; name: both rows put it in the same column.
        (erase-buffer)
        (emeld--render-nodes (list long) "" 40 nil 100)
        (goto-char (point-min))
        (search-forward "right.txt")
        (should (= control-col
                   (save-excursion (goto-char (match-beginning 0))
                                   (current-column))))
        (goto-char (point-min))
        (should (search-forward "…" nil t))
        (should (<= (save-excursion (goto-char (match-end 0))
                                    (current-column))
                    40))))))

(ert-deftest emeld-render-right-cell-clipped-at-window-width ()
  "With a total width, an overlong right name is ellipsized at the edge."
  (with-temp-buffer
    (setq-local emeld--marked-paths (make-hash-table :test #'equal))
    (setq-local emeld--git-mode nil)
    (let ((emeld-show-file-meta nil)
          (node (emeld-node-create :name "left.txt"
                                   :name-right (make-string 80 ?R)
                                   :left-path "/x/left"
                                   :right-path "/y/right"
                                   :diff-status 'different)))
      (emeld--render-nodes (list node) "" 40 nil 60)
      (goto-char (point-min))
      (should (<= (save-excursion (end-of-line) (current-column)) 60))
      (should (string-match-p "…" (buffer-string))))))

(ert-deftest emeld-insert-header-cell-fits-width ()
  "Header cells are padded to or truncated at their allotted width."
  (with-temp-buffer
    (emeld--insert-header-cell "left" 10)
    (should (= 10 (current-column)))
    (should (equal "left      " (buffer-string)))
    (erase-buffer)
    (emeld--insert-header-cell (make-string 20 ?R) 10)
    (should (= 10 (current-column)))
    (should (string-match-p "…" (buffer-string)))))

(ert-deftest emeld-header-right-uses-remaining-width ()
  "The right header path uses the whole right pane, not the left width."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/tmp/left/"
                emeld--right-root (concat "/tmp/" (make-string 100 ?R) "/")
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil
                emeld-column-ratio 30
                emeld--root-node (emeld-node-create :name "root"
                                                    :is-dir t :expanded t))
    (cl-letf (((symbol-function 'window-width) (lambda (&optional _) 120)))
      (emeld--render))
    (goto-char (point-min))
    (while (and (not (eobp))
                (not (get-text-property (point) 'emeld-header)))
      (forward-line 1))
    (let ((line (buffer-substring-no-properties
                 (line-beginning-position) (line-end-position))))
      (should (= 120 (string-width line)))
      ;; 120 - 36 (left pane) - 2 (gutter) leaves 82 columns for the right
      ;; path; before the fix it was truncated to the left pane's 36.
      (should (>= (cl-count ?R line) 70)))))

(ert-deftest emeld-render-inline-diff-tree-guides ()
  "Inline diff lines repeat the node's trunk, in the rows' `shadow' face."
  (with-temp-buffer
    (setq-local emeld--marked-paths (make-hash-table :test #'equal))
    (setq-local emeld--git-mode nil)
    (let* ((emeld-show-file-meta nil)
           (a (emeld-node-create :name "a.txt" :diff-status 'different
                                 :left-path "/x/sub/a.txt" :right-path "/x/sub/a.txt"
                                 :inline-diff (list "+added")))
           (b (emeld-node-create :name "b.txt" :diff-status 'different
                                 :left-path "/x/sub/b.txt" :right-path "/x/sub/b.txt"
                                 :inline-diff (list "-gone")))
           (c (emeld-node-create :name "c.txt" :diff-status 'different
                                 :left-path "/x/c.txt" :right-path "/x/c.txt"
                                 :inline-diff (list "+root")))
           (d (emeld-node-create :name "d.txt" :diff-status 'different
                                 :left-path "/x/d.txt" :right-path "/x/d.txt"))
           (sub (emeld-node-create :name "sub" :is-dir t :diff-status 'different
                                   :left-path "/x/sub" :right-path "/x/sub"
                                   :children (list a b)))
           (root (emeld-node-create :name "" :is-dir t :expanded t
                                    :children (list sub c d))))
      (setf (emeld-node-parent sub) root
            (emeld-node-parent c) root
            (emeld-node-parent d) root
            (emeld-node-parent a) sub
            (emeld-node-parent b) sub)
      (emeld--render-nodes (emeld-node-children root) "" 80)
      ;; a.txt is nested and not the last sibling: the preview repeats the
      ;; parent's guide and a.txt's own trunk, both shadow-faced like the rows.
      (goto-char (point-min))
      (search-forward "+added")
      (let ((bol (line-beginning-position)))
        (should (equal "  │  │   " (buffer-substring-no-properties bol (+ bol 9))))
        (should (eq ?│ (char-after (+ bol 5))))
        (should (eq 'shadow (get-text-property (+ bol 2) 'face)))
        (should (eq 'shadow (get-text-property (+ bol 5) 'face))))
      ;; b.txt is the last sibling: its trunk column stays blank.
      (goto-char (point-min))
      (search-forward "-gone")
      (let ((bol (line-beginning-position)))
        (should (equal "  │      " (buffer-substring-no-properties bol (+ bol 9)))))
      ;; c.txt is top level and not the last sibling: a single trunk glyph.
      (goto-char (point-min))
      (search-forward "+root")
      (let ((bol (line-beginning-position)))
        (should (equal "  │   " (buffer-substring-no-properties bol (+ bol 6))))
        (should (eq 'shadow (get-text-property (+ bol 2) 'face))))
      ;; With tree lines disabled the preview stays blank, like the rows.
      (let ((emeld-show-tree-lines nil))
        (erase-buffer)
        (emeld--render-nodes (emeld-node-children root) "" 80)
        (goto-char (point-min))
        (search-forward "+added")
        (should-not (string-match-p
                     "│" (buffer-substring-no-properties
                         (line-beginning-position) (line-end-position))))))))

(ert-deftest emeld-ensure-diff-program-signals-when-missing ()
  "A missing `diff' program fails fast with a friendly user error."
  (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
    (should-error (emeld--ensure-diff-program) :type 'user-error)
    ;; `emeld-diff' checks before creating a buffer or a recent entry.
    (should-error (emeld-diff "/tmp/emeld-no-diff-a" "/tmp/emeld-no-diff-b")
                  :type 'user-error))
  (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/usr/bin/diff")))
    (should-not (emeld--ensure-diff-program))))

(ert-deftest emeld-refresh-requires-diff-in-dir-mode ()
  "Directory rescans fail before touching scan state when `diff' is missing."
  (with-temp-buffer
    (setq-local emeld--git-mode nil
                emeld--root-node (emeld-node-create :name "root" :is-dir t :expanded t))
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
      (should-error (emeld-refresh) :type 'user-error))))

(ert-deftest emeld-window-size-change-schedules-resize-render ()
  "A resize that changes the pane split schedules a debounced re-render."
  (with-temp-buffer
    (setq-local emeld--root-node (emeld-node-create :name "root" :is-dir t :expanded t))
    (unwind-protect
        (progn
          (let ((split (/ (* (window-width (selected-window)) emeld-column-ratio) 100)))
            ;; A stale split, as after a drag: a render is scheduled.
            (setq emeld--column-width (1+ split))
            (emeld--window-size-changed (selected-window))
            (should (timerp emeld--resize-render-timer))
            ;; A width mapping to the same split schedules nothing.
            (emeld--cancel-resize-render)
            (setq emeld--column-width split)
            (emeld--window-size-changed (selected-window))
            (should-not emeld--resize-render-timer))
          ;; No comparison loaded yet: nothing to render.
          (setq emeld--root-node nil
                emeld--column-width nil)
          (emeld--window-size-changed (selected-window))
          (should-not emeld--resize-render-timer)
          ;; The timer callback re-renders only while the split is stale.
          (let ((rendered 0))
            (cl-letf (((symbol-function 'emeld--render)
                       (lambda () (cl-incf rendered)))
                      ((symbol-function 'get-buffer-window)
                       (lambda (&rest _) (selected-window))))
              (setq emeld--column-width 9999)
              (emeld--resize-render (current-buffer))
              (should (equal 1 rendered))
              (setq emeld--column-width
                    (/ (* (window-width (selected-window)) emeld-column-ratio) 100))
              (emeld--resize-render (current-buffer))
              (should (equal 1 rendered)))))
      (emeld--cancel-resize-render))))

(ert-deftest emeld-resize-render-reflows-pane-split ()
  "The resize callback re-renders at the window's new width.
The pane split is computed once per `emeld--render' and baked into the
rows' padding, so the callback must re-render and refresh
`emeld--column-width' for the two sides to line up again."
  (let* ((frame (selected-frame))
         (win (selected-window))
         (width (frame-width frame))
         (height (frame-height frame))
         (old-buf (window-buffer win))
         (root (emeld-node-create :name "root" :is-dir t :expanded t))
         (buf (get-buffer-create " *emeld-resize-render-test*")))
    (unwind-protect
        (progn
          (setf (emeld-node-children root)
                (list (emeld-node-create :name "a.txt" :diff-status 'different
                                         :left-path "/x/a.txt" :right-path "/y/a.txt"
                                         :parent root)))
          (with-current-buffer buf
            (emeld-mode)
            (setq emeld--status-phase 'done
                  emeld--marked-paths (make-hash-table :test #'equal)
                  emeld--hidden-paths nil
                  emeld--left-root "/x/"
                  emeld--right-root "/y/"
                  emeld-show-file-meta nil
                  emeld-show-same t
                  emeld-show-files t
                  emeld-show-added t
                  emeld-show-different t
                  emeld--git-mode nil
                  emeld--root-node root))
          (set-window-buffer win buf)
          (with-current-buffer buf
            (emeld--render)
            (set-frame-size frame (- width 20) height)
            (skip-unless (/= (window-width win) width))
            (should (emeld--split-outdated-p win))
            (emeld--resize-render buf)
            (should-not (emeld--split-outdated-p win))
            (should (= emeld--column-width
                       (/ (* (window-width win) emeld-column-ratio) 100)))))
      (set-frame-size frame width height)
      (set-window-buffer win old-buf)
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest emeld-content-filter-args ()
  "Content filters assemble into flags; the case filter is dir-mode only."
  (let ((emeld-ignore-whitespace nil)
        (emeld-ignore-blank-lines nil)
        (emeld-ignore-case nil)
        (emeld-ignore-matching-lines nil)
        (emeld-ignore-line-endings nil))
    (should-not (emeld--content-filter-args))
    (should-not (emeld--content-filter-args t))
    (setq emeld-ignore-whitespace 'change)
    (should (equal '("-b") (emeld--content-filter-args)))
    (setq emeld-ignore-whitespace 'all
          emeld-ignore-blank-lines t
          emeld-ignore-matching-lines "^#"
          emeld-ignore-case t
          emeld-ignore-line-endings t)
    (should (equal '("-w" "--ignore-blank-lines" "--ignore-matching-lines=^#"
                     "--strip-trailing-cr" "-i")
                   (emeld--content-filter-args)))
    ;; `git diff' has no case-insensitive mode, so -i is dropped there,
    ;; and line endings use git's own flag.
    (should (equal '("-w" "--ignore-blank-lines" "--ignore-matching-lines=^#"
                     "--ignore-cr-at-eol")
                   (emeld--content-filter-args t)))))

(ert-deftest emeld-content-filters-change-scan ()
  "Ignored-only differences drop out of a one-level scan when filters are on."
  (let ((left (make-temp-file "emeld-fl" t))
        (right (make-temp-file "emeld-fr" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "case.txt" left) (insert "ALPHA\n"))
          (with-temp-file (expand-file-name "case.txt" right) (insert "alpha\n"))
          (with-temp-file (expand-file-name "blank.txt" left) (insert "one\ntwo\n"))
          (with-temp-file (expand-file-name "blank.txt" right) (insert "one\n\ntwo\n"))
          (with-temp-file (expand-file-name "re.txt" left) (insert "x\n# note\ny\n"))
          (with-temp-file (expand-file-name "re.txt" right) (insert "x\ny\n"))
          (with-temp-file (expand-file-name "crlf.txt" left) (insert "one\ntwo\n"))
          (with-temp-file (expand-file-name "crlf.txt" right) (insert "one\r\ntwo\r\n"))
          (with-temp-file (expand-file-name "real.txt" left) (insert "hello\n"))
          (with-temp-file (expand-file-name "real.txt" right) (insert "world\n"))
          (let ((emeld-respect-gitignore nil)
                (emeld--active-filter-groups nil)
                (emeld-ignore-whitespace nil)
                (emeld-ignore-blank-lines nil)
                (emeld-ignore-case nil)
                (emeld-ignore-matching-lines nil)
                (emeld-ignore-line-endings nil))
            (should (= 5 (length (emeld--diff-level-entries left right))))
            (setq emeld-ignore-case t
                  emeld-ignore-blank-lines t
                  emeld-ignore-matching-lines "^#"
                  emeld-ignore-line-endings t)
            (let ((filtered (emeld--diff-level-entries left right)))
              (should (equal '("real.txt" . different) (car filtered)))
              (should (= 1 (length filtered))))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-change-count-render ()
  "The render tallies visible changed files for the header count."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/tmp/x/"
                emeld--right-root "/tmp/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (mod  (emeld-node-create :name "m.txt" :parent root
                                    :left-path "/x/m.txt" :right-path "/x/m.txt"
                                    :diff-status 'different))
           (new  (emeld-node-create :name "n.txt" :parent root
                                    :left-path "/x/n.txt"
                                    :diff-status 'left-only))
           (same (emeld-node-create :name "s.txt" :parent root
                                    :left-path "/x/s.txt" :right-path "/x/s.txt"
                                    :diff-status 'same))
           (sub  (emeld-node-create :name "sub" :is-dir t :parent root :expanded t
                                    :diff-status 'different))
           (del  (emeld-node-create :name "d.txt" :parent sub
                                    :right-path "/x/sub/d.txt"
                                    :diff-status 'right-only)))
      (setf (emeld-node-children sub) (list del))
      (setf (emeld-node-children root) (list mod new same sub))
      (setq-local emeld--root-node root)
      (emeld--render)
      ;; m.txt, n.txt and sub/d.txt count; the same file does not.
      (should (= 3 emeld--change-count))
      ;; Session-hidden nodes are not drawn, so they stop counting.
      (setq-local emeld--hidden-paths '("m.txt"))
      (emeld--render)
      (should (= 2 emeld--change-count)))))

(ert-deftest emeld-show-hidden-toggle-reveals-marked-nodes ()
  "H toggles hidden-node visibility and marks shown hidden nodes with H."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths '("m.txt" "sub")
                emeld--left-root "/tmp/x/"
                emeld--right-root "/tmp/y/"
                emeld--column-width 60
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld-show-hidden nil
                emeld-show-strikethrough t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (mod (emeld-node-create :name "m.txt" :parent root
                                   :left-path "/x/m.txt" :right-path "/x/m.txt"
                                   :diff-status 'different))
           (dir (emeld-node-create :name "sub" :is-dir t :parent root :expanded t
                                   :left-path "/x/sub" :right-path "/x/sub"
                                   :diff-status 'different))
           (inner (emeld-node-create :name "inner.txt" :parent dir
                                     :left-path "/x/sub/inner.txt"
                                     :right-path "/x/sub/inner.txt"
                                     :diff-status 'different))
           (keep (emeld-node-create :name "keep.txt" :parent root
                                    :left-path "/x/keep.txt"
                                    :right-path "/x/keep.txt"
                                    :diff-status 'different)))
      (setf (emeld-node-children dir) (list inner)
            (emeld-node-children root) (list mod dir keep)
            emeld--root-node root)
      (emeld--render)
      (let ((rows (emeld-test--rendered-relpaths)))
        (should (member "keep.txt" rows))
        (should-not (member "m.txt" rows))
        (should-not (member "sub" rows))
        (should-not (member "sub/inner.txt" rows)))
      (should (= 1 emeld--change-count))
      (let ((header (emeld--display-state-string)))
        (should (string-match-p "(!) 2 hidden" header))
        (should-not (string-match-p "show-hidden" header)))
      ;; Enabling the view option reveals hidden nodes with H marks on both
      ;; sides, and admits them to the change count.
      (emeld-toggle-show-hidden)
      (should emeld-show-hidden)
      (should (= 3 emeld--change-count))
      (let ((rows (emeld-test--rendered-relpaths)))
        (should (member "m.txt" rows))
        (should (member "sub" rows))
        (should (member "sub/inner.txt" rows)))
      (let ((text (buffer-string)))
        (should (= 2 (how-many "H M m\\.txt" (point-min) (point-max))))
        (should (= 2 (how-many "H \\[-\\] sub" (point-min) (point-max)))))
      (let ((header (emeld--display-state-string)))
        (should (string-match-p "\\[show-hidden: 2\\]" header))
        (should-not (string-match-p "(!) .* hidden" header)))
      ;; Alignment steps over the H marker and lands on the file name.
      (goto-char (emeld--jump-row mod))
      (emeld--move-to-node-name nil)
      (should (looking-at-p "m\\.txt"))
      ;; Toggling off hides them again.
      (emeld-toggle-show-hidden)
      (should-not emeld-show-hidden)
      (should (= 1 emeld--change-count))
      (should-not (member "m.txt" (emeld-test--rendered-relpaths))))))

(ert-deftest emeld-hide-at-point-toggles-shown-node ()
  "C-k on a shown hidden node removes its H mark, and hides it again."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths '("m.txt")
                emeld--left-root "/tmp/x/"
                emeld--right-root "/tmp/y/"
                emeld--column-width 60
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld-show-hidden t
                emeld-show-strikethrough t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (mod (emeld-node-create :name "m.txt" :parent root
                                   :left-path "/x/m.txt" :right-path "/x/m.txt"
                                   :diff-status 'different))
           (keep (emeld-node-create :name "keep.txt" :parent root
                                    :left-path "/x/keep.txt"
                                    :right-path "/x/keep.txt"
                                    :diff-status 'different)))
      (setf (emeld-node-children root) (list mod keep)
            emeld--root-node root)
      (emeld--render)
      (should (string-match-p "H M m\\.txt" (buffer-string)))
      (goto-char (emeld--jump-row mod))
      (emeld--move-to-node-name nil)
      ;; C-k unhides the shown node individually.
      (emeld-hide-at-point)
      (should-not emeld--hidden-paths)
      (should-not (string-match-p "H M m\\.txt" (buffer-string)))
      (should (= 2 emeld--change-count))
      ;; C-k again hides it; it stays shown while show-hidden is on.
      (goto-char (emeld--jump-row mod))
      (emeld--move-to-node-name nil)
      (emeld-hide-at-point)
      (should (equal '("m.txt") emeld--hidden-paths))
      (should (string-match-p "H M m\\.txt" (buffer-string)))
      ;; Turning show-hidden off drops it again.
      (emeld-toggle-show-hidden)
      (should-not (member "m.txt" (emeld-test--rendered-relpaths))))))

(ert-deftest emeld-change-count-string ()
  "The header count is bold, pluralized and suppressed during scans."
  (with-temp-buffer
    (setq-local emeld--change-count 4
                emeld--status-phase 'done)
    (let ((s (emeld--change-count-string)))
      (should (string-match-p "\\`4 changes " s))
      (should (eq 'bold (get-text-property 0 'face s))))
    (setq-local emeld--change-count 1)
    (should (string-match-p "\\`1 change " (emeld--change-count-string)))
    (setq-local emeld--status-phase 'running-diff)
    (should-not (emeld--change-count-string))
    (setq-local emeld--status-phase 'building-tree)
    (should-not (emeld--change-count-string))))

(ert-deftest emeld-change-navigation ()
  "Change movement skips directories, identical files and inline diff lines."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/tmp/x/"
                emeld--right-root "/tmp/y/"
                emeld-show-file-meta nil
                emeld-show-same t
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root  (emeld-node-create :name "root" :is-dir t :expanded t))
           (same  (emeld-node-create :name "a-same.txt" :parent root
                                     :left-path "/x/a" :right-path "/x/a"
                                     :diff-status 'same))
           (dir   (emeld-node-create :name "b-dir" :is-dir t :parent root :expanded t
                                     :diff-status 'different))
           (inner (emeld-node-create :name "inner.txt" :parent dir
                                     :left-path "/x/i" :right-path "/x/i"
                                     :diff-status 'different))
           (mod   (emeld-node-create :name "c-mod.txt" :parent root
                                     :left-path "/x/c" :right-path "/x/c"
                                     :diff-status 'different))
           (new   (emeld-node-create :name "d-new.txt" :parent root
                                     :left-path "/x/d"
                                     :diff-status 'left-only)))
      (setf (emeld-node-inline-diff mod) (list "  @@ -1 +1 @@"))
      (setf (emeld-node-children dir) (list inner))
      (setf (emeld-node-children root) (list same dir mod new))
      (setq-local emeld--root-node root)
      (emeld--render)
      (goto-char (point-min))
      ;; First change: inner.txt (same file and directory rows skipped).
      (emeld-next-change)
      (should (equal "inner.txt" (emeld-node-name (emeld--current-node))))
      (emeld-next-change)
      (should (equal "c-mod.txt" (emeld-node-name (emeld--current-node))))
      ;; The inline diff line under c-mod.txt is not a stop.
      (emeld-next-change)
      (should (equal "d-new.txt" (emeld-node-name (emeld--current-node))))
      ;; No further change: point stays put.
      (emeld-next-change)
      (should (equal "d-new.txt" (emeld-node-name (emeld--current-node))))
      (emeld-previous-change)
      (should (equal "c-mod.txt" (emeld-node-name (emeld--current-node)))))))

(ert-deftest emeld-hunk-navigation ()
  "Hunk movement walks `@@' blocks within and across open peeks."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/tmp/x/"
                emeld--right-root "/tmp/y/"
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (a (emeld-node-create :name "a.txt" :parent root
                                 :left-path "/x/a" :right-path "/y/a"
                                 :diff-status 'different))
           (b (emeld-node-create :name "b.txt" :parent root
                                 :left-path "/x/b" :right-path "/y/b"
                                 :diff-status 'different)))
      (setf (emeld-node-inline-diff a)
            (list "--- a/a.txt" "+++ b/a.txt"
                  "@@ -1 +1 @@" "-old" "+new"
                  "@@ -8 +8 @@" "-x" "+y")
            (emeld-node-inline-diff b)
            (list "@@ -1 +1 @@" "-p" "+q")
            (emeld-node-children root) (list a b)
            emeld--root-node root)
      (emeld--render)
      (goto-char (point-min))
      (emeld-next-hunk)
      (should (eq a (emeld--current-node)))
      (should (= 2 (get-text-property (point) 'emeld-inline-diff-index)))
      (emeld-next-hunk)
      (should (= 5 (get-text-property (point) 'emeld-inline-diff-index)))
      (emeld-next-hunk)
      (should (eq b (emeld--current-node)))
      (should (= 0 (get-text-property (point) 'emeld-inline-diff-index)))
      ;; No further hunk: point stays put.
      (emeld-next-hunk)
      (should (eq b (emeld--current-node)))
      (should (= 0 (get-text-property (point) 'emeld-inline-diff-index)))
      ;; Backwards, crossing into a's last hunk.
      (emeld-previous-hunk)
      (should (eq a (emeld--current-node)))
      (should (= 5 (get-text-property (point) 'emeld-inline-diff-index)))
      (emeld-previous-hunk)
      (should (= 2 (get-text-property (point) 'emeld-inline-diff-index)))
      (emeld-previous-hunk)
      (should (= 2 (get-text-property (point) 'emeld-inline-diff-index))))))

(ert-deftest emeld-hunk-navigation-opens-peeks ()
  "Hunk movement opens peeks with hunks and skips hunk-less files."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/tmp/x/"
                emeld--right-root "/tmp/y/"
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (binary (emeld-node-create :name "a.bin" :parent root
                                      :left-path "/x/a.bin" :right-path "/y/a.bin"
                                      :diff-status 'different))
           (a (emeld-node-create :name "a.txt" :parent root
                                 :left-path "/x/a" :right-path "/y/a"
                                 :diff-status 'different))
           (b (emeld-node-create :name "b.txt" :parent root
                                 :left-path "/x/b" :right-path "/y/b"
                                 :diff-status 'different)))
      (setf (emeld-node-children root) (list binary a b)
            emeld--root-node root)
      (emeld--render)
      (cl-letf (((symbol-function 'emeld--inline-diff-lines)
                 (lambda (node)
                   (pcase (emeld-node-name node)
                     ("a.bin" (list "Binary files a/a.bin and b/a.bin differ"))
                     ("a.txt" (list "@@ -1 +1 @@" "-old" "+new"
                                    "@@ -9 +9 @@" "-x" "+y"))
                     ("b.txt" (list "@@ -1 +1 @@" "-p" "+q"))))))
        ;; Start on the hunk-less binary row: hunk navigation skips it to a's first hunk.
        (emeld-next-change)
        (should (eq binary (emeld--current-node)))
        (emeld-next-hunk)
        (should (eq a (emeld--current-node)))
        (should (= 0 (get-text-property (point) 'emeld-inline-diff-index)))
        (should (emeld-node-inline-diff a))
        (should-not (emeld-node-inline-diff binary))
        (emeld-next-hunk)
        (should (= 3 (get-text-property (point) 'emeld-inline-diff-index)))
        ;; Crossing to b opens its peek too.
        (emeld-next-hunk)
        (should (eq b (emeld--current-node)))
        (should (emeld-node-inline-diff b))
        (should (= 0 (get-text-property (point) 'emeld-inline-diff-index)))
        ;; Previous hunk from b's row leaves the file and lands on a's last hunk.
        (goto-char (emeld--jump-row b))
        (emeld-previous-hunk)
        (should (eq a (emeld--current-node)))
        (should (= 3 (get-text-property (point) 'emeld-inline-diff-index)))
        ;; Next hunk from b's row enters b at its first hunk.
        (goto-char (emeld--jump-row b))
        (emeld-next-hunk)
        (should (eq b (emeld--current-node)))
        (should (= 0 (get-text-property (point) 'emeld-inline-diff-index)))))))

(ert-deftest emeld-section-navigation ()
  "`n'/`p' walk changed files and the hunks of open inline diffs."
  (should (eq (lookup-key emeld-mode-map (kbd "n")) #'emeld-next-section))
  (should (eq (lookup-key emeld-mode-map (kbd "p")) #'emeld-previous-section))
  (should-not (lookup-key emeld-mode-map (kbd "M-n")))
  (should-not (lookup-key emeld-mode-map (kbd "M-p")))
  (should-not (lookup-key emeld-mode-map (kbd "M-N")))
  (should-not (lookup-key emeld-mode-map (kbd "M-P")))
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/tmp/x/"
                emeld--right-root "/tmp/y/"
                emeld-show-file-meta nil
                emeld-show-same t
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (same (emeld-node-create :name "same.txt" :parent root
                                    :left-path "/x/same" :right-path "/y/same"
                                    :diff-status 'same))
           (dir (emeld-node-create :name "dir" :is-dir t :parent root
                                   :expanded t :diff-status 'different))
           (inner (emeld-node-create :name "inner.txt" :parent dir
                                     :left-path "/x/inner" :right-path "/y/inner"
                                     :diff-status 'different))
           (a (emeld-node-create :name "a.txt" :parent root
                                 :left-path "/x/a" :right-path "/y/a"
                                 :diff-status 'different))
           (binary (emeld-node-create :name "binary.bin" :parent root
                                      :left-path "/x/bin" :right-path "/y/bin"
                                      :diff-status 'different))
           (b (emeld-node-create :name "b.txt" :parent root
                                 :left-path "/x/b" :right-path "/y/b"
                                 :diff-status 'different))
           (c (emeld-node-create :name "c.txt" :parent root
                                 :left-path "/x/c" :right-path "/y/c"
                                 :diff-status 'different)))
      (setf (emeld-node-inline-diff a)
            (list "--- a/a.txt" "+++ b/a.txt"
                  "@@ -1 +1 @@" "-old" "+new"
                  "@@ -8 +8 @@" "-x" "+y")
            (emeld-node-inline-diff binary)
            (list "Binary files a/bin and b/bin differ")
            (emeld-node-children dir) (list inner)
            (emeld-node-children root) (list same dir a binary b c)
            emeld--root-node root)
      (emeld--render)
      (goto-char (point-min))
      ;; Directory and identical rows are skipped; the first stop is inner.
      (emeld-next-section)
      (should (eq inner (emeld--current-node)))
      (emeld-next-section)
      (should (eq a (emeld--current-node)))
      ;; The open peek's hunk headers are stops.
      (emeld-next-section)
      (should (eq a (emeld--current-node)))
      (should (= 2 (get-text-property (point) 'emeld-inline-diff-index)))
      (emeld-next-section)
      (should (= 5 (get-text-property (point) 'emeld-inline-diff-index)))
      ;; The binary notice is not a hunk stop, but its file row is.
      (emeld-next-section)
      (should (eq binary (emeld--current-node)))
      (emeld-next-section)
      (should (eq b (emeld--current-node)))
      (emeld-next-section)
      (should (eq c (emeld--current-node)))
      (emeld-next-section)
      (should (eq c (emeld--current-node)))
      ;; Backwards: b, binary, a's last hunk, a's first hunk, a's row, inner.
      (emeld-previous-section)
      (should (eq b (emeld--current-node)))
      (emeld-previous-section)
      (should (eq binary (emeld--current-node)))
      (emeld-previous-section)
      (should (eq a (emeld--current-node)))
      (should (= 5 (get-text-property (point) 'emeld-inline-diff-index)))
      (emeld-previous-section)
      (should (= 2 (get-text-property (point) 'emeld-inline-diff-index)))
      (emeld-previous-section)
      (should (eq a (emeld--current-node)))
      (should-not (get-text-property (point) 'emeld-inline-diff-index))
      (emeld-previous-section)
      (should (eq inner (emeld--current-node)))
      (emeld-previous-section)
      (should (eq inner (emeld--current-node))))))

(ert-deftest emeld-reset-view-restores-tree ()
  "Resetting closes peeks, unhides, widens, unfolds and restores layout."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths '("gone.txt")
                emeld--left-root "/tmp/x/"
                emeld--right-root "/tmp/y/"
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld-show-hidden t
                emeld--git-mode nil
                emeld--narrow-pattern "mod"
                emeld--narrow-glob-p nil
                emeld--narrow-kept (make-hash-table :test #'equal)
                emeld--git-commit-expanded t
                emeld-indent-offset 7
                emeld-column-ratio 40
                emeld-tree-density 'compact)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (dir  (emeld-node-create :name "sub" :is-dir t :parent root
                                    :expanded t :scanned t
                                    :diff-status 'different))
           (mod  (emeld-node-create :name "mod.txt" :parent dir
                                    :left-path "/x/sub/mod.txt"
                                    :right-path "/y/sub/mod.txt"
                                    :diff-status 'different))
           (lazy (emeld-node-create :name "lazy" :is-dir t :parent root
                                    :expanded nil :scanned nil
                                    :diff-status 'unscanned)))
      (setf (emeld-node-inline-diff mod) (list "@@ -1 +1 @@" "-old" "+new")
            (emeld-node-children dir) (list mod)
            (emeld-node-children root) (list dir lazy)
            emeld--root-node root)
      (emeld--render)
      ;; Put point on mod's peek, then simulate a collapsed ancestor.
      (goto-char (emeld--inline-diff-line-pos mod 1))
      (should (emeld-node-inline-diff mod))
      (setf (emeld-node-expanded dir) nil)
      (emeld-reset-view)
      (should-not (emeld-node-inline-diff mod))
      (should-not emeld--hidden-paths)
      (should-not emeld-show-hidden)
      (should-not emeld--narrow-pattern)
      (should-not emeld--narrow-kept)
      (should-not emeld--git-commit-expanded)
      (should (emeld-node-expanded root))
      (should (emeld-node-expanded dir))
      ;; An unscanned depth-limited directory stays folded.
      (should-not (emeld-node-expanded lazy))
      (should (= 2 emeld-indent-offset))
      (should (= 50 emeld-column-ratio))
      (should (eq 'wide emeld-tree-density))
      ;; Point follows the node it was on, now on its file row.
      (should (eq mod (emeld--current-node))))))

(ert-deftest emeld-reset-expansion-git-mode ()
  "Git-mode reset expands changed dirs and collapses unchanged ones."
  (with-temp-buffer
    (setq-local emeld--git-mode t)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded nil))
           (changed (emeld-node-create :name "changed" :is-dir t :parent root
                                       :expanded nil :diff-status 'different))
           (same (emeld-node-create :name "same" :is-dir t :parent root
                                    :expanded t :diff-status 'same))
           (lazy (emeld-node-create :name "lazy" :is-dir t :parent root
                                    :expanded t :scanned nil
                                    :diff-status 'unscanned)))
      (setf (emeld-node-children root) (list changed same lazy)
            emeld--root-node root)
      (emeld--reset-expansion)
      (should (emeld-node-expanded root))
      (should (emeld-node-expanded changed))
      (should-not (emeld-node-expanded same))
      (should-not (emeld-node-expanded lazy)))))

(ert-deftest emeld-toggle-inline-diff-collapse-returns-to-name ()
  "Collapsing from inside a peek returns point to the file's name."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/tmp/x/"
                emeld--right-root "/tmp/y/"
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (mod (emeld-node-create :name "mod.txt" :parent root
                                   :left-path "/x/mod.txt"
                                   :right-path "/y/mod.txt"
                                   :diff-status 'different))
           (gone (emeld-node-create :name "deleted.txt" :parent root
                                    :right-path "/y/deleted.txt"
                                    :diff-status 'right-only)))
      (setf (emeld-node-inline-diff mod)
            (list "--- a/mod.txt" "+++ b/mod.txt"
                  "@@ -1 +1 @@" "-old" "+new")
            (emeld-node-inline-diff gone)
            (list "@@ -0,0 +1 @@" "+gone")
            (emeld-node-children root) (list mod gone)
            emeld--root-node root)
      (emeld--render)
      ;; Modified file: collapsing from the hunk body lands on the left name.
      (goto-char (emeld--inline-diff-line-pos mod 3))
      (should (get-text-property (point) 'emeld-inline-diff))
      (emeld-toggle-inline-diff)
      (should-not (emeld-node-inline-diff mod))
      (should (eq mod (emeld--current-node)))
      (should (looking-at-p "mod\\.txt"))
      ;; Right-only file: its name only exists on the right.
      (goto-char (emeld--inline-diff-line-pos gone 1))
      (emeld-toggle-inline-diff)
      (should-not (emeld-node-inline-diff gone))
      (should (eq gone (emeld--current-node)))
      (should (looking-at-p "deleted\\.txt")))))

(ert-deftest emeld-inline-expand-command ()
  "`emeld-inline-expand' peeks files and toggles directories."
  (should (eq (lookup-key emeld-mode-map (kbd "SPC")) #'emeld-inline-expand))
  (let ((left (make-temp-file "emeld-inline-left-" t))
        (right (make-temp-file "emeld-inline-right-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "mod.txt" left)
            (insert "old\n"))
          (with-temp-file (expand-file-name "mod.txt" right)
            (insert "new\n"))
          (with-temp-buffer
            (setq-local emeld--status-phase 'done
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--hidden-paths nil
                        emeld--left-root (file-name-as-directory left)
                        emeld--right-root (file-name-as-directory right)
                        emeld-show-file-meta nil
                        emeld-show-same nil
                        emeld-show-files t
                        emeld-show-added t
                        emeld-show-different t
                        emeld--git-mode nil)
            (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
                   (dir (emeld-node-create :name "sub" :parent root :is-dir t
                                           :expanded t :diff-status 'different))
                   (file (emeld-node-create
                          :name "mod.txt" :parent root
                          :left-path (expand-file-name "mod.txt" left)
                          :right-path (expand-file-name "mod.txt" right)
                          :diff-status 'different)))
              (setf (emeld-node-children root) (list dir file)
                    emeld--root-node root)
              (emeld--render)
              ;; On a file, SPC opens and closes the inline diff peek.
              (goto-char (emeld--jump-row file))
              (emeld-inline-expand)
              (should (emeld-node-inline-diff file))
              (emeld-inline-expand)
              (should-not (emeld-node-inline-diff file))
              ;; On a directory, SPC still toggles expansion.
              (goto-char (emeld--jump-row dir))
              (emeld-inline-expand)
              (should-not (emeld-node-expanded dir))
              (emeld-inline-expand)
              (should (emeld-node-expanded dir)))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-render-reanchors-tab-bar-markers ()
  "A render keeps tab-bar history point markers on their node rows."
  (require 'tab-bar)
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/tmp/x/"
                emeld--right-root "/tmp/y/"
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (a (emeld-node-create :name "a.txt" :parent root
                                 :left-path "/x/a" :right-path "/y/a"
                                 :diff-status 'different))
           (b (emeld-node-create :name "b.txt" :parent root
                                 :left-path "/x/b" :right-path "/y/b"
                                 :diff-status 'different)))
      (setf (emeld-node-children root) (list a b)
            emeld--root-node root)
      (emeld--render)
      (goto-char (emeld--jump-row b))
      (emeld--move-to-node-name nil)
      (let ((marker (point-marker))
            (pos (point)))
        (let ((tab-bar-history-old (list (cons 'wc-point marker)))
              (tab-bar-history-back (make-hash-table :test #'eq))
              (tab-bar-history-forward (make-hash-table :test #'eq)))
          (puthash (selected-frame)
                   (list (list (cons 'wc-point marker)))
                   tab-bar-history-back)
          ;; The render erases the buffer; the marker must land back on b.
          (emeld--render)
          (should (= pos (marker-position marker)))
          (goto-char marker)
          (should (eq b (emeld--current-node)))
          (should (looking-at-p "b\\.txt")))))))

(ert-deftest emeld-jump-candidates-respect-filters ()
  "Jump candidates honour status toggles, shows and session hides."
  (with-temp-buffer
    (setq-local emeld--git-mode nil
                emeld--hidden-paths nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t)
    (let* ((root (emeld-node-create :name "" :is-dir t :expanded t))
           (mod (emeld-node-create :name "mod.txt" :diff-status 'different
                                   :left-path "/x/mod.txt" :right-path "/y/mod.txt"
                                   :parent root))
           (same (emeld-node-create :name "same.txt" :diff-status 'same
                                    :left-path "/x/same.txt" :right-path "/y/same.txt"
                                    :parent root))
           (new (emeld-node-create :name "new.txt" :diff-status 'left-only
                                   :left-path "/x/new.txt" :parent root))
           (dir (emeld-node-create :name "sub" :is-dir t :diff-status 'different
                                   :expanded nil :parent root))
           (deep (emeld-node-create :name "deep.txt" :diff-status 'different
                                    :left-path "/x/sub/deep.txt"
                                    :right-path "/y/sub/deep.txt"
                                    :parent dir)))
      (setf (emeld-node-children dir) (list deep)
            (emeld-node-children root) (list mod same new dir)
            emeld--root-node root)
      (cl-flet ((names ()
                  (mapcar #'emeld--node-relpath
                          (emeld--collect-jump-files root))))
        (should (member "mod.txt" (names)))
        (should (member "new.txt" (names)))
        ;; Folded directories are still descended into.
        (should (member "sub/deep.txt" (names)))
        ;; Identical files stay out while Same is off…
        (should-not (member "same.txt" (names)))
        (setq emeld-show-same t)
        (should (member "same.txt" (names)))
        ;; …and a session-hidden directory prunes its subtree unless shown.
        (setq emeld--hidden-paths (list "sub"))
        (should-not (member "sub/deep.txt" (names)))
        (setq-local emeld-show-hidden t)
        (should (member "sub/deep.txt" (names)))
        (setq-local emeld-show-hidden nil)))))

(ert-deftest emeld-jump-to-file-reveals-and-moves ()
  "Jumping to a file expands folded ancestors and lands on its name."
  (with-temp-buffer
    (setq-local emeld--marked-paths (make-hash-table :test #'equal)
                emeld--git-mode nil
                emeld--status-phase 'done
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (dir (emeld-node-create :name "sub" :is-dir t :expanded nil
                                   :diff-status 'different :parent root))
           (file (emeld-node-create :name "deep.txt" :diff-status 'different
                                    :left-path "/x/sub/deep.txt"
                                    :right-path "/y/sub/deep.txt"
                                    :parent dir)))
      (setf (emeld-node-children dir) (list file)
            (emeld-node-children root) (list dir)
            emeld--root-node root)
      (emeld--render)
      ;; The folded directory's file row is not rendered yet.
      (goto-char (point-min))
      (should-not (search-forward "deep.txt" nil t))
      (let ((seen nil))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt collection &rest _)
                     (setq seen collection)
                     (caar collection))))
          (emeld-jump-to-file))
        ;; The candidate names the path with its status marker.
        (should (equal '("sub/deep.txt (M)") (mapcar #'car seen))))
      ;; Ancestors unfolded, and point is on the file's name.
      (should (emeld-node-expanded dir))
      (should (eq (emeld--current-node) file))
      (should (looking-at-p "deep\\.txt")))))

(defun emeld-test--rendered-relpaths ()
  "Return the node rows currently rendered, as relpaths, in order.
Peek lines are skipped (they carry the file's node property too)."
  (let (out)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((node (get-text-property (point) 'emeld-node)))
          (when (and node
                     (not (get-text-property (point) 'emeld-inline-diff)))
            (push (emeld--node-relpath node) out)))
        (forward-line 1)))
    (nreverse out)))

(defun emeld-test--mark-cell (node side)
  "Return the buffer position of NODE's rendered mark cell on SIDE."
  (save-excursion
    (let ((row (emeld--jump-row node)))
      (when row
        (goto-char row)
        (text-property-any (line-beginning-position) (line-end-position)
                           'emeld-mark-cell side)))))

(defun emeld-test--scan-tree (left right)
  "Build and return an emeld root node by diffing LEFT and RIGHT.
The caller must have set the comparison roots and display toggles."
  (let ((root (emeld-node-create
               :name "root" :is-dir t :expanded t
               :left-path (file-name-as-directory left)
               :right-path (file-name-as-directory right))))
    (setf (emeld-node-children root)
          (emeld--entries-to-nodes
           (emeld--diff-subdir-entries left right) "" root))
    root))

(ert-deftest emeld-rescan-subtree-directory ()
  "Rescanning a directory updates that subtree and preserves expansion."
  (should (eq (lookup-key emeld-mode-map (kbd "C-c C-s"))
              #'emeld-rescan-subtree))
  (let ((left (make-temp-file "emeld-rescan-l" t))
        (right (make-temp-file "emeld-rescan-r" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "sub/deep" left) t)
          (make-directory (expand-file-name "sub/deep" right) t)
          (with-temp-file (expand-file-name "sub/deep/a.txt" left)
            (insert "same\n"))
          (with-temp-file (expand-file-name "sub/deep/a.txt" right)
            (insert "same\n"))
          (with-temp-file (expand-file-name "other.txt" left)
            (insert "left\n"))
          (with-temp-file (expand-file-name "other.txt" right)
            (insert "right\n"))
          (with-temp-file (expand-file-name "outside.txt" left)
            (insert "same\n"))
          (with-temp-file (expand-file-name "outside.txt" right)
            (insert "same\n"))
          (with-temp-buffer
            (setq-local emeld--status-phase 'done
                        emeld--left-root (file-name-as-directory left)
                        emeld--right-root (file-name-as-directory right)
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--hidden-paths nil
                        emeld-show-file-meta nil
                        emeld-show-same t
                        emeld-show-files t
                        emeld-show-added t
                        emeld-show-different t
                        emeld--git-mode nil)
            (setq-local emeld--root-node (emeld-test--scan-tree left right))
            (let* ((sub (emeld--find-node "sub"))
                   (deep (emeld--find-node "sub/deep"))
                   (outside (emeld--find-node "outside.txt")))
              (setf (emeld-node-expanded deep) nil)
              (emeld--render)
              (should (eq 'same (emeld-node-diff-status sub)))
              (goto-char (emeld--jump-row sub))
              (with-temp-file (expand-file-name "sub/deep/a.txt" right)
                (insert "changed\n"))
              (emeld-rescan-subtree)
              (should (eq sub (emeld--current-node)))
              (should (eq 'different (emeld-node-diff-status sub)))
              (should (eq 'different (emeld-node-diff-status
                                      (emeld--find-node "sub/deep/a.txt"))))
              (should-not (emeld-node-expanded (emeld--find-node "sub/deep")))
              (should (eq outside (emeld--find-node "outside.txt")))
              (should (eq 'same (emeld-node-diff-status outside))))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-rescan-subtree-file ()
  "Rescanning a file re-checks its status and removes it when gone."
  (let ((left (make-temp-file "emeld-rescan-fl" t))
        (right (make-temp-file "emeld-rescan-fr" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "f.txt" left) (insert "same\n"))
          (with-temp-file (expand-file-name "f.txt" right) (insert "same\n"))
          (with-temp-buffer
            (setq-local emeld--status-phase 'done
                        emeld--left-root (file-name-as-directory left)
                        emeld--right-root (file-name-as-directory right)
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--hidden-paths nil
                        emeld-show-file-meta nil
                        emeld-show-same t
                        emeld-show-files t
                        emeld-show-added t
                        emeld-show-different t
                        emeld--git-mode nil)
            (setq-local emeld--root-node (emeld-test--scan-tree left right))
            (let ((file (emeld--find-node "f.txt")))
              (emeld--render)
              (goto-char (emeld--jump-row file))
              (with-temp-file (expand-file-name "f.txt" right)
                (insert "changed\n"))
              (emeld-rescan-subtree)
              (should (eq file (emeld--current-node)))
              (should (eq 'different (emeld-node-diff-status file)))
              (with-temp-file (expand-file-name "f.txt" right)
                (insert "same\n"))
              (emeld-rescan-subtree)
              (should (eq 'same (emeld-node-diff-status file)))
              (delete-file (expand-file-name "f.txt" left))
              (delete-file (expand-file-name "f.txt" right))
              (emeld-rescan-subtree)
              (should-not (emeld--find-node "f.txt")))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-rescan-subtree-one-sided-directory ()
  "A one-sided subtree is re-listed and becomes both-sided when possible."
  (let ((left (make-temp-file "emeld-rescan-ol" t))
        (right (make-temp-file "emeld-rescan-or" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "only" left) t)
          (with-temp-file (expand-file-name "only/a.txt" left) (insert "a\n"))
          (with-temp-buffer
            (setq-local emeld--status-phase 'done
                        emeld--left-root (file-name-as-directory left)
                        emeld--right-root (file-name-as-directory right)
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--hidden-paths nil
                        emeld-show-file-meta nil
                        emeld-show-same t
                        emeld-show-files t
                        emeld-show-added t
                        emeld-show-different t
                        emeld--git-mode nil)
            (setq-local emeld--root-node (emeld-test--scan-tree left right))
            (let ((only (emeld--find-node "only")))
              (emeld--render)
              (goto-char (emeld--jump-row only))
              (with-temp-file (expand-file-name "only/b.txt" left) (insert "b\n"))
              (delete-file (expand-file-name "only/a.txt" left))
              (emeld-rescan-subtree)
              (should (eq only (emeld--current-node)))
              (should (eq 'left-only (emeld-node-diff-status only)))
              (should-not (emeld--find-node "only/a.txt"))
              (should (eq 'left-only (emeld-node-diff-status
                                      (emeld--find-node "only/b.txt"))))
              ;; The missing side appears: the same node becomes both-sided.
              (make-directory (expand-file-name "only" right))
              (with-temp-file (expand-file-name "only/b.txt" right) (insert "b\n"))
              (emeld-rescan-subtree)
              (should (eq 'same (emeld-node-diff-status only)))
              (should (equal (expand-file-name "only" right)
                             (emeld-node-right-path only))))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-rescan-subtree-full-fallback ()
  "Prefix, root, and git mode use the full rescan."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil
                emeld--root-node (emeld-node-create :name "root"
                                                    :is-dir t :expanded t))
    (emeld--render)
    (goto-char (emeld--jump-row emeld--root-node))
    (let ((calls 0))
      (cl-letf (((symbol-function 'emeld-rescan)
                 (lambda () (cl-incf calls))))
        (emeld-rescan-subtree '(4))    ; prefix argument
        (should (= 1 calls))
        (emeld-rescan-subtree)         ; root node
        (should (= 2 calls))
        (setq-local emeld--git-mode t)
        (emeld-rescan-subtree)         ; git mode
        (should (= 3 calls))))))

(ert-deftest emeld-narrow-scopes-the-tree ()
  "Narrowing keeps matches and ancestors and scopes counts and candidates."
  (with-temp-buffer
    (setq-local emeld--marked-paths (make-hash-table :test #'equal)
                emeld--git-mode nil
                emeld--status-phase 'done
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (src (emeld-node-create :name "src" :is-dir t :expanded t
                                   :diff-status 'different :parent root))
           (doc (emeld-node-create :name "doc" :is-dir t :expanded t
                                   :diff-status 'different :parent root))
           (a (emeld-node-create :name "a.el" :diff-status 'different
                                 :left-path "/x/src/a.el" :right-path "/y/src/a.el"
                                 :parent src))
           (b (emeld-node-create :name "b.txt" :diff-status 'different
                                 :left-path "/x/src/b.txt" :right-path "/y/src/b.txt"
                                 :parent src))
           (c (emeld-node-create :name "c.el" :diff-status 'different
                                 :left-path "/x/doc/c.el" :right-path "/y/doc/c.el"
                                 :parent doc))
           (d (emeld-node-create :name "d.md" :diff-status 'different
                                 :left-path "/x/d.md" :right-path "/y/d.md"
                                 :parent root)))
      (setf (emeld-node-children src) (list a b)
            (emeld-node-children doc) (list c)
            (emeld-node-children root) (list src doc d)
            emeld--root-node root)
      (emeld--render)
      (should (= 4 emeld--change-count))
      (let ((current-prefix-arg nil))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) "\\.el\\'")))
          (call-interactively #'emeld-narrow)))
      (should (= 2 emeld--change-count))
      (let ((rows (emeld-test--rendered-relpaths)))
        (should (member "src" rows))
        (should (member "doc" rows))
        (should (member "src/a.el" rows))
        (should (member "doc/c.el" rows))
        (should-not (member "src/b.txt" rows))
        (should-not (member "d.md" rows)))
      ;; Jump-to-file candidates follow the narrow.
      (should (equal '("doc/c.el" "src/a.el")
                     (sort (mapcar #'emeld--node-relpath
                                   (emeld--collect-jump-files emeld--root-node))
                           #'string<)))
      ;; The header flags the active narrow.
      (should (string-match-p "\\[narrow: " (emeld--display-state-string)))
      ;; Widening restores the full tree and its counts.
      (emeld-widen)
      (should (= 4 emeld--change-count))
      (should-not (string-match-p "\\[narrow: " (emeld--display-state-string)))
      (should (member "src/b.txt" (emeld-test--rendered-relpaths))))))

(ert-deftest emeld-narrow-glob ()
  "A glob narrow follows the filter-group rules for filenames and paths."
  (with-temp-buffer
    (setq-local emeld--marked-paths (make-hash-table :test #'equal)
                emeld--git-mode nil
                emeld--status-phase 'done
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (src (emeld-node-create :name "src" :is-dir t :expanded t
                                   :diff-status 'different :parent root))
           (doc (emeld-node-create :name "doc" :is-dir t :expanded t
                                   :diff-status 'different :parent root))
           (a (emeld-node-create :name "a.el" :diff-status 'different
                                 :left-path "/x/src/a.el" :right-path "/y/src/a.el"
                                 :parent src))
           (b (emeld-node-create :name "b.txt" :diff-status 'different
                                 :left-path "/x/src/b.txt" :right-path "/y/src/b.txt"
                                 :parent src))
           (c (emeld-node-create :name "c.el" :diff-status 'different
                                 :left-path "/x/doc/c.el" :right-path "/y/doc/c.el"
                                 :parent doc)))
      (setf (emeld-node-children src) (list a b)
            (emeld-node-children doc) (list c)
            (emeld-node-children root) (list src doc)
            emeld--root-node root)
      (emeld--render)
      ;; A filename glob matches anywhere…
      (let ((current-prefix-arg '(4)))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) "*.el")))
          (call-interactively #'emeld-narrow)))
      (should (eq t emeld--narrow-glob-p))
      (let ((rows (emeld-test--rendered-relpaths)))
        (should (member "src/a.el" rows))
        (should (member "doc/c.el" rows))
        (should-not (member "src/b.txt" rows)))
      ;; …and a glob with a slash matches the relative path.
      (let ((current-prefix-arg '(4)))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) "src/*")))
          (call-interactively #'emeld-narrow)))
      (let ((rows (emeld-test--rendered-relpaths)))
        (should (member "src" rows))
        (should (member "src/a.el" rows))
        (should (member "src/b.txt" rows))
        (should-not (member "doc" rows))
        (should-not (member "doc/c.el" rows)))
      (emeld-widen))))

(ert-deftest emeld-narrow-expands-match-ancestors ()
  "Narrowing expands collapsed directories on the way to a match."
  (with-temp-buffer
    (setq-local emeld--marked-paths (make-hash-table :test #'equal)
                emeld--git-mode nil
                emeld--status-phase 'done
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (src (emeld-node-create :name "src" :is-dir t :expanded nil
                                   :diff-status 'different :parent root))
           (a (emeld-node-create :name "a.el" :diff-status 'different
                                 :left-path "/x/src/a.el" :right-path "/y/src/a.el"
                                 :parent src)))
      (setf (emeld-node-children src) (list a)
            (emeld-node-children root) (list src)
            emeld--root-node root)
      (emeld--render)
      (should-not (string-match-p "a\\.el" (buffer-string)))
      (let ((current-prefix-arg nil))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) "a\\.el")))
          (call-interactively #'emeld-narrow)))
      (should (emeld-node-expanded src))
      (should (string-match-p "a\\.el" (buffer-string)))
      (emeld-widen))))

(ert-deftest emeld-delete-one-captures-trash ()
  "`emeld--delete-one' returns the trash location it moved PATH to."
  (let* ((tmp (make-temp-file "emeld-trash" t))
         (trash-directory (expand-file-name "TRASH" tmp))
         (f (expand-file-name "v.txt" tmp)))
    (unwind-protect
        (progn
          (with-temp-file f (insert "x"))
          (let ((trash (emeld--delete-one f)))
            (should-not (file-exists-p f))
            (should (stringp trash))
            (should (file-exists-p trash))))
      (delete-directory tmp t))))

(ert-deftest emeld-delete-at-point-logs-and-undo-restores ()
  "Deleting at point logs a restorable entry; undo brings the file back."
  (let* ((left (make-temp-file "emeldL" t))
         (right (make-temp-file "emeldR" t))
         (tmp (make-temp-file "emeld-trash" t))
         (trash-directory (expand-file-name "TRASH" tmp)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "v.txt" left) (insert "data"))
          (with-temp-buffer
            (setq-local emeld--left-root left
                        emeld--right-root right
                        emeld--column-width 40
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--op-log nil)
            (let ((node (emeld-node-create :name "v.txt"
                                           :left-path (expand-file-name "v.txt" left)
                                           :right-path nil))
                  (refreshed 0))
              (insert (propertize "v" 'emeld-node node))
              (goto-char (point-min))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                        ((symbol-function 'emeld-refresh)
                         (lambda (&rest _) (setq refreshed (1+ refreshed)))))
                (emeld-delete-at-point)
                (should-not (file-exists-p (expand-file-name "v.txt" left)))
                (should (= 1 (length emeld--op-log)))
                (let ((before refreshed))
                  (emeld-undo-last-op)
                  ;; Undoing a delete rescans the whole comparison so the
                  ;; restored file shows up.
                  (should (> refreshed before)))
                (should (file-exists-p (expand-file-name "v.txt" left)))
                (should (equal "data" (with-temp-buffer
                                        (insert-file-contents (expand-file-name "v.txt" left))
                                        (buffer-string))))
                (should (null emeld--op-log))))))
      (delete-directory left t)
      (delete-directory right t)
      (delete-directory tmp t))))

(ert-deftest emeld-undo-copy-removes-dest ()
  "Undoing a copy entry trashes the copied destination."
  (let* ((tmp (make-temp-file "emeld-undo" t))
         (trash-directory (expand-file-name "TRASH" tmp))
         (dest (expand-file-name "copied.txt" tmp)))
    (unwind-protect
        (progn
          (with-temp-file dest (insert "copied"))
          (with-temp-buffer
            (setq-local emeld--left-root tmp
                        emeld--right-root tmp
                        emeld--op-log (list (list :type 'copy :src "/elsewhere/a.txt"
                                                 :dest dest :time (current-time)
                                                 :is-dir nil :mirror nil)))
            (cl-letf (((symbol-function 'emeld-refresh) (lambda () nil)))
              (emeld-undo-last-op)
              (should-not (file-exists-p dest))
              (should (null emeld--op-log)))))
      (delete-directory tmp t))))

(ert-deftest emeld-undo-empty-errors ()
  "Undo with an empty log signals an error."
  (with-temp-buffer
    (setq-local emeld--op-log nil)
    (should-error (emeld-undo-last-op))))

(defmacro emeld--with-temp-recent (&rest body)
  "Run BODY with `emeld-recent' isolated, persisting to a temp file."
  (declare (indent 0) (debug t))
  `(let* ((emeld-recent-file (make-temp-file "emeld-recent"))
          (emeld-recent nil))
     (unwind-protect (progn ,@body)
       (delete-file emeld-recent-file))))

(ert-deftest emeld-recent-push-dedupes-and-caps ()
  "Recent pushes move to front, drop duplicates, and honor the cap."
  (emeld--with-temp-recent
    (let ((emeld-recent-max 3))
      (emeld--recent-push '(dir "/a" "/b" nil))
      (emeld--recent-push '(dir "/c" "/d" nil))
      (emeld--recent-push '(dir "/a" "/b" nil))
      (should (equal emeld-recent '((dir "/a" "/b" nil) (dir "/c" "/d" nil))))
      (emeld--recent-push '(dir "/e" "/f" nil))
      (emeld--recent-push '(dir "/g" "/h" nil))
      (should (= 3 (length emeld-recent)))
      (should (equal (car emeld-recent) '(dir "/g" "/h" nil))))
    ;; Pushes are written through to the persistence file immediately.
    (with-temp-buffer
      (insert-file-contents emeld-recent-file)
      (goto-char (point-min))
      (should (equal (read (current-buffer)) emeld-recent)))))

(ert-deftest emeld-recent-valid-and-label ()
  "Validity drops missing dirs; labels describe each entry kind."
  (let ((left (make-temp-file "emeldL" t))
        (right (make-temp-file "emeldR" t)))
    (unwind-protect
        (progn
          (should (emeld--recent-valid-p (list 'dir left right nil)))
          (should-not (emeld--recent-valid-p (list 'dir left "/nonexistent-emeld")))
          (should (emeld--recent-valid-p (list 'git left "HEAD" 'working)))
          (should-not (emeld--recent-valid-p '(nonsense)))
          (should (string-match-p "<->" (emeld--recent-label (list 'dir left right nil))))
          (should (string-match-p "working" (emeld--recent-label (list 'git left "HEAD" 'working))))
          (should (string-match-p "history from" (emeld--recent-label (list 'history left "HEAD")))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-recent-open-dispatches ()
  "Reopening routes dir/git/history entries to their commands."
  (let (called)
    (cl-letf (((symbol-function 'emeld-diff)
               (lambda (&rest args) (setq called (cons 'diff args))))
              ((symbol-function 'emeld-git-diff)
               (lambda (&rest args) (setq called (cons 'git args))))
              ((symbol-function 'emeld-git-step-history)
               (lambda (&rest args) (setq called (cons 'hist args)))))
      (emeld--recent-open '(dir "/l" "/r" nil))
      (should (equal called '(diff "/l" "/r" nil)))
      (emeld--recent-open '(git "/repo" "HEAD~1" "HEAD"))
      (should (equal called '(git "/repo" "HEAD~1" "HEAD")))
      (emeld--recent-open '(history "/repo" "HEAD"))
      (should (equal called '(hist "/repo" "HEAD"))))))

(ert-deftest emeld-diff-pushes-recent ()
  "Starting a comparison records it in `emeld-recent' and persists it."
  (emeld--with-temp-recent
    (let ((left (make-temp-file "emeldL" t))
          (right (make-temp-file "emeldR" t)))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'emeld-refresh) (lambda () nil)))
              (emeld-diff left right))
            (should (= 1 (length emeld-recent)))
            (should (eq 'dir (caar emeld-recent)))
            ;; The entry is on disk straight away.
            (with-temp-buffer
              (insert-file-contents emeld-recent-file)
              (goto-char (point-min))
              (should (equal (read (current-buffer)) emeld-recent))))
        (dolist (b (buffer-list))
          (when (string-prefix-p "*emeld: " (buffer-name b))
            (kill-buffer b)))
        (delete-directory left t)
        (delete-directory right t)))))

(ert-deftest emeld-recent-empty-errors ()
  "No valid recents signals an error instead of prompting."
  (let ((emeld-recent nil))
    (should-error (emeld-recent))))

(ert-deftest emeld-recent-save-load-roundtrip ()
  "`emeld-recent' is written to and read back from `emeld-recent-file'."
  (let* ((emeld-recent-file (make-temp-file "emeld-recent"))
         (entries '((dir "/a" "/b" 2)
                    (git "/repo" "HEAD" working)
                    (history "/repo" "HEAD")))
         (emeld-recent entries))
    (unwind-protect
        (progn
          (emeld--recent-save)
          (let ((emeld-recent nil))
            (emeld--recent-load t)
            (should (equal emeld-recent entries))))
      (delete-file emeld-recent-file))))

(ert-deftest emeld-recent-load-filters-and-caps ()
  "Loading drops malformed entries and honors `emeld-recent-max'."
  (let* ((emeld-recent-file (make-temp-file "emeld-recent"))
         (emeld-recent-max 2)
         (emeld-recent '((dir "/a" "/b" nil)
                         (bogus "/nope")
                         (dir "/c" "/d" nil)
                         (dir "/e" "/f" nil))))
    (unwind-protect
        (progn
          (emeld--recent-save)
          (let ((emeld-recent nil))
            (emeld--recent-load t)
            (should (equal emeld-recent '((dir "/a" "/b" nil)
                                          (dir "/c" "/d" nil))))))
      (delete-file emeld-recent-file))))

(ert-deftest emeld-mark-dir-from-dired ()
  "Marking in dired records that buffer's directory as side A.
Comparing from another dired buffer pairs it with that directory."
  (let* ((tmp-a (make-temp-file "emeld-marks-a" t))
         (tmp-b (make-temp-file "emeld-marks-b" t))
         (emeld-dir-a nil)
         (dired-a nil)
         (dired-b nil))
    (unwind-protect
        (progn
          (setq dired-a (dired-noselect tmp-a)
                dired-b (dired-noselect tmp-b))
          (with-current-buffer dired-a (emeld-mark-dir-a))
          (should (equal emeld-dir-a (directory-file-name (expand-file-name tmp-a))))
          (let (captured)
            (cl-letf (((symbol-function 'emeld-diff)
                       (lambda (&rest args) (setq captured args))))
              (with-current-buffer dired-b (emeld-compare-marked-dirs 2)))
            (should (equal captured
                           (list (directory-file-name (expand-file-name tmp-a))
                                 (directory-file-name (expand-file-name tmp-b))
                                 2)))))
      (dolist (buf (list dired-a dired-b))
        (when (buffer-live-p buf) (kill-buffer buf)))
      (delete-directory tmp-a t)
      (delete-directory tmp-b t))))

(ert-deftest emeld-mark-dir-uses-default-directory ()
  "Outside dired, marking records the buffer's `default-directory'."
  (let ((emeld-dir-a nil))
    (with-temp-buffer
      (setq default-directory "/marked-a/")
      (emeld-mark-dir-a))
    (should (equal emeld-dir-a "/marked-a"))))

(ert-deftest emeld-compare-marked-dirs-dispatch ()
  "Comparing calls `emeld-diff' with A, the current directory and depth."
  (let ((emeld-dir-a "/a")
        captured)
    (cl-letf (((symbol-function 'file-directory-p)
               (lambda (d) (member d '("/a" "/b"))))
              ((symbol-function 'emeld-diff)
               (lambda (&rest args) (setq captured args))))
      (with-temp-buffer
        (setq default-directory "/b/")
        (emeld-compare-marked-dirs 3)))
    (should (equal captured '("/a" "/b" 3)))))

(ert-deftest emeld-compare-marked-dirs-validates ()
  "No mark, same directory, or a stale mark all error."
  (let ((emeld-dir-a nil))
    (should-error (emeld-compare-marked-dirs) :type 'user-error))
  (let ((emeld-dir-a "/x"))
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t)))
      (with-temp-buffer
        (setq default-directory "/x/")
        (should-error (emeld-compare-marked-dirs) :type 'user-error))))
  (let ((emeld-dir-a "/gone"))
    (cl-letf (((symbol-function 'file-directory-p)
               (lambda (d) (equal d "/b"))))
      (with-temp-buffer
        (setq default-directory "/b/")
        (should-error (emeld-compare-marked-dirs) :type 'user-error)))))

(ert-deftest emeld-list-operations-shows-log ()
  "`emeld-list-operations' renders one row per logged entry."
  (let ((src (generate-new-buffer " *emeld-ops-src*")))
    (unwind-protect
        (progn
          (with-current-buffer src
            (setq-local emeld--op-log
                        (list (list :type 'delete :path "/l/gone.txt"
                                    :trash "/trash/gone.txt"
                                    :time (current-time) :is-dir nil)
                              (list :type 'copy :src "/l/a.txt" :dest "/r/a.txt"
                                    :time (current-time) :is-dir nil
                                    :mirror nil)))
            (emeld-list-operations))
          (with-current-buffer "*emeld-operations*"
            (should (eq major-mode 'emeld-operations-mode))
            (goto-char (point-min))
            (search-forward "gone.txt")
            (goto-char (point-min))
            (search-forward "a.txt"))
          (kill-buffer "*emeld-operations*"))
      (when (buffer-live-p src) (kill-buffer src)))))

(ert-deftest emeld-operations-undo-from-point ()
  "Undoing a viewer row reverses that entry and drains it from the log."
  (let* ((tmp (make-temp-file "emeld-ops" t))
         (trash-directory (expand-file-name "TRASH" tmp))
         (dest (expand-file-name "copied.txt" tmp))
         (src (generate-new-buffer " *emeld-ops-src*")))
    (unwind-protect
        (progn
          (with-temp-file dest (insert "copied"))
          (with-current-buffer src
            (setq-local emeld--left-root tmp
                        emeld--right-root tmp
                        emeld--op-log (list (list :type 'copy :src "/elsewhere/a.txt"
                                                 :dest dest :time (current-time)
                                                 :is-dir nil :mirror nil)))
            (emeld-list-operations))
          (with-current-buffer "*emeld-operations*"
            (goto-char (point-min))
            (cl-letf (((symbol-function 'emeld-refresh) (lambda () nil)))
              (emeld-operations-undo)))
          (should-not (file-exists-p dest))
          (should (null (buffer-local-value 'emeld--op-log src)))
          (kill-buffer "*emeld-operations*"))
      (when (buffer-live-p src) (kill-buffer src))
      (delete-directory tmp t))))

(ert-deftest emeld-copy-builtin-async-logs ()
  "Built-in copies run step-at-a-time and push undoable log entries."
  (let* ((left (make-temp-file "emeldL" t))
         (right (make-temp-file "emeldR" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.txt" left) (insert "x"))
          (with-temp-file (expand-file-name "b.txt" left) (insert "y"))
          (make-directory (expand-file-name "sub" left))
          (with-temp-file (expand-file-name "sub/inner.txt" left) (insert "z"))
          (with-temp-buffer
            (setq-local emeld--left-root left
                        emeld--right-root right
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--op-log nil)
            (cl-letf (((symbol-function 'emeld-refresh) (lambda () nil)))
              (emeld--copy-builtin-async
               (list (cons (expand-file-name "a.txt" left) right)
                     (cons (expand-file-name "sub" left) right)
                     (cons (expand-file-name "b.txt" left) right))
               '("a.txt" "sub" "b.txt"))
              ;; The chain yields between steps: it stays busy until the
              ;; pending timers have all been run.
              (should (emeld--copy-busy-p))
              (while (timerp emeld--copy-timer)
                (timer-event-handler emeld--copy-timer))
              (should-not (emeld--copy-busy-p))
              (should (file-exists-p (expand-file-name "a.txt" right)))
              (should (file-exists-p (expand-file-name "b.txt" right)))
              ;; The directory node was walked entry by entry.
              (should (file-exists-p (expand-file-name "sub/inner.txt" right)))
              (should (= 3 (length emeld--op-log)))
              (should (eq 'copy (plist-get (car emeld--op-log) :type)))
              (should (eq t (plist-get (nth 1 emeld--op-log) :is-dir)))
              ;; Newest entry first: b.txt was copied last.
              (should (equal (expand-file-name "b.txt" right)
                             (plist-get (car emeld--op-log) :dest))))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-copy-file-directional ()
  "`a' copies left→right and `b' right→left, leaving marks untouched."
  (should (eq (lookup-key emeld-mode-map (kbd "a")) #'emeld-copy-left-to-right))
  (should (eq (lookup-key emeld-mode-map (kbd "b")) #'emeld-copy-right-to-left))
  (let* ((left (make-temp-file "emeld-aL" t))
         (right (make-temp-file "emeld-aR" t))
         (lf (expand-file-name "f.txt" left))
         (rf (expand-file-name "f.txt" right))
         (nf (expand-file-name "new.txt" left)))
    (unwind-protect
        (progn
          (with-temp-file lf (insert "left\n"))
          (with-temp-file rf (insert "right\n"))
          (with-temp-file nf (insert "created\n"))
          (with-temp-buffer
            (setq-local emeld--git-mode nil
                        emeld-copy-method 'builtin
                        emeld--status-phase 'done
                        emeld--left-root (file-name-as-directory left)
                        emeld--right-root (file-name-as-directory right)
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--op-log nil
                        emeld--hidden-paths nil
                        emeld-show-file-meta nil
                        emeld-show-same t
                        emeld-show-files t
                        emeld-show-added t
                        emeld-show-different t)
            (let* ((root (emeld-node-create :name "" :is-dir t :expanded t))
                   (node (emeld-node-create :name "f.txt" :parent root
                                            :left-path lf :right-path rf
                                            :diff-status 'different))
                   (new (emeld-node-create :name "new.txt" :parent root
                                           :left-path nf
                                           :diff-status 'left-only)))
              (setf (emeld-node-children root) (list node new)
                    (emeld-node-inline-diff new)
                    (list "--- a/new.txt" "+++ b/new.txt"
                          "@@ -0,0 +1 @@" "+created")
                    emeld--root-node root)
              (emeld--render)
              ;; A one-sided file's peek has no hunk: a copies it whole.
              (goto-char (emeld--inline-diff-line-pos new 3))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (emeld-copy-left-to-right))
              (while (timerp emeld--copy-timer)
                (timer-event-handler emeld--copy-timer))
              (should (equal "created\n"
                             (with-temp-buffer
                               (insert-file-contents (expand-file-name "new.txt" right))
                               (buffer-string))))
              (should-not (emeld-node-inline-diff new))
              (emeld--set-mark "f.txt" 'left t)
              ;; a: left → right, overwriting the right file.
              (goto-char (emeld--jump-row node))
              (emeld--move-to-node-name nil)
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (emeld-copy-left-to-right))
              (while (timerp emeld--copy-timer)
                (timer-event-handler emeld--copy-timer))
              (should (equal "left\n"
                             (with-temp-buffer
                               (insert-file-contents rf)
                               (buffer-string))))
              (should (emeld--marked-side-p "f.txt" 'left))
              (should (eq 'copy (plist-get (car emeld--op-log) :type)))
              ;; b: right → left.
              (with-temp-file rf (insert "new right\n"))
              (setf (emeld-node-diff-status node) 'different)
              (emeld--render)
              (goto-char (emeld--jump-row node))
              (emeld--move-to-node-name nil)
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (emeld-copy-right-to-left))
              (while (timerp emeld--copy-timer)
                (timer-event-handler emeld--copy-timer))
              (should (equal "new right\n"
                             (with-temp-buffer
                               (insert-file-contents lf)
                               (buffer-string))))
              (should (emeld--marked-side-p "f.txt" 'left)))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-copy-tree-step-matches-copy-directory ()
  "The chunked walker reproduces `copy-directory' content, modes and links."
  (let* ((root (make-temp-file "emeld-ct" t))
         (src (expand-file-name "src" root))
         (a (expand-file-name "a" src))
         (b (expand-file-name "b" a))
         (ref (expand-file-name "ref" root))
         (got (expand-file-name "got" root)))
    (unwind-protect
        (progn
          (make-directory b t)
          (with-temp-file (expand-file-name "top.txt" src) (insert "top\n"))
          (with-temp-file (expand-file-name "x.txt" a) (insert "x\n"))
          (with-temp-file (expand-file-name "deep.txt" b) (insert "deep\n"))
          (make-symbolic-link "top.txt" (expand-file-name "link" src))
          (set-file-modes (expand-file-name "x.txt" a) #o640)
          (set-file-modes b #o700)
          ;; Reference: the primitive the walker replaces.
          (copy-directory src ref t t t)
          ;; The walker, driven step by step like the async chain does.
          (let ((stack (list (list :enter src got))))
            (while stack
              (setq stack (append (emeld--copy-tree-step (pop stack)) stack))))
          (dolist (rel '("top.txt" "a/x.txt" "a/b/deep.txt"))
            (let ((s (expand-file-name rel src))
                  (r (expand-file-name rel ref))
                  (g (expand-file-name rel got)))
              (should (file-regular-p g))
              (should (equal (with-temp-buffer (insert-file-contents s) (buffer-string))
                             (with-temp-buffer (insert-file-contents g) (buffer-string))))
              ;; Modes and mtimes are preserved, like `copy-directory'.
              (should (equal (file-modes s) (file-modes g)))
              (should (equal (file-modes r) (file-modes g)))
              (should (equal (file-attribute-modification-time (file-attributes s))
                             (file-attribute-modification-time (file-attributes g))))))
          ;; Symlinks are recreated as links with the same target.
          (should (equal "top.txt" (file-symlink-p (expand-file-name "link" got))))
          (should (equal "top.txt" (file-symlink-p (expand-file-name "link" ref))))
          ;; Directory modes are applied after the contents.
          (should (equal (file-modes b) (file-modes (expand-file-name "a/b" got))))
          (should (equal (file-modes b) (file-modes (expand-file-name "a/b" ref)))))
      (delete-directory root t))))

(ert-deftest emeld-copy-method-effective ()
  "The reported method follows `emeld-copy-method' and rsync availability."
  (let ((emeld-copy-method 'auto))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (&rest _) "/usr/bin/rsync")))
      (should (eq 'rsync (emeld--copy-method-effective))))
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
      (should (eq 'builtin (emeld--copy-method-effective)))))
  (let ((emeld-copy-method 'builtin))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (&rest _) "/usr/bin/rsync")))
      (should (eq 'builtin (emeld--copy-method-effective))))))

(ert-deftest emeld-stop-scan-cancels-copy-timer ()
  "A rescan or buffer kill aborts a pending built-in copy chain."
  (with-temp-buffer
    (setq emeld--copy-timer (run-with-timer 100 nil #'ignore))
    (emeld--stop-scan)
    (should-not emeld--copy-timer)))

(ert-deftest emeld-same-list-exclusions ()
  "The `list' same-merge keeps only genuinely-identical left files.
Existing file nodes and files under a left-only directory are excluded;
a new path that is neither is treated as identical."
  (let* ((root (emeld-node-create :name "root" :is-dir t))
         (src (emeld-node-create :name "src" :is-dir t :parent root
                                 :diff-status 'different))
         (d1 (emeld-node-create :name "d1.c" :parent src :diff-status 'different))
         (lo1 (emeld-node-create :name "new.c" :parent src :diff-status 'left-only))
         (lodir (emeld-node-create :name "newdir" :is-dir t :parent root
                                   :diff-status 'left-only))
         (skip (make-hash-table :test #'equal))
         (lod (make-hash-table :test #'equal)))
    (setf (emeld-node-children src) (list d1 lo1))
    (setf (emeld-node-children root) (list src lodir))
    (emeld--collect-same-exclusions root "" skip lod)
    (should (gethash "src/d1.c" skip))
    (should (gethash "src/new.c" skip))
    (should (gethash "newdir" lod))
    (should-not (gethash "src" skip))      ; non-left-only dir, recursed not skipped
    ;; a file under the left-only dir is excluded via ancestor walk
    (should (emeld--ancestor-in-set-p "newdir/deep/x.c" lod))
    (should-not (emeld--ancestor-in-set-p "src/fresh.c" lod))
    ;; the identical candidate is the one neither skipped nor under a left-only dir
    (should-not (gethash "src/fresh.c" skip))))

(ert-deftest emeld-ancestor-in-set-terminates ()
  "`emeld--ancestor-in-set-p' terminates on absolute / root paths."
  (let ((set (make-hash-table :test #'equal)))
    (puthash "a/b" t set)
    (with-timeout (5 (ert-fail "ancestor walk did not terminate"))
      (should (emeld--ancestor-in-set-p "a/b/c/d" set))
      (should-not (emeld--ancestor-in-set-p "/abs/x" set))
      (should-not (emeld--ancestor-in-set-p "/" set)))))

(ert-deftest emeld-diff-subdir-entries ()
  "`emeld--diff-subdir-entries' returns subdir-relative diff entries."
  (let* ((left (make-temp-file "emeld-l" t))
         (right (make-temp-file "emeld-r" t)))
    (unwind-protect
        (progn
          (dolist (pair '(("same.txt" "x" "x") ("diff.txt" "a" "b")))
            (with-temp-file (expand-file-name (nth 0 pair) left) (insert (nth 1 pair)))
            (with-temp-file (expand-file-name (nth 0 pair) right) (insert (nth 2 pair))))
          (with-temp-file (expand-file-name "onlyleft.txt" left) (insert "l"))
          (with-temp-file (expand-file-name "onlyright.txt" right) (insert "r"))
          (make-directory (expand-file-name "sub" left))
          (make-directory (expand-file-name "sub" right))
          (with-temp-file (expand-file-name "sub/deep.txt" left) (insert "1"))
          (with-temp-file (expand-file-name "sub/deep.txt" right) (insert "2"))
          (with-temp-buffer
            (setq-local emeld--left-root (file-name-as-directory left)
                        emeld--right-root (file-name-as-directory right)
                        emeld-respect-gitignore nil
                        emeld--active-filter-groups nil
                        emeld-show-same nil)
            (let ((entries (emeld--diff-subdir-entries left right)))
              (should (eq 'different (cdr (assoc "diff.txt" entries))))
              (should (eq 'different (cdr (assoc "sub/deep.txt" entries))))
              (should (eq 'left-only (cdr (assoc "onlyleft.txt" entries))))
              (should (eq 'right-only (cdr (assoc "onlyright.txt" entries))))
              (should-not (assoc "same.txt" entries)))
            ;; With show-same on, identical files are included.
            (setq-local emeld-show-same t)
            (let ((entries (emeld--diff-subdir-entries left right)))
              (should (eq 'same (cdr (assoc "same.txt" entries)))))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-expanding-unscanned-dir-populates-subtree ()
  "Expanding a dir left unscanned by a depth-limited scan enumerates it.
The subtree is diffed in place, and ancestors stop being flagged for
drilling once nothing below them remains unscanned."
  (let* ((left (make-temp-file "emeld-l" t))
         (right (make-temp-file "emeld-r" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "sub/d" left) t)
          (make-directory (expand-file-name "sub/d" right) t)
          ;; d/ holds one differing and one identical file.
          (with-temp-file (expand-file-name "sub/d/a.txt" left) (insert "a"))
          (with-temp-file (expand-file-name "sub/d/a.txt" right) (insert "b"))
          (with-temp-file (expand-file-name "sub/d/same.txt" left) (insert "x"))
          (with-temp-file (expand-file-name "sub/d/same.txt" right) (insert "x"))
          (with-temp-buffer
            (setq-local emeld--left-root (file-name-as-directory left)
                        emeld--right-root (file-name-as-directory right)
                        emeld-respect-gitignore nil
                        emeld--active-filter-groups nil
                        emeld-show-same nil)
            ;; Mimic a depth-limited scan: sub is marked `unscanned', d below
            ;; it was never enumerated (no children, dim marker).
            (let* ((root (emeld-node-create :name "root" :is-dir t))
                   (sub (emeld-node-create
                         :name "sub" :is-dir t :parent root :expanded t
                         :diff-status 'unscanned :scanned nil
                         :left-path (expand-file-name "sub" left)
                         :right-path (expand-file-name "sub" right)))
                   (d (emeld-node-create
                       :name "d" :is-dir t :parent sub :expanded nil
                       :diff-status 'unscanned :scanned nil
                       :left-path (expand-file-name "sub/d" left)
                       :right-path (expand-file-name "sub/d" right))))
              (setf (emeld-node-children sub) (list d)
                    (emeld-node-children root) (list sub)
                    emeld--root-node root)
              ;; Put point on a line tagged with the d node, and no-op the render.
              (insert (propertize "d" 'emeld-node d))
              (goto-char (point-min))
              (cl-letf (((symbol-function 'emeld--render) (lambda () nil)))
                (emeld-cycle-subtree))
              ;; The subtree is enumerated: the differing file is a child,
              ;; the identical one is not (show-same off), and both d and the
              ;; ancestor sub are scanned again.
              (let ((names (mapcar #'emeld-node-name (emeld-node-children d))))
                (should (member "a.txt" names))
                (should-not (member "same.txt" names))
                (should (eq 'different (emeld-node-diff-status d)))
                (should (emeld-node-scanned d))
                (should (emeld-node-expanded d))
                (should (emeld-node-scanned sub))
                (should (eq 'different (emeld-node-diff-status sub)))))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-same-dir-hidden-when-same-off ()
  "Top-level `same'-only dirs hide when Same is off; changed dirs stay visible."
  (let* ((root (emeld-node-create :name "root" :is-dir t))
         (same-dir (emeld-node-create :name "samedir" :is-dir t :parent root
                                      :diff-status 'same))
         (diff-dir (emeld-node-create :name "diffdir" :is-dir t :parent root
                                      :diff-status 'different))
         (emeld--root-node root))
    (setf (emeld-node-children root) (list same-dir diff-dir))
    ;; Same on: structural context exposes the all-identical dir too.
    (let ((emeld-show-same t) (emeld-show-files t) (emeld-show-different t))
      (should (emeld--node-visible-p same-dir))
      (should (emeld--node-visible-p diff-dir)))
    ;; Same off: the all-identical dir disappears; the changed dir remains.
    (let ((emeld-show-same nil) (emeld-show-files t) (emeld-show-different t))
      (should-not (emeld--node-visible-p same-dir))
      (should (emeld--node-visible-p diff-dir)))))

(ert-deftest emeld-delete-ignores-marks ()
  "`emeld-delete' ignores marks; with no flags it deletes the node at point."
  (let* ((left (make-temp-file "emeld-left" t))
         (right (make-temp-file "emeld-right" t))
         (tmp (make-temp-file "emeld-trash" t))
         (trash-directory (expand-file-name "TRASH" tmp)))
    (unwind-protect
        (progn
          (dolist (f '("a.txt" "b.txt" "c.txt"))
            (with-temp-file (expand-file-name f left) (insert "left")))
          (dolist (f '("a.txt" "c.txt"))
            (with-temp-file (expand-file-name f right) (insert "right")))
          (with-temp-buffer
            (setq-local emeld--status-phase 'done
                        emeld--left-root (file-name-as-directory left)
                        emeld--right-root (file-name-as-directory right)
                        emeld--column-width 40
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--flagged-paths (make-hash-table :test #'equal)
                        emeld--hidden-paths nil
                        emeld-show-file-meta nil
                        emeld-show-same nil
                        emeld-show-files t
                        emeld-show-added t
                        emeld-show-different t
                        emeld--git-mode nil)
            (let* ((root (emeld-node-create :name "root" :is-dir t
                                            :expanded t
                                            :left-path emeld--left-root
                                            :right-path emeld--right-root))
                   (a (emeld-node-create
                       :name "a.txt" :parent root :diff-status 'different
                       :left-path (expand-file-name "a.txt" left)
                       :right-path (expand-file-name "a.txt" right)))
                   (b (emeld-node-create
                       :name "b.txt" :parent root :diff-status 'left-only
                       :left-path (expand-file-name "b.txt" left)))
                   (c (emeld-node-create
                       :name "c.txt" :parent root :diff-status 'different
                       :left-path (expand-file-name "c.txt" left)
                       :right-path (expand-file-name "c.txt" right))))
              (setf (emeld-node-children root) (list a b c)
                    emeld--root-node root)
              ;; Marks on both sides are ignored and survive the delete.
              (emeld--set-mark "a.txt" 'left t)
              (emeld--set-mark "a.txt" 'right t)
              (emeld--set-mark "c.txt" 'left t)
              (emeld--render)
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                ;; Point on b.txt's left side: deletes b.txt from the left.
                (goto-char (emeld--jump-row b))
                (emeld-delete)
                (should-not (file-exists-p (expand-file-name "b.txt" left)))
                ;; Every marked file is untouched; marks remain.
                (should (file-exists-p (expand-file-name "a.txt" left)))
                (should (file-exists-p (expand-file-name "a.txt" right)))
                (should (file-exists-p (expand-file-name "c.txt" left)))
                (should (file-exists-p (expand-file-name "c.txt" right)))
                (should (emeld--marked-side-p "a.txt" 'left))
                (should (emeld--marked-side-p "a.txt" 'right))
                (should (emeld--marked-side-p "c.txt" 'left))
                ;; Point on c.txt's right side: deletes only that side.
                (goto-char (emeld--jump-row c))
                (move-to-column emeld--column-width)
                (emeld-delete)
                (should (file-exists-p (expand-file-name "c.txt" left)))
                (should-not (file-exists-p (expand-file-name "c.txt" right)))
                (should (emeld--marked-side-p "c.txt" 'left))
                (should-not (emeld--marked-side-p "c.txt" 'right))))))
      (delete-directory left t)
      (delete-directory right t)
      (delete-directory tmp t))))

;;;; ─── Deletion flags (Dired parity) ──────────────────────────────

(ert-deftest emeld-flag-render-glyph-and-face ()
  "Flagged nodes render D with `emeld-flag-face' on each flagged side."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (left-only (emeld-node-create :name "left.txt" :parent root
                                         :left-path "/x/left.txt"
                                         :diff-status 'left-only))
           (both (emeld-node-create :name "both.txt" :parent root
                                    :left-path "/x/both.txt"
                                    :right-path "/y/both.txt"
                                    :diff-status 'different)))
      (setf (emeld-node-children root) (list left-only both)
            emeld--root-node root)
      (emeld--set-flag "left.txt" 'left t)
      (emeld--set-flag "both.txt" 'left t)
      (emeld--set-flag "both.txt" 'right t)
      (emeld--render)
      (let ((lp (emeld-test--mark-cell left-only 'left))
            (rp (emeld-test--mark-cell left-only 'right))
            (bl (emeld-test--mark-cell both 'left))
            (br (emeld-test--mark-cell both 'right)))
        (should (eq ?D (char-after lp)))
        (should (eq 'emeld-flag-face (get-text-property lp 'face)))
        (should (eq ?\s (char-after rp)))
        (should-not (get-text-property rp 'face))
        (should (eq ?D (char-after bl)))
        (should (eq 'emeld-flag-face (get-text-property bl 'face)))
        (should (eq ?D (char-after br)))
        (should (eq 'emeld-flag-face (get-text-property br 'face))))
      ;; Clearing the flag restores the blank cell.
      (emeld--set-flag "left.txt" 'left nil)
      (emeld--render)
      (let ((lp (emeld-test--mark-cell left-only 'left)))
        (should (eq ?\s (char-after lp)))
        (should-not (get-text-property lp 'face))))))

(ert-deftest emeld-flag-render-priority-over-mark ()
  "A deletion flag takes priority over a mark; clearing it reveals the mark."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (node (emeld-node-create :name "f.txt" :parent root
                                    :left-path "/x/f.txt"
                                    :right-path "/y/f.txt"
                                    :diff-status 'different)))
      (setf (emeld-node-children root) (list node)
            emeld--root-node root)
      (emeld--set-mark "f.txt" 'left t)
      (emeld--set-flag "f.txt" 'left t)
      (emeld--render)
      (let ((cell (emeld-test--mark-cell node 'left)))
        (should (eq ?D (char-after cell)))
        (should (eq 'emeld-flag-face (get-text-property cell 'face))))
      ;; The mark is still there underneath the flag.
      (emeld--set-flag "f.txt" 'left nil)
      (emeld--render)
      (let ((cell (emeld-test--mark-cell node 'left)))
        (should (eq ?* (char-after cell)))
        (should (eq 'font-lock-keyword-face (get-text-property cell 'face))))
      (emeld--set-mark "f.txt" 'left nil)
      (emeld--render)
      (should (eq ?\s (char-after (emeld-test--mark-cell node 'left)))))))

(ert-deftest emeld-flag-state-set-and-lazy-table ()
  "`emeld--set-flag' tracks sides, removes empty keys and lazily creates the table."
  (let ((emeld--flagged-paths nil))
    (should-not (emeld--flagged-sides "x"))
    (should-not (emeld--flagged-side-p "x" 'left))
    (emeld--set-flag "x" 'left t)
    (should (hash-table-p emeld--flagged-paths))
    (should (emeld--flagged-side-p "x" 'left))
    (should-not (emeld--flagged-side-p "x" 'right))
    (emeld--set-flag "x" 'right t)
    (should (= 2 (length (emeld--flagged-sides "x"))))
    (should (emeld--flagged-side-p "x" 'left))
    (should (emeld--flagged-side-p "x" 'right))
    (emeld--set-flag "x" 'left nil)
    (should-not (emeld--flagged-side-p "x" 'left))
    (should (emeld--flagged-side-p "x" 'right))
    (should (gethash "x" emeld--flagged-paths))
    (emeld--set-flag "x" 'right nil)
    (should-not (gethash "x" emeld--flagged-paths))
    (should (hash-table-p emeld--flagged-paths))))

(ert-deftest emeld-set-mark-lazy-init ()
  "`emeld--set-mark' lazily creates `emeld--marked-paths' and drops empty keys."
  (let ((emeld--marked-paths nil))
    (emeld--set-mark "x" 'left t)
    (should (hash-table-p emeld--marked-paths))
    (should (emeld--marked-side-p "x" 'left))
    (emeld--set-mark "x" 'left nil)
    (should-not (gethash "x" emeld--marked-paths))
    (let ((emeld--marked-paths nil))
      (emeld--set-mark "y" 'left nil)
      (should-not emeld--marked-paths))))

(ert-deftest emeld-flag-alignment-filename-initial-glyphs ()
  "Filenames starting with D or * align onto their first character."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (dnode (emeld-node-create :name "Dfile.txt" :parent root
                                     :left-path "/x/Dfile.txt"
                                     :right-path "/y/Dfile.txt"
                                     :diff-status 'different))
           (snode (emeld-node-create :name "*star.txt" :parent root
                                     :left-path "/x/*star.txt"
                                     :right-path "/y/*star.txt"
                                     :diff-status 'different))
           (nnode (emeld-node-create :name "normal.txt" :parent root
                                     :left-path "/x/normal.txt"
                                     :right-path "/y/normal.txt"
                                     :diff-status 'different)))
      (setf (emeld-node-children root) (list dnode snode nnode)
            emeld--root-node root)
      (emeld--render)
      (dolist (node (list dnode snode nnode))
        (let ((name (emeld-node-name node)))
          (goto-char (emeld--jump-row node))
          (emeld--move-to-node-name nil)
          (should (looking-at-p (regexp-quote name)))
          (should (eql (char-after) (string-to-char name)))
          (goto-char (emeld--jump-row node))
          (emeld--move-to-node-name t)
          (should (looking-at-p (regexp-quote name)))
          (should (eql (char-after) (string-to-char name))))))))

(ert-deftest emeld-flag-alignment-flagged-row ()
  "Alignment skips the D flag cell and lands on the name on both sides."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (node (emeld-node-create :name "flagged.txt" :parent root
                                    :left-path "/x/flagged.txt"
                                    :right-path "/y/flagged.txt"
                                    :diff-status 'different)))
      (setf (emeld-node-children root) (list node)
            emeld--root-node root)
      (emeld--set-flag "flagged.txt" 'left t)
      (emeld--set-flag "flagged.txt" 'right t)
      (emeld--render)
      (let ((row (emeld--jump-row node)))
        (goto-char row)
        (should (looking-at-p "D "))
        (goto-char row)
        (move-to-column emeld--column-width)
        (should (eq ?D (char-after))))
      (goto-char (emeld--jump-row node))
      (emeld--move-to-node-name nil)
      (should (looking-at-p "flagged\\.txt"))
      (goto-char (emeld--jump-row node))
      (emeld--move-to-node-name t)
      (should (looking-at-p "flagged\\.txt"))
      (should (>= (current-column) emeld--column-width)))))

(ert-deftest emeld-flag-delete-flags-side-and-advances ()
  "`d' flags the side at point and advances to the next line on that side."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (a (emeld-node-create :name "a.txt" :parent root
                                 :left-path "/x/a.txt" :right-path "/y/a.txt"
                                 :diff-status 'different))
           (b (emeld-node-create :name "b.txt" :parent root
                                 :left-path "/x/b.txt" :right-path "/y/b.txt"
                                 :diff-status 'different)))
      (setf (emeld-node-children root) (list a b)
            emeld--root-node root)
      (emeld--render)
      ;; Left column.
      (goto-char (emeld--jump-row a))
      (emeld-flag-delete)
      (should (emeld--flagged-side-p "a.txt" 'left))
      (should-not (emeld--flagged-side-p "a.txt" 'right))
      (should (eq ?D (char-after (emeld-test--mark-cell a 'left))))
      (should (eq b (emeld--current-node)))
      (should (looking-at-p "b\\.txt"))
      (should (< (current-column) emeld--column-width))
      ;; Right column.
      (goto-char (emeld--jump-row a))
      (move-to-column emeld--column-width)
      (emeld-flag-delete)
      (should (emeld--flagged-side-p "a.txt" 'right))
      (should (eq ?D (char-after (emeld-test--mark-cell a 'right))))
      (should (eq b (emeld--current-node)))
      (should (looking-at-p "b\\.txt"))
      (should (>= (current-column) emeld--column-width)))))

(ert-deftest emeld-flag-delete-snaps-from-empty-side ()
  "Flagging an empty side resolves to the side that has the file."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld-show-strikethrough t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (left-only (emeld-node-create :name "only-left.txt" :parent root
                                         :left-path "/x/only-left.txt"
                                         :diff-status 'left-only))
           (right-only (emeld-node-create :name "only-right.txt" :parent root
                                          :right-path "/y/only-right.txt"
                                          :diff-status 'right-only)))
      (setf (emeld-node-children root) (list left-only right-only)
            emeld--root-node root)
      (emeld--render)
      ;; Right column of a left-only file with strikethrough selected.
      (goto-char (emeld--jump-row left-only))
      (move-to-column emeld--column-width)
      (emeld-flag-delete)
      (should (emeld--flagged-side-p "only-left.txt" 'left))
      (should-not (emeld--flagged-side-p "only-left.txt" 'right))
      ;; Left column of a right-only file with strikethrough selected.
      (goto-char (emeld--jump-row right-only))
      (emeld-flag-delete)
      (should (emeld--flagged-side-p "only-right.txt" 'right))
      (should-not (emeld--flagged-side-p "only-right.txt" 'left)))))

(ert-deftest emeld-flag-delete-no-file-errors ()
  "Flagging a node with no file on either side signals an error."
  (with-temp-buffer
    (setq-local emeld--git-mode nil
                emeld--column-width 40
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal))
    (let ((node (emeld-node-create :name "empty.txt" :diff-status 'different)))
      (insert (propertize "empty.txt" 'emeld-node node))
      (goto-char (point-min))
      (should (equal "No file at point"
                     (condition-case err
                         (progn (emeld-flag-delete) nil)
                       (user-error (error-message-string err))))))))

(ert-deftest emeld-flag-delete-root-guard ()
  "The comparison root cannot be flagged for deletion."
  (with-temp-buffer
    (setq-local emeld--git-mode nil
                emeld--column-width 40
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal))
    (let ((root (emeld-node-create :name "root" :is-dir t
                                   :left-path "/x/" :right-path "/y/")))
      (setq-local emeld--root-node root)
      (insert (propertize "root" 'emeld-node root))
      (goto-char (point-min))
      (should (equal "Cannot flag the root node"
                     (condition-case err
                         (progn (emeld-flag-delete) nil)
                       (user-error (error-message-string err)))))
      (should (= 0 (hash-table-count emeld--flagged-paths))))))

(ert-deftest emeld-flag-delete-git-guard ()
  "Flagging for deletion is refused in git mode."
  (with-temp-buffer
    (setq-local emeld--git-mode t)
    (should (equal "Flagging for deletion is not available when comparing git revisions"
                   (condition-case err
                       (progn (emeld-flag-delete) nil)
                     (user-error (error-message-string err)))))))

(ert-deftest emeld-unmark-clears-flag-mark-and-advances ()
  "`u' clears a flag, still clears marks, and advances on the same side."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (a (emeld-node-create :name "a.txt" :parent root
                                 :left-path "/x/a.txt" :right-path "/y/a.txt"
                                 :diff-status 'different))
           (b (emeld-node-create :name "b.txt" :parent root
                                 :left-path "/x/b.txt" :right-path "/y/b.txt"
                                 :diff-status 'different)))
      (setf (emeld-node-children root) (list a b)
            emeld--root-node root)
      (emeld--set-mark "a.txt" 'left t)
      (emeld--set-flag "a.txt" 'left t)
      (emeld--set-mark "a.txt" 'right t)
      (emeld--set-flag "b.txt" 'left t)
      (emeld--render)
      (goto-char (emeld--jump-row a))
      (emeld-unmark)
      (should-not (emeld--flagged-side-p "a.txt" 'left))
      (should-not (emeld--marked-side-p "a.txt" 'left))
      (should (emeld--marked-side-p "a.txt" 'right))
      (should (emeld--flagged-side-p "b.txt" 'left))
      (should (eq b (emeld--current-node)))
      (should (looking-at-p "b\\.txt"))
      (should (< (current-column) emeld--column-width))
      ;; b.txt has only a flag; u clears it too.
      (goto-char (emeld--jump-row b))
      (emeld-unmark)
      (should-not (emeld--flagged-side-p "b.txt" 'left)))))

(ert-deftest emeld-unmark-backward-clears-and-moves-up ()
  "`DEL' clears mark/flag, moves up, and tolerates non-node lines."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (a (emeld-node-create :name "a.txt" :parent root
                                 :left-path "/x/a.txt" :right-path "/y/a.txt"
                                 :diff-status 'different))
           (b (emeld-node-create :name "b.txt" :parent root
                                 :left-path "/x/b.txt" :right-path "/y/b.txt"
                                 :diff-status 'different))
           (c (emeld-node-create :name "c.txt" :parent root
                                 :left-path "/x/c.txt" :right-path "/y/c.txt"
                                 :diff-status 'different)))
      (setf (emeld-node-children root) (list a b c)
            emeld--root-node root)
      (emeld--set-mark "b.txt" 'left t)
      (emeld--set-flag "b.txt" 'left t)
      (emeld--render)
      (goto-char (emeld--jump-row b))
      (emeld-unmark-backward)
      (should-not (emeld--marked-side-p "b.txt" 'left))
      (should-not (emeld--flagged-side-p "b.txt" 'left))
      (should (eq a (emeld--current-node)))
      ;; At the header (a non-node line) or beginning of buffer it just moves.
      (goto-char (point-min))
      (should-not (condition-case err
                      (progn (emeld-unmark-backward) nil)
                    (error err)))
      (should (= 1 (line-number-at-pos))))
    ;; A buffer with no nodes at all.
    (with-temp-buffer
      (setq-local emeld--column-width 40
                  emeld--marked-paths (make-hash-table :test #'equal)
                  emeld--flagged-paths (make-hash-table :test #'equal))
      (insert "plain line\nanother line\n")
      (goto-char (point-min))
      (forward-line 1)
      (emeld-unmark-backward)
      (should (= 1 (line-number-at-pos)))
      (goto-char (point-min))
      (emeld-unmark-backward)
      (should (= 1 (line-number-at-pos))))))

(ert-deftest emeld-unmark-all-clears-marks-and-flags ()
  "`U' clears both marks and deletion flags and reports the reset."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil
                emeld--root-node (emeld-node-create :name "root"
                                                    :is-dir t :expanded t))
    (emeld--set-mark "a.txt" 'left t)
    (emeld--set-mark "b.txt" 'right t)
    (emeld--set-flag "a.txt" 'left t)
    (emeld--set-flag "b.txt" 'right t)
    (let (msg)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq msg (apply #'format fmt args)))))
        (emeld-unmark-all))
      (should (= 0 (hash-table-count emeld--marked-paths)))
      (should (= 0 (hash-table-count emeld--flagged-paths)))
      (should (equal "Marks and flags cleared" msg)))))

(ert-deftest emeld-toggle-marks-by-side ()
  "`* t' toggles marks for files on the point's side and leaves flags alone."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (both (emeld-node-create :name "both.txt" :parent root
                                    :left-path "/x/both.txt"
                                    :right-path "/y/both.txt"
                                    :diff-status 'different))
           (left-only (emeld-node-create :name "left.txt" :parent root
                                         :left-path "/x/left.txt"
                                         :diff-status 'left-only))
           (right-only (emeld-node-create :name "right.txt" :parent root
                                          :right-path "/y/right.txt"
                                          :diff-status 'right-only))
           (dir (emeld-node-create :name "dir" :is-dir t :parent root
                                   :expanded t
                                   :left-path "/x/dir" :right-path "/y/dir"
                                   :diff-status 'different))
           (inner (emeld-node-create :name "inner.txt" :parent dir
                                     :left-path "/x/dir/inner.txt"
                                     :right-path "/y/dir/inner.txt"
                                     :diff-status 'different)))
      (setf (emeld-node-children dir) (list inner)
            (emeld-node-children root) (list both left-only right-only dir)
            emeld--root-node root)
      ;; Pre-existing right mark on `both' is untouched by a left toggle.
      (emeld--set-mark "both.txt" 'right t)
      (emeld--set-flag "both.txt" 'left t)
      (emeld--set-flag "both.txt" 'right t)
      (emeld--render)
      (goto-char (emeld--jump-row both))
      (emeld-toggle-marks)
      (should (emeld--marked-side-p "both.txt" 'left))
      (should (emeld--marked-side-p "left.txt" 'left))
      (should (emeld--marked-side-p "dir/inner.txt" 'left))
      (should-not (emeld--marked-side-p "right.txt" 'left))
      (should-not (gethash "dir" emeld--marked-paths))
      (should (emeld--marked-side-p "both.txt" 'right))
      (should (emeld--flagged-side-p "both.txt" 'left))
      (should (emeld--flagged-side-p "both.txt" 'right))
      ;; Right-side toggle inverts right marks and skips left-only files.
      (goto-char (emeld--jump-row both))
      (move-to-column emeld--column-width)
      (emeld-toggle-marks)
      (should-not (emeld--marked-side-p "both.txt" 'right))
      (should (emeld--marked-side-p "right.txt" 'right))
      (should (emeld--marked-side-p "dir/inner.txt" 'right))
      (should-not (emeld--marked-side-p "left.txt" 'right))
      (should (emeld--marked-side-p "both.txt" 'left))
      (should (emeld--marked-side-p "left.txt" 'left))
      (should (emeld--flagged-side-p "both.txt" 'left))
      (should (emeld--flagged-side-p "both.txt" 'right)))))

(ert-deftest emeld-mark-regexp-marks-side ()
  "`% m' regexp marks matching files on the point's side."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (a (emeld-node-create :name "a.el" :parent root
                                 :left-path "/x/a.el" :right-path "/y/a.el"
                                 :diff-status 'different))
           (b (emeld-node-create :name "b.el" :parent root
                                 :left-path "/x/b.el" :right-path "/y/b.el"
                                 :diff-status 'different))
           (c (emeld-node-create :name "c.el" :parent root
                                 :right-path "/y/c.el"
                                 :diff-status 'right-only))
           (note (emeld-node-create :name "note.txt" :parent root
                                    :left-path "/x/note.txt"
                                    :right-path "/y/note.txt"
                                    :diff-status 'different)))
      (setf (emeld-node-children root) (list a b c note)
            emeld--root-node root)
      (emeld--set-mark "a.el" 'right t)
      (emeld--render)
      (goto-char (emeld--jump-row a))
      (emeld-mark-regexp "\\.el$")
      (should (emeld--marked-side-p "a.el" 'left))
      (should (emeld--marked-side-p "a.el" 'right))
      (should (emeld--marked-side-p "b.el" 'left))
      (should-not (emeld--marked-side-p "b.el" 'right))
      (should-not (emeld--marked-side-p "c.el" 'left))
      (should-not (emeld--marked-side-p "note.txt" 'left))
      ;; Right column marks right-side matches, including right-only `c.el'.
      (clrhash emeld--marked-paths)
      (goto-char (emeld--jump-row note))
      (move-to-column emeld--column-width)
      (emeld-mark-regexp "\\.el$")
      (should (emeld--marked-side-p "a.el" 'right))
      (should (emeld--marked-side-p "b.el" 'right))
      (should (emeld--marked-side-p "c.el" 'right))
      (should-not (emeld--marked-side-p "note.txt" 'right))
      (should-not (emeld--marked-side-p "a.el" 'left)))))

(ert-deftest emeld-mark-regexp-glob-and-prefix ()
  "`% m' auto-detects globs and a prefix argument forces glob mode."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (a (emeld-node-create :name "a.txt" :parent root
                                 :left-path "/x/a.txt" :right-path "/y/a.txt"
                                 :diff-status 'different))
           (b (emeld-node-create :name "b.el" :parent root
                                 :left-path "/x/b.el" :right-path "/y/b.el"
                                 :diff-status 'different))
           (hidden-dot (emeld-node-create :name ".hidden.txt" :parent root
                                          :left-path "/x/.hidden.txt"
                                          :right-path "/y/.hidden.txt"
                                          :diff-status 'different)))
      (setf (emeld-node-children root) (list a b hidden-dot)
            emeld--root-node root)
      (emeld--render)
      (goto-char (emeld--jump-row a))
      (emeld-mark-regexp "*.txt")
      (should (emeld--marked-side-p "a.txt" 'left))
      (should (emeld--marked-side-p ".hidden.txt" 'left))
      (should-not (emeld--marked-side-p "b.el" 'left))
      (should-not (emeld--marked-side-p "a.txt" 'right))
      ;; `.*' looks like a regexp; a prefix argument forces glob semantics,
      ;; where it matches only the dotfile.
      (clrhash emeld--marked-paths)
      (goto-char (emeld--jump-row a))
      (let ((current-prefix-arg '(4)))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) ".*")))
          (call-interactively #'emeld-mark-regexp)))
      (should (emeld--marked-side-p ".hidden.txt" 'left))
      (should-not (emeld--marked-side-p "a.txt" 'left))
      (should-not (emeld--marked-side-p "b.el" 'left)))))

(ert-deftest emeld-flag-orphans-flags-one-sided-files ()
  "`* o' flags one-sided files (including under one-sided dirs), not dirs."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (both (emeld-node-create :name "both.txt" :parent root
                                    :left-path "/x/both.txt"
                                    :right-path "/y/both.txt"
                                    :diff-status 'different))
           (left (emeld-node-create :name "left.txt" :parent root
                                    :left-path "/x/left.txt"
                                    :diff-status 'left-only))
           (right (emeld-node-create :name "right.txt" :parent root
                                     :right-path "/y/right.txt"
                                     :diff-status 'right-only))
           (dir-l (emeld-node-create :name "dir-l" :is-dir t :parent root
                                     :expanded t :diff-status 'left-only
                                     :left-path "/x/dir-l"))
           (inside (emeld-node-create :name "inside.txt" :parent dir-l
                                      :left-path "/x/dir-l/inside.txt"
                                      :diff-status 'left-only))
           (dir-b (emeld-node-create :name "dir-b" :is-dir t :parent root
                                     :expanded t :diff-status 'different
                                     :left-path "/x/dir-b"
                                     :right-path "/y/dir-b")))
      (setf (emeld-node-children dir-l) (list inside)
            (emeld-node-children root) (list both left right dir-l dir-b)
            emeld--root-node root)
      (let (msg)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (setq msg (apply #'format fmt args)))))
          (emeld-flag-orphans))
        (should (emeld--flagged-side-p "left.txt" 'left))
        (should (emeld--flagged-side-p "right.txt" 'right))
        (should (emeld--flagged-side-p "dir-l/inside.txt" 'left))
        (should-not (emeld--flagged-side-p "both.txt" 'left))
        (should-not (emeld--flagged-side-p "both.txt" 'right))
        (should-not (emeld--flagged-side-p "dir-l" 'left))
        (should-not (emeld--flagged-side-p "dir-b" 'left))
        (should-not (emeld--flagged-side-p "dir-b" 'right))
        (should (= 3 (hash-table-count emeld--flagged-paths)))
        (should (equal "Flagged 3 one-sided files" msg))))))

(ert-deftest emeld-flag-orphans-no-one-sided ()
  "`* o' reports when there are no one-sided files."
  (with-temp-buffer
    (setq-local emeld--status-phase 'done
                emeld--marked-paths (make-hash-table :test #'equal)
                emeld--flagged-paths (make-hash-table :test #'equal)
                emeld--hidden-paths nil
                emeld--left-root "/x/"
                emeld--right-root "/y/"
                emeld--column-width 40
                emeld-show-file-meta nil
                emeld-show-same nil
                emeld-show-files t
                emeld-show-added t
                emeld-show-different t
                emeld--git-mode nil)
    (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
           (both (emeld-node-create :name "both.txt" :parent root
                                    :left-path "/x/both.txt"
                                    :right-path "/y/both.txt"
                                    :diff-status 'different)))
      (setf (emeld-node-children root) (list both)
            emeld--root-node root)
      (let (msg)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (setq msg (apply #'format fmt args)))))
          (emeld-flag-orphans))
        (should (= 0 (hash-table-count emeld--flagged-paths)))
        (should (equal "No one-sided files" msg))))))

(ert-deftest emeld-flag-orphans-git-guard ()
  "`* o' is refused in git mode."
  (with-temp-buffer
    (setq-local emeld--git-mode t)
    (should (equal "Flagging for deletion is not available when comparing git revisions"
                   (condition-case err
                       (progn (emeld-flag-orphans) nil)
                     (user-error (error-message-string err)))))))

(ert-deftest emeld-delete-flagged-batch-confirm ()
  "Confirming `x' deletes only flagged sides, clears flags and keeps marks."
  (let* ((base (make-temp-file "emeld-flagdel" t))
         (left (expand-file-name "left/" base))
         (right (expand-file-name "right/" base))
         (trash-directory (expand-file-name "TRASH" base)))
    (unwind-protect
        (progn
          (make-directory left t)
          (make-directory right t)
          (with-temp-file (expand-file-name "onlyleft.txt" left) (insert "L"))
          (with-temp-file (expand-file-name "both.txt" left) (insert "L"))
          (with-temp-file (expand-file-name "both.txt" right) (insert "R"))
          (with-temp-file (expand-file-name "keep.txt" left) (insert "KL"))
          (with-temp-file (expand-file-name "keep.txt" right) (insert "KR"))
          (with-temp-buffer
            (setq-local emeld--status-phase 'done
                        emeld--left-root left
                        emeld--right-root right
                        emeld--column-width 40
                        emeld--marked-paths (make-hash-table :test 'equal)
                        emeld--flagged-paths (make-hash-table :test 'equal)
                        emeld--hidden-paths nil
                        emeld-show-file-meta nil
                        emeld-show-same nil
                        emeld-show-files t
                        emeld-show-added t
                        emeld-show-different t
                        emeld--git-mode nil)
            (setq-local emeld--root-node (emeld-test--scan-tree left right))
            (emeld--render)
            (emeld--set-flag "onlyleft.txt" 'left t)
            (emeld--set-flag "both.txt" 'right t)
            (emeld--set-mark "keep.txt" 'left t)
            (emeld--set-mark "both.txt" 'left t)
            (let ((prompt nil))
              (cl-letf (((symbol-function 'yes-or-no-p)
                         (lambda (p) (setq prompt p) t)))
                (emeld-delete))
              (should (string-match-p
                       (regexp-quote "Delete 2 flagged file(s)") prompt))
              (should-not (file-exists-p (expand-file-name "onlyleft.txt" left)))
              (should (file-exists-p (expand-file-name "both.txt" left)))
              (should-not (file-exists-p (expand-file-name "both.txt" right)))
              (should (file-exists-p (expand-file-name "keep.txt" left)))
              (should (file-exists-p (expand-file-name "keep.txt" right)))
              (should (= 0 (hash-table-count emeld--flagged-paths)))
              (should (emeld--marked-side-p "keep.txt" 'left))
              (should (emeld--marked-side-p "both.txt" 'left))
              (should (null (emeld--find-node "onlyleft.txt")))
              (should (eq 'left-only
                          (emeld-node-diff-status
                           (emeld--find-node "both.txt"))))
              ;; Both deleted sides were logged with a real trash location.
              (should (= 2 (length emeld--op-log)))
              (dolist (op emeld--op-log)
                (should (eq 'delete (plist-get op :type)))
                (should (stringp (plist-get op :trash)))
                (should (file-exists-p (plist-get op :trash)))
                (should (plist-get op :time))
                (should (eq nil (plist-get op :is-dir)))))))
      (delete-directory base t))))

(ert-deftest emeld-delete-flagged-decline ()
  "Declining the `x' prompt deletes nothing and keeps flags."
  (let* ((left (make-temp-file "emeld-fd-left" t))
         (right (make-temp-file "emeld-fd-right" t))
         (file (expand-file-name "f.txt" left)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "data"))
          (with-temp-buffer
            (setq-local emeld--git-mode nil
                        emeld--left-root (file-name-as-directory left)
                        emeld--right-root (file-name-as-directory right)
                        emeld--column-width 40
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--flagged-paths (make-hash-table :test #'equal)
                        emeld--op-log nil)
            (emeld--set-flag "f.txt" 'left t)
            (let ((prompt nil))
              (cl-letf (((symbol-function 'yes-or-no-p)
                         (lambda (p) (setq prompt p) nil))
                        ((symbol-function 'emeld--delete-one)
                         (lambda (&rest _) (error "must not delete"))))
                (emeld-delete))
              (should (string-match-p "Delete 1 flagged file" prompt))
              (should (file-exists-p file))
              (should (emeld--flagged-side-p "f.txt" 'left))
              (should (null emeld--op-log)))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-delete-flagged-surgical-update ()
  "Deleting flagged files updates only affected nodes without a full rescan."
  (let* ((base (make-temp-file "emeld-flag-surg" t))
         (left (expand-file-name "left/" base))
         (right (expand-file-name "right/" base))
         (trash-directory (expand-file-name "TRASH" base)))
    (unwind-protect
        (progn
          (make-directory left t)
          (make-directory right t)
          (with-temp-file (expand-file-name "gone.txt" left) (insert "gone"))
          (with-temp-file (expand-file-name "flip.txt" left) (insert "L"))
          (with-temp-file (expand-file-name "flip.txt" right) (insert "R"))
          (with-temp-file (expand-file-name "stay.txt" left) (insert "SL"))
          (with-temp-file (expand-file-name "stay.txt" right) (insert "SR"))
          (with-temp-buffer
            (setq-local emeld--status-phase 'done
                        emeld--left-root left
                        emeld--right-root right
                        emeld--column-width 40
                        emeld--marked-paths (make-hash-table :test 'equal)
                        emeld--flagged-paths (make-hash-table :test 'equal)
                        emeld--hidden-paths nil
                        emeld-show-file-meta nil
                        emeld-show-same nil
                        emeld-show-files t
                        emeld-show-added t
                        emeld-show-different t
                        emeld--git-mode nil)
            (setq-local emeld--root-node (emeld-test--scan-tree left right))
            (emeld--render)
            (should (= 3 emeld--change-count))
            (emeld--set-flag "gone.txt" 'left t)
            (emeld--set-flag "flip.txt" 'left t)
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                      ((symbol-function 'emeld-refresh)
                       (lambda (&rest _) (error "unexpected full rescan"))))
              (emeld-delete))
            (should (null (emeld--find-node "gone.txt")))
            (let ((flip (emeld--find-node "flip.txt")))
              (should flip)
              (should (eq 'right-only (emeld-node-diff-status flip)))
              (should (null (emeld-node-left-path flip)))
              (should (emeld-node-right-path flip)))
            (should (eq 'different
                        (emeld-node-diff-status (emeld--find-node "stay.txt"))))
            (should (= 2 emeld--change-count))
            (let ((rows (emeld-test--rendered-relpaths)))
              (should-not (member "gone.txt" rows))
              (should (member "flip.txt" rows))
              (should (member "stay.txt" rows)))
            (should-not (file-exists-p (expand-file-name "gone.txt" left)))
            (should-not (file-exists-p (expand-file-name "flip.txt" left)))
            (should (file-exists-p (expand-file-name "flip.txt" right)))))
      (delete-directory base t))))

(ert-deftest emeld-delete-flagged-directory-rescan ()
  "Deleting a flagged directory one side relists its remaining children."
  (let* ((base (make-temp-file "emeld-flag-dir" t))
         (left (expand-file-name "left/" base))
         (right (expand-file-name "right/" base))
         (trash-directory (expand-file-name "TRASH" base)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "sub" left) t)
          (make-directory (expand-file-name "sub" right) t)
          (with-temp-file (expand-file-name "sub/leftonly.txt" left)
            (insert "L"))
          (with-temp-file (expand-file-name "sub/rightonly.txt" right)
            (insert "R"))
          (with-temp-buffer
            (setq-local emeld--status-phase 'done
                        emeld--left-root left
                        emeld--right-root right
                        emeld--column-width 40
                        emeld--marked-paths (make-hash-table :test 'equal)
                        emeld--flagged-paths (make-hash-table :test 'equal)
                        emeld--hidden-paths nil
                        emeld-show-file-meta nil
                        emeld-show-same nil
                        emeld-show-files t
                        emeld-show-added t
                        emeld-show-different t
                        emeld--git-mode nil)
            (setq-local emeld--root-node (emeld-test--scan-tree left right))
            (emeld--render)
            (let ((sub (emeld--find-node "sub")))
              (should sub)
              (should (emeld-node-is-dir sub))
              (emeld--set-flag "sub" 'left t)
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (emeld-delete))
              (should-not (file-exists-p (expand-file-name "sub" left)))
              (should (file-exists-p (expand-file-name "sub" right)))
              (should (null (emeld-node-left-path sub)))
              (should (emeld-node-right-path sub))
              (should (eq 'right-only (emeld-node-diff-status sub)))
              (should (emeld--find-node "sub/rightonly.txt"))
              (should-not (emeld--find-node "sub/leftonly.txt"))
              (let ((rows (emeld-test--rendered-relpaths)))
                (should (member "sub" rows))
                (should (member "sub/rightonly.txt" rows))
                (should-not (member "sub/leftonly.txt" rows)))
              (should (= 1 (length emeld--op-log)))
              (should (eq t (plist-get (car emeld--op-log) :is-dir))))))
      (delete-directory base t))))

(ert-deftest emeld-delete-flagged-missing-path ()
  "A flagged path already gone from disk is dropped from the tree by `x'."
  (let* ((left (make-temp-file "emeld-flag-miss-l" t))
         (right (make-temp-file "emeld-flag-miss-r" t)))
    (unwind-protect
        (with-temp-buffer
          (setq-local emeld--status-phase 'done
                      emeld--left-root (file-name-as-directory left)
                      emeld--right-root (file-name-as-directory right)
                      emeld--column-width 40
                      emeld--marked-paths (make-hash-table :test #'equal)
                      emeld--flagged-paths (make-hash-table :test #'equal)
                      emeld--hidden-paths nil
                      emeld-show-file-meta nil
                      emeld-show-same nil
                      emeld-show-files t
                      emeld-show-added t
                      emeld-show-different t
                      emeld--git-mode nil)
          (let* ((root (emeld-node-create :name "root" :is-dir t :expanded t))
                 (ghost (emeld-node-create
                         :name "ghost.txt" :parent root
                         :left-path (expand-file-name "ghost.txt" left)
                         :diff-status 'left-only)))
            (setf (emeld-node-children root) (list ghost)
                  emeld--root-node root)
            (emeld--render)
            (should (member "ghost.txt" (emeld-test--rendered-relpaths)))
            (emeld--set-flag "ghost.txt" 'left t)
            (let (msg)
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                        ((symbol-function 'emeld--delete-one)
                         (lambda (&rest _) (error "must not delete")))
                        ((symbol-function 'message)
                         (lambda (fmt &rest args)
                           (setq msg (apply #'format fmt args)))))
                (emeld-delete))
              (should (string-match-p "already gone" msg)))
            (should (null (emeld--find-node "ghost.txt")))
            (should-not (member "ghost.txt"
                                (emeld-test--rendered-relpaths)))
            (should (= 0 emeld--change-count))
            (should (= 0 (hash-table-count emeld--flagged-paths)))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-delete-flagged-preserves-one-sided-ancestor ()
  "Deleting the only file in a left-only dir keeps the dir left-only."
  (let* ((base (make-temp-file "emeld-flag-anc" t))
         (left (expand-file-name "left/" base))
         (right (expand-file-name "right/" base))
         (trash-directory (expand-file-name "TRASH" base)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "sub" left) t)
          (make-directory right t)
          (with-temp-file (expand-file-name "sub/a.txt" left) (insert "a"))
          (with-temp-buffer
            (setq-local emeld--status-phase 'done
                        emeld--left-root left
                        emeld--right-root right
                        emeld--column-width 40
                        emeld--marked-paths (make-hash-table :test 'equal)
                        emeld--flagged-paths (make-hash-table :test 'equal)
                        emeld--hidden-paths nil
                        emeld-show-file-meta nil
                        emeld-show-same nil
                        emeld-show-files t
                        emeld-show-added t
                        emeld-show-different t
                        emeld--git-mode nil)
            (let* ((root (emeld-node-create
                          :name "root" :is-dir t :expanded t
                          :left-path left :right-path right
                          :diff-status 'different))
                   (sub (emeld-node-create
                         :name "sub" :is-dir t :parent root :expanded t
                         :left-path (expand-file-name "sub" left)
                         :diff-status 'left-only))
                   (a (emeld-node-create
                       :name "a.txt" :parent sub
                       :left-path (expand-file-name "sub/a.txt" left)
                       :diff-status 'left-only)))
              (setf (emeld-node-children root) (list sub)
                    (emeld-node-children sub) (list a)
                    emeld--root-node root)
              (emeld--render)
              (should (member "sub" (emeld-test--rendered-relpaths)))
              (emeld--set-flag "sub/a.txt" 'left t)
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (emeld-delete))
              (should (null (emeld--find-node "sub/a.txt")))
              (should (eq 'left-only (emeld-node-diff-status sub)))
              (should (emeld--node-visible-p sub))
              (should (member "sub" (emeld-test--rendered-relpaths))))))
      (delete-directory base t))))

(ert-deftest emeld-delete-no-flags-point-delete-logs-undo ()
  "The no-flags point-delete fallback logs a restorable delete entry."
  (let* ((left (make-temp-file "emeld-left" t))
         (right (make-temp-file "emeld-right" t))
         (tmp (make-temp-file "emeld-trash" t))
         (trash-directory (expand-file-name "TRASH" tmp))
         (path (expand-file-name "v.txt" left)))
    (unwind-protect
        (progn
          (with-temp-file path (insert "data"))
          (with-temp-buffer
            (setq-local emeld--left-root left
                        emeld--right-root right
                        emeld--column-width 40
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--flagged-paths (make-hash-table :test #'equal)
                        emeld--op-log nil)
            (let ((node (emeld-node-create :name "v.txt"
                                           :left-path path)))
              (insert (propertize "v" 'emeld-node node))
              (goto-char (point-min))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                        ((symbol-function 'emeld-refresh)
                         (lambda (&rest _) nil)))
                (emeld-delete))
              (should-not (file-exists-p path))
              (should (= 1 (length emeld--op-log)))
              (let ((op (car emeld--op-log)))
                (should (eq 'delete (plist-get op :type)))
                (should (equal path (plist-get op :path)))
                (should (stringp (plist-get op :trash)))
                (should (file-exists-p (plist-get op :trash)))
                (should (plist-get op :time))
                (should (eq nil (plist-get op :is-dir)))))))
      (delete-directory left t)
      (delete-directory right t)
      (delete-directory tmp t))))

(ert-deftest emeld-delete-flagged-undo-restores ()
  "Undoing a flagged delete restores the file from trash and refreshes."
  (let* ((base (make-temp-file "emeld-flag-undo" t))
         (left (expand-file-name "left/" base))
         (right (expand-file-name "right/" base))
         (trash-directory (expand-file-name "TRASH" base))
         (path (expand-file-name "v.txt" left)))
    (unwind-protect
        (progn
          (make-directory left t)
          (make-directory right t)
          (with-temp-file path (insert "data"))
          (with-temp-buffer
            (setq-local emeld--status-phase 'done
                        emeld--left-root left
                        emeld--right-root right
                        emeld--column-width 40
                        emeld--marked-paths (make-hash-table :test 'equal)
                        emeld--flagged-paths (make-hash-table :test 'equal)
                        emeld--hidden-paths nil
                        emeld-show-file-meta nil
                        emeld-show-same nil
                        emeld-show-files t
                        emeld-show-added t
                        emeld-show-different t
                        emeld--git-mode nil)
            (let* ((root (emeld-node-create
                          :name "root" :is-dir t :expanded t
                          :left-path left :right-path right))
                   (v (emeld-node-create
                       :name "v.txt" :parent root :diff-status 'left-only
                       :left-path path)))
              (setf (emeld-node-children root) (list v)
                    emeld--root-node root)
              (emeld--render)
              (emeld--set-flag "v.txt" 'left t)
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (emeld-delete))
              (should-not (file-exists-p path))
              (let ((refreshed 0))
                (cl-letf (((symbol-function 'emeld-refresh)
                           (lambda (&rest _) (cl-incf refreshed))))
                  (emeld-undo-last-op))
                (should (= 1 refreshed)))
              (should (file-exists-p path))
              (should (equal "data"
                             (with-temp-buffer
                               (insert-file-contents path)
                               (buffer-string))))
              (should (null emeld--op-log)))))
      (delete-directory base t))))

(ert-deftest emeld-delete-busy-guards ()
  "Delete, delete-at-point and copy refuse while a copy is in progress."
  (with-temp-buffer
    (setq-local emeld--git-mode nil
                emeld--column-width 40
                emeld--marked-paths (make-hash-table :test 'equal)
                emeld--flagged-paths (make-hash-table :test 'equal))
    (cl-letf (((symbol-function 'emeld--copy-busy-p) (lambda () t)))
      (dolist (fn '(emeld-delete emeld-delete-at-point emeld-copy))
        (should (equal "A copy is already in progress"
                       (condition-case err
                           (progn (funcall fn) nil)
                         (user-error (error-message-string err)))))))))

(ert-deftest emeld-swap-panes-rotates-mark-and-flag-sides ()
  "Swapping panes rotates mark and flag side symbols in both hash tables."
  (with-temp-buffer
    (setq-local emeld--git-mode nil
                emeld--left-root "/L/"
                emeld--right-root "/R/"
                emeld--marked-paths (make-hash-table :test 'equal)
                emeld--flagged-paths (make-hash-table :test 'equal))
    (let ((root (emeld-node-create :name "root" :name-right "rootR"
                                   :is-dir t :expanded t
                                   :left-path "/L/" :right-path "/R/"
                                   :diff-status 'different)))
      (setf emeld--root-node root)
      (emeld--set-mark "l" 'left t)
      (emeld--set-mark "r" 'right t)
      (emeld--set-mark "both" 'left t)
      (emeld--set-mark "both" 'right t)
      (emeld--set-flag "l" 'left t)
      (emeld--set-flag "r" 'right t)
      (emeld--set-flag "both" 'left t)
      (emeld--set-flag "both" 'right t)
      (cl-letf (((symbol-function 'emeld--render) (lambda () nil)))
        (emeld-swap-panes))
      (should (equal "/R/" emeld--left-root))
      (should (equal "/L/" emeld--right-root))
      (should (equal "/R/" (emeld-node-left-path root)))
      (should (equal "/L/" (emeld-node-right-path root)))
      (should (emeld--marked-side-p "l" 'right))
      (should-not (emeld--marked-side-p "l" 'left))
      (should (emeld--marked-side-p "r" 'left))
      (should-not (emeld--marked-side-p "r" 'right))
      (should (emeld--marked-side-p "both" 'left))
      (should (emeld--marked-side-p "both" 'right))
      (should (emeld--flagged-side-p "l" 'right))
      (should-not (emeld--flagged-side-p "l" 'left))
      (should (emeld--flagged-side-p "r" 'left))
      (should-not (emeld--flagged-side-p "r" 'right))
      (should (emeld--flagged-side-p "both" 'left))
      (should (emeld--flagged-side-p "both" 'right))
      (should (= 3 (hash-table-count emeld--marked-paths)))
      (should (= 3 (hash-table-count emeld--flagged-paths))))))

(ert-deftest emeld-flag-keymap-bindings ()
  "Deletion-flag commands are bound and existing bindings are unchanged."
  (should (eq (lookup-key emeld-mode-map (kbd "d")) #'emeld-flag-delete))
  (should (eq (lookup-key emeld-mode-map (kbd "C-d")) #'emeld-dispatch-compare))
  (should (eq (lookup-key emeld-mode-map (kbd "DEL")) #'emeld-unmark-backward))
  (should (eq (lookup-key emeld-mode-map (kbd "* t")) #'emeld-toggle-marks))
  (should (eq (lookup-key emeld-mode-map (kbd "* o")) #'emeld-flag-orphans))
  (should (eq (lookup-key emeld-mode-map (kbd "% m")) #'emeld-mark-regexp))
  (should (eq (lookup-key emeld-mode-map (kbd "x")) #'emeld-delete))
  (should (eq (lookup-key emeld-mode-map (kbd "D")) #'emeld-delete-at-point))
  (should (eq (lookup-key emeld-mode-map (kbd "m")) #'emeld-mark))
  (should (eq (lookup-key emeld-mode-map (kbd "u")) #'emeld-unmark))
  (should (eq (lookup-key emeld-mode-map (kbd "U")) #'emeld-unmark-all))
  (should (eq (lookup-key emeld-mode-map (kbd "t")) #'emeld-toggle-tree-lines)))

;;;; ─── Git revision comparison ──────────────────────────────────────

(ert-deftest emeld-parse-git-name-status-basic ()
  "The name-status parser maps M/A/D and splits renames into delete+add."
  (let* ((out (concat (string-join
                       '("M" "mod.txt"
                         "A" "added.txt"
                         "D" "gone.txt"
                         "R100" "old/name.txt" "new/name.txt"
                         "C75" "src.txt" "copy.txt")
                       "\0")
                      "\0"))
         (entries (emeld--parse-git-name-status out)))
    (should (eq 'different  (cdr (assoc "mod.txt" entries))))
    (should (eq 'right-only (cdr (assoc "added.txt" entries))))
    (should (eq 'left-only  (cdr (assoc "gone.txt" entries))))
    ;; A rename splits into the old path (deleted) plus the new path (added).
    (should (eq 'left-only  (cdr (assoc "old/name.txt" entries))))
    (should (eq 'right-only (cdr (assoc "new/name.txt" entries))))
    ;; A copy leaves the source untouched; only the new path is added.
    (should (eq 'right-only (cdr (assoc "copy.txt" entries))))
    (should-not (assoc "src.txt" entries))))

(ert-deftest emeld-git-rev-args-combos ()
  "`emeld--git-rev-args' builds the right `git diff' revision selectors."
  (should (equal (emeld--git-rev-args "HEAD~1" "HEAD") '("HEAD~1" "HEAD")))
  (should (equal (emeld--git-rev-args "HEAD" 'working) '("HEAD")))
  (should (equal (emeld--git-rev-args "HEAD" 'staged) '("--cached" "HEAD")))
  (should (null (emeld--git-rev-args 'staged 'working)))
  (should (null (emeld--git-rev-args 'working 'working)))
  ;; An unsupported orientation (working tree as the OLD side) errors.
  (should-error (emeld--git-rev-args 'working "HEAD")))

(ert-deftest emeld-git-ls-command-forms ()
  "`emeld--git-ls-command' lists a revision via ls-tree, the work tree via ls-files."
  (let ((emeld--git-repo "/repo/"))
    (should (equal (emeld--git-ls-command "HEAD")
                   '("git" "-C" "/repo" "ls-tree" "-r" "--name-only" "-z" "HEAD")))
    (should (equal (emeld--git-ls-command 'working)
                   '("git" "-C" "/repo" "ls-files" "-z")))
    (should (equal (emeld--git-ls-command 'staged)
                   '("git" "-C" "/repo" "ls-files" "-z")))))

(ert-deftest emeld-make-file-node-git-mode ()
  "In git mode file nodes carry the relpath and never probe the filesystem."
  (let ((emeld--git-mode t)
        (emeld--left-root "/repo/")
        (emeld--right-root "/repo/"))
    (let ((n (emeld--make-file-node "a/b.txt" nil 'different)))
      (should (equal (emeld-node-left-path n) "a/b.txt"))
      (should (equal (emeld-node-right-path n) "a/b.txt"))
      (should-not (emeld-node-is-dir n)))
    (let ((n (emeld--make-file-node "gone.txt" nil 'left-only)))
      (should (equal (emeld-node-left-path n) "gone.txt"))
      (should (null (emeld-node-right-path n)))
      (should-not (emeld-node-is-dir n)))
    (let ((n (emeld--make-file-node "new.txt" nil 'right-only)))
      (should (null (emeld-node-left-path n)))
      (should (equal (emeld-node-right-path n) "new.txt")))))

(ert-deftest emeld-git-tree-build ()
  "Git entries assemble into a tree of relpath-carrying nodes (no disk probe)."
  (let ((emeld--git-mode t)
        (emeld-filter-groups nil)
        (emeld--active-filter-groups nil)
        (emeld-respect-gitignore nil)
        (emeld--left-root "/repo/")
        (emeld--right-root "/repo/"))
    (let* ((root (emeld-node-create :name "root" :is-dir t))
           (entries '(("mod.txt" . different)
                      ("added.txt" . right-only)
                      ("gone.txt" . left-only)
                      ("sub/old.txt" . left-only)
                      ("sub/new.txt" . right-only)))
           (nodes (emeld--entries-to-nodes entries "" root))
           (by-name (lambda (nm) (cl-find nm nodes :key #'emeld-node-name :test #'string=))))
      (setf (emeld-node-children root) nodes)
      (should (eq 'different  (emeld-node-diff-status (funcall by-name "mod.txt"))))
      (should (eq 'right-only (emeld-node-diff-status (funcall by-name "added.txt"))))
      (should (eq 'left-only  (emeld-node-diff-status (funcall by-name "gone.txt"))))
      (let ((sub (funcall by-name "sub")))
        (should (emeld-node-is-dir sub))
        ;; A dir renders on both sides, carrying the relpath as its side path.
        (should (equal (emeld-node-left-path sub) "sub"))
        (should (equal (emeld-node-right-path sub) "sub"))
        (let ((kids (mapcar #'emeld-node-name (emeld-node-children sub))))
          (should (member "old.txt" kids))
          (should (member "new.txt" kids)))))))

(ert-deftest emeld-git-diff-name-status-real ()
  "End-to-end: a real `git diff --name-status' parses to the right entries."
  (skip-unless (executable-find "git"))
  (let ((dir (make-temp-file "emeld-git" t)))
    (unwind-protect
        (cl-flet ((g (&rest a) (apply #'call-process "git" nil nil nil "-C" dir a)))
          (g "init" "-q")
          (g "config" "user.email" "t@t.com")
          (g "config" "user.name" "T")
          ;; Commit 1.
          (with-temp-file (expand-file-name "keep.txt" dir) (insert "same\n"))
          (with-temp-file (expand-file-name "mod.txt" dir) (insert "one\n"))
          (with-temp-file (expand-file-name "gone.txt" dir) (insert "bye\n"))
          (make-directory (expand-file-name "sub" dir))
          (with-temp-file (expand-file-name "sub/old.txt" dir) (insert "rename me\n"))
          (g "add" "-A")
          (g "commit" "-q" "-m" "c1")
          ;; Commit 2: modify, delete, add, and rename within sub/.
          (with-temp-file (expand-file-name "mod.txt" dir) (insert "two\n"))
          (delete-file (expand-file-name "gone.txt" dir))
          (with-temp-file (expand-file-name "added.txt" dir) (insert "fresh\n"))
          (rename-file (expand-file-name "sub/old.txt" dir)
                       (expand-file-name "sub/new.txt" dir))
          (g "add" "-A")
          (g "commit" "-q" "-m" "c2")
          (with-temp-buffer
            (setq-local emeld--git-repo (file-name-as-directory dir)
                        emeld--git-left-rev "HEAD~1"
                        emeld--git-right-rev "HEAD")
            (let* ((cmd (emeld--git-diff-command))
                   (out (with-temp-buffer
                          (apply #'call-process (car cmd) nil t nil (cdr cmd))
                          (buffer-string)))
                   (entries (emeld--parse-git-name-status out)))
              (should (eq 'different  (cdr (assoc "mod.txt" entries))))
              (should (eq 'right-only (cdr (assoc "added.txt" entries))))
              (should (eq 'left-only  (cdr (assoc "gone.txt" entries))))
              ;; Unchanged files are never reported by `diff'.
              (should-not (assoc "keep.txt" entries))
              ;; The rename surfaces as a deleted old path and an added new path.
              (should (eq 'left-only  (cdr (assoc "sub/old.txt" entries))))
              (should (eq 'right-only (cdr (assoc "sub/new.txt" entries)))))))
      (delete-directory dir t))))

(ert-deftest emeld-git-diff-vs-working-tree ()
  "Comparing a commit to the working tree picks up uncommitted edits."
  (skip-unless (executable-find "git"))
  (let ((dir (make-temp-file "emeld-git" t)))
    (unwind-protect
        (cl-flet ((g (&rest a) (apply #'call-process "git" nil nil nil "-C" dir a)))
          (g "init" "-q")
          (g "config" "user.email" "t@t.com")
          (g "config" "user.name" "T")
          (with-temp-file (expand-file-name "a.txt" dir) (insert "v1\n"))
          (g "add" "-A")
          (g "commit" "-q" "-m" "c1")
          ;; Edit a tracked file without committing.
          (with-temp-file (expand-file-name "a.txt" dir) (insert "v2\n"))
          (with-temp-buffer
            (setq-local emeld--git-repo (file-name-as-directory dir)
                        emeld--git-left-rev "HEAD"
                        emeld--git-right-rev 'working)
            (let* ((cmd (emeld--git-diff-command))
                   (out (with-temp-buffer
                          (apply #'call-process (car cmd) nil t nil (cdr cmd))
                          (buffer-string)))
                   (entries (emeld--parse-git-name-status out)))
              (should (eq 'different (cdr (assoc "a.txt" entries)))))))
      (delete-directory dir t))))

(ert-deftest emeld-git-blank-lines-quirk-closed ()
  "Blank-line-only changes are dropped from the modified set when filtering.
`git diff --name-status' still lists them (see
`emeld--content-filter-args'); `emeld--git-verify-modified-entries'
re-checks with `--numstat' and drops the empty ones."
  (skip-unless (executable-find "git"))
  (let ((dir (make-temp-file "emeld-gitb" t)))
    (unwind-protect
        (cl-flet ((g (&rest a) (apply #'call-process "git" nil nil nil "-C" dir a)))
          (g "init" "-q")
          (g "config" "user.email" "t@t.com")
          (g "config" "user.name" "T")
          (with-temp-file (expand-file-name "blank.txt" dir) (insert "one\ntwo\n"))
          (with-temp-file (expand-file-name "real.txt" dir) (insert "x\n"))
          (g "add" "-A")
          (g "commit" "-q" "-m" "c1")
          (with-temp-file (expand-file-name "blank.txt" dir) (insert "one\n\ntwo\n"))
          (with-temp-file (expand-file-name "real.txt" dir) (insert "y\n"))
          (with-temp-buffer
            (setq-local emeld--git-repo (file-name-as-directory dir)
                        emeld--git-left-rev "HEAD"
                        emeld--git-right-rev 'working
                        emeld-ignore-blank-lines t)
            (let* ((cmd (emeld--git-diff-command))
                   (out (with-temp-buffer
                          (apply #'call-process (car cmd) nil t nil (cdr cmd))
                          (buffer-string)))
                   (entries (emeld--parse-git-name-status out)))
              ;; Both are listed by the name-status fast path (the quirk)…
              (should (assoc "blank.txt" entries))
              (should (assoc "real.txt" entries))
              ;; …and the verification drops only the blank-only change.
              (let ((kept (emeld--git-verify-modified-entries entries)))
                (should-not (assoc "blank.txt" kept))
                (should (eq 'different (cdr (assoc "real.txt" kept))))))))
      (delete-directory dir t))))

(ert-deftest emeld-git-patch-has-real-diff ()
  "A git-mode patch is a real `git diff' between the two revisions."
  (skip-unless (executable-find "git"))
  (let ((dir (make-temp-file "emeld-gitp" t)))
    (unwind-protect
        (cl-flet ((g (&rest a) (apply #'call-process "git" nil nil nil "-C" dir a)))
          (g "init" "-q")
          (g "config" "user.email" "t@t.com")
          (g "config" "user.name" "T")
          (with-temp-file (expand-file-name "f.txt" dir) (insert "one\n"))
          (g "add" "-A")
          (g "commit" "-q" "-m" "c1")
          (with-temp-file (expand-file-name "f.txt" dir) (insert "two\n"))
          (g "add" "-A")
          (g "commit" "-q" "-m" "c2")
          (with-temp-buffer
            (setq-local emeld--git-repo (file-name-as-directory dir)
                        emeld--git-left-rev "HEAD~1"
                        emeld--git-right-rev "HEAD")
            (let ((out (expand-file-name "out.patch" dir)))
              (emeld--write-git-patch out 1)
              (let ((patch (with-temp-buffer
                             (insert-file-contents out)
                             (buffer-string))))
                (should (string-match-p "diff --git a/f\\.txt b/f\\.txt" patch))
                (should (string-match-p "^-one" patch))
                (should (string-match-p "^\\+two" patch))))))
      (delete-directory dir t))))

(ert-deftest emeld-git-commit-info ()
  "`emeld--git-commit-info' parses commit metadata; non-commits return nil."
  (skip-unless (executable-find "git"))
  (let ((dir (make-temp-file "emeld-cm" t)))
    (unwind-protect
        (cl-flet ((g (&rest a) (apply #'call-process "git" nil nil nil "-C" dir a)))
          (g "init" "-q")
          (g "config" "user.email" "t@t.com")
          (g "config" "user.name" "Tester")
          (with-temp-file (expand-file-name "f.txt" dir) (insert "1\n"))
          (g "add" "-A")
          (g "commit" "-q" "-m" "Subject here" "-m" "Body A\nBody B")
          (with-temp-buffer
            (setq-local emeld--git-repo (file-name-as-directory dir))
            (let ((info (emeld--git-commit-info "HEAD")))
              (should (equal (plist-get info :subject) "Subject here"))
              (should (string-match-p "Body A" (plist-get info :body)))
              (should (string-match-p "Body B" (plist-get info :body)))
              (should (string-match-p "Tester" (plist-get info :author)))
              (should (stringp (plist-get info :sha)))
              (should (> (length (plist-get info :sha)) 0)))
            ;; The working tree and index are not commits.
            (should-not (emeld--git-commit-info 'working))
            (should-not (emeld--git-commit-info 'staged))))
      (delete-directory dir t))))

(ert-deftest emeld-git-history-list-and-parent ()
  "`emeld--git-history-list' is newest-first; the root's parent is the empty tree."
  (skip-unless (executable-find "git"))
  (let ((dir (make-temp-file "emeld-hist" t)))
    (unwind-protect
        (cl-flet ((g (&rest a) (apply #'call-process "git" nil nil nil "-C" dir a)))
          (g "init" "-q")
          (g "config" "user.email" "t@t.com")
          (g "config" "user.name" "T")
          (dotimes (k 4)
            (with-temp-file (expand-file-name "f.txt" dir) (insert (format "v%d\n" k)))
            (g "add" "-A")
            (g "commit" "-q" "-m" (format "c%d" k)))
          (with-temp-buffer
            (setq-local emeld--git-repo (file-name-as-directory dir))
            (let ((h (emeld--git-history-list "HEAD" 100)))
              (should (= 4 (length h)))
              ;; Newest first: HEAD's first parent is the second entry.
              (should (equal (emeld--git-parent-rev (nth 0 h)) (nth 1 h)))
              ;; The root commit (last) has the empty tree as its parent.
              (should (equal (emeld--git-parent-rev (nth 3 h)) emeld--git-empty-tree))
              ;; The limit caps how many commits are returned.
              (should (= 2 (length (emeld--git-history-list "HEAD" 2)))))))
      (delete-directory dir t))))

(ert-deftest emeld-git-history-apply-derives-pair ()
  "`emeld--git-history-apply' maps the index to (parent vs commit) and clamps."
  (let ((emeld--git-history '("aaa" "bbb" "ccc"))
        (emeld--git-history-index 0)
        (emeld--git-repo "/repo/")
        (emeld--git-left-rev nil)
        (emeld--git-right-rev nil)
        (emeld--root-node (emeld-node-create :name "" :is-dir t)))
    (cl-letf (((symbol-function 'emeld-refresh) (lambda () nil))
              ((symbol-function 'emeld--git-parent-rev)
               (lambda (_) emeld--git-empty-tree)))
      ;; Index 0: newest commit vs its parent (the next entry).
      (emeld--git-history-apply)
      (should (equal emeld--git-right-rev "aaa"))
      (should (equal emeld--git-left-rev "bbb"))
      ;; Last index: commit vs its real parent (the empty tree here).
      (setq emeld--git-history-index 2)
      (emeld--git-history-apply)
      (should (equal emeld--git-right-rev "ccc"))
      (should (equal emeld--git-left-rev emeld--git-empty-tree))
      ;; Out-of-range indices clamp into the list.
      (setq emeld--git-history-index 99)
      (emeld--git-history-apply)
      (should (= emeld--git-history-index 2)))))

(ert-deftest emeld-git-rev-label-abbreviates ()
  "Full SHAs abbreviate; the empty tree and named revs get readable labels."
  (should (equal (emeld--git-rev-label "0123456789abcdef0123456789abcdef01234567")
                 "01234567"))
  (should (equal (emeld--git-rev-label emeld--git-empty-tree) "∅ (root)"))
  (should (equal (emeld--git-rev-label "HEAD") "HEAD"))
  (should (equal (emeld--git-rev-label 'working) "working"))
  (should (equal (emeld--git-rev-label 'staged) "index")))

(ert-deftest emeld-inline-diff-faceify-faces-lines ()
  "`emeld--inline-diff-faceify' tags each diff line with the right `diff-*' face."
  (let* ((text "diff --git a/f b/f\n@@ -1,2 +1,2 @@\n context\n-old\n+new\n")
         (lines (emeld--inline-diff-faceify text)))
    (should (= (length lines) 5))
    (should (eq (get-text-property 0 'face (nth 0 lines)) 'diff-header))
    (should (eq (get-text-property 0 'face (nth 1 lines)) 'diff-hunk-header))
    (should (eq (get-text-property 0 'face (nth 2 lines)) 'diff-context))
    (should (eq (get-text-property 0 'face (nth 3 lines)) 'diff-removed))
    (should (eq (get-text-property 0 'face (nth 4 lines)) 'diff-added))))

(ert-deftest emeld-inline-diff-refine-highlights-changed-words ()
  "`emeld--inline-diff-refine' marks only the changed words of a pair."
  (let* ((text (concat "@@ -1 +1 @@\n"
                       "-the quick brown fox\n"
                       "+the quick brown cat\n"
                       "@@ -3,1 +3,0 @@\n"
                       "-pure deletion\n"
                       "@@ -5,0 +6,1 @@\n"
                       "+pure addition\n"))
         (lines (emeld--inline-diff-refine (emeld--inline-diff-faceify text))))
    (should (= (length lines) 7))
    (should (eq (get-text-property 0 'face (nth 0 lines)) 'diff-hunk-header))
    ;; One spot: the removed/added runs of lines 1–2.
    (should (equal (emeld--inline-diff-spots (emeld--inline-diff-faceify text))
                   '((1 2 2 3))))
    ;; Only "fox"/"cat" changed: the shared text keeps the base face.
    (should (eq (get-text-property 4 'face (nth 1 lines)) 'diff-removed))
    (should (equal (get-text-property 17 'face (nth 1 lines))
                   '(diff-refine-removed diff-removed)))
    (should (eq (get-text-property 4 'face (nth 2 lines)) 'diff-added))
    (should (equal (get-text-property 17 'face (nth 2 lines))
                   '(diff-refine-added diff-added)))
    ;; Runs without a removed/added counterpart stay plain, since the
    ;; base face already marks them in full.
    (should (cl-loop for pos below (length (nth 4 lines))
                     always (eq (get-text-property pos 'face (nth 4 lines))
                                'diff-removed)))
    (should (cl-loop for pos below (length (nth 6 lines))
                     always (eq (get-text-property pos 'face (nth 6 lines))
                                'diff-added)))))

(ert-deftest emeld-inline-diff-lines-dir-mode ()
  "Inline preview yields diff lines for a differing file and nil for identical."
  (let* ((left (make-temp-file "emeld-l" t))
         (right (make-temp-file "emeld-r" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "f.txt" left) (insert "old\n"))
          (with-temp-file (expand-file-name "f.txt" right) (insert "new\n"))
          (with-temp-file (expand-file-name "same.txt" left) (insert "x\n"))
          (with-temp-file (expand-file-name "same.txt" right) (insert "x\n"))
          (with-temp-buffer
            (setq-local emeld--git-mode nil)
            (let* ((root (emeld-node-create :name "" :is-dir t :expanded t))
                   (diff (emeld-node-create
                          :name "f.txt"
                          :left-path (expand-file-name "f.txt" left)
                          :right-path (expand-file-name "f.txt" right)
                          :diff-status 'different :parent root))
                   (same (emeld-node-create
                          :name "same.txt"
                          :left-path (expand-file-name "same.txt" left)
                          :right-path (expand-file-name "same.txt" right)
                          :diff-status 'same :parent root)))
              (let ((lines (emeld--inline-diff-lines diff)))
                (should lines)
                (should (cl-some (lambda (l) (string-match-p "new" l)) lines))
                (should (cl-some (lambda (l) (string-match-p "old" l)) lines)))
              ;; Changed words are refined by default …
              (let* ((lines (emeld--inline-diff-lines diff))
                     (added (cl-find-if #'emeld--inline-diff-added-line-p lines)))
                (should (equal (get-text-property (string-match "old" added)
                                                  'face added)
                               '(diff-refine-added diff-added))))
              ;; … but not when the peek has more spots than allowed, where
              ;; the plain `diff-*' faces are used alone.
              (let* ((emeld-inline-diff-refine-max-spots 0)
                     (lines (emeld--inline-diff-lines diff))
                     (added (cl-find-if #'emeld--inline-diff-added-line-p lines)))
                (should (eq (get-text-property (string-match "old" added)
                                               'face added)
                            'diff-added)))
              ;; An identical file has nothing to preview.
              (should-not (emeld--inline-diff-lines same)))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-hunk-sides-parse-diff-lines ()
  "Hunk lookup and side reconstruction handle context, headers and hunks."
  (let ((lines '("--- a/f" "+++ b/f"
                 "@@ -1,3 +1,3 @@"
                 " same"
                 "-old"
                 "+new"
                 " tail"
                 "@@ -10 +10 @@"
                 "-gone"
                 "+kept")))
    ;; Inside the first hunk (including its header), inside the second,
    ;; and outside every hunk (the file headers).
    (should (equal '(2 . 7) (emeld--inline-diff-hunk-at lines 2)))
    (should (equal '(2 . 7) (emeld--inline-diff-hunk-at lines 4)))
    (should (equal '(7 . 10) (emeld--inline-diff-hunk-at lines 8)))
    (should-not (emeld--inline-diff-hunk-at lines 0))
    (should-not (emeld--inline-diff-hunk-at lines 1))
    ;; Sides: context belongs to both, `-' only to old, `+' only to new.
    (pcase-let ((`(,old . ,new) (emeld--hunk-sides lines 2 7)))
      (should (equal "same\nold\ntail\n" old))
      (should (equal "same\nnew\ntail\n" new)))
    (pcase-let ((`(,old . ,new) (emeld--hunk-sides lines 7 10)))
      (should (equal "gone\n" old))
      (should (equal "kept\n" new)))))

(ert-deftest emeld-hunk-sides-no-newline-marker ()
  "A `\\ No newline' marker strips the newline from the side it follows."
  (let ((lines '("@@ -1 +1 @@"
                 "-old" "\\ No newline at end of file"
                 "+new" "\\ No newline at end of file")))
    (pcase-let ((`(,old . ,new) (emeld--hunk-sides lines 0 5)))
      (should (equal "old" old))
      (should (equal "new" new))))
  ;; A context line belongs to both sides, so both lose the newline.
  (let ((lines '("@@" " ctx" "\\ No newline at end of file")))
    (pcase-let ((`(,old . ,new) (emeld--hunk-sides lines 0 3)))
      (should (equal "ctx" old))
      (should (equal "ctx" new)))))

(ert-deftest emeld-copy-hunk-applies-and-undoes ()
  "Applying a change block rewrites the other file; undo restores it."
  (let* ((left (make-temp-file "emeld-hL" t))
         (right (make-temp-file "emeld-hR" t))
         (lf (expand-file-name "f.txt" left))
         (rf (expand-file-name "f.txt" right)))
    (unwind-protect
        (progn
          (with-temp-file lf (insert "one\ntwo\nthree\n"))
          (with-temp-file rf (insert "one\nTWO\nthree\n"))
          (with-temp-buffer
            (setq-local emeld--git-mode nil
                        emeld--left-root left
                        emeld--right-root right
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--op-log nil)
            (let ((node (emeld-node-create :name "f.txt" :diff-status 'different
                                           :left-path lf :right-path rf)))
              (setq-local emeld--root-node
                          (emeld-node-create :name "" :is-dir t :expanded t))
              (setf (emeld-node-children emeld--root-node) (list node))
              (setf (emeld-node-inline-diff node) (emeld--inline-diff-lines node))
              (emeld--render-nodes (list node) "" 60)
              ;; Point on the peek's removed line ("TWO" — the right file's
              ;; content): that hunk is applied to the right file.
              (goto-char (point-min))
              (search-forward "-TWO")
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                        ((symbol-function 'emeld--render) (lambda () nil)))
                (emeld-copy-left-to-right))
              (should (equal "one\ntwo\nthree\n"
                             (with-temp-buffer
                               (insert-file-contents rf)
                               (buffer-string))))
              (should (eq 'same (emeld-node-diff-status node)))
              (should-not (emeld-node-inline-diff node))
              (should (eq 'hunk (plist-get (car emeld--op-log) :type)))
              ;; Undo restores the right file and pops the entry.
              (cl-letf (((symbol-function 'emeld--render) (lambda () nil)))
                (emeld-undo-last-op))
              (should (equal "one\nTWO\nthree\n"
                             (with-temp-buffer
                               (insert-file-contents rf)
                               (buffer-string))))
              (should-not emeld--op-log))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-copy-hunk-reverse ()
  "A prefix argument applies the block to the left file instead."
  (let* ((left (make-temp-file "emeld-hL" t))
         (right (make-temp-file "emeld-hR" t))
         (lf (expand-file-name "f.txt" left))
         (rf (expand-file-name "f.txt" right)))
    (unwind-protect
        (progn
          (with-temp-file lf (insert "one\ntwo\nthree\n"))
          (with-temp-file rf (insert "one\nTWO\nthree\n"))
          (with-temp-buffer
            (setq-local emeld--git-mode nil
                        emeld--left-root left
                        emeld--right-root right
                        emeld--marked-paths (make-hash-table :test #'equal)
                        emeld--op-log nil)
            (let ((node (emeld-node-create :name "f.txt" :diff-status 'different
                                           :left-path lf :right-path rf)))
              (setq-local emeld--root-node
                          (emeld-node-create :name "" :is-dir t :expanded t))
              (setf (emeld-node-children emeld--root-node) (list node))
              (setf (emeld-node-inline-diff node) (emeld--inline-diff-lines node))
              (emeld--render-nodes (list node) "" 60)
              (goto-char (point-min))
              (search-forward "+two")
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                        ((symbol-function 'emeld--render) (lambda () nil)))
                (emeld-copy-hunk t))
              ;; The left file now matches the right at that block.
              (should (equal "one\nTWO\nthree\n"
                             (with-temp-buffer
                               (insert-file-contents lf)
                               (buffer-string))))
              (should (equal "one\nTWO\nthree\n"
                             (with-temp-buffer
                               (insert-file-contents rf)
                               (buffer-string))))
              (should (eq 'same (emeld-node-diff-status node))))))
      (delete-directory left t)
      (delete-directory right t))))

(ert-deftest emeld-git-history-working-tree-slot ()
  "Index -1 is the working-tree slot: newest commit on the left, working right."
  (with-temp-buffer
    (setq emeld--git-mode t
          emeld--git-repo "/tmp/repo/"
          emeld--git-history '("aaa" "bbb" "ccc")
          emeld--root-node (emeld-node-create :name "" :name-right "" :is-dir t))
    (cl-letf (((symbol-function 'emeld-refresh) #'ignore))
      (setq emeld--git-history-index -1)
      (emeld--git-history-apply)
      (should (eq emeld--git-right-rev 'working))
      (should (equal emeld--git-left-rev "aaa"))
      (should (= emeld--git-history-index -1)))))

(ert-deftest emeld-git-rev-label-head ()
  "A SHA that equals the cached HEAD is labelled HEAD (SHA)."
  (with-temp-buffer
    (setq emeld--git-head-sha "0123456789abcdef0123456789abcdef01234567")
    (should (equal (emeld--git-rev-label emeld--git-head-sha)
                   "HEAD (01234567)"))
    ;; A different SHA is still just abbreviated.
    (should (equal (emeld--git-rev-label "fedcba9876543210fedcba9876543210fedcba98")
                   "fedcba98"))))

(ert-deftest emeld-sidebar-build-and-visible ()
  "The sidebar builds a lazy tree, hides dotfiles, sorts dirs before files."
  (let ((dir (make-temp-file "emeld-sb" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "sub" dir))
          (with-temp-file (expand-file-name "b.txt" dir) (insert "b"))
          (with-temp-file (expand-file-name "a.txt" dir) (insert "a"))
          (with-temp-file (expand-file-name ".hidden" dir) (insert "x"))
          (with-temp-file (expand-file-name "sub/deep.txt" dir) (insert "d"))
          (with-temp-buffer
            (setq-local emeld--sidebar-root (file-name-as-directory dir)
                        emeld-sidebar-show-hidden nil)
            (emeld--sidebar-build)
            (let ((kids (emeld-node-children emeld--root-node)))
              ;; dir first, then files alphabetically; .hidden excluded
              (should (equal (mapcar #'emeld-node-name kids)
                             '("sub" "a.txt" "b.txt")))
              ;; lazy: the subdir is not yet populated
              (should-not (emeld-node-scanned (car kids)))
              (emeld--sidebar-populate (car kids))
              (should (emeld-node-scanned (car kids)))
              (should (equal (mapcar #'emeld-node-name
                                     (emeld-node-children (car kids)))
                             '("deep.txt"))))
            ;; show-hidden reveals the dotfile
            (setq-local emeld-sidebar-show-hidden t)
            (emeld--sidebar-build)
            (should (member ".hidden"
                            (mapcar #'emeld-node-name
                                    (emeld-node-children emeld--root-node))))))
      (delete-directory dir t))))

(ert-deftest emeld-sidebar-reveal-expands-ancestors ()
  "Revealing a nested file expands its ancestor dirs and lands point on it."
  (let ((dir (make-temp-file "emeld-sb" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "a/b" dir) t)
          (with-temp-file (expand-file-name "a/b/f.txt" dir) (insert "x"))
          (with-temp-buffer
            (emeld-sidebar-mode)
            (setq emeld--sidebar-root (file-name-as-directory dir))
            (emeld--sidebar-build)
            (let ((f (expand-file-name "a/b/f.txt" dir)))
              (emeld--sidebar-reveal f)
              (should (equal emeld--sidebar-current f))
              ;; ancestor dirs are expanded
              (let* ((a (cl-find "a" (emeld-node-children emeld--root-node)
                                 :key #'emeld-node-name :test #'string=))
                     (b (cl-find "b" (emeld-node-children a)
                                 :key #'emeld-node-name :test #'string=)))
                (should (emeld-node-expanded a))
                (should (emeld-node-expanded b)))
              ;; point sits on the revealed file
              (should (equal (emeld--sidebar-path-at-point) f))
              ;; and the current-file highlight overlay is on its line
              (should (overlayp emeld--sidebar-hl-overlay))
              (should (eq (overlay-get emeld--sidebar-hl-overlay 'face)
                          'emeld-sidebar-highlight-face))
              (save-excursion
                (goto-char (overlay-start emeld--sidebar-hl-overlay))
                (should (equal (emeld--sidebar-path-at-point) f))))))
      (delete-directory dir t))))

(ert-deftest emeld-sidebar-xref-candidate-file ()
  "The xref candidate at point resolves to its file; non-item lines yield nil."
  (let ((dir (make-temp-file "emeld-xr" t)))
    (unwind-protect
        (let* ((f1 (expand-file-name "one.el" dir))
               (f2 (expand-file-name "two.el" dir))
               (xbuf (get-buffer-create "*emeld-xref-cand-test*")))
          (with-temp-file f1 (insert "(defun one () 1)"))
          (with-temp-file f2 (insert "(defun two () 2)"))
          (require 'xref)
          (with-current-buffer xbuf
            (xref--xref-buffer-mode)
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert (propertize "one: 1\n" 'xref-item
                                  (xref-make "one"
                                             (xref-make-file-location f1 1 0)))
                      (propertize "=== group header ===\n")
                      (propertize "two: 2\n" 'xref-item
                                  (xref-make "two"
                                             (xref-make-file-location f2 1 0)))))
            (goto-char (point-min))
            (search-forward "two")
            (should (equal (emeld--sidebar-xref-candidate-file) f2))
            ;; a line without an xref item answers nil
            (goto-char (point-min))
            (search-forward "group header")
            (should-not (emeld--sidebar-xref-candidate-file)))
          (kill-buffer xbuf)
          (let ((buf (get-file-buffer f1))) (when buf (kill-buffer buf)))
          (let ((buf (get-file-buffer f2))) (when buf (kill-buffer buf))))
      (delete-directory dir t))))

(ert-deftest emeld-sidebar-follow-xref-wiring ()
  "Follow mode installs the preview follower on xref buffers and removes it."
  (let ((xbuf (get-buffer-create "*emeld-xref-wiring-test*")))
    (unwind-protect
        (progn
          (require 'xref)
          (with-current-buffer xbuf (xref--xref-buffer-mode))
          ;; before: no follower
          (with-current-buffer xbuf
            (should-not (memq #'emeld--sidebar-follow-xref post-command-hook)))
          ;; enabling follow mode retro-fits existing xref buffers
          (emeld-sidebar-follow-mode 1)
          (with-current-buffer xbuf
            (should (memq #'emeld--sidebar-follow-xref post-command-hook)))
          ;; disabling scrubs them again
          (emeld-sidebar-follow-mode -1)
          (with-current-buffer xbuf
            (should-not (memq #'emeld--sidebar-follow-xref post-command-hook)))
          (should-not (memq #'emeld--sidebar-follow window-selection-change-functions))
          (should-not (memq #'emeld--sidebar-follow window-buffer-change-functions))
          ;; future xref buffers pick the follower up from the mode hook
          (emeld-sidebar-follow-mode 1)
          (should (memq #'emeld--sidebar-xref-mode-setup xref--xref-buffer-mode-hook))
          (emeld-sidebar-follow-mode -1)
          (should-not (memq #'emeld--sidebar-xref-mode-setup
                            xref--xref-buffer-mode-hook)))
      (kill-buffer xbuf))))

(ert-deftest emeld-sidebar-follow-changed-window ()
  "Follow reveals a file shown in a changed NON-selected window.
This is the xref candidate-preview situation: the selected window shows
a non-file buffer (the `*xref*' list, or the minibuffer during
completing-read) while another window temporarily displays each
candidate's file."
  (let ((dir (make-temp-file "emeld-fw" t)))
    (unwind-protect
        (let* ((f1 (expand-file-name "a.el" dir))
               (f2 (expand-file-name "b/deep.el" dir))
               (sb-buf (get-buffer-create emeld--sidebar-buffer-name))
               buf1 buf2 sb-win)
          (make-directory (expand-file-name "b" dir))
          (with-temp-file f1 (insert "(defun aa () 1)"))
          (with-temp-file f2 (insert "(defun bb () 1)"))
          (setq buf1 (find-file-noselect f1)
                buf2 (find-file-noselect f2))
          (with-current-buffer sb-buf
            (emeld-sidebar-mode)
            (setq emeld--sidebar-root (file-name-as-directory dir))
            (emeld--sidebar-build))
          (setq sb-win (split-window))
          (set-window-buffer sb-win sb-buf)
          (clrhash emeld--sidebar-follow-seen)
          (emeld-sidebar-follow-mode 1)
          (unwind-protect
              (progn
                ;; normal case: the selected window shows f1
                (set-window-buffer (selected-window) buf1)
                (emeld--sidebar-follow)
                (should (equal (buffer-local-value
                                'emeld--sidebar-current sb-buf)
                               f1))
                ;; preview case: the selected window becomes a non-file
                ;; buffer while the other window switches to the candidate
                (let ((main (selected-window))
                      (other (split-window)))
                  (set-window-buffer main (get-buffer-create "*emeld-fake-xref*"))
                  (set-window-buffer other buf1)
                  (emeld--sidebar-follow)      ; prime the window->buffer map
                  (set-window-buffer other buf2) ; preview shows candidate f2
                  (emeld--sidebar-follow)      ; window-buffer-change fires
                  (should (equal (buffer-local-value
                                  'emeld--sidebar-current sb-buf)
                                 f2))))
            (emeld-sidebar-follow-mode -1)
            (delete-other-windows)
            (clrhash emeld--sidebar-follow-seen)
            (kill-buffer buf1)
            (kill-buffer buf2)
            (kill-buffer sb-buf)))
      (delete-directory dir t))))

;; ── Example fixture (test/emeld-example.el) ─────────────────────────────
;; The generator builds two directory trees covering every user-visible
;; feature, plus a small git repository.  These tests drive the real scan
;; pipeline over it, so they double as end-to-end coverage of the features
;; the fixture demonstrates.

(defun emeld-test--wait-for-scan (buf)
  "Wait until BUF's comparison scan reaches the `done' phase.
Signals a test failure when it does not finish in time."
  (let ((n 0))
    (while (and (< n 400)
                (not (eq (buffer-local-value 'emeld--status-phase buf) 'done)))
      (accept-process-output nil 0.05)
      (sit-for 0.01)
      (setq n (1+ n)))
    (should (eq (buffer-local-value 'emeld--status-phase buf) 'done))))

(defun emeld-test--changed-statuses (buf)
  "Return sorted (RELPATH . STATUS) for BUF's changed file leaves."
  (with-current-buffer buf
    (sort (mapcar (lambda (node)
                    (cons (emeld--node-relpath node)
                          (emeld-node-diff-status node)))
                  (emeld--collect-changed-leaves
                   (emeld-node-children emeld--root-node)))
          (lambda (a b) (string< (car a) (car b))))))

(ert-deftest emeld-diff-expands-relative-paths-once ()
  "Relative DIR1/DIR2 are expanded against the caller, not the new buffer.
The comparison buffer's `default-directory' is the left root, so expanding
a relative DIR1 a second time there would double the path."
  (let ((root (make-temp-file "emeld-relative" t))
        (buf nil))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "l" root))
          (make-directory (expand-file-name "r" root))
          (emeld--with-temp-recent
            (let ((default-directory root))
              (cl-letf (((symbol-function 'emeld-refresh) (lambda () nil)))
                (emeld-diff "l" "r")))
            (setq buf (current-buffer))
            (should (equal (file-name-as-directory (expand-file-name "l" root))
                           (buffer-local-value 'emeld--left-root buf)))
            (should (equal (file-name-as-directory (expand-file-name "r" root))
                           (buffer-local-value 'emeld--right-root buf)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory root t))))

(ert-deftest emeld-example-scan-statuses ()
  "A real scan of the demo fixture reports exactly the expected statuses.
Compares the generator's manifest (every differing file) with the changed
leaves of a real `emeld-diff' scan, minus the two backup files the default
Backups filter group excludes."
  (let ((dir (make-temp-file "emeld-example" t))
        (buf nil))
    (unwind-protect
        (emeld--with-temp-recent
          (let* ((manifest (emeld-example-make dir))
                 (left (expand-file-name "left" dir))
                 (right (expand-file-name "right" dir)))
            (setq manifest
                  ;; Excluded by the default "Backups" filter group, and by
                  ;; the fixture's simple .gitignore patterns (`*.log`,
                  ;; `build/`), which reach `diff --exclude' even outside a
                  ;; git work tree.
                  (seq-remove (lambda (entry)
                                (member (car entry) '("backups/app.bak"
                                                      "backups/notes~"
                                                      "ignored.log"
                                                      "build/output.txt")))
                              manifest))
            (emeld-diff left right)
            (setq buf (current-buffer))
            (emeld-test--wait-for-scan buf)
            (should (equal (sort manifest
                                 (lambda (a b) (string< (car a) (car b))))
                           (emeld-test--changed-statuses buf)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory dir t))))

(ert-deftest emeld-example-content-filters ()
  "Each content filter drops its demo file from a scan of the fixture.
Case-insensitive comparison also dissolves the case-only change in
duplicate-blocks.txt and the no-newline.txt tail."
  (let ((dir (make-temp-file "emeld-example" t))
        (buf nil))
    (unwind-protect
        (emeld--with-temp-recent
          (let* ((manifest (emeld-example-make dir))
                 (left (expand-file-name "left" dir))
                 (right (expand-file-name "right" dir))
                 (filtered '("whitespace.txt"   ; -w
                             "blanklines.txt"   ; -B
                             "case.txt"         ; -i
                             "duplicate-blocks.txt" ; -i (case-only change)
                             "no-newline.txt"   ; -i (case-only tail)
                             "comments.c"       ; -I
                             "crlf.txt")))      ; --strip-trailing-cr
            (setq manifest
                  (seq-remove (lambda (entry)
                                (or (member (car entry) '("backups/app.bak"
                                                          "backups/notes~"
                                                          "ignored.log"
                                                          "build/output.txt"))
                                    (member (car entry) filtered)))
                              manifest))
            (let ((emeld-ignore-whitespace 'all)
                  (emeld-ignore-blank-lines t)
                  (emeld-ignore-case t)
                  ;; POSIX syntax: this regexp is handed to `diff'/`git diff'.
                  (emeld-ignore-matching-lines "^[[:space:]]*//")
                  (emeld-ignore-line-endings t))
              (emeld-diff left right))
            (setq buf (current-buffer))
            (emeld-test--wait-for-scan buf)
            (let ((actual (emeld-test--changed-statuses buf)))
              (dolist (rel filtered)
                (should-not (assoc rel actual)))
              (should (equal (sort manifest
                                   (lambda (a b) (string< (car a) (car b))))
                             actual)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory dir t))))

(ert-deftest emeld-example-peek-jump-narrow ()
  "The fixture's multi-hunk file peeks as three hunks; jump/narrow are scoped."
  (let ((dir (make-temp-file "emeld-example" t))
        (buf nil))
    (unwind-protect
        (emeld--with-temp-recent
          (let ((left (expand-file-name "left" dir))
                (right (expand-file-name "right" dir)))
            (emeld-example-make dir)
            (emeld-diff left right)
            (setq buf (current-buffer))
            (emeld-test--wait-for-scan buf)
            (with-current-buffer buf
              ;; multi-hunk.txt peeks as three separate hunks.
              (let* ((node (emeld--find-node "multi-hunk.txt"))
                     (lines (mapcar #'substring-no-properties
                                    (emeld--inline-diff-lines node)))
                     (starts (emeld--inline-diff-hunk-starts lines)))
                (should (= 3 (length starts)))
                ;; Hunk navigation stops at each header in order, opening the
                ;; peek from the file row, then crosses into the next changed file.
                (goto-char (emeld--jump-row node))
                (emeld-next-hunk)
                (should (eq node (emeld--current-node)))
                (dolist (start starts)
                  (should (= start (get-text-property
                                    (point) 'emeld-inline-diff-index)))
                  (emeld-next-hunk))
                (should-not (eq node (emeld--current-node))))
              ;; Jump candidates cover changed files, not identical ones.
              (let ((candidates (mapcar #'emeld--node-relpath
                                        (emeld--collect-jump-files emeld--root-node))))
                (should (member "src/main.el" candidates))
                (should (member "many/f10.txt" candidates))
                (should-not (member "many/f01.txt" candidates)))
              ;; Narrowing to src/ keeps just that subtree's changed files.
              (emeld-narrow "src/")
              (should (equal '("src/deep/level1/level2/level3/deep-file.txt"
                               "src/main.el")
                             (sort (mapcar #'emeld--node-relpath
                                           (emeld--collect-jump-files
                                            emeld--root-node))
                                   #'string<)))
              (emeld-widen))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory dir t))))

(ert-deftest emeld-example-git-scan ()
  "The demo git repository scans HEAD~1 against the working tree correctly.
The unstaged edit, the worktree deletion and the staged addition must all
show up with the right statuses."
  (let ((dir (make-temp-file "emeld-example-git" t))
        (buf nil))
    (unwind-protect
        (emeld--with-temp-recent
          (let ((repo (emeld-example-make-git dir)))
            (emeld-git-diff repo "HEAD~1" 'working)
            (setq buf (current-buffer))
            (emeld-test--wait-for-scan buf)
            (should (equal '(("main.txt" . different)
                             ("notes.txt" . left-only)
                             ("wip.txt" . right-only))
                           (emeld-test--changed-statuses buf)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory dir t))))

(provide 'emeld-tests)

(when noninteractive
  (message "Running tests...")
  (ert-run-tests-batch-and-exit))
;;; emeld-tests.el ends here
