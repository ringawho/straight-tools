;;; straight-tools-test.el --- Tests for straight-tools -*- lexical-binding: t; -*-

(require 'ert)
(require 'info)
(require 'straight-tools)

(defmacro straight-tools-test--with-packages (spec direct &rest body)
  "Run BODY with isolated straight caches.
SPEC entries are (PACKAGE DEPENDENCIES LOCAL-REPO), and DIRECT is a list of
package names."
  (declare (indent 2) (debug t))
  `(let ((straight--build-cache (make-hash-table :test #'equal))
         (straight--autoloads-cache (make-hash-table :test #'equal))
         (straight--recipe-cache (make-hash-table :test #'equal))
         (straight--repo-cache (make-hash-table :test #'equal))
         (straight--profile-cache (make-hash-table :test #'equal))
         (straight--success-cache (make-hash-table :test #'equal))
         (straight--eagerly-checked-packages nil)
         (straight--profile-cache-valid t)
         (straight--build-cache-text nil)
         (straight-tools--direct-packages (make-hash-table :test #'equal))
         (straight-recipe-repositories nil)
         (straight-built-in-pseudo-packages '(emacs))
         (straight-safe-mode nil)
         (straight-base-dir "/tmp/straight-tools-test/"))
     (dolist (entry ,spec)
       (pcase-let ((`(,package ,dependencies ,repo) entry))
         (let ((recipe (list :package package :local-repo repo :type 'git)))
           (puthash package (list "timestamp" dependencies recipe)
                    straight--build-cache)
           (puthash package recipe straight--recipe-cache)
           (puthash package t straight--profile-cache)
           (puthash package t straight--success-cache)
           (when repo
             (puthash repo recipe straight--repo-cache)))))
     (dolist (package ,direct)
       (puthash package t straight-tools--direct-packages))
     ,@body))

(ert-deftest straight-tools-track-direct-vs-recursive ()
  (let ((straight-tools--direct-packages (make-hash-table :test #'equal))
        (straight-tools--request-depth 0))
    (cl-labels
        ((request (package &optional cause)
           (straight-tools--track-direct
            (lambda (name &rest _)
              (when (eq name 'parent)
                ;; straight uses nil CAUSE when activating the autoloads of an
                ;; already-built dependency.  Nesting, not CAUSE, is decisive.
                (request 'dependency-with-nil-cause)
                (request 'dependency-with-cause "Building parent")))
            package nil nil cause nil)))
      (request 'parent)
      (request 'another-direct))
    (should (gethash "parent" straight-tools--direct-packages))
    (should (gethash "another-direct" straight-tools--direct-packages))
    (should-not (gethash "dependency-with-nil-cause"
                         straight-tools--direct-packages))
    (should-not (gethash "dependency-with-cause"
                         straight-tools--direct-packages))
    (should (= straight-tools--request-depth 0))))

(ert-deftest straight-tools-recursive-plan-preserves-shared-dependencies ()
  (straight-tools-test--with-packages
      '(("a" ("b" "c") "a-repo")
        ("b" ("d") "b-repo")
        ("c" ("d") "c-repo")
        ("d" nil "d-repo")
        ("e" ("b") "e-repo"))
      '("a" "e")
    (should (equal (straight-tools--deletion-plan "a" t) '("a" "c")))))

(ert-deftest straight-tools-recursive-plan-preserves-direct-dependencies ()
  (straight-tools-test--with-packages
      '(("a" ("b") "a-repo")
        ("b" ("c") "b-repo")
        ("c" nil "c-repo"))
      '("a" "b")
    (should (equal (straight-tools--deletion-plan "a" t) '("a")))))

(ert-deftest straight-tools-recursive-plan-deletes-exclusive-chain ()
  (straight-tools-test--with-packages
      '(("a" ("b") "a-repo")
        ("b" ("c") "b-repo")
        ("c" nil "c-repo"))
      '("a")
    (should (equal (straight-tools--deletion-plan "a" t) '("a" "b" "c")))))

(ert-deftest straight-tools-recursive-plan-handles-cycles ()
  (straight-tools-test--with-packages
      '(("a" ("b") "a-repo")
        ("b" ("a") "b-repo"))
      '("a")
    (should (equal (straight-tools--deletion-plan "a" t) '("a" "b")))))

(ert-deftest straight-tools-orphans-exclude-active-and-system-packages ()
  (straight-tools-test--with-packages
      '(("active" ("dependency") "active-repo")
        ("dependency" nil "dependency-repo")
        ("old" ("old-dependency") "old-repo")
        ("old-dependency" nil "old-dependency-repo")
        ("straight" nil "straight.el"))
      '("active")
    (should (equal (straight-tools--orphans) '("old" "old-dependency")))))

(ert-deftest straight-tools-orphan-roots-do-not-duplicate-shared-subtrees ()
  (straight-tools-test--with-packages
      '(("old-a" ("shared") "old-a-repo")
        ("old-b" ("shared") "old-b-repo")
        ("shared" nil "shared-repo"))
      nil
    (should (equal (straight-tools--orphan-roots (straight-tools--orphans))
                   '("old-a" "old-b")))))

(ert-deftest straight-tools-orphan-roots-handle-pure-cycles ()
  (straight-tools-test--with-packages
      '(("old-a" ("old-b") "old-a-repo")
        ("old-b" ("old-a") "old-b-repo"))
      nil
    (should (equal (straight-tools--orphan-roots (straight-tools--orphans))
                   '("old-a")))))

(ert-deftest straight-tools-repositories-are-deleted-only-when-unshared ()
  (straight-tools-test--with-packages
      '(("a" nil "shared-repo")
        ("b" nil "shared-repo")
        ("c" nil "c-repo"))
      '("a" "b" "c")
    (should-not (straight-tools--deletable-repos '("a")))
    (should (equal (mapcar #'car (straight-tools--deletable-repos '("a" "b")))
                   '("shared-repo")))
    (should (equal (mapcar #'car (straight-tools--deletable-repos '("c")))
                   '("c-repo")))))

(ert-deftest straight-tools-known-recipe-protects-repository-outside-build-cache ()
  (straight-tools-test--with-packages
      '(("a" nil "shared-repo")) '("a")
    (puthash "no-build"
             '(:package "no-build" :local-repo "shared-repo" :build nil)
             straight--recipe-cache)
    (should-not (straight-tools--deletable-repos '("a")))))

(ert-deftest straight-tools-delete-plan-updates-caches-and-load-path ()
  (straight-tools-test--with-packages
      '(("a" ("b") "a-repo")
        ("b" nil "b-repo")
        ("kept" nil "kept-repo"))
      '("a" "kept")
    (let ((load-path (list (directory-file-name (straight--build-dir "a"))
                           (directory-file-name (straight--build-dir "b"))
                           (directory-file-name (straight--build-dir "kept"))))
          (Info-directory-list (list (straight--build-dir "a")
                                     (straight--build-dir "b")
                                     (straight--build-dir "kept")))
          saved)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                ((symbol-function 'straight--save-build-cache)
                 (lambda () (setq saved t)))
                ((symbol-function 'straight-tools--refresh-buffers) #'ignore))
        (straight-tools--delete-plan '("a" "b") "a"))
      (should saved)
      (should-not (gethash "a" straight--build-cache))
      (should-not (gethash "b" straight--build-cache))
      (should (gethash "kept" straight--build-cache))
      (should-not (gethash "a" straight-tools--direct-packages))
      (should (= (length load-path) 1))
      (should (equal Info-directory-list (list (straight--build-dir "kept"))))
      (should (gethash "kept-repo" straight--repo-cache))
      (should-not (gethash "a-repo" straight--repo-cache))
      (should-not straight--profile-cache-valid))))

(ert-deftest straight-tools-delete-plan-can-be-cancelled ()
  (straight-tools-test--with-packages '(("a" nil "a-repo")) '("a")
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
      (should-error (straight-tools--delete-plan '("a") "a") :type 'user-error))
    (should (gethash "a" straight--build-cache))))

(ert-deftest straight-tools-tree-marks-direct-and-dependency-packages ()
  (straight-tools-test--with-packages
      '(("a" ("b") "a-repo") ("b" nil "b-repo")) '("a")
    (with-temp-buffer
      (straight-tools--insert-tree '("a") (straight-tools--active-packages))
      (should (string-match-p "a  \\[direct\\]" (buffer-string)))
      (should (string-match-p "b  \\[dependency\\]" (buffer-string)))
      (goto-char (point-min))
      (should (equal (get-text-property (point) 'straight-tools-package) "a"))
      (should (eq (get-text-property (point) 'face) 'straight-tools-direct))
      (should-not (get-text-property (point) 'mouse-face))
      (should-not (get-text-property (point) 'help-echo))
      (goto-char (point-min))
      (search-forward "b  [dependency]")
      (should (eq (get-text-property (match-beginning 0) 'face)
                  'straight-tools-dependency)))))

(ert-deftest straight-tools-direct-dependency-has-distinct-face ()
  (straight-tools-test--with-packages
      '(("a" ("b") "a-repo") ("b" nil "b-repo")) '("a" "b")
    (let ((active (straight-tools--active-packages)))
      (should (eq (straight-tools--category "b" active) 'direct-dependency))
      (should (eq (straight-tools--category-face 'direct-dependency)
                  'straight-tools-direct-dependency))
      (with-temp-buffer
        (straight-tools--insert-tree '("a") active)
        (should (string-match-p "b  \\[direct\\+dep\\]" (buffer-string)))))))

(ert-deftest straight-tools-built-in-is-a-separate-qualifier ()
  (straight-tools-test--with-packages
      '(("a" ("b") "a-repo") ("b" nil "b-repo")) '("a" "b")
    (let ((active (straight-tools--active-packages)))
      (remhash "b" straight--build-cache)
      (cl-letf (((symbol-function 'straight--package-built-in-p)
                 (lambda (package) (eq package 'b))))
        (should (equal (straight-tools--status "b" active) "direct+dep"))
        (should (equal (straight-tools--qualifier "b" active) "built-in")))
      (should-not (straight-tools--qualifier "a" active)))))

(ert-deftest straight-tools-fold-current-expand-all-and-collapse-all ()
  (straight-tools-test--with-packages
      '(("a" ("b") "a-repo")
        ("b" ("c") "b-repo")
        ("c" nil "c-repo"))
      '("a")
    (should-not (commandp 'straight-tools-expand-all))
    (should-not (commandp 'straight-tools-collapse-all))
    (should (commandp 'straight-tools-cycle-all))
    (with-temp-buffer
      (straight-tools-mode)
      (straight-tools--render)
      (should-not (string-match-p "▾" (buffer-string)))
      (goto-char (point-min))
      (search-forward "a  [direct]")
      (straight-tools-cycle)
      (should (string-match-p "a  \\[direct\\] …" (buffer-string)))
      (should-not (string-match-p "▸" (buffer-string)))
      (should-not (string-match-p "b  \\[dependency\\]" (buffer-string)))
      (straight-tools-expand-all)
      (should (string-match-p "b  \\[dependency\\]" (buffer-string)))
      (should (string-match-p "c  \\[dependency\\]" (buffer-string)))
      (straight-tools-collapse-all)
      (should (string-match-p "a  \\[direct\\]" (buffer-string)))
      (should-not (string-match-p "b  \\[dependency\\]" (buffer-string))))))

(ert-deftest straight-tools-collapsed-owner-keeps-duplicate-folded ()
  (straight-tools-test--with-packages
      '(("a" ("b") "a-repo")
        ("b" ("c") "b-repo")
        ("c" nil "c-repo"))
      '("a" "b")
    (with-temp-buffer
      (straight-tools-mode)
      (straight-tools--render)
      (goto-char (point-min))
      (search-forward "a  [direct]")
      (straight-tools-cycle)
      (should (string-match-p
               "b  \\[direct\\+dep\\]  \\[shown elsewhere\\]"
               (buffer-string)))
      (should-not (string-match-p "c  \\[dependency\\]" (buffer-string))))))

(ert-deftest straight-tools-registers-self-only-when-managed-by-straight ()
  (straight-tools-test--with-packages
      '(("straight-tools" nil "straight-tools")) nil
    (straight-tools--register-self-if-managed)
    (should (gethash "straight-tools" straight-tools--direct-packages))
    (should-not (member "straight-tools" (straight-tools--orphans))))
  (straight-tools-test--with-packages
      '(("other" nil "other")) nil
    (straight-tools--register-self-if-managed)
    (should-not (gethash "straight-tools" straight-tools--direct-packages))))

(ert-deftest straight-tools-supports-plist-dependency-cache-format ()
  (straight-tools-test--with-packages
      '(("magit" (:version "4.7.2"
                  :dependencies (("emacs" . "28.1")
                                 ("compat" . "31.1")
                                 (transient . "0.13")))
         "magit")
        ("compat" (:version "31.1" :dependencies (("emacs" . "24.4"))) "compat")
        ("transient" (:version "0.13" :dependencies nil) "transient"))
      '("magit")
    (should (equal (straight-tools--dependencies "magit") '("compat" "transient")))
    (should (equal (straight-tools--dependencies "compat") nil))
    (should (equal (straight-tools--dependents "compat") '("magit")))
    (should (equal (straight-tools--dependents "transient") '("magit")))
    (should (equal (straight-tools--deletion-plan "magit" t)
                   '("compat" "magit" "transient")))))

(provide 'straight-tools-test)

;;; straight-tools-test.el ends here
