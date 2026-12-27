;;; straight-tools.el --- Dependency trees and cleanup for straight.el -*- lexical-binding: t; -*-

;; Author: ring
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: tools, packages

;;; Commentary:

;; Load this package after straight.el and before any use-package or
;; straight-use-package declarations.  It records top-level package requests,
;; displays their dependency trees, and removes packages without deleting
;; dependencies or repositories which are still shared by retained packages.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'straight)

(defgroup straight-tools nil
  "Inspect and remove packages installed by straight.el."
  :group 'straight)

(defcustom straight-tools-hide-system-packages t
  "Whether to hide straight itself and its recipe repositories in trees."
  :type 'boolean
  :group 'straight-tools)

;; Inherit standard faces instead of hard-coding colors, so the tree remains
;; readable in light, dark, and user-customized themes.
(defface straight-tools-title
  '((t :inherit font-lock-keyword-face :weight bold :height 1.2))
  "Face for the dependency browser title."
  :group 'straight-tools)

(defface straight-tools-section
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for section headings."
  :group 'straight-tools)

(defface straight-tools-direct
  '((t :inherit font-lock-string-face :weight bold))
  "Face for directly requested packages."
  :group 'straight-tools)

(defface straight-tools-direct-dependency
  '((t :inherit font-lock-variable-name-face :weight bold))
  "Face for direct packages which are also dependencies."
  :group 'straight-tools)

(defface straight-tools-dependency
  '((t :inherit font-lock-function-name-face))
  "Face for packages installed as dependencies."
  :group 'straight-tools)

(defface straight-tools-unused
  '((t :inherit font-lock-warning-face :weight bold))
  "Face for unreachable and historical packages."
  :group 'straight-tools)

(defface straight-tools-builtin
  '((t :inherit font-lock-type-face))
  "Face for packages built into Emacs."
  :group 'straight-tools)

(defface straight-tools-missing
  '((t :inherit error :weight bold))
  "Face for packages which are not installed."
  :group 'straight-tools)

(defface straight-tools-system
  '((t :inherit shadow))
  "Face for straight and recipe repositories."
  :group 'straight-tools)

(defface straight-tools-tree
  '((t :inherit shadow))
  "Face for tree branches and separators."
  :group 'straight-tools)

(defface straight-tools-help
  '((t :inherit shadow))
  "Face for secondary explanatory text."
  :group 'straight-tools)

(defface straight-tools-key
  '((t :inherit font-lock-constant-face :weight bold))
  "Face for keyboard shortcuts."
  :group 'straight-tools)

(defface straight-tools-note
  '((t :inherit font-lock-comment-face :slant italic))
  "Face for notes and repeated subtrees."
  :group 'straight-tools)

(defvar straight-tools--direct-packages (make-hash-table :test #'equal)
  "Top-level packages requested during the current Emacs session.")

(defvar straight-tools--request-depth 0
  "Dynamic nesting depth of `straight-use-package' calls.")

(defvar-local straight-tools--root nil
  "If non-nil, only show this package in the current tree buffer.")

(defvar-local straight-tools--collapsed nil
  "Hash table of collapsed node paths in the current tree buffer.")

(defvar-local straight-tools--foldable-nodes nil
  "Foldable node paths from the most recent rendering.")

(defun straight-tools--package-name (recipe)
  "Return the package name in a MELPA-style RECIPE.
RECIPE can also be a package name string or symbol."
  (cond
   ((stringp recipe) recipe)
   ((listp recipe) (symbol-name (car recipe)))
   ((symbolp recipe) (symbol-name recipe))
   (t (error "Invalid straight package or recipe: %S" recipe))))

(defun straight-tools--track-direct (fn recipe &rest args)
  "Record an outermost RECIPE as direct, then call FN with ARGS.
Do not use straight's CAUSE argument for this distinction: recursive autoload
activation of an already-built dependency can also have a nil CAUSE."
  (let ((top-level (zerop straight-tools--request-depth))
        (straight-tools--request-depth (1+ straight-tools--request-depth)))
    (when top-level
      (puthash (straight-tools--package-name recipe) t
               straight-tools--direct-packages))
    (apply fn recipe args)))

;;;###autoload
(define-minor-mode straight-tools-tracking-mode
  "Track top-level straight package requests and recursive dependencies."
  :global t
  :group 'straight-tools
  (if straight-tools-tracking-mode
      (advice-add 'straight-use-package :around #'straight-tools--track-direct)
    (advice-remove 'straight-use-package #'straight-tools--track-direct)))

;;;###autoload
(defun straight-tools-register-direct (package)
  "Manually mark PACKAGE as directly requested in this session.
Normally this is unnecessary because `straight-tools-tracking-mode' records
package declarations automatically."
  (puthash (straight-tools--package-name package) t
           straight-tools--direct-packages))

(defun straight-tools--ensure-cache ()
  "Make straight's build cache available without modifying it."
  (unless (hash-table-p straight--build-cache)
    (straight--make-build-cache-available :nosave t)))

(defun straight-tools--recipe (package)
  "Return the cached recipe for PACKAGE."
  (or (nth 2 (gethash package straight--build-cache))
      (gethash package straight--recipe-cache)))

(defun straight-tools--extract-dependencies (data)
  "Extract normalized dependency package names from build cache DATA.
Supports both current straight.el plists (`:dependencies' alist) and legacy
dependency name lists."
  (let* ((raw (nth 1 data))
         (entries (if (and (listp raw) (keywordp (car raw)))
                      (plist-get raw :dependencies)
                    raw))
         (result nil))
    (dolist (entry entries)
      (let* ((item (if (consp entry) (car entry) entry))
             (name (cond
                    ((stringp item) item)
                    ((symbolp item) (symbol-name item)))))
        (when name
          (cl-pushnew name result :test #'equal))))
    result))

(defun straight-tools--dependencies (package)
  "Return PACKAGE's sorted, non-pseudo direct dependencies."
  (let ((pseudo (mapcar #'symbol-name straight-built-in-pseudo-packages)))
    (sort (cl-remove-if
           (lambda (dependency) (member dependency pseudo))
           (straight-tools--extract-dependencies
            (gethash package straight--build-cache)))
          #'string<)))

(defun straight-tools--dependents (package)
  "Return packages which directly depend on PACKAGE."
  (let (result)
    (maphash (lambda (name data)
               (when (member package (straight-tools--extract-dependencies data))
                 (push name result)))
             straight--build-cache)
    (sort result #'string<)))

(defun straight-tools--all-packages ()
  "Return all packages in the build cache."
  (sort (hash-table-keys straight--build-cache) #'string<))

(defun straight-tools--all-known-packages ()
  "Return all packages in straight's build and recipe caches."
  (let ((packages (straight-tools--all-packages)))
    (maphash (lambda (package _) (cl-pushnew package packages :test #'equal))
             straight--recipe-cache)
    (sort packages #'string<)))

(defun straight-tools--system-package-p (package)
  "Return non-nil if PACKAGE is straight or a recipe repository."
  (or (string= package "straight")
      (member package (mapcar #'symbol-name straight-recipe-repositories))))

(defun straight-tools--closure (roots)
  "Return a hash table containing ROOTS and all their dependencies."
  (let ((seen (make-hash-table :test #'equal))
        (todo (copy-sequence roots)))
    (while todo
      (let ((package (pop todo)))
        (unless (gethash package seen)
          (puthash package t seen)
          (setq todo (append (straight-tools--dependencies package) todo)))))
    seen))

(defun straight-tools--active-packages ()
  "Return direct packages and everything reachable from them."
  (straight-tools--closure (hash-table-keys straight-tools--direct-packages)))

(defun straight-tools--orphans (&optional active)
  "Return cached packages unreachable from direct packages.
ACTIVE can be supplied to avoid recomputing the active package set.
System packages are always excluded, regardless of display settings."
  (let ((active (or active (straight-tools--active-packages))))
    (cl-remove-if
     (lambda (package)
       (or (gethash package active)
           (straight-tools--system-package-p package)))
     (straight-tools--all-packages))))

(defun straight-tools--category (package active)
  "Return the display category for PACKAGE given ACTIVE packages."
  (cond
   ((straight-tools--system-package-p package) 'system)
   ((and (gethash package straight-tools--direct-packages)
         (cl-some (lambda (parent) (gethash parent active))
                  (straight-tools--dependents package)))
    'direct-dependency)
   ((gethash package straight-tools--direct-packages) 'direct)
   ((gethash package active) 'dependency)
   ((gethash package straight--build-cache) 'unused)
   ((straight--package-built-in-p (intern package)) 'builtin)
   (t 'missing)))

(defun straight-tools--category-face (category)
  "Return the package face associated with CATEGORY."
  (pcase category
    ('direct 'straight-tools-direct)
    ('direct-dependency 'straight-tools-direct-dependency)
    ('dependency 'straight-tools-dependency)
    ('unused 'straight-tools-unused)
    ('builtin 'straight-tools-builtin)
    ('system 'straight-tools-system)
    (_ 'straight-tools-missing)))

(defun straight-tools--status (package active)
  "Return the installation role of PACKAGE given ACTIVE packages."
  (pcase (straight-tools--category package active)
    ('direct "direct")
    ('direct-dependency "direct+dep")
    ('dependency "dependency")
    ('unused "unused")
    ('builtin "built-in")
    ('system "system")
    (_ "external/missing")))

(defun straight-tools--qualifier (package active)
  "Return an independent package qualifier for PACKAGE given ACTIVE packages."
  (when (and (memq (straight-tools--category package active)
                   '(direct direct-dependency))
             (not (gethash package straight--build-cache)))
    (if (straight--package-built-in-p (intern package))
        "built-in"
      "not installed")))

(defun straight-tools--visible-package-p (package)
  "Return non-nil when PACKAGE belongs in the dependency tree."
  (not (and straight-tools-hide-system-packages
            (straight-tools--system-package-p package))))

(defun straight-tools--direct-roots ()
  "Return visible top-level packages."
  (sort (cl-remove-if-not #'straight-tools--visible-package-p
                          (hash-table-keys straight-tools--direct-packages))
        #'string<))

(defun straight-tools--orphan-roots (orphans)
  "Return roots for ORPHANS, including a fallback for dependency cycles."
  (let ((set (make-hash-table :test #'equal)))
    (dolist (package orphans)
      (puthash package t set))
    (let ((roots (cl-remove-if
                  (lambda (package)
                    (cl-some (lambda (parent) (gethash parent set))
                             (straight-tools--dependents package)))
                  orphans)))
      ;; Every node in a cycle otherwise has a parent and no root would show.
      (when roots
        (let ((reachable (straight-tools--closure roots)))
          (dolist (package orphans)
            (unless (gethash package reachable)
              (push package roots)))))
      (when (and (null roots) orphans)
        (setq roots (list (car orphans))))
      (sort (delete-dups roots) #'string<))))

(defun straight-tools--insert-tree (roots active)
  "Insert dependency trees for ROOTS using ACTIVE for status labels."
  (unless (hash-table-p straight-tools--collapsed)
    (setq straight-tools--collapsed (make-hash-table :test #'equal)))
  (let ((expanded (make-hash-table :test #'equal)))
    (cl-labels
        ((walk (package prefix child-prefix path)
           (let* ((start (point))
                  (node-id (reverse (cons package path)))
                  (already-expanded (gethash package expanded))
                  (cycle (member package path))
                  (dependencies
                   (cl-remove-if-not #'straight-tools--visible-package-p
                                     (straight-tools--dependencies package)))
                  (foldable (and dependencies (not already-expanded) (not cycle)))
                  (collapsed (and foldable
                                  (gethash node-id straight-tools--collapsed)))
                  (category (straight-tools--category package active))
                  (face (straight-tools--category-face category))
                  (qualifier (straight-tools--qualifier package active)))
             (when foldable
               (push node-id straight-tools--foldable-nodes))
             (insert (propertize prefix 'face 'straight-tools-tree)
                     (propertize package 'face face)
                     "  "
                     (propertize
                      (format "[%s]" (straight-tools--status package active))
                      'face face))
             (when qualifier
               (insert " "
                       (propertize (format "[%s]" qualifier)
                                   'face (if (equal qualifier "built-in")
                                             'straight-tools-builtin
                                           'straight-tools-missing))))
             (when cycle
               (insert "  " (propertize "[cycle]" 'face 'straight-tools-unused)))
             (when already-expanded
               (insert "  "
                       (propertize "[shown elsewhere]" 'face 'straight-tools-note)))
             (when collapsed
               (insert " " (propertize "…" 'face 'straight-tools-note)))
             (add-text-properties
              start (point)
              (list 'straight-tools-package package
                    'straight-tools-node-id node-id
                    'straight-tools-foldable foldable))
             (insert "\n")
             ;; Keep the first occurrence as the subtree owner even while it
             ;; is collapsed.  Reserve the whole hidden subtree as well, or a
             ;; hidden child could unexpectedly expand at another location.
             (when foldable
               (if collapsed
                   (maphash (lambda (hidden-package _)
                              (puthash hidden-package t expanded))
                            (straight-tools--closure (list package)))
                 (puthash package t expanded)
                 (cl-loop for tail on dependencies
                          for dependency = (car tail)
                          for last = (null (cdr tail))
                          do (walk dependency
                                   (concat child-prefix (if last "└── " "├── "))
                                   (concat child-prefix (if last "    " "│   "))
                                   (cons package path))))))))
      (if (null roots)
          (insert (propertize "  (none)\n" 'face 'straight-tools-help))
        (dolist (root roots)
          (walk root "" "" nil))))))

(defun straight-tools--key-label (key)
  "Return KEY as a bracketed, fixed-width, highlighted label."
  (let ((label (format "[%s]" key)))
    (concat (propertize label 'face 'straight-tools-key)
            (make-string (max 1 (- 9 (length label))) ?\s))))

(defun straight-tools--insert-key-row (left-key left-action right-key right-action)
  "Insert one aligned row of key help.
LEFT-KEY and RIGHT-KEY describe LEFT-ACTION and RIGHT-ACTION respectively."
  (insert "  "
          (straight-tools--key-label left-key)
          (format "%-24s" left-action)
          (straight-tools--key-label right-key)
          right-action
          "\n"))

(defun straight-tools--render ()
  "Render the current dependency-tree buffer."
  (straight-tools--ensure-cache)
  (unless (hash-table-p straight-tools--collapsed)
    (setq straight-tools--collapsed (make-hash-table :test #'equal)))
  (setq straight-tools--foldable-nodes nil)
  (let* ((inhibit-read-only t)
         (old-line (line-number-at-pos))
         (active (straight-tools--active-packages))
         (direct (straight-tools--direct-roots))
         (orphans (and (not straight-tools--root)
                       (straight-tools--orphans active))))
    (erase-buffer)
    (insert (propertize "Straight" 'face 'straight-tools-title)
            (propertize "  /  Package Dependencies\n" 'face 'straight-tools-section)
            (propertize (make-string 78 ?─) 'face 'straight-tools-tree)
            "\n")
    (straight-tools--insert-key-row
     "RET/o" "Focus package" "TAB" "Toggle subtree")
    (straight-tools--insert-key-row
     "S-TAB" "Toggle all subtrees" "g" "Refresh")
    (straight-tools--insert-key-row
     "d" "Delete package" "D" "Delete with orphan deps")
    (straight-tools--insert-key-row
     "U" "Delete unused" "q" "Quit")
    (insert "\n  "
            (propertize "[direct]" 'face 'straight-tools-direct) "  "
            (propertize "[direct+dep]" 'face 'straight-tools-direct-dependency)
            "  "
            (propertize "[dependency]" 'face 'straight-tools-dependency) "  "
            (propertize "[unused]" 'face 'straight-tools-unused) "  "
            (propertize "[built-in]" 'face 'straight-tools-builtin)
            "\n"
            (propertize
             "  Shared subtrees expand once. Every deletion requires confirmation.\n"
             'face 'straight-tools-help))
    (if straight-tools--root
        (progn
          (insert "\n"
                  (propertize
                   (format "◆ %s" straight-tools--root)
                   'face (straight-tools--category-face
                          (straight-tools--category straight-tools--root active)))
                  "\n\n")
          (straight-tools--insert-tree (list straight-tools--root) active))
      (insert "\n"
              (propertize "● Direct packages" 'face 'straight-tools-direct)
              (propertize (format "  %d" (length direct))
                          'face 'straight-tools-help)
              "\n\n")
      (straight-tools--insert-tree direct active)
      (insert "\n"
              (propertize "● Unused / historical packages"
                          'face 'straight-tools-unused)
              (propertize (format "  %d" (length orphans))
                          'face 'straight-tools-help)
              "\n\n")
      (straight-tools--insert-tree
       (straight-tools--orphan-roots orphans) active))
    (goto-char (point-min))
    (forward-line (1- old-line))
    (set-buffer-modified-p nil)))

(defun straight-tools--assert-tree-buffer ()
  "Signal an error unless the current buffer is a dependency tree."
  (unless (derived-mode-p 'straight-tools-mode)
    (user-error "Not in a straight dependency tree")))

(defun straight-tools--restore-node (node-id)
  "Move point to NODE-ID when it is still visible."
  (goto-char (point-min))
  (let (found)
    (while (and (not found) (not (eobp)))
      (if (equal (get-text-property (line-beginning-position)
                                    'straight-tools-node-id)
                 node-id)
          (setq found t)
        (forward-line 1)))
    found))

(defun straight-tools--rerender-after-fold ()
  "Render the tree again while preserving the selected node when possible."
  (let ((node-id (get-text-property (line-beginning-position)
                                    'straight-tools-node-id)))
    (straight-tools--render)
    (when node-id
      (straight-tools--restore-node node-id))))

(defun straight-tools-cycle ()
  "Toggle the dependency subtree at point."
  (interactive)
  (straight-tools--assert-tree-buffer)
  (let ((node-id (get-text-property (line-beginning-position)
                                    'straight-tools-node-id)))
    (unless (get-text-property (line-beginning-position)
                               'straight-tools-foldable)
      (user-error "No expandable dependency subtree at point"))
    (if (gethash node-id straight-tools--collapsed)
        (remhash node-id straight-tools--collapsed)
      (puthash node-id t straight-tools--collapsed))
    (straight-tools--rerender-after-fold)))

(defun straight-tools-expand-all ()
  "Expand every dependency subtree in the current buffer."
  (straight-tools--assert-tree-buffer)
  (clrhash straight-tools--collapsed)
  (straight-tools--rerender-after-fold))

(defun straight-tools-collapse-all ()
  "Collapse every dependency subtree in the current buffer."
  (straight-tools--assert-tree-buffer)
  (dolist (node-id straight-tools--foldable-nodes)
    (puthash node-id t straight-tools--collapsed))
  (straight-tools--rerender-after-fold))

(defun straight-tools-cycle-all ()
  "Expand all subtrees if any are collapsed; otherwise collapse all."
  (interactive)
  (straight-tools--assert-tree-buffer)
  (if (> (hash-table-count straight-tools--collapsed) 0)
      (straight-tools-expand-all)
    (straight-tools-collapse-all)))

(defun straight-tools--refresh-buffers ()
  "Refresh all straight-tools tree buffers."
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (derived-mode-p 'straight-tools-mode)
          (straight-tools--render))))))

(defvar straight-tools-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'straight-tools-show-package)
    (define-key map (kbd "o") #'straight-tools-show-package)
    (define-key map (kbd "TAB") #'straight-tools-cycle)
    (define-key map (kbd "<backtab>") #'straight-tools-cycle-all)
    (define-key map (kbd "S-TAB") #'straight-tools-cycle-all)
    (define-key map (kbd "d") #'straight-tools-delete-package)
    (define-key map (kbd "D")
                #'straight-tools-delete-package-and-unused-dependencies)
    (define-key map (kbd "U") #'straight-tools-delete-unused)
    (define-key map (kbd "g") #'straight-tools-refresh)
    map)
  "Keymap for `straight-tools-mode'.")

(define-derived-mode straight-tools-mode special-mode "Straight-Tree"
  "Major mode for inspecting and removing straight.el packages."
  (setq truncate-lines t
        straight-tools--collapsed (make-hash-table :test #'equal)))

(defun straight-tools--select-package (&optional prompt)
  "Select an installed, non-system package using PROMPT."
  (straight-tools--ensure-cache)
  (let ((packages (cl-remove-if-not #'straight-tools--visible-package-p
                                    (straight-tools--all-packages))))
    (unless packages
      (user-error "No selectable straight packages"))
    (completing-read (or prompt "Package: ") packages nil t)))

;;;###autoload
(defun straight-tools-dependency-tree (&optional package)
  "Show the straight dependency forest.
With a prefix argument, prompt for one PACKAGE and show only its tree."
  (interactive (list (when current-prefix-arg
                       (straight-tools--select-package
                        "Show dependency tree of: "))))
  (straight-tools--ensure-cache)
  (setq package (and package (straight-tools--package-name package)))
  (let ((buffer (get-buffer-create
                 (if package
                     (format "*Straight Tree: %s*" package)
                   "*Straight Tree*"))))
    (with-current-buffer buffer
      (straight-tools-mode)
      (setq straight-tools--root package)
      (straight-tools--render))
    (pop-to-buffer buffer)))

;;;###autoload
(defun straight-tools-show-package (&optional package)
  "Show the dependency tree for PACKAGE or the package at point."
  (interactive (list (or (get-text-property (line-beginning-position)
                                           'straight-tools-package)
                         (straight-tools--select-package
                          "Show dependency tree of: "))))
  (straight-tools-dependency-tree package))

(defun straight-tools-refresh ()
  "Refresh the current dependency tree."
  (interactive)
  (straight-tools--assert-tree-buffer)
  (straight-tools--render))

(defun straight-tools--deletion-plan (root recursive)
  "Return packages to delete for ROOT.
When RECURSIVE is non-nil, include dependencies which are neither direct nor
needed by a package outside the proposed deletion set."
  (if (not recursive)
      (list root)
    (let ((closure (straight-tools--closure (list root)))
          (plan (make-hash-table :test #'equal)))
      (maphash (lambda (package _)
                 (when (and (gethash package straight--build-cache)
                            (not (straight-tools--system-package-p package)))
                   (puthash package t plan)))
               closure)
      ;; Iterate to a fixed point: retaining one dependency can also retain
      ;; its own dependencies, regardless of hash-table traversal order.
      (let (changed)
        (cl-loop
         (setq changed nil)
         (let (keep)
           (maphash
            (lambda (package _)
              (unless (string= package root)
                (when (or (gethash package straight-tools--direct-packages)
                          (cl-some
                           (lambda (parent) (not (gethash parent plan)))
                           (straight-tools--dependents package)))
                  (push package keep))))
            plan)
           (dolist (package keep)
             (remhash package plan)
             (setq changed t)))
         (unless changed
           (cl-return))))
      (sort (hash-table-keys plan) #'string<))))

(defun straight-tools--deletable-repos (plan)
  "Return an alist of (REPO . DIRECTORY) used only by packages in PLAN."
  (let ((outside (make-hash-table :test #'equal))
        (repos (make-hash-table :test #'equal)))
    (dolist (package (straight-tools--all-known-packages))
      (unless (member package plan)
        (when-let* ((repo (plist-get (straight-tools--recipe package)
                                    :local-repo)))
          (puthash repo t outside))))
    (dolist (package plan)
      (when-let* ((repo (plist-get (straight-tools--recipe package) :local-repo)))
        (unless (gethash repo outside)
          (puthash repo (cons repo (straight--repos-dir repo)) repos))))
    (sort (hash-table-values repos) (lambda (a b) (string< (car a) (car b))))))

(defun straight-tools--rebuild-repo-cache ()
  "Rebuild straight's repository cache from its remaining package recipes."
  (clrhash straight--repo-cache)
  (maphash (lambda (_package recipe)
             (when-let* ((repo (plist-get recipe :local-repo)))
               (puthash repo recipe straight--repo-cache)))
           straight--recipe-cache))

(defun straight-tools--delete-plan (plan &optional root)
  "Delete PLAN after confirmation.  ROOT is the explicitly selected package."
  (unless plan
    (user-error "No packages to delete"))
  (when straight-safe-mode
    (user-error "Deletion is disabled while straight-safe-mode is enabled"))
  (let* ((repos (straight-tools--deletable-repos plan))
         (dependents
          (sort
           (delete-dups
            (cl-mapcan
             (lambda (package)
               (cl-remove-if (lambda (parent) (member parent plan))
                             (straight-tools--dependents package)))
             plan))
           #'string<))
         (direct-warning
          (and root
               (gethash root straight-tools--direct-packages)
               (format
                (concat "\n%s is still declared directly in your configuration. "
                        "Remove its use-package/straight-use-package declaration, "
                        "or straight will reinstall it after restart.\n")
                root))))
    (unless (yes-or-no-p
             (format "Packages to delete: %s\nExclusive repositories: %s%s%s\nDelete? "
                     (mapconcat #'identity plan ", ")
                     (if repos (mapconcat #'car repos ", ") "none")
                     (if dependents
                         (format "\nWarning: retained packages still depend on them: %s\n"
                                 (mapconcat #'identity dependents ", "))
                       "")
                     (or direct-warning "")))
      (user-error "Cancelled"))
    (let ((delete-by-moving-to-trash t))
      (dolist (package plan)
        (let ((build-dir (directory-file-name (straight--build-dir package))))
          (cl-flet ((build-path-p
                     (path)
                     (and (stringp path)
                          (string= (directory-file-name path) build-dir))))
            (setq load-path (cl-remove-if #'build-path-p load-path))
            (when (boundp 'Info-directory-list)
              (setq Info-directory-list
                    (cl-remove-if #'build-path-p Info-directory-list))))
          (when (file-directory-p build-dir)
            (delete-directory build-dir 'recursive 'trash))))
      (dolist (repo repos)
        (when (file-directory-p (cdr repo))
          (delete-directory (cdr repo) 'recursive 'trash))))
    (dolist (package plan)
      (remhash package straight--build-cache)
      (remhash package straight--autoloads-cache)
      (remhash package straight--recipe-cache)
      (remhash package straight--profile-cache)
      (remhash package straight--success-cache)
      (remhash package straight-tools--direct-packages))
    (setq straight--eagerly-checked-packages
          (cl-remove-if (lambda (package) (member package plan))
                        straight--eagerly-checked-packages)
          straight--profile-cache-valid nil)
    (straight-tools--rebuild-repo-cache)
    (straight--save-build-cache)
    (straight-tools--refresh-buffers)
    (message (concat "Deleted %d packages and %d exclusive repositories. "
                     "Remove their declarations and restart Emacs.")
             (length plan) (length repos))))

(defun straight-tools--selected-or-completing-package (prompt)
  "Return the package at point, or prompt with PROMPT."
  (or (and (derived-mode-p 'straight-tools-mode)
           (get-text-property (line-beginning-position) 'straight-tools-package))
      (straight-tools--select-package prompt)))

(defun straight-tools--validate-deletion (package)
  "Normalize and validate PACKAGE for deletion."
  (setq package (straight-tools--package-name package))
  (when (straight-tools--system-package-p package)
    (user-error "Refusing to delete straight or a recipe repository: %s" package))
  (unless (gethash package straight--build-cache)
    (user-error "Package is absent from straight's build cache: %s" package))
  package)

;;;###autoload
(defun straight-tools-delete-package (&optional package)
  "Delete PACKAGE's build files, caches, and its repository when unshared.
Dependencies are not removed.  Loaded Lisp code remains active until restart."
  (interactive (list (straight-tools--selected-or-completing-package
                      "Delete package (keep dependencies): ")))
  (straight-tools--ensure-cache)
  (setq package (straight-tools--validate-deletion
                 (or package (straight-tools--select-package))))
  (straight-tools--delete-plan
   (straight-tools--deletion-plan package nil) package))

;;;###autoload
(defun straight-tools-delete-package-and-unused-dependencies (&optional package)
  "Delete PACKAGE and transitive dependencies no other package needs.
Direct packages and dependencies shared with retained packages are preserved."
  (interactive (list (straight-tools--selected-or-completing-package
                      "Delete package and unused dependencies: ")))
  (straight-tools--ensure-cache)
  (setq package (straight-tools--validate-deletion
                 (or package (straight-tools--select-package))))
  (straight-tools--delete-plan
   (straight-tools--deletion-plan package t) package))

;;;###autoload
(defun straight-tools-delete-unused ()
  "Delete all installed packages unreachable from current direct declarations."
  (interactive)
  (straight-tools--ensure-cache)
  (straight-tools--delete-plan (straight-tools--orphans)))

(defun straight-tools--register-self-if-managed ()
  "Register `straight-tools' as direct when managed by straight.el.
When loaded via `straight-use-package', tracking is not active yet during
self-installation, so registering here prevents `straight-tools-delete-unused'
from classifying this package as unused."
  (when (or (and (hash-table-p straight--build-cache)
                 (gethash "straight-tools" straight--build-cache))
            (and (hash-table-p straight--recipe-cache)
                 (gethash "straight-tools" straight--recipe-cache)))
    (straight-tools-register-direct 'straight-tools)))

;; Loading early is intentional: declarations evaluated after this point are
;; classified as direct or recursive by the advice above.
(straight-tools-tracking-mode 1)
(straight-tools--register-self-if-managed)

(provide 'straight-tools)

;;; straight-tools.el ends here
