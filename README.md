# straight-tools

An independent helper package for [straight.el](https://github.com/radian-software/straight.el).

Features:

- Show the complete dependency forest or the tree of a single package.
- Distinguish direct packages, dependencies, packages which are both direct and dependencies, unused packages, and built-in packages.
- Delete only the selected package, or also delete dependencies which are no longer needed.
- Delete all historical packages which are unreachable from the current direct declarations.
- Preserve dependencies and Git repositories shared with retained packages.
- Fold individual subtrees or expand/collapse the whole tree.
- Display every deletion plan and ask for confirmation before changing files.

## Installation

straight.el does not record whether a package was requested directly by your configuration or recursively installed as a dependency of another package. `straight-tools` tracks the dynamic nesting of `straight-use-package` calls, so it **must be loaded after the `straight.el` bootstrap and before all other package declarations**.

### With `straight.el` (recommended)

Place this right after bootstrapping `straight.el`, before `use-package` and any other package declarations:

```elisp
(straight-use-package
 '(straight-tools :type git :host github :repo "ringawho/straight-tools"))
(require 'straight-tools)
```

Or, if you prefer declaring it with `use-package` right after installing `use-package`, be sure to pass `:demand t` (so tracking starts immediately) and register any package requested before it:

```elisp
(use-package straight-tools
  :straight (:host github :repo "ringawho/straight-tools")
  :demand t
  :config
  (straight-tools-register-direct 'use-package))
```

When installed through `straight.el`, `straight-tools` automatically registers itself as a direct package so `straight-tools-delete-unused` will not mark it as unused.

### Manual / local `load-path`

Clone this repository anywhere and load it right after the `straight.el` bootstrap:

```elisp
(add-to-list 'load-path "/path/to/straight-tools")
(require 'straight-tools)
```

Restart Emacs after installation so that all declarations are recorded during startup. If any packages were loaded before `straight-tools`, you can also mark them manually:

```elisp
(straight-tools-register-direct 'magit)
```

This package never modifies your init files automatically.

## Dependency browser

```text
M-x straight-tools-dependency-tree
```

Use `C-u M-x straight-tools-dependency-tree` to focus on one package.

Example:

```text
Direct packages  2
  magit  [direct]
      compat  [dependency]
          seq  [dependency]
      magit-section  [direct+dep] …
  old-package  [direct]

Unused / historical packages  1
  unused-package  [unused] …
```

Expanded subtrees have no marker; collapsed subtrees show only `…`. Shared subtrees are expanded only at their first location; later occurrences show `[shown elsewhere]`. Cycles show `[cycle]`.

A package labelled `direct+dep` has its own face, `straight-tools-direct-dependency`, so it remains distinguishable from packages which are only direct or only dependencies.

### Keys

| Key | Action |
| --- | --- |
| `RET` / `o` | Focus on the package at point |
| `TAB` | Expand or collapse the dependency subtree at point |
| `S-TAB` | Expand all if anything is collapsed; otherwise collapse all |
| `d` | Delete only the package at point |
| `D` | Delete the package and dependencies which become orphaned |
| `U` | Delete all unused/historical packages |
| `g` | Refresh while preserving folding state |
| `q` | Close the window |

Folding state is tracked by node path. This means that two occurrences of a package in different branches can be folded independently. Refreshing the browser preserves its folding state.

### Standalone commands

```text
M-x straight-tools-delete-package
M-x straight-tools-delete-package-and-unused-dependencies
M-x straight-tools-delete-unused
```

## Appearance

The browser uses separate faces for package categories, tree branches, titles, keys, and notes.

All category faces inherit standard theme faces instead of using fixed RGB colors, so they work with both light and dark themes. Customize them with:

```text
M-x customize-group RET straight-tools RET
```

Useful faces include:

- `straight-tools-direct`
- `straight-tools-direct-dependency`
- `straight-tools-dependency`
- `straight-tools-unused`
- `straight-tools-builtin`
- `straight-tools-title`
- `straight-tools-key`

## Deletion rules

- **Delete package only:** remove its build directory and caches. Remove its repository only when no other known package uses it.
- **Delete with orphaned dependencies:** traverse all recursive dependencies, but preserve:
  - other directly declared packages;
  - packages still required by any retained package;
  - repositories shared with retained packages;
  - straight itself and all recipe repositories.
- **Delete unused:** remove every cached package which is unreachable from the direct declarations recorded during the current startup.

Every deletion requires confirmation and uses `delete-directory` in trash mode. Lisp code already loaded in the current session is not forcefully unloaded, so restart Emacs after deletion.

Deleting files does not edit the configuration. If a corresponding `use-package` or `straight-use-package` declaration remains, straight will reinstall that package on the next startup. The confirmation prompt warns about this for direct packages.

## Development and tests

Run the ERT test suite with a checkout of `straight.el` on `load-path`:

```sh
emacs -Q --batch \
  -L /path/to/straight.el \
  -L . -l straight -l straight-tools \
  -l test/straight-tools-test.el \
  -f ert-run-tests-batch-and-exit
```

The test fixtures use isolated in-memory caches and do not touch installed packages.
