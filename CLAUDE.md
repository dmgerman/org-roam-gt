# CLAUDE.md — org-roam-gt

## What this repo is

`org-roam-gt` is a minor mode that extends org-roam via Emacs advice.
It does **not** patch org-roam source files.

## Key files

| File | Role |
|------|------|
| `org-roam-gt.el` | Minor mode, node display template, symlink-alias canonicalization |
| `org-roam-gt-capture.el` | New capture target types + template-body / :create-file (advice only) |
| `org-roam-gt-refile.el` | `org-roam-gt-refile`: refile to a `:target`, node-based types only, no advice |
| `org-roam-gt-transient.el` | Opt-in speed-command menu built with `transient` |
| `org-roam-gt-list.el` | `org-roam-gt-list`: read-only `*Org Roam Nodes*` buffer (column/filter registries, no advice on org-roam). Required by `org-roam-gt.el`, so it is always loaded — its bookmark handler must exist for saved views to jump |
| `org-roam-gt-bookmark.el` | Bookmarks that record a node's ID and offset instead of a file position (no advice). Required by `org-roam-gt.el` so `org-roam-gt-bookmark-jump` exists even with the mode off |
| `tests/test-org-roam-gt-bookmark.el` | Buttercup test suite (node bookmarks; real temp org-roam directory and database) |
| `tests/test-org-roam-gt-capture.el` | Buttercup test suite (capture) |
| `tests/test-org-roam-gt-refile.el` | Buttercup test suite (refile) |
| `tests/test-org-roam-gt-canonicalize.el` | Buttercup test suite (symlink aliases; builds real symlink trees) |
| `tests/test-org-roam-gt-citations.el` | Buttercup test suite (citation scan; compared against org's own parse) |
| `tests/test-org-roam-gt-list.el` | Buttercup test suite (node list; nodes built in-process, no live database) |
| `tests/test-helper.el` | Load-path setup for batch testing |
| `Makefile` | `make`, `make test`, `make lint`, `make checkdoc`, `make check-declare`, `make check`, `make info`, `make clean` |
| `org-roam-gt.info`, `dir` | Info manual generated from `readme.org` via `make info` (committed artifacts consumed by ELPA activation) |
| `LICENSE` | GPL-3.0-or-later |
| `melpa/` | MELPA recipe (`org-roam-gt`) and submission instructions |
| `.github/workflows/package-lint.yml` | CI: lint + checkdoc + check-declare + test on Emacs 30.1, 31.1, snapshot (snapshot allow-failure) |
| `readme.org` | User-facing documentation |
| `ai/for-claude.md` | Full technical reference |

## Rules

- **Never commit or push** — commits and pushes are made by the user explicitly, when they ask for it.
- **Never edit `.el` files directly** if a `.org` source file exists for them.
  This repo's `.el` files are standalone (no tangling), so editing `.el` is fine.
- **Never commit** — commits are made by the user explicitly.
- The user's capture templates live in
  `~/.emacs.d/dmg-org-roam-helpers.org` (not in this repo).

## Architecture in one paragraph

`org-roam-gt-capture.el` installs seven pieces of advice on org-roam capture
internals. `:around` on `org-roam-capture--setup-target-location` intercepts
six new `:target` types (`nodefunc`, `nodefunc+headline`, `node+headline`,
`node+olp`, `node+olp+datetree`, `nodefunc+olp+datetree`) and delegates
everything else to the original. `:before` on the same function enforces the
`:create-file yes/no` template property and prompts for a node when a file*
target's path expansion needs one. `:filter-args` on
`org-roam-capture--fill-template` resolves `(file "PATH")` template bodies to
file contents. `:around` on `org-roam-capture--adjust-point-for-capture-type`
corrects an upstream double-advance for plain templates positioned at a heading
(see `ai/org-roam_bug_org-roam-capture--adjust-point-for-capture-type.org`).
`:around` on `org-roam-capture` (the interactive entry) skips upstream's
up-front `org-roam-node-read` — templates that need a node prompt only when
the target is set up, matching the intent of the pre-reset fork. `:filter-args`
on `org-roam-capture-` gives the same deferral to third-party callers that
invoke it with no `:node`, by injecting the same stub node rather than
prompting. `:around` on `org-roam-capture--prepare-buffer` errors when
`org-roam-capture-preface-hook` returned non-nil and thereby skipped
`--setup-target-location`, which would silently discard our target types and
`:create-file`. Templates
live in the standard `org-roam-capture-templates` variable unchanged.

`org-roam-gt.el` also installs three pieces of advice giving each file one
path: `:filter-return` on `org-roam-list-files` collapses symlink aliases, and
`:filter-args` on `org-roam-db-update-file` canonicalizes its file argument,
and `:around` on `org-roam-db-clear-file` does the same unless the path has
rows of its own. Both directions are needed — fixing only the
listing lets a save through an alias path reintroduce the duplicate. A stale
alias row must be cleared as it is (then the canonical file re-indexed):
canonicalizing it deletes the canonical rows and nodes on every other sync. The
canonical path is the physical one when it is inside `org-roam-directory`,
otherwise the in-tree path is kept (rewriting would push the file out of scope).

`org-roam-gt.el` also wraps `rename-file` and `delete-directory` (`:around`,
gated by `org-roam-gt-track-directory-operations`) so a directory move or
removal updates the database: org-roam's own advice only ever sees one file,
and `delete-directory` carries none. Both must be `:around` rather than
`:after` — the rows recorded under a directory can only be read while it still
exists. `org-roam-gt--deleting-directory` keeps the recursive descent of
`delete-directory` from re-querying per subdirectory.

`org-roam-gt.el` also replaces the citation walk (`:around` on
`org-roam-db-map-citations`, gated by `org-roam-gt-scan-citations`) with a
regexp scan, and suppresses the `org-element-parse-buffer` that
`org-roam-db-update-file` runs to feed it (`:around` on both
`org-element-parse-buffer` and `org-roam-db-update-file`, coordinated through
`org-roam-gt--suppress-element-parse`). The three advices are one unit:
skipping the parse without replacing the walk reports no citations. When
scanning, read match data before calling `org-element-context` — it runs its
own searches and clobbers it, which is how the scan loop once failed to
terminate.

`org-roam-gt-list.el` installs no advice on org-roam at all — it only reads
`org-roam-node-list`. It installs three advices on `tabulated-list`, all
`:after` and guarded by `derived-mode-p`. One is on `tabulated-list-sort`,
because sorting by clicking a column header never passes through a command
of the mode and is otherwise unobservable for state persistence. The other
two, on `tabulated-list-print` and `tabulated-list-init-header`, rescale the
`:align-to` column stops to the buffer's `text-scale-mode` factor (also run
from a buffer-local `text-scale-mode-hook`): the stops count unscaled frame
columns, so without this the columns drift apart when the text is scaled.
The mode installs them (not the file at load time, which melpazoid flags),
and `org-roam-gt-list-unload-function` removes them. Columns and filters are each a
plain alist registry (`org-roam-gt-list-column-alist`,
`org-roam-gt-list-filter-alist`); `org-roam-gt-list-columns` selects a subset
of the column registry *and* its left-to-right order, so showing, hiding, and
reordering are one mechanism rather than three. The node list is read once per
revert into a buffer-local cache — sorting, filtering, and column changes
redraw from it, so only `g` pays for a table scan. Rows are re-found by node
id after a redraw, since `org-roam-node-list` builds fresh structs every read
and no struct identity survives.

`org-roam-gt-bookmark.el` installs no advice: it sets a buffer-local
`bookmark-make-record-function` in Org buffers (via `org-mode-hook` at
depth 90, so a record function another package installs there runs
first). Outside a node or outside an org-roam file it calls the function
it displaced (`org-roam-gt-bookmark--fallback`). The record stores the
node's `id` and `offset` but no `filename` or `position`; the file is
always found from the ID (database, then `org-id-locations`). The type
shown in bookmark lists comes from the standard `bookmark-handler-type`
symbol property. The jump re-finds the node start from the buffer text
(`org-find-entry-with-id`), never from the database's `point`, so unsaved
edits are honoured, and runs `bookmark-default-handler` narrowed to the
node so context relocation cannot land in a neighbouring node.

What each node-based target means *inside* the destination node lives in
`org-roam-gt-capture-target-validate` and `org-roam-gt-capture-target-navigate`
(`org-roam-gt-capture.el`), which take no capture state; capture and
`org-roam-gt-refile.el` both build on them, so a target type is implemented
once. Resolving *which* node is meant stays with each caller: capture reads
`org-roam-capture--node` and the template plist, refile takes `:node` and
`:filter-fn` arguments.

## Running tests and checks

```sh
make               # byte-compile (default)
make test          # buttercup suite
make lint          # package-lint
make checkdoc      # checkdoc (errors on any warning)
make check-declare # verify declare-function arguments
make check         # compile + lint + checkdoc + check-declare
make clean         # remove *.elc
```

Every target bootstraps its dependencies into a project-local `.elpa/` on
first use — the user's package directory is never touched.

## Test environment

Tests run against **whichever org the current Emacs bundles** (plus
`.elpa/` deps).  `tests/test-helper.el` deliberately does NOT add
`~/.emacs.d/modules/org-mode/lisp` to `load-path`, even when that
directory exists — silently preferring a developer's local org
checkout over the bundled version once masked seven bundled-org bugs
from local test runs while CI hit every one of them.

Every test run prints an `emacs X.Y / org A.B.C` banner up front so
environment drift is visible at a glance.  Before pushing, run
`make check-ci` to force the same Emacs the GitHub Actions matrix
pins (defaults to `emacs-plus@30`).

See `ai/for-claude.md` for the full technical reference including all target
type semantics, helper functions, and current template list.
