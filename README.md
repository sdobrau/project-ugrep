# project-ugrep

Project-scoped regexp search for Emacs backed by `ugrep --index` and
`ugrep-indexer`.

The indexer stores hidden `._UG#_Store` files in project directories.

## Requirements

- Emacs 31.1 or newer (uses `xref--parse-hits` and `xref--sort-hits`,
  added in Emacs 31.1)
- `ugrep`
- `ugrep-indexer`

## Commands

- `M-x project-ugrep` (`C-x p u`) — search the current project and show xrefs
- `M-x project-ugrep-index` (`C-x p i`) — incrementally update the index
- `C-u C-x p i` — force a full reindex
- `M-x project-ugrep-deindex` (`C-x p I`) — remove the project’s index files

Search and indexer arguments are configurable via `project-ugrep-args` and
`project-ugrep-indexer-args`.

## Tests

```sh
emacs -Q --batch -L . \
  -l project-ugrep-test.el -f ert-run-tests-batch-and-exit
```
