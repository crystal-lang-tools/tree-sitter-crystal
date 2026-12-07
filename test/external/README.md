# External Crystal parse tests

`make test_external` checks the parser against pinned default-branch revisions of the 100 highest-starred public, non-fork repositories that GitHub classified as primarily Crystal at the time of selection. The manifest records the ranking and retains existing revisions when the suite expands. Normal `make test` runs independently of this suite.

```sh
make test_external
make test_external EXTERNAL_ARGS='--offline'
make test_external EXTERNAL_ARGS='--offline --repo iv-org/invidious'
```

The first run fetches missing pins into `test/external/.cache/checkouts/`. Use `--offline` to require existing checkouts. The runner parses regular tracked `.cr` files, including specs and fixtures. It skips symlinks and leaves submodules uninitialized. It loads the current parser checkout. For each file Tree-sitter parses cleanly, it compares the normalized tree against the Crystal compiler AST using the same `SExpVisitor` and normalization as the compiler corpus and stdlib tests.

By default, the target uses the CLI installed by `npm ci` when available and otherwise uses `tree-sitter` on `PATH`. Set `TS` to override the executable. The baselines use the CI-pinned versions of Tree-sitter (0.25.10) and Crystal (1.22.3). Different tool versions can produce different diagnostics or ASTs on the same input.

Each run writes a Markdown report and `results.json` under `test/external/.cache/runs/`. The JSON records the parser revision, whether its sources have local edits, the Tree-sitter and Crystal versions, repository revisions, timings, syntax diagnostics, and AST comparison counts and mismatches. `ast-differences.jsonl` stores both normalized trees for each structural mismatch and the error details for compiler or visitor failures. AST baselines fingerprint the two normalized trees so that a changed mismatch in a known file is visible. New syntax diagnostics, new or changed AST mismatches, and incomplete runs fail the command.

The syntax baseline records diagnostics only for files Crystal's parser accepts. Files rejected by both parsers appear separately in the report and pass the syntax check. If Tree-sitter accepts a file that Crystal's parser rejects, the suite fails and leaves both baselines untouched, including when run with `--update`.

After reviewing changes across the full suite, update both baselines explicitly.

```sh
make test_external EXTERNAL_ARGS='--update'
git diff -- test/external/expected_failures.json test/external/expected_ast_failures.json
```

Keep changes to `repos.json` separate from parser fixes. When fixing an external regression, add a minimal case to `test/corpus/` and review the baseline diff alongside it. Use `--cache DIR` to keep checkouts and reports elsewhere.
