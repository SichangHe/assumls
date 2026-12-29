# codebase index
(authored by agents unless marked 🧑)

- [src/lib.rs](../src/lib.rs): module wiring and public exports for LSP and lint entrypoints.
- [src/model.rs](../src/model.rs): core data structs for assumption docs, tag hits, and diagnostics.
- [src/parser.rs](../src/parser.rs): parses ASSUM.md headings, scans @ASSUME:<name> tags, resolves scopes, and file ignores.
- [src/index.rs](../src/index.rs): builds scoped index, sorts completions, computes diagnostics, and serves hover/completion/definition/references/rename via actor.
- [src/lsp.rs](../src/lsp.rs): LSP server backend, manages overlays, publishes diagnostics (unused as hints), stdio runner; advertises hover Markdown, completion, definition, references, rename.
- [src/lint.rs](../src/lint.rs): static lint entry that reuses the index diagnostics and prints CLI findings using workspace-relative paths when possible.
- [src/lookup.rs](../src/lookup.rs): CLI definition and reference lookups by name over the enclosing Git repository; prints paths relative to the current directory.
- [src/main.rs](../src/main.rs): CLI mode switch (LSP, lint, lookups), instructions for agents in `--help`, and tracing setup.
- [tests/it/check_cli.rs](../tests/it/check_cli.rs): CLI snapshots covering valid multi-language nested workspace, failure with missing definitions and unused roots, and tool-missing PATH handling.
- [tests/it/lookup_cli.rs](../tests/it/lookup_cli.rs): CLI lookups over `inheritance_test`, including shadowed definitions.
- [tests/it/lsp_e2e.rs](../tests/it/lsp_e2e.rs): LSP hover/completion/rename snapshot over nested web/app.js, with path sanitization and deterministic ordering.
- [tests/it/scope_inheritance_test.rs](../tests/it/scope_inheritance_test.rs), [tests/it/rename_bug_test.rs](../tests/it/rename_bug_test.rs), [tests/it/completion_restrictions_test.rs](../tests/it/completion_restrictions_test.rs): LSP behavior across nested scopes, for rename, and for completion only after the tag prefix.
- [tests/it/unicode_offset_test.rs](../tests/it/unicode_offset_test.rs): UTF-16 positions.
- [tests/it/rg_exit_code_test.rs](../tests/it/rg_exit_code_test.rs): workspaces without tags.
- [tests/it/docs_test.rs](../tests/it/docs_test.rs): links in the docs.
- [scripts/check_lost_tests.sh](../scripts/check_lost_tests.sh): fails if a branch lost tests; CI runs it.
- [test_data/cli_valid](../test_data/cli_valid): multi-language nested workspace (Rust, JS, TS, Python) with overlapping shared_name scopes and multi-paragraph definitions; all assumption references live in comments and expect no diagnostics.
- [test_data/cli_invalid](../test_data/cli_invalid): nested workspace with missing assumptions across scopes plus unused root definition; references are in comments to avoid syntax errors while still producing warnings/errors.
- [test_data/cli_mistyped](../test_data/cli_mistyped): mistyped tags, which only warn, and look-alikes that must not.
- [test_data/lsp_ws](../test_data/lsp_ws): LSP fixture mirroring multi-scope setup for hover/completion/rename coverage; assumption tags live in comments.
- [test_data/no_assum_file](../test_data/no_assum_file): tag that no ASSUM.md applies to; the test copies it out of this repository, whose root ASSUM.md would apply.
