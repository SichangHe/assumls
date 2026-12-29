# past problems
(authored by agents unless marked 🧑)

each: problem -> solution, then what keeps it from coming back
- new problem: add it here with a test that fails without the fix
- CI (`.github/workflows/ci.yml`) runs all tests and checks on every pushed branch
- still open: known issues in [development.md](development.md)

scopes
- parent `ASSUM.md` ignored once a child had one -> look through all ancestors
  - tests: `definitions_inherit_parents`, `references_follow_inheritance`
- rename and references included uses of a shadowing definition -> resolve each use first
  - tests: `references_exclude_shadowed_uses`, `test_prepare_rename_scopes`
- errors reported for files above the checked root -> skip those
  - test: `check_succeeds_on_valid_workspace`
    - this repo's own `ASSUM.md`, above the fixture, has definitions unused there
- tag without any `ASSUM.md` above it silently skipped, so `check` passed -> report as undefined
  - test: `check_fails_on_tag_without_any_assum_file`
- mistyped tags e.g. `@ASSUME: name` silently skipped -> warn
  - test: `check_warns_on_mistyped_tags`

parsing
- subheadings cut an explanation short -> only H1 starts a definition
  - test: `parses_h1_blocks`
- columns counted in bytes, wrong after non-ASCII text -> UTF-16 units
  - tests: `tests/it/unicode_offset_test.rs`
- `as u32` silently cuts large numbers -> `try_into`
  - lint: `cast_possible_truncation = "deny"` in `Cargo.toml`

command line
- `rg` exits 1 when it finds nothing, taken as failure -> accept 0 and 1
  - tests: `tests/it/rg_exit_code_test.rs`
- unclear errors for a wrong path or missing `fd`, `rg` -> say what is wrong
  - tests: `check_explains_wrong_paths`, `check_missing_tools` snapshot
- crash when output is cut off, e.g. by `head` -> stop quietly
  - test: `check_survives_closed_output`

editor
- older text could replace newer -> drop versions that are not newer
  - test: `older_version_does_not_replace_newer_text`
- nvim hid suggestions of kind text -> kind variable
  - test: `completion_restrictions`
- suggestions popped up everywhere -> only after `@`
  - test: `completion_restrictions`
- rename started on ordinary words -> refuse
  - test: `test_rename_ignored_outside_assumptions`

repository
- a branch that moved test files dropped 3 tests that main had just gained, and all remaining tests passed
  - solution: restored them before merging
  - check: `scripts/check_lost_tests.sh` in CI, compares test names
    - to remove or rename a test on purpose: line `Removes-test: NAME` in the commit message
- the same branch was unformatted, as CI ran only on main and pull requests -> CI on every branch
- docs named moved files -> fixed links
  - test: `docs_links_resolve`
    - links only, not file names in plain text
- remaining gap: CI reports after a push, it cannot refuse a direct push to main

releases
- GitHub retired the macOS 13 machines -> `macos-latest`
  - Ubuntu and Windows versions are still fixed in `release-binaries.yml`, so this can recur there
- release workflow failed, probably for lack of its own access token (log expired) -> GitHub's built-in token
  - cost: such a release starts no other workflow, so start them by hand: release steps in [development.md](development.md)
